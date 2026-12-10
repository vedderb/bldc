/*
	Copyright 2016 - 2022 Benjamin Vedder	benjamin@vedder.se

	This file is part of the VESC firmware.

	The VESC firmware is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    The VESC firmware is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */

#include "foc_math.h"
#include "ema.h"
#include "utils_math.h"
#include "utils_sys.h"
#include "hw.h"
#include <math.h>

// Cutoff frequencies of the filters in the control loop
#define VDQ_CUTOFF_HZ				500.0
#define DUTY_CUTOFF_HZ				22.0
#define V_BUS_CUTOFF_HZ				225.0
#define MOD_Q_CUTOFF_HZ				500.0
#define SPEED_FAST_CUTOFF_HZ		22.0
#define SPEED_FASTER_CUTOFF_HZ		500.0

// See http://cas.ensmp.fr/~praly/Telechargement/Journaux/2010-IEEE_TPEL-Lee-Hong-Nam-Ortega-Praly-Astolfi.pdf
void foc_observer_update(float v_alpha, float v_beta, float i_alpha, float i_beta,
		float dt, observer_state *state, float *phase, motor_all_state_t *motor) {

	mc_configuration *conf_now = motor->m_conf;

	float R = conf_now->foc_motor_r;
	float L = conf_now->foc_motor_l;
	float lambda = conf_now->foc_motor_flux_linkage;

	// Saturation compensation
	switch(conf_now->foc_sat_comp_mode) {
	case SAT_COMP_LAMBDA:
		// Here we assume that the inductance drops by the same amount as the flux linkage. I have
		// no idea if this is a valid or even a reasonable assumption.
		if (conf_now->foc_observer_type >= FOC_OBSERVER_ORTEGA_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXLEMMING_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP_LIN) {
			L = L * state->lambda_est * motor->p_flux_linkage_inv;
		}
		break;

	case SAT_COMP_FACTOR: {
		const float comp_fact = motor->m_motor_state.i_abs_filter * motor->p_sat_comp_gain;
		L -= L * comp_fact;
		lambda -= lambda * comp_fact;
	} break;

	case SAT_COMP_LAMBDA_AND_FACTOR: {
		if (conf_now->foc_observer_type >= FOC_OBSERVER_ORTEGA_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXLEMMING_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP_LIN) {
			L = L * state->lambda_est * motor->p_flux_linkage_inv;
		}
		const float comp_fact = motor->m_motor_state.i_abs_filter * motor->p_sat_comp_gain;
		L -= L * comp_fact;
	} break;

	default:
		break;
	}

	// Temperature compensation
	if (conf_now->foc_temp_comp) {
		R = motor->m_res_temp_comp;
	}

	float ld_lq_diff = conf_now->foc_motor_ld_lq_diff;
	float id = motor->m_motor_state.id;
	float iq = motor->m_motor_state.iq;

	// Adjust inductance for saliency. This has no effect without saliency,
	// so the division is skipped in that case.
	if (ld_lq_diff != 0.0 && (fabsf(id) > 0.1 || fabsf(iq) > 0.1)) {
		L = L - ld_lq_diff / 2.0 + ld_lq_diff * SQ(iq) / (SQ(id) + SQ(iq));
	}

	float L_ia = L * i_alpha;
	float L_ib = L * i_beta;
	const float R_ia = R * i_alpha;
	const float R_ib = R * i_beta;
	const float gamma_half = motor->m_gamma_now * 0.5;

	// Work on local copies of the state so that it can stay in registers
	float x1 = state->x1;
	float x2 = state->x2;

	switch (conf_now->foc_observer_type) {
	case FOC_OBSERVER_ORTEGA_ORIGINAL: {
		float err = SQ(lambda) - (SQ(x1 - L_ia) + SQ(x2 - L_ib));

		// Forcing this term to stay negative helps convergence according to
		//
		// http://cas.ensmp.fr/Publications/Publications/Papers/ObserverPermanentMagnet.pdf
		// and
		// https://arxiv.org/pdf/1905.00833.pdf
		if (err > 0.0) {
			err = 0.0;
		}

		float x1_dot = v_alpha - R_ia + gamma_half * (x1 - L_ia) * err;
		float x2_dot = v_beta - R_ib + gamma_half * (x2 - L_ib) * err;

		x1 += x1_dot * dt;
		x2 += x2_dot * dt;
	} break;

	case FOC_OBSERVER_MXLEMMING:
	case FOC_OBSERVER_MXLEMMING_LAMBDA_COMP:
		// LICENCE NOTE:
		// This function deviates slightly from the BSD 3 clause licence.
		// The work here is entirely original to the MESC FOC project, and not based
		// on any appnotes, or borrowed from another project. This work is free to
		// use, as granted in BSD 3 clause, with the exception that this note must
		// be included in where this code is implemented/modified to use your
		// variable names, structures containing variables or other minor
		// rearrangements in place of the original names I have chosen, and credit
		// to David Molony as the original author must be noted.

		x1 += (v_alpha - R_ia) * dt - L * (i_alpha - state->i_alpha_last);
		x2 += (v_beta - R_ib) * dt - L * (i_beta - state->i_beta_last);

		if (conf_now->foc_observer_type == FOC_OBSERVER_MXLEMMING_LAMBDA_COMP) {
			float err = SQ(state->lambda_est) - (SQ(x1) + SQ(x2));
			state->lambda_est += 0.1 * gamma_half * state->lambda_est * -err * dt;
			utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);

			utils_truncate_number_abs(&x1, state->lambda_est);
			utils_truncate_number_abs(&x2, state->lambda_est);
		} else {
			utils_truncate_number_abs(&x1, lambda);
			utils_truncate_number_abs(&x2, lambda);
		}

		// Set these to 0 to allow using the same atan2-code as for Ortega
		L_ia = 0.0;
		L_ib = 0.0;
		break;

	case FOC_OBSERVER_ORTEGA_LAMBDA_COMP: {
		float err = SQ(state->lambda_est) - (SQ(x1 - L_ia) + SQ(x2 - L_ib));

		// FLux linkage observer. See:
		// https://cas.mines-paristech.fr/~praly/Telechargement/Conferences/2017_IFAC_Bernard-Praly.pdf
		state->lambda_est += 0.2 * gamma_half * state->lambda_est * -err * dt;

		// Clamp the observed flux linkage (not sure if this is needed)
		utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);

		if (err > 0.0) {
			err = 0.0;
		}

		float x1_dot = v_alpha - R_ia + gamma_half * (x1 - L_ia) * err;
		float x2_dot = v_beta - R_ib + gamma_half * (x2 - L_ib) * err;

		x1 += x1_dot * dt;
		x2 += x2_dot * dt;
	} break;

	case FOC_OBSERVER_MXV:
	case FOC_OBSERVER_MXV_LAMBDA_COMP:
	case FOC_OBSERVER_MXV_LAMBDA_COMP_LIN: {
		x1 += (v_alpha - R_ia) * dt;
		x2 += (v_beta - R_ib) * dt;

		// The flux magnitude is limited to lambda_limit below. The squared magnitudes are
		// compared so that the square root and the division are only needed when limiting.
		const float mag_sq = SQ(x1 - L_ia) + SQ(x2 - L_ib);
		float lambda_limit = lambda;

		if (conf_now->foc_observer_type == FOC_OBSERVER_MXV_LAMBDA_COMP_LIN) {
			ema_step(&state->lambda_est, sqrtf(mag_sq), 0.1 * gamma_half * dt * SQ(state->lambda_est));
			utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);
			lambda_limit = state->lambda_est;
		} else if (conf_now->foc_observer_type == FOC_OBSERVER_MXV_LAMBDA_COMP) {
			float err = SQ(state->lambda_est) - mag_sq;
			state->lambda_est += 0.2 * gamma_half * state->lambda_est * -err * dt;
			utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);
			lambda_limit = state->lambda_est;
		}

		if (mag_sq > SQ(lambda_limit)) {
			const float scale = lambda_limit / sqrtf(mag_sq);
			x1 *= scale;
			x2 *= scale;
		}
	} break;

	default:
		break;
	}

	state->i_alpha_last = i_alpha;
	state->i_beta_last = i_beta;

	UTILS_NAN_ZERO(x1);
	UTILS_NAN_ZERO(x2);

	// Prevent the magnitude from getting too low, as that makes the angle very unstable.
	// Comparing the squared magnitude avoids the square root.
	if ((SQ(x1) + SQ(x2)) < SQ(lambda * 0.5)) {
		x1 *= 1.1;
		x2 *= 1.1;
	}

	state->x1 = x1;
	state->x2 = x2;

	if (phase) {
		*phase = utils_fast_atan2(x2 - L_ib, x1 - L_ia);
	}

	// Can we clamp the flux in dq with q flux = 0 and d flux is lambda
	// Then the state->x1 and state->x2 (which are the alpha and beta fluxes) are set as lambda*sin and lambda*cos
	// The d flux each time would have a residual after transform from ab to dq. This can be used as an input to the flux estimator
}

/**
 * @brief svm Space vector modulation. Magnitude must not be larger than sqrt(3)/2, or 0.866 to avoid overmodulation.
 *        See https://github.com/vedderb/bldc/pull/372#issuecomment-962499623 for a full description.
 * @param alpha voltage
 * @param beta Park transformed and normalized voltage
 * @param PWMFullDutyCycle is the peak value of the PWM counter.
 * @param tAout PWM duty cycle phase A (0 = off all of the time, PWMFullDutyCycle = on all of the time)
 * @param tBout PWM duty cycle phase B
 * @param tCout PWM duty cycle phase C
 */
void foc_svm(float alpha, float beta, float max_mod, uint32_t PWMFullDutyCycle,
				uint32_t* tAout, uint32_t* tBout, uint32_t* tCout, uint32_t *svm_sector) {
	uint32_t sector;

	if (beta >= 0.0f) {
		if (alpha >= 0.0f) {
			//quadrant I
			if (ONE_BY_SQRT3 * beta > alpha) {
				sector = 2;
			} else {
				sector = 1;
			}
		} else {
			//quadrant II
			if (-ONE_BY_SQRT3 * beta > alpha) {
				sector = 3;
			} else {
				sector = 2;
			}
		}
	} else {
		if (alpha >= 0.0f) {
			//quadrant IV5
			if (-ONE_BY_SQRT3 * beta > alpha) {
				sector = 5;
			} else {
				sector = 6;
			}
		} else {
			//quadrant III
			if (ONE_BY_SQRT3 * beta > alpha) {
				sector = 4;
			} else {
				sector = 5;
			}
		}
	}

	// PWM timings
	int tA, tB, tC;

	switch (sector) {

	// sector 1-2
	case 1: {
		// Vector on-times
		int t1 = (alpha - ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;
		int t2 = (TWO_BY_SQRT3 * beta) * PWMFullDutyCycle;

		// PWM timings
		tA = (PWMFullDutyCycle + t1 + t2) / 2;
		tB = tA - t1;
		tC = tB - t2;

		break;
	}

	// sector 2-3
	case 2: {
		// Vector on-times
		int t2 = (alpha + ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;
		int t3 = (-alpha + ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;

		// PWM timings
		tB = (PWMFullDutyCycle + t2 + t3) / 2;
		tA = tB - t3;
		tC = tA - t2;

		break;
	}

	// sector 3-4
	case 3: {
		// Vector on-times
		int t3 = (TWO_BY_SQRT3 * beta) * PWMFullDutyCycle;
		int t4 = (-alpha - ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;

		// PWM timings
		tB = (PWMFullDutyCycle + t3 + t4) / 2;
		tC = tB - t3;
		tA = tC - t4;

		break;
	}

	// sector 4-5
	case 4: {
		// Vector on-times
		int t4 = (-alpha + ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;
		int t5 = (-TWO_BY_SQRT3 * beta) * PWMFullDutyCycle;

		// PWM timings
		tC = (PWMFullDutyCycle + t4 + t5) / 2;
		tB = tC - t5;
		tA = tB - t4;

		break;
	}

	// sector 5-6
	case 5: {
		// Vector on-times
		int t5 = (-alpha - ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;
		int t6 = (alpha - ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;

		// PWM timings
		tC = (PWMFullDutyCycle + t5 + t6) / 2;
		tA = tC - t5;
		tB = tA - t6;

		break;
	}

	// sector 6-1
	case 6: {
		// Vector on-times
		int t6 = (-TWO_BY_SQRT3 * beta) * PWMFullDutyCycle;
		int t1 = (alpha + ONE_BY_SQRT3 * beta) * PWMFullDutyCycle;

		// PWM timings
		tA = (PWMFullDutyCycle + t6 + t1) / 2;
		tC = tA - t1;
		tB = tC - t6;

		break;
	}
	}

	int t_max = PWMFullDutyCycle * (1.0 - (1.0 - max_mod) * 0.5);
	utils_truncate_number_int(&tA, 0, t_max);
	utils_truncate_number_int(&tB, 0, t_max);
	utils_truncate_number_int(&tC, 0, t_max);

	*tAout = tA;
	*tBout = tB;
	*tCout = tC;
	*svm_sector = sector;
}

void foc_run_pid_control_pos(bool index_found, float dt, motor_all_state_t *motor) {
	mc_configuration *conf_now = motor->m_conf;

	float angle_now = motor->m_pos_pid_now;
	float angle_set = motor->m_pos_pid_set;

	float p_term;
	float d_term;
	float d_term_proc;

	// PID is off. Return.
	if (motor->m_control_mode != CONTROL_MODE_POS) {
		motor->m_pos_i_term = 0;
		motor->m_pos_prev_error = 0;
		motor->m_pos_prev_proc = angle_now;
		motor->m_pos_d_filter = 0.0;
		motor->m_pos_d_filter_proc = 0.0;
		return;
	}

	// Compute parameters
	float error = utils_angle_difference(angle_set, angle_now);
	float error_sign = 1.0;

	if (conf_now->m_sensor_port_mode != SENSOR_PORT_MODE_HALL) {
		if (conf_now->foc_encoder_inverted) {
			error_sign = -1.0;
		}
	}

	error *= error_sign;

	float kp = conf_now->p_pid_kp;
	float ki = conf_now->p_pid_ki;
	float kd = conf_now->p_pid_kd;
	float kd_proc = conf_now->p_pid_kd_proc;

	if (conf_now->p_pid_gain_dec_angle > 0.1) {
		float min_error = conf_now->p_pid_gain_dec_angle / conf_now->p_pid_ang_div;
		float error_abs = fabs(error);

		if (error_abs < min_error) {
			float scale = error_abs / min_error;
			kp *= scale;
			ki *= scale;
			kd *= scale;
			kd_proc *= scale;
		}
	}

	p_term = error * kp;
	motor->m_pos_i_term += error * (ki * dt);

	// Average DT for the D term when the error does not change. This likely
	// happens at low speed when the position resolution is low and several
	// control iterations run without position updates.
	// TODO: Are there problems with this approach?
	motor->m_pos_dt_int += dt;
	if (error == motor->m_pos_prev_error) {
		d_term = 0.0;
	} else {
		d_term = (error - motor->m_pos_prev_error) * (kd / motor->m_pos_dt_int);
		motor->m_pos_dt_int = 0.0;
	}

	// Filter D
	ema_step(&motor->m_pos_d_filter, d_term, conf_now->p_pid_kd_filter);
	d_term = motor->m_pos_d_filter;

	// Process D term
	motor->m_pos_dt_int_proc += dt;
	if (angle_now == motor->m_pos_prev_proc) {
		d_term_proc = 0.0;
	} else {
		d_term_proc = -utils_angle_difference(angle_now, motor->m_pos_prev_proc) * error_sign * (kd_proc / motor->m_pos_dt_int_proc);
		motor->m_pos_dt_int_proc = 0.0;
	}

	// Filter D process
	ema_step(&motor->m_pos_d_filter_proc, d_term_proc, conf_now->p_pid_kd_filter);
	d_term_proc = motor->m_pos_d_filter_proc;

	// I-term wind-up protection
	float p_tmp = p_term;
	utils_truncate_number_abs(&p_tmp, 1.0);
	utils_truncate_number_abs((float*)&motor->m_pos_i_term, 1.0 - fabsf(p_tmp));

	// Store previous error
	motor->m_pos_prev_error = error;
	motor->m_pos_prev_proc = angle_now;

	// Calculate output
	float output = p_term + motor->m_pos_i_term + d_term + d_term_proc;
	utils_truncate_number(&output, -1.0, 1.0);

	if (conf_now->m_sensor_port_mode != SENSOR_PORT_MODE_HALL) {
		if (index_found) {
			motor->m_iq_set = output * conf_now->l_current_max * conf_now->l_current_max_scale;;
		} else {
			// Rotate the motor with 40 % power until the encoder index is found.
			motor->m_iq_set = 0.4 * conf_now->l_current_max * conf_now->l_current_max_scale;;
		}
	} else {
		motor->m_iq_set = output * conf_now->l_current_max * conf_now->l_current_max_scale;;
	}
}

void foc_run_pid_control_speed(bool index_found, float dt, motor_all_state_t *motor) {
	mc_configuration *conf_now = motor->m_conf;
	float p_term;
	float d_term;

	// PID is off. Return.
	if (motor->m_control_mode != CONTROL_MODE_SPEED) {
		motor->m_speed_i_term = 0.0;
		motor->m_speed_prev_error = 0.0;
		motor->m_speed_d_filter = 0.0;
		return;
	}

	if (conf_now->s_pid_ramp_erpms_s > 0.0) {
		utils_step_towards((float*)&motor->m_speed_pid_set_rpm, motor->m_speed_command_rpm, conf_now->s_pid_ramp_erpms_s * dt);
		if (!index_found) {
			utils_truncate_number_abs(&motor->m_speed_pid_set_rpm, conf_now->foc_openloop_rpm);
		}

		if (motor->m_conf->m_invert_direction) {
			utils_truncate_number(&motor->m_speed_pid_set_rpm, -conf_now->l_max_erpm, -conf_now->l_min_erpm);
		} else {
			utils_truncate_number(&motor->m_speed_pid_set_rpm, conf_now->l_min_erpm, conf_now->l_max_erpm);
		}
	}

	float rpm = 0.0;
	switch (conf_now->s_pid_speed_source) {
	case S_PID_SPEED_SRC_PLL:
		rpm = RADPS2RPM_f(motor->m_pll_speed);
		break;
	case S_PID_SPEED_SRC_FAST:
		rpm = RADPS2RPM_f(motor->m_speed_est_fast);
		break;
	case S_PID_SPEED_SRC_FASTER:
		rpm = RADPS2RPM_f(motor->m_speed_est_faster);
		break;
	}

	float error = motor->m_speed_pid_set_rpm - rpm;

	// Too low RPM set. Reset state, release motor and return.
	if (fabsf(motor->m_speed_pid_set_rpm) < conf_now->s_pid_min_erpm) {
		motor->m_speed_i_term = 0.0;
		motor->m_speed_prev_error = error;
		motor->m_iq_set = 0.0;
		return;
	}

	// Compute parameters
	p_term = error * conf_now->s_pid_kp * (1.0 / 20.0);
	d_term = (error - motor->m_speed_prev_error) * (conf_now->s_pid_kd / dt) * (1.0 / 20.0);

	// Filter D
	ema_step(&motor->m_speed_d_filter, d_term, conf_now->s_pid_kd_filter);
	d_term = motor->m_speed_d_filter;

	// Store previous error
	motor->m_speed_prev_error = error;

	// Calculate output
	float output = p_term + motor->m_speed_i_term + d_term;
	utils_truncate_number_abs(&output, 1.0);

	// Integrator windup protection
	motor->m_speed_i_term += error * conf_now->s_pid_ki * dt * (1.0 / 20.0);
	utils_truncate_number_abs(&motor->m_speed_i_term, 1.0);

	if (conf_now->s_pid_ki < 1e-9) {
		motor->m_speed_i_term = 0.0;
	}

	// Optionally disable braking
	if (!conf_now->s_pid_allow_braking) {
		if (rpm > 20.0 && output < 0.0) {
			output = 0.0;
		}

		if (rpm < -20.0 && output > 0.0) {
			output = 0.0;
		}
	}

	motor->m_iq_set = output * conf_now->lo_current_max * conf_now->l_current_max_scale;
}

float foc_correct_hall(float angle, float dt, motor_all_state_t *motor, int hall_val) {
	mc_configuration *conf_now = motor->m_conf;
	motor->m_hall_dt_diff_now += dt;

	float rpm_abs = fabsf(RADPS2RPM_f(motor->m_pll_speed));
	float rad_per_sec_hall = motor->m_hall_rad_per_sec;
	float rpm_abs_hall = fabsf(RADPS2RPM_f(rad_per_sec_hall));

	motor->m_using_hall = rpm_abs < conf_now->foc_sl_erpm;
	float angle_old = angle;

	int ang_hall_int = conf_now->foc_hall_table[hall_val];

	// Only override the observer if the hall sensor value is valid.
	if (ang_hall_int < 201) {
		// Scale to the circle and convert to radians
		float ang_hall_now = (float)ang_hall_int * (2.0 * M_PI / 200.0);

		if (motor->m_ang_hall_int_prev < 0) {
			// Previous angle not valid
			motor->m_ang_hall_int_prev = ang_hall_int;
			motor->m_ang_hall = ang_hall_now;
		} else if (ang_hall_int != motor->m_ang_hall_int_prev) {
			int diff = ang_hall_int - motor->m_ang_hall_int_prev;
			if (diff > 100) {
				diff -= 200;
			} else if (diff < -100) {
				diff += 200;
			}

			// This is only valid if the direction did not just change. If it did, we use the
			// last speed together with the sign right now.
			if (SIGN(diff) == SIGN(motor->m_hall_dt_diff_last)) {
				if (diff > 0) {
					motor->m_hall_dt_diff_last = motor->m_hall_dt_diff_now;
				} else {
					motor->m_hall_dt_diff_last = -motor->m_hall_dt_diff_now;
				}
			} else {
				motor->m_hall_dt_diff_last = -motor->m_hall_dt_diff_last;
			}

			// The speed between the two latest hall transitions. It only changes
			// here, so it is stored to avoid a division on every sample.
			motor->m_hall_rad_per_sec = (M_PI / 3.0) / motor->m_hall_dt_diff_last;

			motor->m_hall_dt_diff_now = 0.0;

			// A transition was just made. The angle is in the middle of the new and old angle.
			int ang_avg = motor->m_ang_hall_int_prev + diff / 2;
			ang_avg %= 200;

			// Scale to the circle and convert to radians
			motor->m_ang_hall = (float)ang_avg * (2.0 * M_PI / 200.0);
		}

		motor->m_ang_hall_int_prev = ang_hall_int;

		// Comparing directly avoids the function call to fmaxf
		const float dt_now_abs = fabsf(motor->m_hall_dt_diff_now);
		const float dt_last_abs = fabsf(motor->m_hall_dt_diff_last);
		const float dt_max = (dt_now_abs > dt_last_abs) ? dt_now_abs : dt_last_abs;

		// The hall speed in ERPM is RADPS2RPM_f((M_PI / 3.0) / dt_max) = 10.0 / dt_max. Comparing
		// that to foc_hall_interp_erpm is done as below to avoid the division.
		if (10.0 < conf_now->foc_hall_interp_erpm * dt_max) {
			// Don't interpolate on very low speed, just use the closest hall sensor. The reason is that we might
			// get stuck at 60 degrees off if a direction change happens between two steps.
			motor->m_ang_hall = ang_hall_now;
		} else {
			// Interpolate
			float diff = utils_angle_difference_rad(motor->m_ang_hall, ang_hall_now);
			if (fabsf(diff) < ((2.0 * M_PI) / 12.0) || SIGN(diff) != SIGN(rad_per_sec_hall)) {
				// Do interpolation
				motor->m_ang_hall += rad_per_sec_hall * dt;
			} else {
				// We are too far away with the interpolation
				motor->m_ang_hall -= diff * 0.01;
			}
		}

		utils_norm_angle_rad((float*)&motor->m_ang_hall);

		// Limit hall sensor rate of change. This will reduce current spikes in the current controllers when the angle estimation
		// changes fast.
		const float rpm_step = (rpm_abs_hall > conf_now->foc_hall_interp_erpm) ? rpm_abs_hall : conf_now->foc_hall_interp_erpm;
		float angle_step = RPM2RADPS_f(rpm_step) * dt * 1.5;
		float angle_diff = utils_angle_difference_rad(motor->m_ang_hall, motor->m_ang_hall_rate_limited);
		if (fabsf(angle_diff) < angle_step) {
			motor->m_ang_hall_rate_limited = motor->m_ang_hall;
		} else {
			motor->m_ang_hall_rate_limited += angle_step * SIGN(angle_diff);
		}

		utils_norm_angle_rad((float*)&motor->m_ang_hall_rate_limited);

		if (motor->m_using_hall) {
			angle = motor->m_ang_hall_rate_limited;
		}
	} else {
		// Invalid hall reading. Don't update angle.
		motor->m_ang_hall_int_prev = -1;

		// Also allow open loop in order to behave like normal sensorless
		// operation. Then the motor works even if the hall sensor cable
		// gets disconnected (when the sensor spacing is 120 degrees).
		if (motor->m_phase_observer_override && motor->m_state == MC_STATE_RUNNING) {
			angle = motor->m_phase_now_observer_override;
		}
	}

	// Map output angle between hall angle and observer angle in transition region to make
	// a smooth transition.
	if (angle_old != angle) {
		// Same as utils_map(rpm_abs, foc_sl_erpm_start, foc_sl_erpm, 1.0, 0.0) without the division
		float weight_hall = 1.0 - (rpm_abs - conf_now->foc_sl_erpm_start) * motor->p_sl_erpm_span_inv;
		utils_truncate_number(&weight_hall, 0.0, 1.0);
		angle = utils_interpolate_angles_rad(angle, angle_old, weight_hall);
	}

	return angle;
}

void foc_run_fw(motor_all_state_t *motor, float dt) {
	if (!motor->p_fw_enabled) {
		return;
	}

	motor_state_t *state_m = &motor->m_motor_state;
	volatile mc_configuration *conf = motor->m_conf;

	// Field Weakening
	// FW is used in the current and speed control modes. If a different mode is used
	// this code also runs if field weakening was active before. This allows
	// changing control mode even while in field weakening.
	if (motor->m_state == MC_STATE_RUNNING &&
			(motor->m_control_mode == CONTROL_MODE_CURRENT ||
					motor->m_control_mode == CONTROL_MODE_CURRENT_BRAKE ||
					motor->m_control_mode == CONTROL_MODE_SPEED ||
					motor->m_i_fw_set > conf->cc_min_current)) {
		float fw_current_now = 0.0;
		float duty_abs = motor->m_duty_abs_filtered;

		if (duty_abs > motor->p_fw_duty_start) {

			float i_fw_max = conf->foc_fw_current_max;

			// When more field weakening than is possible to achieve is requested the current controller will
			// place almost all voltage in vd. When that happens we can enter a runaway condition where the iq
			// controller does not have enough headroom to overcome the D axis coupling. The backoff gain uses
			// the iq error to reduce the field weakening setpoint when iq is greater than iq_target.
			if (conf->foc_fw_backoff > 0.001) {
				float i_err_backoff = SIGN(motor->m_speed_est_fast) * (state_m->iq - state_m->iq_target) * motor->p_fw_backoff_gain;
				utils_truncate_number(&i_err_backoff, 0.0, 1.0);
				i_fw_max *= (1.0 - i_err_backoff);
			}

			// Map the duty cycle between the start of field weakening and the maximum to 0 to i_fw_max
			fw_current_now = (duty_abs - motor->p_fw_duty_start) * motor->p_fw_duty_span_inv * i_fw_max;

			// m_current_off_delay is used to not stop the modulation too soon after leaving FW. If axis decoupling
			// is not working properly an oscillation can occur on the modulation when changing the current
			// fast, which can make the estimated duty cycle drop below the FW threshold long enough to stop
			// modulation. When that happens the body diodes in the MOSFETs can see a lot of current and unexpected
			// braking happens. Therefore the modulation is left on for some time after leaving FW to give the
			// oscillation a chance to decay while the MOSFETs are still driven.
			motor->m_current_off_delay = 1.0;
		}

		if (motor->m_conf->foc_fw_ramp_time < dt) {
			motor->m_i_fw_set = fw_current_now;
		} else {
			utils_step_towards((float*)&motor->m_i_fw_set, fw_current_now, dt * motor->p_fw_ramp_rate);
		}
	}
}

void foc_hfi_adjust_angle(float ang_err, motor_all_state_t *motor, float dt) {
	mc_configuration *conf = motor->m_conf;
	utils_truncate_number_abs(&ang_err, conf->foc_hfi_max_err);

	// TODO: Check if ratio between these is sane or introduce separate gains
	const float gain_int = 4000.0 * conf->foc_hfi_gain;
	const float gain_int2 = 10.0 * conf->foc_hfi_gain;
	motor->m_hfi.double_integrator += ang_err * gain_int2;
	utils_truncate_number_abs(&motor->m_hfi.double_integrator, fabsf(motor->m_speed_est_fast));
	motor->m_hfi.angle -= dt * (gain_int * ang_err + motor->m_hfi.double_integrator);
	utils_norm_angle_rad((float*)&motor->m_hfi.angle);
	motor->m_hfi.ready = true;
}

void foc_precalc_values(motor_all_state_t *motor) {
	const mc_configuration *conf_now = motor->m_conf;
	motor->p_lq = conf_now->foc_motor_l + conf_now->foc_motor_ld_lq_diff * 0.5;
	motor->p_ld = conf_now->foc_motor_l - conf_now->foc_motor_ld_lq_diff * 0.5;
	motor->p_inv_ld_lq = (1.0 / motor->p_lq - 1.0 / motor->p_ld);
	motor->p_v2_v3_inv_avg_half = (0.5 / motor->p_lq + 0.5 / motor->p_ld) * 0.9; // With the 0.9 we undo the adjustment from the detection
	motor->m_observer_state.lambda_est = conf_now->foc_motor_flux_linkage;
	motor->p_duty_norm = TWO_BY_SQRT3 / conf_now->foc_overmod_factor;

#ifdef HW_HAS_PHASE_SHUNTS
	if (conf_now->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		motor->p_fs = conf_now->foc_f_zv;
	} else {
		motor->p_fs = conf_now->foc_f_zv * 0.5;
	}
#else
	motor->p_fs = conf_now->foc_f_zv * 0.5;
#endif
	motor->p_dt = 1.0 / motor->p_fs;

	motor->p_alpha_vdq = ema_alpha(VDQ_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_duty = ema_alpha(DUTY_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_v_bus = ema_alpha(V_BUS_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_mod_q = ema_alpha(MOD_Q_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_speed_fast = ema_alpha(SPEED_FAST_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_speed_faster = ema_alpha(SPEED_FASTER_CUTOFF_HZ, motor->p_dt);

	// The values below replace divisions and other calculations in the interrupt. A division
	// takes 14 cycles on the Cortex-M4F.
	//
	// NOTE: Only use parameters that are always updated with mc_interface_set_configuration
	// here. Some parameters, such as the l_-limits, can be written directly to the active
	// configuration (e.g. conf-set in lispBM), which does not update these values. Values
	// that depend on those parameters belong in foc_precalc_live_values.
	motor->p_inv_ld_lq_inv = 1.0 / motor->p_inv_ld_lq;

	// Dead time compensation, as modulation, for each combination of the signs of the phase
	// currents. Bit 0, 1 and 2 of the index are set when ia, ib and ic are negative.
	const float mod_comp_fact = conf_now->foc_dt_us * 1e-6 * conf_now->foc_f_zv;
	for (int i = 0;i < 8;i++) {
		const float sign_a = (i & 1) ? -1.0 : 1.0;
		const float sign_b = (i & 2) ? -1.0 : 1.0;
		const float sign_c = (i & 4) ? -1.0 : 1.0;
		motor->p_dt_comp[i].alpha = (1.0 / 3.0) * (2.0 * sign_a - sign_b - sign_c) * mod_comp_fact;
		motor->p_dt_comp[i].beta = ONE_BY_SQRT3 * (sign_b - sign_c) * mod_comp_fact;
	}

	motor->p_sl_erpm_span_inv = 1.0 / (conf_now->foc_sl_erpm - conf_now->foc_sl_erpm_start);
	motor->p_pid_ang_div_active = conf_now->p_pid_ang_div <= 0.98 || conf_now->p_pid_ang_div >= 1.02;
	motor->p_pid_ang_div_inv = 1.0 / conf_now->p_pid_ang_div;

	motor->p_fw_enabled = conf_now->foc_fw_current_max >= fmaxf(conf_now->cc_min_current, 0.001);
	// No division by zero when field weakening is off. The interrupt can see the flag
	// above updated before this.
	motor->p_fw_backoff_gain = motor->p_fw_enabled ?
			conf_now->foc_fw_backoff / conf_now->foc_fw_current_max : 0.0;
	motor->p_fw_ramp_rate = conf_now->foc_fw_current_max / conf_now->foc_fw_ramp_time;

	foc_precalc_live_values(motor);
}

/**
 * Calculate the values that depend on parameters which can be written directly to the active
 * configuration, such as the limits. Those writes do not go through
 * mc_interface_set_configuration, so this is called at 1 kHz from the timer thread to follow
 * them, in the same way as the override limits are updated in mc_interface.
 */
void foc_precalc_live_values(motor_all_state_t *motor) {
	const mc_configuration *conf_now = motor->m_conf;

	// From a start of 0.99 on field weakening is off, which is a start that the duty cycle
	// does not reach.
	const bool fw_duty_on = conf_now->foc_fw_duty_start < 0.99;
	const float fw_duty_start = fw_duty_on ? conf_now->foc_fw_duty_start * conf_now->l_max_duty : 2.0;
	const float fw_duty_span_inv = fw_duty_on ? 1.0 / (conf_now->l_max_duty - fw_duty_start) : 0.0;

	// These two are used together, so the interrupt must not see one of them updated without
	// the other.
	utils_sys_lock_cnt();
	motor->p_fw_duty_start = fw_duty_start;
	motor->p_fw_duty_span_inv = fw_duty_span_inv;
	utils_sys_unlock_cnt();

	// The HFI voltage goes from foc_hfi_voltage_run at -0.01 A to foc_hfi_voltage_max at l_current_max
	motor->p_hfi_voltage_slope = (conf_now->foc_hfi_voltage_max - conf_now->foc_hfi_voltage_run) /
			(conf_now->l_current_max + 0.01);
	motor->p_sat_comp_gain = conf_now->foc_sat_comp / conf_now->l_current_max;
	motor->p_flux_linkage_inv = 1.0 / conf_now->foc_motor_flux_linkage;
}
