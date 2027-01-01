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
#include "hfi_saturation.h"
#include "ema.h"
#include "utils_math.h"
#include "utils_sys.h"
#include "conf_general.h"
#include "hw.h"
#include "timer.h"
#include <math.h>

FOC_CCMRAM foc_consts_t g_foc_k;

// CCM has no initialized data. Call after it is cleared, before anything uses the table.
void foc_consts_init(void) {
	static const foc_consts_t init = FOC_CONSTS_INIT;
	g_foc_k = init;
}

// Cutoff frequencies of the filters in the control loop
#define VDQ_CUTOFF_HZ				500.0
#define DUTY_CUTOFF_HZ				22.0
#define V_BUS_CUTOFF_HZ				225.0
#define MOD_Q_CUTOFF_HZ				500.0
#define SPEED_FAST_CUTOFF_HZ		22.0
#define SPEED_FASTER_CUTOFF_HZ		500.0

// These PID controllers run in the PID thread, outside the ADC interrupt.
#pragma GCC push_options
#pragma GCC optimize ("Os")

void foc_run_pid_control_pos(bool index_found, float dt, motor_all_state_t *motor) {
	mc_configuration *conf_now = motor->m_conf;
	motor_pid_state_t *pid = motor->m_pid;
	if (!pid) {
		return;
	}

	float angle_now = motor->m_pos_pid_now;
	float angle_set = pid->m_pos_pid_set;

	float p_term;
	float d_term;
	float d_term_proc;

	// PID is off. Return.
	if (motor->m_control_mode != CONTROL_MODE_POS) {
		pid->m_pos_i_term = 0;
		pid->m_pos_prev_error = 0;
		pid->m_pos_prev_proc = angle_now;
		pid->m_pos_d_filter = 0.0;
		pid->m_pos_d_filter_proc = 0.0;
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
	pid->m_pos_i_term += error * (ki * dt);

	// Average DT for the D term when the error does not change. This likely
	// happens at low speed when the position resolution is low and several
	// control iterations run without position updates.
	// TODO: Are there problems with this approach?
	pid->m_pos_dt_int += dt;
	if (error == pid->m_pos_prev_error) {
		d_term = 0.0;
	} else {
		d_term = (error - pid->m_pos_prev_error) * (kd / pid->m_pos_dt_int);
		pid->m_pos_dt_int = 0.0;
	}

	// Filter D
	ema_step(&pid->m_pos_d_filter, d_term, conf_now->p_pid_kd_filter);
	d_term = pid->m_pos_d_filter;

	// Process D term
	pid->m_pos_dt_int_proc += dt;
	if (angle_now == pid->m_pos_prev_proc) {
		d_term_proc = 0.0;
	} else {
		d_term_proc = -utils_angle_difference(angle_now, pid->m_pos_prev_proc) * error_sign * (kd_proc / pid->m_pos_dt_int_proc);
		pid->m_pos_dt_int_proc = 0.0;
	}

	// Filter D process
	ema_step(&pid->m_pos_d_filter_proc, d_term_proc, conf_now->p_pid_kd_filter);
	d_term_proc = pid->m_pos_d_filter_proc;

	// I-term wind-up protection
	float p_tmp = p_term;
	utils_truncate_number_abs(&p_tmp, 1.0);
	utils_truncate_number_abs(&pid->m_pos_i_term, 1.0 - fabsf(p_tmp));

	// Store previous error
	pid->m_pos_prev_error = error;
	pid->m_pos_prev_proc = angle_now;

	// Calculate output
	float output = p_term + pid->m_pos_i_term + d_term + d_term_proc;
	utils_truncate_number(&output, -1.0, 1.0);

	if (conf_now->m_sensor_port_mode != SENSOR_PORT_MODE_HALL && !index_found) {
		// Rotate the motor with 40 % power until the encoder index is found.
		output = 0.4f;
	}
	motor->m_iq_set = output * conf_now->l_current_max * conf_now->l_current_max_scale;
}

void foc_run_pid_control_speed(bool index_found, float dt, motor_all_state_t *motor) {
	mc_configuration *conf_now = motor->m_conf;
	motor_pid_state_t *pid = motor->m_pid;
	if (!pid) {
		return;
	}
	float p_term;
	float d_term;

	// PID is off. Return.
	if (motor->m_control_mode != CONTROL_MODE_SPEED) {
		pid->m_speed_i_term = 0.0;
		pid->m_speed_prev_error = 0.0;
		pid->m_speed_d_filter = 0.0;
		return;
	}

	if (conf_now->s_pid_ramp_erpms_s > 0.0) {
		utils_step_towards((float*)&motor->m_speed_pid_set_rpm, pid->m_speed_command_rpm, conf_now->s_pid_ramp_erpms_s * dt);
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
		pid->m_speed_i_term = 0.0;
		pid->m_speed_prev_error = error;
		motor->m_iq_set = 0.0;
		return;
	}

	// Compute parameters
	p_term = error * conf_now->s_pid_kp * (1.0 / 20.0);
	d_term = (error - pid->m_speed_prev_error) * (conf_now->s_pid_kd / dt) * (1.0 / 20.0);

	// Filter D
	ema_step(&pid->m_speed_d_filter, d_term, conf_now->s_pid_kd_filter);
	d_term = pid->m_speed_d_filter;

	// Store previous error
	pid->m_speed_prev_error = error;

	// Calculate output
	float output = p_term + pid->m_speed_i_term + d_term;
	utils_truncate_number_abs(&output, 1.0);

	// Integrator windup protection
	pid->m_speed_i_term += error * conf_now->s_pid_ki * dt * (1.0 / 20.0);
	utils_truncate_number_abs(&pid->m_speed_i_term, 1.0);

	if (conf_now->s_pid_ki < 1e-9) {
		pid->m_speed_i_term = 0.0;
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

	motor->m_iq_set = output * conf_now->lo_current_max;
}

#pragma GCC pop_options


// Single-turn angle difference keeping +pi exact. Operands lie in [-pi, 2*pi], so
// |a - b| <= 3*pi and one +/-2*pi wrap always brings diff into [-pi, pi] without any call.
static inline __attribute__((always_inline)) float hall_angle_difference(float a, float b, const foc_consts_t *fk) {
	float diff = a - b;
	if (UTILS_UNLIKELY(fabsf(diff) > fk->pi)) {
		diff += diff < 0.0f ? fk->two_pi : fk->neg_two_pi;
	}
	return diff;
}

// Cold hall->sensorless blend used only by foc_hall_invalid in flash; foc_correct_hall
// handles the valid blend inline with zero call overhead and already-loaded constants.
static __attribute__((noinline, cold)) FOC_NOIPA float foc_hall_invalid(
		motor_all_state_t *motor, float angle, float spd_abs) {
	const float angle_old = angle;
	// Invalid hall reading. Don't update angle.
	motor->m_ang_hall_int_prev = -1;

	// Also allow open loop in order to behave like normal sensorless
	// operation. Then the motor works even if the hall sensor cable
	// gets disconnected (when the sensor spacing is 120 degrees).
	if (motor->m_phase_observer_override && motor->m_state == MC_STATE_RUNNING) {
		angle = motor->m_phase_now_observer_override;
	}
	if (angle_old != angle) {
		// Same as utils_map(spd_abs, p_sl_rad_start, p_sl_rad_s, 1.0, 0.0) without the division
		const float weight_hall = (motor->p_sl_rad_s - spd_abs) * motor->p_sl_rad_span_inv;
		if (weight_hall <= 0.0f) {
			return angle_old;
		} else if (weight_hall < 1.0f) {
			const float pi = (float)M_PI;
			float diff = angle - angle_old;
			if (fabsf(diff) > pi) {
				diff += (diff < 0.0f) ? (float)(2.0 * M_PI) : (float)(-2.0 * M_PI);
			}
			angle = angle_old + weight_hall * diff;
			if (fabsf(angle) >= pi) {
				angle += (angle < 0.0f) ? (float)(2.0 * M_PI) : (float)(-2.0 * M_PI);
			}
		}
	}
	return angle;
}

FOC_ICODERAM float foc_correct_hall(float angle, float dt, motor_all_state_t *motor, int hall_val) {
	const foc_consts_t *fk = &g_foc_k;
	const mc_configuration *conf_now = motor->m_conf;
	float hall_dt_now = motor->m_hall_dt_diff_now + dt;
	motor->m_hall_dt_diff_now = hall_dt_now;

	const float sl_rad_s = motor->p_sl_rad_s;
	const float spd_abs = fabsf(motor->m_pll_speed);
	motor->m_using_hall = spd_abs < sl_rad_s;

	const int ang_hall_int = conf_now->foc_hall_table[hall_val];

	// Only override the observer if the hall sensor value is valid.
	if (UTILS_UNLIKELY(ang_hall_int >= 201)) {
		return foc_hall_invalid(motor, angle, spd_abs);
	}

	// Scale to the circle and convert to radians
	const float ang_hall_now = (float)ang_hall_int * fk->hall_scale;
	if (UTILS_UNLIKELY(ang_hall_int != motor->m_ang_hall_int_prev)) {
		const int prev = motor->m_ang_hall_int_prev;
		motor->m_ang_hall_int_prev = ang_hall_int;
		if (UTILS_UNLIKELY(prev < 0)) {
			motor->m_ang_hall = ang_hall_now;
		} else {
			int diff = ang_hall_int - prev;
			if (diff > 100) {
				diff -= 200;
			} else if (diff < -100) {
				diff += 200;
			}
			float dt_last = motor->m_hall_dt_diff_last;
			if (diff < 0 ? (dt_last < 0.0f) : (dt_last >= 0.0f)) {
				dt_last = (diff > 0) ? hall_dt_now : -hall_dt_now;
			} else {
				dt_last = -dt_last;
			}

			float rad_s = fk->hall_pi_3 / dt_last;
			// prev is in [0, 200] and diff in [-100, 100], so ang_avg is in [-50, 250]
			int ang_avg = prev + diff / 2;
			if (ang_avg >= 200) {
				ang_avg -= 200;
			}
			uint32_t zero_u = 0u;
			memcpy(&motor->m_hall_dt_diff_now, &zero_u, sizeof(zero_u));
			motor->m_hall_dt_diff_last = dt_last;
			motor->m_hall_rad_per_sec = rad_s;
			hall_dt_now = fk->zero;
			motor->m_ang_hall = (float)ang_avg * fk->hall_scale;
		}
	}

	const float rad_per_sec_hall = motor->m_hall_rad_per_sec;
	const float dt_last_abs = fabsf(motor->m_hall_dt_diff_last);
	const float dt_max = (hall_dt_now > dt_last_abs) ? hall_dt_now : dt_last_abs;
	const float rad_interp = motor->p_hall_interp_rad;

	// The hall speed in rad/s is (M_PI / 3.0) / dt_max. Comparing
	// that to rad_interp is done as below to avoid the division.
	float ang_hall = motor->m_ang_hall;
	if (fk->hall_pi_3 < rad_interp * dt_max) {
		// Don't interpolate on very low speed, just use the closest hall sensor.
		ang_hall = ang_hall_now;
	} else {
		// Interpolate
		float diff = hall_angle_difference(ang_hall, ang_hall_now, fk);
		if (fabsf(diff) < fk->hall_pi_6 || SIGN(diff) != SIGN(rad_per_sec_hall)) {
			ang_hall += rad_per_sec_hall * dt;
		} else {
			ang_hall -= diff * fk->hall_p01;
		}
	}

	const float pi = fk->pi;
	if (UTILS_UNLIKELY(fabsf(ang_hall) >= pi)) {
		ang_hall += ang_hall < 0.0f ? fk->two_pi : fk->neg_two_pi;
	}
	motor->m_ang_hall = ang_hall;

	// Limit hall sensor rate of change directly in rad/s (avoids RADPS->RPM->RADPS roundtrip).
	const float rad_abs_hall = fabsf(rad_per_sec_hall);
	const float rad_step = (rad_abs_hall > rad_interp) ? rad_abs_hall : rad_interp;
	const float angle_step = rad_step * dt * 1.5f;
	float ang_rl = motor->m_ang_hall_rate_limited;
	const float angle_diff = hall_angle_difference(ang_hall, ang_rl, fk);
	if (fabsf(angle_diff) < angle_step) {
		ang_rl = ang_hall;
	} else {
		ang_rl += angle_step * SIGN(angle_diff);
		if (UTILS_UNLIKELY(fabsf(ang_rl) >= pi)) {
			ang_rl += ang_rl < 0.0f ? fk->two_pi : fk->neg_two_pi;
		}
	}
	motor->m_ang_hall_rate_limited = ang_rl;

	if (spd_abs < sl_rad_s) {
		const float span_inv = motor->p_sl_rad_span_inv;
		if (UTILS_UNLIKELY(!(span_inv > 0.0f))) {
			return angle;
		}
		if (UTILS_UNLIKELY(spd_abs > motor->p_sl_rad_start)) {
			const float weight_hall = (sl_rad_s - spd_abs) * span_inv;
			if (UTILS_LIKELY(weight_hall < 1.0f)) {
				float diff = hall_angle_difference(ang_rl, angle, fk);
				angle += weight_hall * diff;
				if (UTILS_UNLIKELY(fabsf(angle) >= pi)) {
					angle += (angle < 0.0f) ? fk->two_pi :
							fk->neg_two_pi;
				}
				return angle;
			}
		}
		return ang_rl;
	}
	return angle;
}

// Cold multi-turn angle wrap by value (avoids taking the address of a register variable in callers).
// noinline + noipa ensures foc_norm_rad_wrap stays a zero-push pure leaf tail-calling this.
__attribute__((noinline, cold)) FOC_NOIPA float foc_norm_rad_slow(float a) {
	utils_norm_angle_rad_call(&a);
	return a;
}

__attribute__((noinline, cold)) FOC_NOIPA float foc_vbus_inv_slow(float v_bus) {
	return v_bus > 0.0f ? (1.0f / v_bus) : 0.0f;
}

// Single-turn angle wrap in RAM so inline call sites stay compact.
FOC_ICODERAM float foc_norm_rad_wrap(float a) {
	const foc_consts_t *fk = &g_foc_k;
	a += a < 0.0f ? fk->two_pi : fk->neg_two_pi;
	if (UTILS_UNLIKELY(fabsf(a) >= fk->pi)) {
		return foc_norm_rad_slow(a);
	}
	return a;
}

// Flash fallback for foc_svm_limit outside control_current (control_current uses foc_svm_apply_and_limit).
foc_vec2_t foc_svm_limit_clip(float alpha, float beta, float max_duty) {
	const foc_consts_t *fk = &g_foc_k;
	// The same centring as in foc_svm, with the phases relative to the middle of the period
	const float va_half_neg = alpha * fk->neg_inv_3;
	const float vbc_diff_half = beta * fk->one_by_sqrt3;
	const float va = -2.0f * va_half_neg;
	const float vbc_span = fabsf(vbc_diff_half);
	float middle = va;
	utils_truncate_number(&middle, va_half_neg - vbc_span, va_half_neg + vbc_span);
	const float offset = 0.5f * middle;

	float ua = va + offset;
	float ub = va_half_neg + vbc_diff_half + offset;
	float uc = va_half_neg - vbc_diff_half + offset;
	const float hi = 0.5f * max_duty;
	utils_truncate_number(&ua, -0.5f, hi);
	utils_truncate_number(&ub, -0.5f, hi);
	utils_truncate_number(&uc, -0.5f, hi);

	foc_vec2_t out = {
		ua - 0.5f * (ub + uc),
		fk->sqrt3_by_2 * (ub - uc),
	};
	return out;
}

void foc_svm_ram(float alpha, float beta, const motor_all_state_t *motor,
		uint32_t *tAout, uint32_t *tBout, uint32_t *tCout) {
	foc_svm(alpha, beta, motor, tAout, tBout, tCout);
}

static inline __attribute__((always_inline)) void foc_svm_write_tim(
		TIM_TypeDef *tim, uint32_t tA, uint32_t tB, uint32_t tC) {
#ifdef HW_HAS_DUAL_PARALLEL
	// Both bridges drive the same motor and must never differ
	(void)tim;
	foc_svm_write_one(TIM1, tA, tB, tC);
	foc_svm_write_one(TIM8, tA, tB, tC);
#else
	foc_svm_write_one(tim, tA, tB, tC);
#endif
}

FOC_ICODERAM void foc_svm_apply(float alpha, float beta, const motor_all_state_t *motor, TIM_TypeDef *tim) {
	const float va_half_neg = alpha * motor->p_svm_alpha_gain;
	const float vbc_diff_half = beta * motor->p_svm_beta_gain;
	const float va = -2.0f * va_half_neg;
	const float vbc_span = fabsf(vbc_diff_half);
	const float middle_min = va_half_neg - vbc_span;
	const float middle_max = va_half_neg + vbc_span;
	float middle = va;
	if (!(middle <= middle_max)) {
		middle = middle_max;
	}
	if (!(middle >= middle_min)) {
		middle = middle_min;
	}
	const float offset = motor->p_svm_half_top + 0.5f * middle;
	foc_svm_clamp_write_f(tim, &motor->p_svm_t_max,
			va + offset,
			va_half_neg + vbc_diff_half + offset,
			va_half_neg - vbc_diff_half + offset);
}

// Combined SVM compare write + hexagon-clipped modulation readout in one pass
// (eliminates the duplicate 3-phase centering/clamping of foc_svm_limit_clip when audio/HFI are off).
// Passing tim == NULL computes only the hexagon-clipped modulation (reusing this code for audio/HFI).
FOC_ICODERAM foc_vec2_t foc_svm_apply_and_limit(float alpha, float beta,
		const motor_all_state_t *motor, TIM_TypeDef *tim) {
	const foc_consts_t *fk = &g_foc_k;
	const float va_half_neg = alpha * fk->neg_inv_3;
	const float vbc_diff_half = beta * fk->one_by_sqrt3;
	const float va = -2.0f * va_half_neg;
	const float vbc_span = fabsf(vbc_diff_half);
	const float m_min = va_half_neg - vbc_span;
	const float m_max = va_half_neg + vbc_span;
	float middle, v_max, v_min;
	if (va > m_max) {
		middle = m_max; v_max = va; v_min = m_min;
	} else if (va < m_min) {
		middle = m_min; v_max = m_max; v_min = va;
	} else {
		middle = va; v_max = m_max; v_min = m_min;
	}
	// Shift by +0.5 once so duties lie in [0, 0.5 + hi]. Adding a common constant to
	// (ua, ub, uc) cancels identically in both ua - 0.5*(ub + uc) and (ub - uc).
	const float offset = 0.5f + 0.5f * middle;
	float ua = va + offset;
	float ub = va_half_neg + vbc_diff_half + offset;
	float uc = va_half_neg - vbc_diff_half + offset;
	const float hi = 0.5f * motor->m_conf->l_max_duty;

	// Because va + vb + vc = 0 and middle = -(v_min + v_max), min(u) - 0.5 = -(max(u) - 0.5).
	// Since hi <= 0.5, 0.5*(v_max - v_min) <= hi guarantees all three duties lie in [0, 0.5 + hi].
	// Reconstruct (alpha, beta) before timer writes so clipped/fk do not occupy callee-saved regs.
	if (!(0.5f * (v_max - v_min) <= hi)) {
		const float hi_u = 0.5f + hi;
		const float zero = fk->zero;
		if (!(ua >= zero)) ua = zero; else if (ua > hi_u) ua = hi_u;
		if (!(ub >= zero)) ub = zero; else if (ub > hi_u) ub = hi_u;
		if (!(uc >= zero)) uc = zero; else if (uc > hi_u) uc = hi_u;
		alpha = ua - 0.5f * (ub + uc);
		beta = fk->sqrt3_by_2 * (ub - uc);
	}

	if (UTILS_LIKELY(tim != NULL)) {
		const float top = 2.0f * motor->p_svm_half_top;
		int tA = (int)(ua * top);
		int tB = (int)(ub * top);
		int tC = (int)(uc * top);
		const int t_max = motor->p_svm_t_max;
		if (tA > t_max) tA = t_max;
		if (tB > t_max) tB = t_max;
		if (tC > t_max) tC = t_max;
		foc_svm_write_tim(tim, (uint32_t)tA, (uint32_t)tB, (uint32_t)tC);
	}

	foc_vec2_t out;
	out.a = alpha;
	out.b = beta;
	return out;
}

void foc_observer_update_legacy_call(float v_alpha, float v_beta, float i_alpha, float i_beta,
		float dt, observer_state *state, float *phase, motor_all_state_t *motor) {
	foc_observer_update_legacy(v_alpha, v_beta, i_alpha, i_beta, dt, state, phase, motor);
	// The voltage they integrate is centred on the current sample, which takes their angle half a period past it
	if (phase) {
		*phase -= 0.5f * dt * motor->m_pll_speed;
	}
}

// In flash: mutually exclusive with 1-DOF control (p_fw_enabled is false when 1-DOF is active).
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

/**
 * foc_svm clips a modulation request outside the hexagon, which gives a smaller fundamental
 * voltage than the request. Find the request that gives the fundamental voltage
 * fund * max_duty * v_bus / sqrt(3).
 *
 * @param fund
 * Fundamental voltage relative to the largest one without overmodulation, up to 1.1027
 * for six-step.
 *
 * @param max_duty
 * l_max_duty, which foc_svm also clips to.
 *
 * @return
 * The modulation request relative to the largest one without overmodulation.
 */
float foc_overmod_radius(float fund, float max_duty) {
	if (fund <= 1.0) {
		return 1.0;
	}

	// The clipping repeats every 120 degrees. It is not symmetric over 60 degrees when
	// max_duty is below 1, as foc_svm only clips the high side to it.
	const int points = 16;
	const float mod_lin = SQRT3_BY_2 * max_duty;
	float lo = 1.0;
	float hi = 20.0;

	for (int i = 0;i < 16;i++) {
		const float radius = 0.5 * (lo + hi);
		float fund_now = 0.0;

		for (int j = 0;j < points;j++) {
			float s, c;
			utils_fast_sincos_better(((float)j + 0.5) * (2.0 * M_PI / 3.0) / (float)points, &s, &c);
			float alpha = radius * mod_lin * c;
			float beta = radius * mod_lin * s;
			foc_svm_limit(&alpha, &beta, max_duty);
			fund_now += alpha * c + beta * s;
		}

		if (fund_now < fund * mod_lin * (float)points) {
			lo = radius;
		} else {
			hi = radius;
		}
	}

	return 0.5 * (lo + hi);
}

#pragma GCC push_options
#pragma GCC optimize ("Os")

// The values that follow foc_overmod_factor and l_max_duty, which can change without a reconfiguration
void foc_precalc_duty(motor_all_state_t *motor) {
	const mc_configuration *conf_now = motor->m_conf;
	const float overmod = fminf(conf_now->foc_overmod_factor, FOC_OVERMOD_MAX_CURRENT_CTRL);
	motor->p_overmod_radius = foc_overmod_radius(overmod, conf_now->l_max_duty);
	motor->p_overmod_radius_inv = 1.0f / motor->p_overmod_radius;
	motor->p_duty_norm = TWO_BY_SQRT3 / overmod;
	motor->p_1dof_radius = foc_overmod_radius(conf_now->foc_overmod_factor, conf_now->l_max_duty);
}

void foc_precalc_values(motor_all_state_t *motor) {
	const mc_configuration *conf_now = motor->m_conf;
	motor->p_lq = conf_now->foc_motor_l + conf_now->foc_motor_ld_lq_diff * 0.5;
	motor->p_ld = conf_now->foc_motor_l - conf_now->foc_motor_ld_lq_diff * 0.5;
	motor->p_inv_ld = 1.0 / motor->p_ld;
	motor->p_inv_ld_lq = (1.0 / motor->p_lq - motor->p_inv_ld);
	motor->p_v2_v3_inv_avg_half = (0.5 / motor->p_lq + 0.5 * motor->p_inv_ld) * 0.9; // With the 0.9 we undo the adjustment from the detection
	motor->m_observer_state.lambda_est = conf_now->foc_motor_flux_linkage;
	foc_precalc_duty(motor);
	motor->p_mtpa_gain = conf_now->foc_motor_ld_lq_diff != 0.0 ? 0.25 / conf_now->foc_motor_ld_lq_diff : 0.0;
	// Faster torque loops got unstable with the PWM delay in simulations
	motor->p_1dof_bandwidth = fminf(0.3 * conf_now->foc_current_kp / conf_now->foc_motor_l, 1000.0);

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

	// The duty cycle is written before the next timer update and held until the update after the
	// next control loop. With V7 sampling or interpolation the voltage changes every half PWM period.
	const float t_pwm = 2.0 / conf_now->foc_f_zv;
	motor->p_out_delay = t_pwm;
	if (conf_now->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL) {
		motor->p_out_delay = 0.75 * t_pwm;
	}
#ifdef HW_HAS_PHASE_SHUNTS
	if (conf_now->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		motor->p_out_delay = 0.75 * t_pwm;
	}
#endif

	motor->p_alpha_vdq = ema_alpha(VDQ_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_duty = ema_alpha(DUTY_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_v_bus = ema_alpha(V_BUS_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_mod_q = ema_alpha(MOD_Q_CUTOFF_HZ, motor->p_dt);
	motor->p_alpha_speed_fast = ema_alpha(SPEED_FAST_CUTOFF_HZ, motor->p_dt);
	// Limit delay through a rapid braking reversal. The previous
	// direction can persist in the speed estimate after zero speed.
	if (conf_now->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI) {
		motor->p_alpha_speed_fast = ema_alpha_tau(HFI_SAT_SPEED_TAU, motor->p_dt);
	}
	motor->p_alpha_speed_faster = ema_alpha(SPEED_FASTER_CUTOFF_HZ, motor->p_dt);

	// The values below replace divisions and other calculations in the interrupt. A division
	// takes 14 cycles on the Cortex-M4F.
	//
	// NOTE: Only use parameters that are always updated with mc_interface_set_configuration
	// here. Some parameters, such as the l_-limits, can be written directly to the active
	// configuration (e.g. conf-set in lispBM), which does not update these values. Values
	// that depend on those parameters belong in foc_precalc_live_values.
	motor->p_inv_ld_lq_inv = 1.0 / motor->p_inv_ld_lq;

	motor->p_dead = conf_now->foc_dt_us * 1e-6 * conf_now->foc_f_zv;
	motor->p_dead_a = motor->p_dead * (1.0 / 6.0);
	motor->p_dead_b = motor->p_dead * (0.5 * ONE_BY_SQRT3);
	motor->p_dead_ld = motor->p_dead > 0.0 ? motor->p_ld / (motor->p_dead * motor->p_dt) : 0.0;

	const float sl_rad = RPM2RADPS_f(conf_now->foc_sl_erpm);
	const float sl_rad_start = RPM2RADPS_f(conf_now->foc_sl_erpm_start);
	motor->p_sl_rad_s = sl_rad;
	motor->p_sl_rad_hi = sl_rad * 1.05f;
	motor->p_sl_rad_lo = sl_rad * 0.95f;
	motor->p_sl_rad_start = sl_rad_start;
	motor->p_sl_rad_span_inv = 1.0f / (sl_rad - sl_rad_start);
	motor->p_hall_interp_rad = RPM2RADPS_f(conf_now->foc_hall_interp_erpm);
	motor->p_pid_ang_div_active = conf_now->p_pid_ang_div <= 0.98 || conf_now->p_pid_ang_div >= 1.02;
	motor->p_pid_ang_div_inv = 1.0 / conf_now->p_pid_ang_div;

	// 1-DOF control replaces field weakening in the modes where it runs, and field weakening would
	// delay entering 1-DOF by keeping the current controllers away from the voltage limit.
	motor->p_fw_enabled = conf_now->foc_fw_current_max >= fmaxf(conf_now->cc_min_current, 0.001) &&
			conf_now->foc_1dof_mode == FOC_1DOF_MODE_OFF;
	// No division by zero when field weakening is off. The interrupt can see the flag
	// above updated before this.
	motor->p_fw_backoff_gain = motor->p_fw_enabled ?
			conf_now->foc_fw_backoff / conf_now->foc_fw_current_max : 0.0;
	motor->p_fw_ramp_rate = conf_now->foc_fw_current_max / conf_now->foc_fw_ramp_time;

	foc_precalc_live_values(motor);
	foc_flux_configure(motor);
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
	// Saturation model, see foc_sat_update. A current of 0 turns its term off, and an inductance of 0
	// takes that of foc_motor_l and foc_motor_ld_lq_diff.
	const float sat_lq0 = conf_now->foc_sat_lq0 > 1e-9 ? conf_now->foc_sat_lq0 : motor->p_lq;
	float sat_floor = conf_now->foc_sat_lq_floor;
	utils_truncate_number(&sat_floor, 0.0, 1.0);
	motor->p_sat_ll = sat_lq0 * sat_floor;
	motor->p_sat_l1 = sat_lq0 - motor->p_sat_ll;
	motor->p_sat_ld0 = conf_now->foc_sat_ld0 > 1e-9 ? conf_now->foc_sat_ld0 : motor->p_ld;
	const float sat_q = fabsf(conf_now->foc_sat_iq) > 0.01 ? 1.7320508 / fabsf(conf_now->foc_sat_iq) : 0.0;
	motor->p_sat_q = sat_q;
	motor->p_sat_qx = fabsf(conf_now->foc_sat_iqx) > 0.01 ? sat_q / conf_now->foc_sat_iqx : 0.0;
	motor->p_sat_x = fabsf(conf_now->foc_sat_ix) > 0.01 ? 1.0 / conf_now->foc_sat_ix : 0.0;
	motor->p_sat_xx = fabsf(conf_now->foc_sat_ixx) > 0.01 ?
			SIGN(conf_now->foc_sat_ixx) / SQ(conf_now->foc_sat_ixx) : 0.0;
	motor->p_sat_d = fabsf(conf_now->foc_sat_id) > 0.01 ? 1.0 / conf_now->foc_sat_id : 0.0;
	motor->p_sat_dd = fabsf(conf_now->foc_sat_idd) > 0.01 ?
			SIGN(conf_now->foc_sat_idd) / SQ(conf_now->foc_sat_idd) : 0.0;
	motor->p_cc_l_inv = (conf_now->foc_sat_comp_mode & SAT_COMP_CC_KP) && conf_now->foc_motor_l > 1e-9 &&
			motor->p_ld > 1e-9 ? 1.0 / conf_now->foc_motor_l : 0.0;
	motor->p_flux_linkage_inv = 1.0 / conf_now->foc_motor_flux_linkage;
	// A pickup angle error projects part of the magnet voltage onto d.
	// Allow for 20% of the EMF at the configured drive current.
	float inv_current = 1.f / MAX(1.f, conf_now->l_current_max);
	motor->p_flux_current_inv = inv_current;
	motor->p_flux_kp_per_rad = .20f * conf_now->foc_motor_flux_linkage * inv_current;
	foc_flux_follow_pm(&motor->m_flux, motor);
	const float l_diff = motor->p_lq - motor->p_ld;
	motor->p_1dof_mtpv_k = fabsf(l_diff) > 1e-9 ? l_diff * motor->p_flux_linkage_inv / motor->p_lq : 0.0;
	const float overmod_1dof = fmaxf(conf_now->foc_overmod_factor, 1.0f);
	const float vfund_scale = (float)ONE_BY_SQRT3 * conf_now->l_max_duty * overmod_1dof;
	motor->p_1dof_vfund_scale_inv = vfund_scale > 0.0f ? (1.0f / vfund_scale) : 0.0f;
	{
		foc_1dof_state *s1 = &motor->m_1dof;
		const float dt = motor->p_dt;
		s1->p_overmod = overmod_1dof;
		s1->p_vleave_scale = 0.95f * fminf(overmod_1dof, (float)FOC_OVERMOD_MAX_CURRENT_CTRL);
		s1->p_torque_alpha = fminf(1.0f, (float)(2.0 * M_PI * 500.0) * dt);
		s1->p_bw_dt = motor->p_1dof_bandwidth * dt;
		s1->p_02_dt = 0.2f * dt;
		s1->p_035_dt = 0.35f * dt;
		s1->p_3_dt = 3.0f * dt;
		s1->p_esc_filter = (float)(2.0 * M_PI * 10.0) * dt;
		s1->p_esc_trim_dt = (float)(0.05 * 2.0 * M_PI * 20.0 * (2.0 / 0.015)) * dt;
		s1->p_damp_ld = conf_now->foc_1dof_damping * motor->p_ld;
		s1->p_r_inv_ld_dt = conf_now->foc_motor_r * motor->p_inv_ld * dt;
		s1->p_ld_minus_lq = motor->p_ld - motor->p_lq;
	}
	const float enc_inv = conf_now->foc_encoder_inverted ? -1.0f : 1.0f;
	motor->p_enc_scale = enc_inv * conf_now->foc_encoder_ratio * (float)(1.0 / 360.0);
	// Add 2 whole turns so turns stays >= 0 before rounding into [-0.5, 0.5).
	motor->p_enc_ofs = ((conf_now->foc_encoder_inverted ? 360.0f * conf_now->foc_encoder_ratio : 0.0f) -
			conf_now->foc_encoder_offset) * (float)(1.0 / 360.0) + 2.0f;
#ifdef HW_HAS_PHASE_FILTERS
	{
		const float ph_scale = ((float)(VIN_R1 + VIN_R2) / (float)VIN_R2) * (float)ADC_VOLTS_PH_FACTOR;
		const float *ofs = conf_now->foc_offsets_voltage;
#ifdef HW_HAS_3_SHUNTS
		const float o0 = ofs[0], o1 = ofs[1], o2 = ofs[2];
#else
		const float o0 = ofs[0], o1 = ofs[2], o2 = ofs[1];
#endif
		motor->p_v_alpha_ofs = (ph_scale * (1.0f / 3.0f)) * (2.0f * o0 - o1 - o2);
		motor->p_v_beta_ofs  = (ph_scale * (float)ONE_BY_SQRT3) * (o1 - o2);
		const float pf_max = conf_now->foc_phase_filter_max_erpm;
		if (conf_now->foc_phase_filter_enable && pf_max > 0.0f) {
			motor->p_pf_max_rad = RPM2RADPS_f(pf_max);
			motor->p_pf_warmup_rad = RPM2RADPS_f(pf_max * 1.15f + 200.0f);
		} else {
			motor->p_pf_max_rad = 0.0f;
			motor->p_pf_warmup_rad = 0.0f;
		}
		const float pf_tol = conf_now->l_max_vin * 0.05f;
		motor->p_pf_tol_sq = pf_tol * pf_tol;
	}
#endif

	// Keep input-current trims bounded when limits shrink externally (also clamped on write).
	const float lo_max_abs = fabsf(conf_now->lo_current_max);
	const float lo_min_abs = fabsf(conf_now->lo_current_min);
	motor->p_current_max_abs = lo_max_abs > lo_min_abs ? lo_max_abs : lo_min_abs;
	utils_sys_lock_cnt();
	utils_truncate_number_abs(&motor->m_i_in_trim_max, 0.25f * fabsf(conf_now->lo_in_current_max));
	utils_truncate_number_abs(&motor->m_i_in_trim_min, 0.25f * fabsf(conf_now->lo_in_current_min));
	foc_precalc_svm(motor, motor->p_svm_top);
	utils_sys_unlock_cnt();
}

/**
 * Calculate the values for foc_svm. They depend on the top value of the PWM timer, so this
 * has to be called every time after that is changed. Call it with the system locked
 * (utils_sys_lock_cnt), as the interrupt must not see some of the values updated without
 * the others.
 *
 * @param top
 * The top value of the PWM timer (TIMx->ARR)
 */
void foc_precalc_svm(motor_all_state_t *motor, uint32_t top) {
	const mc_configuration *conf_now = motor->m_conf;

	motor->p_svm_top = top;
	motor->p_svm_half_top = 0.5f * (float)top;
	motor->p_svm_alpha_gain = (-1.0 / 3.0) * (float)top;
	motor->p_svm_beta_gain = ONE_BY_SQRT3 * (float)top;
	motor->p_svm_t_max = (float)top * (1.0 - (1.0 - conf_now->l_max_duty) * 0.5);
}

#pragma GCC pop_options
