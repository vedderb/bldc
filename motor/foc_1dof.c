/*
	Copyright 2026 Benjamin Vedder	benjamin@vedder.se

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
#include "conf_general.h"
#include "utils_math.h"
#include <math.h>

/*
 * 1-DOF control at the voltage limit. Only the angle of the voltage vector is left to control
 * there, so instead of two current controllers fighting over a saturated vector, one controller
 * sets that angle to reach the torque. The angle delta is measured from the q axis towards
 * negative d, so that delta > 0 gives positive iq in both directions of rotation.
 */

#define ESC_FREQ			20.0
#define ESC_AMPLITUDE		0.015
#define TORQUE_FILTER_FREQ	500.0
#define ESC_TRIM_RATE		(0.05 * 2.0 * M_PI * ESC_FREQ) // Well below the dither to average the gradient

// The voltage is applied p_out_delay after the currents are sampled, so it lags the current frame by
// this angle unless the output phase is advanced, which is only done with some encoders. Delta is the
// angle that is applied, as the torque estimate, the MTPV angle and the damping refer to that.
static float out_lag(motor_all_state_t *motor) {
	return motor->m_speed_est_fast * motor->p_out_delay - motor->m_phase_out_advance;
}

static void start(foc_1dof_state *st, float vd, float vq, float id, float iq, float speed, float lag) {
	const float s_w = SIGN(speed);
	st->delta = utils_fast_atan2(-s_w * vd, s_w * vq) - lag;
	st->delta_out = st->delta;
	st->i_trim = 0.0;
	st->i_abs_filter = sqrtf(SQ(id) + SQ(iq));
	st->i_hp = 0.0;
	st->i_damp = 0.0;
	float s, c;
	utils_fast_sincos_better(st->delta, &s, &c);
	const float v = sqrtf(SQ(vd) + SQ(vq));
	st->i_proj_last = id * c + iq * s;
	st->vd_last = -s_w * v * s;
	st->vq_last = s_w * v * c;
	st->torque_est = NAN;
	st->esc_phase = 0.0;
	st->esc_torque_lp = NAN;
	st->esc_grad = 0.0;
	st->at_limit = false;
}

/*
 * One step of the 1-DOF controller. torque_set is the torque divided by 1.5 * pole pairs, v_fund
 * the fundamental voltage that is applied and v_out the request, which is larger with overmodulation.
 */
static void run(motor_all_state_t *motor, float dt, float torque_set, float v_fund, float v_out, float inv_speed) {
	foc_1dof_state *st = &motor->m_1dof;
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf = motor->m_conf;
	const float r = conf->foc_motor_r;
	const float ld = motor->p_ld;
	const float lq = motor->p_lq;
	const float lambda = conf->foc_motor_flux_linkage;
	const float id = state_m->id;
	const float iq = state_m->iq;
	const float speed = motor->m_speed_est_fast;
	const float s_w = SIGN(speed);
	const float psi_eff = v_fund * fabsf(inv_speed);
	const float inv_psi_eff = 1.0 / psi_eff;

	// The cross product of flux and current gives the torque without depending on the
	// angle estimate.
	const float psi_d = (st->vq_last - r * iq) * inv_speed;
	const float psi_q = -(st->vd_last - r * id) * inv_speed;
	const float torque_now = psi_d * iq - psi_q * id;
	if (isnan(st->torque_est)) {
		st->torque_est = torque_now;
	}
	st->torque_est += MIN(1.0, 2.0 * M_PI * TORQUE_FILTER_FREQ * dt) * (torque_now - st->torque_est);

	// Gains from the slope of the torque and the current over delta near delta = 0. The
	// bandwidth must stay well below the stator resonance at the electrical frequency.
	const float bw = MIN(motor->p_1dof_bandwidth, 0.2 * fabsf(speed));
	const float k_slope = lq * inv_psi_eff * motor->p_flux_linkage_inv;
	const float k_torque = bw * k_slope;
	// Half the bandwidth, as saturation lowers lq at the current limit and raises the gain of this loop.
	const float k_current = 0.5 * bw * lq * inv_psi_eff;

	// MTPV angle of the model without resistance
	float lim = M_PI / 2.0;
	const float l_diff = lq - ld;
	if (fabsf(l_diff) > 1e-9) {
		const float a = lambda * lq;
		float c = (a - sqrtf(SQ(a) + 8.0 * SQ(l_diff * psi_eff))) / (4.0 * l_diff * psi_eff);
		utils_truncate_number(&c, -1.0, 1.0);
		lim = utils_fast_acos(c);
	}

	switch (conf->foc_1dof_mode) {
	case FOC_1DOF_MODE_MTPV_FLUX:
		// Slope of the torque over the flux angle, which is delta. Zero at MTPV.
		if (st->at_limit) {
			const float slope = (SQ(psi_d) * ld + SQ(psi_q) * lq) / (ld * lq) - (psi_d * id + psi_q * iq);
			st->lim_trim += 0.2 * k_torque * slope * dt;
		}
		break;

	case FOC_1DOF_MODE_MTPV_ESC:
		if (st->at_limit) {
			if (isnan(st->esc_torque_lp)) {
				st->esc_torque_lp = st->torque_est;
			}

			st->esc_phase += 2.0 * M_PI * ESC_FREQ * dt;
			if (st->esc_phase > M_PI) {
				st->esc_phase -= 2.0 * M_PI;
			}
			float s, c;
			utils_fast_sincos_better(st->esc_phase, &s, &c);

			st->esc_torque_lp += 2.0 * M_PI * 0.5 * ESC_FREQ * dt * (st->torque_est - st->esc_torque_lp);
			// The dither moves the magnitude of delta, so the sign of delta gives the direction of the torque
			const float grad = SIGN(st->delta) * (st->torque_est - st->esc_torque_lp) * s * (2.0 / ESC_AMPLITUDE);
			st->esc_grad += 2.0 * M_PI * 0.5 * ESC_FREQ * dt * (grad - st->esc_grad);
			st->lim_trim += ESC_TRIM_RATE * k_slope * st->esc_grad * dt;
			lim += ESC_AMPLITUDE * s;
		}
		break;

	default:
		break;
	}

	utils_truncate_number(&st->lim_trim, -0.35, 0.25);
	if (conf->foc_1dof_mode == FOC_1DOF_MODE_MTPV_MODEL) {
		lim -= DEG2RAD_f(conf->foc_1dof_angle_margin);
	} else {
		lim += st->lim_trim;
	}

	// Measured current, so that the limit does not depend on the angle estimate or saturation.
	// Filtered, as reacting to the oscillation of the current at the electrical frequency excites it.
	const float i_max = fabsf(utils_max_abs(conf->lo_current_max, conf->lo_current_min));
	st->i_abs_filter += MIN(1.0, bw * dt) * (state_m->i_abs - st->i_abs_filter);
	// The field weakening current beyond MTPA is limited as with the current controllers, as
	// otherwise the speed would rise until the current limit without load.
	const float i_err = MAX(st->i_abs_filter - i_max, st->id_set - conf->foc_fw_current_max - state_m->id_filter);
	// The limit can go past delta = 0, as without load the field weakening limit is close
	// to delta = 0 and an angle error of the observer can leave torque there. Near six-step the speed then
	// rose until id was far beyond the limit. Only as far as there is torque, as when the motor is driven
	// above the limit, braking only adds current.
	const float s_t = SIGN(torque_set);
	float trim_step = k_current * i_err * dt;
	if (st->i_trim > lim && s_t * st->torque_est <= 0.0) {
		trim_step = -fabsf(trim_step);
	}
	st->i_trim += trim_step;
	// Keep the limit just above delta, as otherwise the trim has to wind through the gap from the MTPV angle
	// before limiting anything. That gap is large on motors that reach the current limit far below MTPV.
	utils_truncate_number(&st->i_trim, MAX(0.0, lim - fabsf(st->delta) - 0.05), lim + 0.2);
	// Proportional part, as without load the limit acts through the speed of the motor, which makes the
	// integral alone oscillate. Limited, as large steps at the late exit with saturation give current peaks.
	float i_prop = 0.5 * lq * inv_psi_eff * i_err;
	utils_truncate_number(&i_prop, 0.0, 0.05);
	const float lim_mtpv = lim;
	lim -= st->i_trim + i_prop;

	// Only the side of the torque is limited, as delta moves away from the other side
	st->delta += k_torque * (torque_set - st->torque_est) * dt;
	if (s_t > 0.0) {
		utils_truncate_number(&st->delta, -lim_mtpv, lim);
	} else {
		utils_truncate_number(&st->delta, -lim, lim_mtpv);
	}
	st->at_limit = s_t * st->delta >= lim && (torque_set - st->torque_est) * st->delta > 0.0;

	// The stator poles are lightly damped at the voltage limit. A change of delta moves the
	// voltage along -(cos(delta), sin(delta)), so feedback of the high-passed current in that
	// direction acts like a resistance there without changing the steady state.
	float s, c;
	utils_fast_sincos_better(st->delta, &s, &c);
	const float i_proj = id * c + iq * s;
	const float w_hp = MAX(0.35 * fabsf(speed), r / ld);
	st->i_hp = (st->i_hp + i_proj - st->i_proj_last) / (1.0 + w_hp * dt);
	st->i_proj_last = i_proj;
	// Low-passed, as with overmodulation the current has a harmonic at six times the electrical frequency,
	// which comes back delayed through the damping. That gives a mean torque that can hold the speed above
	// the field weakening limit.
	st->i_damp += MIN(1.0, 3.0 * fabsf(speed) * dt) * (st->i_hp - st->i_damp);
	float damp = s_w * conf->foc_1dof_damping * ld * inv_psi_eff * st->i_damp;
	utils_truncate_number_abs(&damp, 0.2);
	st->delta_out = st->delta + damp;

	// Rotated by damp with a series instead of another sincos, which is accurate to 1e-4 up to the clamp
	const float damp_sq = SQ(damp);
	const float c_damp = 1.0 - 0.5 * damp_sq;
	const float s_damp = damp * (1.0 - damp_sq * (1.0 / 6.0));
	const float s_out = s * c_damp + c * s_damp;
	const float c_out = c * c_damp - s * s_damp;
	st->vd_last = -s_w * v_fund * s_out;
	st->vq_last = s_w * v_fund * c_out;

	// Rotated by the lag with a series instead of another sincos. The error is below 0.1 % up to
	// 0.7 rad, which is 100k ERPM at 15 kHz.
	const float lag = out_lag(motor);
	const float lag_sq = SQ(lag);
	const float c_lag = 1.0 - 0.5 * lag_sq * (1.0 - lag_sq * (1.0 / 12.0));
	const float s_lag = lag * (1.0 - lag_sq * (1.0 / 6.0));
	state_m->vd = -s_w * v_out * (s_out * c_lag + c_out * s_lag);
	state_m->vq = s_w * v_out * (c_out * c_lag - s_out * s_lag);
}

// In flash, as the code is too large for the RAM that is left. It only runs with a 1-DOF mode
// selected, so the control loop is slower only then.
static __attribute__((noinline)) bool update(motor_all_state_t *motor, float dt, float v_lin) {
	foc_1dof_state *st = &motor->m_1dof;
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf = motor->m_conf;

	const float speed = motor->m_speed_est_fast;
	const float overmod = MAX(conf->foc_overmod_factor, 1.0);
	// max_v_mag is the limit of the current controllers. Their request is clipped with overmodulation.
	const float max_v_mag = v_lin * motor->p_overmod_radius;
	const float v_fund_cc = v_lin * MIN(overmod, FOC_OVERMOD_MAX_CURRENT_CTRL);

	// The flux estimate divides by the speed, and at low back-EMF there is voltage left anyway.
	// The duty cycle modes set the voltage directly. Braking and speed control below their minimum
	// speed set the voltage to 0, where the model would divide by it.
	const mc_control_mode mode = motor->m_control_mode;
	const bool allowed = conf->foc_1dof_mode != FOC_1DOF_MODE_OFF && !motor->m_cc_was_hfi &&
			!motor->m_phase_override && v_lin > 0.0 && fabsf(speed) * conf->foc_motor_flux_linkage > 0.5 * v_lin &&
			(mode == CONTROL_MODE_CURRENT || mode == CONTROL_MODE_CURRENT_BRAKE ||
					mode == CONTROL_MODE_SPEED || mode == CONTROL_MODE_POS);

	if (!st->active && !allowed) {
		st->cnt = 0;
		return false;
	}

	// The same current limits as for the current controllers, without field weakening
	float iq_set = st->iq_set;
	if (speed > 0.0) {
		utils_truncate_number(&iq_set, conf->lo_current_min, conf->lo_current_max);
	} else {
		utils_truncate_number(&iq_set, -conf->lo_current_max, -conf->lo_current_min);
	}

	const float torque_mtpa = conf->foc_motor_flux_linkage * iq_set +
			(motor->p_ld - motor->p_lq) * st->id_set * iq_set;

	// Battery current limit from the power balance v_bus * i_in = 1.5 * (r * |i|^2 + speed * torque).
	// That is also what the battery current estimate from the modulation gives. The limit of the
	// current controllers on iq * mod_q leaves out the d axis current, which is large here.
	const float p_loss = conf->foc_motor_r * SQ(state_m->i_abs_filter);
	const float inv_speed = 1.0 / speed;
	const float torque_a = (conf->lo_in_current_max * state_m->v_bus * (1.0 / 1.5) - p_loss) * inv_speed;
	const float torque_b = (conf->lo_in_current_min * state_m->v_bus * (1.0 / 1.5) - p_loss) * inv_speed;
	float torque_set = torque_mtpa;
	utils_truncate_number(&torque_set, MIN(torque_a, torque_b), MAX(torque_a, torque_b));

	// Voltage for the MTPA currents of the torque. When the battery current limits the torque, the
	// currents are scaled down as along the MTPA curve at low current, as the current controllers
	// then have voltage left. Entering and leaving at different values of the voltage avoids switching
	// back and forth, as it is still at the limit right after leaving.
	const float k = fabsf(torque_mtpa) > 1e-6 ? torque_set / torque_mtpa : 1.0;
	const float id_mtpa = st->id_set * SQ(k);
	const float iq_mtpa = iq_set * k;
	const float vd_mtpa = conf->foc_motor_r * id_mtpa - speed * motor->p_lq * iq_mtpa;
	const float vq_mtpa = conf->foc_motor_r * iq_mtpa + speed * (motor->p_ld * id_mtpa + conf->foc_motor_flux_linkage);
	const float v_mtpa_sq = SQ(vd_mtpa) + SQ(vq_mtpa);

	// Only when motoring, as braking in 1-DOF diverged on hardware, while the current controllers can brake
	// at the voltage limit. Leaving at once, as the torque request is not noisy as the voltage is.
	const bool motoring = torque_set * speed > 0.0;
	if (st->active) {
		st->cnt = (!allowed || v_mtpa_sq < SQ(0.95 * v_fund_cc)) ? st->cnt + 1 : 0;
		if (st->cnt >= 8 || !motoring || v_lin <= 0.0) {
			// The current controllers continue from the last voltage angle
			float s, c;
			utils_fast_sincos_better(st->delta_out + out_lag(motor), &s, &c);
			state_m->vd_int = -SIGN(speed) * max_v_mag * s;
			state_m->vq_int = SIGN(speed) * max_v_mag * c;
			// Field weakening continues from the d axis current of 1-DOF, as it was held at 0 there. Ramping
			// up from 0 after leaving gave a current spike when braking at high speed.
			motor->m_i_fw_set = MIN(MAX(-state_m->id_filter, 0.0), conf->foc_fw_current_max);
			st->active = false;
			st->cnt = 0;
			return false;
		}
	} else {
		// The integrators wind up to the voltage limit when the current controllers saturate
		const float v_int_sq = SQ(state_m->vd_int) + SQ(state_m->vq_int);
		st->cnt = (motoring && v_int_sq >= SQ(0.98 * max_v_mag) && v_mtpa_sq >= SQ(0.97 * v_fund_cc)) ? st->cnt + 1 : 0;
		if (st->cnt < 8) {
			return false;
		}

		const float scale = v_fund_cc / sqrtf(v_int_sq);
		start(st, state_m->vd_int * scale, state_m->vq_int * scale, state_m->id, state_m->iq, speed, out_lag(motor));
		st->active = true;
		st->cnt = 0;
	}

	run(motor, dt, torque_set, v_lin * overmod, v_lin * motor->p_1dof_radius, inv_speed);
	return true;
}

/**
 * Run 1-DOF control instead of the current controllers when they have saturated at the
 * voltage limit. Call it before the current controllers.
 *
 * @param v_lin
 * Voltage limit without overmodulation, see control_current.
 *
 * @return
 * True if 1-DOF control has set vd and vq, false if the current controllers should run.
 */
FOC_ICODERAM bool foc_1dof_update(motor_all_state_t *motor, float dt, float v_lin) {
	if (motor->m_conf->foc_1dof_mode == FOC_1DOF_MODE_OFF && !motor->m_1dof.active) {
		return false;
	}

	return update(motor, dt, v_lin);
}
