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

/*
 * The constants of the control step that do not fit into an instruction. The step runs from flash, as
 * the code is too large for the RAM that is left, and there a constant in a literal pool has to wait
 * for the flash whenever it is not in the cache of 8 lines. That took about 80 cycles of the step on
 * the STM32F405, so they are loaded from this table in RAM instead.
 */
typedef struct {
	float zero;
	float pi;
	float pi_half;
	float one_sixth;
	float one_24th;
	float in_to_p; // 1 / 1.5, battery current to power per volt
	float overmod_max_cc;
	float v_leave; // Part of the voltage limit below which the MTPA voltage leaves 1-DOF control
	float w_hp; // High-pass of the damping, in parts of the speed
	float bw_max; // Bandwidth limit, in parts of the speed
	float torque_filter; // 2 * pi * TORQUE_FILTER_FREQ
	float deg_to_rad;
	float lim_trim_min;
	float flux_gain;
	float esc_filter; // 2 * pi * ESC_FREQ / 2
	float esc_amplitude;
	float esc_grad_gain; // 2 / ESC_AMPLITUDE
	float esc_trim_gain; // ESC_TRIM_RATE / esc_filter
	float i_trim_margin;
	float i_trim_max;
	float damp_max;
	float sin_a; // utils_fast_sincos_better
	float sin_b;
	float sin_c;
	float sin_d;
	float mtpv_t; // See mtpv_fit
	float mtpv[6];
} foc_1dof_consts;

static foc_1dof_consts m_consts = {
	.zero = 0.0,
	.pi = M_PI,
	.pi_half = M_PI / 2.0,
	.one_sixth = 1.0 / 6.0,
	.one_24th = 1.0 / 24.0,
	.in_to_p = 1.0 / 1.5,
	.overmod_max_cc = FOC_OVERMOD_MAX_CURRENT_CTRL,
	.v_leave = 0.95,
	.w_hp = 0.35,
	.bw_max = 0.2,
	.torque_filter = 2.0 * M_PI * TORQUE_FILTER_FREQ,
	.deg_to_rad = M_PI / 180.0,
	.lim_trim_min = -0.35,
	.flux_gain = 0.2,
	.esc_filter = 2.0 * M_PI * 0.5 * ESC_FREQ,
	.esc_amplitude = ESC_AMPLITUDE,
	.esc_grad_gain = 2.0 / ESC_AMPLITUDE,
	.esc_trim_gain = ESC_TRIM_RATE / (2.0 * M_PI * 0.5 * ESC_FREQ),
	.i_trim_margin = 0.05,
	.i_trim_max = 0.2,
	.damp_max = 0.2,
	.sin_a = 1.27323954,
	.sin_b = 0.405284735,
	.sin_c = 0.775,
	.sin_d = 0.225,
	.mtpv_t = 0.305,
	.mtpv = {0.30179659, 0.37565446, -0.25345924, 1.72651589, -2.15580869, 0.79074371},
};

// The table is read through this pointer. The empty assembly hides where it points from the compiler,
// which would otherwise copy the constants that are used into literal pools.
static inline const foc_1dof_consts *consts(void) {
	const foc_1dof_consts *k = &m_consts;
	__asm__("" : "+r"(k));
	return k;
}

// The voltage is applied p_out_delay after the currents are sampled, so it lags the current frame by
// this angle unless the output phase is advanced, which is only done with some encoders. Delta is the
// angle that is applied, as the torque estimate, the MTPV angle and the damping refer to that.
static inline float out_lag(const motor_all_state_t *motor) {
	return motor->m_speed_est_fast * motor->p_out_delay - motor->m_phase_out_advance;
}

// The duty cycle modes set the voltage directly
static inline bool mode_allowed(mc_control_mode mode) {
	return mode == CONTROL_MODE_CURRENT || mode == CONTROL_MODE_CURRENT_BRAKE ||
			mode == CONTROL_MODE_SPEED || mode == CONTROL_MODE_POS;
}

// The sine of utils_fast_sincos_better, with the constants from the table. For -pi to pi.
static inline float sin_fast(const foc_1dof_consts *k, float angle) {
	const float s = angle * (k->sin_a - k->sin_b * fabsf(angle));
	return s * (k->sin_c + k->sin_d * fabsf(s));
}

/*
 * How far the MTPV angle of the model without resistance is from pi / 2. The angle is
 * acos((a - sqrt(a^2 + 8 * x^2)) / (4 * x)) with a = lambda * lq and x = (lq - ld) * psi. With
 * t = |x| / a that is pi / 2 + asin(2 * t / (1 + sqrt(1 + 8 * t^2))) for x > 0 and pi / 2 minus the
 * asin for x < 0. This is a fit of the asin in w = t / (mtpv_t + t), which goes from 0 to 1
 * for all t. The error is below 5e-5 rad, which is less than that of utils_fast_acos.
 */
static inline float mtpv_fit(const foc_1dof_consts *k, float w) {
	return w * (k->mtpv[0] + w * (k->mtpv[1] + w * (k->mtpv[2] + w * (k->mtpv[3] + w * (k->mtpv[4] + w * k->mtpv[5])))));
}

/*
 * The torque that is requested, as the power p_mtpa = speed * torque. The torque is divided by
 * 1.5 * pole pairs. Returns the power with the battery current limit, which is not above 0 when it
 * is not motoring. iq_set is the current with its limits.
 */
static inline float power_set(const motor_all_state_t *motor, const foc_1dof_consts *k, float *iq_set, float *p_mtpa) {
	const foc_1dof_state *st = &motor->m_1dof;
	const mc_configuration *conf = motor->m_conf;
	const float speed = motor->m_speed_est_fast;

	// The same current limits as for the current controllers, without field weakening
	float iq = st->iq_set;
	if (speed > 0.0) {
		utils_truncate_number(&iq, conf->lo_current_min, conf->lo_current_max);
	} else if (speed < 0.0) {
		utils_truncate_number(&iq, -conf->lo_current_max, -conf->lo_current_min);
	} else {
		return 0.0;
	}
	*iq_set = iq;

	const float p = speed * iq * (conf->foc_motor_flux_linkage + (motor->p_ld - motor->p_lq) * st->id_set);
	*p_mtpa = p;

	// Braking, which the battery current limit does not turn into motoring
	if (p <= 0.0 && conf->lo_in_current_min <= 0.0) {
		return 0.0;
	}

	// Battery current limit from the power balance v_bus * i_in = 1.5 * (r * |i|^2 + speed * torque).
	// That is also what the battery current estimate from the modulation gives. The limit of the
	// current controllers on iq * mod_q leaves out the d axis current, which is large here.
	const float p_loss = conf->foc_motor_r * SQ(motor->m_motor_state.i_abs_filter);
	const float p_max = conf->lo_in_current_max * motor->m_motor_state.v_bus * k->in_to_p - p_loss;
	if (p > p_max) {
		return p_max;
	}
	const float p_min = conf->lo_in_current_min * motor->m_motor_state.v_bus * k->in_to_p - p_loss;
	return UTILS_UNLIKELY(p < p_min) ? p_min : p;
}

/*
 * Whether the voltage for the MTPA currents of the torque is below v. When the battery current limits
 * the power to p_set, the currents are scaled down as along the MTPA curve at low current, as the
 * current controllers then have voltage left. That scales iq by k = p_set / p_mtpa and id by k^2.
 * Both sides are multiplied by p_mtpa^2 instead, which saves the division.
 */
static inline bool v_mtpa_below(const motor_all_state_t *motor, float iq_set, float p_mtpa, float p_set, float v) {
	const mc_configuration *conf = motor->m_conf;
	const float speed = motor->m_speed_est_fast;
	float id = motor->m_1dof.id_set;
	float iq = iq_set;
	float lambda = conf->foc_motor_flux_linkage;

	if (p_set != p_mtpa && fabsf(p_mtpa) > 1e-6) {
		id *= SQ(p_set);
		iq *= p_set * p_mtpa;
		lambda *= SQ(p_mtpa);
		v *= SQ(p_mtpa);
	}

	const float vd = conf->foc_motor_r * id - speed * motor->p_lq * iq;
	const float vq = conf->foc_motor_r * iq + speed * (motor->p_ld * id + lambda);
	return SQ(vd) + SQ(vq) < SQ(v);
}

// (vd, vq) is the voltage of the current controllers, which continues with the length v
static __attribute__((noinline)) void start(motor_all_state_t *motor, float vd, float vq, float v) {
	foc_1dof_state *st = &motor->m_1dof;
	const motor_state_t *state_m = &motor->m_motor_state;
	const float s_w = SIGN(motor->m_speed_est_fast);
	st->delta = utils_fast_atan2(-s_w * vd, s_w * vq) - out_lag(motor);
	st->delta_out = st->delta;
	st->i_trim = 0.0;
	st->i_abs_filter = state_m->i_abs;
	st->i_hp = 0.0;
	st->i_damp = 0.0;
	float s, c;
	utils_fast_sincos_better(st->delta, &s, &c);
	st->i_proj_last = state_m->id * c + state_m->iq * s;
	st->vd_last = -s_w * v * s;
	st->vq_last = s_w * v * c;
	st->torque_est = NAN;
	st->esc_phase = 0.0;
	st->esc_torque_lp = NAN;
	st->esc_grad = 0.0;
	st->at_limit = false;
	st->active = true;
	st->cnt = 0;
}

// Back to the current controllers. Returns false, as foc_1dof_update does then.
static __attribute__((noinline)) bool leave(motor_all_state_t *motor, float v_lin) {
	foc_1dof_state *st = &motor->m_1dof;
	motor_state_t *state_m = &motor->m_motor_state;
	const float speed = motor->m_speed_est_fast;

	// The current controllers continue from the last voltage angle. max_v_mag is their limit.
	const float max_v_mag = v_lin * motor->p_overmod_radius;
	float s, c;
	utils_fast_sincos_better(st->delta_out + out_lag(motor), &s, &c);
	state_m->vd_int = -SIGN(speed) * max_v_mag * s;
	state_m->vq_int = SIGN(speed) * max_v_mag * c;
	// Field weakening continues from the d axis current of 1-DOF, as it was held at 0 there. Ramping
	// up from 0 after leaving gave a current spike when braking at high speed.
	motor->m_i_fw_set = MIN(MAX(-state_m->id_filter, 0.0), motor->m_conf->foc_fw_current_max);
	st->active = false;
	st->cnt = 0;
	return false;
}

/**
 * One step of 1-DOF control, for foc_1dof_update when it is active. Leaves when it is no longer needed.
 */
bool foc_1dof_run(motor_all_state_t *motor, float dt, float v_lin, float *voltage_normalize) {
	foc_1dof_state *st = &motor->m_1dof;
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf = motor->m_conf;
	const foc_1dof_consts *k = consts();

	const float speed = motor->m_speed_est_fast;
	const float speed_abs = fabsf(speed);
	const float r = conf->foc_motor_r;
	const float ld = motor->p_ld;
	const float lq = motor->p_lq;
	const float lambda = conf->foc_motor_flux_linkage;
	const float id_set = st->id_set;

	// Only when motoring, as braking in 1-DOF diverged on hardware, while the current controllers can brake
	// at the voltage limit. Leaving at once, as the torque request is not noisy as the voltage is. Braking and
	// speed control below their minimum speed set the voltage to 0, where the model would divide by it.
	float iq_set, p_mtpa;
	const float p_set = power_set(motor, k, &iq_set, &p_mtpa);
	if (UTILS_UNLIKELY(!(p_set > 0.0) || !(v_lin > 0.0))) {
		return leave(motor, v_lin);
	}

	// Leaving when the MTPA currents of the torque need less than the voltage that the current
	// controllers have, or at low back-EMF, as the flux estimate divides by the speed and there is voltage
	// left anyway. That is lower than for entering, as the voltage is still at the limit right after leaving.
	const float overmod = MAX(conf->foc_overmod_factor, 1.0);
	const float v_leave = k->v_leave * v_lin * MIN(overmod, k->overmod_max_cc);
	bool stay = conf->foc_1dof_mode != FOC_1DOF_MODE_OFF && !motor->m_cc_was_hfi &&
			!motor->m_phase_override && mode_allowed(motor->m_control_mode);
	// Most of the time the back-EMF part of the q axis voltage alone is above v_leave, which is above
	// half the voltage limit. With id_set <= 0 the scaling for the battery current limit only raises it,
	// and r * iq adds to it when motoring, so that the rest does not have to be calculated then.
	if (stay && !(id_set <= 0.0 && p_set <= p_mtpa && iq_set * speed > 0.0 &&
			speed_abs * (ld * id_set + lambda) > v_leave)) {
		stay = speed_abs * lambda > 0.5 * v_lin && !v_mtpa_below(motor, iq_set, p_mtpa, p_set, v_leave);
	}

	if (UTILS_LIKELY(stay)) {
		st->cnt = 0;
	} else if (++st->cnt >= 8) {
		return leave(motor, v_lin);
	}

	// v_fund is the fundamental voltage that is applied and v_out the request, which is larger
	// with overmodulation
	const float v_fund = v_lin * overmod;
	const float v_out = v_lin * motor->p_1dof_radius;
	const float v_bus = state_m->v_bus;
	// High-pass of the damping below
	const float hp_div = 1.0 + MAX(k->w_hp * speed_abs, r * motor->p_inv_ld) * dt;

	// The reciprocals of all that is divided by, with one division, as that takes 14 cycles and a
	// multiplication one. Each one is the reciprocal of the product times the others.
	const float bus_speed = v_bus * speed;
	const float bus_speed_fund = bus_speed * v_fund;
	const float all = bus_speed_fund * hp_div;
	float inv; // 1.0 / all

	// MTPV angle of the model without resistance, see mtpv_fit
	float lim = k->pi_half;
	const float mtpv_k = motor->p_1dof_mtpv_k;
	if (mtpv_k != 0.0) {
		// t of the fit times speed_abs, as the flux is v_fund / speed_abs. The divisor of w is
		// one more of the reciprocals.
		const float t_speed = fabsf(mtpv_k) * v_fund;
		const float w_div = k->mtpv_t * speed_abs + t_speed;
		const float inv_all = 1.0 / (all * w_div);
		inv = inv_all * w_div;
		const float lim_diff = mtpv_fit(k, t_speed * (inv_all * all));
		lim += mtpv_k > 0.0 ? lim_diff : -lim_diff;
	} else {
		inv = 1.0 / all;
	}
	const float inv_hp_div = inv * bus_speed_fund;
	const float inv_bus_speed_fund = inv * hp_div;
	const float inv_v_fund = inv_bus_speed_fund * bus_speed;
	const float inv_bus_speed = inv_bus_speed_fund * v_fund;
	const float inv_speed = inv_bus_speed * v_bus;
	*voltage_normalize = 1.5 * (inv_bus_speed * speed);

	const float torque_set = p_set != p_mtpa ? p_set * inv_speed : p_mtpa * inv_speed;
	const float id = state_m->id;
	const float iq = state_m->iq;
	const float inv_psi_eff = speed_abs * inv_v_fund;

	// The cross product of flux and current gives the torque without depending on the
	// angle estimate. The flux is psi_d = eq / speed and psi_q = -ed / speed.
	const float ed = st->vd_last - r * id;
	const float eq = st->vq_last - r * iq;
	const float torque_now = (eq * iq + ed * id) * inv_speed;
	float torque_est = st->torque_est;
	if (UTILS_UNLIKELY(isnan(torque_est))) {
		torque_est = torque_now;
	}
	torque_est += MIN(1.0, k->torque_filter * dt) * (torque_now - torque_est);
	st->torque_est = torque_est;

	// Gains from the slope of the torque and the current over delta near delta = 0. The
	// bandwidth must stay well below the stator resonance at the electrical frequency.
	const float bw_dt = MIN(motor->p_1dof_bandwidth, k->bw_max * speed_abs) * dt;
	const float lq_by_psi = lq * inv_psi_eff;
	const float k_slope = lq_by_psi * motor->p_flux_linkage_inv;
	const float k_torque_dt = bw_dt * k_slope;
	// Half the bandwidth, as saturation lowers lq at the current limit and raises the gain of this loop.
	const float k_current_dt = bw_dt * (0.5 * lq_by_psi);

	float delta = st->delta;
	if (conf->foc_1dof_mode == FOC_1DOF_MODE_MTPV_MODEL) {
		lim -= conf->foc_1dof_angle_margin * k->deg_to_rad;
	} else {
		float lim_trim = st->lim_trim;
		if (st->at_limit) {
			if (conf->foc_1dof_mode == FOC_1DOF_MODE_MTPV_FLUX) {
				// Slope of the torque over the flux angle, which is delta. Zero at MTPV.
				const float psi_d = eq * inv_speed;
				const float psi_q = -ed * inv_speed;
				const float inv_ld = motor->p_inv_ld;
				const float inv_lq = inv_ld + motor->p_inv_ld_lq;
				const float slope = SQ(psi_d) * inv_lq + SQ(psi_q) * inv_ld - (psi_d * id + psi_q * iq);
				lim_trim += k->flux_gain * k_torque_dt * slope;
			} else if (conf->foc_1dof_mode == FOC_1DOF_MODE_MTPV_ESC) {
				float torque_lp = st->esc_torque_lp;
				if (UTILS_UNLIKELY(isnan(torque_lp))) {
					torque_lp = torque_est;
				}

				// The filters are at half the frequency of the dither
				const float filter = k->esc_filter * dt;
				float phase = st->esc_phase + 2.0 * filter;
				if (phase > k->pi) {
					phase -= 2.0 * k->pi;
				}
				st->esc_phase = phase;
				const float s = sin_fast(k, phase);

				torque_lp += filter * (torque_est - torque_lp);
				st->esc_torque_lp = torque_lp;
				// The dither moves the magnitude of delta, so the sign of delta gives the direction of the torque
				const float grad = SIGN(delta) * (torque_est - torque_lp) * s * k->esc_grad_gain;
				const float esc_grad = st->esc_grad + filter * (grad - st->esc_grad);
				st->esc_grad = esc_grad;
				lim_trim += k->esc_trim_gain * filter * k_slope * esc_grad;
				lim += k->esc_amplitude * s;
			}

			// It only changes at the limit
			utils_truncate_number(&lim_trim, k->lim_trim_min, 0.25);
			st->lim_trim = lim_trim;
		}
		lim += lim_trim;
	}

	// Measured current, so that the limit does not depend on the angle estimate or saturation.
	// Filtered, as reacting to the oscillation of the current at the electrical frequency excites it.
	const float i_max = MAX(fabsf(conf->lo_current_max), fabsf(conf->lo_current_min));
	const float i_abs_filter = st->i_abs_filter + MIN(1.0, bw_dt) * (state_m->i_abs - st->i_abs_filter);
	st->i_abs_filter = i_abs_filter;
	// The field weakening current beyond MTPA is limited as with the current controllers, as
	// otherwise the speed would rise until the current limit without load.
	const float i_err = MAX(i_abs_filter - i_max, id_set - conf->foc_fw_current_max - state_m->id_filter);
	// The limit can go past delta = 0, as without load the field weakening limit is close
	// to delta = 0 and an angle error of the observer can leave torque there. Near six-step the speed then
	// rose until id was far beyond the limit. Only as far as there is torque, as when the motor is driven
	// above the limit, braking only adds current. The torque has the sign of the speed, as it is motoring.
	const float s_w = speed > 0.0 ? 1.0 : -1.0;
	float trim_step = k_current_dt * i_err;
	float i_trim = st->i_trim;
	if (UTILS_UNLIKELY(i_trim > lim && s_w * torque_est <= 0.0)) {
		trim_step = -fabsf(trim_step);
	}
	i_trim += trim_step;
	// Keep the limit just above delta, as otherwise the trim has to wind through the gap from the MTPV angle
	// before limiting anything. That gap is large on motors that reach the current limit far below MTPV.
	const float zero = k->zero;
	const float i_trim_min = MAX(lim - fabsf(delta) - k->i_trim_margin, zero);
	if (i_trim < i_trim_min) {
		i_trim = i_trim_min;
	} else if (UTILS_UNLIKELY(i_trim > lim + k->i_trim_max)) {
		i_trim = lim + k->i_trim_max;
	}
	st->i_trim = i_trim;
	// Proportional part, as without load the limit acts through the speed of the motor, which makes the
	// integral alone oscillate. Limited, as large steps at the late exit with saturation give current peaks.
	float i_prop = zero;
	if (i_err > 0.0) {
		i_prop = MIN(0.5 * lq_by_psi * i_err, k->i_trim_margin);
	}
	const float lim_mtpv = lim;
	lim -= i_trim + i_prop;

	// Only the side of the torque is limited, as delta moves away from the other side. It is at the limit
	// when the torque error still pushes against it.
	const float torque_err = torque_set - torque_est;
	delta += k_torque_dt * torque_err;
	bool at_limit = false;
	if (speed > 0.0) {
		if (UTILS_UNLIKELY(delta < -lim_mtpv)) {
			delta = -lim_mtpv;
		}
		if (delta >= lim) {
			delta = lim;
			at_limit = torque_err * delta > 0.0;
		}
	} else {
		if (UTILS_UNLIKELY(delta > lim_mtpv)) {
			delta = lim_mtpv;
		}
		if (delta <= -lim) {
			delta = -lim;
			at_limit = torque_err * delta > 0.0;
		}
	}
	st->delta = delta;
	st->at_limit = at_limit;

	// The stator poles are lightly damped at the voltage limit. A change of delta moves the
	// voltage along -(cos(delta), sin(delta)), so feedback of the high-passed current in that
	// direction acts like a resistance there without changing the steady state.
	k = consts(); // Faster than keeping it in a register until here
	float angle = delta;
	if (UTILS_UNLIKELY(fabsf(angle) > k->pi)) {
		utils_norm_angle_rad(&angle);
	}
	const float s = sin_fast(k, angle);
	const float c = sin_fast(k, k->pi_half - fabsf(angle));
	const float i_proj = id * c + iq * s;
	const float i_hp = (st->i_hp + i_proj - st->i_proj_last) * inv_hp_div;
	st->i_hp = i_hp;
	st->i_proj_last = i_proj;
	// Low-passed, as with overmodulation the current has a harmonic at six times the electrical frequency,
	// which comes back delayed through the damping. That gives a mean torque that can hold the speed above
	// the field weakening limit.
	const float i_damp = st->i_damp + MIN(1.0, 3.0 * speed_abs * dt) * (i_hp - st->i_damp);
	st->i_damp = i_damp;
	float damp = s_w * conf->foc_1dof_damping * ld * inv_psi_eff * i_damp;
	utils_truncate_number_abs(&damp, k->damp_max);
	st->delta_out = delta + damp;

	// Rotated by damp with a series instead of another sincos, which is accurate to 1e-4 up to the clamp.
	// Then by the lag in the same way, where the error is below 0.1 % up to 0.7 rad, which is 100k ERPM
	// at 15 kHz.
	const float lag = out_lag(motor);
	const float damp_sq = SQ(damp);
	const float lag_sq = SQ(lag);
	const float c_damp = 1.0 - 0.5 * damp_sq;
	const float s_damp = damp * (1.0 - damp_sq * k->one_sixth);
	const float c_lag = 1.0 - lag_sq * (0.5 - lag_sq * k->one_24th);
	const float s_lag = lag * (1.0 - lag_sq * k->one_sixth);

	const float s_out = s * c_damp + c * s_damp;
	const float c_out = c * c_damp - s * s_damp;
	const float v_fund_w = s_w * v_fund;
	st->vd_last = -v_fund_w * s_out;
	st->vq_last = v_fund_w * c_out;

	const float v_out_w = s_w * v_out;
	state_m->vd = -v_out_w * (s_out * c_lag + c_out * s_lag);
	state_m->vq = v_out_w * (c_out * c_lag - s_out * s_lag);
	return true;
}

/**
 * The rest of the conditions for entering 1-DOF control, for foc_1dof_update after the ones it checks
 * itself. Runs the first step when they have been met for 8 cycles.
 */
bool foc_1dof_enter(motor_all_state_t *motor, float dt, float v_lin, float *voltage_normalize) {
	foc_1dof_state *st = &motor->m_1dof;
	const motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf = motor->m_conf;

	// Entering at a higher voltage for the MTPA currents than for leaving, see foc_1dof_run
	const float v_fund_cc = v_lin * MIN(MAX(conf->foc_overmod_factor, 1.0), FOC_OVERMOD_MAX_CURRENT_CTRL);
	float iq_set, p_mtpa;
	float p_set = 0.0;
	if (!motor->m_cc_was_hfi && !motor->m_phase_override && mode_allowed(motor->m_control_mode)) {
		p_set = power_set(motor, consts(), &iq_set, &p_mtpa);
	}

	if (!(p_set > 0.0) || v_mtpa_below(motor, iq_set, p_mtpa, p_set, 0.97 * v_fund_cc)) {
		st->cnt = 0;
		return false;
	}

	if (++st->cnt < 8) {
		return false;
	}

	start(motor, state_m->vd_int, state_m->vq_int, v_fund_cc);
	return foc_1dof_run(motor, dt, v_lin, voltage_normalize);
}
