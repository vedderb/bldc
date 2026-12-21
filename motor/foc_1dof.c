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
#include <string.h>

/*
 * 1-DOF control at the voltage limit. Only the angle of the voltage vector is left to control
 * there, so instead of two current controllers fighting over a saturated vector, one controller
 * sets that angle to reach the torque. The angle delta is measured from the q axis towards
 * negative d, so that delta > 0 gives positive iq in both directions of rotation.
 */

#define ESC_FREQ			20.0f
#define ESC_AMPLITUDE		0.015f
#define TORQUE_FILTER_FREQ	500.0f
#define ESC_TRIM_RATE		(0.05f * 2.0f * (float)M_PI * ESC_FREQ) // Well below the dither to average the gradient
#define ESC_FILTER			(2.0f * (float)M_PI * 0.5f * ESC_FREQ)
#define ESC_OMEGA			(2.0f * (float)M_PI * ESC_FREQ)
#define ESC_GRAD_GAIN		(2.0f / ESC_AMPLITUDE)
#define ESC_TRIM_SCALED		(ESC_TRIM_RATE * ESC_GRAD_GAIN)

// The voltage is applied p_out_delay after the currents are sampled, so it lags the current frame by
// this angle unless the output phase is advanced, which is only done with some encoders. Delta is the
// angle that is applied, as the torque estimate, the MTPV angle and the damping refer to that.
static inline __attribute__((always_inline)) float out_lag(const motor_all_state_t *motor) {
	return motor->m_speed_est_fast * motor->p_out_delay - motor->m_phase_out_advance;
}

// The duty cycle modes set the voltage directly
static inline __attribute__((always_inline)) bool mode_allowed(mc_control_mode mode) {
	_Static_assert(CONTROL_MODE_SPEED + 1 == CONTROL_MODE_CURRENT &&
			CONTROL_MODE_CURRENT + 1 == CONTROL_MODE_CURRENT_BRAKE &&
			CONTROL_MODE_CURRENT_BRAKE + 1 == CONTROL_MODE_POS,
			"1-DOF allowed control modes must be contiguous");
	return (unsigned)(mode - CONTROL_MODE_SPEED) <=
			(unsigned)(CONTROL_MODE_POS - CONTROL_MODE_SPEED);
}

// Simultaneous 1-ppm sin/cos on [-pi, pi], matching foc_flux.c.
static inline __attribute__((always_inline)) void sincos_1dof_k(
		const foc_consts_t *fk, float angle, float *s_out, float *c_out) {
	const float u = fk->half_pi - fabsf(angle);
	const float u2 = u * u;
	const float c = u * (1.0f + u2 * (fk->sc_c1 + u2 * fk->sc_c2));
	float s = 1.0f + u2 * (-0.5f + u2 * (fk->sc_s2 + u2 * fk->sc_s3));
	if (angle < 0.0f) {
		s = -s;
	}
	*s_out = s;
	*c_out = c;
}

static inline __attribute__((always_inline)) void sincos_1dof(float angle, float *s_out, float *c_out) {
	sincos_1dof_k(&g_foc_k, angle, s_out, c_out);
}

/*
 * How far the MTPV angle of the model without resistance is from pi / 2.
 * Degree-4 Chebyshev fit in w = t / (0.28 + t), max error < 9.2e-4 rad (0.052 deg),
 * giving < 0.5 ppm torque error at the flat MTPV peak.
 */
static inline __attribute__((always_inline)) float mtpv_fit(const foc_consts_t *fk, float w) {
	return w * (fk->dof_mtpv_a0 +
			w * (fk->dof_mtpv_a1 +
			w * (fk->dof_mtpv_a2 +
			w * fk->dof_mtpv_a3)));
}

// Over the current limit with the d axis current above its set point, the voltage is more than the current
// needs. No voltage angle reduces that current, so the current controllers take over.
static inline __attribute__((always_inline)) bool over_excited(const motor_all_state_t *motor) {
	return motor->m_1dof.i_abs_filter > motor->p_current_max_abs &&
			motor->m_motor_state.id_filter > motor->m_1dof.id_set;
}

/*
 * The torque that is requested, as the power p_mtpa = speed * torque. The torque is divided by
 * 1.5 * pole pairs. Returns the power with the battery current limit, which is not above 0 when it
 * is not motoring. iq_set is the current with its limits.
 */
static inline __attribute__((always_inline)) float power_set(const motor_all_state_t *motor,
		const foc_consts_t *fk, float *iq_set, float *p_mtpa, float *s_w_out, float *s_iq_out, bool *not_boosted_out) {
	const foc_1dof_state *st = &motor->m_1dof;
	const mc_configuration *conf = motor->m_conf;
	const float speed = motor->m_speed_est_fast;
	if (UTILS_UNLIKELY(speed == 0.0f)) {
		return 0.0f;
	}
	const float s_w = speed > 0.0f ? 1.0f : -1.0f;
	*s_w_out = s_w;

	const float lo_max = conf->lo_current_max;
	const float lo_min = conf->lo_current_min;

	// The same current limits as for the current controllers, without field weakening.
	// Mirror into positive-speed frame so one clamp serves both directions.
	float s_iq = s_w * st->iq_set;
	if (s_iq > lo_max) {
		s_iq = lo_max;
	} else if (s_iq < lo_min) {
		s_iq = lo_min;
	}
	*s_iq_out = s_iq;
	const float iq = s_w * s_iq;
	*iq_set = iq;

	const float p = fabsf(speed) * s_iq * (conf->foc_motor_flux_linkage + st->p_ld_minus_lq * st->id_set);
	*p_mtpa = p;
	if (not_boosted_out) {
		*not_boosted_out = true;
	}

	const float lo_in_min = conf->lo_in_current_min;
	// Braking, which the battery current limit does not turn into motoring
	if (UTILS_UNLIKELY(p <= 0.0f)) {
		if (lo_in_min <= 0.0f) {
			return 0.0f;
		}
	}

	// Battery current limit from the power balance v_bus * i_in = 1.5 * (r * |i|^2 + speed * torque).
	// That is also what the battery current estimate from the modulation gives. The limit of the
	// current controllers on iq * mod_q leaves out the d axis current, which is large here.
	const motor_state_t *state_m = &motor->m_motor_state;
	const float p_loss = conf->foc_motor_r * SQ(state_m->i_abs_filter);
	const float v_in_p = state_m->v_bus * fk->two_by_3;
	const float p_max = conf->lo_in_current_max * v_in_p - p_loss;
	if (p > p_max) {
		return p_max;
	}
	if (UTILS_UNLIKELY(lo_in_min > 0.0f)) {
		const float p_min = lo_in_min * v_in_p - p_loss;
		if (p < p_min) {
			if (not_boosted_out) {
				*not_boosted_out = false;
			}
			return p_min;
		}
	}
	return p;
}

/*
 * The secant Lq of the saturated flux observer at the current id, iq. On motors that saturate it is well below
 * the detected Lq, which made 1-DOF take over in torque reversals that the current controllers had the voltage for.
 */
static inline __attribute__((always_inline)) float lq_at(const motor_all_state_t *motor, float id, float iq) {
	const foc_flux_state_t *f = &motor->m_flux;
	if (f->lq > 0.0f) {
		return f->leak + (f->iron0 - f->cross_lq * id) / sqrtf(1.0f + f->knee * SQ(iq));
	}
	return motor->p_lq;
}

/*
 * Whether the voltage for the MTPA currents of the torque is below v. When the battery current limits
 * the power to p_set, the currents are scaled down as along the MTPA curve at low current, as the
 * current controllers then have voltage left. That scales iq by k = p_set / p_mtpa and id by k^2.
 * Both sides are multiplied by p_mtpa^2 instead, which saves the division.
 */
static inline __attribute__((always_inline)) bool v_mtpa_below(const motor_all_state_t *motor, float iq_set, float p_mtpa, float p_set, float v) {
	const mc_configuration *conf = motor->m_conf;
	const float speed = motor->m_speed_est_fast;
	float id = motor->m_1dof.id_set;
	float iq = iq_set;
	float lambda = conf->foc_motor_flux_linkage;
	const bool scaled = p_set != p_mtpa && fabsf(p_mtpa) > 1e-6f;
	const float k = scaled ? p_set / p_mtpa : 1.0f;
	const float lq = lq_at(motor, id * SQ(k), iq * k);

	if (scaled) {
		const float p_mtpa_sq = SQ(p_mtpa);
		id *= SQ(p_set);
		iq *= p_set * p_mtpa;
		lambda *= p_mtpa_sq;
		v *= p_mtpa_sq;
	}

	const float vd = conf->foc_motor_r * id - speed * lq * iq;
	const float vq = conf->foc_motor_r * iq + speed * (motor->p_ld * id + lambda);
	return SQ(vd) + SQ(vq) < SQ(v);
}

// (vd, vq) is the voltage of the current controllers, which continues with the length v
static __attribute__((noinline)) void start(motor_all_state_t *motor, float vd, float vq, float v) {
	foc_1dof_state *st = &motor->m_1dof;
	const motor_state_t *state_m = &motor->m_motor_state;
	const float s_w = SIGN(motor->m_speed_est_fast);
	float delta = utils_fast_atan2(-s_w * vd, s_w * vq) - out_lag(motor);
	st->delta = delta;
	st->delta_out = delta;
	st->i_trim = 0.0f;
	st->i_abs_filter = state_m->i_abs;
	st->i_hp = 0.0f;
	st->i_damp = 0.0f;
	if (UTILS_UNLIKELY(fabsf(delta) > (float)M_PI)) {
		utils_norm_angle_rad(&delta);
	}
	float s, c;
	sincos_1dof(delta, &s, &c);
	st->i_proj_last = state_m->id * c + state_m->iq * s;
	st->vd_last = -s_w * v * s;
	st->vq_last = s_w * v * c;
	const float r = motor->m_conf->foc_motor_r;
	const float spd = motor->m_speed_est_fast;
	st->torque_est = spd != 0.0f ?
			(((st->vq_last - r * state_m->iq) * state_m->iq +
			(st->vd_last - r * state_m->id) * state_m->id) / spd) : 0.0f;
	st->esc_s = 0.0f;
	st->esc_c = 1.0f;
	st->esc_init = false;
	st->esc_torque_lp = 0.0f;
	st->esc_grad = 0.0f;
	st->at_limit = false;
	st->active = true;
	st->cnt = 0;
}


// Back to the current controllers. Returns false, as foc_1dof_update does then.
// noipa keeps the bool return intact so foc_1dof_run can tail-call leave() without pushing lr.
static __attribute__((noinline)) FOC_NOIPA bool leave(motor_all_state_t *motor, float v_lin) {
	foc_1dof_state *st = &motor->m_1dof;
	motor_state_t *state_m = &motor->m_motor_state;
	const float speed = motor->m_speed_est_fast;

	// The current controllers continue from the last voltage angle. max_v_mag is their limit.
	const float max_v_mag = v_lin * motor->p_overmod_radius;
	float ang = st->delta_out + out_lag(motor);
	if (UTILS_UNLIKELY(fabsf(ang) > (float)M_PI)) {
		utils_norm_angle_rad(&ang);
	}
	float s, c;
	sincos_1dof(ang, &s, &c);
	state_m->vd_int = -SIGN(speed) * max_v_mag * s;
	state_m->vq_int = SIGN(speed) * max_v_mag * c;
	// The current controllers add the decoupling to their integrators, see control_2dof
	const mc_foc_cc_decoupling_mode dec = motor->m_conf->foc_cc_decoupling;
	if (dec == FOC_CC_DECOUPLING_CROSS || dec == FOC_CC_DECOUPLING_CROSS_BEMF) {
		state_m->vd_int += speed * motor->p_lq * state_m->iq_filter;
		state_m->vq_int -= speed * motor->p_ld * state_m->id_filter;
	}
	if (dec == FOC_CC_DECOUPLING_BEMF || dec == FOC_CC_DECOUPLING_CROSS_BEMF) {
		state_m->vq_int -= speed * motor->m_conf->foc_motor_flux_linkage;
	}
	// Field weakening continues from the d axis current of 1-DOF, as it was held at 0 there. Ramping
	// up from 0 after leaving gave a current spike when braking at high speed.
	motor->m_i_fw_set = MIN(MAX(-state_m->id_filter, 0.0f), motor->m_conf->foc_fw_current_max);
	st->active = false;
	st->cnt = 0;
	return false;
}

// Pure-leaf steady-state 1-DOF control core in zero-wait-state RAM (zero calls,
// zero v_mtpa_below/power_set register pressure).
FOC_ICODERAM static __attribute__((noinline)) FOC_NOIPA bool foc_1dof_core(
		motor_all_state_t *motor, float v_lin, float p_set, float s_w, float speed_abs) {
	const foc_consts_t *fk = &g_foc_k;
	foc_1dof_state *st = &motor->m_1dof;
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf = motor->m_conf;

	// High-pass of the damping below
	const float hp_w = st->p_035_dt * speed_abs;
	const float hp_r = st->p_r_inv_ld_dt;
	const float hp_div = 1.0f + (hp_w > hp_r ? hp_w : hp_r);

	// The reciprocals of |speed|, hp_div (and w_div for salient motors) with one division.
	// 1 / v_fund comes from the cached 1 / v_bus.
	const float all_abs = speed_abs * hp_div;
	float inv_abs; // 1.0 / all_abs

	// MTPV angle of the model without resistance, see mtpv_fit
	float lim = fk->half_pi;
	const float mtpv_k = motor->p_1dof_mtpv_k;
	uint32_t mtpv_bits;
	memcpy(&mtpv_bits, &mtpv_k, sizeof(mtpv_bits));
	// Pack mode_1dof (bits 0..7), prev_at_limit (bit 8), esc_init (bit 9), mtpv_neg (bit 10)
	// into one GPR so all integer decodes overlap behind VDIV without extra callee-saved pushes.
	uint32_t flags;
	if ((mtpv_bits & 0x7fffffffu) != 0u) {
		const float t_speed = fabsf(mtpv_k) * (v_lin * st->p_overmod);
		const float w_div = fk->dof_mtpv_c * speed_abs + t_speed;
		const float den_all = all_abs * w_div;
		float inv_all = 1.0f / den_all;
		flags = (uint32_t)conf->foc_1dof_mode |
				((uint32_t)st->at_limit << 8) |
				((uint32_t)st->esc_init << 9) |
				((mtpv_bits >> 31) << 10);
		inv_abs = inv_all * w_div;
		float lim_diff = mtpv_fit(fk, t_speed * (inv_all * all_abs));
		if (flags & (1u << 10)) {
			lim_diff = -lim_diff;
		}
		lim += lim_diff;
	} else {
		float ia = 1.0f / all_abs;
		flags = (uint32_t)conf->foc_1dof_mode |
				((uint32_t)st->at_limit << 8) |
				((uint32_t)st->esc_init << 9);
		inv_abs = ia;
	}
	const float inv_hp_div = inv_abs * speed_abs;
	const float inv_speed = s_w * (inv_abs * hp_div);

	const float torque_set = p_set * inv_speed;
	float torque_est = st->torque_est;
	{
		const float r = conf->foc_motor_r;
		const float id = state_m->id;
		const float iq = state_m->iq;
		const float ed = st->vd_last - r * id;
		const float eq = st->vq_last - r * iq;
		const float torque_now = (eq * iq + ed * id) * inv_speed;
		torque_est += st->p_torque_alpha * (torque_now - torque_est);
		st->torque_est = torque_est;
	}

	// Gains from the slope of the torque and the current over delta near delta = 0.
	const float inv_psi_eff = speed_abs * (motor->p_1dof_vfund_scale_inv * motor->m_vbus_inv);
	const float lq_by_psi = motor->p_lq * inv_psi_eff;
	const float bw_s = st->p_02_dt * speed_abs;
	const float bw_dt = bw_s < st->p_bw_dt ? bw_s : st->p_bw_dt;
	const float k_slope_base = lq_by_psi * motor->p_flux_linkage_inv;
	const float k_torque_dt = bw_dt * k_slope_base;

	float delta = st->delta;
	const uint32_t mode_1dof = flags & 0xffu;
	if (mode_1dof == FOC_1DOF_MODE_MTPV_MODEL) {
		lim -= conf->foc_1dof_angle_margin * fk->dof_deg2rad;
	} else {
		float lim_trim = st->lim_trim;
		if (flags & (1u << 8)) {
			if (mode_1dof == FOC_1DOF_MODE_MTPV_ESC) {
				float torque_lp = st->esc_torque_lp;
				if (UTILS_UNLIKELY(!(flags & (1u << 9)))) {
					torque_lp = torque_est;
					st->esc_init = true;
				}

				const float filter = st->p_esc_filter;
				// Symplectic leapfrog oscillator preserves amplitude without trig or wrapping.
				const float eps = 2.0f * filter;
				const float s_esc = st->esc_s + eps * st->esc_c;
				st->esc_s = s_esc;
				st->esc_c -= eps * s_esc;

				torque_lp += filter * (torque_est - torque_lp);
				st->esc_torque_lp = torque_lp;
				float grad_s = (torque_est - torque_lp) * s_esc;
				if (delta < 0.0f) {
					grad_s = -grad_s;
				}
				const float esc_grad = st->esc_grad + filter * (grad_s - st->esc_grad);
				st->esc_grad = esc_grad;
				lim_trim += st->p_esc_trim_dt * k_slope_base * esc_grad;
				lim += fk->dof_esc_amp * s_esc;
			} else if (mode_1dof == FOC_1DOF_MODE_MTPV_FLUX) {
				const float r = conf->foc_motor_r;
				const float id = state_m->id;
				const float iq = state_m->iq;
				const float ed = st->vd_last - r * id;
				const float eq = st->vq_last - r * iq;
				const float psi_d = eq * inv_speed;
				const float psi_q = -ed * inv_speed;
				const float inv_ld = motor->p_inv_ld;
				const float inv_lq = inv_ld + motor->p_inv_ld_lq;
				const float slope = SQ(psi_d) * inv_lq + SQ(psi_q) * inv_ld - (psi_d * id + psi_q * iq);
				lim_trim += fk->dof_p20 * k_torque_dt * slope;
			}

			const float trim_lo = fk->dof_trim_lo;
			if (lim_trim > 0.25f) {
				lim_trim = 0.25f;
			} else if (lim_trim < trim_lo) {
				lim_trim = trim_lo;
			}
			st->lim_trim = lim_trim;
		}
		lim += lim_trim;
	}

	const float i_abs_filter = st->i_abs_filter + bw_dt * (state_m->i_abs - st->i_abs_filter);
	st->i_abs_filter = i_abs_filter;
	const float i_max = motor->p_current_max_abs;
	const float e1 = i_abs_filter - i_max;
	const float e2 = st->id_set - conf->foc_fw_current_max - state_m->id_filter;
	const float i_err = e1 > e2 ? e1 : e2;
	float trim_step = (bw_dt * (0.5f * lq_by_psi)) * i_err;
	float i_trim = st->i_trim;
	if (UTILS_UNLIKELY(i_trim > lim && s_w * torque_est <= 0.0f)) {
		trim_step = -fabsf(trim_step);
	}
	i_trim += trim_step;
	const float p05 = fk->dof_p05;
	const float p20 = fk->dof_p20;
	const float zero = fk->zero;
	const float itm = lim - fabsf(delta) - p05;
	const float i_trim_min = itm > zero ? itm : zero;
	if (i_trim < i_trim_min) {
		i_trim = i_trim_min;
	} else if (UTILS_UNLIKELY(i_trim > lim + p20)) {
		i_trim = lim + p20;
	}
	st->i_trim = i_trim;
	float i_prop = zero;
	if (i_err > zero) {
		const float ip = 0.5f * lq_by_psi * i_err;
		i_prop = ip < p05 ? ip : p05;
	}
	const float lim_mtpv = lim;
	lim -= i_trim + i_prop;

	const float torque_err = torque_set - torque_est;
	delta += k_torque_dt * torque_err;
	float sd = s_w * delta;
	if (UTILS_UNLIKELY(sd < -lim_mtpv)) {
		sd = -lim_mtpv;
	}
	bool at_limit = false;
	if (sd >= lim) {
		sd = lim;
		at_limit = (torque_err * s_w) * sd > 0.0f;
	}
	delta = s_w * sd;
	st->delta = delta;
	st->at_limit = at_limit;

	// sd is bounded within [-lim_mtpv, lim] with lim_mtpv <= pi/2 + pi/4 + 0.25 + 0.015 < pi.
	float s, c;
	sincos_1dof_k(fk, delta, &s, &c);
	const float i_proj = state_m->id * c + state_m->iq * s;
	const float i_hp = (st->i_hp + i_proj - st->i_proj_last) * inv_hp_div;
	st->i_hp = i_hp;
	st->i_proj_last = i_proj;
	const float da_k = st->p_3_dt * speed_abs;
	const float i_damp = st->i_damp + (da_k < 1.0f ? da_k : 1.0f) * (i_hp - st->i_damp);
	st->i_damp = i_damp;
	float damp = s_w * st->p_damp_ld * inv_psi_eff * i_damp;
	if (UTILS_UNLIKELY(fabsf(damp) > p20)) {
		damp = damp > 0.0f ? p20 : -p20;
	}
	st->delta_out = delta + damp;

	const float damp_sq = SQ(damp);
	const float c_damp = 1.0f - 0.5f * damp_sq;
	const float s_damp = damp * (1.0f - damp_sq * fk->inv_6);
	const float s_out = s * c_damp + c * s_damp;
	const float c_out = c * c_damp - s * s_damp;
	const float sw_vlin = s_w * v_lin;
	const float v_fund_w = sw_vlin * st->p_overmod;
	st->vd_last = -v_fund_w * s_out;
	st->vq_last = v_fund_w * c_out;

	const float lag = out_lag(motor);
	const float v_out_w = sw_vlin * motor->p_1dof_radius;
	if (lag != 0.0f) {
		const float lag_sq = SQ(lag);
		const float c_lag = 1.0f - lag_sq * (0.5f - lag_sq * fk->inv_24);
		const float s_lag = lag * (1.0f - lag_sq * fk->inv_6);
		state_m->vd = -v_out_w * (s_out * c_lag + c_out * s_lag);
		state_m->vq = v_out_w * (c_out * c_lag - s_out * s_lag);
	} else {
		state_m->vd = -v_out_w * s_out;
		state_m->vq = v_out_w * c_out;
	}
	return true;
}

// Cold stay check when the fast stay shortcut fails (leaving 1-DOF or deep MTPA boundary).
// Lives in flash so v_mtpa_below does not bloat .icoderam, while still tail-calling foc_1dof_core in RAM.
static __attribute__((noinline, cold)) FOC_NOIPA bool foc_1dof_run_slow_stay(
		motor_all_state_t *motor, float v_lin) {
	const foc_consts_t *fk = &g_foc_k;
	foc_1dof_state *st = &motor->m_1dof;
	const mc_configuration *conf = motor->m_conf;
	const float speed_abs = fabsf(motor->m_speed_est_fast);

	float iq_set, p_mtpa, s_w, s_iq;
	const float p_set = power_set(motor, fk, &iq_set, &p_mtpa, &s_w, &s_iq, NULL);
	if (!(p_set > 0.0f) || !(v_lin > 0.0f)) {
		return leave(motor, v_lin);
	}

	const float v_leave = v_lin * st->p_vleave_scale;
	bool stay = conf->foc_1dof_mode != FOC_1DOF_MODE_OFF && !motor->m_cc_was_hfi &&
			!motor->m_phase_override && mode_allowed(motor->m_control_mode);
	if (stay) {
		stay = speed_abs * conf->foc_motor_flux_linkage > 0.5f * v_lin &&
				!v_mtpa_below(motor, iq_set, p_mtpa, p_set, v_leave) && !over_excited(motor);
	}
	if (stay) {
		st->cnt = 0;
	} else if (++st->cnt >= 8) {
		return leave(motor, v_lin);
	}
	return foc_1dof_core(motor, v_lin, p_set, s_w, speed_abs);
}

/**
 * One step of 1-DOF control, for foc_1dof_update when it is active. Leaves when it is no longer needed.
 */
FOC_ICODERAM bool foc_1dof_run(motor_all_state_t *motor, float v_lin) {
	const foc_consts_t *fk = &g_foc_k;
	foc_1dof_state *st = &motor->m_1dof;
	const mc_configuration *conf = motor->m_conf;
	const float speed_abs = fabsf(motor->m_speed_est_fast);

	float iq_set, p_mtpa, s_w, s_iq;
	bool not_boosted;
	const float p_set = power_set(motor, fk, &iq_set, &p_mtpa, &s_w, &s_iq, &not_boosted);
	(void)iq_set;
	(void)p_mtpa;
	(void)s_iq;
	if (UTILS_UNLIKELY(!(p_set > 0.0f) || !(v_lin > 0.0f))) {
		return leave(motor, v_lin);
	}

	// When not_boosted is true, p_mtpa >= p_set > 0 is guaranteed by power_set(), and together with
	// id_set <= 0 and speed_abs * (p_ld * id_set + lambda) > v_leave > 0 (and p_lq >= 0),
	// lambda + (p_ld - p_lq) * id_set >= lambda + p_ld * id_set > 0 so s_iq > 0 is guaranteed.
	const float v_leave = v_lin * st->p_vleave_scale;
	const bool stay_fast = not_boosted && conf->foc_1dof_mode != FOC_1DOF_MODE_OFF && !motor->m_cc_was_hfi &&
			!motor->m_phase_override && mode_allowed(motor->m_control_mode) &&
			st->id_set <= 0.0f &&
			speed_abs * (motor->p_ld * st->id_set + conf->foc_motor_flux_linkage) > v_leave &&
			!over_excited(motor);
	if (UTILS_UNLIKELY(!stay_fast)) {
		return foc_1dof_run_slow_stay(motor, v_lin);
	}

	st->cnt = 0;
	return foc_1dof_core(motor, v_lin, p_set, s_w, speed_abs);
}

/**
 * The rest of the conditions for entering 1-DOF control, for foc_1dof_update after the ones it checks
 * itself. Runs the first step when they have been met for 8 cycles.
 */
bool foc_1dof_enter(motor_all_state_t *motor, float dt, float v_lin) {
	(void)dt;
	const foc_consts_t *fk = &g_foc_k;
	foc_1dof_state *st = &motor->m_1dof;
	const motor_state_t *state_m = &motor->m_motor_state;

	const float v_fund_cc = v_lin * MIN(MAX(motor->m_conf->foc_overmod_factor, 1.0f), (float)FOC_OVERMOD_MAX_CURRENT_CTRL);
	float iq_set, p_mtpa, s_w, s_iq;
	float p_set = 0.0f;
	if (!motor->m_cc_was_hfi && !motor->m_phase_override && mode_allowed(motor->m_control_mode)) {
		p_set = power_set(motor, fk, &iq_set, &p_mtpa, &s_w, &s_iq, NULL);
	}

	if (!(p_set > 0.0f) || v_mtpa_below(motor, iq_set, p_mtpa, p_set, 0.97f * v_fund_cc)) {
		st->cnt = 0;
		return false;
	}

	if (++st->cnt < 8) {
		return false;
	}

	start(motor, state_m->mod_d, state_m->mod_q, v_fund_cc);
	return foc_1dof_run(motor, v_lin);
}
