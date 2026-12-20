// SPDX-License-Identifier: GPL-3.0-or-later
// Flux observer for a salient machine with magnetic saturation.
#include "conf_general.h"
#include "utils_sys.h"
#include "foc_math.h"
#include <math.h>
#include "hfi_math.h"

#ifdef FOC_FLUX_OBSERVER

// Update dt-scaled fields in model or live state.
HFI_COLD_OS static void fill_dt_terms(foc_flux_state_t *f, const motor_all_state_t *motor, float dt) {
	f->dt = dt;
	f->ld_inv_dead_dt = (f->dead > 0.f && dt > 0.f) ? (f->ld / (f->dead * dt)) : 0.f;
	f->half_volt_dt = (1.f / 3.f) * dt;
	f->gain_dt = f->gain * dt;
	f->dt_06 = .6f * dt;
	f->dt_24 = 24.f * dt;
	f->dt_056 = .56f * dt;
	f->dt_08 = .8f * dt;
	f->half_dt = .5f * dt;
	f->fs_quarter = .25f * motor->p_fs;
	f->max_spd = 1.5f * motor->p_fs;
}

// The terms of the flux linkage. It can be written to the configuration while running, so the
// timer thread calls this as well.
void foc_flux_follow_pm(foc_flux_state_t *f, const motor_all_state_t *motor) {
	const float pm = motor->m_conf->foc_motor_flux_linkage;
	const float inv_pm = motor->p_flux_linkage_inv;
	const float ld_inv_pm = f->ld * inv_pm;
	f->ld_inv_pm_sq_q = .25f * ld_inv_pm * ld_inv_pm;
	f->inv_pm_4 = 4.f * inv_pm;
	f->lq_inv_pm = f->lq * inv_pm;
	f->em_w_k = .38f * pm;
	f->pm_lim = .16f * pm;
}

// The interrupt takes the model as a whole: which of the two saturation
// surfaces it uses is decided here, from all of the coefficients.
HFI_COLD_OS static void publish(foc_flux_state_t *live, foc_flux_state_t *model,
		const motor_all_state_t *motor) {
	model->iron0 = model->lq - model->leak;
	model->cross_lq = model->cross * model->lq;
	model->half_dead_a = model->dead * (1.f / 6.f);
	model->half_dead_b = model->dead * (.5f * (float)ONE_BY_SQRT3);
	model->knee_k = model->knee * model->coupling;
	foc_flux_follow_pm(model, motor);
	fill_dt_terms(model, motor, motor->p_dt);
	// Bound d-axis saturation inside the q-axis square root on IPMs.
	// The second inequality keeps bias above half the unloaded iron
	// inductance.
	model->ipm = model->leak < .5f * model->ld &&
			model->knee * model->coupling * model->iron0 > model->cross_lq * model->cross_lq;
	utils_sys_lock_cnt();
	live->ld = model->ld;
	live->lq = model->lq;
	live->leak = model->leak;
	live->knee = model->knee;
	live->cross = model->cross;
	live->coupling = model->coupling;
	live->gain = model->gain;
	live->dead = model->dead;
	live->iron0 = model->iron0;
	live->cross_lq = model->cross_lq;
	live->half_dead_a = model->half_dead_a;
	live->half_dead_b = model->half_dead_b;
	live->ld_inv_pm_sq_q = model->ld_inv_pm_sq_q;
	live->knee_k = model->knee_k;
	live->inv_pm_4 = model->inv_pm_4;
	live->lq_inv_pm = model->lq_inv_pm;
	live->em_w_k = model->em_w_k;
	live->pm_lim = model->pm_lim;
	live->fs_quarter = model->fs_quarter;
	live->max_spd = model->max_spd;
	live->dt = model->dt;
	live->ld_inv_dead_dt = model->ld_inv_dead_dt;
	live->half_volt_dt = model->half_volt_dt;
	live->gain_dt = model->gain_dt;
	live->dt_06 = model->dt_06;
	live->dt_24 = model->dt_24;
	live->dt_056 = model->dt_056;
	live->dt_08 = model->dt_08;
	live->half_dt = model->half_dt;
	live->ipm = model->ipm;
	live->lq_set = model->lq_set;
	utils_sys_unlock_cnt();
}

HFI_COLD_OS void foc_flux_configure(motor_all_state_t *motor) {
	const mc_configuration *c = motor->m_conf;
	// The interrupt may be running this observer. Build the model aside
	// and leave the state, so that a write does not disturb a turning motor.
	foc_flux_state_t model = {0}, *f = &model;
	float pm = c->foc_motor_flux_linkage;
	if (c->foc_observer_type != FOC_OBSERVER_SATURATED_FLUX || !(pm > 1e-6f) ||
			!(motor->p_lq > 0.f && motor->p_ld > 0.f && c->foc_motor_r > 0.f)) {
		// A later use starts from the angle of the observer before it.
		motor->m_flux.tracking = false;
		publish(&motor->m_flux, f, motor);
		return;
	}
	// Encoder and legacy HFI share the encoder hysteresis flag. A
	// different sensor mode will never update that flag on its own.
	if (c->foc_sensor_mode != FOC_SENSOR_MODE_HALL) {
		motor->m_using_hall = false;
	}
	if (c->foc_sensor_mode == FOC_SENSOR_MODE_SENSORLESS ||
			c->foc_sensor_mode == FOC_SENSOR_MODE_HALL ||
#ifdef HFI_SAT_FOC
			c->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI ||
#endif
			c->foc_sensor_mode == FOC_SENSOR_MODE_HFI_START) {
		motor->m_using_encoder = false;
	}

	// The stock inductance measurement includes a 0.9 factor. A measured
	// low-current secant overrides this estimate. Both ratios are independent
	// of the controller current limits.
	f->lq_set = c->foc_flux_lq > 0.f;
	float correction = f->lq_set ? .01f * c->foc_flux_lq : 1.f / .9f;
	f->lq = motor->p_lq * correction;
	// Apply a downward correction to both axes. An overestimate
	// of the pulse inductance can otherwise reverse the apparent
	// saliency of a nearly round rotor at zero current.
	f->ld = motor->p_ld * min_f(correction, 1.f);
	f->dead = foc_deadtime_fraction(c);
	f->gain = clip_f(1750.f * pm * sqrtf(max_f(0.f, .001f * c->foc_observer_gain)), 300.f, 4000.f);
	if (c->foc_sat_comp > 0.f && (c->foc_sat_comp_mode == SAT_COMP_FACTOR ||
			c->foc_sat_comp_mode == SAT_COMP_LAMBDA_AND_FACTOR)) {
		// Fractional fall in secant Lq when Lq(0)*Iq equals magnet flux.
		float drop = clip_f(c->foc_sat_comp, 0.f, .95f);
		float one_m_drop = 1.f - drop;
		float strength = 1.f / (one_m_drop * one_m_drop) - 1.f;
		float scale = f->lq / pm;
		// Estimate leakage from the d-axis path. Only the remaining
		// iron-dependent inductance rolls off. Solve for the knee
		// that gives the requested drop of the full secant at PM/Lq.
		float g = min_f(1.1f, motor->p_ld / f->lq);
		float salient = clip_f((.48f - g) * 5.f, 0.f, 1.f);
		float deep = salient * clip_f((drop - .08f) * 12.f, 0.f, 1.f);
		float floor = (.5f - .22f * deep) * motor->p_ld;
		f->leak = min_f(floor, f->lq * min_f(.5f, .875f * one_m_drop));
		float part = f->leak / f->lq;
		float ratio = (1.f - part) / (1.f - part - drop);
		f->knee = (ratio * ratio - 1.f) * (scale * scale);
		// On some IPMs the measured secant rises well above the pulse
		// inductance. The field maps show Ld rising with Iq on that
		// shoulder. Use a bounded fit to the measured ratio. Both axes
		// below share these coefficients to preserve reciprocity.
		float shoulder = clip_f(correction - 1.20f, 0.f, .40f);
		// A steep q-axis knee on a salient rotor displaces more
		// d-axis flux. Bound the extra coupling when extrapolating
		// the measured curvature beyond the calibration current.
		float mixed = g * g + 3.5f * shoulder * g * (1.f - g);
		f->cross = .22f * scale * mixed * (.35f + min_f(.65f, 2.f * strength));
		f->cross *= 1.f + clip_f(4.f * strength, 1.75f, 3.5f) * deep;
		f->coupling = max_f(-1.f, .23f - 4.f * shoulder + .10f * deep) * motor->p_ld;
	}
	publish(&motor->m_flux, f, motor);
}

HFI_COLD_OS void foc_flux_stop(motor_all_state_t *motor) {
	foc_flux_state_t *f = &motor->m_flux;
	observer_state *obs = &motor->m_observer_state;
	// Current disappears on release. Remove its flux before integrating the
	// open-circuit voltage and averaging the first two coasting estimates.
	float s, c;
	utils_fast_sincos_call(f->angle, &s, &c);
	motor->m_x1_prev = obs->x1 = c * obs->lambda_est;
	motor->m_x2_prev = obs->x2 = s * obs->lambda_est;
	f->tracking = false;
	motor->m_flux_controls_angle = false;
}

// t = 1 / sqrt(u), ratio = bias * t and inv_1p = 1 / (1 + ratio) without VSQRT or VDIV. The ratio
// is in [0, 1]. t is good to 1e-4 and inv_1p, a cubic fit, to 2e-3.
static inline __attribute__((always_inline)) void saturation_reciprocals_u(float u, float bias,
		const foc_consts_t *fk, float *t_out, float *ratio_out, float *inv_1p_out) {
	const float t = foc_fast_rsqrt(fk, u);
	const float r = bias * t;
	const float inv_1p = fk->sat_c0 +
			r * (fk->sat_c1 +
			r * (fk->sat_c2 +
			r * fk->sat_c3));
	*t_out = t;
	*ratio_out = r;
	*inv_1p_out = inv_1p;
}

// Branchless clamp to [-1, 1] scaled by 2 (folded into half_dead_a / half_dead_b).
static inline __attribute__((always_inline)) float clamp_unit_2x(float x) {
	return fabsf(x + 1.f) - fabsf(x - 1.f);
}

// The first update after another observer or a stop had the angle.
HFI_COLD_OS static void start(motor_all_state_t *motor, observer_state *obs, float phase) {
	foc_flux_state_t *f = &motor->m_flux;
	f->angle = phase;
	// The PLL can still have the old sign after an HFI reversal.
	f->speed = motor->m_speed_est_fast;
	f->z_alpha = f->z_beta = f->r_bias = 0.f;
	obs->lambda_est = motor->m_conf->foc_motor_flux_linkage;
}

// The flux step of that first update, with the bridge off. It stays off
// until the first timer preload takes effect. Advance open-circuit flux
// over that interval.
HFI_COLD_OS static void start_step(const motor_all_state_t *motor, float dt, float s, float c,
		float *da, float *db) {
	float turn = (.5f * dt) * motor->m_flux.speed;
#ifdef HW_HAS_PHASE_SHUNTS
	if (motor->m_conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		turn *= 2.f;
	}
#endif
	float em = motor->m_conf->foc_motor_flux_linkage * turn;
	*da = -em * (s + .5f * turn * c);
	*db = em * (c - .5f * turn * s);
}

// Single source of truth for steady-state IPM (tracking == true, ipm_only == true, pure leaf in RAM),
// steady-state non-IPM (tracking == true, ipm_only == false, -O2 in flash), and
// first-tick / dt-change (tracking == false, cold in flash).
static inline __attribute__((always_inline)) void foc_flux_step(motor_all_state_t *motor,
		observer_state *obs, float *phase, float i_alpha, float i_beta, float dt, bool tracking) {
	const foc_consts_t *fk = &g_foc_k;
	const mc_configuration *conf = motor->m_conf;
	const motor_state_t *st = &motor->m_motor_state;
	foc_flux_state_t *f = &motor->m_flux;
	if (!tracking) {
		start(motor, obs, *phase);
	}

	// Stage 1 (rotor frame): angle prediction, sincos, saturation model, and immediate
	// back-rotations (psi_a/psi_b and ga/gb) so s, c, psi_d, psi_q, gd, gq, gd_n, r, dt all
	// die before stationary dead-time/voltage integration.
	float spd = f->speed;
	float angle = f->angle + dt * spd;
	if (UTILS_UNLIKELY(fabsf(angle) > fk->pi)) {
		angle += angle > 0.f ? fk->neg_two_pi : fk->two_pi;
		if (!tracking) {
			while (UTILS_UNLIKELY(angle > fk->pi)) {
				angle -= fk->two_pi;
			}
			while (UTILS_UNLIKELY(angle < -fk->pi)) {
				angle += fk->two_pi;
			}
		}
	}
	// Approximate both components on [-pi/2, pi/2]. The norm error
	// averages below 1 ppm over a turn so it does not bias PM flux.
	float u = fk->half_pi - fabsf(angle);
	float u2 = u * u;
	float c = u * (1.f + u2 * (fk->sc_c1 + u2 * fk->sc_c2));
	float s = 1.f + u2 * (-.5f + u2 * (fk->sc_s2 + u2 * fk->sc_s3));
	if (angle < 0.f) {
		s = -s;
	}
	float id = c * i_alpha + s * i_beta;
	float iq = c * i_beta - s * i_alpha;

	// At fixed stationary current, (Id, Iq)' = (Iq, -Id). Write
	// psi_q = sec * Iq and Ldq = -cross_slope * Iq, including at Iq = 0.
	// Keep the local q slope separately for the current controller.
	float iq2 = iq * iq;
	float ld = f->ld;
	float cross_lq = f->cross_lq;
	float path = f->iron0 - cross_lq * id;
	float psi_d, sec, lqq, cross_slope;

	// With d-axis saturation inside the q-axis square root on IPMs, see publish.
	// Share one saturation_reciprocals_u instance across IPM and saturated SPM to save .icoderam.
	const bool is_ipm = f->ipm;
	if (is_ipm || f->knee > 0.f) {
		float u_sat, bias;
		float z = fk->zero, kd = fk->zero, bend = fk->zero;
		if (is_ipm) {
			float id2 = id * id;
			z = id2 * f->ld_inv_pm_sq_q;
			kd = f->knee_k * id;
			bend = (.5f * kd) * id * (1.f + z);
			bias = path + bend;
			u_sat = bias * bias + f->knee * iq2 * (path * path);
		} else {
			bias = 1.f;
			u_sat = 1.f + f->knee * iq2;
		}
		float t, ratio, inv_1p;
		saturation_reciprocals_u(u_sat, bias, fk, &t, &ratio, &inv_1p);
		float leak = f->leak;
		if (is_ipm) {
			// Wq = path^2 Iq^2 / (s_sat + bias). In the derivatives
			// the path and bias slopes enter as (path * bend' -
			// path' * bend) / s_sat. Reuse bend instead of expanding it.
			float proj = path * t;
			float iron = path * proj;
			float k_drop = f->coupling * (1.f - ratio);
			float slope = 1.f + 2.f * z;
			float bend_slope = (path * (kd * slope) + cross_lq * bend) * t;
			psi_d = obs->lambda_est + (ld - slope * k_drop) * id -
					cross_lq * iq2 * proj * (1.f - proj * inv_1p);
			sec = leak + iron;
			cross_slope = proj * (cross_lq + ratio * bend_slope);
			lqq = leak + iron * (ratio * ratio);
			ld += iq2 * t * (bend_slope * bend_slope) - (1.f + 6.f * z) * k_drop;
		} else {
			// Linear expansion with F = coupling * Id^2 / 2.
			float knee = f->knee;
			float k = f->coupling;
			float iron = path * t;
			ld -= k * (1.f - t);
			float t2 = t * t;
			float cs = (k * id) * (knee * t2 * t);
			float id_cs = id * cs;
			float half_id_cs = .5f * id_cs;
			cross_slope = cross_lq * t + cs;
			psi_d = obs->lambda_est + ld * id - cross_lq * (iq2 * (t * inv_1p));
			sec = leak + iron - half_id_cs;
			lqq = (leak + id_cs) + (iron - (id_cs + half_id_cs)) * t2;
		}
	} else {
		cross_slope = cross_lq;
		psi_d = obs->lambda_est + ld * id - .5f * cross_lq * iq2;
		sec = f->leak + path;
		lqq = sec;
	}

	// Contract the Hessian with (Iq, -Id) and rotate both psi and g to stationary frame
	// immediately so s, c, psi_d, psi_q, gd, gq, gd_n, r, dt all die before dead-time.
	float psi_q = sec * iq;
	float gd = iq * (ld - sec + cross_slope * id);
	float gq = psi_d - cross_slope * iq2 - lqq * id;
	f->lqq = max_f(f->leak, lqq);
	f->psi_d = psi_d;
	f->psi_q = psi_q;

	float psi_a = c * psi_d - s * psi_q;
	float psi_b = s * psi_d + c * psi_q;

	float r = conf->foc_temp_comp ? motor->m_res_temp_comp : conf->foc_motor_r;
	float r_dt = r * dt;
	float omega = fabsf(spd);
	float inv_pm = motor->p_flux_linkage_inv;
	float r_iq = r * iq;
	float copper = fabsf(r_iq) * inv_pm;
	float iq_spd = iq * spd;
	uint32_t iq_spd_bits;
	memcpy(&iq_spd_bits, &iq_spd, sizeof(iq_spd_bits));
	// Exact IEEE-754 finite check for iq_spd < 0.f (excludes -0.0f == 0x80000000u).
	if (UTILS_UNLIKELY(iq_spd_bits > 0x80000000u)) {
		// In regeneration the q-axis voltage can vanish before the
		// rotor stops. Suppress the ambiguity between a d-axis flux
		// error and an angle error where copper drop dominates.
		float w10 = omega + 10.f;
		if (copper > w10) {
			gd = copper < 2.f * w10 ? gd * (2.f - copper / w10) : fk->zero;
		}
	}
	float gd_n = gd * inv_pm;
	float gq_n = gq * inv_pm;
	float ga = c * gd_n - s * gq_n;
	float gb = s * gd_n + c * gq_n;

	// Stage 2 (stationary frame): voltage, dead-time, and resistance integration.
	float v_bus = st->v_bus;
	float vbus_inv = motor->m_vbus_inv;
	float inv = f->ld_inv_dead_dt * vbus_inv;
	float ia_inv = i_alpha * inv;
	float ib_inv = i_beta * inv;
	float half_ia = -.5f * ia_inv;
	float sq3_ib = fk->sqrt3_by_2 * ib_inv;
	float sa = clamp_unit_2x(ia_inv);
	float sb = clamp_unit_2x(half_ia + sq3_ib);
	float sd = clamp_unit_2x(half_ia - sq3_ib);
	float ria = r_dt * i_alpha;
	float rib = r_dt * i_beta;
	float za = f->z_alpha + ria;
	float zb = f->z_beta + rib;
	float half_volt = v_bus * f->half_volt_dt;
	float ma = st->mod_alpha_raw;
	float mb = st->mod_beta_raw;
	float va_n = ma - f->half_dead_a * (2.f * sa - sb - sd);
	float vb_n = mb - f->half_dead_b * (sb - sd);
	float x = obs->x1, y = obs->x2;
	float da, db;
	// With one update per PWM period the pulse straddles the sample.
	// With two updates the previous pulse starts at this sample.
#ifdef HW_HAS_PHASE_SHUNTS
	if (conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		float volt = 2.f * half_volt;
		float rb = 1.f + f->r_bias;
		da = volt * va_n - rb * ria;
		db = volt * vb_n - rb * rib;
	} else
#endif
	{
		float half_rb = .5f + .5f * f->r_bias;
		da = half_volt * va_n - half_rb * ria;
		db = half_volt * vb_n - half_rb * rib;
		x += da;
		y += db;
		if (conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL) {
			x += half_volt * (f->first_alpha - ma);
			y += half_volt * (f->first_beta - mb);
		}
	}
	if (!tracking) {
		x = psi_a;
		y = psi_b;
		if (motor->m_pwm_mode == FOC_PWM_DISABLED) {
			start_step(motor, dt, s, c, &da, &db);
		}
		f->tracking = true;
	}
	float ea = x - psi_a;
	float eb = y - psi_b;
	// Store advanced flux in CCM now so x, y, da, db all die before Stage 3.
	obs->x1 = x + da;
	obs->x2 = y + db;

	// Stage 3: normalize by magnet flux before combining the four reciprocals.
	// With dimensional fluxes their product can underflow on small motors.
	// The radial sensitivity is measured in units of a quarter of PM flux.
	float gq_n2 = gq_n * gq_n;
	float dn = gd_n * gd_n + gq_n2 + fk->flux_dn_min;
	float sensitivity = (gb * za - ga * zb) * f->inv_pm_4;
	float d_rad = sensitivity * sensitivity + (1.f + gq_n2);
	bool do_lambda = conf->foc_sat_comp_mode >= SAT_COMP_LAMBDA;
	float d_load = 1.f;
	if (do_lambda) {
		float load = iq * f->lq_inv_pm;
		d_load = 1.f + load * load;
	}
	float drop = r_iq * r_iq;
	float em_w = f->em_w_k * omega;
	float d_rbias = drop + em_w * em_w + fk->flux_rb_min;

	float p_nr = dn * d_rad;
	float p_lr = d_load * d_rbias;
	// Bit 1: the sensitivity reverses, as iq * speed or the sensitivity is zero or their signs differ
	uint32_t stage3_flags = (uint32_t)do_lambda;
	uint32_t sens_bits;
	memcpy(&sens_bits, &sensitivity, sizeof(sens_bits));
	if ((iq_spd_bits << 1) == 0u || (sens_bits << 1) == 0u || (int32_t)(iq_spd_bits ^ sens_bits) < 0) {
		stage3_flags |= 2u;
	}
	float inv_all = 1.f / (p_nr * p_lr);
	float inv_nr = inv_all * p_lr;
	float inv_lr = inv_all * p_nr;
	float norm = inv_nr * d_rad;
	float inv_rad = inv_nr * dn;
	float inv_rbias = inv_lr * d_load;

	float error = (ga * ea + gb * eb) * (norm * inv_pm);
	if (UTILS_UNLIKELY(fabsf(error) > .5f)) {
		error = error > 0.f ? .5f : -.5f;
	}
	float radial = (gb * ea - ga * eb) * inv_rad;
	float gain = min_f(fk->flux_gain_hi, f->gain_dt + f->dt_06 * omega);
	float ge = gain * error;
	float new_spd = spd + f->fs_quarter * gain * ge;
	float max_spd = f->max_spd;
	if (UTILS_UNLIKELY(fabsf(new_spd) > max_spd)) {
		new_spd = new_spd > 0.f ? max_spd : -max_spd;
	}
	f->speed = new_spd;
	float new_angle = angle + ge;
	f->angle = new_angle;

	// Track sensitivity to a relative resistance error. Project out the
	// angular component before correcting either resistance or PM flux.
	float decay = f->dt_24 + f->dt_056 * max_f(omega, fk->flux_cop_k * copper);
	// Limit the step to avoid alternating signs above 0.5 per sample.
	float d2 = 2.f * decay;
	if (UTILS_UNLIKELY(d2 > 1.f)) {
		d2 = 1.f;
		if (decay > 1.f) {
			decay = 1.f;
		}
	}
	float parallel = (ga * za + gb * zb) * norm;
	float k_z = 1.f - d2;
	float k_p = d2 * parallel;
	f->z_alpha = k_z * za + k_p * ga;
	f->z_beta = k_z * zb + k_p * gb;

	// Apply the decay and angle-error projection now so ea, eb, ga, gb, decay, error all die early.
	float pm = conf->foc_motor_flux_linkage;
	float dec_epm = decay * (error * pm);
	float x_out = obs->x1 - decay * ea + dec_epm * ga;
	float y_out = obs->x2 - decay * eb + dec_epm * gb;

	float rate = f->dt_08 * min_f(omega, fk->flux_w_cap);
	if (stage3_flags & 1u) {
		float inv_load = inv_lr * d_rbias;
		float pm_lim = f->pm_lim;
		// At high Iq most of the residual can be uncertainty in iron saturation.
		// Most estimates are interior. Form only the bound we reach.
		float estimate = obs->lambda_est + (.5f * rate) * gq_n * radial * inv_load;
		if (UTILS_UNLIKELY(fabsf(estimate - pm) > pm_lim)) {
			estimate = estimate > pm ? pm + pm_lim : pm - pm_lim;
		}
		obs->lambda_est = estimate;
	}
	float delta = f->inv_pm_4 * sensitivity * radial;
	float d_lim = fk->flux_d_lim;
	if (UTILS_UNLIKELY(fabsf(delta) > d_lim)) {
		delta = delta > 0.f ? d_lim : -d_lim;
	}
	if (stage3_flags & 2u) {
		delta *= fk->flux_d_rev;
	}
	float old = f->r_bias;
	float next_r = clip_f(old + rate * delta * drop * inv_rbias,
			fk->flux_rb_lo, fk->flux_rb_hi);
	f->r_bias = next_r;
	float dr = next_r - old;

	// Remove only the unexplained part of the flux drift.
	obs->x1 = x_out - dr * za;
	obs->x2 = y_out - dr * zb;
	// This estimate already refers to the sample instant. Cancel the
	// normal half-sample lag adjustment, preserving a user offset trim.
	*phase = new_angle + f->half_dt * motor->m_pll_speed;
}


HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA void foc_flux_update_slow(
		motor_all_state_t *motor, observer_state *obs, float *phase,
		float i_alpha, float i_beta, float dt) {
	foc_flux_state_t *f = &motor->m_flux;
	if (dt != f->dt) {
		fill_dt_terms(f, motor, dt);
	}
	if (!f->tracking) {
		foc_flux_step(motor, obs, phase, i_alpha, i_beta, dt, false);
	} else {
		foc_flux_update(motor, obs, phase, i_alpha, i_beta, dt);
	}
}

// In RAM. Of the observers this one has the most work in the interrupt.
// All steady-state models (IPM, SPM with knee, linear) stay in RAM so none become a flash worst case.
HFI_ICODE void foc_flux_update(motor_all_state_t *motor, observer_state *obs, float *phase,
		float i_alpha, float i_beta, float dt) {
	foc_flux_state_t *f = &motor->m_flux;
	if (UTILS_UNLIKELY(!f->tracking || dt != f->dt)) {
		foc_flux_update_slow(motor, obs, phase, i_alpha, i_beta, dt);
		return;
	}
	foc_flux_step(motor, obs, phase, i_alpha, i_beta, dt, true);
}

#endif
