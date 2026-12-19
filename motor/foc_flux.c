// SPDX-License-Identifier: GPL-3.0-or-later
// Flux observer for a salient machine with magnetic saturation.
#include "conf_general.h"
#include "utils_sys.h"
#include "foc_math.h"
#include <math.h>
#include "hfi_math.h"

// The interrupt takes the model as a whole: which of the two saturation
// surfaces it uses is decided here, from all of the coefficients.
HFI_COLD_OS static void publish(foc_flux_state_t *live, foc_flux_state_t *model) {
	model->iron0 = model->lq - model->leak;
	model->cross_lq = model->cross * model->lq;
	model->dead_a = model->dead * (1.f / 3.f);
	model->dead_b = model->dead * (float)ONE_BY_SQRT3;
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
	live->dead_a = model->dead_a;
	live->dead_b = model->dead_b;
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
		publish(&motor->m_flux, f);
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
			c->foc_sensor_mode == FOC_SENSOR_MODE_HFI_SAT ||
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
	publish(&motor->m_flux, f);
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
}

// Share one reciprocal between the dead-time soft sign and the two
// saturation terms, 1/s_sat and 1/(bias+s_sat).
static inline float saturation_reciprocals(float ld, float d_dead, float s_sat, float bias,
		float *t, float *inv_sum) {
	float s1 = bias + s_sat;
	float s_s1 = s_sat * s1;
	float inv_p1 = 1.f / (d_dead * s_s1);
	float inv_ss1 = inv_p1 * d_dead;
	*t = inv_ss1 * s1;
	*inv_sum = inv_ss1 * s_sat;
	return ld * (inv_p1 * s_s1);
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

// In RAM. Of the observers this one has the most work in the interrupt.
HFI_ICODE void foc_flux_update(motor_all_state_t *motor, observer_state *obs, float *phase,
		float i_alpha, float i_beta, float dt) {
	const mc_configuration *conf = motor->m_conf;
	const motor_state_t *st = &motor->m_motor_state;
	foc_flux_state_t *f = &motor->m_flux;
	const bool tracking = f->tracking;
	if (UTILS_UNLIKELY(!tracking)) {
		start(motor, obs, *phase);
	}

	float spd = f->speed;
	float omega = fabsf(spd);
	float angle = f->angle + dt * spd;
	utils_norm_angle_rad(&angle);
	// Approximate both components on [-pi/2, pi/2]. The norm error
	// averages below 1 ppm over a turn so it does not bias PM flux.
	float u = .5f * (float)M_PI - fabsf(angle);
	float u2 = u * u;
	float c = u * (1.f + u2 * (-.166041979f + u2 * .007607000f));
	float s = 1.f + u2 * (-.5f + u2 * (.041574780f - u2 * .001292100f));
	if (angle < 0.f) {
		s = -s;
	}
	float id = c * i_alpha + s * i_beta;
	float iq = c * i_beta - s * i_alpha;

	// At fixed stationary current, (Id, Iq)' = (Iq, -Id). Write
	// psi_q = sec * Iq and Ldq = -cross_slope * Iq, including at Iq = 0.
	// Keep the local q slope separately for the current controller.
	float vbus_dt = st->v_bus * dt;
	// Above zero also without dead time
	float d_dead = vbus_dt * f->dead + 1e-12f;
	float knee = f->knee;
	float iq2 = iq * iq;
	float ld = f->ld;
	float leak = f->leak;
	float k = f->coupling;
	float cross_lq = f->cross_lq;
	float path = f->iron0 - cross_lq * id;
	float inv, psi_d, sec, lqq, cross_slope;

	// With d-axis saturation inside the q-axis square root on IPMs, see publish
	if (f->ipm) {
		float load_d = id * ld * motor->p_flux_linkage_inv;
		float z = .25f * load_d * load_d;
		float kd = knee * k * id;
		float bend = .5f * kd * id * (1.f + z);
		float bias = path + bend;
		float s_sat = sqrtf(bias * bias + knee * iq2 * (path * path));
		float t, inv_sum;
		inv = saturation_reciprocals(ld, d_dead, s_sat, bias, &t, &inv_sum);

		// Wq = path^2 Iq^2 / (s_sat + bias). In the derivatives
		// the path and bias slopes enter as (path * bend' -
		// path' * bend) / s_sat. Reuse bend instead of expanding it.
		float ratio = bias * t;
		float proj = path * t;
		float iron = path * proj;
		float k_drop = k * (1.f - ratio);
		float slope = 1.f + 2.f * z;
		float bend_slope = (path * (kd * slope) + cross_lq * bend) * t;
		psi_d = obs->lambda_est + (ld - slope * k_drop) * id -
				cross_lq * iq2 * proj * (1.f - path * inv_sum);
		sec = leak + iron;
		cross_slope = proj * (cross_lq + ratio * bend_slope);
		lqq = leak + iron * ratio * ratio;
		ld += iq2 * t * bend_slope * bend_slope - (1.f + 6.f * z) * k_drop;
	} else {
		// Linear expansion with F = coupling * Id^2 / 2.
		float s_sat = knee > 0.f ? sqrtf(1.f + knee * iq2) : 1.f;
		float t, inv_sum;
		inv = saturation_reciprocals(ld, d_dead, s_sat, 1.f, &t, &inv_sum);
		float iron = path * t;
		ld -= k * (1.f - t);
		float t2 = t * t;
		float cs = (k * id) * (knee * t2 * t);
		float id_cs = id * cs;
		float half_id_cs = .5f * id_cs;
		cross_slope = cross_lq * t + cs;
		psi_d = obs->lambda_est + ld * id - cross_lq * (iq2 * inv_sum);
		sec = leak + iron - half_id_cs;
		lqq = (leak + id_cs) + (iron - (id_cs + half_id_cs)) * t2;
	}

	// Contract the Hessian with (Iq, -Id) before rotating to the
	// stationary frame. Use the unclamped slope for this derivative.
	float psi_q = sec * iq;
	float gd = iq * (ld - sec + cross_slope * id);
	float gq = psi_d - cross_slope * iq2 - lqq * id;
	f->lqq = max_f(leak, lqq);
	f->psi_d = psi_d;
	f->psi_q = psi_q;

	// Use the applied voltage before filtering. A filtered voltage
	// introduces a speed-dependent phase error.
	float ia_inv = i_alpha * inv;
	float ib_inv = i_beta * inv;
	float half_ia = -.5f * ia_inv;
	float sq3_ib = (float)SQRT3_BY_2 * ib_inv;
	float a = clip_f(ia_inv, -1.f, 1.f);
	float b = clip_f(half_ia + sq3_ib, -1.f, 1.f);
	float d = clip_f(half_ia - sq3_ib, -1.f, 1.f);
	float r = conf->foc_temp_comp ? motor->m_res_temp_comp : conf->foc_motor_r;
	float r_dt = r * dt;
	float ria = r_dt * i_alpha;
	float rib = r_dt * i_beta;
	float za = f->z_alpha + ria;
	float zb = f->z_beta + rib;
	float half_volt = (1.f / 3.f) * vbus_dt;
	float old = f->r_bias;
	float ma = st->mod_alpha_raw;
	float mb = st->mod_beta_raw;
	float va_n = ma - f->dead_a * (2.f * a - b - d);
	float vb_n = mb - f->dead_b * (b - d);
	float x = obs->x1, y = obs->x2;
	float da, db;
	// With one update per PWM period the pulse straddles the sample.
	// With two updates the previous pulse starts at this sample.
#ifdef HW_HAS_PHASE_SHUNTS
	if (conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		float volt = 2.f * half_volt;
		float rb = 1.f + old;
		da = volt * va_n - rb * ria;
		db = volt * vb_n - rb * rib;
	} else
#endif
	{
		float half_rb = .5f + .5f * old;
		da = half_volt * va_n - half_rb * ria;
		db = half_volt * vb_n - half_rb * rib;
		x += da;
		y += db;
		if (conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL) {
			x += half_volt * (f->first_alpha - ma);
			y += half_volt * (f->first_beta - mb);
		}
	}

	float psi_a = c * psi_d - s * psi_q;
	float psi_b = s * psi_d + c * psi_q;
	if (UTILS_UNLIKELY(!tracking)) {
		x = psi_a;
		y = psi_b;
		if (motor->m_pwm_mode == FOC_PWM_DISABLED) {
			start_step(motor, dt, s, c, &da, &db);
		}
		f->tracking = true;
	}
	float ea = x - psi_a;
	float eb = y - psi_b;
	x += da;
	y += db;

	float inv_pm = motor->p_flux_linkage_inv;
	float r_iq = r * iq;
	float copper = fabsf(r_iq) * inv_pm;
	float iq_spd = iq * spd;
	if (UTILS_UNLIKELY(iq_spd < 0.f)) {
		// In regeneration the q-axis voltage can vanish before the
		// rotor stops. Suppress the ambiguity between a d-axis flux
		// error and an angle error where copper drop dominates.
		float w10 = omega + 10.f;
		if (copper > w10) {
			gd = copper < 2.f * w10 ? gd * (2.f - copper / w10) : 0.f;
		}
	}
	float gd_n = gd * inv_pm;
	float gq_n = gq * inv_pm;
	float ga = c * gd_n - s * gq_n;
	float gb = s * gd_n + c * gq_n;

	// Normalize by magnet flux before combining the four reciprocals.
	// With dimensional fluxes their product can underflow on small motors.
	// The radial sensitivity is measured in units of a quarter of PM flux.
	float gq_n2 = gq_n * gq_n;
	float dn = gd_n * gd_n + gq_n2 + .09f;
	float sensitivity = (gb * za - ga * zb) * (4.f * inv_pm);
	float d_rad = sensitivity * sensitivity + (1.f + gq_n2);
	bool do_lambda = conf->foc_sat_comp_mode >= SAT_COMP_LAMBDA;
	float pm = conf->foc_motor_flux_linkage;
	float d_load = 1.f;
	if (do_lambda) {
		float load = f->lq * iq * inv_pm;
		d_load = 1.f + load * load;
	}
	float drop = r_iq * r_iq;
	float em_w = .38f * pm * omega;
	float d_rbias = drop + em_w * em_w + .001f;

	float p_nr = dn * d_rad;
	float p_lr = d_load * d_rbias;
	float inv_all = 1.f / (p_nr * p_lr);
	float inv_nr = inv_all * p_lr;
	float inv_lr = inv_all * p_nr;
	float norm = inv_nr * d_rad;
	float inv_rad = inv_nr * dn;
	float inv_rbias = inv_lr * d_load;

	float error = clip_f((ga * ea + gb * eb) * (norm * inv_pm), -.5f, .5f);
	float gain = min_f(.55f, dt * (f->gain + .6f * omega));
	float ge = gain * error;
	float fs = motor->p_fs;
	float new_spd = spd + .25f * gain * fs * ge;
	float max_spd = 1.5f * fs;
	if (UTILS_UNLIKELY(fabsf(new_spd) > max_spd)) {
		new_spd = new_spd > 0.f ? max_spd : -max_spd;
	}
	f->speed = new_spd;
	f->angle = angle + ge;

	// Track sensitivity to a relative resistance error. Project out the
	// angular component before correcting either resistance or PM flux.
	float decay = dt * (24.f + .56f * max_f(omega, .7f * copper));
	// Limit the step to avoid alternating signs above 0.5 per sample.
	float d2 = 2.f * decay;
	if (UTILS_UNLIKELY(d2 > 1.f)) {
		d2 = 1.f;
		if (decay > 1.f) {
			decay = 1.f;
		}
	}
	float parallel = (ga * za + gb * zb) * norm;
	f->z_alpha = za - d2 * (za - parallel * ga);
	f->z_beta = zb - d2 * (zb - parallel * gb);

	float rate = .8f * dt * min_f(omega, 300.f);
	float radial = (gb * ea - ga * eb) * inv_rad;
	if (do_lambda) {
		float inv_load = inv_lr * d_rbias;
		float pm_lim = .16f * pm;
		// At high Iq most of the residual can be uncertainty in iron saturation.
		// Most estimates are interior. Form only the bound we reach.
		float estimate = obs->lambda_est + (.5f * rate) * gq_n * radial * inv_load;
		if (UTILS_UNLIKELY(fabsf(estimate - pm) > pm_lim)) {
			estimate = estimate > pm ? pm + pm_lim : pm - pm_lim;
		}
		obs->lambda_est = estimate;
	}
	float delta = clip_f(4.f * sensitivity * radial * inv_pm, -.4f, .4f);
	// At steady speed sensitivity follows Iq / omega. Slow adaptation
	// during a reversal while its history still has the previous sign.
	if (iq_spd * sensitivity <= 0.f) {
		delta *= .1f;
	}
	float next_r = clip_f(old + rate * delta * drop * inv_rbias, -.38f, .68f);
	f->r_bias = next_r;
	float dr = next_r - old;

	// Remove only the unexplained part of the flux drift.
	float e_pm = error * pm;
	obs->x1 = x - dr * za - decay * (ea - e_pm * ga);
	obs->x2 = y - dr * zb - decay * (eb - e_pm * gb);
	// This estimate already refers to the sample instant. Cancel the
	// normal half-sample lag adjustment, preserving a user offset trim.
	*phase = f->angle + dt * (.5f * motor->m_pll_speed);
}
