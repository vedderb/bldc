// SPDX-License-Identifier: GPL-3.0-or-later
#include "conf_general.h"
#include "hfi_foc.h"
#include "ema.h"
#include "hfi_math.h"
#include <string.h>

// Where the d current of a profile without one follows MTPA, in parts of its load.
#define MTPA_AT .4f
// With less d current than this part of the q current MTPA gains little torque, and the
// tracker keeps the profile that it was calibrated with.
#define MTPA_LEAST .1f

static inline bool flux_active(const motor_all_state_t *m) {
	return m->m_conf->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX;
}

HFI_COLD_OS static void set_pll(motor_all_state_t *m, float phase, float speed) {
	m->m_pll_phase = m->m_phase_before_speed_est = phase;
	m->m_pll_speed = m->m_speed_est_fast = m->m_speed_est_faster = speed;
}

HFI_COLD_OS static void set_obs_flux(motor_all_state_t *m, float x1, float x2, float l_ia, float l_ib) {
	observer_state *obs = &m->m_observer_state;
	obs->lambda_est = m->m_conf->foc_motor_flux_linkage;
	obs->l_ia_last = l_ia;
	obs->l_ib_last = l_ib;
	obs->x1 = x1;
	obs->x2 = x2;
}

HFI_COLD_OS static float drive_limit(const volatile mc_configuration *c) {
	float high = c->l_current_max * c->l_current_max_scale;
	return high > 0.f && c->l_abs_current_max > 0.f ? min_f(c->l_abs_current_max, high) : 0.f;
}

HFI_COLD_OS float hfi_foc_current_limit(const volatile mc_configuration *c) {
	float low = -c->l_current_min * c->l_current_min_scale;
	return low > 0.f ? min_f(drive_limit(c), low) : 0.f;
}

HFI_COLD_OS bool hfi_foc_supported(const volatile mc_configuration *c, float rate) {
	float ld = c->foc_motor_l - .5f * c->foc_motor_ld_lq_diff;
	float dt = 2.f / rate;
	return c->motor_type == MOTOR_TYPE_FOC && rate >= 20000.f && rate <= HFI_FOC_MAX_KHZ * 1000.f &&
			c->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0 &&
			c->foc_motor_ld_lq_diff >= -.00995f * c->foc_motor_l && ld > 0.f &&
			c->foc_motor_r > 0.f && c->foc_motor_flux_linkage > 0.f &&
			c->foc_current_kp > 0.f && c->foc_current_kp * dt < .55f * ld &&
			c->foc_current_ki > 0.f && c->foc_current_ki * dt * dt < .10f * ld;
}

HFI_COLD_OS bool hfi_foc_has_profile(const volatile mc_configuration *c, float amps_per_count) {
	// The coefficients are normalized to the original measurement. The
	// current requested by a ride profile can change without a new fit.
	return fabsf(c->foc_lc_hfi_bias) <= 100.f * HFI_SAT_BIAS_MAX &&
			c->foc_lc_hfi_current >= .1f && c->foc_lc_hfi_current <= 3276.7f &&
			c->foc_lc_hfi_current >= 32.f * amps_per_count &&
			c->foc_lc_hfi_current <= c->l_abs_current_max;
}

HFI_COLD_OS bool hfi_foc_config_ok(const volatile mc_configuration *c, float amps_per_count) {
	return c->motor_type != MOTOR_TYPE_FOC || c->foc_sensor_mode != FOC_SENSOR_MODE_LC_HFI ||
			(hfi_foc_supported(c, c->foc_f_zv) && hfi_foc_has_profile(c, amps_per_count) &&
			drive_limit(c) >= 32.f * amps_per_count &&
			c->l_current_min * c->l_current_min_scale <= 0.f);
}

HFI_COLD_OS static void release(hfi_foc_t *h) {
	h->injecting = h->observer = h->locked = h->over = false;
	h->coast_time = 0.f;
	h->coast_turn = 0.f;
	h->lag = (hfi_vec_t){0};
}

HFI_COLD_OS void hfi_foc_reset(hfi_foc_t *h) {
	release(h);
	h->scanned = false;
}

HFI_COLD_OS static void update_crossover(hfi_foc_t *h, const motor_all_state_t *m) {
	const mc_configuration *c = m->m_conf;
	// Hand over while the bridge still has voltage for the carrier,
	// leaving room for the resistive drop.
	float bus = m->m_motor_state.v_bus;
	float drop = c->foc_motor_r * drive_limit(c);
	float cap = clip_f(.4f * (.5f * bus - drop), .08f * bus, .12f * bus) * m->p_flux_linkage_inv;
	h->crossover = clip_f(min_f(RPM2RADPS_f(c->foc_sl_erpm_hfi), cap), 30.f, 340.f);
	h->r_inv_pm = (flux_active(m) ? .30f : 1.f) * c->foc_motor_r * m->p_flux_linkage_inv;
}

static hfi_cal_t profile(const mc_configuration *c) {
	hfi_cal_t cal = {.invert = c->foc_lc_hfi_invert, .bias = .01f * c->foc_lc_hfi_bias,
			.floor = .01f * c->foc_lc_hfi_floor, .load = c->foc_lc_hfi_load,
			.slot = .01f * c->foc_lc_hfi_slot};
	for (int k = 0; k < HFI_SAT_TERMS; k++) {
		cal.cross[k] = .01f * c->foc_lc_hfi_cross[k];
	}
	return cal;
}

// The charge that takes a phase node from one rail to the other, in
// coulombs, for the bridges this runs on. The dead-time compensation
// changes little from three quarters of this to nearly twice.
#define NODE_CHARGE 1.8e-7f

// The flux of the q current against that of the magnets, with the bias on top as it saturates the iron
// too, above which the back-EMF no longer tells the motion of the rotor: an error of the inductance is then a
// large angle. It is trusted in full with half less of it.
#define EMF_FLUX_MAX 2.f
#define EMF_CARRIER .5f // Part of the carrier that is left with it
#define CARRIER_PEAK 2.f // Size of the carrier while the gain is up
// Part of the carrier that is left without load on low side shunts, and the least saliency for less of it.
#define IDLE_CARRIER .5f
#define IDLE_SALIENCY .17f

// The measurements that the pulse levels and the tracker were set up for.
HFI_COLD_OS static void settings(hfi_settings_t *cfg, const motor_all_state_t *m, float step) {
	const mc_configuration *c = m->m_conf;
	*cfg = (hfi_settings_t){.dt = m->p_dt, .current = c->foc_lc_hfi_current, .ld = m->p_ld, .lq = m->p_lq,
			.flux = c->foc_motor_flux_linkage, .resistance = c->foc_motor_r, .low_side = HFI_SAT_LOW_SIDE};
	float bus = m->m_motor_state.v_bus;
	hfi_sat_defaults(cfg, bus);
	// Tracking takes less carrier than the calibration, and more where less
	// of it turns with the rotor. The converter measures in steps, and the
	// carrier stands above two of them. A phase current that changes sign
	// moves the current by what the bus drives through Ld in the dead time.
	// A part of that is left, less where samples in V0 and V7 cancel it.
	float blank = c->foc_dt_us * 1e-6f, salient = 1.f - cfg->ld / cfg->lq;
	float left = hfi_sat_low_side(cfg) ? .7f : .4f;
	float dead = left * bus * blank / (cfg->ld * max_f(salient, .1f * left));
	float iron = drive_limit(c) * (1.f + max_f(.01f * c->foc_lc_hfi_bias, 0.f));
	cfg->trust = clip_f(2.f * (EMF_FLUX_MAX - m->p_lq * iron * m->p_flux_linkage_inv), 0.f, 1.f);
	float part = 1.f - (1.f - EMF_CARRIER) * cfg->trust;
	// The scan takes as little current as it can. The carrier has to stand out under load as well, and goes with
	// the most that the scan could have.
	float most = max_f(cfg->current, hfi_sat_reference(cfg, c->foc_lc_hfi_load, .44f * bus));
	cfg->run = clip_f(part * max_f(dead, 2.f * step / max_f(salient, .05f)), .0075f * part * most, .12f * most);
	cfg->idle = 1.f;
	if (hfi_sat_low_side(cfg)) {
		cfg->idle -= (1.f - IDLE_CARRIER) * clip_f(16.f * (salient - IDLE_SALIENCY), 0.f, 1.f);
	}
	// With more than a quarter of the bus the bridge runs out of room for
	// it beside the voltage that drives the current.
	float room = .0625f * bus * cfg->dt / cfg->ld;
	cfg->run = min_f(cfg->run, room);
	cfg->peak = min_f(CARRIER_PEAK, room / cfg->run);
	// A current that moves the charge of a phase node within the dead
	// time does not leave the phase waiting through it.
	cfg->dead = blank / cfg->dt;
	cfg->hold_inv = blank * (1.f / NODE_CHARGE);
}

static bool same_profile(const hfi_foc_t *h, const mc_configuration *c) {
	const hfi_cal_t *cal = &h->sat.cal;
	hfi_cal_t now = profile(c);
	return cal->invert == now.invert && cal->bias == now.bias && cal->floor == now.floor && cal->load == now.load &&
			h->slot == now.slot && !memcmp(cal->cross, now.cross, sizeof(now.cross));
}

// Compare with the running carrier. The configuration may have been
// overwritten in place, so comparing two configuration pointers is unsafe.
HFI_COLD_OS bool hfi_foc_reconfigure(hfi_foc_t *h, const motor_all_state_t *m) {
	const mc_configuration *c = m->m_conf;
	const hfi_settings_t *cfg = &h->cfg;
	float ld = m->p_ld;
	float lq = m->p_lq;
	hfi_sat_normalize_axes(&ld, &lq);
	update_crossover(h, m);
	if (c->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI &&
			c->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0 && cfg->dt == m->p_dt &&
			cfg->ld == ld && cfg->lq == lq && cfg->current == c->foc_lc_hfi_current &&
			same_profile(h, c)) {
		return true;
	}
	h->scanned = false;
	return !h->injecting;
}

// Ride profiles can lower the SVM limit while we are injecting. Use the same voltage budget for the current
// controller and both pulses.
HFI_COLD_OS static __attribute__((noinline)) void set_ceiling(hfi_foc_t *h, const motor_all_state_t *m, float volts) {
	float ceiling = min_f(.95f, m->m_conf->l_max_duty);
	h->ceiling_s3 = ceiling * (float)SQRT3_BY_2;
	float limit = ceiling - min_f(volts * g_foc_k.sqrt3 * m->m_vbus_inv, .5f * ceiling);
	if (m->p_overmod_radius > 1.f) {
		// control_current multiplies max_duty by this factor.
		limit *= m->p_overmod_radius_inv;
	}
	h->duty_max = limit;
}

// How far the rotor turns for its back-EMF, at the present currents
HFI_COLD_OS static __attribute__((noinline)) void set_turns(hfi_settings_t *cfg, const motor_all_state_t *m) {
	float flux, lq, r = .5f * cfg->resistance * cfg->dt;
	foc_flux_turning(m, &flux, &lq);
	float k = cfg->trust / flux;
	cfg->turns = (hfi_turn_t){k * m->m_motor_state.v_bus * (1.f / 3.f) * cfg->dt, k * (lq - r), k * (lq + r)};
}

// Runs at 1 kHz in a thread, for what follows the currents and the errors more slowly than the PWM period, and
// at the start.
HFI_COLD_OS void hfi_foc_slow(hfi_foc_t *h, const motor_all_state_t *m, float dt) {
	if (h->locked) {
		hfi_sat_level(&h->sat, &h->cfg, m->m_motor_state.v_bus);
		hfi_sat_errors(&h->sat, &h->cfg, dt);
		hfi_sat_gains(&h->sat, &h->cfg, m->m_motor_state.iq_filter);
		set_ceiling(h, m, h->sat.volts);
		set_turns(&h->cfg, m);
	}
}

// Scan the stationary motor. On a falling speed crossing take the angle
// and speed of the observer and keep the current controller running.
HFI_COLD_OS static bool start(hfi_foc_t *h, motor_all_state_t *m, bool moving) {
	const mc_configuration *c = m->m_conf;
	hfi_settings_t *cfg = &h->cfg;
	hfi_cal_t cal = profile(c);
	settings(cfg, m, h->step);
	if (!hfi_foc_supported(c, c->foc_f_zv) || !hfi_sat_valid(cfg, cal)) {
		h->sat.status = HFI_BAD_CONFIG;
		return false;
	}
	h->mod_mag = 0.f;
	h->next = (hfi_vec_t){0};
	if (moving) {
		hfi_sat_seed(&h->sat, cfg, cal, m->m_phase_now_observer + m->m_speed_est_fast * m->p_dt,
				m->m_speed_est_fast);
	} else {
		h->scanned = false;
		hfi_sat_init(&h->sat, cfg, cal);
		m->m_motor_state.vd_int = m->m_motor_state.vq_int = 0.f;
		set_pll(m, 0.f, 0.f);
	}
	h->transfer = false;
	h->least = cal.bias < 0.f ? -1e9f : cal.floor * cal.load;
	h->slot = cal.slot;
	h->span = hfi_sat_span(cal.bias, cal.floor);
	// A profile with no d current has its saliency without it. With MTPA on,
	// the d current is then the part of the q current that MTPA asks for at
	// MTPA_AT times the load of the profile, with the detected inductances.
	float q2 = 2.f * c->foc_motor_ld_lq_diff * MTPA_AT * cal.load;
	if (c->foc_mtpa_mode != MTPA_MODE_OFF && q2 > 0.f && cal.bias == 0.f && cal.floor == 0.f) {
		float l = c->foc_motor_flux_linkage;
		float b = (l - sqrtf(l * l + q2 * q2)) / q2;
		if (b < -MTPA_LEAST) {
			h->sat.bias = b;
			h->least = -1e9f;
			h->span = hfi_sat_span(h->sat.bias, 0.f);
		}
	}
	h->rising = (uint16_t)(.01f / cfg->dt);
	h->still = !moving;
	h->locked = moving;
	hfi_foc_slow(h, m, 0.f);
	h->observer = false;
	h->injecting = true;
	m->m_hfi.observer_zero_time = 0.f;
	return true;
}

// Preserve the pole through the first normal observer update. MxLemming
// integrates rotor flux, while Ortega integrates stator flux.
HFI_COLD_OS static void handover(motor_all_state_t *m) {
	const mc_configuration *c = m->m_conf;
	const motor_state_t *st = &m->m_motor_state;
	if (c->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX) {
		// Seed from the tracked pole. foc_flux_update reconstructs both
		// stator flux components from the incoming current measurement.
		m->m_cc_was_hfi = false;
		m->m_flux.tracking = false;
		return;
	}
	float l = m->p_lq;
	if (c->foc_observer_type == FOC_OBSERVER_MXLEMMING ||
			c->foc_observer_type == FOC_OBSERVER_MXLEMMING_LAMBDA_COMP) {
		l = 0.f;
	}
	float lam = c->foc_motor_flux_linkage;
	float sn, cs;
	utils_fast_sincos_call(st->phase, &sn, &cs);
	float ia = cs * st->id - sn * st->iq;
	float ib = sn * st->id + cs * st->iq;
	// MxLemming subtracts the change of L * i, with L along the current.
	float i2 = st->id * st->id + st->iq * st->iq;
	float li = c->foc_motor_l + (i2 > .01f ? c->foc_motor_ld_lq_diff * (st->iq * st->iq / i2 - .5f) : 0.f);
	set_obs_flux(m, cs * lam + l * ia, sn * lam + l * ib, li * ia, li * ib);
}

// Restore rotor flux before the off-state observer starts integrating
// terminal voltages. Its history can be stale after a long HFI run.
HFI_COLD_OS void hfi_foc_stop(hfi_foc_t *h, motor_all_state_t *m) {
	observer_state *obs = &m->m_observer_state;
	if (h->injecting && h->locked) {
		float lam = m->m_conf->foc_motor_flux_linkage;
		float sn, cs;
		utils_fast_sincos_call(m->m_motor_state.phase, &sn, &cs);
		set_obs_flux(m, cs * lam, sn * lam, 0.f, 0.f);
	}
	h->scanned = h->injecting ? h->locked : h->observer;
	if (h->observer) {
		h->sat.angle = m->m_motor_state.phase;
		h->sat.speed = m->m_speed_est_fast;
	}
	if (h->injecting || h->observer) {
		m->m_x1_prev = obs->x1;
		m->m_x2_prev = obs->x2;
	}
	release(h);
}

// With the bridge off the back-EMF vector rotates in the same direction
// as the rotor. Its cross product with a lagging copy gives the sign
// even when a long coast has allowed the integrated flux to drift.
HFI_COLD_OS void hfi_foc_coast(hfi_foc_t *h, const motor_all_state_t *m) {
	// Average the signed rotation too. At low voltage the last ADC
	// sample alone can reverse the apparent direction of travel.
	float x = m->m_motor_state.v_alpha;
	float y = m->m_motor_state.v_beta;
	float alpha = m->p_alpha_speed_fast;
	h->terminal[2] = h->terminal[1];
	h->terminal[1] = h->terminal[0];
	h->terminal[0] = (hfi_vec_t){x, y};
	ema_step(&h->coast_turn, h->lag.x * y - h->lag.y * x, alpha);
	ema_step(&h->lag.x, x, alpha);
	ema_step(&h->lag.y, y, alpha);
	if (h->coast_time < HFI_COAST_SLOW) {
		h->coast_time += m->p_dt;
	}
}

// E = omega * j * psi. Seed both the phase and the current integrators
// at the measured open-circuit voltage before enabling the bridge.
HFI_COLD_OS bool hfi_foc_catch_rotor(const hfi_foc_t *h, motor_all_state_t *m) {
	motor_state_t *st = &m->m_motor_state;
	float x = st->v_alpha, y = st->v_beta;
	// A single ADC count is a large angle step on a low-flux rotor.
	// For a rotating vector, V = lag + tau * d(lag)/dt. The component
	// lost to the filter is perpendicular to lag. Estimate it from the
	// averaged cross product, retaining the raw voltage in a transient.
	float lag2 = h->lag.x * h->lag.x + h->lag.y * h->lag.y;
	if (x * x + y * y < .25f * .25f && lag2 > .0002f && fabsf(h->coast_turn) < .65f * lag2) {
		float turn = h->coast_turn / lag2;
		x += .65f * (h->lag.x - h->lag.y * turn - x);
		y += .65f * (h->lag.y + h->lag.x * turn - y);
	}
	if (flux_active(m) && h->coast_time >= HFI_COAST_TIME) {
		// Reject slot ripple at pickup. The three-point mean lags by
		// one sample and has gain (1 + 2 cos(turn)) / 3. Estimate
		// turn from RMS voltage since the mean can vanish at speed.
		const hfi_vec_t *v = h->terminal;
		float power = 0.f;
		for (int i = 0; i < 3; ++i) {
			power += v[i].x * v[i].x + v[i].y * v[i].y;
		}
		float turn = sqrtf(power * (1.f / 3.f)) * (m->p_dt * m->p_flux_linkage_inv);
		if (turn > .1f && turn < .6f) {
			float u = (v[0].x + v[1].x + v[2].x) * (1.f / 3.f);
			float w = (v[0].y + v[1].y + v[2].y) * (1.f / 3.f);
			// Expand exp(j*turn) divided by the gain through turn^4.
			float t2 = turn * turn;
			float p = (1.f / 6.f) * t2 * (1.f + .25f * t2);
			float re = 1.f - p;
			float im = copysignf(turn * (1.f + p), h->coast_turn);
			x = re * u - im * w;
			y = re * w + im * u;
		}
	}
	float emf = sqrtf(x * x + y * y);
	float speed = emf * m->p_flux_linkage_inv;

	// The sign comes from the angle between the terminal voltage and
	// its filtered value. Scale the pickup threshold with sample rate.
	float step = flux_active(m) ? .009f : (400.f / 3.f) * m->p_dt;
	// Clipping can leave just one changing phase. In that case the
	// voltage is large enough, but the cross product is only roundoff.
	if (emf < .06f || fabsf(h->coast_turn) < .001f * emf * emf) {
		return false;
	}
	float rotation = h->coast_turn;
	// A well-resolved EMF rotating against its own lag gives both
	// polarity and direction below the normal pickup threshold. The
	// scan is for a rotor at rest, and one that rolls turns away from
	// the angle that it finds.
	bool slow = h->coast_time >= HFI_COAST_SLOW;
	if (speed * m->p_dt < step && (!(slow || flux_active(m)) || speed < (slow ? 12.f : 45.f) ||
			emf < .0025f * st->v_bus || fabsf(rotation) < (slow ? .01f : .035f) * emf * emf)) {
		return false;
	}
	if (rotation < 0.f) {
		speed = -speed;
		emf = -emf;
	}
	float inv = 1.f / speed;
	set_obs_flux(m, y * inv, -x * inv, 0.f, 0.f);
	float phase = utils_fast_atan2_call(-x * inv, y * inv);
	m->m_phase_now_observer = phase;
	set_pll(m, phase, speed);
	st->vd_int = 0.f;
	mc_foc_cc_decoupling_mode mode = m->m_conf->foc_cc_decoupling;
	st->vq_int = emf;
	if (mode == FOC_CC_DECOUPLING_BEMF || mode == FOC_CC_DECOUPLING_CROSS_BEMF) {
		st->vq_int -= foc_bemf(m->m_conf, speed);
	}
	return true;
}

// Duty control without the downramp PI sets the current limit as a
// placeholder target and limits the voltage with max_duty instead.
static inline bool duty_clamped(const motor_all_state_t *m) {
	return m->m_was_control_duty && !m->duty_was_pi;
}

// At zero duty that shorts the phases to brake. A small duty from an
// input deadband counts as zero.
static inline bool duty_short(const motor_all_state_t *m) {
	return duty_clamped(m) && fabsf(m->m_motor_state.max_duty) < .001f;
}

// Use measured torque current while duty is clamped.
static inline float torque_current(const motor_all_state_t *m) {
	return duty_clamped(m) ? m->m_motor_state.iq_filter : m->m_motor_state.iq_target;
}

// Keep HFI until the back-EMF is comparable with the winding voltage drop.
static inline float handover_speed(const hfi_foc_t *h, const motor_all_state_t *m) {
	float drop = min_f(fabsf(torque_current(m)) * h->r_inv_pm, HFI_FOC_HANDOVER_LIMIT);
	return max_f(drop, h->crossover);
}

// The rest of transfer_ready, for a tracker speed above the crossover.
HFI_COLD_OS static __attribute__((noinline)) bool transfer_ready_fast(const hfi_foc_t *h,
		const motor_all_state_t *m, float tracker) {
	float speed = fabsf(m->m_speed_est_fast);
	float threshold = handover_speed(h, m);
	// The first angle correction after a braking handoff also appears
	// in the differentiated speed. Let it decay before switching back.
	bool braking = h->sat.speed * torque_current(m) < 0.f;
	if (braking) {
		threshold = min_f(1.15f * threshold, HFI_FOC_HANDOVER_LIMIT);
	}
	bool settled = !braking || m->m_hfi.observer_zero_time >= 4.f * HFI_SAT_SPEED_TAU;
	return (settled && speed > threshold && tracker > threshold) || tracker > HFI_FOC_HANDOVER_LIMIT;
}

// Decide on V7 after writing PWM. Consume the decision at the next V0.
// With low side shunts this is part of the longest tracking interrupt.
static inline bool transfer_ready(const hfi_foc_t *h, const motor_all_state_t *m) {
	float tracker = fabsf(h->sat.speed);
	// Both thresholds are at least the crossover, which update_crossover keeps below
	// HFI_FOC_HANDOVER_LIMIT, so that below it there is nothing to decide.
	if (UTILS_LIKELY(tracker <= h->crossover)) {
		return false;
	}
	return transfer_ready_fast(h, m, tracker);
}

// V7 is idle in ordinary V0 control. Seed the tracker here so the first
// injected V0 has the whole PWM deadline available to the current loop.
HFI_COLD_OS bool hfi_foc_reenter(hfi_foc_t *h, motor_all_state_t *m) {
	float w = m->m_speed_est_fast;
	float speed = fabsf(w);
	float limit = handover_speed(h, m);
	bool braking = torque_current(m) * w < 0.f;
	// Return below the speed at which injection gave up the angle.
	limit *= braking ? .88f : .58f;
	if (speed >= limit) {
		return true;
	}
	if (!start(h, m, true)) {
		return false;
	}
	h->transfer = transfer_ready(h, m);
	return true;
}

// Startup and handover, kept out of hfi_foc_sample so that it stays small in RAM.
HFI_COLD_OS static __attribute__((noinline)) bool sample_cold(hfi_foc_t *h, motor_all_state_t *m) {
	if (h->observer) {
		return true;
	}
	if (!h->injecting) {
		// The inertia keeps the speed during a short release, and the
		// tracker only needs an angle that is less than 90 degrees off.
		float turn = h->sat.speed * h->coast_time;
		if (h->scanned && h->coast_time < HFI_COAST_SLOW && fabsf(turn) < 2.f) {
			float phase = h->sat.angle + turn;
			utils_norm_angle_rad_call(&phase);
			m->m_phase_now_observer = phase;
			set_pll(m, phase, h->sat.speed);
			return start(h, m, true);
		}
		h->observer = h->coast_time > 0.f ? hfi_foc_catch_rotor(h, m) : fabsf(m->m_speed_est_fast) > 75.f;
		update_crossover(h, m);
		if (h->observer) {
			return true;
		}
		if (!start(h, m, false)) {
			return false;
		}
		m->m_phase_now_observer = 0.f;
		return true;
	}
	if (flux_active(m)) {
		m->m_speed_est_fast += .65f * (h->sat.speed - m->m_speed_est_fast);
	}
	handover(m);
	h->injecting = false;
	h->observer = true;
	return true;
}

// The scan, until the pole is found. The current controller holds zero
// volts and sees no current, and neither does the filtered overcurrent
// check. A pulse above the absolute limit means another motor than the
// calibrated one.
HFI_COLD_OS static __attribute__((noinline)) bool sample_scan(hfi_foc_t *h, motor_all_state_t *m, float ix, float iy) {
	hfi_sat_t *s = &h->sat;
	float limit = m->m_conf->l_abs_current_max;
	if (ix * ix + iy * iy > limit * limit) {
		h->over = true;
		return false;
	}
	if (!hfi_sat_v0(s, &h->cfg, (hfi_vec_t){ix, iy},
			(hfi_vec_t){m->m_motor_state.mod_alpha_measured, m->m_motor_state.mod_beta_measured})) {
		return false;
	}
	motor_state_t *st = &m->m_motor_state;
	st->i_alpha = s->current.x;
	st->i_beta = s->current.y;
	if (s->status == HFI_TRACKING) {
		// Finding the pole is a change of coordinates, not a speed step.
		set_pll(m, s->angle, s->speed);
		h->locked = h->scanned = true;
		hfi_foc_slow(h, m, 0.f);
	}
	m->m_phase_now_observer = s->angle;
	return true;
}

// Called before the regular observer and Park transform at V0.
HFI_ICODE bool hfi_foc_sample_xy(hfi_foc_t *h, motor_all_state_t *m, float ix, float iy) {
	// h->injecting and h->observer are mutually exclusive, so !h->injecting covers both.
	if (UTILS_UNLIKELY(!h->injecting || h->transfer)) {
		return sample_cold(h, m);
	}
	if (UTILS_UNLIKELY(!h->locked)) {
		return sample_scan(h, m, ix, iy);
	}
	hfi_sat_t *s = &h->sat;
	if (UTILS_UNLIKELY(!hfi_sat_v0(s, &h->cfg, (hfi_vec_t){ix, iy},
			(hfi_vec_t){m->m_motor_state.mod_alpha_measured, m->m_motor_state.mod_beta_measured}))) {
		return false;
	}
	motor_state_t *st = &m->m_motor_state;
	st->i_alpha = s->current.x;
	st->i_beta = s->current.y;
	m->m_phase_now_observer = s->angle;
	return true;
}


// The d current beside the q current q. A rotor keeps its saliency with little d current at a small load,
// and with d current each step of the angle turns into torque. So its share grows with the load, up to
// that of the calibration at the largest q current of the profile.
static inline __attribute__((always_inline)) float d_current(const hfi_foc_t *h, float bias, float q) {
	return max_f(bias * q * min_f(q * h->sat.q_inv, 1.f), h->least);
}

// The currents of hfi_foc_limits during the scan, while the d current rises and with the
// phases shorted to brake. Tail-called from hfi_foc_limits so the hot path stays a pure leaf.
HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA void limits_cold(hfi_foc_t *h, motor_all_state_t *m,
		float *id, float *iq) {
	const motor_state_t *st = &m->m_motor_state;
	hfi_sat_t *s = &h->sat;
	float volts;
	if (!h->locked) {
		*iq = 0.f;
		*id = 0.f;
		volts = h->cfg.startup;
	} else {
		float q = fabsf(*iq);
		// With duty clamped the set current is a limit, and the q current is
		// what the duty, or with the phases shorted the back-EMF, drives.
		bool clamped = duty_clamped(m);
		float set = q;
		if (clamped) {
			q = fabsf(st->iq_filter);
		}
		if (!duty_short(m)) {
			float q_max = m->p_current_max_abs * h->span;
			*iq = clamp_abs_f(*iq, q_max);
			q = min_f(q, q_max);
		}
		// With the duty set, the d current follows the measured q current, and the
		// MTPA part of it would turn the torque with each step of that current.
		float bias = clamped ? s->cal.bias : s->bias;
		*id = d_current(h, bias, q);
		if (h->rising) {
			// Until that current is there the saliency can be the wrong
			// way round. The estimate keeps its angle, and a rotor at
			// rest gets no torque.
			if (!(h->least > 0.f) || st->id > .8f * h->least) {
				h->rising = 0;
			} else {
				h->rising--;
				s->hold = 2;
				if (h->still) {
					*iq = 0.f;
				}
			}
		}
		// The brake leaves the short once the current is as large as the
		// set current. The d current must not be what takes it there.
		if (clamped && duty_short(m)) {
			*id = min_f(*id, max_f(.8f * set - q, 0.f));
		}
		volts = s->volts;
	}
	set_ceiling(h, m, volts);
	m->m_motor_state.max_duty = clamp_abs_f(m->m_motor_state.max_duty, h->duty_max);
}

// Reserve modulation for the carrier before PI anti-windup. The ordinary
// battery, thermal and current-vector limits are applied after this.
HFI_ICODE void hfi_foc_limits(hfi_foc_t *h, motor_all_state_t *m, float *id, float *iq) {
	if (UTILS_UNLIKELY(!h->locked || h->rising || duty_clamped(m))) {
		limits_cold(h, m, id, iq);
		return;
	}
	// Some motors keep their saliency under load only with d current,
	// and some have none without d current either. The q current leaves
	// room for it in the current limit.
	hfi_sat_t *s = &h->sat;
	float q = fabsf(*iq), q_max = m->p_current_max_abs * h->span;
	if (UTILS_UNLIKELY(q > q_max)) {
		q = q_max;
		*iq = *iq > 0.f ? q : -q;
	}
	*id = d_current(h, s->bias, q);
	m->m_motor_state.max_duty = clamp_abs_f(m->m_motor_state.max_duty, h->duty_max);
}

// A brake that shorts the phases leaves no voltage for the current
// controller, and the d current that some motors need for their
// saliency would be gone. Hold it with the voltage on d that its
// resistive drop and the proportional gain of the controller ask for.
// The q axis stays shorted. Other duty control takes the ordinary path.
// Tail-called from voltage_v0_core with duty clamped, so the hot path
// needs no stack frame or callee-saved registers.
HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool voltage_v0_clamped_mod(
		hfi_foc_t *h, motor_all_state_t *m, float norm, hfi_vec_t *mod) {
	const motor_state_t *st = &m->m_motor_state;
	float bx = st->mod_alpha_raw, by = st->mod_beta_raw;
	if (duty_short(m)) {
		const mc_configuration *c = m->m_conf;
		// The q current turns into d voltage with the speed.
		float vd = (c->foc_motor_r * st->id_target + c->foc_current_kp * (st->id_target - st->id) -
				h->sat.speed * m->p_lq * st->iq) * norm;
		// The carrier keeps the half of the voltage that it has at the least.
		vd = clamp_abs_f(vd, .5f * h->ceiling_s3);
		bx += vd * st->phase_cos;
		by += vd * st->phase_sin;
	}
	float mag = sqrtf(bx * bx + by * by);
	h->mod_mag = mag;
	float inv_norm = st->v_bus * (2.f / 3.f);
	float room = (h->ceiling_s3 - mag) * inv_norm;
	return hfi_sat_pulse_mod(&h->sat, &h->cfg, mod, &h->next, room, norm, bx, by,
			st->phase_cos, st->phase_sin);
}

static inline __attribute__((always_inline)) bool voltage_v0_core(hfi_foc_t *h, motor_all_state_t *m,
		float norm, hfi_vec_t *mod) {
	if (UTILS_UNLIKELY(h->locked && duty_clamped(m))) {
		return voltage_v0_clamped_mod(h, m, norm, mod);
	}
	const foc_consts_t *fk = &g_foc_k;
	const motor_state_t *st = &m->m_motor_state;
	float bx = st->mod_alpha_raw, by = st->mod_beta_raw;
	float mag = sqrtf(bx * bx + by * by);
	h->mod_mag = mag;
	float inv_norm = st->v_bus * fk->two_by_3;
	float room = (h->ceiling_s3 - mag) * inv_norm;
	return hfi_sat_pulse_mod(&h->sat, &h->cfg, mod, &h->next, room, norm, bx, by,
			st->phase_cos, st->phase_sin);
}

HFI_ICODE bool hfi_foc_voltage_v0_mod(hfi_foc_t *h, motor_all_state_t *m, float norm, hfi_vec_t *mod) {
	return voltage_v0_core(h, m, norm, mod);
}

#ifdef HW_HAS_DUAL_PARALLEL
// norm is 1.5 over the bus voltage, which the current controller has.
HFI_ICODE_SINGLE bool hfi_foc_voltage_v0(hfi_foc_t *h, motor_all_state_t *m, float norm, uint32_t duty[3]) {
	hfi_vec_t mod;
	if (UTILS_UNLIKELY(!voltage_v0_core(h, m, norm, &mod))) {
		return false;
	}
	foc_svm_ram(mod.x, mod.y, m, duty, duty + 1, duty + 2);
	return true;
}

HFI_ICODE void hfi_foc_voltage_v7(hfi_foc_t *h, motor_all_state_t *m, uint32_t duty[3]) {
	foc_svm_ram(h->next.x, h->next.y, m, duty, duty + 1, duty + 2);
}
#endif


HFI_ICODE void hfi_foc_seven(hfi_foc_t *h, motor_all_state_t *m, const float abc[3]) {
	// With low side shunts there is no sample at V7
	if (abc && !hfi_sat_low_side(&h->cfg)) {
		hfi_sat_v7(&h->sat, &h->cfg, abc);
	}
	m->m_hfi.observer_zero_time += h->cfg.dt;
	h->transfer = h->locked && transfer_ready(h, m);
}
