// SPDX-License-Identifier: GPL-3.0-or-later
// Temperature of the winding from its resistance, without a sensor and without a test current.
//
// What goes in, less the copper loss of the detected resistance and the shaft power of the detected flux linkage, is
//
//   y = c x + wl (L + b (i - 0.3))
//
// in parts of the copper loss of the detected resistance at the full current, with the copper loss c = i^2, the shaft
// power wl and the current i. x is the rise of the resistance. L and b take up what the flux model has wrong, at 30 %
// current and with the current, so that it does not read as resistance. The power is sqrt(|v|^2 |i|^2 - q^2) with the
// reactive power q of the flux model, so the angle is not in it.
//
// A thermal model carries the winding between measurements: it heats by h with the copper loss and cools towards the
// air. A Kalman filter has x, h, L and b. Slow and loaded the copper loss is large and the resistance is measured
// well. Braking, at small or changing currents and with field weakening only the model runs.
//
// The result is one standard deviation below the estimate. The winding is most likely hotter, and the current is only
// limited by heat that is certain.
//
// h and b belong to the motor and are kept when the power is off. Without h a ride that starts at speed, where the
// resistance does not show, has no limit. h is less certain after each start, so that a wrong one is learned again. The
// detection starts both over.
#include "foc_math.h"
#include "mc_interface.h"
#include "mcpwm_foc.h"
#include "conf_general.h"
#include "utils_math.h"
#include <math.h>
#include <string.h>

// The resistance of a switch at 25 C in ohm. The part of the detected resistance that is the bridge has the temperature
// of the board. Without it the winding reads low, by that part.
#ifndef HW_R_FET
#define HW_R_FET		0.0f
#endif
#ifdef HW_HAS_PHASE_SHUNTS
#define R_BRIDGE		(HW_R_FET + CURRENT_SHUNT_RES)
#else
#define R_BRIDGE		(HW_R_FET + 0.5f * CURRENT_SHUNT_RES)
#endif

#define ALPHA			0.00393f			// Copper, 1 / K
#define FET_ALPHA		0.005f				// Of the switches, 1 / K
#define PERIOD			0.1f				// s
#define TAU_W			200.0f				// Winding to the air, s
#define H0				0.006f				// Heating at full current before it is learned, and one sigma, 1 / s
#define I_REF			0.3f				// Current of L, over the full one
#define NOISE_WL		0.003f				// Error of the shaft power, of the copper loss and at no load
#define NOISE_C			0.02f
#define NOISE_0			3e-4f
#define CORR			20.0f				// Samples that are not independent
#define START			(25.0f * ALPHA)		// Winding to air at the start, one sigma
#define START_H			0.2f				// More one sigma of a kept h, over h
#define START_L			0.06f				// One sigma of L and b before they are learned
#define START_B			0.08f
#define SHOWN			(25.0f * ALPHA)		// Most that the result shows before there is a measurement
#define DRIVE			0.15f				// Least q current of a measurement, and most d current, over the full one
#define STEADY			0.05f				// Most change of the q current between two, over the full one
#define SPEED			50.0f				// Least speed of a measurement, rad/s

static volatile backup_temp_t *backup(const motor_all_state_t *motor) {
	return &g_backup.temp_est[motor != (const motor_all_state_t*)mcpwm_foc_get_motor_state(false)];
}

// Older detections without a sensor stored 0, which says nothing about the temperature then
static float base_temp(const mc_configuration *conf) {
	return conf->foc_temp_comp_base_temp != 0.0f ? conf->foc_temp_comp_base_temp : MCCONF_FOC_TEMP_COMP_BASE_TEMP;
}

static void start(foc_temp_t *f, const motor_all_state_t *motor, float air) {
	const mc_configuration *conf = motor->m_conf;
	const volatile backup_temp_t *k = backup(motor);
	const bool keep = g_backup.temp_est_init_flag == BACKUP_VAR_INIT_CODE && k->i_full > 0.0f &&
			k->r == conf->foc_motor_r && k->flux == conf->foc_motor_flux_linkage;

	memset(f, 0, sizeof(*f));
	f->init = true;
	f->r = conf->foc_motor_r;
	f->flux = conf->foc_motor_flux_linkage;
	f->air = f->x[0] = air;
	f->i_full = keep ? k->i_full : conf->l_current_max;
	f->x[1] = keep ? k->h : H0;
	f->x[3] = keep ? k->b : 0.0f;
	f->p[0][0] = SQ(START);
	f->p[1][1] = keep ? k->var_h + SQ(START_H * k->h) : SQ(H0);
	f->p[2][2] = SQ(START_L);
	f->p[3][3] = keep ? k->var_b : SQ(START_B);
}

static void save(const foc_temp_t *f, const motor_all_state_t *motor) {
	volatile backup_temp_t *k = backup(motor);
	k->h = f->x[1];
	k->b = f->x[3];
	k->var_h = f->p[1][1];
	k->var_b = f->p[3][3];
	k->i_full = f->i_full;
	k->r = f->r;
	k->flux = f->flux;
	g_backup.temp_est_init_flag = BACKUP_VAR_INIT_CODE;
}

// The thermal model over dt, with the copper loss c. L and b only drift.
static void predict(foc_temp_t *f, float c, float dt) {
	// Growth of the variances per second, and that of x at full current over that at rest
	static const float walk[4] = {1e-6f, 1e-10f, 2.4e-6f, 1e-9f}, heated = 30.0f;
	const float g = dt / TAU_W, a = 1.0f - g, d = dt * c;
	f->x[0] += d * f->x[1] - g * (f->x[0] - f->air);

	// P = F P F' with the derivatives of the line above in the first row of F
	float t[4];
	for (int j = 0; j < 4; j++) {
		t[j] = a * f->p[0][j] + d * f->p[1][j];
	}
	t[0] = a * t[0] + d * t[1];
	for (int j = 0; j < 4; j++) {
		f->p[0][j] = f->p[j][0] = t[j];
	}
	for (int i = 0; i < 4; i++) {
		f->p[i][i] += dt * walk[i] * (i == 0 ? 1.0f + heated * c : 1.0f);
	}
}

// part is that of the winding in the detected resistance
static void balance(foc_temp_t *f, float c, float part, float wl, float i, float y) {
	const float h[4] = {c * part, 0.0f, wl, wl * (i - I_REF)};
	float ph[4], e = y, s = CORR * (SQ(NOISE_WL * wl) + SQ(NOISE_C * c) + SQ(NOISE_0));
	for (int j = 0; j < 4; j++) {
		ph[j] = f->p[j][0] * h[0] + f->p[j][2] * h[2] + f->p[j][3] * h[3];
		e -= h[j] * f->x[j];
	}
	s += h[0] * ph[0] + h[2] * ph[2] + h[3] * ph[3];
	for (int j = 0; j < 4; j++) {
		f->x[j] += ph[j] / s * e;
		for (int k = 0; k < 4; k++) {
			f->p[j][k] -= ph[j] * ph[k] / s;
		}
	}
	// The winding is not colder than the air, and the others move by their correlation with it. Not above 25 C, as a
	// board that was hot at the start says nothing about the motor.
	const float low = fminf(f->air, 0.0f) - f->x[0];
	if (low > 0.0f) {
		const float k = low / f->p[0][0];
		for (int j = 0; j < 4; j++) {
			f->x[j] += k * f->p[j][0];
		}
	}
	f->x[1] = fmaxf(f->x[1], 2e-4f);
}

// From the timer thread
void foc_temp_update(motor_all_state_t *motor, float dt) {
	foc_temp_t *f = &motor->m_pid->temp;
	const mc_configuration *conf = motor->m_conf;
	const motor_state_t *st = &motor->m_motor_state;

	// Another motor was detected
	if (f->r != conf->foc_motor_r || f->flux != conf->foc_motor_flux_linkage) {
		f->init = false;
	}
	// The board has the temperature of the air when it starts. The filter of its sensor has to settle.
	if (!f->init) {
		motor->m_pid->m_res_est = conf->foc_motor_r;
		f->wait += dt;
		if (f->wait > 0.5f) {
			start(f, motor, (mc_interface_temp_fet_filtered() - base_temp(conf)) * ALPHA);
		}
		return;
	}

	f->sum_t += dt;
	f->sum_n++;
	if (motor->m_state == MC_STATE_RUNNING) {
		f->sum_i2 += SQ(st->id) + SQ(st->iq);
	}
	// In open loop the angle is not that of the rotor, and the pulses of the older HFI modes and of audio are in the
	// voltage without the current that they make
	const bool forced = motor->m_phase_override || motor->m_phase_observer_override ||
			motor->m_control_mode >= CONTROL_MODE_HANDBRAKE;
	const bool pulses = motor->m_audio.mode != MC_AUDIO_OFF ||
			(motor->m_cc_was_hfi && conf->foc_sensor_mode != FOC_SENSOR_MODE_LC_HFI);
	if (motor->m_state == MC_STATE_RUNNING && !forced && !pulses) {
		const float w = motor->m_speed_est_fast, vm = st->v_bus * (1.0f / 1.5f), lam = conf->foc_motor_flux_linkage;
		const float id = st->id, iq = st->iq, i2 = SQ(id) + SQ(iq);
		const foc_vec2_t dead = foc_dead_mod(motor, st->i_alpha, st->i_beta);
		const float v2 = (SQ(st->mod_alpha_raw - dead.a) + SQ(st->mod_beta_raw - dead.b)) * SQ(vm);
		// The flux of the current with its saturation when the flux observer runs, else from the saturation model
		const bool sat = motor->m_flux.tracking;
		const float psi_d = lam + (sat ? motor->m_flux.psi_d - motor->m_observer_state.lambda_est :
				motor->m_sat.ld * id - motor->m_sat.psi_x);
		const float psi_q = sat ? motor->m_flux.psi_q : motor->m_sat.lq * iq;
		const float q = w * (psi_d * id + psi_q * iq);
		f->sum_run++;
		f->sum_i += sqrtf(i2);
		f->sum_id += id;
		f->sum_iq += SIGN(w) * iq;
		f->sum_y += sqrtf(fmaxf(v2 * i2 - SQ(q), 0.0f)) - w * (psi_d * iq - psi_q * id) - conf->foc_motor_r * i2;
		f->sum_wl += w * lam * iq;
	}
	if (f->sum_t < PERIOD) {
		return;
	}

	const float n = 1.0f / f->sum_n, i_inv = 1.0f / f->i_full;
	const float c = f->sum_i2 * n * SQ(i_inv), iq = f->sum_iq * n * i_inv;
	const float p_inv = n * SQ(i_inv) / conf->foc_motor_r;
	const float bridge = HW_R_FET > 0.0f ? fminf(R_BRIDGE / conf->foc_motor_r, 0.5f) : 0.0f;
	const float board = mc_interface_temp_fet_filtered() - base_temp(conf);
	const float hot = bridge * FET_ALPHA * board;
	// A board that was hot when it started
	f->air = fminf(f->air, board * ALPHA);
	predict(f, c, f->sum_t);
	// Driving at a steady current. Braking and small currents, which are mostly ripple, have too large errors, and with
	// field weakening the flux of the d axis current is not known well enough. The thermal model goes on alone.
	if (f->sum_run == f->sum_n && iq > DRIVE && fabsf(iq - f->iq_last) < STEADY &&
			fabsf(f->sum_id) * n * i_inv < DRIVE && fabsf(motor->m_speed_est_fast) > SPEED) {
		balance(f, c, 1.0f - bridge, f->sum_wl * p_inv, f->sum_i * n * i_inv, f->sum_y * p_inv - c * hot);
	}
	f->iq_last = iq;
	if (UTILS_IS_NAN(f->x[0] + f->x[2])) {
		f->init = false;
		return;
	}
	if (conf->m_motor_temp_sens_type == TEMP_SENSOR_ESTIMATE) {
		save(f, motor);
	}
	utils_truncate_number(&f->x[0], -0.5f, 2.0f);
	motor->m_pid->m_res_est = conf->foc_motor_r * (1.0f + (1.0f - bridge) * f->x[0] + hot);
	const float low = fmaxf(f->x[0] - sqrtf(fmaxf(f->p[0][0], 0.0f)), fminf(f->x[0], fminf(f->air, SHOWN)));
	f->winding = base_temp(conf) + low * (1.0f / ALPHA);
	f->sum_t = f->sum_i2 = f->sum_i = f->sum_id = f->sum_iq = f->sum_y = f->sum_wl = 0.0f;
	f->sum_n = f->sum_run = 0;
}
