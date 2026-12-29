// SPDX-License-Identifier: GPL-3.0-or-later
// Temperature of the winding from its resistance, without a sensor and without a test current.
//
// What goes in, less the copper loss of the detected resistance and the shaft power of the detected flux linkage, is
//
//   y = c (x + o) + v i + j c^2 + wl (l + b (i - 0.3) + b2 (i - 0.3)^2 + w (sp - 0.3))
//
// in parts of the copper loss of the detected resistance at the full current, with the copper loss c = i^2, the shaft
// power wl, the current i and the speed sp. x is the rise of the resistance of the winding. The power is
// sqrt(|v|^2 |i|^2 - q^2) with the reactive power q of the flux model, so the angle is not in it. l, b, b2 and w take
// up what the flux model and the voltages have wrong, so that it does not read as resistance. o is what is wrong at
// standstill, with the temperature that the winding had when the resistance was detected.
//
// v is the voltage that the dead time compensation leaves, over the copper drop at the full current. It is in phase
// with the current, so it reads as a resistance that falls with the current. On a bench it was 70 mV of a drop of
// 1.5 V, which is a third of the resistance at a sixth of the current, and the same as 80 K. The current changes much
// faster than the temperature, and that tells it.
//
// j is the switches. They are warmer than the board reads, by their own loss, and their resistance rises with it: with
// the square of the current, and at once, where the winding takes seconds. It is only a state where the bridge is a
// tenth of the detected resistance or more. Below that it is too small to tell, and it would take from the winding.
//
// Slow and loaded the copper loss is large and the resistance is measured well. At a launch or a stop it is most of the
// power, and there the product of voltage and current is taken as it is. Fast, the shaft power is tens of times the
// copper loss and nothing is measured. A thermal model carries the winding there, and it is most of the estimate:
//
//   x' = h c (1 + x) - q (x - s)
//   s' = r q (x - s) - g (1 + 3 sp) (s - a) + fe sp
//
// The winding heats with the copper loss, and passes the heat on to the iron s. The iron also heats with the iron loss,
// and cools to the air a, faster in motion. The five values belong to the motor and to how it is mounted.
//
// An extended Kalman filter has the temperatures, the logarithms of the five values and the terms of the balance as
// states. It starts every ride as cold as the board. The values and the terms are kept when the power is off, and the
// next ride starts from them. The terms get more certain with the time that they were measured for. The values do not,
// as the cooling is not the same on every ride.
//
// The board has the temperature of the air when it starts, but not later, and the air where the vehicle is ridden may
// not be that where it was kept. The board follows the air and warms with the load,
//
//   board' = gb (a + 30 K c - board)
//
// so its rate of change tells the air. gb is a state of the filter too.
//
// The result is one standard deviation below the estimate. The winding is most likely hotter, and the current is only
// limited by heat that is certain. The detection starts all of it over.
#include "foc_math.h"
#include "mc_interface.h"
#include "mcpwm_foc.h"
#include "conf_general.h"
#include "utils_math.h"
#include "utils_sys.h"
#include "timer.h"
#include "crc.h"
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

// The states: the temperatures, the thermal values and the terms of the balance, which are kept, gb and l
enum {X, S, A, LH, LQ, LR, LG, LF, B, B2, W, O, V, J, LB, L, N};
#define THERMAL			B					// States before this one are in the thermal model
_Static_assert(N == FOC_TEMP_STATES && LH + FOC_TEMP_KEPT == LB, "States of the temperature estimate");
// Of the symmetric covariance the upper triangle is stored, row after row
#define AT(i, j)		((i) * (2 * N - 1 - (i)) / 2 + (j))
#define P(i, j)			f->p[(i) <= (j) ? AT(i, j) : AT(j, i)]

#define ALPHA			0.00393f			// Copper, 1 / K
#define FET_ALPHA		0.005f				// Of the switches, 1 / K
#define PERIOD			0.1f				// s
#define I_REF			0.3f				// Current and speed of l, over the full ones
#define SP_REF			0.3f
#define NOISE_WL		0.01f				// Error of the shaft power, of the copper loss and at no load
#define NOISE_C			0.01f
#define NOISE_0			2e-4f
#define NOISE_I			0.16f				// Of the copper loss, per variance of the current in a period
#define NOISE_MAX		0.01f				// Most variance of the current in a period, over the full one squared
#define LOW_NOISE_WL	0.13f				// Error of the shaft power and of the copper loss at a launch or a stop. All
#define LOW_NOISE_C		0.026f				// periods of one have the same error, so each counts for less.
#define LOW_WL			2.0f				// Most shaft power there, over the copper loss
#define LOW_SPEED		2000.0f				// and highest speed, rad/s. The angle is sampled at 1 kHz.
#define LOW_DROP		0.008f				// Least resistive voltage there, over the supply
#define TIMING			1.5f				// The voltage follows the current by this much of 1 / f_zv
#define DRIVE			0.15f				// Least q current of a measurement, and most d current, over the full one
#define STEADY			0.05f				// Most change of the q current between two, over the full one
#define SPEED			50.0f				// Least speed of a measurement, rad/s
#define FAR				3.0f				// A measurement further off than this many sigma counts as one that is this far off
#define JUNCTION_MIN	0.1f				// Least part of the bridge in the detected resistance for j
#define COLD			(8.0f * ALPHA)		// Winding to board at the start, one sigma
#define AIR				(10.0f * ALPHA)		// Air to the board at the start, one sigma
#define BOARD_T			5.0f				// Time over which the board is compared, s
#define BOARD_NOISE		(0.01f * ALPHA)		// Error of its rate of change, 1 / s
#define BOARD_LOAD		(30.0f * ALPHA)		// Board to air at the full copper loss
#define WALK			1e-6f				// Growth of the variances of the temperatures and of l per second
#define WALK_L			2.4e-6f
#define LEARNED			900					// Measurements after which the terms are more certain at the next start,
#define SAVE_MIN		100					// after which a new motor replaces the one that is kept,
#define LEARNED_MOST	27					// most times that this counts,
#define LEARNED_GAIN	2.0f				// and the information of each, over that before anything is learned
#define RANGE			5.0f				// Most that a state is off its first value, in sigma
#define KEPT_STEP		(1.0f / 25.0f)		// Resolution of what is kept, in sigma
#define LOG_STEP		0.05f				// and of the full current and speed, as logarithm

// Before they are learned: values and one sigma. The iron cools to the air in 12 min at rest.
static const float first[N] = {[LH] = -5.2983f, [LQ] = -3.6889f, [LR] = -1.3863f, [LG] = -6.6f, [LF] = -8.5172f,
		[LB] = -5.2983f};
static const float sigma[N] = {[X] = COLD, [S] = COLD, [A] = AIR, [LH] = 0.7f, [LQ] = 0.5f, [LR] = 0.6f, [LG] = 0.6f,
		[LF] = 0.8f, [B] = 0.08f, [B2] = 0.05f, [W] = 0.04f, [O] = 0.08f, [V] = 0.05f, [J] = 0.1f, [LB] = 1.0f,
		[L] = 0.06f};

static volatile backup_temp_t *backup(const motor_all_state_t *motor) {
	return &g_backup.temp_est[motor != (const motor_all_state_t*)mcpwm_foc_get_motor_state(false)];
}

// Older detections without a sensor stored 0, which says nothing about the temperature then
static float base_temp(const mc_configuration *conf) {
	return conf->foc_temp_comp_base_temp != 0.0f ? conf->foc_temp_comp_base_temp : MCCONF_FOC_TEMP_COMP_BASE_TEMP;
}

// The part of the detected resistance that is the bridge
static float bridge_part(const mc_configuration *conf) {
	return HW_R_FET > 0.0f ? fminf(R_BRIDGE / conf->foc_motor_r, 0.5f) : 0.0f;
}

static uint8_t to_log(float x) {
	return (uint8_t)fminf(fmaxf(logf(fmaxf(x, 1.0f)) * (1.0f / LOG_STEP) + 0.5f, 1.0f), 255.0f);
}

// Over what is kept and the resistance and flux linkage that it belongs to
static uint16_t check(const foc_temp_t *f) {
	return crc16((uint8_t*)&f->r, offsetof(foc_temp_t, kept.check) - offsetof(foc_temp_t, r));
}

static void start(foc_temp_t *f, const motor_all_state_t *motor, float air) {
	const mc_configuration *conf = motor->m_conf;

	memset(f, 0, sizeof(*f));
	f->init = true;
	f->time = timer_time_now();
	f->r = conf->foc_motor_r;
	f->flux = conf->foc_motor_flux_linkage;
	f->kept = *backup(motor);
	if (f->kept.check != check(f) || f->kept.i_full == 0) {
		memset(&f->kept, 0, sizeof(f->kept));
		f->kept.i_full = to_log(conf->l_current_max);
		// The speed where the back-EMF is the supply voltage
		f->kept.speed_full = to_log(motor->m_motor_state.v_bus * (float)ONE_BY_SQRT3 / fmaxf(f->flux, 1e-9f));
	}
	f->i_full = expf(f->kept.i_full * LOG_STEP);
	f->speed_full = expf(f->kept.speed_full * LOG_STEP);
	for (int j = 0; j < N; j++) {
		f->x[j] = first[j];
		P(j, j) = SQ(sigma[j]);
		if (j >= LH && j < LB) {
			f->x[j] += f->kept.values[j - LH] * KEPT_STEP * sigma[j];
		}
		if (j >= B && j < LB) {
			P(j, j) /= 1.0f + LEARNED_GAIN * f->kept.learned;
		}
	}
	if (bridge_part(conf) < JUNCTION_MIN) {
		f->x[J] = P(J, J) = 0.0f;
	}
	// The motor is as cold as the board, until the measurements say otherwise
	f->board = f->x[X] = f->x[S] = f->x[A] = air;
	f->low = fminf(air, 0.0f);
	P(X, S) = P(X, X);
}

// Not before there is something to keep, because the settings can be the default ones for some time after a firmware
// update, and what was learned of the motor would be lost then
static void save(foc_temp_t *f, const motor_all_state_t *motor) {
	if (!f->kept.learned && f->n < SAVE_MIN) {
		return;
	}
	for (int j = LH; j < LB; j++) {
		f->kept.values[j - LH] = (int8_t)roundf((f->x[j] - first[j]) / (KEPT_STEP * sigma[j]));
	}
	f->kept.check = check(f);
	utils_sys_lock_cnt();
	*backup(motor) = f->kept;
	utils_sys_unlock_cnt();
}

// The thermal model over dt with the copper loss c and the speed sp. The other states only drift.
static void predict(foc_temp_t *f, float c, float sp, float dt) {
	float *x = f->x, *tx = f->work[0], *ts = f->work[1], fx[THERMAL] = {0.0f}, fs[THERMAL] = {0.0f};
	const float h = expf(x[LH]), q = expf(x[LQ]), r = expf(x[LR]), g = expf(x[LG]) * (1.0f + 3.0f * sp), fe = expf(x[LF]);
	const float heat = h * c * (1.0f + x[X]), flow = q * (x[X] - x[S]), out = g * (x[S] - x[A]);

	// The derivatives of the two lines below, for P = F P F'
	fx[X] = 1.0f + dt * (h * c - q);
	fx[S] = dt * q;
	fx[LH] = dt * heat;
	fx[LQ] = -dt * flow;
	fs[X] = dt * r * q;
	fs[S] = 1.0f - dt * (r * q + g);
	fs[A] = dt * g;
	fs[LQ] = fs[LR] = dt * r * flow;
	fs[LG] = -dt * out;
	fs[LF] = dt * fe * sp;
	x[X] += dt * (heat - flow);
	x[S] += dt * (r * flow - out + fe * sp);

	for (int j = 0; j < N; j++) {
		float a = 0.0f, b = 0.0f;
		for (int k = 0; k < THERMAL; k++) {
			a += fx[k] * P(k, j);
			b += fs[k] * P(k, j);
		}
		tx[j] = a;
		ts[j] = b;
	}
	float pxx = 0.0f, pxs = 0.0f, pss = 0.0f;
	for (int k = 0; k < THERMAL; k++) {
		pxx += tx[k] * fx[k];
		pxs += tx[k] * fs[k];
		pss += ts[k] * fs[k];
	}
	for (int j = A; j < N; j++) {
		P(X, j) = tx[j];
		P(S, j) = ts[j];
	}
	P(X, X) = pxx + dt * WALK;
	P(X, S) = pxs;
	P(S, S) = pss + dt * WALK;
	P(A, A) += dt * WALK;
	P(L, L) += dt * WALK_L;
}

// Takes a measurement that is off by e, with the derivatives h in work[0] and the variance noise of its own. One that
// is far off is moved closer: a wrong one does little then, and the filter still follows when it was the filter that
// was wrong.
static void measure(foc_temp_t *f, float e, float noise) {
	const float *h = f->work[0];
	float *ph = f->work[1], *p = f->p, s = noise;
	for (int j = 0; j < N; j++) {
		float a = 0.0f;
		for (int i = 0; i < N; i++) {
			a += P(j, i) * h[i];
		}
		ph[j] = a;
		s += h[j] * a;
	}
	if (SQ(e) > SQ(FAR) * s) {
		e = SIGN(e) * FAR * sqrtf(s);
	}
	for (int j = 0; j < N; j++) {
		const float k = ph[j] / s;
		f->x[j] += k * e;
		for (int i = j; i < N; i++) {
			*p++ -= k * ph[i];
		}
	}
}

// Takes a measurement y of the balance. part is that of the winding in the detected resistance.
static void balance(foc_temp_t *f, float c, float part, float wl, float i, float sp, float y, float noise) {
	float *h = f->work[0];
	memset(h, 0, sizeof(f->work[0]));
	h[X] = c * part;
	h[B] = wl * (i - I_REF);
	h[B2] = wl * SQ(i - I_REF);
	h[W] = wl * (sp - SP_REF);
	h[O] = c;
	h[V] = i;
	h[J] = SQ(c);
	h[L] = wl;
	for (int j = 0; j < N; j++) {
		y -= h[j] * f->x[j];
	}
	measure(f, y, noise);
	if (++f->n >= LEARNED) {
		f->n = 0;
		f->kept.learned = MIN(f->kept.learned + 1, LEARNED_MOST);
	}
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
	// The board has the temperature of the air when it starts. The filter of its sensor has to settle, and the supply has
	// to be there, as the speeds are in parts of the one that it allows.
	if (!f->init) {
		motor->m_pid->m_res_est = conf->foc_motor_r;
		f->wait = st->v_bus > conf->l_min_vin ? f->wait + dt : 0.0f;
		if (f->wait > 0.5f) {
			start(f, motor, (mc_interface_temp_fet_filtered() - base_temp(conf)) * ALPHA);
		}
		return;
	}

	// The thread sleeps for 1 ms after its work, so the time is measured
	const uint32_t now = timer_time_now();
	const float t = timer_calc_diff(f->time, now);
	f->sum.n++;
	if (motor->m_state == MC_STATE_RUNNING) {
		f->sum.i2 += SQ(st->id) + SQ(st->iq);
	}
	// In open loop the angle is not that of the rotor, and the pulses of the older HFI modes and of audio are in the
	// voltage without the current that they make. With LC-HFI the angle is that of the rotor from standstill.
	const bool hfi = motor->m_cc_was_hfi;
	const bool forced = motor->m_phase_override || (motor->m_phase_observer_override && !hfi) ||
			motor->m_control_mode >= CONTROL_MODE_HANDBRAKE;
	const bool pulses = motor->m_audio.mode != MC_AUDIO_OFF || (hfi && conf->foc_sensor_mode != FOC_SENSOR_MODE_LC_HFI);
	if (motor->m_state == MC_STATE_RUNNING && !forced && !pulses) {
		const float w = motor->m_speed_est_fast, vm = st->v_bus * (1.0f / 1.5f), lam = conf->foc_motor_flux_linkage;
		const float id = st->id, iq = st->iq, i2 = SQ(id) + SQ(iq);
		const foc_vec2_t dead = foc_dead_mod(motor, st->i_alpha, st->i_beta);
		const float va = (st->mod_alpha_raw - dead.a) * vm, vb = (st->mod_beta_raw - dead.b) * vm;
		// The flux of the current with its saturation when the flux observer runs, else from the saturation model
		const bool sat = motor->m_flux.tracking;
		const float psi_d = lam + (sat ? motor->m_flux.psi_d - motor->m_observer_state.lambda_est :
				motor->m_sat.ld * id - motor->m_sat.psi_x);
		const float psi_q = sat ? motor->m_flux.psi_q : motor->m_sat.lq * iq;
		const float tq = psi_d * iq - psi_q * id, q = w * (psi_d * id + psi_q * iq);
		f->sum.id += id;
		f->sum.iq += iq;
		// For the low speeds: the power as it is, the torque per pole pair, and the angle since the start of the
		// period with what the slope of a line through it takes
		f->sum.angle += f->sum.n_angle ? utils_angle_difference_rad(st->phase, f->phase) : 0.0f;
		f->sum.a += f->sum.angle;
		f->sum.ta += t * f->sum.angle;
		f->sum.t += t;
		f->sum.tt += SQ(t);
		f->sum.pd += va * st->i_alpha + vb * st->i_beta;
		f->sum.tq += tq;
		f->sum.q += q;
		f->sum.fast |= fabsf(w) > LOW_SPEED;
		f->sum.n_angle++;
		if (!hfi && !motor->m_phase_observer_override) {
			f->sum.n_run++;
			f->sum.y += sqrtf(fmaxf((SQ(va) + SQ(vb)) * i2 - SQ(q), 0.0f)) - w * tq;
			f->sum.wl += w * lam * iq;
		}
	}
	f->phase = st->phase;
	if (t < PERIOD) {
		return;
	}
	f->time = now;

	const float n = f->sum.n, i_inv = 1.0f / (n * f->i_full), p_inv = i_inv / (f->i_full * conf->foc_motor_r);
	const float c = f->sum.i2 * p_inv * conf->foc_motor_r, i = sqrtf(c), id = f->sum.id * i_inv, iq = f->sum.iq * i_inv;
	const float speed = fabsf(motor->m_speed_est_fast), sp = speed / f->speed_full;
	const float board = mc_interface_temp_fet_filtered() - base_temp(conf);
	const float bridge = bridge_part(conf), part = 1.0f - bridge, hot = bridge * FET_ALPHA * board;
	predict(f, c, sp, t);

	const float var = fmaxf(c - SQ(iq) - SQ(id), 0.0f);
	const float noise = SQ(NOISE_C * c) + SQ(NOISE_0) + NOISE_I * c * var;
	const bool steady = fabsf(iq - f->iq_last) < STEADY && var < NOISE_MAX;
	f->iq_last = iq;
	// At low speed the copper loss is most of the power, driving or braking. There the power is the product of voltage
	// and current, and the shaft power is the mean torque times the speed that the angle has made over the period: the
	// slope of a line through its samples. The speed of the observer is too noisy for it there.
	if (f->sum.n_angle == f->sum.n && steady && !f->sum.fast &&
			fabsf(iq) * f->i_full * conf->foc_motor_r > LOW_DROP * st->v_bus) {
		const float w = (n * f->sum.ta - f->sum.t * f->sum.a) / (n * f->sum.tt - SQ(f->sum.t));
		const float wl = conf->foc_motor_flux_linkage * f->sum.iq * w * p_inv;
		if (fabsf(wl) < LOW_WL * c) {
			// The voltage is applied later than the current is sampled that it was computed from, so the product
			// has some of the reactive power in it
			const float y = (f->sum.pd - f->sum.tq * w + (TIMING / conf->foc_f_zv) * w * f->sum.q) * p_inv;
			balance(f, c, part, wl, i, sp, y - c - c * hot, noise + SQ(LOW_NOISE_WL * wl) + SQ(LOW_NOISE_C * c));
		}
	}
	// Driving at a steady current. Braking and small currents, which are mostly ripple, have too large errors, and with
	// field weakening the flux of the d axis current is not known well enough. The thermal model goes on alone.
	if (f->sum.n_run == f->sum.n && steady && SIGN(motor->m_speed_est_fast) * iq > DRIVE && fabsf(id) < DRIVE &&
			speed > SPEED) {
		const float wl = f->sum.wl * p_inv;
		balance(f, c, part, wl, i, sp, f->sum.y * p_inv - c - c * hot, noise + SQ(NOISE_WL * wl));
	}

	// The rate of change of the board
	f->board_t += t;
	f->board_c += t * c;
	if (f->board_t >= BOARD_T) {
		const float now_at = board * ALPHA, gb = expf(f->x[LB]);
		const float rate = gb * (f->x[A] + BOARD_LOAD * f->board_c / f->board_t - 0.5f * (now_at + f->board));
		float *h = f->work[0];
		memset(h, 0, sizeof(f->work[0]));
		h[A] = gb;
		h[LB] = rate;
		measure(f, (now_at - f->board) / f->board_t - rate, SQ(BOARD_NOISE));
		f->board = now_at;
		f->board_t = f->board_c = 0.0f;
	}

	if (UTILS_IS_NAN(f->x[X] + f->x[S] + P(X, X))) {
		// Not from what is kept
		backup(motor)->i_full = 0;
		f->init = false;
		return;
	}
	// Not colder than the coldest that the board was, and not further from the first values than what is kept can hold
	f->low = fminf(f->low, board * ALPHA);
	f->x[X] = fmaxf(f->x[X], f->low);
	for (int j = LH; j < N; j++) {
		f->x[j] = fminf(fmaxf(f->x[j], first[j] - RANGE * sigma[j]), first[j] + RANGE * sigma[j]);
	}
	save(f, motor);
	motor->m_pid->m_res_est = conf->foc_motor_r * (1.0f + part * f->x[X] + hot);
	f->winding = base_temp(conf) + fmaxf(f->x[X] - sqrtf(fmaxf(P(X, X), 0.0f)), f->low) * (1.0f / ALPHA);
	memset(&f->sum, 0, sizeof(f->sum));
}
