// SPDX-License-Identifier: GPL-3.0-or-later
// On-board calibration of a secured, unloaded motor. One USB request owns
// that motor's ADC interrupts until completion, cancellation or a watchdog
// trip. Normal motor commands are intercepted only while a calibration runs.
#include "mcpwm_foc.h"
#include "hal.h"
#include "foc_calibration.h"
#include "hfi_calibration.h"
#include "foc_flux_calibration.h"
#include "mc_interface.h"
#include "comm_usb.h"
#include "buffer.h"
#include "utils_sys.h"
#include "timeout.h"
#include "stm32f4xx_conf.h"
#include <string.h>

// Qualified on one motor with phase shunts (60 MK3) and on two motors
// with low-side shunts (DUET XS60).
#if !defined(HW_HAS_3_SHUNTS) || defined(DISABLE_HW_LIMITS) || defined(HW_HAS_DUAL_PARALLEL) || \
	defined(HW_HAS_DUAL_MOTORS) == defined(HW_HAS_PHASE_SHUNTS)
#error "Calibration needs three shunts and hardware limits, on one phase-shunt or two low-side motors"
#endif

#ifdef HW_HAS_PHASE_SHUNTS
#define CAL_LOW_SIDE false
#else
#define CAL_LOW_SIDE true
#endif

// Operation codes on the wire. Codes 2 to 4 are reserved.
enum { CAL_STATUS, CAL_CALIBRATE, CAL_STOP = 5, CAL_FLUX };
enum { CAL_IDLE, CAL_BUSY, CAL_SUCCESS, CAL_FAILED };
// Codes 0..6 have the same values as hfi_cal_result_t.
enum { CAL_CONFIG = 7, CAL_NOT_IDLE, CAL_TIMING, CAL_LIMIT, CAL_FAULT, CAL_TIMEOUT };

// The supply may move this far from its value at the start of a test.
// Parts of the voltage range for the current under load alone, and for
// that current and the carrier together.
#define CAL_OPEN_BASE (CAL_LOW_SIDE ? .40f : .65f)
#define CAL_OPEN_SPAN (CAL_LOW_SIDE ? .75f : .95f)
#define CAL_BUS_SAG .89f
#define CAL_BUS_RISE 1.07f

// Values of a reply: the results of the test, then the profile.
#define CAL_VALUES 12

typedef struct {
	uint32_t v[3];
} compare_t;

_Static_assert(sizeof(foc_flux_test_t) <= sizeof(foc_cal_scratch), "The flux test needs more scratch");
static foc_flux_test_t *flux_scratch(void) {
	return (foc_flux_test_t *)foc_cal_scratch;
}

typedef struct {
	// Borrowed from the stopped motor's run-time HFI state.
	hfi_sat_t *est;
	hfi_settings_t *cfg;
	motor_all_state_t *motor;
	const motor_all_state_t *peer;
	hfi_fixture_t *fixture;
	hfi_step_t step;
	void *pattern;
	hfi_drive_t command;
	compare_t applied, preload;
	hfi_vec_t other;
	uint32_t ticks, settle, finish, last_cycle, brake_until;
	uint32_t top, samples_ms;
	float inv_top, span, bus;
	float peak2, angle, snr, saliency;
	float load; // Largest current for the measurement under load
	uint8_t error;
	bool second;
} drive_t;

FOC_CCMRAM static drive_t drive;
static volatile unsigned operation;
static volatile bool cancelled;
static bool timeout_brake;
static volatile systime_t heartbeat;
FOC_CCMRAM motor_all_state_t *volatile foc_calibration_motor;

#ifdef HW_HAS_DUAL_MOTORS
#define CAL_TIM (drive.second ? TIM8 : TIM1)
#define CAL_DRV_FAULT() (drive.second ? IS_DRV_FAULT_2() : IS_DRV_FAULT())
#else
#define CAL_TIM TIM1
#define CAL_DRV_FAULT() IS_DRV_FAULT()
#endif

// The flux measurement drives its own field and leaves the sensor selection alone.
static bool supported(const volatile mc_configuration *c) {
	return hfi_foc_supported(c, c->foc_f_zv) && (operation == CAL_FLUX ||
			c->foc_sensor_mode == FOC_SENSOR_MODE_SENSORLESS ||
			c->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI);
}

// found is the new profile, or the two results of the flux measurement.
static __attribute__((cold)) void reply_status(hfi_reply_t reply, unsigned op, unsigned state, unsigned code,
		const hfi_cal_t *found, const float *lq) {
	if (!reply) {
		return;
	}
	const volatile mc_configuration *c = mc_interface_get_configuration();
	bool flux = op == CAL_FLUX && state == CAL_SUCCESS;
	uint8_t out[12 + 4 * CAL_VALUES] = {COMM_HFI_SAT, 'H', 'F', 'I', 2, op, state, code};
	// The first two values are the results of the flux measurement, or
	// the load current of the profile and its least d current in percent.
	// The bias, the terms of the cross response and what the slots add to
	// it, in percent, follow the scan.
	float vals[CAL_VALUES] = {0};
	if (flux && lq) {
		vals[0] = lq[0];
		vals[1] = lq[1];
		vals[2] = drive.cfg->current;
	} else if (found && state == CAL_SUCCESS && op == CAL_CALIBRATE) {
		out[8] = 1;
		out[9] = found->invert;
		vals[0] = found->load;
		vals[1] = 100.f * found->floor;
		vals[2] = drive.cfg->current;
		vals[7] = 100.f * found->bias;
		for (int k = 0; k < HFI_SAT_TERMS; k++) {
			vals[8 + k] = 100.f * found->cross[k];
		}
		vals[10] = 100.f * found->slot;
	} else if (op != CAL_CALIBRATE && hfi_foc_has_profile(c, FAC_CURRENT)) {
		out[8] = !flux;
		out[9] = c->foc_lc_hfi_invert != 0;
		vals[0] = c->foc_lc_hfi_load;
		vals[1] = c->foc_lc_hfi_floor;
		vals[2] = c->foc_lc_hfi_current;
		vals[7] = c->foc_lc_hfi_bias;
		for (int k = 0; k < HFI_SAT_TERMS; k++) {
			vals[8 + k] = c->foc_lc_hfi_cross[k];
		}
		vals[10] = c->foc_lc_hfi_slot;
	}
	if (c->m_sensor_port_mode == SENSOR_PORT_MODE_HALL) {
		out[10] = utils_read_hall(mc_interface_get_motor_thread() == 2, 0);
	}
	out[11] = mc_interface_get_fault();
	int32_t i = 12;
	// A passive read must not race the ADC's updates.
	if (flux) {
		const foc_flux_test_t *t = flux_scratch();
		vals[3] = t->dead_us;
		vals[4] = sqrtf(drive.peak2);
		vals[5] = t->resistance;
		vals[6] = t->probe > 0.f;
	} else if (state != CAL_BUSY && code != CAL_NOT_IDLE) {
		vals[3] = RAD2DEG_f(drive.angle);
		vals[4] = sqrtf(drive.peak2);
		vals[5] = drive.snr;
		vals[6] = drive.saliency;
	}
	for (int k = 0; k < CAL_VALUES; k++) {
		buffer_append_float32_auto(out, vals[k], &i);
	}
	reply(out, sizeof(out));
}

// Read requests may proceed during a calibration. A drive command
// cancels the test and is consumed here. Always pass on an emergency stop.
// A forwarded packet passes: it comes back here once unwrapped for the
// second motor, and any other controller is not part of the test.
bool foc_calibration_allow(uint8_t id) {
	if (operation == CAL_STATUS) {
		return true;
	}
	static const uint8_t allowed[] = {
		COMM_ALIVE, COMM_GET_VALUES, COMM_GET_VALUES_SELECTIVE, COMM_GET_VALUES_SETUP,
		COMM_GET_VALUES_SETUP_SELECTIVE, COMM_GET_MCCONF, COMM_GET_APPCONF, COMM_FW_VERSION, COMM_FW_INFO,
		COMM_FORWARD_CAN
	};
	static const uint8_t stop[] = {
		COMM_MOTOR_ESTOP, COMM_SET_CURRENT, COMM_SET_CURRENT_REL, COMM_SET_CURRENT_BRAKE,
		COMM_SET_HANDBRAKE, COMM_SET_RPM, COMM_SET_DUTY, COMM_SET_POS
	};
	for (unsigned i = 0; i < sizeof(allowed); i++) {
		if (id == allowed[i]) {
			return true;
		}
	}
	for (unsigned i = 0; i < sizeof(stop); i++) {
		if (id == stop[i]) {
			cancelled = true;
			return id == COMM_MOTOR_ESTOP;
		}
	}
	return false;
}

void foc_calibration_alive(hfi_reply_t reply) {
	if (reply == comm_usb_send_packet) {
		heartbeat = chVTGetSystemTimeX();
	}
}

static void reserve(unsigned op) {
	cancelled = false;
	heartbeat = chVTGetSystemTimeX();
	operation = op;
	timeout_brake = timeout_has_timeout() && !timeout_kill_sw_active();
	timeout_reset();
}

// The heartbeat needs this controller's own USB port. That includes the
// second motor of a dual controller, which is addressed through the first.
__attribute__((cold)) bool foc_calibration_request(const uint8_t *data, unsigned len, hfi_reply_t reply, bool busy) {
	if (len != 5 || memcmp(data, "HFI\2", 4)) {
		return false;
	}
	unsigned op = data[4];
	if (op == CAL_STATUS || op == CAL_STOP) {
		if (op == CAL_STOP) {
			cancelled = true;
		}
		reply_status(reply, op, operation ? CAL_BUSY : CAL_IDLE, 0, NULL, NULL);
	} else if ((op != CAL_CALIBRATE && op != CAL_FLUX) || reply != comm_usb_send_packet) {
		reply_status(reply, op, CAL_FAILED, HFI_CAL_UNSUPPORTED, NULL, NULL);
	} else if (busy || operation) {
		reply_status(reply, op, CAL_FAILED, CAL_NOT_IDLE, NULL, NULL);
	} else {
		reserve(op);
		return true;
	}
	return false;
}

static void finish(unsigned code) {
	mcpwm_foc_hfi_switch(drive.motor, false);
	drive.error = code;
	__DMB();
	foc_calibration_motor = NULL;
}

static inline uint32_t ticks_left(bool v7) {
	uint32_t count = CAL_TIM->CNT;
	if (v7 != !(CAL_TIM->CR1 & TIM_CR1_DIR)) {
		return 0;
	}
	return v7 ? drive.top - count : count;
}

// The compares written now are preloaded, not the duty that produced
// the current sample. Keep the two banks separate, including at start.
static bool output(bool v7, hfi_vec_t volts, float bus) {
	float limit = drive.span * bus;
	if (!(volts.x * volts.x + volts.y * volts.y < limit * limit)) {
		finish(CAL_LIMIT);
		return false;
	}
	float norm = 1.5f / bus;
	compare_t p;
	foc_svm(norm * volts.x, norm * volts.y, drive.motor, p.v, p.v + 1, p.v + 2);
	// On low-side shunts each amplifier starts to settle at its own
	// falling edge. Place those edges early during the direction scan.
	// Otherwise their unequal tails look like a second spatial harmonic.
	if (hfi_sat_low_side(drive.cfg) && operation == CAL_CALIBRATE && drive.est->status == HFI_ACQUIRING) {
		uint32_t first = p.v[0] < p.v[1] ? p.v[0] : p.v[1];
		if (p.v[2] < first) {
			first = p.v[2];
		}
		if (first > HFI_SAT_SETTLE_TICKS) {
			uint32_t shift = first - HFI_SAT_SETTLE_TICKS;
			p.v[0] -= shift;
			p.v[1] -= shift;
			p.v[2] -= shift;
		}
	}
	// Unsigned subtraction checks both ends of the sampling window.
	uint32_t span = drive.top - 2U * HFI_SAT_SETTLE_TICKS;
	if (p.v[0] - HFI_SAT_SETTLE_TICKS > span ||
			p.v[1] - HFI_SAT_SETTLE_TICKS > span ||
			p.v[2] - HFI_SAT_SETTLE_TICKS > span) {
		finish(CAL_LIMIT);
		return false;
	}
	if (ticks_left(v7) < 360) {
		finish(CAL_TIMING);
		return false;
	}
	mcpwm_foc_hfi_duty(drive.motor, p.v[0], p.v[1], p.v[2]);
	if (ticks_left(v7) < 160) {
		finish(CAL_TIMING);
		return false;
	}
	drive.applied = drive.preload;
	drive.preload = p;
	return true;
}

// With two motors the interrupt reports the fault of the motor it
// samples, so that the two instants of a period cover both bridges.
static bool live(const drive_t *d) {
	const motor_all_state_t *m = d->motor;
	if (mc_interface_get_fault() != FAULT_CODE_NONE || CAL_DRV_FAULT() ||
			timeout_kill_sw_active() || timeout_has_timeout() || CAL_TIM->ARR != d->top ||
			m->p_svm_top != d->top || m->m_conf->foc_control_sample_mode != FOC_CONTROL_SAMPLE_MODE_V0 ||
			(d->peer && d->peer->m_state != MC_STATE_OFF)) {
		return false;
	}
	if (!d->ticks) {
		return m->m_state == MC_STATE_OFF && m->m_pwm_mode == FOC_PWM_DISABLED;
	}
	return m->m_state == MC_STATE_RUNNING && m->m_pwm_mode == FOC_PWM_ENABLED &&
			m->m_phase_override && !m->m_motor_released && m->m_control_mode == CONTROL_MODE_OPENLOOP_PHASE;
}

void foc_calibration_adc(bool v7, const float *sample) {
	drive_t *d = &drive;
	if (!d->ticks && v7) {
		return;
	}
	motor_all_state_t *m = d->motor;
	motor_state_t *st = &m->m_motor_state;
	const mc_configuration *c = m->m_conf;
	const hfi_settings_t *cfg = d->cfg;
	uint32_t now = DWT->CYCCNT;
	uint32_t gap = now - d->last_cycle;
	d->last_cycle = now;
	if (cancelled || !live(d)) {
		finish(cancelled ? HFI_CAL_ABORTED : CAL_FAULT);
		return;
	}
	if ((d->ticks & 1) != v7 || (d->ticks && (gap < 2300 || gap > d->top + d->top * 2 / 3))) {
		finish(CAL_TIMING);
		return;
	}
	if (d->ticks >= d->finish) {
		finish(CAL_TIMEOUT);
		return;
	}
#ifdef HW_HAS_PHASE_SHUNTS
	float physical[3];
	if (v7) {
		physical[0] = (GET_CURRENT1() - c->foc_offsets_current[0]) * FAC_CURRENT1;
		physical[1] = (GET_CURRENT2() - c->foc_offsets_current[1]) * FAC_CURRENT2;
		physical[2] = (GET_CURRENT3() - c->foc_offsets_current[2]) * FAC_CURRENT3;
		sample = physical;
	}
#endif
	float bus = GET_INPUT_VOLTAGE();
	hfi_drive_t p = d->ticks >= d->settle ? d->command : (hfi_drive_t){.mode = HFI_FORCE};
	bool open = p.mode == HFI_OPEN;
	bool probe = p.mode == HFI_PROBE || open;
	bool flux = operation == CAL_FLUX;
	// Braking starts with the last probe current still in the winding.
	// The response under load is measured at the whole calibration
	// current, with the carrier on top.
	float limit = (flux ? .96f : probe || p.mode == HFI_END ? .90f : .49f) * cfg->current;
	if (open) {
		limit = 1.25f * d->load;
		if (limit > .98f * c->l_abs_current_max) {
			limit = .98f * c->l_abs_current_max;
		}
	}
	bool safe = bus > CAL_BUS_SAG * d->bus && bus < CAL_BUS_RISE * d->bus &&
			st->v_bus > CAL_BUS_SAG * d->bus && st->v_bus < CAL_BUS_RISE * d->bus &&
			bus > c->l_min_vin && bus < c->l_max_vin &&
			c->lo_in_current_max > 0.f && c->lo_current_max >= cfg->current &&
			-c->lo_current_min >= cfg->current &&
			limit < c->l_abs_current_max;
	// Low-side shunts carry no current at V7.
	float alpha = 0.f, beta = 0.f, norm2 = 0.f;
	if (sample) {
		alpha = (2.f * sample[0] - sample[1] - sample[2]) * (1.f / 3.f);
		beta = (sample[1] - sample[2]) * ONE_BY_SQRT3;
		norm2 = alpha * alpha + beta * beta;
		if (norm2 > d->peak2) {
			d->peak2 = norm2;
		}
		safe = safe && norm2 <= limit * limit &&
				fabsf(sample[0] + sample[1] + sample[2]) < foc_calibration_sum_limit(FAC_CURRENT) &&
				fabsf(sample[0]) < limit + 1.f && fabsf(sample[1]) < limit + 1.f &&
				fabsf(sample[2]) < limit + 1.f;
	}
	if (!safe) {
		finish(CAL_LIMIT);
		return;
	}
	if (!d->ticks) {
		// The largest Clarke vector due to rounding three ADCs is 2/3 count.
		float idle = 1.f + (2.f / 3.f) * FAC_CURRENT;
		if (norm2 > idle * idle || ticks_left(false) < 1800) {
			finish(CAL_NOT_IDLE);
			return;
		}
		mcpwm_foc_hfi_switch(m, true);
	}
	// A free, light rotor can coast through the next polarity check.
	// Hold the all-low zero vector briefly, still checking every V0.
	// Centered PWM at zero volts leaves dead-time gaps at low current.
	if (p.mode == HFI_END) {
		if (d->ticks >= d->brake_until) {
			finish(HFI_CAL_OK);
			return;
		}
		st->i_abs = sqrtf(norm2);
		st->duty_now = 0.f;
		mcpwm_foc_hfi_duty(m, 0, 0, 0);
		goto check_time;
	}
	// V7 must write its pending half before reducing the last scan.
	compare_t applied = d->applied;
	if (v7 && !output(true, d->other, st->v_bus)) {
		return;
	}
	if (flux) {
		if (!v7) {
			float scale = bus * d->inv_top;
			float a = applied.v[0], b = applied.v[1], third = applied.v[2];
			float va = (2.f * a - b - third) * (scale / 3.f);
			float vb = (b - third) * (scale * ONE_BY_SQRT3);
			foc_flux_result result = foc_flux_step(flux_scratch(), bus, alpha, beta, va, vb,
					&d->other.x, &d->other.y);
			if (result != FLUX_MEASURING) {
				finish(result == FLUX_COMPLETE ? HFI_CAL_OK : HFI_CAL_WEAK);
				return;
			}
			st->i_abs = sqrtf(norm2);
			if (!output(false, d->other, st->v_bus)) {
				return;
			}
		}
		goto check_time;
	}
	hfi_sat_t *s = d->est;
	if (probe) {
		if (v7) {
			if (sample) {
				hfi_sat_v7(s, cfg, sample);
			}
		} else if (!hfi_sat_v0(s, cfg, hfi_sat_clarke(sample[0], sample[1], sample[2]))) {
			finish(HFI_CAL_WEAK);
			return;
		}
		if (v7 && s->status == HFI_TRACKING) {
			d->snr = s->snr;
			d->saliency = s->saliency;
			d->angle = s->angle;
		}
	}
	if (!v7) {
		float id = p.id, iq = p.iq, phase = p.angle;
		if (probe) {
			phase = s->angle;
			alpha = s->current.x;
			beta = s->current.y;
			if (s->status != HFI_TRACKING) {
				id = iq = 0;
			}
		}
		if (!(fabsf(phase) < 7.f && fabsf(alpha) < c->l_abs_current_max && fabsf(beta) < c->l_abs_current_max &&
				id * id + iq * iq <= (open ? 1.01f * d->load * d->load : .5f * cfg->current * cfg->current))) {
			finish(CAL_LIMIT);
			return;
		}
		st->phase = phase;
		st->i_alpha = alpha;
		st->i_beta = beta;
		utils_fast_sincos_call(phase, &st->phase_sin, &st->phase_cos);
		st->id_target = id;
		st->iq_target = iq;
		hfi_vec_t base;
		if (open) {
			// Reverse the q current within a few periods, so that a
			// free rotor has no time to follow it.
			float cs = st->phase_cos, sn = st->phase_sin;
			float gain = .25f / cfg->dt;
			float ed = id - (cs * alpha + sn * beta);
			float eq = iq - (cs * beta - sn * alpha);
			float vd = c->foc_motor_r * id + gain * cfg->ld * ed;
			float vq = c->foc_motor_r * iq + gain * cfg->lq * eq;
			float most = CAL_OPEN_BASE * d->span * st->v_bus;
			if (p.volts < most) {
				most = p.volts;
			}
			float mag = sqrtf(vd * vd + vq * vq);
			if (mag > most) {
				vd *= most / mag;
				vq *= most / mag;
			}
			base = (hfi_vec_t){cs * vd - sn * vq, sn * vd + cs * vq};
			// The dead time takes a voltage from each phase, against its
			// current. Without it a current that reverses stops short
			// of where it was sent. The signs of the current that was
			// asked for do not turn with the carrier.
			float ia = cs * id - sn * iq, ib = sn * id + cs * iq;
			float sa = SIGN(ia), sb = SIGN(-.5f * ia + SQRT3_BY_2 * ib), sc = SIGN(-.5f * ia - SQRT3_BY_2 * ib);
			float lost = c->foc_dt_us * 1e-6f * c->foc_f_zv * (2.f / 3.f) * st->v_bus;
			base.x += lost * (1.f / 3.f) * (2.f * sa - sb - sc);
			base.y += lost * ONE_BY_SQRT3 * (sb - sc);
			st->i_abs = sqrtf(norm2);
			st->duty_now = SIGN(vq) * mag * (1.5f / st->v_bus) * m->p_duty_norm;
		} else {
			st->max_duty = .08f;
			mcpwm_foc_hfi_pi(m);
			st->i_abs = sqrtf(norm2);
			st->duty_now = SIGN(st->vq) * NORM2_f(st->mod_d, st->mod_q) * m->p_duty_norm;
			float scale = st->v_bus * (2.f / 3.f);
			base = (hfi_vec_t){st->mod_alpha_raw * scale, st->mod_beta_raw * scale};
		}
		hfi_vec_t up = base, down = base;
		if (probe) {
			// Allow for the fast sine/cosine norm and compare rounding.
			// Under load the shunts need a longer V0 to settle.
			float room = (open ? CAL_OPEN_SPAN : .998f) * d->span * st->v_bus;
			room -= sqrtf(base.x * base.x + base.y * base.y);
			hfi_sat_pulse_mod(s, cfg, &up, &down, room, 1.f, 1.f, base.x, base.y, st->phase_cos, st->phase_sin);
			if (!hfi_sat_active(s)) {
				finish(CAL_LIMIT);
				return;
			}
		}
		d->other = down;
		if (!output(false, up, st->v_bus)) {
			return;
		}
	} else if (d->ticks >= d->settle) {
		int k = (d->ticks - d->settle + 1) / 2;
		d->command = d->step(d->fixture, d->pattern, k);
		if (d->command.mode == HFI_END) {
			d->brake_until = d->ticks + 110 * d->samples_ms;
		}
	}
check_time:
	if (ticks_left(v7) < 130) {
		finish(CAL_TIMING);
		return;
	}
	d->ticks++;
}

static unsigned guard(void) {
	if (cancelled) {
		return HFI_CAL_ABORTED;
	}
	if (mc_interface_get_fault() != FAULT_CODE_NONE || timeout_kill_sw_active() || CAL_DRV_FAULT()) {
		return CAL_FAULT;
	}
	if (timeout_has_timeout() || chVTTimeElapsedSinceX(heartbeat) > MS2ST(350)) {
		return CAL_TIMEOUT;
	}
	if (!(drive.motor->m_conf->lo_in_current_max > 0.f)) {
		return CAL_LIMIT;
	}
	return HFI_CAL_OK;
}

// Runs on the existing blocking command thread. The ADC owns all drive
// state between the two barriers, including the final PWM shutdown.
static __attribute__((cold)) bool execute(hfi_fixture_t *fixture, hfi_step_t step, void *pattern) {
	drive_t *d = fixture->context;
	motor_all_state_t *m = d->motor;
	d->ticks = 0;
	d->other = (hfi_vec_t){0};
	uint32_t mid = d->top / 2;
	d->applied = d->preload = (compare_t){{mid, mid, mid}};
	d->fixture = fixture;
	d->step = step;
	d->pattern = pattern;
	// The flux measurement has no sequence and paces itself.
	d->command = step ? step(fixture, pattern, 0) : (hfi_drive_t){.mode = HFI_FORCE};
	if (d->command.mode == HFI_END) {
		return false;
	}
	d->settle = d->command.mode == HFI_PROBE && d->est->status == HFI_ACQUIRING ? 32 : 0;
	// Allow a 1.874 s reposition, up to 1024 V0 samples (102.4 ms
	// at 20 kHz) and the 110 ms brake, including timer rounding.
	d->finish = (step ? 2150 : 3600) * d->samples_ms;
	d->error = guard();
	if (d->error) {
		return false;
	}
	if (mcpwm_foc_hfi_idle() != m || fabsf(mc_interface_get_rpm()) >= 10.f ||
			m->p_svm_top != d->top || mc_interface_temp_fet_filtered() >= m->m_conf->l_temp_fet_start) {
		d->error = CAL_NOT_IDLE;
		return false;
	}
	mcpwm_foc_hfi_duty(m, mid, mid, mid);
	chThdSleepMilliseconds(1);
	utils_sys_lock_cnt();
	systime_t t0 = chVTGetSystemTimeX();
	if (!cancelled && live(d) && CAL_TIM->CCR1 == mid && CAL_TIM->CCR2 == mid && CAL_TIM->CCR3 == mid) {
		__DMB();
		foc_calibration_motor = m;
	} else {
		d->error = HFI_CAL_ABORTED;
	}
	utils_sys_unlock_cnt();
	while (foc_calibration_motor) {
		chThdSleepMilliseconds(1);
		unsigned error = guard();
		if (chVTTimeElapsedSinceX(t0) > MS2ST(d->finish / d->samples_ms + 12)) {
			error = CAL_TIMEOUT;
		}
		if (error) {
			utils_sys_lock_cnt();
			if (foc_calibration_motor) {
				finish(error);
			}
			utils_sys_unlock_cnt();
		}
	}
	__DMB();
	// Give the undriven observer time to settle before the next test.
	if (operation == CAL_CALIBRATE && !d->error) {
		int stable = 0;
		for (int i = 0; i < 75 && !d->error; i++) {
			chThdSleepMilliseconds(10);
			d->error = guard();
			stable = fabsf(mc_interface_get_rpm()) < 10.f ? stable + 1 : 0;
			if (i >= 15 && stable >= 3) {
				break;
			}
		}
		if (!d->error && stable < 3) {
			d->error = CAL_NOT_IDLE;
		}
	}
	return !d->error;
}

// Use the same division as buffer_get_float16. Multiplication by 0.1f
// can put the saved reference one float above a valid current limit.
static float reference_current(float amps) {
	if (!(amps > 0.f && amps <= 3276.7f)) {
		return 0.f;
	}
	int tenths = (int)(amps * 10.f);
	float ref = tenths / 10.f;
	return ref > amps ? (tenths - 1) / 10.f : ref;
}

static __attribute__((cold)) unsigned prepare(drive_t *d) {
	const volatile mc_configuration *c = mc_interface_get_configuration();
	// The USB heartbeat bounds the test independently of the app timeout.
	// A timeout or kill switch still stops the drive in live() and guard().
	if (!supported(c)) {
		return CAL_CONFIG;
	}
	d->motor = mcpwm_foc_hfi_idle();
	if (mc_interface_get_state() != MC_STATE_OFF || mc_interface_try_input() || !d->motor) {
		return CAL_NOT_IDLE;
	}
	float bus = mc_interface_get_input_voltage_filtered();
	if (!(bus > c->l_min_vin && bus < c->l_max_vin && mc_interface_temp_fet_filtered() < c->l_temp_fet_start)) {
		return CAL_LIMIT;
	}
	d->peer = mcpwm_foc_hfi_peer(d->motor);
	d->second = mc_interface_get_motor_thread() == 2;
	hfi_foc_t *run = mcpwm_foc_hfi_state(d->motor);
	// A later start must not reuse a scan that this test overwrites.
	utils_sys_lock_cnt();
	hfi_foc_reset(run);
	utils_sys_unlock_cnt();
	d->est = &run->sat;
	d->cfg = &run->cfg;
	d->bus = bus;
	// Keep the shunt settling window in timer counts and all movement
	// and watchdog durations in milliseconds, to the nearest kHz.
	d->samples_ms = (uint32_t)(c->foc_f_zv * .001f + .5f);
	d->top = SYSTEM_CORE_CLOCK / (uint32_t)c->foc_f_zv;
	d->inv_top = 1.f / d->top;
	d->span = (1.f - 2.f * HFI_SAT_SETTLE_TICKS * d->inv_top) * ONE_BY_SQRT3;
	*d->cfg = (hfi_settings_t){.dt = d->motor->p_dt,
			.ld = d->motor->p_ld, .lq = d->motor->p_lq, .flux = c->foc_motor_flux_linkage,
			.resistance = c->foc_motor_r, .low_side = CAL_LOW_SIDE};
	// The wire format stores tenths of an amp. Quantize before we fit
	// the profile. A change in available current must never rescale it.
	float limit = hfi_foc_current_limit(c);
	float room = d->span * bus;
	float current = operation == CAL_FLUX ? limit :
			reference_current(hfi_sat_reference(d->cfg, limit, .805f * room));
	// Calibration drives PWM directly. Respect a discharge cutoff both
	// before arming and in the ADC guard if it changes during a pulse.
	if (!(current >= 32.f * FAC_CURRENT && c->lo_in_current_max > 0.f &&
			c->lo_current_max >= current && -c->lo_current_min >= current)) {
		return CAL_LIMIT;
	}
	d->cfg->current = current;
	d->load = reference_current(limit);
	if (fabsf((.5f * c->foc_f_zv) * d->cfg->dt - 1.f) > 1e-5f) {
		return CAL_CONFIG;
	}
	if (operation == CAL_FLUX) {
		// A V0-only frame supplies both halves. Reserve modulation
		// headroom for bus ripple and the shunt settling window.
		return foc_flux_begin(flux_scratch(), d->cfg->dt, current, .94f * room, d->cfg->ld,
				d->cfg->lq, d->cfg->flux, d->cfg->resistance) ? HFI_CAL_OK : CAL_CONFIG;
	}
	hfi_cal_t cal = {0};
	hfi_sat_defaults(d->cfg, bus);
	hfi_sat_init(d->est, d->cfg, cal);
	if (!hfi_sat_valid(d->cfg, cal)) {
		return CAL_CONFIG;
	}
	return HFI_CAL_OK;
}

__attribute__((cold)) void foc_calibration_execute(hfi_reply_t reply) {
	unsigned op = operation;
	if (!op) {
		return;
	}
	memset(&drive, 0, sizeof(drive));
	hfi_cal_t found = {0};
	float lq[2] = {0};
	CoreDebug->DEMCR |= CoreDebug_DEMCR_TRCENA_Msk;
	DWT->CTRL |= DWT_CTRL_CYCCNTENA_Msk;
	uint32_t t = DWT->CYCCNT;
	// A new heartbeat stops the timeout thread from braking, but the
	// previous current command stays latched until the motor is released.
	if (timeout_brake && !cancelled && !timeout_kill_sw_active() && supported(mc_interface_get_configuration())) {
		mcpwm_foc_hfi_release_brake(timeout_get_brake_current());
	}
	chThdSleepMilliseconds(25);
	unsigned code = DWT->CYCCNT == t ? CAL_TIMING : prepare(&drive);
	bool locked = !code;
	if (locked) {
		mc_interface_lock();
		hfi_fixture_t test = {.state = drive.est, .cfg = drive.cfg, .execute = execute,
				.bus = mc_interface_get_input_voltage_filtered(), .load = drive.load,
				.volts = CAL_OPEN_BASE * drive.span * drive.bus,
				.carrier = (CAL_OPEN_SPAN - CAL_OPEN_BASE) * drive.span * drive.bus, .context = &drive};
		if (op == CAL_CALIBRATE) {
			code = hfi_calibrate(&test, &found);
			drive.angle = drive.est->angle;
			if (!code && !hfi_sat_valid(drive.cfg, found)) {
				code = HFI_CAL_UNSUPPORTED;
			}
		} else if (execute(&test, NULL, NULL) && !foc_flux_fit(flux_scratch(), lq, lq + 1)) {
			code = HFI_CAL_WEAK;
		}
		if (drive.error) {
			code = drive.error;
		} else if (!code) {
			code = guard();
		}
	}
	// The result is read from the borrowed state. Report it before a
	// start of this motor can use that state again.
	reply_status(reply, op, code ? CAL_FAILED : CAL_SUCCESS, code, &found, lq);
	if (locked) {
		mc_interface_unlock();
	}
	operation = CAL_STATUS;
}
