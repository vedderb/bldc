// SPDX-License-Identifier: GPL-3.0-or-later
// Raw drive of the bridge for measurements on a motor at rest. See foc_raw.h.
#include "foc_raw.h"
#include "mcpwm_foc.h"
#include "hal.h"
#include "mc_interface.h"
#include "timeout.h"
#include "utils_sys.h"
#include "hfi_saturation.h"
#include "stm32f4xx_conf.h"
#include <string.h>

#ifdef HFI_SAT_FOC

typedef struct {
	uint32_t v[3];
} compare_t;

typedef struct {
	motor_all_state_t *motor;
	const motor_all_state_t *peer;
	foc_raw_cb_t cb;
	void *arg;
	compare_t applied, preload;
	uint32_t ticks, last_cycle, top;
	float inv_top, span, current;
	systime_t seen;
	volatile uint8_t state;
	uint8_t sum_over, start_over;
	bool second, v7, locked;
} raw_t;

FOC_CCMRAM static raw_t raw;
FOC_CCMRAM motor_all_state_t *volatile foc_raw_motor;

#ifdef HW_HAS_DUAL_MOTORS
#define RAW_TIM (raw.second ? TIM8 : TIM1)
#define RAW_DRV_FAULT() (raw.second ? IS_DRV_FAULT_2() : IS_DRV_FAULT())
#else
#define RAW_TIM TIM1
#define RAW_DRV_FAULT() IS_DRV_FAULT()
#endif

// Limit of the sum of the three phase currents. 4.5 A is about 56 ADC
// counts on the MK3. Shunts with more amps per count get 48 counts for
// gain mismatch, common-mode pickup and quantization.
static inline float sum_limit(float amps_per_count) {
	float allowance = 48.f * amps_per_count;
	return allowance > 4.5f ? allowance : 4.5f;
}

// Samples in a row over the sum limit that stop the drive. Switching
// transients put single samples of phase shunts over it, 23 A at an RMS
// of 3.9 A on the Maxim 120 PH, where a fault of a sensor or to ground lasts.
#define SUM_SAMPLES 3

static void finish(unsigned code) {
	mcpwm_foc_raw_switch(raw.motor, false);
	raw.state = code;
	__DMB();
	foc_raw_motor = NULL;
}

static inline uint32_t ticks_left(bool v7) {
	uint32_t count = RAW_TIM->CNT;
	if (v7 != !(RAW_TIM->CR1 & TIM_CR1_DIR)) {
		return 0;
	}
	return v7 ? raw.top - count : count;
}

// The limits that allow the current of the drive, and the input voltage
static bool limits(const raw_t *d, const mc_configuration *c, float bus) {
	return bus > c->l_min_vin && bus < c->l_max_vin && c->lo_in_current_max > 0.f &&
			c->lo_current_max >= d->current && -c->lo_current_min >= d->current &&
			d->current <= c->l_abs_current_max;
}

// With two motors the interrupt reports the fault of the motor it
// samples, so that the two instants of a period cover both bridges.
static bool live(const raw_t *d) {
	const motor_all_state_t *m = d->motor;
	if (mc_interface_get_fault() != FAULT_CODE_NONE || RAW_DRV_FAULT() ||
			timeout_kill_sw_active() || timeout_has_timeout() || RAW_TIM->ARR != d->top ||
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

bool foc_raw_set(float alpha, float beta, int flags) {
	raw_t *d = &raw;
	motor_all_state_t *m = foc_raw_motor;
	if (!m) {
		return false;
	}
	motor_state_t *st = &m->m_motor_state;
	if (flags & FOC_RAW_ZERO) {
		st->duty_now = 0.f;
		mcpwm_foc_raw_duty(m, 0, 0, 0);
		return true;
	}
	float bus = st->v_bus;
	float limit = d->span * bus;
	float mag2 = alpha * alpha + beta * beta;
	if (!(mag2 < limit * limit)) {
		finish(FOC_RAW_LIMIT);
		return false;
	}
	float norm = 1.5f / bus;
	compare_t p;
	foc_svm(norm * alpha, norm * beta, m, p.v, p.v + 1, p.v + 2);
	// On low-side shunts each amplifier starts to settle at its own
	// falling edge. Place those edges early when asked to, so that their
	// unequal tails do not differ with the direction of the voltage.
	if (flags & FOC_RAW_EARLY) {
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
	uint32_t span = d->top - 2U * HFI_SAT_SETTLE_TICKS;
	if (p.v[0] - HFI_SAT_SETTLE_TICKS > span ||
			p.v[1] - HFI_SAT_SETTLE_TICKS > span ||
			p.v[2] - HFI_SAT_SETTLE_TICKS > span) {
		finish(FOC_RAW_LIMIT);
		return false;
	}
	// The compares written now are preloaded, not the duty that produced
	// the current sample. Keep the two banks separate, including at start.
	if (ticks_left(d->v7) < 360) {
		finish(FOC_RAW_TIMING);
		return false;
	}
	mcpwm_foc_raw_duty(m, p.v[0], p.v[1], p.v[2]);
	if (ticks_left(d->v7) < 160) {
		finish(FOC_RAW_TIMING);
		return false;
	}
	d->applied = d->preload;
	d->preload = p;
	st->duty_now = sqrtf(mag2) * norm * m->p_duty_norm;
	return true;
}

void foc_raw_adc(bool v7, const float *sample) {
	raw_t *d = &raw;
	if (!d->ticks && v7) {
		return;
	}
	motor_all_state_t *m = d->motor;
	motor_state_t *st = &m->m_motor_state;
	const mc_configuration *c = m->m_conf;
	uint32_t now = DWT->CYCCNT;
	uint32_t gap = now - d->last_cycle;
	d->last_cycle = now;
	if (!live(d)) {
		finish(FOC_RAW_FAULT);
		return;
	}
	if (chVTTimeElapsedSinceX(d->seen) > MS2ST(FOC_RAW_ALIVE_MS)) {
		finish(FOC_RAW_TIMEOUT);
		return;
	}
	if ((d->ticks & 1) != v7 || (d->ticks && (gap < 2300 || gap > d->top + d->top * 2 / 3))) {
		finish(FOC_RAW_TIMING);
		return;
	}
#ifdef HW_HAS_PHASE_SHUNTS
	float physical[3];
	if (v7) {
		physical[0] = (GET_CURRENT1() - c->foc_offsets_current[0]) * FAC_CURRENT1;
		physical[1] = (GET_CURRENT2() - c->foc_offsets_current[1]) * FAC_CURRENT2;
#ifdef HW_HAS_3_SHUNTS
		physical[2] = (GET_CURRENT3() - c->foc_offsets_current[2]) * FAC_CURRENT3;
#else
		physical[2] = -(physical[0] + physical[1]);
#endif
		sample = physical;
	}
#endif
	float bus = GET_INPUT_VOLTAGE();
	if (!limits(d, c, bus)) {
		finish(FOC_RAW_LIMIT);
		return;
	}
	float norm2 = 0.f;
	if (sample) {
		float alpha = (2.f * sample[0] - sample[1] - sample[2]) * (1.f / 3.f);
		float beta = (sample[1] - sample[2]) * ONE_BY_SQRT3;
		norm2 = alpha * alpha + beta * beta;
		float most = c->l_abs_current_max;
		d->sum_over = fabsf(sample[0] + sample[1] + sample[2]) < sum_limit(FAC_CURRENT) ? 0 : d->sum_over + 1;
		if (d->sum_over >= SUM_SAMPLES ||
				!(fabsf(sample[0]) < most && fabsf(sample[1]) < most && fabsf(sample[2]) < most)) {
			finish(FOC_RAW_LIMIT);
			return;
		}
		st->i_alpha = alpha;
		st->i_beta = beta;
		st->i_abs = sqrtf(norm2);
	}
	if (!d->ticks) {
#ifdef HW_HAS_3_SHUNTS
		// The largest Clarke vector due to rounding three ADCs is 2/3 count.
		float idle = 1.f + (2.f / 3.f) * FAC_CURRENT;
#else
		// With two ADCs it is one count.
		float idle = 1.f + FAC_CURRENT;
#endif
		// The bridge stays off until a sample is quiet and early. At half an
		// ampere per count, as on the Maxim 120 PH, ADC noise alone crosses the idle limit.
		bool late = ticks_left(false) < 1800;
		if (late || norm2 > idle * idle) {
			if (++d->start_over >= SUM_SAMPLES) {
				finish(late ? FOC_RAW_TIMING : FOC_RAW_NOT_IDLE);
			}
			return;
		}
		mcpwm_foc_raw_switch(m, true);
	}
	float scale = bus * d->inv_top;
	float a = d->applied.v[0], b = d->applied.v[1], third = d->applied.v[2];
	foc_raw_sample_t s = {.currents = sample, .bus = bus, .v_bus = st->v_bus, .tick = d->ticks, .v7 = v7,
			.applied = {(2.f * a - b - third) * (scale / 3.f), (b - third) * (scale * ONE_BY_SQRT3)}};
#ifdef HW_HAS_PHASE_FILTERS
	mcpwm_foc_raw_phase_volts(m, s.measured, s.measured + 1);
#endif
	d->v7 = v7;
	int code = d->cb(d->arg, &s);
	if (!foc_raw_motor) {
		return;
	}
	if (code != FOC_RAW_RUNNING) {
		finish(code);
		return;
	}
	if (ticks_left(v7) < 130) {
		finish(FOC_RAW_TIMING);
		return;
	}
	d->ticks++;
}

bool foc_raw_info(foc_raw_info_t *info) {
	const volatile mc_configuration *c = mc_interface_get_configuration();
	const motor_all_state_t *m = mcpwm_foc_raw_thread_motor();
	if (!m || c->motor_type != MOTOR_TYPE_FOC || c->foc_control_sample_mode != FOC_CONTROL_SAMPLE_MODE_V0 ||
			!(c->foc_f_zv >= 1000.f)) {
		return false;
	}
	uint32_t top = SYSTEM_CORE_CLOCK / (uint32_t)c->foc_f_zv;
	*info = (foc_raw_info_t){.dt = m->p_dt, .ld = m->p_ld, .lq = m->p_lq, .amps_per_count = FAC_CURRENT,
			.span = (1.f - 2.f * HFI_SAT_SETTLE_TICKS / (float)top) * ONE_BY_SQRT3, .top = top,
			.settle = HFI_SAT_SETTLE_TICKS,
#ifdef HW_HAS_PHASE_SHUNTS
			.phase_shunts = true,
#endif
#ifdef HW_HAS_PHASE_FILTERS
			.phase_volts = true,
#endif
	};
	return top > 4U * HFI_SAT_SETTLE_TICKS;
}

int foc_raw_start(foc_raw_cb_t cb, void *arg, float current) {
	raw_t *d = &raw;
	if (foc_raw_motor || d->locked || !cb) {
		return FOC_RAW_NOT_IDLE;
	}
	// A brake that the app timeout left on a motor at rest
	if (!timeout_has_timeout() && !timeout_kill_sw_active() &&
			mcpwm_foc_raw_release_brake(timeout_get_brake_current())) {
		chThdSleepMilliseconds(25);
	}
	const volatile mc_configuration *c = mc_interface_get_configuration();
	foc_raw_info_t info;
	if (!foc_raw_info(&info)) {
		return FOC_RAW_CONFIG;
	}
	memset(d, 0, sizeof(*d));
	d->motor = mcpwm_foc_raw_idle();
	motor_all_state_t *m = d->motor;
	if (!m || mc_interface_get_state() != MC_STATE_OFF || mc_interface_try_input() ||
			fabsf(mc_interface_get_rpm()) >= 10.f) {
		return FOC_RAW_NOT_IDLE;
	}
	if (mc_interface_get_fault() != FAULT_CODE_NONE || timeout_kill_sw_active() || timeout_has_timeout()) {
		return FOC_RAW_FAULT;
	}
	d->current = current;
	if (!(current > 0.f) || !limits(d, m->m_conf, mc_interface_get_input_voltage_filtered()) ||
			mc_interface_temp_fet_filtered() >= c->l_temp_fet_start) {
		return FOC_RAW_LIMIT;
	}
	d->peer = mcpwm_foc_raw_peer(m);
	d->second = mc_interface_get_motor_thread() == 2;
	d->top = info.top;
	d->inv_top = 1.f / info.top;
	d->span = info.span;
	if (m->p_svm_top != d->top) {
		return FOC_RAW_CONFIG;
	}
	d->cb = cb;
	d->arg = arg;
	uint32_t mid = d->top / 2;
	d->applied = d->preload = (compare_t){{mid, mid, mid}};
	CoreDebug->DEMCR |= CoreDebug_DEMCR_TRCENA_Msk;
	DWT->CTRL |= DWT_CTRL_CYCCNTENA_Msk;
	mcpwm_foc_raw_duty(m, mid, mid, mid);
	chThdSleepMilliseconds(1);
	int code = FOC_RAW_NOT_IDLE;
	mc_interface_lock();
	d->locked = true;
	utils_sys_lock_cnt();
	d->seen = chVTGetSystemTimeX();
	if (live(d) && RAW_TIM->CCR1 == mid && RAW_TIM->CCR2 == mid && RAW_TIM->CCR3 == mid) {
		d->state = code = FOC_RAW_RUNNING;
		__DMB();
		foc_raw_motor = m;
	}
	utils_sys_unlock_cnt();
	if (code != FOC_RAW_RUNNING) {
		mc_interface_unlock();
		d->locked = false;
	}
	return code;
}

int foc_raw_state(void) {
	raw_t *d = &raw;
	d->seen = chVTGetSystemTimeX();
	__DMB();
	int state = d->state;
	if (!foc_raw_motor && d->locked) {
		mc_interface_unlock();
		d->locked = false;
	}
	return state;
}

void foc_raw_stop(void) {
	utils_sys_lock_cnt();
	if (foc_raw_motor) {
		finish(FOC_RAW_STOPPED);
	}
	utils_sys_unlock_cnt();
	foc_raw_state();
}

#endif
