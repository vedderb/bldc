/*
	Copyright 2016 - 2021 Benjamin Vedder	benjamin@vedder.se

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

#include "timeout.h"
#include "mc_interface.h"
#include "stm32f4xx_conf.h"
#include "shutdown.h"
#include "utils.h"
#include "utils_sys.h"
#include "main.h"

// Watchdog supervisor configuration.
// Runs above CAN RX (NORMALPRIO + 1), encoder routine_thread (NORMALPRIO + 5),
// and max LispBM native library priority (NORMALPRIO + 5), while staying below
// fault_stop_thread (HIGHPRIO - 3) and USB OTG (HIGHPRIO - 1).
#define WDT_SUPERVISOR_PRIO			(NORMALPRIO + 6)
#define WDT_SUPERVISOR_PERIOD		MS2ST(1)
#define WDT_DEADLINE_MCPWM			MS2ST(10)
#define WDT_DEADLINE_CANBUS			MS2ST(25)
#define WDT_DEADLINE_TIMEOUT		MS2ST(20)
// RM0090 §21.3.3: IWDG PVU/RVU clear within 5 LSI cycles (~294 us at 17 kHz min).
// Cap polling so a stuck status flag cannot hang or feed IWDG indefinitely.
#define IWDG_SR_POLL_LIMIT			100000U

// Private variables
static volatile bool init_done = false;
static volatile systime_t timeout_msec;
static volatile systime_t last_update_time;
static volatile float timeout_brake_current;
static volatile KILL_SW_MODE timeout_kill_sw_mode;
static volatile bool has_timeout;
static volatile bool kill_sw_active;
static volatile bool kill_sw_ext_set = false;
FOC_CCMRAM systime_t timeout_feed_timestamp[MAX_THREADS_MONITOR];
static systime_t timeout_thread_timestamp;

typedef struct {
	const systime_t *ts;
	systime_t deadline;
} wdt_channel_cfg_t;

static const wdt_channel_cfg_t wdt_channels[] = {
	{ &timeout_feed_timestamp[THREAD_MCPWM], WDT_DEADLINE_MCPWM },
#if CAN_ENABLE
	{ &timeout_feed_timestamp[THREAD_CANBUS], WDT_DEADLINE_CANBUS },
#endif
	{ &timeout_thread_timestamp, WDT_DEADLINE_TIMEOUT },
};

#define WDT_NUM_CHANNELS			(sizeof(wdt_channels) / sizeof(wdt_channels[0]))

static bool wdt_iwdg_slow = false;
static MUTEX_DECL(m_flash_maint_mtx);
static bool wdt_recovering = false;
static systime_t wdt_recovery_start = 0;
static systime_t wdt_recovery_baseline[WDT_NUM_CHANNELS];

// Threads
static THD_WORKING_AREA(timeout_thread_wa, 256);
static THD_WORKING_AREA(wdt_supervisor_thread_wa, 256);
static THD_FUNCTION(timeout_thread, arg);
static THD_FUNCTION(wdt_supervisor_thread, arg);

static inline void wdt_publish(systime_t *slot) {
	systime_t now = chVTGetSystemTimeX();
	__atomic_signal_fence(__ATOMIC_RELEASE);
	__atomic_store_n(slot, now, __ATOMIC_RELAXED);
}

static void wdt_reset_feed_timestamps(void) {
	systime_t now = chVTGetSystemTimeX();
	__atomic_signal_fence(__ATOMIC_RELEASE);
	for (int i = 0; i < MAX_THREADS_MONITOR; i++) {
		__atomic_store_n(&timeout_feed_timestamp[i], now, __ATOMIC_RELAXED);
	}
	__atomic_store_n(&timeout_thread_timestamp, now, __ATOMIC_RELAXED);
}

static bool wdt_channels_healthy(bool *all_recovered_out) {
	bool all_recovered = true;

	for (size_t i = 0; i < WDT_NUM_CHANNELS; i++) {
		// Load producer timestamp before reading now so an ISR preempting
		// between the reads can only advance now, keeping (now - last) valid
		// across 32-bit tick wraparound on single-core Cortex-M4.
		systime_t last = __atomic_load_n(wdt_channels[i].ts, __ATOMIC_RELAXED);
		__atomic_signal_fence(__ATOMIC_ACQUIRE);
		systime_t now = chVTGetSystemTimeX();
		systime_t age = (systime_t)(now - last);

		if (wdt_recovering && last == wdt_recovery_baseline[i]) {
			age = (systime_t)(now - wdt_recovery_start);
			all_recovered = false;
		}

		if (age >= wdt_channels[i].deadline) {
			return false;
		}
	}

	if (all_recovered_out != NULL) {
		*all_recovered_out = all_recovered;
	}
	return true;
}

static bool wdt_supervisor_check_and_kick(void) {
	syssts_t sts = chSysGetStatusAndLockX();
	bool all_recovered = true;
	bool ok = wdt_channels_healthy(&all_recovered);
	if (ok) {
		if (wdt_recovering && all_recovered) {
			wdt_recovering = false;
		}
		IWDG_ReloadCounter();
	}
	chSysRestoreStatusX(sts);
	return ok;
}

static bool iwdg_wait_sr_clear(void) {
	for (uint32_t i = 0; i < IWDG_SR_POLL_LIMIT; i++) {
		if ((IWDG->SR & (IWDG_SR_RVU | IWDG_SR_PVU)) == 0) {
			return true;
		}
	}
	return false;
}

static bool iwdg_configure(uint8_t prescaler, uint16_t reload) {
	// Reload once before waiting so a stuck PVU/RVU flag cannot keep
	// feeding the watchdog forever inside a polling loop.
	IWDG_ReloadCounter();
	if (!iwdg_wait_sr_clear()) {
		chSysHalt("IWDG config timeout");
		return false;
	}

	IWDG_WriteAccessCmd(IWDG_WriteAccess_Enable);
	IWDG_SetReload(reload);
	IWDG_SetPrescaler(prescaler);

	if (!iwdg_wait_sr_clear()) {
		chSysHalt("IWDG config timeout");
		return false;
	}

	IWDG_ReloadCounter();
	return true;
}

static systime_t wdt_supervisor_sleep_step(systime_t prev) {
	systime_t now = chVTGetSystemTimeX();
	if ((systime_t)(now - prev) >= WDT_SUPERVISOR_PERIOD) {
		prev = now;
	}
	return chThdSleepUntilWindowed(prev, prev + WDT_SUPERVISOR_PERIOD);
}

void timeout_init(void) {
	timeout_msec = 1000;
	last_update_time = 0;
	timeout_brake_current = 0.0;
	timeout_kill_sw_mode = KILL_SW_MODE_DISABLED;
	has_timeout = false;
	kill_sw_active = false;
	wdt_reset_feed_timestamps();
	wdt_iwdg_slow = false;
	wdt_recovering = false;
	wdt_recovery_start = 0;
	for (size_t i = 0; i < WDT_NUM_CHANNELS; i++) {
		wdt_recovery_baseline[i] = 0;
	}

	IWDG_WriteAccessCmd(IWDG_WriteAccess_Enable);

	// IWDG counter clock: LSI/4
	IWDG_SetPrescaler(IWDG_Prescaler_4);

	/* Set counter reload value to obtain 12ms IWDG TimeOut.
	 *
	 * LSI timer per datasheet is 32KHz typical, but 17KHz min
	 * and 47KHz max over the complete range of operating conditions,
	 * so reload time must ensure watchdog will work correctly under
	 * all conditions.
	 *
	 * Watchdog supervisor runs every 1ms at WDT_SUPERVISOR_PRIO, giving
	 * 11ms nominal margin against the 12ms worst-case timeout when the
	 * wdt clock runs at max freq (47KHz) due to oscillator tolerances.
	 *
	 * t_IWDG(ms) = t_LSI(ms) * 4 * 2^(IWDG_PR[2:0]) * (IWDG_RLR[11:0] + 1)
	 * t_LSI(ms) [MAX] = 0.021276ms
	 * 12ms = 0.0212765 * 4 * 1 * (140 + 1)
	 *
	 * Counter Reload Value = 140
	 *
	 * When LSI clock runs the slowest, the IWDG will expire every 33.17ms
	*/
	IWDG_SetReload(140);

	IWDG_ReloadCounter();

	/* Enable IWDG (the LSI oscillator will be enabled by hardware) */
	IWDG_Enable();

	init_done = true;

	chThdCreateStatic(wdt_supervisor_thread_wa, sizeof(wdt_supervisor_thread_wa),
			WDT_SUPERVISOR_PRIO, wdt_supervisor_thread, NULL);
	chThdCreateStatic(timeout_thread_wa, sizeof(timeout_thread_wa),
			NORMALPRIO, timeout_thread, NULL);
}

void timeout_configure(systime_t timeout, float brake_current, KILL_SW_MODE kill_sw_mode) {
	timeout_msec = timeout;
	timeout_brake_current = brake_current;
	timeout_kill_sw_mode = kill_sw_mode;
}

void timeout_reset(void) {
	last_update_time = chVTGetSystemTimeX();
}

bool timeout_has_timeout(void) {
	return has_timeout;
}

float timeout_secs_since_update(void) {
	return UTILS_AGE_S(last_update_time);
}

bool timeout_kill_sw_active(void) {
	return kill_sw_active;
}

systime_t timeout_get_timeout_msec(void) {
	return timeout_msec;
}

float timeout_get_brake_current(void) {
	return timeout_brake_current;
}

KILL_SW_MODE timeout_get_kill_sw_mode(void) {
	return timeout_kill_sw_mode;
}

void timeout_set_kill_sw_ext(bool kill_set) {
	kill_sw_ext_set = kill_set;
}


void timeout_configure_IWDT_slowest(void) {
	if (!init_done) {
		return;
	}

	// As we expect to lock the CPU for a couple of ms make sure that shutdown is not sampling the button input,
	// as that can cause a shutdown. Callers that already hold utils_sys_lock_cnt() (timeout_flash_lock())
	// must disable sampling before masking interrupts.
	if (!utils_sys_is_locked()) {
		SHUTDOWN_SET_SAMPLING_DISABLED(true);
	}

	syssts_t sts = chSysGetStatusAndLockX();
	if (!wdt_iwdg_slow) {
		bool all_recovered = true;
		if (!wdt_channels_healthy(&all_recovered)) {
			chSysHalt("Watchdog stale");
		} else {
			// Allow re-entry while recovery is still within its non-renewable
			// SysTick deadline (needed for back-to-back flash writes such as
			// app config + backup). Under CORTEX_SIMPLIFIED_PRIORITY, SysTick
			// freezes while utils_sys_lock_cnt() is held, so wedged-burst
			// termination relies on unlocked SysTick delivery between writes.
			if (wdt_recovering && all_recovered) {
				wdt_recovering = false;
			}
			if (iwdg_configure(IWDG_Prescaler_256, 4000)) {
				wdt_iwdg_slow = true;
			}
		}
	}
	chSysRestoreStatusX(sts);
}

void timeout_configure_IWDT(void) {
	if (!init_done) {
		return;
	}

	syssts_t sts = chSysGetStatusAndLockX();
	bool restored = false;
	if (wdt_iwdg_slow && iwdg_configure(IWDG_Prescaler_4, 140)) {
		wdt_iwdg_slow = false;
		restored = true;
		// Start one non-renewable recovery window across a burst of writes so
		// threads blocked during flash get their normal deadline to check in
		// once without letting repeated writes mask a stalled subsystem.
		if (!wdt_recovering) {
			for (size_t i = 0; i < WDT_NUM_CHANNELS; i++) {
				wdt_recovery_baseline[i] = __atomic_load_n(wdt_channels[i].ts, __ATOMIC_RELAXED);
			}
			__atomic_signal_fence(__ATOMIC_ACQUIRE);
			wdt_recovery_start = chVTGetSystemTimeX();
			wdt_recovering = true;
		}
	}
	chSysRestoreStatusX(sts);

	if (restored && !utils_sys_is_locked()) {
		SHUTDOWN_SET_SAMPLING_DISABLED(false);
	}
}

void timeout_flash_lock(void) {
	chMtxLock(&m_flash_maint_mtx);
	SHUTDOWN_SET_SAMPLING_DISABLED(true);
	utils_sys_lock_cnt();
	timeout_configure_IWDT_slowest();
}

void timeout_flash_unlock(void) {
	timeout_configure_IWDT();
	utils_sys_unlock_cnt();
	SHUTDOWN_SET_SAMPLING_DISABLED(false);
	chMtxUnlock(&m_flash_maint_mtx);
}

bool timeout_had_IWDG_reset(void) {
	// The live RCC_CSR flags are captured and cleared at the start of main(),
	// check the stored snapshot.
	return (crash_info.reset_flags & RCC_CSR_WDGRSTF) != 0;
}

static THD_FUNCTION(timeout_thread, arg) {
	(void)arg;

	chRegSetThreadName("Timeout");

	for(;;) {
		bool kill_sw = false;

		switch (timeout_kill_sw_mode) {
		case KILL_SW_MODE_PPM_LOW:
			kill_sw = !palReadPad(HW_ICU_GPIO, HW_ICU_PIN);
			break;

		case KILL_SW_MODE_PPM_HIGH:
			kill_sw = palReadPad(HW_ICU_GPIO, HW_ICU_PIN);
			break;

		case KILL_SW_MODE_ADC2_LOW:
			kill_sw = ADC_VOLTS(ADC_IND_EXT2) < 1.65;
			break;

		case KILL_SW_MODE_ADC2_HIGH:
			kill_sw = ADC_VOLTS(ADC_IND_EXT2) > 1.65;
			break;

		case KILL_SW_MODE_ADC3_LOW:
			kill_sw = ADC_VOLTS(ADC_IND_EXT3) < 1.65;
			break;

		case KILL_SW_MODE_ADC3_HIGH:
			kill_sw = ADC_VOLTS(ADC_IND_EXT3) > 1.65;
			break;

		case KILL_SW_MODE_SWDIO_LOW:
			kill_sw = !palReadPad(GPIOA, 13);
			break;

		case KILL_SW_MODE_SWDIO_HIGH:
			kill_sw = palReadPad(GPIOA, 13);
			break;

		case KILL_SW_MODE_SWCLK_LOW:
			kill_sw = !palReadPad(GPIOA, 14);
			break;

		case KILL_SW_MODE_SWCLK_HIGH:
			kill_sw = palReadPad(GPIOA, 14);
			break;

		default:
			break;
		}

		if (kill_sw_ext_set) {
			kill_sw = true;
		}

		if (kill_sw || (timeout_msec != 0 && chVTTimeElapsedSinceX(last_update_time) > MS2ST(timeout_msec))) {
			if (!has_timeout && !kill_sw_active) {
				mc_interface_release_motor_override();
			}
			mc_interface_unlock();
			mc_interface_select_motor_thread(1);
			mc_interface_set_brake_current(timeout_brake_current);
			mc_interface_select_motor_thread(2);
			mc_interface_set_brake_current(timeout_brake_current);

			if (kill_sw) {
				mc_interface_ignore_input_both(20);
			} else {
				has_timeout = true;
			}
		} else {
			has_timeout = false;
		}

		kill_sw_active = kill_sw;

		// Re-arm the PVD supply dip latch (its ISR masks the line to rate-limit a
		// bouncing supply to one latched dip per iteration). Locked because IMR is
		// also read-modified-written by EXTI_Init calls from other threads.
		chSysLock();
		EXTI->IMR |= EXTI_Line16;
		chSysUnlock();

		// Publish progress only after kill-switch, motor timeout braking, and PVD
		// re-arming have completed so a stalled timeout_thread is caught by
		// wdt_supervisor_thread.
		wdt_publish(&timeout_thread_timestamp);

		chThdSleepMilliseconds(10);
	}
}

static THD_FUNCTION(wdt_supervisor_thread, arg) {
	(void)arg;

	chRegSetThreadName("WDT sup");

	systime_t prev = chVTGetSystemTimeX();

	for (;;) {
		// Stop reloading while any monitored channel is overdue.
		// A persistent stall causes an IWDG reset, reported as
		// FAULT_CODE_BOOTING_FROM_WATCHDOG_RESET.
		wdt_supervisor_check_and_kick();
		prev = wdt_supervisor_sleep_step(prev);
	}
}
