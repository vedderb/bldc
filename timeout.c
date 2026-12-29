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
#include "main.h"

// Private variables
static volatile bool init_done = false;
static volatile systime_t timeout_msec;
static volatile systime_t last_update_time;
static volatile float timeout_brake_current;
static volatile KILL_SW_MODE timeout_kill_sw_mode;
static volatile bool has_timeout;
static volatile bool kill_sw_active;
static volatile bool kill_sw_ext_set = false;
FOC_CCMRAM volatile systime_t timeout_feed_timestamp[MAX_THREADS_MONITOR];
static volatile systime_t timeout_thread_timestamp;
static MUTEX_DECL(flash_mtx);

// Threads
static THD_WORKING_AREA(timeout_thread_wa, 256);
static THD_WORKING_AREA(wdt_thread_wa, 256);
static THD_FUNCTION(timeout_thread, arg);
static THD_FUNCTION(wdt_thread, arg);

// Called locked, so that no feed can move a timestamp past now while it is compared.
static bool threads_ok(void) {
	systime_t now = chVTGetSystemTimeX();
	bool ok = (now - timeout_feed_timestamp[THREAD_MCPWM]) < MS2ST(10) &&
			(now - timeout_thread_timestamp) < MS2ST(20);
#if CAN_ENABLE
	ok = ok && (now - timeout_feed_timestamp[THREAD_CANBUS]) < MS2ST(25);
#endif
	return ok;
}

static bool motors_off(void) {
	int motor_last = mc_interface_get_motor_thread();
	mc_interface_select_motor_thread(1);
	bool off = mc_interface_get_state() == MC_STATE_OFF;
	mc_interface_select_motor_thread(2);
	off = off && mc_interface_get_state() == MC_STATE_OFF;
	mc_interface_select_motor_thread(motor_last);
	return off;
}

// Bounded, as a stuck flag would otherwise keep the system locked until the
// watchdog resets it, which takes up to 60 s in slow mode.
static void iwdg_wait_update(void) {
	for (int i = 0;(IWDG->SR & (IWDG_SR_RVU | IWDG_SR_PVU)) != 0;i++) {
		if (i > 100000) {
			chSysHalt("IWDG update stuck.");
		}
	}
}

// Locked so that a feed from wdt_thread cannot drop the write access.
static void iwdg_set(uint8_t prescaler, uint16_t reload) {
	if (!init_done) {
		return;
	}

	syssts_t sts = chSysGetStatusAndLockX();
	IWDG_ReloadCounter();
	iwdg_wait_update();
	IWDG_WriteAccessCmd(IWDG_WriteAccess_Enable);
	IWDG_SetReload(reload);
	IWDG_SetPrescaler(prescaler);
	iwdg_wait_update();
	IWDG_ReloadCounter();
	chSysRestoreStatusX(sts);
}

void timeout_init(void) {
	timeout_msec = 1000;
	last_update_time = 0;
	timeout_brake_current = 0.0;
	timeout_kill_sw_mode = KILL_SW_MODE_DISABLED;
	has_timeout = false;
	kill_sw_active = false;

	// Held so that no flash writer changes the watchdog mode during its configuration.
	chMtxLock(&flash_mtx);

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
	 * wdt_thread runs every 1ms, well within the 12ms that the wdt allows
	 * when its clock runs at the max freq (47KHz) due to oscillator tolerances.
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

	timeout_thread_timestamp = chVTGetSystemTimeX();
	chThdCreateStatic(timeout_thread_wa, sizeof(timeout_thread_wa), NORMALPRIO, timeout_thread, NULL);
	// Above the application threads, so that their load cannot delay the feed.
	chThdCreateStatic(wdt_thread_wa, sizeof(wdt_thread_wa), NORMALPRIO + 6, wdt_thread, NULL);

	init_done = true;
	chMtxUnlock(&flash_mtx);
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
	// as that can cause a shutdown.
	SHUTDOWN_SET_SAMPLING_DISABLED(true);
	iwdg_set(IWDG_Prescaler_256, 4000);
}

void timeout_configure_IWDT(void) {
	if (!init_done) {
		return;
	}

	SHUTDOWN_SET_SAMPLING_DISABLED(false);
	iwdg_set(IWDG_Prescaler_4, 140);
}

// Serializes flash writers. Sampling is disabled and the motor is released before the
// system is locked, as both can block.
bool timeout_flash_lock(void) {
	chMtxLock(&flash_mtx);

	SHUTDOWN_SET_SAMPLING_DISABLED(true);
	mc_interface_ignore_input_both(5000);
	mc_interface_release_motor_override_both();
	bool ok = mc_interface_wait_for_motor_release_both(3.0);
	utils_sys_lock_cnt();

	// Motor detection does not respect the input ignore, and the slow watchdog
	// must not hide a stalled thread.
	if (!ok || !motors_off() || (init_done && !threads_ok())) {
		utils_sys_unlock_cnt();
		SHUTDOWN_SET_SAMPLING_DISABLED(false);
		chMtxUnlock(&flash_mtx);
		return false;
	}

	iwdg_set(IWDG_Prescaler_256, 4000);
	FLASH_Unlock();
	FLASH_ClearFlag(FLASH_FLAG_OPERR | FLASH_FLAG_WRPERR | FLASH_FLAG_PGAERR |
			FLASH_FLAG_PGPERR | FLASH_FLAG_PGSERR);
	return true;
}

void timeout_flash_unlock(int ignore_ms) {
	FLASH_Lock();
	mc_interface_ignore_input_both(ignore_ms);
	iwdg_set(IWDG_Prescaler_4, 140);
	utils_sys_unlock_cnt();
	SHUTDOWN_SET_SAMPLING_DISABLED(false);
	chMtxUnlock(&flash_mtx);
}

// One word takes at most 100 us, so the watchdog and the interrupts are left as they are. The
// motor must still be off, as the interrupts cannot read their vectors from flash meanwhile.
bool timeout_flash_program_word(uint32_t address, uint32_t data) {
	chMtxLock(&flash_mtx);

	mc_interface_ignore_input_both(5000);
	bool ok = motors_off();
	if (!ok) {
		mc_interface_release_motor_override_both();
		ok = mc_interface_wait_for_motor_release_both(3.0);
	}

	if (ok) {
		FLASH_Unlock();
		FLASH_ClearFlag(FLASH_FLAG_OPERR | FLASH_FLAG_WRPERR | FLASH_FLAG_PGAERR |
				FLASH_FLAG_PGPERR | FLASH_FLAG_PGSERR);
		ok = FLASH_ProgramWord(address, data) == FLASH_COMPLETE;
		FLASH_Lock();
	}

	mc_interface_ignore_input_both(100);
	chMtxUnlock(&flash_mtx);
	return ok;
}

bool timeout_had_IWDG_reset(void) {
	// The live RCC_CSR flags are captured and cleared at the start of main(),
	// check the stored snapshot.
	// A stuck motor control interrupt ends in a software reset.
	return (crash_info.reset_flags & RCC_CSR_WDGRSTF) != 0 ||
			(crash_info.type == CRASH_IRQ_DEADLINE && crash_info.crash_boot + 1 == crash_info.boot_count);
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

		timeout_thread_timestamp = chVTGetSystemTimeX();
		chThdSleepMilliseconds(10);
	}
}

static THD_FUNCTION(wdt_thread, arg) {
	(void)arg;

	chRegSetThreadName("WDT");

	for(;;) {
		// Not feeding produces a reset, which shows up in the GUI logs as
		// FAULT_CODE_BOOTING_FROM_WATCHDOG_RESET.
		chSysLock();
		if (threads_ok()) {
			IWDG_ReloadCounter();
		}
		chSysUnlock();
		chThdSleepMilliseconds(1);
	}
}
