/*
	Copyright 2016 - 2019 Benjamin Vedder	benjamin@vedder.se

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

#include "utils_sys.h"
#include "hal.h"
#include "app.h"
#include <math.h>
#include <string.h>
#include <stdlib.h>

// Global
int(*utils_read_hall_fun)(bool is_second_motor, int samples) = utils_read_hall_hw;

// Private variables
static volatile int sys_lock_cnt = 0;

/**
 * A system locking function with a counter. For every lock, a corresponding unlock must
 * exist to unlock the system. That means, if lock is called five times, unlock has to
 * be called five times as well. Note that chSysLock and chSysLockFromIsr are the same
 * for this port.
 */
void utils_sys_lock_cnt(void) {
	if (!sys_lock_cnt) {
		chSysLock();
	}
	sys_lock_cnt++;
}

/**
 * A system unlocking function with a counter. For every lock, a corresponding unlock must
 * exist to unlock the system. That means, if lock is called five times, unlock has to
 * be called five times as well. Note that chSysUnlock and chSysUnlockFromIsr are the same
 * for this port.
 */
void utils_sys_unlock_cnt(void) {
	if (sys_lock_cnt) {
		sys_lock_cnt--;
		if (!sys_lock_cnt) {
			chSysUnlock();
		}
	}
}

/**
 * Check whether the system lock counter is active or interrupts are masked.
 */
bool utils_sys_is_locked(void) {
	return (sys_lock_cnt > 0) || !port_irq_enabled(port_get_irq_status());
}

/**
 * Terminate and join any active threads in @p thds, clearing each slot to NULL.
 */
void utils_sys_stop_threads(thread_t *thds[], size_t count) {
	for (size_t i = 0; i < count; i++) {
		if (thds[i]) {
			chThdTerminate(thds[i]);
		}
	}

	for (size_t i = 0; i < count; i++) {
		if (thds[i]) {
			chThdWait(thds[i]);
			thds[i] = NULL;
		}
	}
}

/**
 * Get ID of second motor.
 *
 * @return
 * id for second motor. -1 if this hardware only has one motor.
 */
uint8_t utils_second_motor_id(void) {
#ifdef HW_HAS_DUAL_MOTORS
	uint8_t id_next = app_get_configuration()->controller_id + 1;
	if (id_next == 255) {
		id_next = 0;
	}
	return id_next;
#else
	return 0;
#endif
}

// The vote of utils_read_hall_hw for any pins, one pad at a time
static __attribute__((noinline, cold, noipa)) int read_hall_slow(bool is_second_motor, int extra) {
	int total = 1 + 2 * extra;
	if (total < 1) {
		total = 1;
	}
	const int tres = total / 2;
	int h1 = 0, h2 = 0, h3 = 0;
#ifdef HW_HAS_DUAL_MOTORS
	if (is_second_motor) {
		do {
			h1 += READ_HALL1_2();
			h2 += READ_HALL2_2();
			h3 += READ_HALL3_2();
		} while (--total);
		return (h1 > tres) | ((h2 > tres) << 1) | ((h3 > tres) << 2);
	}
#else
	(void)is_second_motor;
#endif
	do {
		h1 += READ_HALL1();
		h2 += READ_HALL2();
		h3 += READ_HALL3();
	} while (--total);
	return (h1 > tres) | ((h2 > tres) << 1) | ((h3 > tres) << 2);
}

// The same vote with one port read per sample, for three pins on one port within five bits. A
// multiply copies each read to bits 4, 14 and 24, where a mask keeps one pin each as a counter.
static inline __attribute__((always_inline)) int read_hall_port(stm32_gpio_t *port,
		uint32_t p1, uint32_t p2, uint32_t p3, int extra) {
	const uint32_t lo = p1 < p2 ? (p1 < p3 ? p1 : p3) : (p2 < p3 ? p2 : p3);
	const uint32_t pins = (1u << (p1 - lo)) | (1u << (p2 - lo)) | (1u << (p3 - lo));
	const uint32_t spread = (1u << (4u - (p1 - lo))) | (1u << (14u - (p2 - lo))) | (1u << (24u - (p3 - lo)));
	const uint32_t counters = (1u << 4) | (1u << 14) | (1u << 24);
	uint32_t acc = (((palReadPort(port) >> lo) & pins) * spread) & counters;
	for (int i = 0; i < extra; i++) {
		acc += (((palReadPort(port) >> lo) & pins) * spread) & counters;
		acc += (((palReadPort(port) >> lo) & pins) * spread) & counters;
	}
	const int h1 = (acc >> 4) & 0x3ff, h2 = (acc >> 14) & 0x3ff, h3 = acc >> 24;
	return (h1 > extra) | ((h2 > extra) << 1) | ((h3 > extra) << 2);
}

#define HALL_ONE_PORT(g1, g2, g3, p1, p2, p3) ((g1) == (g2) && (g1) == (g3) && \
		(p1) - (p2) + 4u <= 8u && (p1) - (p3) + 4u <= 8u && (p2) - (p3) + 4u <= 8u)

/**
 * Read hall sensors
 *
 * @param is_second_motor
 * Use hall sensor port for second motor on dual motor hardware.
 *
 * @param samples
 * The number of extra samples to read and filter over. If this
 * is 0, only one sample will be used.
 *
 * @return
 * The state of the three hall sensors.
 */
FOC_ICODERAM int utils_read_hall_hw(bool is_second_motor, int samples) {
	// The counters hold 255 reads
	if (__builtin_expect((unsigned)samples > 99u, 0)) {
		return read_hall_slow(is_second_motor, samples);
	}
#ifdef HW_HAS_DUAL_MOTORS
	if (is_second_motor) {
#if defined(HW_HALL_ENC_GPIO4) && defined(HW_HALL_ENC_GPIO5) && defined(HW_HALL_ENC_GPIO6)
		if (HALL_ONE_PORT(HW_HALL_ENC_GPIO4, HW_HALL_ENC_GPIO5, HW_HALL_ENC_GPIO6,
				HW_HALL_ENC_PIN4, HW_HALL_ENC_PIN5, HW_HALL_ENC_PIN6)) {
			return read_hall_port(HW_HALL_ENC_GPIO4, HW_HALL_ENC_PIN4, HW_HALL_ENC_PIN5, HW_HALL_ENC_PIN6, samples);
		}
#endif
		return read_hall_slow(true, samples);
	}
#else
	(void)is_second_motor;
#endif
#if defined(HW_HALL_ENC_GPIO1) && defined(HW_HALL_ENC_GPIO2) && defined(HW_HALL_ENC_GPIO3)
	if (HALL_ONE_PORT(HW_HALL_ENC_GPIO1, HW_HALL_ENC_GPIO2, HW_HALL_ENC_GPIO3,
			HW_HALL_ENC_PIN1, HW_HALL_ENC_PIN2, HW_HALL_ENC_PIN3)) {
		return read_hall_port(HW_HALL_ENC_GPIO1, HW_HALL_ENC_PIN1, HW_HALL_ENC_PIN2, HW_HALL_ENC_PIN3, samples);
	}
#endif
	return read_hall_slow(false, samples);
}

const char* utils_hw_type_to_string(HW_TYPE hw) {
	switch (hw) {
	case HW_TYPE_VESC: return "HW_TYPE_VESC"; break;
	case HW_TYPE_VESC_BMS: return "HW_TYPE_VESC_BMS"; break;
	case HW_TYPE_CUSTOM_MODULE: return "HW_TYPE_CUSTOM_MODULE"; break;
	default: return "FAULT_HARDWARE"; break;
	}
}

/**
 * Check the minimum stack tp had left by counting the remaining fill characters.
 */
int utils_check_min_stack_left(thread_t *tp) {
	uint32_t *p = (uint32_t *)tp->p_stklimit;

	int free = 0;
	while (free < 8192) {
		if (*p++ != 0x55555555) {
			break;
		}
		free += sizeof(uint32_t);
	}

	return free;
}

/*
 * Check how much stack the current thread has left now.
 */
int utils_stack_left_now(void) {
	struct port_intctx *r13 = (struct port_intctx *)__get_PSP();
	return ((stkalign_t *)(r13 - 1) - chThdGetSelfX()->p_stklimit) * sizeof(stkalign_t);
}

/*
 * Check if function is on a valid address
 */
bool utils_is_func_valid(void *addr) {
	bool res = false;

	// Flash
	if ((uint32_t)addr >= 0x08000000 && (uint32_t)addr <= (0x08000000 + 1024 * 1024)) {
		res = true;
	}

	// Ram
	if ((uint32_t)addr >= 0x20000000 && (uint32_t)addr <= (0x20000000 + 1024 * 128)) {
		res = true;
	}

	// CCM
	if ((uint32_t)addr >= 0x10000000 && (uint32_t)addr <= (0x10000000 + 1024 * 64)) {
		res = true;
	}

	return res;
}
