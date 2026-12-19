/*
	Copyright 2026 Lukas Hrazky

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

#include "imu_thread.h"
#include "drdy.h"
#include "transport_spi_hw.h"
#include "ch.h"
#include "terminal.h"
#include "commands.h"
#include "timer.h"
#include "utils_math.h"

#include <stdio.h>
#include <string.h>

// In DRDY mode, fall back to a timed read after this many sample periods
// without a data-ready edge, so a missed edge or an unwired pin can't stall
// the loop.
#define DRDY_TIMEOUT_PERIODS 2

// Reads on a dead bus can still "succeed" while returning constant data. A
// live MEMS chip always has noise, so treat this many consecutive
// bit-identical samples as a dead bus. The limit has enough headroom over the
// short duplicate runs of a poll transiently outrunning the ODR.
#define FROZEN_SAMPLES_LIMIT 32

static THD_FUNCTION(thread_func, arg);

static stkalign_t m_wa[THD_WORKING_AREA_SIZE(1024) / sizeof(stkalign_t)];
static thread_t *m_thd = NULL;
static imu_device_t *m_dev;
static drdy_t *m_drdy;
static volatile uint32_t m_read_fails;
static volatile uint32_t m_frozen_streak;
static float m_prev_sample[6];
static bool m_drdy_active = false;
static void (*m_cb)(float *accel, float *gyro, float *mag, float dt);
static bool m_cmds_registered = false;

#ifdef IMU_ASYNC_DMA
// Async mode: the DRDY interrupt starts the sample read and the DMA completion wakes the thread
static bool m_async_active = false;
static volatile bool m_async_missed; // an edge came while the previous sample was not taken yet
static volatile uint32_t m_async_ts; // timestamp of the edge the current read belongs to
static volatile uint32_t m_async_fallbacks;

// DRDY interrupt in async mode, system locked
static bool async_edge_i(void) {
	if (transport_spi_hw_async_start_i(m_dev->transport)) {
		m_async_ts = drdy_timestamp(m_drdy);
	} else {
		m_async_missed = true;
	}
	return true;
}

// DMA completion in async mode, system locked
static void async_done_i(void) {
	chBSemSignalI(&m_drdy->sem);
}

// The data-ready line stays high until the sample is read, so a sample that is already waiting
// gives no new edge and its read has to be started from here.
static void async_start_waiting_sample(void) {
	chSysLock();
	// Only a missed edge has a timestamp. When arming, the line can be high since before the
	// interrupt was enabled.
	uint32_t ts = m_async_missed ? drdy_timestamp(m_drdy) : timer_time_now();
	m_async_missed = false;
	if (palReadPad(m_drdy->gpio, m_drdy->pin) && transport_spi_hw_async_start_i(m_dev->transport)) {
		m_async_ts = ts;
	}
	chSysUnlock();
}

static void async_arm(void) {
	const imu_device_interface_t *iface = m_dev->interface;
	if (!transport_spi_hw_async_arm(m_dev->transport, iface->burst_reg, iface->burst_len, async_done_i)) {
		return;
	}
	chSysLock();
	if (!m_drdy->edge_hook_i) {
		// Drop a wakeup from before the hook, its sample is picked up below if still unread
		chBSemResetI(&m_drdy->sem, true);
		m_drdy->edge_hook_i = async_edge_i;
	}
	chSysUnlock();
	async_start_waiting_sample();
}

static void async_disarm(void) {
	m_drdy->edge_hook_i = NULL;
	transport_spi_hw_async_disarm(m_dev->transport);
}

// Take the sample the DMA has read. On a DRDY timeout, a missed edge or a failed transfer, do a
// regular read instead and start over.
static bool async_read(bool drdy, uint32_t *ts, float *accel, float *gyro, float *mag) {
	uint8_t raw[IMU_MAX_BURST];
	uint32_t sample_ts = m_async_ts; // before the take, which lets the next read start
	if (drdy && transport_spi_hw_async_take(m_dev->transport, raw)) {
		if (m_async_missed) {
			async_start_waiting_sample();
		}
		*ts = sample_ts;
		m_dev->interface->decode_burst(raw, accel, gyro, mag);
		return true;
	}

	m_async_fallbacks++;
	async_disarm();
	*ts = timer_time_now();
	bool ok = m_dev->interface->read_sample(m_dev, accel, gyro, mag);
	async_arm();
	return ok;
}
#endif

static bool read_sample(bool drdy, uint32_t *ts, float *accel, float *gyro, float *mag) {
#ifdef IMU_ASYNC_DMA
	if (m_async_active) {
		return async_read(drdy, ts, accel, gyro, mag);
	}
#endif
	(void)drdy; (void)ts;
	return m_dev->interface->read_sample(m_dev, accel, gyro, mag);
}

static void terminal_read_reg(int argc, const char **argv) {
	if (argc != 2) {
		commands_printf("This command requires one argument.");
		return;
	}

	if (!m_dev) {
		commands_printf("No active IMU.");
		return;
	}

	int reg = -1;
	sscanf(argv[1], "%i", &reg); // %i auto-detects base: 0x.. hex, else decimal
	if (reg < 0 || reg > 0xFF) {
		commands_printf("Invalid argument(s).");
		return;
	}

	uint8_t val = 0;
	if (transport_read_reg(m_dev->transport, m_dev->dev_addr, reg, &val, 1)) {
		char bl[9];
		utils_byte_to_binary(val, bl);
		commands_printf("Reg 0x%02x: 0x%02x (0b%s)", reg, val, bl);
	} else {
		commands_printf("Read failed.");
	}
}

static void terminal_status(int argc, const char **argv) {
	(void)argc;
	(void)argv;

	if (!m_dev) {
		commands_printf("No active IMU.");
		return;
	}

	commands_printf("Model         : %s", m_dev->interface->name);
	if (m_dev->variant) {
		commands_printf("Variant       : %s", m_dev->variant);
	}
	const char *running = m_thd ? "yes" : "no";
	if (m_thd && m_frozen_streak >= FROZEN_SAMPLES_LIMIT) {
		running = "frozen";
	}

	commands_printf(
			"Transport     : %s\n"
			"Running       : %s\n"
			"Sample Rate   : %d Hz\n"
			"Read fails    : %u",
			m_dev->transport->interface->name,
			running,
			m_dev->sample_rate_hz,
			m_read_fails);

#ifdef IMU_ASYNC_DMA
	if (m_async_active) {
		commands_printf("Async fallback: %u", m_async_fallbacks);
	}
#endif

	if (m_drdy_active) {
		commands_printf(
				"DRDY ints     : %u\n"
				"DRDY timeouts : %u\n",
				drdy_interrupt_count(m_drdy),
				drdy_timeout_count(m_drdy));
	}
}

// The timed loop period, rounded down to whole ticks so the rate is at least the requested one.
static systime_t loop_interval(uint16_t rate_hz) {
	return MAX(CH_CFG_ST_FREQUENCY / rate_hz, 1);
}

void imu_thread_set_device(imu_device_t *dev, uint16_t rate_hz, drdy_t *drdy) {
	m_dev = dev;
	m_drdy = drdy;
	m_read_fails = 0;
	m_frozen_streak = 0;
#ifdef IMU_ASYNC_DMA
	m_async_fallbacks = 0;
#endif

	// Interrupt mode only when both a DRDY pin is wired to this device and the device can
	// route its data-ready to it; otherwise the timed loop runs and the pin stays unused.
	// Resolved here (before configure()) so the device's configure() can adapt its
	// ODR/filter setup.
	dev->use_drdy = drdy != NULL && dev->interface->enable_drdy_output != NULL;

	// In DRDY mode this is the requested rate, which configure() replaces with the ODR it programs.
	dev->sample_rate_hz = dev->use_drdy ? rate_hz : CH_CFG_ST_FREQUENCY / loop_interval(rate_hz);

	if (!m_cmds_registered) {
		terminal_register_command_callback(
				"imu_read_reg",
				"Read a register of the active IMU",
				"[reg]",
				terminal_read_reg);
		terminal_register_command_callback(
				"imu_status",
				"Print status of the active IMU",
				0,
				terminal_status);
		m_cmds_registered = true;
	}
}

void imu_thread_start(void (*cb)(float *accel, float *gyro, float *mag, float dt)) {
	m_cb = cb;

	m_drdy_active = m_dev->use_drdy;
	if (m_drdy_active) {
		drdy_init(m_drdy);
		m_dev->interface->enable_drdy_output(m_dev, true);
	}

#ifdef IMU_ASYNC_DMA
	m_async_active = m_drdy_active && m_dev->interface->decode_burst &&
			transport_spi_hw_async_supported(m_dev->transport);
#endif

	// Run above NORMALPRIO threads and the CAN read thread (NORMALPRIO + 1) when the
	// transport allows it (is not CPU-heavy).
	tprio_t prio = m_dev->transport->interface->cpu_bound ? NORMALPRIO : NORMALPRIO + 2;
	m_thd = chThdCreateStatic(m_wa, sizeof(m_wa), prio, thread_func, NULL);
}

void imu_thread_stop(void) {
	if (m_thd) {
		chThdTerminate(m_thd);
		if (m_drdy_active) {
			drdy_signal(m_drdy); // unblock a DRDY wait so the thread sees the terminate flag
		}
		chThdWait(m_thd);
		m_thd = NULL;
	}

	if (m_dev && m_drdy_active) {
		m_dev->interface->enable_drdy_output(m_dev, false);
		drdy_deinit(m_drdy);
	}

	m_dev = NULL;
	m_drdy = NULL;
	m_drdy_active = false;
#ifdef IMU_ASYNC_DMA
	m_async_active = false;
#endif
}

static THD_FUNCTION(thread_func, arg) {
	(void)arg;
	chRegSetThreadName("IMU");

	const systime_t period = US2ST(1000000 / m_dev->sample_rate_hz);
	const systime_t interval = loop_interval(m_dev->sample_rate_hz);

	uint32_t last_ts = timer_time_now();
	systime_t deadline = chVTGetSystemTimeX();
	bool first_sample = true;

#ifdef IMU_ASYNC_DMA
	if (m_async_active) {
		async_arm();
	}
#endif

	while (!chThdShouldTerminateX()) {
		bool drdy = false;
		if (m_drdy_active) {
			drdy = drdy_wait(m_drdy, DRDY_TIMEOUT_PERIODS * period);
			if (chThdShouldTerminateX()) {
				break;
			}
		}

		uint32_t ts = drdy ? drdy_timestamp(m_drdy) : timer_time_now();

		float accel[3], gyro[3], mag[3];
		if (!read_sample(drdy, &ts, accel, gyro, mag)) {
			m_read_fails++;
			if (m_dev->interface->on_read_fail) {
				m_dev->interface->on_read_fail(m_dev);
			}
			// Always yield at least a tick so a lightweight on_read_fail can't busy-spin.
			chThdSleep(1);
			if (!m_drdy_active) {
				deadline = chVTGetSystemTimeX();
			}
			continue;
		}

		// Detect a dead bus by a run of bit-identical samples and stop calling the
		// callback until it changes again (mag is left out of the comparison).
		if (memcmp(m_prev_sample, accel, sizeof(accel)) == 0 &&
				memcmp(m_prev_sample + 3, gyro, sizeof(gyro)) == 0) {
			if (m_frozen_streak < FROZEN_SAMPLES_LIMIT) {
				m_frozen_streak++;
			}
		} else {
			m_frozen_streak = 0;
			memcpy(m_prev_sample, accel, sizeof(accel));
			memcpy(m_prev_sample + 3, gyro, sizeof(gyro));
		}
		bool frozen = m_frozen_streak >= FROZEN_SAMPLES_LIMIT;

		// An edge stamp can be older than the previous iteration's timeout-fallback stamp
		// (edge fired right after the timeout expired), keep dt from wrapping to negative.
		if (!first_sample && (int32_t)(ts - last_ts) <= 0) {
			ts = timer_time_now();
		}

		if (m_cb && !frozen) {
			float dt = first_sample ? 1.0f / m_dev->sample_rate_hz : timer_calc_diff(last_ts, ts);
			m_cb(accel, gyro, mag, dt);
		}
		first_sample = false;
		last_ts = ts;

		// In DRDY mode the next edge wakes the loop, we only sleep in timed mode
		if (!m_drdy_active) {
			systime_t now = chVTGetSystemTimeX();
			deadline += interval;
			systime_t remaining = deadline - now;
			if (remaining == 0 || remaining > interval) {
				// Too late for this deadline, restart the schedule
				deadline = now + 1;
				remaining = 1;
			}
			chThdSleep(remaining);
		}
	}

#ifdef IMU_ASYNC_DMA
	if (m_async_active) {
		async_disarm(); // give the bus back for the register access in imu_thread_stop()
	}
#endif
}
