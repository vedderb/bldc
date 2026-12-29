// Tests when shutdown.c switches off the power
#include <setjmp.h>
#include <stdio.h>
#include <string.h>

#include "conf_general.h"

// Only the hold pin is replaced. How the button is used comes from the hardware file
static void hold(bool on);
#undef HW_SHUTDOWN_HOLD_ON
#undef HW_SHUTDOWN_HOLD_OFF
#define HW_SHUTDOWN_HOLD_ON()	hold(true)
#define HW_SHUTDOWN_HOLD_OFF()	hold(false)
#include "../../hwconf/shutdown.c"

#define NEVER	1e6

uint32_t sim_peripherals[0x30000 / 4]; // See stm32f4xx.h of the simulator
double sim_shunt[2], sim_vin_r1;

static systime_t now;
static jmp_buf done;
static double end, press_start, press_end, motor_end, motor_stop, off_time;
static double second_press = NEVER; // For 1 s
static bool on_again; // The power was held on again after switching off
static app_configuration conf;

static double seconds(void) {
	return (double)now / CH_CFG_ST_FREQUENCY;
}

static void hold(bool on) {
	if (!on && off_time == NEVER) {
		off_time = seconds();
	}
	on_again = on_again || (on && off_time != NEVER);
}

bool hw_sample_shutdown_button(void) {
	return (seconds() >= press_start && seconds() < press_end) ||
			(seconds() >= second_press && seconds() < second_press + 1.0);
}

bool smart_switch_is_pressed(void) {
	return false;
}

systime_t chVTGetSystemTimeX(void) {
	return now;
}

void chThdSleep(systime_t ticks) {
	now += ticks;

	// Every command to the motor does this
	if (seconds() < motor_end) {
		shutdown_reset_timer();
	}

	if (seconds() > end) {
		longjmp(done, 1);
	}
}

thread_t *chThdGetSelfX(void) {
	static thread_t thread;
	return &thread;
}

thread_t *chThdCreateStatic(void *wsp, size_t size, tprio_t prio, tfunc_t f, void *arg) { return NULL; }
const app_configuration *app_get_configuration(void) { return &conf; }
uint64_t mc_interface_get_odometer(void) { return 0; }
float mc_interface_get_rpm(void) { return 0.0; }
bool conf_general_store_backup_data(void) { return true; }
void mc_interface_ignore_input_both(int time_ms) {}
void mc_interface_release_motor_override_both(void) {}

bool mc_interface_wait_for_motor_release_both(float timeout) {
	for (int i = 0;i < timeout * 1000.0 && seconds() < motor_stop;i++) {
		chThdSleepMilliseconds(1);
	}
	return seconds() >= motor_stop;
}

void lispif_process_shutdown(void) {}

// Runs the thread from startup. The button is pressed from start to stop, and the motor is
// used until motor. Returns the time when the power was switched off the first time.
static double run(SHUTDOWN_MODE mode, double start, double stop, double motor) {
	now = 0;
	end = 60.0;
	press_start = start;
	press_end = stop;
	motor_end = motor;
	off_time = NEVER;
	on_again = false;
	conf.shutdown_mode = mode;
	m_button_pressed = false;
	shutdown_init();
	shutdown_reset_timer();

	if (setjmp(done) == 0) {
		shutdown_thread(NULL);
	}

	return off_time;
}

static bool ok = true;

// The button is sampled for 0.7 s at a time
static void check(const char *name, double off, double expected) {
	bool good = off >= expected && off < expected + 1.6;
	ok = ok && good;
	printf("%-8s %-56s ", HW_NAME, name);
	if (off == NEVER) {
		printf("stays on");
	} else {
		printf("%5.1f s ", off);
	}
	printf("  %s\n", good ? "ok" : "FAILED");
}

int main(void) {
	// The hardware reads its button and does not only return 1
	press_start = NEVER;
	bool has_button = !HW_SAMPLE_SHUTDOWN();

#ifdef HW_SHUTDOWN_NO
	check("off after 10 s, button released", run(SHUTDOWN_MODE_OFF_AFTER_10S, NEVER, NEVER, 0.0), 10.0);
	check("off after 10 s, motor used for 20 s", run(SHUTDOWN_MODE_OFF_AFTER_10S, NEVER, NEVER, 20.0), 30.0);
#endif
	check("off after 10 s, button input active", run(SHUTDOWN_MODE_OFF_AFTER_10S, 0.0, NEVER, 0.0), 10.0);
	check("off after 1 min, not before", run(SHUTDOWN_MODE_OFF_AFTER_1M, 0.0, NEVER, 0.0), NEVER);
	check("toggle, button released", run(SHUTDOWN_MODE_TOGGLE_BUTTON_ONLY, NEVER, NEVER, 0.0), NEVER);
	check("toggle, button input active", run(SHUTDOWN_MODE_TOGGLE_BUTTON_ONLY, 0.0, NEVER, 0.0), NEVER);
	check("always on, button released", run(SHUTDOWN_MODE_ALWAYS_ON, NEVER, NEVER, 0.0), NEVER);

	if (has_button) {
		check("toggle, button pressed from 5 to 7 s", run(SHUTDOWN_MODE_TOGGLE_BUTTON_ONLY, 5.0, 7.0, 0.0), 7.0);
		check("off after 1 min, button pressed from 5 to 7 s", run(SHUTDOWN_MODE_OFF_AFTER_1M, 5.0, 7.0, 0.0), 7.0);
#ifndef HW_SHUTDOWN_NO
		check("off after 10 s, button input not active", run(SHUTDOWN_MODE_OFF_AFTER_10S, NEVER, NEVER, 0.0), NEVER);
#else
		check("toggle, held for 2 s when switching on", run(SHUTDOWN_MODE_TOGGLE_BUTTON_ONLY, 0.0, 2.0, 0.0), NEVER);
		check("toggle, held for 7 s when switching on", run(SHUTDOWN_MODE_TOGGLE_BUTTON_ONLY, 0.0, 7.0, 0.0), NEVER);
		second_press = 10.0;
		check("toggle, the same and pressed again from 10 to 11 s", run(SHUTDOWN_MODE_TOGGLE_BUTTON_ONLY, 0.0, 7.0, 0.0), 11.0);
		second_press = NEVER;
		check("toggle, pressed from 2 to 3 s", run(SHUTDOWN_MODE_TOGGLE_BUTTON_ONLY, 2.0, 3.0, 0.0), 3.0);
		check("off after 10 s, held for 2 s when switching on", run(SHUTDOWN_MODE_OFF_AFTER_10S, 0.0, 2.0, 0.0), 10.0);

		// A latching switch must always switch off in this mode, however early it is opened
		double latest = 0.0;
		for (double open = 0.0;open < 20.0;open += 0.05) {
			double delay = run(SHUTDOWN_MODE_ALWAYS_OFF, 0.0, open, 0.0) - open;
			if (delay > latest || on_again) {
				latest = on_again ? NEVER : delay;
			}
		}
		check("always off, longest time after opening the switch", latest, 0.0);
		motor_stop = 25.0;
		check("always off, opened after 1 s, motor stops after 25 s", run(SHUTDOWN_MODE_ALWAYS_OFF, 0.0, 1.0, 0.0), 25.0);
		motor_stop = 0.0;
#endif
	}

	return ok ? 0 : 1;
}
