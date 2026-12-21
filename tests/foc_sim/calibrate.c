#include "calibrate.h"
#include "ch.h"
#include "config.h"
#include "package.h"
#include "sim.h"
#include "conf_general.h"
#include "foc_raw.h"
#include "mc_interface.h"
#include "timeout.h"
#include <dlfcn.h>
#include <math.h>
#include <stdlib.h>
#include <string.h>

// Boots a new board with the motor and detects it. Returns the result of the
// detection, which is negative when it has failed.
static int detect(const motor_t *m, const options_t *o) {
	const double free_run = .02; // Friction of the bearings over the torque limit
	for (int i = 0; i < SIM_MOTORS; i++) {
		config_board(&sim_config[i], m);
		test_configure(&sim_config[i], o);
		sim_attach(i, m, 2. + i, o->seed);
		sim_drive[i].shaft.friction = free_run * 1.5 * m->pairs * m->flux * m->current;
	}
	sim_boot();
	sim_run(.1);
	return conf_general_detect_apply_all_foc(1.5 * m->r * m->current * m->current, true, false);
}

static const char *reason(int result) {
	return result == -10 ? "flux linkage" : result > -100 && result < -50 ?
			mc_interface_fault_to_string(result + 100) + strlen("FAULT_CODE_") : "sensors";
}

void detect_header(void) {
	printf("%-14s %17s %19s %19s %17s\n%-14s", "", "R mOhm", "Ld uH", "Lq uH", "flux mWb", "motor");
	printf(" %8s %8s %9s %9s %9s %9s %8s %8s\n", "found", "real", "found", "real", "found", "real", "found", "real");
}

void detect_run(const motor_t *m, const options_t *o, char *text, size_t size) {
	int res = detect(m, o);
	if (res < 0) {
		snprintf(text, size, "%-14s failed: %s\n", m->name, reason(res));
		return;
	}
	const volatile mc_configuration *c = mc_interface_get_configuration();
	double l = c->foc_motor_l * 1e6, diff = c->foc_motor_ld_lq_diff * 1e6;
	snprintf(text, size, "%-14s %8.4g %8.4g %9.5g %9.5g %9.5g %9.5g %8.4g %8.4g\n", m->name,
			c->foc_motor_r * 1e3, sim_drive[0].shaft.r * 1e3, l - .5 * diff, m->ld * 1e6, l + .5 * diff, m->lq * 1e6,
			c->foc_motor_flux_linkage * 1e3, m->flux * 1e3);
}

// The firmware for the package
static bool raw_info(void *info) { return foc_raw_info(info); }
static int raw_start(void *f, void *arg, float current) { return foc_raw_start((foc_raw_cb_t)f, arg, current); }
static void spawn(void (*f)(void *arg), void *arg) { chThdCreateStatic(NULL, 0, NORMALPRIO, f, arg); }
static void sleep_ms(uint32_t ms) { chThdSleepMilliseconds(ms); }
static float now(void) { return sim_time(); }
static int fault(void) { return mc_interface_get_fault(); }

static const package_host_t m_host = {
		.raw_info = raw_info,
		.raw_start = raw_start,
		.raw_set = foc_raw_set,
		.raw_state = foc_raw_state,
		.raw_stop = foc_raw_stop,
		.spawn = spawn,
		.sleep_ms = sleep_ms,
		.time = now,
		.fault = fault,
		.rpm = mc_interface_get_rpm,
		.voltage = mc_interface_get_input_voltage_filtered,
		.timeout_reset = timeout_reset,
		.has_timeout = timeout_has_timeout,
};

// The operations and result codes of the package
enum { LC_HFI = 1, FLUX };
static const char *const m_codes[] = {"", "aborted", "too little signal", "the rotor moved", "ambiguous", "bad fit",
		"not supported", "configuration", "not idle", "timing", "limit", "fault", "timeout", "firmware", "user interface"};

// Runs a calibration as main.lisp of the package does, with the results from res[2] on. When it
// fails, a comment for the calibration file is added to note.
static bool calibrate(package_call_t call, int op, float res[32], const char *name, char *note, size_t size) {
	const volatile mc_configuration *c = mc_interface_get_configuration();
	const float args[] = {op, c->motor_type, c->foc_f_zv, c->foc_motor_l * 1e6, c->foc_motor_ld_lq_diff * 1e6,
			c->foc_motor_r * 1e3, c->foc_motor_flux_linkage * 1e3, c->foc_current_kp, c->foc_current_ki,
			c->foc_mag_vd_max, c->l_max_duty, c->l_current_max, c->l_current_max_scale, c->l_current_min,
			c->l_current_min_scale, c->l_abs_current_max, c->foc_dt_us};
	int num = 0;
	if (call("ext-cal-start", args, sizeof(args) / sizeof(args[0]), NULL, 0) >= 0) {
		float state[4];
		do {
			chThdSleepMilliseconds(100);
			call("ext-cal-alive", NULL, 0, NULL, 0);
		} while (call("ext-cal-state", NULL, 0, state, 4) == 4 && state[0] < 3.f);
		num = call("ext-cal-result", NULL, 0, res, 32);
	}
	if (num > 6 && res[1] == 0.f) {
		return true;
	}

	size_t n = strlen(note);
	snprintf(note + n, size - n, "# %s: %s calibration failed: %s\n", name, op == FLUX ? "flux" : "LC-HFI",
			num > 6 ? m_codes[(int)res[1]] : "no result");
	return false;
}

static float rounded(float x, float digits) {
	return roundf(x * digits) / digits;
}

static void apply(mc_configuration *c) {
	conf_general_store_mc_configuration(c, false);
	mc_interface_set_configuration(c);
	chThdSleepMilliseconds(200);
}

void calibrate_run(const motor_t *m, const options_t *o, char *text, size_t size) {
	void *library = o->package ? dlopen(o->package, RTLD_NOW | RTLD_LOCAL) : NULL;
	package_open_t open = library ? (package_open_t)dlsym(library, "package_open") : NULL;
	package_call_t call = library ? (package_call_t)dlsym(library, "package_call") : NULL;
	if (!open || !call) {
		fprintf(stderr, "This needs the package, run make calibration\n");
		exit(2);
	}

	// The detected values, with the current limit of the tests instead of that of the board. When
	// the detection has failed, the values are entered by hand.
	char note[300] = "";
	int res = detect(m, o);
	mc_interface_select_motor_thread(1);
	const mc_configuration found = *(const mc_configuration *)mc_interface_get_configuration();
	mc_configuration c;
	config_motor(&c, m);
	memcpy(c.foc_offsets_voltage, found.foc_offsets_voltage, sizeof(c.foc_offsets_voltage));
	if (res < 0) {
		snprintf(note, sizeof(note), "# %s: detection failed: %s\n", m->name, reason(res));
		for (int i = 0; i < SIM_MOTORS; i++) {
			sim_drive[i].shaft.speed = 0.;
		}
		chThdSleepMilliseconds(2000);
	} else {
		c.foc_motor_r = found.foc_motor_r;
		c.foc_motor_l = found.foc_motor_l;
		c.foc_motor_ld_lq_diff = found.foc_motor_ld_lq_diff;
		c.foc_motor_flux_linkage = found.foc_motor_flux_linkage;
		conf_general_calc_apply_foc_cc_kp_ki_gain(&c, 1000.f);
	}
	apply(&c);
	open(&m_host);

	// Both results are rounded and applied as in ui.qml of the package
	float v[32] = {0.f};
	if (calibrate(call, FLUX, v, m->name, note, sizeof(note))) {
		c.foc_flux_lq = rounded(v[2], 1.f);
		c.foc_flux_drop = rounded(v[3], 1000.f);
		c.foc_dt_us = rounded(v[4], 1000.f);
		// The observer takes the voltage at the phases where the firmware uses its phase filters
		float r = v[20] > 0.f && c.foc_phase_filter_enable && c.foc_phase_filter_max_erpm > 0.f ? v[20] : v[5];
		c.foc_current_ki *= r / c.foc_motor_r;
		c.foc_motor_r = r;
		apply(&c);
	}
	if (calibrate(call, LC_HFI, v, m->name, note, sizeof(note))) {
		c.foc_lc_hfi_invert = v[2] != 0.f;
		c.foc_lc_hfi_bias = rounded(v[3], 1.f);
		c.foc_lc_hfi_floor = rounded(v[4], 1.f);
		c.foc_lc_hfi_load = rounded(v[5], 10.f);
		c.foc_lc_hfi_current = rounded(v[6], 10.f);
		c.foc_lc_hfi_cross[0] = rounded(v[7], 100.f);
		c.foc_lc_hfi_cross[1] = rounded(v[8], 100.f);
		c.foc_lc_hfi_slot = rounded(v[9], 100.f);
	}

	size_t n = snprintf(text, size, "%s%-14s", note, m->name);
	for (int i = 0; config_calibrated[i]; i++) {
		double x = 0.;
		config_get(&c, config_calibrated[i], &x);
		n += snprintf(text + n, size - n, ", %*.5g", (int)strlen(config_calibrated[i]), x);
	}
	snprintf(text + n, size - n, "\n");
}

void calibrate_header(void) {
	printf("%-14s", "motor");
	for (int i = 0; config_calibrated[i]; i++) {
		printf(", %s", config_calibrated[i]);
	}
	printf("\n");
}
