#include "tests.h"
#include "config.h"
#include "sim.h"
#include "mc_interface.h"
#include "mcpwm_foc.h"
#include <math.h>
#include <stdlib.h>
#include <string.h>

#define RPM				(M_PI / 30.)
#define DEG				(M_PI / 180.)
#define TRACK_TIME		.060 // The firmware tracks the turning motor before it is switched on
#define FIND_TIME		.300 // LC-HFI has to find the angle in this time
#define STEP			.001 // Of the commands

typedef enum {
	FAST, // Up to the speed where the motor needs --voltage
	SLOW, // Up to half the speed of the fast tests, with the current in all directions
	HFI, // Up to the speed where LC-HFI hands over to the observer
	RIDE, // The shaft is free, with a flywheel
	START // Observer only, at parts of the speed of the fast tests. Scored above START_SPEED of it
} kind_t;

#define START_SPEED		.04 // The observer cannot see the angle of a rotor that turns slower

// From the calibration on, which --sim winding and --sim magnets set
typedef enum {
	COLD,
	WINDING, // Hot after a short time
	HOT // With the magnets
} heat_t;

// Currents are in parts of the current limit and speeds in parts of the limit for the kind of test,
// which test_speed calculates. The time starts when the motor is switched on, and with LC-HFI when
// that has found the angle.
struct test {
	const char *name, *help;
	kind_t kind;
	mc_foc_control_sample_mode mode;
	double seconds;
	double current, speed;
	heat_t heat;
	// The current at a time, false to switch the motor off
	bool (*command)(double t, double *id, double *iq);
	double (*shaft)(double t); // Speed over that of the test

	// Only for some
	bool duty; // Duty control, with the voltage that the current needs at rest
	void (*setup)(mc_configuration *c); // Other settings
	double write; // Time when the settings without setup are written
	bool keep; // The motor has to stay on then, otherwise it has to start again
	mc_fault_code fault; // Has to stop the motor
	double flywheel; // Free shaft from the time 0 on, with this times the inertia of the ride test
	bool (*locked)(double t); // Something blocks the free shaft
	bool rolling; // LC-HFI starts on a shaft that turns already
};

static double ramp(double t, double from, double time) {
	return fmin(1., fmax(0., (t - from) / time));
}

// Observer
static bool steady(double t, double *id, double *iq) {
	(void)id;
	*iq *= ramp(t, 0., .012);
	return true;
}

static bool flip(double t, double *id, double *iq) {
	*iq *= t < .075 ? -1. : 1.;
	return steady(t, id, iq);
}

static bool brake(double t, double *id, double *iq) {
	*iq *= t < .075 ? 1. : -1.;
	return steady(t, id, iq);
}

static bool weaken(double t, double *id, double *iq) {
	*id = -.42 * fabs(*iq) * ramp(t, .040, .028);
	*iq *= .9;
	return steady(t, id, iq);
}

static bool sine(double t, double *id, double *iq) {
	*id = -.175 * fabs(*iq) * (1. + cos(31. * t)) * ramp(t, 0., .012);
	*iq *= sin(38. * t);
	return steady(t, id, iq);
}

static bool chop(double t, double *id, double *iq) {
	*iq *= cos(53. * t) > 0. ? 1. : -1.;
	return steady(t, id, iq);
}

static bool unload(double t, double *id, double *iq) {
	*iq *= t < .090 ? 1. : .08;
	return steady(t, id, iq);
}

static double swing_low(double t) {
	return 1. + .31 * sin(2. * M_PI / .113 * t);
}

static double swing_high(double t) {
	return .93 + .07 * sin(2. * M_PI / .113 * t);
}

// LC-HFI
static bool load(double t, double *id, double *iq) {
	(void)t;
	(void)id;
	(void)iq;
	return true;
}

static bool steps(double t, double *id, double *iq) {
	static const double part[] = {.2, 1., -1., .5, -.2, 0., -1., 1.};
	(void)id;
	*iq *= part[(int)(t / .045) & 7];
	return true;
}

static bool restart(double t, double *id, double *iq) {
	(void)id;
	*iq *= t < .100 ? 1. : -1.;
	return fmod(t, .100) < .090;
}

static bool blip(double t, double *id, double *iq) {
	static const double off[] = {.003, .008, .015, .019};
	(void)id;
	(void)iq;
	return fmod(t, .060) < .060 - off[(int)(t / .060) & 3];
}

static double stand(double t) {
	(void)t;
	return 0.;
}

// Little current most of the time, when the dead time disturbs LC-HFI most, and then all of it at once
static bool idle(double t, double *id, double *iq) {
	(void)id;
	*iq *= fmod(t, .09) < .06 ? .02 : fmod(t, .18) < .09 ? 1. : -1.;
	return true;
}

static double wander(double t) {
	return .5 * sin(2. * M_PI / .21 * fmax(0., t - .02)) + .2 * sin(2. * M_PI / .073 * fmax(0., t - .02));
}

static double creep(double t) {
	return ramp(t, .04, .02);
}

static double turn(double t) {
	return sin(2. * M_PI / .3 * fmax(0., t - .04));
}

// Starts with the observer
static bool against(double t, double *id, double *iq) {
	*iq = -*iq;
	return steady(t, id, iq);
}

static bool reverse(double t, double *id, double *iq) {
	*iq *= t < .12 ? -1. : 1.;
	return steady(t, id, iq);
}

static bool blocked(double t) {
	return t >= .06 && t < .16;
}

static double constant(double t) {
	(void)t;
	return 1.;
}

static double cruise(double t) {
	return ramp(t, .02, .04);
}

static double regen(double t) {
	return -cruise(t);
}

// Full current takes the flywheel to the speed of the test in 0.4 s
static bool ride(double t, double *id, double *iq) {
	(void)id;
	*iq *= t < .25 ? 1. : t < .37 ? .3 : t < .75 ? -1. : t < .90 ? 1. : 0.;
	return !(t >= .25 && t < .33);
}

static void mtpa(mc_configuration *c) {
	c->foc_mtpa_mode = MTPA_MODE_IQ_MEASURED;
}

static void no_drop(mc_configuration *c) {
	c->foc_flux_drop = 0.f;
}

static void slot(mc_configuration *c) {
	c->foc_lc_hfi_slot = c->foc_lc_hfi_slot > 0.f ? -1.f : 1.f;
}

static void limit(mc_configuration *c) {
	c->l_current_max_scale = .9f;
}

// The pulses of the scan are above the absolute limit, and the load is below it
static void scan(mc_configuration *c) {
	c->l_slow_abs_current = true;
	c->l_abs_current_max = .1f * c->foc_lc_hfi_current;
}

#define V0		FOC_CONTROL_SAMPLE_MODE_V0
#define V7		FOC_CONTROL_SAMPLE_MODE_V0_V7
#define IP		FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL

#define OBSERVER_TESTS(type, info, mode) \
		{"fast" type "/flip", "Torque reversal" info, FAST, mode, .16, .25, .93, COLD, flip, swing_high}, \
		{"fast" type "/weaken", "Field weakening current" info, FAST, mode, .16, 1., -.98, COLD, weaken, swing_high}, \
		{"fast" type "/ramp", "Constant current" info, FAST, mode, .16, .6, 1., COLD, steady, swing_high}, \
		{"fast" type "/chop", "Several torque reversals" info, FAST, mode, .16, .8, -.77, COLD, chop, swing_high}, \
		{"fast" type "/brake", "From full drive to full brake current" info, FAST, mode, .16, 1., .86, COLD, brake, swing_high}, \
		{"fast" type "/unload", "The current goes away, hot winding" info, FAST, mode, .16, 1., -.93, WINDING, unload, swing_high}, \
		{"fast" type "/hot", "Several torque reversals, hot motor" info, FAST, mode, .16, .8, -.77, HOT, chop, swing_high}, \
		{"slow" type "/flip", "Torque reversal, hot winding" info, SLOW, mode, .16, 1., .14, WINDING, flip, swing_low}, \
		{"slow" type "/weaken", "Field weakening current" info, SLOW, mode, .16, 1., -.52, COLD, weaken, swing_low}, \
		{"slow" type "/sine", "Current of both axes in all directions, hot winding" info, SLOW, mode, .16, 1., -.14, WINDING, sine, swing_low}, \
		{"slow" type "/chop", "Several torque reversals" info, SLOW, mode, .16, .8, -.37, COLD, chop, swing_low}, \
		{"slow" type "/hot", "Several torque reversals, hot motor" info, SLOW, mode, .16, .8, -.37, HOT, chop, swing_low}

static const test_t m_tests[] = {
		OBSERVER_TESTS("", "", V0),
#ifdef HW_HAS_PHASE_SHUNTS
		// The firmware ignores this mode on other hardware
		OBSERVER_TESTS("_v7", ", sampling in V0 and V7", V7),
#endif
		OBSERVER_TESTS("_ip", ", sampling in V0 with interpolation", IP),

		{"fast/mtpa", "Several torque reversals with MTPA on", FAST, V0, .16, .8, -.77, COLD, chop, swing_high, .setup = mtpa},
		{"fast/no_drop", "Several torque reversals, hot motor without foc_flux_drop", FAST, V0, .16, .8, -.77, HOT,
				chop, swing_high, .setup = no_drop},

		{"hfi/steps", "Load steps on a blocked rotor", HFI, V0, .36, 1., 0., COLD, steps, stand},
		{"hfi/creep", "Load steps at low speed", HFI, V0, .36, 1., -.15, COLD, steps, creep},
		{"hfi/turn", "Through zero speed under load", HFI, V0, .36, 1., .6, COLD, load, turn},
		{"hfi/handover", "To the observer and back under load", HFI, V0, .36, .5, 1.6, COLD, load, turn},
		{"hfi/restart", "Off and on again under load", HFI, V0, .30, .6, 0., COLD, restart, stand},
		{"hfi/duty", "Duty control on a blocked rotor, up to the current limit", HFI, V0, .36, 1.3, 0., COLD, steps, stand,
				.duty = true},
		{"hfi/mtpa", "Through zero speed with MTPA on", HFI, V0, .36, .85, .6, COLD, load, turn, .setup = mtpa},
		{"hfi/limit", "A new current limit while it runs", HFI, V0, .30, .6, 0., COLD, load, stand,
				.setup = limit, .write = .1, .keep = true},
		{"hfi/slot", "A new slot term while it runs", HFI, V0, .36, .6, 0., COLD, load, stand,
				.setup = slot, .write = .1},
		{"hfi/scan", "A scan above the absolute current limit has to stop it", HFI, V0, .10, .05, 0., COLD, load, stand,
				.setup = scan, .fault = FAULT_CODE_ABS_OVER_CURRENT},
		{"hfi/hot", "Through zero speed under load, hot motor", HFI, V0, .36, 1., .6, HOT, load, turn},
		{"hfi/idle", "Through zero speed without load, and full current at once", HFI, V0, .54, 1., .8, COLD, idle, wander},
		{"hfi/cruise", "Constant speed under load", HFI, V0, .30, 1., .6, COLD, load, cruise},
		{"hfi/regen", "Constant speed against the load", HFI, V0, .30, 1., .6, COLD, load, regen},
		{"hfi/roll", "Start on a rotor that rolls slowly", HFI, V0, .16, .6, .13, COLD, load, constant, .rolling = true},
		{"hfi/blip", "Released for 3 to 19 ms on a rotor that rolls", HFI, V0, .25, .6, .20, COLD, blip, constant, .rolling = true},
		{"hfi/crawl", "Start on a rotor that rolls slower than that", HFI, V0, .16, .6, .07, COLD, load, constant, .rolling = true},

		{"start/still", "Start of a flywheel at rest", START, V0, .40, 1., 0., COLD, steady, stand, .flywheel = 1.},
		{"start/heavy", "Start of a heavy flywheel at half current", START, V0, .50, .5, 0., COLD, steady, stand,
				.flywheel = 4.},
		{"start/coast", "Start on a rotor that coasts slowly", START, V0, .16, 1., .06, COLD, steady, constant},
		{"start/catch", "Brake a rotor that coasts slowly", START, V0, .16, 1., .06, COLD, against, constant},
		{"start/stall", "The flywheel is blocked under full current, and then free again", START, V0, .40, 1., .1,
				COLD, steady, constant, .flywheel = 1., .locked = blocked},
		{"start/reverse", "Brakes a flywheel into reverse and back through zero speed", START, V0, .32, 1., .1,
				COLD, reverse, constant, .flywheel = 1.},
		{"start/release", "Off and on again at low speed under load, hot winding", START, V0, .30, 1., .15, WINDING,
				restart, constant},

		{"ride", "Accelerates a flywheel, coasts, brakes into reverse and to a stop", RIDE, V0, 1., 1., 1., COLD, ride, stand},
};

const test_t *test_get(int num) {
	return num < (int)(sizeof(m_tests) / sizeof(m_tests[0])) ? &m_tests[num] : NULL;
}

const char *test_name(const test_t *t) {
	return t->name;
}

const char *test_help(const test_t *t) {
	return t->help;
}

typedef struct {
	int num, wrong;
	double sum2, worst;
	bool found, slipped; // The angle
	double start, change; // Times when it was found, and of the last sign of the torque
	int sign;
	double torque; // Filtered
	double work, set; // Sums of the torque and of that which the command gives at the right angle
	double peak;
	bool off; // The motor was off, or LC-HFI looked for the angle
} score_t;

static score_t m_score[SIM_MOTORS];
static double m_limit; // Current
static double m_torque[SIM_MOTORS]; // Which the command gives at the right angle
static double m_slow; // Shaft speed from which the start tests score

// Compares the angle that the control used for the currents of this sample with that of the rotor
static void monitor(int motor, bool v0) {
	const motor_all_state_t *m = mcpwm_foc_get_motor_state(motor == 1);
	const shaft_t *s = &sim_drive[motor].shaft;
	score_t *p = &m_score[motor];
	const double t = sim_time(), set = m_torque[motor];
	if (!v0) {
		return;
	}
	p->peak = fmax(p->peak, hypot(s->i.x, s->i.y));
	if (m->m_state != MC_STATE_RUNNING) {
		p->found = false;
		p->off = true;
		return;
	}
	if (fabs(s->speed) < m_slow) {
		p->found = false;
		return;
	}
	if (!p->found) {
		// LC-HFI does not follow the command before
		p->found = m->m_motor_state.iq_target != 0. || m->m_motor_state.id_target != 0.;
		p->off |= !p->found;
		p->start = p->change = t;
	}
	// The start tests score at once when the motor comes back
	if (!p->found || (t < p->start + .005 && !(m_slow > 0. && p->num))) {
		return;
	}

	double error = fabs(remainder(m->m_motor_state.phase - s->angle, 2. * M_PI)) / DEG;
	p->num++;
	p->sum2 += error * error;
	p->worst = fmax(p->worst, error);
	p->slipped |= !(error < 90.);

	const double low = .15 * 1.5 * s->m.pairs * s->m.flux * m_limit;
	int sign = set > low ? 1 : set < -low ? -1 : 0;
	if (sign != p->sign) {
		p->sign = sign;
		p->change = t;
	}
	p->torque += (s->torque - p->torque) * .02;
	if (sign && t > p->change + .015) {
		p->wrong += sign * p->torque < 0.;
		p->work += sign * s->torque;
		p->set += sign * set;
	}
}

static void invalid(const char *what, const char *arg) {
	fprintf(stderr, "%s %s\n", what, arg);
	exit(2);
}

void test_configure(mc_configuration *c, const options_t *o) {
	if (o->xml && !config_load_xml(c, o->xml)) {
		invalid("Cannot read the motor configuration", o->xml);
	}
	for (int i = 0; i < o->set_num; i++) {
		char name[64], value[64];
		if (sscanf(o->set[i], "%63[^=]=%63s", name, value) != 2 || !config_set(c, name, value)) {
			invalid("Not a parameter of the motor configuration:", o->set[i]);
		}
	}
}

// With the exact angle, for currents in parts of the limit
static double ideal_torque(const shaft_t *s, double id, double iq) {
	vec_t i = {id * m_limit, iq * m_limit}, psi = motor_flux(s, i);
	return 1.5 * s->m.pairs * (psi.x * i.y - psi.y * i.x);
}

// Drives a motor with currents in parts of the limit
static void drive(const test_t *t, int motor, double id, double iq) {
	const shaft_t *s = &sim_drive[motor].shaft;
	if (t->duty) {
		// The duty cycle of 1 is the bus voltage over the square root of 3
		mc_interface_set_duty(iq * m_limit * s->r * sqrt(3.) / s->m.bus);
		iq = fmax(-1., fmin(1., iq));
	} else {
		if (id != 0.) {
			mcpwm_foc_set_id_override(true, id * m_limit);
		}
		mc_interface_set_current(iq * m_limit);
	}
	m_torque[motor] = ideal_torque(s, id, iq);
}

// Writes the settings while the motor runs, and scores it from now on
static void write_settings(int motor, const mc_configuration *settings) {
	mc_configuration c = *settings;
	config_write(&c);
	m_score[motor] = (score_t){.peak = m_score[motor].peak};
}

// Speed of the test in electrical radians per second. The voltage that the motor needs with the
// current of the test limits it, and so does the sample rate.
static double test_speed(const test_t *t, const shaft_t *s, const mc_configuration *c, double part) {
	double rate = c->foc_f_zv;
#ifdef HW_HAS_PHASE_SHUNTS
	rate *= c->foc_control_sample_mode == V7 ? 2. : 1.;
#endif
	double i = m_limit * t->current, drop = s->r * i;
	double voltage = part * sim_supply_voltage(1.5 * part * i);
	vec_t psi = motor_flux(s, (vec_t){0., i});
	double flux = hypot(psi.x, psi.y), across = drop * psi.y / flux;
	double back = sqrt(fmax(0., voltage * voltage - across * across)) - drop * psi.x / flux;
	double speed = fmin(fmax(0., back) / flux, (t->kind == SLOW ? .065 : .22) * rate);
	return t->speed * (t->kind == HFI ? fmin(speed, c->foc_sl_erpm_hfi * RPM) : speed);
}

static const char *fault_name(mc_fault_code fault) {
	return mc_interface_fault_to_string(fault) + strlen("FAULT_CODE_");
}

static const char *check(int motor) {
	mc_fault_code fault = mc_interface_get_fault();
	return fault != FAULT_CODE_NONE ? fault_name(fault) :
			sim_drive[motor].shaft.outside ? "outside the motor map" : m_score[motor].slipped ? "angle lost" : NULL;
}

void test_run(const test_t *t, const motor_t *m, const options_t *o, result_t *result) {
	const bool hfi = t->kind == HFI || t->kind == RIDE;
	mc_configuration *c = &sim_config[0];
	config_motor(c, m);
	bool calibrated = config_calibration(c, m);
	c->foc_control_sample_mode = t->mode;
	c->foc_sensor_mode = hfi && calibrated ? FOC_SENSOR_MODE_LC_HFI : FOC_SENSOR_MODE_SENSORLESS;
	test_configure(c, o);
	if (hfi && c->foc_sensor_mode == FOC_SENSOR_MODE_SENSORLESS) {
		for (int i = 0; i < SIM_MOTORS; i++) {
			result[i] = (result_t){.stop = "not calibrated", .rms = NAN, .torque = NAN};
		}
		return;
	}

	const mc_configuration settings = *c;
	m_limit = c->l_current_max;
	uint32_t random = 40503u * (o->seed + 1);
	for (int i = 0; i < SIM_MOTORS; i++) {
		sim_config[i] = settings;
		if (t->setup) {
			t->setup(&sim_config[i]);
		}
		random_uniform(&random);
		sim_attach(i, m, M_PI * random_uniform(&random), o->seed);
		motor_heat(&sim_drive[i].shaft, t->heat == COLD ? 0. : sim_effects.winding,
				t->heat == HOT ? sim_effects.magnets : 0.);
	}
	const double speed = test_speed(t, &sim_drive[0].shaft, &settings, o->voltage);
	test_t at_full = *t;
	at_full.speed = 1.;
	const double full = test_speed(&at_full, &sim_drive[0].shaft, &settings, o->voltage);
	m_slow = t->kind == START ? START_SPEED * full : 0.;
	sim_boot();
	sim_run(.02);

	// The second motor turns in the other direction
	const double dir[] = {1., -1.};
	for (int i = 0; i < SIM_MOTORS; i++) {
		shaft_t *s = &sim_drive[i].shaft;
		s->driven = true;
		s->speed = dir[i] * speed * t->shaft(0.);
		if (t->kind == RIDE) {
			s->m.inertia = 1.5 * m->pairs * m->flux * m_limit * m->pairs * .4 / speed;
		} else if (t->flywheel > 0.) {
			s->m.inertia = t->flywheel * 1.5 * m->pairs * m->flux * m_limit * m->pairs * .4 / full;
		}
	}
	sim_monitor = monitor;

	double now = hfi && !t->rolling ? 0. : -TRACK_TIME, find = sim_time() - now + FIND_TIME;
	bool running = true;
	while (now < t->seconds && running) {
		bool found = true;
		running = false;
		for (int i = 0; i < SIM_MOTORS; i++) {
			shaft_t *s = &sim_drive[i].shaft;
			result_t *r = &result[i];
			mc_interface_select_motor_thread(i + 1);
			s->outside &= now >= 0.; // Not from the jump to the speed at the start
			if (!r->stop) {
				r->stop = check(i);
			}
			if (now == 0. && hfi && !r->stop && !m_score[i].found) {
				found = false;
				r->stop = sim_time() > find ? "angle not found" : NULL;
			}
			s->driven = t->kind == RIDE ? now == 0. : !(t->flywheel > 0. && now >= 0.);
			// The block stops the flywheel with ten times the torque of the current limit, in about 10 ms
			s->friction = t->locked && t->locked(now) ? 15. * m->pairs * m->flux * m_limit : 0.;
			s->accel = (dir[i] * speed * t->shaft(now + STEP) - s->speed) / STEP;

			if (t->write > 0. && fabs(now - t->write) < .5 * STEP && !r->stop) {
				write_settings(i, &settings);
			}
			double id = 0., iq = (t->speed < 0. ? -dir[i] : dir[i]) * t->current;
			if (r->stop || now < 0. || !t->command(now, &id, &iq)) {
				mc_interface_release_motor();
			} else {
				drive(t, i, id, iq);
			}
			running |= !r->stop;
		}
		sim_run(STEP);
		if (found) {
			now = now < 0. && now > -STEP ? 0. : now + STEP;
		}
	}

	for (int i = 0; i < SIM_MOTORS; i++) {
		const score_t *p = &m_score[i];
		result_t *r = &result[i];
		r->rms = p->num ? sqrt(p->sum2 / p->num) : NAN;
		r->worst = p->worst;
		r->peak = p->peak / m_limit;
		r->torque = p->set > 0. ? p->work / p->set : NAN;
		if (t->fault != FAULT_CODE_NONE) {
			r->stop = !r->stop ? "no fault" : strcmp(r->stop, fault_name(t->fault)) ? r->stop : NULL;
		} else if (!r->stop && t->write > 0. && p->off == t->keep) {
			r->stop = t->keep ? "switched off" : "settings not taken";
		} else if (!r->stop) {
			r->stop = !p->num ? (m_slow > 0. ? "did not start" : "did not run") : r->rms > 15. || r->worst > 60. ? "angle error" :
					p->wrong ? "wrong torque" : NULL;
		}
	}
}
