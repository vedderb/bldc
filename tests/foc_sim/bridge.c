#include "bridge.h"
#include <math.h>
#include <string.h>

#define SQRT3			1.7320508075688772
#define MAX_STEP		4e-6
#define SLOW_STEP		60e-9 // While a node with little current moves
#define OFF_STEP		.5e-6 // While the diodes conduct with all switches off

static vec_t clarke(const double *abc) {
	return (vec_t){(2. * abc[0] - abc[1] - abc[2]) / 3., (abc[1] - abc[2]) / SQRT3};
}

static void phases(vec_t v, double *abc) {
	abc[0] = v.x;
	abc[1] = .5 * (SQRT3 * v.y - v.x);
	abc[2] = .5 * (-SQRT3 * v.y - v.x);
}

double random_uniform(uint32_t *state) {
	uint32_t x = *state;
	x ^= x << 13;
	x ^= x >> 17;
	x ^= x << 5;
	*state = x;
	return x / 2147483648. - 1.;
}

double random_normal(uint32_t *state) {
	double sum = 0.;
	for (int i = 0; i < 6; i++) {
		sum += random_uniform(state);
	}
	return sum * .70710678;
}

// Integral of the node voltage over the charge x that has moved. A diode holds it at the rails.
static double swept(double x, double drop) {
	return x <= 0. ? -drop * x : x >= 1. ? .5 + (x - 1.) * (1. + drop) : .5 * x * x;
}

// Average voltage of a node without a switch on, over the bus voltage. The current charges it.
static double floating(const bridge_t *b, double *node, double current, double dt) {
	double drop = b->diode * fmin(1., fabs(current) / .1) / b->bus;
	double from = *node, move = -current * dt / b->charge, to = from + move;
	*node = to < 0. ? 0. : to > 1. ? 1. : to;
	if (fabs(move) < 1e-9) {
		return from;
	}
	return (swept(to, drop) - swept(from, drop)) / move;
}

static bool compare_high(double at, bool up, double t) {
	return up ? t < at : t >= at;
}

static void sense(bridge_t *b, const double *before, const double *now, double dt) {
	double decay = exp(-dt / b->filter), ramp = (1. - decay) * b->filter / dt;
	for (int i = 0; i < 3; i++) {
		// The shunt of a low side also has the current of its diode
		bool seen = !b->low_side || (b->blank[i] > 0. || !b->enabled ? b->node[i] <= 0. && now[i] > 0. : !b->high[i]);
		double from = seen ? before[i] : 0., to = seen ? now[i] : 0.;
		b->sensed[i] = to + (b->sensed[i] - from) * decay - (to - from) * ramp;
	}
}

static void step(bridge_t *b, shaft_t *s, double dt) {
	double before[3], now[3], v[3], bus = b->bus;
	phases(s->i, before);
	for (int i = 0; i < 3; i++) {
		if (b->enabled && b->blank[i] <= 0.) {
			b->node[i] = b->high[i];
		}
		bus -= b->esr * before[i] * b->node[i];
	}
	for (int i = 0; i < 3; i++) {
		const bool driven = b->enabled && b->blank[i] <= 0.;
		v[i] = bus * (driven ? b->high[i] : floating(b, &b->node[i], before[i], dt));
	}
	motor_step(s, clarke(v), dt);
	phases(s->i, now);
	sense(b, before, now, dt);
	for (int i = 0; i < 3; i++) {
		b->terminal[i] += dt * v[i];
		b->drawn += dt * .5 * (before[i] + now[i]) * fmax(0., fmin(1., v[i] / bus));
	}
}

// All switches are off. The diodes conduct until the current is gone.
static void run_off(bridge_t *b, shaft_t *s, double dt) {
	// Less current cannot take a node from one rail to the other. It would swing between the
	// capacitance and the inductance.
	const double least = fmax(.01 * s->m.current, 1.5 * sqrt(b->charge * b->bus / fmin(s->m.ld, s->m.lq)));
	while (dt > 0. && !b->open) {
		double h = fmin(dt, OFF_STEP), before = hypot(s->i.x, s->i.y);
		step(b, s, h);
		dt -= h;
		b->open = before < least;
	}
	if (dt <= 0.) {
		return;
	}

	double v[3], zero[3] = {0., 0., 0.};
	phases(motor_step_open(s, dt), v);
	double low = fmin(v[0], fmin(v[1], v[2])), high = fmax(v[0], fmax(v[1], v[2]));
	if (high - low > b->bus + 2. * b->diode) {
		b->open = false; // The diodes rectify the back EMF
	}
	sense(b, zero, zero, dt);
	for (int i = 0; i < 3; i++) {
		// The dividers on the phases hold the lowest one at ground, unless a phase switches
		b->terminal[i] += dt * (v[i] - low + b->common * b->bus);
		b->node[i] = fmin(1., (v[i] - low) / b->bus);
	}
}

void bridge_run(bridge_t *b, shaft_t *s, const uint32_t compare[3], uint32_t top, bool up,
		double period, double t0, double t1) {
	if (!b->enabled) {
		run_off(b, s, t1 - t0);
		return;
	}

	b->open = false;
	double at[3];
	for (int i = 0; i < 3; i++) {
		double c = b->brake ? 0. : fmin(1., (double)compare[i] / top);
		// Out of range for a phase that does not switch
		at[i] = up ? (c >= 1. ? 2. : c) : (c <= 0. ? 2. : 1. - c);
		at[i] *= period;
	}

	double t = t0;
	while (t < t1 - 1e-12) {
		double next = fmin(t1, t + MAX_STEP), i[3];
		bool slow = false;
		phases(s->i, i);
		for (int k = 0; k < 3; k++) {
			bool high = compare_high(at[k], up, t + 1e-12);
			if (high != b->high[k]) {
				b->high[k] = high;
				b->blank[k] = b->dead;
			}
			if (at[k] > t + 1e-12) {
				next = fmin(next, at[k]);
			}
			if (b->blank[k] > 0.) {
				next = fmin(next, t + b->blank[k]);
				double change = 1.4 * b->blank[k] * b->bus / fmin(s->m.ld, s->m.lq);
				slow |= fabs(i[k]) < change + b->charge / b->blank[k];
			}
		}
		if (slow) {
			next = fmin(next, t + SLOW_STEP);
		}
		step(b, s, next - t);
		for (int k = 0; k < 3; k++) {
			b->blank[k] -= next - t;
			if (b->blank[k] < 1e-12) {
				b->blank[k] = 0.;
			}
		}
		t = next;
	}
}

void bridge_sample(bridge_t *b, double counts[3]) {
	for (int i = 0; i < 3; i++) {
		double x = b->sensed[i] * (1. + b->gain[i]) + b->offset[i] + b->noise * random_normal(&b->random);
		counts[i] = fmax(-2047., fmin(2047., nearbyint(x / b->amps_per_count)));
	}
}
