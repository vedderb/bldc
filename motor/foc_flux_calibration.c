// SPDX-License-Identifier: GPL-3.0-or-later
// Standstill resistance, inverter voltage loss and q-axis saturation.
#include "foc_flux_calibration.h"
#include "utils_math.h"
#include <math.h>

enum { ALIGN, LOW_CURRENT, CHECK_SLOPE, RELEASE, SETTLE, AXES, SWING, DAMP };

// Out of line: calibration code is built for size.
static __attribute__((noinline)) float min_f(float a, float b) {
	return a < b ? a : b;
}

static __attribute__((noinline)) float max_f(float a, float b) {
	return a > b ? a : b;
}

static __attribute__((noinline)) float clip_f(float x, float lo, float hi) {
	return max_f(lo, min_f(x, hi));
}

static __attribute__((noinline)) float clamp_abs(float x, float lim) {
	return clip_f(x, -lim, lim);
}

__attribute__((cold)) bool foc_flux_begin(foc_flux_test_t *t, float dt, float current, float voltage,
		float ld, float lq, float pm, float resistance) {
	if (!(dt > 0.f && dt <= .00025f && current > 0.f && voltage > 0.f &&
			ld > 0.f && lq > 0.f && pm > 0.f && resistance > 0.f)) {
		return false;
	}
	*t = (foc_flux_test_t){.dt = dt, .current = current, .voltage = voltage,
			.ld = ld, .lq = lq, .pm = pm, .initial_r = resistance, .cosine = 1.f, .sign = 1};
	// Beyond I*(Lq-Ld) = PM flux the alignment can be unstable.
	t->high = min_f(.48f * current, .5f * voltage / resistance);
	if (lq > ld) {
		t->high = min_f(t->high, .39f * pm / (lq - ld));
	}
	t->kp = .15f * ld / dt;
	t->ki = .15f * resistance;
	t->ms = (int)(.001f / dt + .5f);
	float tau = 1000.f * lq / resistance;
	t->ramp = t->ms * (395 + (int)min_f(350.f, tau));
	// Allow a high-inertia rotor to settle before averaging the DC levels.
	// Reserve both post-swing paths within 3.6 s, including rounded V0 counts at 21 kHz.
	t->hold = t->ms * (610 + (int)clip_f(14.f * tau, 340.f, 2100.f));
	return t->high > .02f * current;
}

static bool small_response(const foc_flux_test_t *t) {
	return t->lq * t->current < .65f * t->pm && t->lq < 2.f * t->ld;
}

static bool magnet_dominant(const foc_flux_test_t *t) {
	return t->lq * t->current < .20f * t->pm;
}

// Align on phase A so the signs of B and C are well defined. The transverse
// circuit acts as an electrical damper while the rotor settles.
static __attribute__((noinline)) foc_flux_result align(foc_flux_test_t *t, float bus, float ia, float ib, float va,
		float *alpha, float *beta) {
	int ms = t->ms;
	int duration = t->stage == ALIGN ? t->hold : (t->stage == RELEASE ? 60 : 168) * ms;
	int n = ++t->tick;
	if (t->stage == ALIGN) {
		float u = min_f(1.f, (float)n / t->ramp);
		t->level = u * u * t->high;
		// A strong PM rotor starting opposite the field can break away
		// late enough to trip the current guard. Start slightly off axis
		// and return to phase A before either DC measurement.
		if (small_response(t) && magnet_dominant(t)) {
			ib -= 1.2f * t->high * u * (1.f - u);
		}
	} else {
		float goal = t->stage == RELEASE ? 0.f :
				(t->stage == CHECK_SLOPE ? .69f : .38f) * t->high;
		t->level += clamp_abs(goal - t->level, t->high / ((t->stage == RELEASE ? 30 : 56) * ms));
	}

	float error = t->level - ia;
	t->integrator = clamp_abs(t->integrator + t->ki * error, t->voltage);
	*alpha = t->integrator + t->kp * error;
	*beta = -t->kp * (ib - .92f * clamp_abs(ib, .5f * t->high));
	utils_saturate_vector_2d_call(alpha, beta, t->voltage);

	int samples = 32 * ms;
	if (n > duration - samples) {
		t->sum_i += ia;
		t->sum_v += .5f * (t->last_v + va);
	}
	t->last_v = va;
	if (n < duration) {
		return FLUX_MEASURING;
	}

	float i = t->sum_i / samples;
	float v = t->sum_v / samples;
	int next = t->stage + 1;
	// After the q-axis ramps these two stages brake and release the
	// rotor. Keep the original resistance and dead-time estimates.
	if (t->probe > 0.f) {
		if (t->stage == RELEASE) {
			return FLUX_COMPLETE;
		}
		next = RELEASE;
	} else if (t->stage == ALIGN) {
		t->high_i = i;
		t->high_v = v;
	} else if (t->stage == LOW_CURRENT) {
		if (!(t->high_i - i > .45f * t->high && i > .20f * t->high)) {
			return FLUX_INCONCLUSIVE;
		}
		float r = (t->high_v - v) / (t->high_i - i);
		float dead = (v - r * i) * .5625e6f * t->dt / bus;
		if (!(r > .125f * t->initial_r && r < 1.25f * t->initial_r && dead > 0.f && dead < 2.f)) {
			return FLUX_INCONCLUSIVE;
		}
		t->resistance = r;
		t->dead_us = dead;
		// On high-voltage drives the switching loss can dominate the
		// original V/I reading. Confirm a large correction at the midpoint
		// before replacing R and the current controller's integral gain.
		if (r > .25f * t->initial_r) {
			next = RELEASE;
		}
	} else if (t->stage == CHECK_SLOPE) {
		float di = t->high_i - i;
		float expected = t->resistance * di;
		if (!(di > .20f * t->high && di < .42f * t->high &&
				fabsf(t->high_v - v - expected) < .12f * expected)) {
			return FLUX_INCONCLUSIVE;
		}
	} else if (t->stage == RELEASE) {
		bool small = small_response(t);
		if (small) {
			if (magnet_dominant(t) || t->resistance * t->dt > .115f * t->lq) {
				t->stage = DAMP;
				t->tick = 0;
				*alpha = *beta = 0.f;
				return FLUX_MEASURING;
			}
			t->current = min_f(.90f * t->current, 10.f * t->voltage * t->dt / t->lq);
		}
		float ramp_samples = small ? 5.f : 12.f;
		float drive = t->current * max_f(2.2f * t->resistance, t->lq / (ramp_samples * t->dt));
		t->probe = min_f(t->voltage, max_f(drive, 1.4e-6f * bus * t->dead_us / t->dt));
	}
	t->sum_i = t->sum_v = 0.f;
	t->tick = 0;
	t->stage = next;
	return FLUX_MEASURING;
}

// Cogging can hold the rotor away from phase A. Measure the small-signal
// tensor using two opposite pulse pairs on each axis. Only the line matters.
static __attribute__((noinline)) void axes(foc_flux_test_t *t, float ia, float ib, float *alpha, float *beta) {
	int n = t->tick++;
	float v = min_f(t->voltage, .25f * t->current * t->ld / t->dt);
	if (n == 16) {
		float min = .32f * v * t->dt / t->ld;
		if (t->ld < .96f * t->lq && t->gd * t->gd + t->gq * t->gq > min * min) {
			float angle = .5f * utils_fast_atan2_call(t->gq, t->gd);
			utils_fast_sincos_call(angle, &t->sine, &t->cosine);
		}
		t->tick = 0;
		t->stage = SWING;
		return;
	}

	bool x = n >= 8;
	float sign = (n & 4) ? -1.f : 1.f;
	if (!(n & 3)) {
		t->ia = ia;
		t->ib = ib;
	} else if ((n & 3) != 3) {
		float a = sign * (ia - t->ia);
		float b = sign * (ib - t->ib);
		t->gd += x ? a : b;
		t->gq += x ? b : -a;
	}
	if (!(n & 2)) {
		float u = (n & 1 ? -v : v) * sign;
		if (x) {
			*alpha = u;
		} else {
			*beta = -u;
		}
	}
}

// Each triangle crosses the two current levels twice. Interpolate between
// samples and use the closing flux at zero current to remove voltage bias.
static __attribute__((noinline)) foc_flux_result swing(foc_flux_test_t *t, float ia, float ib, float va, float vb,
		float *alpha, float *beta) {
	float q = t->cosine * ib - t->sine * ia;
	float vq = t->cosine * vb - t->sine * va;
	float voltage = .5f * (t->last_v + vq) * t->sign;
	t->last_v = vq;
	int n = t->tick++;
	if (!n) {
		t->initial = q;
	}
	float i = (q - t->initial) * t->sign;
	float di = i - t->prev;
	bool salient = (t->lq - t->ld) * t->current > 1.2f * t->pm;
	float peak = (salient ? .82f : .84f) * t->current;
	if (n) {
		float step = t->dt * (voltage - .5f * t->resistance * (i + t->prev));
		for (;;) {
			int k = t->edge;
			int j = k == 1 || k == 2;
			float threshold = k == 4 ? 0.f : (j ? .70f : .30f) * t->current;
			if (k < 2 ? i <= threshold : i > threshold) {
				break;
			}
			float h = (threshold - t->prev) / di;
			if (!(h >= 0.f && h <= 1.f)) {
				return FLUX_INCONCLUSIVE;
			}
			float flux = t->flux + h * step;
			float time = (float)(n - 1) + h;
			if (k == 4) {
				float closure = flux / time;
				for (int m = 0; m < 2; m++) {
					float level = t->current * (m ? .70f : .30f);
					t->secant[m] += .25f * (t->sum[m] - t->time[m] * closure) / level;
				}
				if (t->sign < 0) {
					float change = .5f * (t->closure - closure);
					t->motion = change * (.5f * (t->duration + time)) / t->current;
					// A longer ramp also gives a light rotor time to turn.
					if (t->extended && fabsf(t->motion) > .01f * t->secant[0]) {
						return FLUX_INCONCLUSIVE;
					}
					// The two torque impulses need not cancel. Restore
					// the low field for a strongly salient rotor. Otherwise
					// use zero voltage to avoid exciting a new swing.
					t->stage = salient ? LOW_CURRENT : DAMP;
					t->tick = 0;
					return FLUX_MEASURING;
				}
				t->closure = closure;
				t->duration = time;
				t->sign = -1;
				t->tick = 0;
				t->stage = SETTLE;
				return FLUX_MEASURING;
			}
			t->sum[j] += flux;
			t->time[j] += time;
			t->edge++;
		}
		t->flux += step;
		t->prev = i;
	}
	float lead = salient ? .8f : (small_response(t) ? .65f : .96f);
	// At the voltage limit a large q flux can take more than 84 samples to
	// build. Give a ramp that still rises freely up to 8 ms to reach the
	// upper crossing. Resistance flattens a ramp that cannot get there.
	bool late = n >= 84 && (t->edge > 1 || n >= 8 * t->ms || di * n < .5f * i);
	if (!t->turn && (i + max_f(0.f, lead * di) > peak || late)) {
		t->turn = n;
		t->extended |= n > 84;
	}
	if (t->turn && (n > 2 * t->turn + 24 || i < 0.f || (t->edge < 2 && di < 0.f))) {
		return FLUX_INCONCLUSIVE;
	}
	// A highly salient rotor can lose most of its differential Lq in
	// one ramp. Limit the next current step using the last measured
	// slope. Start tapering before the first crossing on those motors.
	float v = salient ? .83f * t->probe : t->probe;
	if (t->turn) {
		v = -v;
	} else if (i > (salient ? .2f : .4f) * t->current &&
			di > (salient ? .032f : .045f) * t->current) {
		float slope = min_f(t->lq / t->dt, (voltage - t->resistance * i) / di);
		float step = salient ? min_f(.085f * t->current, .35f * (peak - i)) : (peak - i) * (1.f / 3.f);
		float floor = (salient ? .2f : .32f) * v;
		v = min_f(v, i * t->resistance + max_f(floor, step * slope));
	}
	*alpha = -t->sign * v * t->sine;
	*beta = t->sign * v * t->cosine;
	return FLUX_MEASURING;
}

__attribute__((cold)) foc_flux_result foc_flux_step(foc_flux_test_t *t, float bus, float ia, float ib,
		float va, float vb, float *alpha, float *beta) {
	*alpha = *beta = 0.f;
	if (t->stage <= RELEASE) {
		return align(t, bus, ia, ib, va, alpha, beta);
	}
	if (t->stage == DAMP) {
		return ++t->tick >= 240 * t->ms ? FLUX_COMPLETE : FLUX_MEASURING;
	}
	if (t->stage == SETTLE) {
		float k = t->sign > 0 ? t->kp : 1.75f * t->kp;
		*alpha = -k * ia;
		*beta = -k * ib;
		utils_saturate_vector_2d_call(alpha, beta, t->voltage);
		if (++t->tick >= 24) {
			t->tick = t->edge = t->turn = 0;
			t->prev = t->flux = 0.f;
			t->sum[0] = t->sum[1] = t->time[0] = t->time[1] = 0.f;
			t->stage = t->sign > 0 ? AXES : SWING;
		}
	} else if (t->stage == AXES) {
		axes(t, ia, ib, alpha, beta);
	} else {
		return swing(t, ia, ib, va, vb, alpha, beta);
	}
	return FLUX_MEASURING;
}

__attribute__((cold)) bool foc_flux_fit(const foc_flux_test_t *t, float *percent, float *drop) {
	if (t->probe == 0.f) {
		float lq = 1.08f * t->lq - 60e-6f * t->resistance;
		*percent = (float)(int)max_f(80.f, 100.f * lq / t->lq + .5f);
		*drop = .106f;
		return true;
	}
	float a = t->secant[0], b = t->secant[1];
	if (!(a > .35f * t->lq && a < 2.f * t->lq && b > .5f * a && b < 1.18f * a)) {
		return false;
	}
	float motion = min_f(t->motion, .25f * t->lq);
	a += max_f(.02f * a, .625f * motion);
	b += max_f(.02f * b, .50f * motion);
	// Most of the excess q inductance on a deeply saturating IPM comes
	// from iron. Reduce the assumed unsaturated floor only if both the
	// measured curvature and the saliency support it.
	float salient = clip_f((.48f - t->ld / a) * 5.f, 0.f, 1.f);
	float bend = clip_f((.90f - b / a) * 8.f, 0.f, 1.f);
	float leak = (.5f - .2f * salient * bend) * min_f(t->ld, a);
	float ratio = (a - leak) / (b - leak);
	float x = clip_f(ratio * ratio, 1.f, 4.f);
	float k = (x - 1.f) / (.49f - .09f * x);
	float lq = x > 1.f ? leak + (a - leak) * sqrtf(1.f + .09f * k) : .5f * (a + b);
	*percent = (float)(int)(100.f * lq / t->lq + .5f);
	float t0 = 1.f / sqrtf(1.f + k * SQ(t->pm / (lq * t->current)));
	*drop = max_f(.006f, (1.f - leak / lq) * (1.f - t0));
	if (small_response(t)) {
		*drop = .5f * (*drop + .106f);
	} else if (t->lq > 4.f * t->ld && t->lq * t->current < 2.f * t->pm) {
		*drop = max_f(*drop, .10f);
	}
	return *percent >= 35.f && *percent <= 255.f && *drop >= 0.f && *drop <= .95f;
}
