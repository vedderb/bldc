// SPDX-License-Identifier: GPL-3.0-or-later
// Free-shaft identification for the saturated flux observer.
#ifndef FOC_FLUX_CALIBRATION_H_
#define FOC_FLUX_CALIBRATION_H_

#include <stdbool.h>

typedef struct {
	int stage, tick, ms, hold, ramp, sign, turn, edge;
	bool extended;
	float dt, current, voltage, ld, lq, pm, initial_r;
	float resistance, dead_us, level, kp, ki, high, integrator;
	float high_i, high_v, sum_i, sum_v, last_v;
	float gd, gq, ia, ib, sine, cosine, probe;
	float initial, prev, flux, sum[2], time[2], secant[2];
	float closure, duration, motion;
} foc_flux_test_t;

typedef enum {
	FLUX_MEASURING,
	FLUX_COMPLETE,
	FLUX_INCONCLUSIVE
} foc_flux_result;

// Call once before enabling the bridge. dt is the time between V0 samples.
bool foc_flux_begin(foc_flux_test_t *t, float dt, float current, float voltage,
		float ld, float lq, float pm, float resistance);
// va, vb are the voltages from the timer compares in force at this sample.
// Apply the returned vector for the next two half cycles.
foc_flux_result foc_flux_step(foc_flux_test_t *t, float bus, float ia, float ib,
		float va, float vb, float *alpha, float *beta);
// With the bridge off, reduce the two q-axis measurements to motor settings.
bool foc_flux_fit(const foc_flux_test_t *t, float *percent, float *drop);

#endif
