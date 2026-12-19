// SPDX-License-Identifier: GPL-3.0-or-later
// Placement attributes and float helpers shared by the HFI estimator and
// the flux observer. Include after conf_general.h.
#ifndef HFI_MATH_H_
#define HFI_MATH_H_

#include <stdbool.h>

// Interrupt code runs from RAM. RAM is short on two-motor controllers,
// so the functions marked HFI_ICODE_SINGLE stay in flash there.
#define HFI_ICODE FOC_ICODERAM
#ifdef HW_HAS_DUAL_MOTORS
#define HFI_ICODE_SINGLE
#else
#define HFI_ICODE_SINGLE FOC_ICODERAM
#endif

// Setup and mode changes, built for size even in objects built for speed.
#define HFI_COLD_OS __attribute__((cold, optimize("Os", "no-align-functions")))

// Forced inline, so that the interrupt makes no call for these in objects
// that are built for size.
static inline __attribute__((always_inline)) float min_f(float a, float b) {
	return a < b ? a : b;
}

static inline __attribute__((always_inline)) float max_f(float a, float b) {
	return a > b ? a : b;
}

static inline __attribute__((always_inline)) float clip_f(float x, float lo, float hi) {
	if (x < lo) {
		x = lo;
	}
	if (x > hi) {
		x = hi;
	}
	return x;
}

static inline __attribute__((always_inline)) float clamp_abs_f(float x, float lim) {
	if (x > lim) {
		return lim;
	}
	if (x < -lim) {
		return -lim;
	}
	return x;
}

// clip_f and clamp_abs_f without comparisons, from max(t, 0) = (t + |t|) / 2: half the difference of
// the distances to the two limits. The sums round to the size of the limits, so these are only for
// values where a step of 1e-7 of the limit does not matter, which leaves out integrators.
static inline __attribute__((always_inline)) float clip_fabs_f(float x, float lo, float hi) {
	return .5f * (lo + hi) + .5f * (fabsf(x - lo) - fabsf(x - hi));
}

static inline __attribute__((always_inline)) float clamp_fabs_f(float x, float lim) {
	return .5f * (fabsf(x + lim) - fabsf(x - lim));
}

#endif
