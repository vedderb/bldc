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

#endif
