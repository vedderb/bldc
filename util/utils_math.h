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

#ifndef UTILS_MATH_H_
#define UTILS_MATH_H_

#include <stdbool.h>
#include <stdint.h>
#include <math.h>

float utils_map_angle(float angle, float min, float max);
void utils_deadband(float *value, float tres, float max);
float utils_avg_angles_rad_fast(float *angles, float *weights, int angles_num);
float utils_middle_of_3(float a, float b, float c);
int utils_middle_of_3_int(int a, int b, int c);
float utils_fast_sin(float angle);
float utils_fast_cos(float angle);
void utils_fast_sincos(float angle, float *sin, float *cos);
void utils_fast_sincos_call(float angle, float *sin, float *cos);
float utils_fast_atan2_call(float y, float x);
void utils_norm_angle_rad_call(float *angle);
float utils_angle_difference_rad_call(float angle1, float angle2);
bool utils_saturate_vector_2d_call(float *x, float *y, float max);
void utils_byte_to_binary(int x, char *b);
float utils_throttle_curve(float val, float curve_acc, float curve_brake, int mode);
uint32_t utils_crc32c(uint8_t *data, uint32_t len);
void utils_fft32_bin0(float *real_in, float *real, float *imag);
void utils_fft32_bin1(float *real_in, float *real, float *imag);
void utils_fft32_bin2(float *real_in, float *real, float *imag);
void utils_fft16_bin0(float *real_in, float *real, float *imag);
void utils_fft16_bin1(float *real_in, float *real, float *imag);
void utils_fft16_bin2(float *real_in, float *real, float *imag);
void utils_fft8_bin0(float *real_in, float *real, float *imag);
void utils_fft8_bin1(float *real_in, float *real, float *imag);
void utils_fft8_bin2(float *real_in, float *real, float *imag);
float utils_batt_liion_norm_v_to_capacity(float norm_v);
uint16_t utils_median_filter_uint16_run(uint16_t *buffer,
		unsigned int *buffer_index, unsigned int filter_len, uint16_t sample);
void utils_rotate_vector3(float *input, float *rotation, float *output, bool reverse);

// Return the sign of the argument. -1.0 if negative, 1.0 if zero or positive.
#define SIGN(x)				(((x) < 0.0) ? -1.0 : 1.0)

// Branch prediction hints for conditions that are almost always true/false
#define UTILS_LIKELY(x)		__builtin_expect(!!(x), 1)
#define UTILS_UNLIKELY(x)	__builtin_expect(!!(x), 0)

// Squared
#define SQ(x)				((x) * (x))

// Two-norm of 2D vector
//#define NORM2(x,y)		(sqrt(SQ(x) + SQ(y)))
#define NORM2_f(x,y)		(sqrtf(SQ(x) + SQ(y)))

// nan and infinity check for floats
#define UTILS_IS_INF(x)		((x) == (1.0 / 0.0) || (x) == (-1.0 / 0.0))
#define UTILS_IS_NAN(x)		((x) != (x))
#define UTILS_NAN_ZERO(x)	(x = UTILS_IS_NAN(x) ? 0.0 : x)

// Handy conversions for radians/degrees and RPM/radians-per-second
#define DEG2RAD_f(deg) ((deg) * (float)(M_PI / 180.0))
#define RAD2DEG_f(rad) ((rad) * (float)(180.0 / M_PI))
#define RPM2RADPS_f(rpm) ((rpm) * (float)((2.0 * M_PI) / 60.0))
#define RADPS2RPM_f(rad_per_sec) ((rad_per_sec) * (float)(60.0 / (2.0 * M_PI)))

#ifndef MIN
#define MIN(a,b) (((a)<(b))?(a):(b))
#endif
#ifndef MAX
#define MAX(a,b) (((a)>(b))?(a):(b))
#endif

// For double precision literals
#define D(x) 				((double)x##L)

// Constants
#define ONE_BY_SQRT3			(0.57735026919)
#define TWO_BY_SQRT3			(2.0f * 0.57735026919)
#define SQRT3_BY_2				(0.86602540378)
#define COS_30_DEG				(0.86602540378)
#define SIN_30_DEG				(0.5)
#define COS_MINUS_30_DEG		(0.86602540378)
#define SIN_MINUS_30_DEG		(-0.5)
#define ONE_BY_SQRT2			(0.7071067811865475)

// Tables
extern const float utils_tab_sin_32_1[];
extern const float utils_tab_sin_32_2[];
extern const float utils_tab_cos_32_1[];
extern const float utils_tab_cos_32_2[];

// Inline functions
static inline void utils_step_towards(float *value, float goal, float step) {
    if (*value < goal) {
        if ((*value + step) < goal) {
            *value += step;
        } else {
            *value = goal;
        }
    } else if (*value > goal) {
        if ((*value - step) > goal) {
            *value -= step;
        } else {
            *value = goal;
        }
    }
}

static inline float utils_min_abs(float va, float vb) {
	return (fabsf(va) < fabsf(vb)) ? va : vb;
}

static inline float utils_max_abs(float va, float vb) {
	return (fabsf(va) > fabsf(vb)) ? va : vb;
}

/**
 * Make sure that 0 <= angle < 360
 *
 * @param angle
 * The angle to normalize.
 */
static inline void utils_norm_angle(float *angle) {
	// This is much faster than fmodf. The angle is almost always in range
	// already, so the loops are marked unlikely to keep them out of the hot path.
	float a = *angle;
	while (UTILS_UNLIKELY(a < 0.0)) { a += 360.0; }
	while (UTILS_UNLIKELY(a >= 360.0)) { a -= 360.0; }
	*angle = a;
}

/**
 * Make sure that -pi <= angle < pi,
 *
 * @param angle
 * The angle to normalize in radians.
 * WARNING: Don't use too large angles.
 */
static inline void utils_norm_angle_rad(float *angle) {
	float a = *angle;

	// Most angles are in range already, which a single comparison shows
	if (UTILS_UNLIKELY(fabsf(a) >= M_PI)) {
		while (a < -M_PI) { a += 2.0 * M_PI; }
		while (a >= M_PI) { a -= 2.0 * M_PI; }
		*angle = a;
	}
}

// utils_truncate_number and its int and uint32 versions compare the number with
// both limits and select the result instead of using else if, as that compiles to
// code without branches. The result is the same, also with min > max. The number
// is always written back.
static inline void utils_truncate_number(float *number, float min, float max) {
	float n = *number;
	float res = n;
	if (n < min) {
		res = min;
	}
	if (n > max) {
		res = max;
	}
	*number = res;
}

static inline void utils_truncate_number_int(int *number, int min, int max) {
	int n = *number;
	int res = n;
	if (n < min) {
		res = min;
	}
	if (n > max) {
		res = max;
	}
	*number = res;
}

static inline void utils_truncate_number_uint32(uint32_t *number, uint32_t min, uint32_t max) {
	uint32_t n = *number;
	uint32_t res = n;
	if (n < min) {
		res = min;
	}
	if (n > max) {
		res = max;
	}
	*number = res;
}

// The number is usually within the limit, which one comparison shows
static inline void utils_truncate_number_abs(float *number, float max) {
	float n = *number;
	if (UTILS_UNLIKELY(fabsf(n) > max)) {
		n = n > max ? max : -max;
	}
	*number = n;
}

static inline float utils_map(float x, float in_min, float in_max, float out_min, float out_max) {
	return (x - in_min) * (out_max - out_min) / (in_max - in_min) + out_min;
}

static inline int utils_map_int(int x, int in_min, int in_max, int out_min, int out_max) {
	return (x - in_min) * (out_max - out_min) / (in_max - in_min) + out_min;
}

/**
 * Truncate the magnitude of a vector.
 *
 * @param x
 * The first component.
 *
 * @param y
 * The second component.
 *
 * @param max
 * The maximum magnitude.
 *
 * @return
 * True if saturation happened, false otherwise
 */
static inline bool utils_saturate_vector_2d(float *x, float *y, float max) {
	// Compare squared magnitudes so that the square root is only needed when saturating
	float mag_sq = SQ(*x) + SQ(*y);
	max = fabsf(max);

	if (mag_sq > SQ(max)) {
		if (mag_sq < 1e-20f) {
			mag_sq = 1e-20f;
		}
		const float f = max / sqrtf(mag_sq);
		*x *= f;
		*y *= f;
		return true;
	}

	return false;
}

/**
 * Get the difference between two angles. Will always be between -180 and +180 degrees.
 * @param angle1
 * The first angle
 * @param angle2
 * The second angle
 * @return
 * The difference between the angles
 */
static inline float utils_angle_difference(float angle1, float angle2) {
	float difference = angle1 - angle2;
	while (difference < -180.0) difference += 2.0 * 180.0;
	while (difference > 180.0) difference -= 2.0 * 180.0;
	return difference;
}

/**
 * Get the difference between two angles. Will always be between -pi and +pi radians.
 * @param angle1
 * The first angle in radians
 * @param angle2
 * The second angle in radians
 * @return
 * The difference between the angles in radians
 */
static inline float utils_angle_difference_rad(float angle1, float angle2) {
	float difference = angle1 - angle2;
	while (UTILS_UNLIKELY(difference < -M_PI)) { difference += 2.0 * M_PI; }
	while (UTILS_UNLIKELY(difference > M_PI)) { difference -= 2.0 * M_PI; }
	return difference;
}

/**
 * Interpolate two angles in radians and normalize the result to
 * -pi to pi.
 *
 * @param a1
 * The first angle
 *
 * @param a2
 * The second angle
 *
 * @param weight_a1
 * The weight of the first angle. If this is 1.0 the result will
 * be a1 and if it is 0.0 the result will be a2.
 *
 */
static inline float utils_interpolate_angles_rad(float a1, float a2, float weight_a1) {
	while ((a1 - a2) > M_PI) a2 += 2.0 * M_PI;
	while ((a2 - a1) > M_PI) a1 += 2.0 * M_PI;

	float res = a1 * weight_a1 + a2 * (1.0 - weight_a1);
	utils_norm_angle_rad(&res);
	return res;
}

/**
 * Fast atan2
 *
 * Self-normalizing ratio with a degree-5 odd Remez minimax polynomial on
 * [-1, 1] (max error 6.09e-4 rad / 0.035 deg).
 *
 * See http://www.dspguru.com/dsp/tricks/fixed-point-atan2-with-self-normalization
 *
 * @param y
 * y
 *
 * @param x
 * x
 *
 * @return
 * The angle in radians
 */
static inline float utils_fast_atan2(float y, float x) {
	const float abs_y = fabsf(y) + 1e-20; // kludge to prevent 0/0 condition

	// r = (x - |y|) / (x + |y|) for x >= 0 and (x + |y|) / (|y| - x) for x < 0. Both
	// denominators equal |x| + |y|, so a single division covers both half planes.
	const float r = ((x >= 0.0) ? (x - abs_y) : (x + abs_y)) / (fabsf(x) + abs_y);
	const float offset = (x >= 0.0) ? (M_PI / 4.0) : (3.0 * M_PI / 4.0);
	const float s = SQ(r);
	float angle = offset - r * (0.99535620f + s * (-0.28868273f + 0.07933290f * s));

	UTILS_NAN_ZERO(angle);

	return (y < 0.0) ? -angle : angle;
}

/**
 * Fast acos, with a maximum error of 7e-5 rad. Polynomial from Abramowitz and Stegun 4.4.45.
 *
 * @param x
 * Value in the range -1 to 1.
 *
 * @return
 * The angle in radians, 0 to PI.
 */
static inline float utils_fast_acos(float x) {
	const float a = fabsf(x);
	const float res = sqrtf(1.0 - a) * (1.5707288 + a * (-0.2121144 + a * (0.0742610 - 0.0187293 * a)));
	return (x < 0.0) ? M_PI - res : res;
}

/**
 * Parabolic approximation of sin(angle) for -PI <= angle <= PI:
 *
 *   sin(a) ~= 4/PI * a - 4/PI^2 * a * |a|
 */
static inline float utils_fast_sin_parabola(float angle) {
	return angle * (1.27323954 - 0.405284735 * fabsf(angle));
}

// The caller has already wrapped the angle to [-pi, pi].
static inline void utils_fast_sincos_normalized(float angle, float *sin, float *cos) {
	// The extra precision step s + 0.225 * (s * |s| - s) is written as s * (0.775 + 0.225 * |s|)
	float s = utils_fast_sin_parabola(angle);
	s *= 0.775 + 0.225 * fabsf(s);

	// compute cosine: sin(PI/2 - |x|) = cos(x). That angle is in range without wrapping.
	float c = utils_fast_sin_parabola(0.5 * M_PI - fabsf(angle));
	c *= 0.775 + 0.225 * fabsf(c);

	*sin = s;
	*cos = c;
}

/**
 * Fast sine and cosine implementation.
 *
 * See http://lab.polygonal.de/?p=205
 *
 * @param angle
 * The angle in radians
 * WARNING: Don't use too large angles.
 *
 * @param sin
 * A pointer to store the sine value.
 *
 * @param cos
 * A pointer to store the cosine value.
 */
static inline void utils_fast_sincos_better(float angle, float *sin, float *cos) {
	//always wrap input angle to -PI..PI
	while (UTILS_UNLIKELY(angle < -M_PI)) { angle += 2.0 * M_PI; }
	while (UTILS_UNLIKELY(angle > M_PI)) { angle -= 2.0 * M_PI; }

	utils_fast_sincos_normalized(angle, sin, cos);
}

#endif  /* UTILS_MATH_H_ */
