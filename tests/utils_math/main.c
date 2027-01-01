#include <math.h>
#include <stdbool.h>
#include <stdio.h>

#include "utils_math.h"

static bool ok = true;

static void check(const char *name, float result, float expected) {
	if (!(fabsf(result - expected) < 1e-5)) {
		ok = false;
		printf("FAILED %s: %.7g, expected %.7g\n", name, (double)result, (double)expected);
	}
}

static void norm_deg(float angle, float expected) {
	char name[60];
	snprintf(name, sizeof(name), "utils_norm_angle(%.7g)", (double)angle);
	utils_norm_angle(&angle);
	check(name, angle, expected);
}

static void norm_rad(float angle, float expected) {
	char name[60];
	snprintf(name, sizeof(name), "utils_norm_angle_rad(%.7g)", (double)angle);
	utils_norm_angle_rad(&angle);
	check(name, angle, expected);
}

static void saturate(float x, float y, float max, float x_expected, float y_expected, bool saturated) {
	char name[100];
	snprintf(name, sizeof(name), "utils_saturate_vector_2d(%.7g, %.7g, %.7g)", (double)x, (double)y, (double)max);
	bool res = utils_saturate_vector_2d(&x, &y, max);
	check(name, x, x_expected);
	check(name, y, y_expected);
	if (res != saturated) {
		ok = false;
		printf("FAILED %s: returned %d\n", name, res);
	}
}

int main(void) {
	norm_deg(0.0, 0.0);
	norm_deg(10.0, 10.0);
	norm_deg(350.0, 350.0);
	norm_deg(-360.0, 0.0);
	norm_deg(-10.0, 350.0);
	norm_deg(-370.0, 350.0);
	norm_deg(360.0, 0.0);
	norm_deg(370.0, 10.0);
	norm_deg(1079.0, 359.0);

	norm_rad(0.0, 0.0);
	norm_rad(-1.0, -1.0);
	norm_rad(M_PI - 1.0, M_PI - 1.0);
	norm_rad(-M_PI + 1.0, -M_PI + 1.0);
	norm_rad(-M_PI, -M_PI);
	norm_rad(M_PI, -M_PI);
	norm_rad(M_PI - 1e-6, M_PI - 1e-6);
	norm_rad(-M_PI - 1e-6, M_PI - 1e-6);
	norm_rad(-2.0 * M_PI, 0.0);
	norm_rad(-2.0 * M_PI - 1.0, -1.0);
	norm_rad(-3.0 * M_PI - 1.0, M_PI - 1.0);
	norm_rad(2.0 * M_PI, 0.0);
	norm_rad(2.0 * M_PI + 1.0, 1.0);
	norm_rad(3.5 * M_PI, -0.5 * M_PI);

	// The sign of the limit does not matter
	const float signs[] = {1.0, -1.0};
	for (int i = 0;i < 8;i++) {
		float sx = signs[i & 1];
		float sy = signs[(i >> 1) & 1];
		float sm = signs[(i >> 2) & 1];
		saturate(sx * 1.0, sy * 1.0, sm * 10.0, sx * 1.0, sy * 1.0, false);
		saturate(sx * 0.01, sy * 0.01, sm * 0.1, sx * 0.01, sy * 0.01, false);
		saturate(sx * 10.0, sy * 10.0, sm * 10.0, sx * 10.0 * ONE_BY_SQRT2, sy * 10.0 * ONE_BY_SQRT2, true);
		saturate(sx * 0.1, sy * 0.1, sm * 0.1, sx * 0.1 * ONE_BY_SQRT2, sy * 0.1 * ONE_BY_SQRT2, true);
	}
	saturate(3.0, 4.0, 5.0, 3.0, 4.0, false);
	saturate(3.0, 4.0, 0.0, 0.0, 0.0, true);
	saturate(0.0, 0.0, 0.0, 0.0, 0.0, false);

	if (ok) {
		printf("All tests passed\n");
	}

	return ok ? 0 : 1;
}
