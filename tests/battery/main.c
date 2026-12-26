// Rides a battery that is not the one in the settings, and compares the level with its real charge
#include <math.h>
#include <stdio.h>
#include <string.h>

#include "stm32f4xx.h"
#include "battery.h"

#define CELLS		10
#define RIDES		8

typedef struct {
	const char *name;
	BATTERY_TYPE type;
	double empty, full, top;	// Voltage per cell at rest, full is before the battery was seen with more
	const double (*ocv)[2];	// Charge and voltage per cell at rest
	double max_rms;			// Allowed error of the level in the last rides
	double max_part;		// and when it is only charged in part
} cell_t;

static const double liion[][2] = {{0, 2.9}, {0.05, 3.3}, {0.12, 3.46}, {0.25, 3.56}, {0.4, 3.64}, {0.55, 3.76}, {0.7, 3.92},
		{0.85, 4.06}, {1, 4.19}, {2, 5}};
static const double lfp[][2] = {{0, 2.7}, {0.05, 3.15}, {0.12, 3.22}, {0.25, 3.265}, {0.4, 3.293}, {0.6, 3.3}, {0.7, 3.328},
		{0.95, 3.337}, {1, 3.45}, {2, 4}};
static const cell_t cells[] = {
		{"Li-ion", BATTERY_TYPE_LIION_3_0__4_2, 3.2, 4.1, 4.2, liion, 0.03, 0.05},
		{"LFP", BATTERY_TYPE_LIIRON_2_6__3_6, 3.1, 3.4, 3.42, lfp, 0.04, 0.12},
};

uint32_t sim_peripherals[0x30000 / 4]; // See stm32f4xx.h of the simulator

static int failed;

static void check(bool ok, const char *what, double value) {
	printf("  %-46s %7.3f %s\n", what, value, ok ? "" : "FAILED");
	failed += !ok;
}

// The voltage at the charge x with from = 0, or the charge at the voltage x with from = 1
static double curve(const double (*t)[2], int from, double x) {
	int j = 0;
	while (x > t[j + 1][from]) {
		j++;
	}
	return t[j][!from] + (x - t[j][from]) / (t[j + 1][from] - t[j][from]) * (t[j + 1][!from] - t[j][!from]);
}

// The energy between two charges, over that of the capacity at one volt
static double energy(const cell_t *c, double from, double to) {
	double sum = 0.0;
	for (int j = 0; j < 1000; j++) {
		sum += curve(c->ocv, 0, from + (to - from) * (j + 0.5) / 1000.0);
	}
	return sum * (to - from) / 1000.0;
}

// Returns the error of the level in the last rides. The battery has the capacity ah, and set_ah is what is configured.
static double ride(const cell_t *c, double ah, double set_ah, double charge_to, double *capacity) {
	battery_t b;
	backup_battery_t kept;
	memset(&kept, 0, sizeof(kept));

	// Full is the most that the battery was charged to, within what a cell can hold
	const double empty = curve(c->ocv, 1, c->empty);
	const double full = curve(c->ocv, 1, fmin(fmax(curve(c->ocv, 0, charge_to), c->full), c->top)), all = energy(c, empty, full);
	double sum = 0.0;

	int samples = 0;
	for (int k = 0; k < RIDES; k++) {
		double q = charge_to, i1 = 0.0, i2 = 0.0;
		battery_init(&b, c->type, CELLS, set_ah, CELLS * curve(c->ocv, 0, q), &kept);
		for (int s = 0; q > 0.1; s++) {
			// Cruise, burst, regenerative braking and stop
			static const double load[] = {1.0, 1.0, 2.5, 1.2, -0.7, 0.0};
			const double i = 0.8 * ah * load[(s / 20) % 6], r = 0.06 / ah;
			i1 += (i - i1) / 20.0;
			i2 += (i - i2) / 400.0;
			q -= i / ah / 3600.0;
			const double v = curve(c->ocv, 0, q) - r * (i + 0.5 * i1 + 0.9 * i2);
			battery_update(&b, CELLS * v, i, CELLS * c->empty, 1.0);
			if (k >= RIDES - 3) {
				const double off = b.level - (q > empty ? fmin(energy(c, empty, q) / all, 1.0) : 0.0);
				sum += off * off;
				samples++;
			}
		}
		battery_keep(&b, &kept);
	}

	*capacity = 0.0;
	const int percent[2][BATTERY_BANDS] = {{4, 8, 10, 16, 17, 19, 18, 8}, {6, 10, 10, 11, 25, 15, 18, 5}}; // See battery.c
	for (int j = 0; j < BATTERY_BANDS; j++) {
		*capacity += percent[c->type != BATTERY_TYPE_LIION_3_0__4_2][j] * 0.01 * exp(b.x[j] + b.x[BATTERY_BANDS]) * set_ah / ah;
	}
	return sqrt(sum / samples);
}

int main(void) {
	for (int n = 0; n < sizeof(cells) / sizeof(cells[0]); n++) {
		const cell_t *c = &cells[n];
		double cap;
		printf("%s\n", c->name);

		double rms = ride(c, 10.0, 10.0, 1.0, &cap);
		check(rms < c->max_rms, "level error, capacity set right", rms);
		rms = ride(c, 10.0, 20.0, 1.0, &cap);
		check(rms < c->max_rms, "level error, capacity set twice as large", rms);
		check(fabs(cap - 1.0) < 0.1, "learned capacity over the real one", cap);
		rms = ride(c, 10.0, 5.0, 1.0, &cap);
		check(rms < c->max_rms, "level error, capacity set to half", rms);
		check(fabs(cap - 1.0) < 0.1, "learned capacity over the real one", cap);
		rms = ride(c, 10.0, 10.0, 0.7, &cap);
		check(rms < c->max_part, "level error, only charged to 70 %", rms);

		// Kept data is only used with the settings that it belongs to
		battery_t b, b2;
		backup_battery_t kept, none;
		memset(&none, 0, sizeof(none));
		const float v = CELLS * curve(c->ocv, 0, 0.5);
		battery_init(&b, c->type, CELLS, 10.0, v, &none);
		b.x[4] = 0.4;
		b.p[4] = 0.01;
		b.full = c->top;
		b.learned = true;
		battery_keep(&b, &kept);
		battery_init(&b2, c->type, CELLS, 10.0, v, &kept);
		check(fabs(b2.x[4] - 0.4) < 0.02, "kept band", b2.x[4]);
		check(fabs(sqrt(b2.p[4]) - 0.114) < 0.01, "and its sigma, with what a restart adds", sqrt(b2.p[4]));
		check(fabs(b2.full - b.full) < 0.0011, "kept voltage of a full battery, off by", b2.full - b.full);
		// Charged to less than the time before, but more than the first voltage shown as full
		const float less = 0.5 * (c->full + c->top);
		battery_init(&b2, c->type, CELLS, 10.0, CELLS * less, &kept);
		check(b2.full < b.full && b2.full > less, "voltage of a full battery, falls by", b.full - b2.full);

		// The default settings after a firmware update
		backup_battery_t updated = kept;
		battery_init(&b2, BATTERY_TYPE_LIION_3_0__4_2, 3, 6.0, v, &updated);
		for (int s = 0; s < 600; s++) {
			battery_update(&b2, v, 0.05, 9.0, 1.0);
			battery_keep(&b2, &updated);
		}
		check(!memcmp(&updated, &kept, sizeof(kept)), "kept over a firmware update", !memcmp(&updated, &kept, sizeof(kept)));
		// Another battery that is used
		for (int s = 0; s < 600; s++) {
			battery_update(&b2, v, 1.0, 9.0, 1.0);
			battery_keep(&b2, &updated);
		}
		battery_init(&b2, c->type, CELLS, 10.0, v, &updated);
		check(b2.x[4] == 0.0, "replaced by another battery", b2.x[4]);
		// What is kept does not depend on the typical cell: 0.07 of the capacity is 0
		const double part = c->type == BATTERY_TYPE_LIION_3_0__4_2 ? 0.17 : 0.25;
		const double kept_part = 0.07 * exp(0.025 * kept.x[4]);
		check(fabs(kept_part / (part * exp(0.4)) - 1.0) < 0.02, "kept part of the capacity in a band", kept_part);

		// The voltage settles after charging, before there was any load
		battery_init(&b2, c->type, CELLS, 10.0, CELLS * c->top, &none);
		for (int s = 0; s < 1200; s++) {
			battery_update(&b2, CELLS * (c->top - 0.04 * (1.0 - exp(-s / 90.0))), 0.0, CELLS * c->empty, 1.0);
		}
		check(fabs(b2.x[7] + b2.x[BATTERY_BANDS]) < 0.01, "learned while the voltage settles", b2.x[7] + b2.x[BATTERY_BANDS]);
		battery_init(&b2, c->type, CELLS, 12.0, v, &kept);
		check(b2.x[4] == 0.0, "starts new with other settings", b2.x[4]);
		battery_init(&b2, c->type, 18, 13.1, v, &none);
		check(b2.p[0] > 0.1, "sigma of a band when nothing was kept", sqrt(b2.p[0]));
	}

	printf(failed ? "%d FAILED\n" : "All passed\n", failed);
	return failed != 0;
}
