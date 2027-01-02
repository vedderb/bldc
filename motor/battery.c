// SPDX-License-Identifier: GPL-3.0-or-later
// Charge of the battery from its voltage and current. All that has to be known of it is the chemistry and the number of
// cells in series.
//
// The voltage at rest tells the charge, but not under load, and which voltage goes with which charge is not the same for
// every cell. The current tells how much charge was taken, but not how much there was. So the range of the voltage at
// rest is cut into bands, and the charge that the battery holds in each band is learned: it is the charge that is taken
// while the voltage at rest goes through the band. The sum of all is the capacity, so its age is in it too.
//
// The charge that is left is that below the voltage at the start, less what was taken since. It has to be that below the
// voltage at rest now, which is
//
//   v + r (i + slow drop) - o
//
// The slow drop is the current behind a low-pass filter. That part builds up over minutes under load and goes away as
// slowly at rest. Over the resistance r it is about the same for cells of all sizes and ages, while r changes with the
// temperature and the age, and is followed. o is what is wrong with the voltage. It matters for LFP, where a few mV are
// a lot of charge.
//
// What does not fit is shared between the bands, r and o, by how much each counts and how unsure it is. That is a Kalman
// filter without the covariances. The bands and r are logarithms over those of a typical cell. The bands also have a
// part in common, so that those that the battery was not in yet follow the ones that were measured. It starts so unsure
// that a capacity in the settings that is several times too large or small is found.
//
// The bands with how sure each is, r and the charge are kept when the power is off. Of the numbers below only the
// voltages between the bands matter for them, so the rest can change with a firmware update. The charge at the next
// start and after ten minutes at rest is only taken from the voltage when the counted one does not fit, as when the
// battery was charged.
//
// The charge is in parts of the capacity in the settings, and the current in the same per hour.
#include "battery.h"
#include "crc.h"
#include "utils_math.h"
#include <math.h>
#include <string.h>
#include <stddef.h>

#define BANDS			BATTERY_BANDS
#define N				BATTERY_STATES
enum {W, ALL = W + BANDS, R, O};

#define T_SLOW			70.0f		// Time constant of the slow drop, s
#define SIGMA_W			0.46f		// One sigma of a band before it is measured,
#define SIGMA_ALL		0.7f		// of what they have in common
#define SIGMA_R			1.8f		// and of the resistance, as logarithm
#define WALK_R			0.005f		// Change of the resistance per sqrt(s)
#define KEPT_W			0.055f		// One sigma that a restart adds to a band
#define RANGE_O			0.0022f		// Part of the capacity over which o changes
#define RANGE_LOSS		0.2f		// and over which the loss in the resistance is averaged
#define MAX_STEP		0.13f		// Largest change at once
#define MAX_X			6.0f		// Range of the logarithms
#define FITS			0.008f		// Difference to the voltage at rest up to which the counted charge fits, V
#define DROP_REST		0.003f		// Voltage drop below which the battery is at rest, V
#define REST			300.0f		// Time at rest after which nothing is learned, s
#define REST_CHECK		600.0f		// after which the charge is checked,
#define REST_NEXT		60.0f		// and checked again
#define CHARGER			1.0f		// Voltage from the current of a charger over the resistance
#define STEP			0.025f		// Resolution of what is kept, as logarithm
#define STEP_SIGMA		0.01f		// and of its sigma
#define UNIT_W			0.07f		// Part of the capacity and resistance that are kept as 0
#define UNIT_R			0.07f
#define LEARN_MIN		0.02f		// Charge that is taken before a new battery replaces the one that is kept
#define FULL_FALL		0.25f		// Part that it falls when the battery was charged to less

typedef struct {
	float v[BANDS + 1];		// Volt per cell between the bands
	uint8_t w[BANDS];		// Percent of the capacity in each
	float full;				// Voltage at rest that is shown as full, until the battery was seen with more
	float r;				// Resistance, V per cell when the battery is emptied in one hour
	float slow;				// Size of the slow drop over that of the resistance
	float noise;			// Error of a measurement of one second, V. The errors of the seconds after each other are the
							// same, so each counts for little.
	float sigma_o;			// One sigma of o, V
} chemistry_t;

static const chemistry_t chemistry[] = {
	[BATTERY_TYPE_LIION_3_0__4_2] = {
		{3.0f, 3.3f, 3.5f, 3.6f, 3.7f, 3.8f, 3.95f, 4.1f, 4.2f},
		{4, 8, 10, 16, 17, 19, 18, 8}, 4.1f, 0.036f, 1.05f, 0.42f, 0.007f},
	[BATTERY_TYPE_LIIRON_2_6__3_6] = {
		{3.0f, 3.2f, 3.25f, 3.28f, 3.3f, 3.315f, 3.335f, 3.352f, 3.42f},
		{6, 10, 10, 11, 25, 15, 18, 5}, 3.4f, 0.17f, 1.6f, 0.1f, 0.038f},
	[BATTERY_TYPE_LEAD_ACID] = {
		{1.75f, 1.885f, 1.93f, 1.958f, 1.983f, 2.01f, 2.033f, 2.07f, 2.12f},
		{10, 10, 10, 10, 10, 10, 20, 20}, 2.11f, 0.05f, 1.4f, 0.2f, 0.02f},
};

// The battery as far as it is known
typedef struct {
	const chemistry_t *c;
	float w[BANDS];
	float capacity;
	float r;
} model_t;

static float limit(float x, float min, float max) {
	return fminf(fmaxf(x, min), max);
}

static model_t model(const battery_t *b) {
	model_t m;
	m.c = &chemistry[(unsigned int)b->type <= BATTERY_TYPE_LEAD_ACID ? b->type : BATTERY_TYPE_LIION_3_0__4_2];
	m.capacity = 0.0f;
	for (int j = 0; j < BANDS; j++) {
		m.w[j] = 0.01f * (float)m.c->w[j] * expf(b->x[W + j] + b->x[ALL]);
		m.capacity += m.w[j];
	}
	m.r = m.c->r * expf(b->x[R]);
	return m;
}

// The charge below the voltage v at rest, in is how much of it is in each band and slope its derivative
static float below(const model_t *m, float v, float *in, float *slope) {
	const float *u = m->c->v;
	float res = 0.0f;
	for (int j = 0; j < BANDS; j++) {
		const float s = m->w[j] / (u[j + 1] - u[j]), part = (v - u[j]) * s;
		in[j] = limit(part, 0.0f, m->w[j]);
		res += in[j];
		if (j == 0 || part > 0.0f) {
			*slope = s;
		}
	}
	return res;
}

// The energy of the charge below q, over the capacity in the settings and per cell
static float energy(const model_t *m, float q) {
	const float *u = m->c->v;
	float res = 0.0f;
	for (int j = 0; j < BANDS && q > 0.0f; j++) {
		const float part = fminf(q, m->w[j]);
		res += part * (u[j] + 0.5f * (u[j + 1] - u[j]) * part / m->w[j]);
		q -= part;
	}
	return res;
}

// The voltage at rest with the charge q
static float voltage(const model_t *m, float q) {
	const float *u = m->c->v;
	int j = 0;
	while (j < BANDS - 1 && q > m->w[j]) {
		q -= m->w[j++];
	}
	return u[j] + (u[j + 1] - u[j]) * limit(q / m->w[j], 0.0f, 1.0f);
}

// The charge that is left, in is that at the start in each band
static float left(const battery_t *b, const model_t *m, float *in) {
	float slope;
	return below(m, b->start, in, &slope) - b->taken;
}

static uint16_t check(const battery_t *b, const backup_battery_t *kept) {
	// Zeros never fit, because the type is below three
	const int settings = b->type + 4 * b->cells + 1000 * (int)(b->ah * 10.0f);
	return crc16((uint8_t*)kept, offsetof(backup_battery_t, check)) ^ (uint16_t)~settings;
}

/**
 * Start with a battery.
 *
 * @param cells
 * Cells in series, at least one.
 *
 * @param ah
 * The capacity as far as it is known, above zero.
 *
 * @param v
 * The input voltage without load.
 *
 * @param kept
 * What was kept the last time. It is only used if it belongs to these settings.
 */
void battery_init(battery_t *b, BATTERY_TYPE type, int cells, float ah, float v, const backup_battery_t *kept) {
	memset(b, 0, sizeof(*b));
	b->type = type;
	b->cells = cells;
	b->ah = ah;
	b->start = v / (float)cells;
	b->rest = REST; // The voltage settles after charging, which would be taken for a small battery

	const bool known = b->learned = kept->check == check(b, kept);
	const chemistry_t *c = model(b).c;
	for (int j = 0; j <= ALL; j++) {
		b->p[j] = SQ(j == ALL ? SIGMA_ALL : SIGMA_W);
		if (known) {
			b->x[j == ALL ? R : j] = kept->x[j] * STEP + logf(j == ALL ? UNIT_R / c->r : UNIT_W / (0.01f * (float)c->w[j]));
			b->p[j] = SQ(kept->sigma[j] * STEP_SIGMA) + (j == ALL ? 0.0f : SQ(KEPT_W));
		}
	}
	b->p[R] = SQ(SIGMA_R);

	const model_t m = model(b);
	b->loss = m.r;
	b->full = m.c->full;
	if (known) {
		b->full = fmaxf(kept->full * 0.001f, m.c->full);
		const float v_kept = voltage(&m, kept->q * (1.0f / 65535.0f) * m.capacity);
		if (fabsf(b->start - v_kept) < FITS) {
			b->start = v_kept;
		} else if (b->start > fmaxf(v_kept, m.c->full) && b->start < b->full) {
			// Charged, but not as far as before
			b->full += FULL_FALL * (b->start - b->full);
		}
	}
}

/**
 * Run the filter, about once per second.
 *
 * @param v
 * Average of the input voltage since the last call.
 *
 * @param current
 * Average of the current out of the battery since the last call.
 *
 * @param v_empty
 * Input voltage at rest that is shown as empty.
 *
 * @param dt
 * Time since the last call.
 */
void battery_update(battery_t *b, float v, float current, float v_empty, float dt) {
	const float i = current / b->ah, dq = i * dt * (1.0f / 3600.0f);
	const model_t m = model(b);
	float *x = b->x, *p = b->p, in[BANDS], h[N], slope;

	v /= (float)b->cells;
	b->taken += dq;
	b->learned = b->learned || fabsf(b->taken) > LEARN_MIN;
	b->slow += (i - b->slow) * dt / (T_SLOW + dt);

	const float drop = m.r * (i + m.c->slow * b->slow);
	b->loss += (fabsf(drop) - b->loss) * fminf(fabsf(dq) / (RANGE_LOSS * m.capacity), 1.0f);

	const float change = fminf(fabsf(dq) / (RANGE_O * m.capacity), 1.0f);
	x[O] -= x[O] * change;
	p[O] += (SQ(m.c->sigma_o) - p[O]) * change;
	p[R] += SQ(WALK_R) * dt;

	// After some time without current nothing more is learned. The voltage only changes when the battery is charged then,
	// or from what is not measured.
	b->rest = m.r * fabsf(i) < DROP_REST ? b->rest + dt : 0.0f;
	float q = left(b, &m, in);
	if (b->rest < REST) {
		const float e = below(&m, v + drop - x[O], h, &slope) - q;
		h[ALL] = 0.0f;
		for (int j = 0; j < BANDS; j++) {
			h[j] = in[j] - h[j];
			h[ALL] += h[j];
		}
		h[R] = -slope * drop;
		h[O] = slope;

		float s = SQ(slope * m.c->noise) / dt;
		for (int j = 0; j < N; j++) {
			s += p[j] * SQ(h[j]);
		}
		for (int j = 0; j < N; j++) {
			const float k = p[j] * h[j] / s;
			x[j] = limit(x[j] + limit(k * e, -MAX_STEP, MAX_STEP), -MAX_X, MAX_X);
			p[j] *= fmaxf(1.0f - k * h[j], 0.0f);
		}
	} else if (b->rest > REST_CHECK) {
		b->rest = REST_CHECK - REST_NEXT;
		v -= x[O];
		const float off = v - voltage(&m, q), charger = off > 0.0f ? CHARGER * m.r : 0.0f;
		if (fabsf(off) > FITS + charger) {
			b->start = v - charger;
			b->taken = 0.0f;
		}
	}

	// Most batteries have something left when the controller stops them
	v_empty = limit(v_empty / (float)b->cells, m.c->v[0], m.c->v[BANDS / 2]);
	b->full = limit(b->start, b->full, m.c->v[BANDS]);
	const float q_empty = below(&m, v_empty, in, &slope), empty = energy(&m, q_empty);
	const float full = energy(&m, below(&m, b->full, in, &slope));
	const float q_left = left(b, &m, in), e_left = fmaxf(energy(&m, q_left) - empty, 0.0f);
	b->level = fminf(e_left / (full - empty), 1.0f);
	// Less what the resistance will take, when the battery is used as before
	b->wh_left = fmaxf(e_left - b->loss * fmaxf(q_left - q_empty, 0.0f), 0.0f) * b->ah * (float)b->cells;
}

/**
 * Store what the next start needs. With new settings that is not before some charge was taken, because a firmware update
 * can leave the default settings for some time, and the battery would be lost then.
 */
void battery_keep(const battery_t *b, backup_battery_t *kept) {
	if (!b->learned) {
		return;
	}

	const model_t m = model(b);
	float in[BANDS];
	backup_battery_t k;
	for (int j = 0; j <= ALL; j++) {
		const float x = logf(j == ALL ? m.r / UNIT_R : m.w[j] / UNIT_W);
		k.x[j] = (int8_t)roundf(limit(x * (1.0f / STEP), -127.0f, 127.0f));
		k.sigma[j] = (uint8_t)roundf(sqrtf(b->p[j]) * (1.0f / STEP_SIGMA));
	}
	k.q = (uint16_t)(limit(left(b, &m, in) / m.capacity, 0.0f, 1.0f) * 65535.0f);
	k.full = (uint16_t)roundf(b->full * 1e3f);
	k.check = check(b, &k);
	*kept = k;
}
