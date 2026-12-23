// SPDX-License-Identifier: GPL-3.0-or-later
// Temperature of the winding from its resistance, without a sensor and without a test current.
//
// What goes in, less the copper loss of the detected resistance and the shaft power of the detected flux linkage, is
//
//   y = c (x + o) + v i + j c^2 + wl (L + b (i - 0.3) + b2 (i - 0.3)^2 + w (sp - 0.3))
//
// in parts of the copper loss of the detected resistance at the full current, with the copper loss c = i^2, the shaft
// power wl, the current i and the speed sp. x is the rise of the resistance of the winding. The power is
// sqrt(|v|^2 |i|^2 - q^2) with the reactive power q of the flux model, so the angle is not in it. L, b, b2 and w take up
// what the flux model and the voltages have wrong, so that it does not read as resistance. o is what is wrong at
// standstill, with the temperature that the winding had when the resistance was detected.
//
// v is the voltage that the dead time compensation leaves, over the copper drop at the full current. It is in phase
// with the current, so it reads as a resistance that falls with the current. On a bench it was 70 mV of a drop of
// 1.5 V, which is a third of the resistance at a sixth of the current, and the same as 80 K. The current changes much
// faster than the temperature, and that tells it.
//
// j is the switches. They are warmer than the board reads, by their own loss, and their resistance rises with it: with
// the square of the current, and at once, where the winding takes seconds. It is only a state where the bridge is a
// tenth of the detected resistance or more. Below that it is too small to tell, and it would take from the winding.
//
// Slow and loaded the copper loss is large and the resistance is measured well. At a launch or a stop it is most of the
// power: there the product of voltage and current is taken as it is, and each launch is one reading of the resistance
// (see launch_sample). Fast, the shaft power is tens of times the copper loss and nothing is measured. A thermal model
// carries the winding there, and it is most of the estimate:
//
//   x' = h c (1 + x) - q (x - s)
//   s' = r q (x - s) - g (1 + v sp) (s - a) + fe sp (1 + sp)
//
// The winding heats with the copper loss, and passes the heat on to the iron s. The iron also heats with the iron loss,
// and cools to the air a, more so at speed. The six values belong to the motor and to how it is mounted. With the right
// ones the model alone follows the winding within a few K.
//
// Two parts work on this. The filter of the ride is an extended Kalman filter with the temperatures, the values and the
// terms of the balance as states. It starts every ride as cold as the board and follows the measurements from there.
// When the first of them say that the winding is much warmer than that, it was a warm start, and the filter is opened
// to them. The other part learns the values from all rides. It runs the thermal model from the cold start without the
// measurements, so that wrong values add up to an error that grows through the ride, and fits the balance to it by
// least squares: with how the model changes with each value, with b, b2, w and o, and with an L of its own and a slope
// for every few minutes. At the end of such a segment the L and the slope are eliminated, what is left is added to what
// all segments before have told, and the values take a step. It is kept as the root of the information (the R of a QR
// decomposition, built with rotations), which single precision can hold. A step is bounded, and what it has not used
// stays for the next ones. The filter starts each ride from these values.
// On the first rides it has them as uncertain as they are and corrects them itself. That goes wrong on a long climb,
// where nothing changes but the temperature, so with every learned segment it is allowed less of it, and after some
// it holds them. Only the cooling stays open, as it is not the same on every ride.
//
// The board has the temperature of the air when it starts, but not later, and the air where the vehicle is ridden may
// not be that where it was kept. The board follows the air and warms with the load,
//
//   board' = gb (a + kb c - board)
//
// so its rate of change tells the air. gb and kb are states of the filter too, and kept.
//
// A motor that was hot is still warm when the power was off for some minutes only, and so is the board. Where winding,
// iron, air and board were is kept. A board that starts warmer than the air was has either not cooled down yet, and how
// far it has tells the time that the power was off, or the air is warmer where the vehicle is now. So this start is
// tied to the air: as warm as the model has it after that time if the air is as it was, as cold as the board if that is
// the air, and in between as uncertain. The first rate of change of the board tells the air, and with it the start.
// After a longer time the board says nothing, and the start is a cold one. The first launch reads the winding itself:
// when it fits the cold start better than this one, the cold start is taken.
//
// The result is one standard deviation below the estimate. The winding is most likely hotter, and the current is only
// limited by heat that is certain. The detection starts all of it over.
#include "foc_math.h"
#include "mc_interface.h"
#include "mcpwm_foc.h"
#include "conf_general.h"
#include "utils_math.h"
#include <math.h>
#include <string.h>

// The resistance of a switch at 25 C in ohm. The part of the detected resistance that is the bridge has the temperature
// of the board. Without it the winding reads low, by that part.
#ifndef HW_R_FET
#define HW_R_FET		0.0f
#endif
#ifdef HW_HAS_PHASE_SHUNTS
#define R_BRIDGE		(HW_R_FET + CURRENT_SHUNT_RES)
#else
#define R_BRIDGE		(HW_R_FET + 0.5f * CURRENT_SHUNT_RES)
#endif

// The states of the filter. Those up to LB are in the thermal model of the motor.
enum {X, S, A, LH, LQ, LR, LG, LF, LV, LB, KB, L, B, B2, W, O, L2, O2, V, J, N};
#define THERMAL			LB
_Static_assert(N == FOC_TEMP_STATES, "States of the temperature estimate");
// The covariance of the filter is symmetric. Its upper triangle is kept, row after row.
#define AT(i, j)		((i) * (2 * N - 1 - (i)) / 2 + (j))
#define P(i, j)			f->p[(i) <= (j) ? AT(i, j) : AT(j, i)]
// The root of the information of n values is an upper triangle with the right side as column n. Each row is kept from
// its diagonal on.
#define ROOT(n, j, i)	((j) * (2 * (n) + 1 - (j)) / 2 + (i))
// The values that are learned from all rides: the six of the thermal model, then the terms
#define VALUES			FOC_TEMP_VALUES
#define MODEL			6
#define FIT				FOC_TEMP_FIT
#define NUISANCE		(FIT - VALUES)		// Of a segment: its L and slope
static const uint8_t value[VALUES] = {LH, LQ, LR, LG, LF, LV, B, B2, W, O};
_Static_assert(2 * VALUES <= N && FIT < N, "Work space");

#define ALPHA			0.00393f			// Copper, 1 / K
#define FET_ALPHA		0.005f				// Of the switches, 1 / K
#define PERIOD			0.1f				// s
#define I_REF			0.3f				// Current and speed of L, over the full ones
#define SP_REF			0.3f
#define NOISE_WL		0.003f				// Error of the shaft power with learned values, on the first ride and at a launch,
#define NOISE_WL_FIRST	0.01f
#define NOISE_WL_LOW	0.001f				// of the copper loss and at no load
#define NOISE_C			0.01f
#define NOISE_0			2e-4f
#define NOISE_I			0.16f				// Of the copper loss, per variance of the current in a period
#define NOISE_MAX		0.01f				// Most variance of the current in a period, over the full one squared
#define GATE			4.0f				// A measurement further off than this many sigma is left out
#define LOCAL			0.02f				// L is this much less certain per change of the current or the speed
#define LOW				3.0f				// Most shaft power over copper loss of the measurement at low speed,
#define LOW_SPEED		2000.0f				// and its highest speed, rad/s. The angle is sampled at 1 kHz.
#define LOW_ALIAS		2500.0f
#define TIMING			1.5f				// The voltage follows the current by this much of 1 / f_zv
#define LAUNCH_MOST		20					// Most periods of one launch, and those without a measurement that end it
#define LAUNCH_GAP		5
#define LAUNCH_SLOPE	0.03f				// One sigma of the slope of one launch around that of all
#define LAUNCH_NOISE	(1.5f * ALPHA)		// Error of a launch that its samples do not show
#define LAUNCH_O		0.08f				// One sigma of offset and slope of the launches before there was one,
#define LAUNCH_L		0.03f
#define LAUNCH_O_AGAIN	(1.0f * ALPHA)		// and what they are less certain by after each start
#define LAUNCH_L_AGAIN	0.003f
#define LAUNCH_COLD		3.0f				// A launch this many sigma below a cold start says that the offset is wrong,
#define LAUNCH_WARM		2.0f				// and one this many above it that the start was warm
#define VOLT			0.05f				// One sigma of the voltage error of the inverter before it is known, over the
#define VOLT_AGAIN		0.002f				// copper drop at the full current, and what it is less certain by after each start
#define JUNCTION		0.2f				// One sigma of the rise of the resistance of the switches by their own loss at the full
#define JUNCTION_AGAIN	0.01f				// current, over their part of the detected one, and what it is less certain by after
#define JUNCTION_MIN	0.1f				// each start. Only where they are this part of it.
#define COLD			(4.0f * ALPHA)		// Winding to board at a start, one sigma
#define WARM			(20.0f * ALPHA)		// A warm start is taken to be this much above the board,
#define WARM_ODDS		8.0f				// is seen when it is this much more likely (logarithm),
#define WARM_END		(4.0f * ALPHA)		// before the copper loss has heated the winding by this much,
#define WARM_START		(25.0f * ALPHA)		// and has this sigma of winding to board
#define WARM_DIFF		(5.0f * ALPHA)		// and of winding to iron
#define AIR				(10.0f * ALPHA)		// Air to the board at the start, one sigma
#define AIR_ABOVE		(3.0f * ALPHA)		// Most that the air is above the board
#define BOARD_T			5.0f				// Time over which the board is compared, s
#define BOARD_NOISE		(0.01f * ALPHA)		// Error of its rate of change, and more with the copper loss, 1 / s
#define BOARD_NOISE_C	(0.05f * ALPHA)
#define BOARD_AGAIN		0.05f				// gb and kb are this much less certain after each start
#define SHOWN			(25.0f * ALPHA)		// Most that the result shows before there is a measurement
#define DRIVE			0.15f				// Least q current of a measurement, and most d current, over the full one
#define STEADY			0.05f				// Most change of the q current between two, over the full one
#define SPEED			50.0f				// Least speed of a measurement, rad/s
#define RANGE			3.0f				// Most that the logarithm of a learned value is off its first value
// Learning
#define SEGMENT			90.0f				// Time that one L and slope are fitted to, s
#define SEGMENT_MIN		45.0f				// A segment ends at a stop when it is this long,
#define SEGMENT_STOP	5.0f				// and the motor has been off for this long
#define SEGMENT_ROWS	50					// Least measurements of a segment
#define SEGMENT_L		0.06f				// One sigma of the L of a segment, and of its change over half of it
#define SEGMENT_SLOPE	0.03f
#define RATIO			20.0f				// Most shaft power over copper loss of a measurement that is learned from
#define REPEAT			2.0f				// One in this many measurements counts, as their errors last
#define STEP			0.5f				// Most change of the logarithm of a value in one step
#define DAMP			0.1f				// Levenberg damping of a step
#define AGAIN			(1.5f * ALPHA)		// Start again: the board is at least this much above the air of the last ride,
#define AGAIN_LOW		0.5f				// the power was off for at least this much of the time that its cooling tells
#define AGAIN_HIGH		3.0f				// and at most this much, as board and motor cool slower when the vehicle stands,
#define AGAIN_AIR		0.5f				// this much of it counts as not cooled down before the board tells,
#define AGAIN_LEARN		(6.0f * ALPHA)		// and the ride is learned from when the winding is known this well
#define MATURE			27.0f				// Segments after which the filter of the ride keeps the learned thermal values as they are

// Before they are learned: values (logarithms up to LB) and one sigma. 30 K for the board at full copper loss.
static const float first[N] = {[LH] = -5.2983f, [LQ] = -3.6889f, [LR] = -1.3863f, [LG] = -5.8091f, [LF] = -8.5172f,
		[LV] = -0.3567f, [LB] = -5.2983f, [KB] = 30.0f * ALPHA};
static const float sigma[N] = {[LH] = 0.7f, [LQ] = 0.5f, [LR] = 0.6f, [LG] = 0.6f, [LF] = 0.8f, [LV] = 1.0f, [LB] = 1.0f,
		[KB] = 30.0f * ALPHA, [L] = 0.06f, [B] = 0.08f, [B2] = 0.05f, [W] = 0.04f, [O] = 0.08f, [L2] = LAUNCH_L, [O2] = LAUNCH_O,
		[V] = VOLT};
// Growth of the variances per second, and that of x at full current over that at rest
static const float walk[N] = {[X] = 1e-7f, [S] = 1e-7f, [A] = 2.6e-8f, [LH] = 1e-9f, [LQ] = 1e-9f, [LR] = 1e-9f, [LG] = 1e-9f,
		[LF] = 1e-9f, [LV] = 1e-9f, [L] = 2.4e-6f, [B] = 1e-9f, [B2] = 1e-9f, [W] = 1e-9f, [L2] = 1e-9f, [O2] = 1e-9f, [V] = 1e-9f};
#define HEATED			10.0f
// One sigma of what is not the same on every ride: the cooling
static const float ride[VALUES] = {[3] = 0.5f, [5] = 0.5f};

static volatile backup_temp_t *backup(const motor_all_state_t *motor) {
	return &g_backup.temp_est[motor != (const motor_all_state_t*)mcpwm_foc_get_motor_state(false)];
}

// Takes a row of n values and a right side into the root of the information r. The row is used up.
static void rotate(float *r, int n, float *row) {
	for (int j = 0; j < n; r += n + 1 - j, j++) {
		const float d = sqrtf(SQ(r[0]) + SQ(row[j]));
		if (d <= 0.0f) {
			continue;
		}
		const float c = r[0] / d, s = row[j] / d;
		for (int i = j; i <= n; i++) {
			const float a = r[i - j];
			r[i - j] = c * a + s * row[i];
			row[i] = c * row[i] - s * a;
		}
	}
}

// Older detections without a sensor stored 0, which says nothing about the temperature then
static float base_temp(const mc_configuration *conf) {
	return conf->foc_temp_comp_base_temp != 0.0f ? conf->foc_temp_comp_base_temp : MCCONF_FOC_TEMP_COMP_BASE_TEMP;
}

static void segment_start(foc_temp_t *f) {
	memset(f->seg, 0, sizeof(f->seg));
	f->seg[ROOT(FIT, 0, 0)] = sqrtf(REPEAT) / SEGMENT_L;
	f->seg[ROOT(FIT, 1, 1)] = sqrtf(REPEAT) / SEGMENT_SLOPE;
	f->seg_t = 0.0f;
	f->seg_n = 0;
}

// Winding and iron after the time t with the motor off in the air a, from where they were last. In implicit steps, which
// any values allow.
static void cool(const foc_temp_t *f, const volatile backup_temp_t *k, float a, float t, float *to) {
	const float q = expf(f->m[1]), r = expf(f->m[2]), g = expf(f->m[3]);
	const int n = (int)fminf(t * 0.2f, 2000.0f) + 1;
	const float dt = t / n, a11 = 1.0f + dt * q, a12 = -dt * q, a21 = -dt * r * q, a22 = 1.0f + dt * (r * q + g);
	const float det = a11 * a22 - a12 * a21;
	float x = k->last[0], s = k->last[1];
	for (int j = 0; j < n; j++) {
		const float b = s + dt * g * a, x1 = (a22 * x - a12 * b) / det;
		s = (a11 * b - a21 * x) / det;
		x = x1;
	}
	to[0] = x;
	to[1] = s;
}

// A start with the board warmer than the air of the last ride, and colder than it was then
static void again(foc_temp_t *f, const volatile backup_temp_t *k, float board) {
	const float was = k->last[2], e0 = k->last[3] - was, e1 = board - was;
	if (e1 <= AGAIN || e0 <= e1) {
		return;
	}
	const float t = logf(e0 / e1) / expf(f->x[LB]);
	float high[2], low[2], mid[2];
	cool(f, k, was, t * AGAIN_LOW, high);
	cool(f, k, was, t * AGAIN_HIGH, low);
	cool(f, k, was, t * sqrtf(AGAIN_LOW * AGAIN_HIGH), mid);
	// Winding and iron per air below the board, and what the time leaves open
	const float kx = (mid[0] - board) / e1, ks = (mid[1] - board) / e1, va = SQ(0.5f * e1);
	const float dx = 0.5f * (high[0] - low[0]), ds = 0.5f * (high[1] - low[1]);
	f->x[A] = board - AGAIN_AIR * e1;
	f->x[X] = f->model_x = board + kx * AGAIN_AIR * e1;
	f->x[S] = f->model_s = board + ks * AGAIN_AIR * e1;
	P(A, A) = va;
	P(X, A) = -kx * va;
	P(S, A) = -ks * va;
	P(X, X) = SQ(kx) * va + SQ(dx) + SQ(COLD);
	P(S, S) = SQ(ks) * va + SQ(ds) + SQ(COLD);
	P(X, S) = kx * ks * va + dx * ds + SQ(COLD);
	f->learn = P(X, X) <= SQ(AGAIN_LEARN);
	f->cold = board;
	f->cold_open = true;
}

// The part of the detected resistance that is the bridge
static float bridge_part(const mc_configuration *conf) {
	return HW_R_FET > 0.0f ? fminf(R_BRIDGE / conf->foc_motor_r, 0.5f) : 0.0f;
}

static void start(foc_temp_t *f, const motor_all_state_t *motor, float air) {
	const mc_configuration *conf = motor->m_conf;
	const volatile backup_temp_t *k = backup(motor);
	const bool keep = g_backup.temp_est_init_flag == BACKUP_VAR_INIT_CODE && k->i_full > 0.0f &&
			k->r == conf->foc_motor_r && k->flux == conf->foc_motor_flux_linkage;

	memset(f, 0, sizeof(*f));
	f->init = true;
	f->r = conf->foc_motor_r;
	f->flux = conf->foc_motor_flux_linkage;
	f->i_full = keep ? k->i_full : conf->l_current_max;
	// The speed where the back-EMF is the supply voltage, for the speed in parts of it
	f->speed_full = keep ? k->speed_full : motor->m_motor_state.v_bus * (float)ONE_BY_SQRT3 / fmaxf(f->flux, 1e-9f);
	for (int j = 0; j < N; j++) {
		f->x[j] = first[j];
		P(j, j) = SQ(sigma[j]);
	}
	// The switches are warmer than the board reads, by their own loss. Where they are a good part of the resistance
	// that is a rise with the square of the current, which is there at once
	const float bridge = bridge_part(conf), junction = bridge >= JUNCTION_MIN ? bridge : 0.0f;
	P(J, J) = SQ(JUNCTION * junction);
	// What the rides before have told
	for (int j = 0; j < VALUES; j++) {
		f->m[j] = keep ? k->m[j] : first[value[j]];
		f->info[ROOT(VALUES, j, j)] = 1.0f / sigma[value[j]];
	}
	if (keep) {
		memcpy(f->info, (const void*)k->info, sizeof(f->info));
	}
	if (keep) {
		f->x[LB] = k->board[0];
		f->x[KB] = k->board[1];
		P(LB, LB) = k->board[2] + SQ(BOARD_AGAIN);
		P(KB, KB) = k->board[3] + SQ(BOARD_AGAIN * k->board[1]);
		f->x[O2] = k->launch[0];
		f->x[L2] = k->launch[1];
		P(O2, O2) = k->launch[2] + SQ(LAUNCH_O_AGAIN);
		P(L2, L2) = k->launch[3] + SQ(LAUNCH_L_AGAIN);
		P(O2, L2) = k->launch[4];
		f->x[V] = k->launch[5];
		P(V, V) = k->launch[6] + SQ(VOLT_AGAIN);
		f->x[J] = junction > 0.0f ? k->launch[7] : 0.0f;
		P(J, J) = junction > 0.0f ? k->launch[8] + SQ(JUNCTION_AGAIN * junction) : 0.0f;
		f->launch_known = true;
	}
	// The variances of the values are the diagonal of the inverse of the information: the sums of the squares along the
	// rows of the inverse of its root, which is solved for one column at a time
	float *var = f->work[0], *col = f->work[1];
	memset(var, 0, sizeof(f->work[0]));
	for (int j = 0; j < VALUES; j++) {
		for (int i = VALUES - 1; i >= 0; i--) {
			float a = i == j ? 1.0f : 0.0f;
			for (int n = i + 1; n < VALUES; n++) {
				a -= f->info[ROOT(VALUES, i, n)] * col[n];
			}
			col[i] = a / f->info[ROOT(VALUES, i, i)];
			var[i] += SQ(col[i]);
		}
	}
	f->segs = keep ? (int)k->segs : 0;
	const float open = fmaxf(1.0f - f->segs * (1.0f / MATURE), 0.0f);
	f->noise_wl = NOISE_WL + (NOISE_WL_FIRST - NOISE_WL) * open;
	for (int j = 0; j < VALUES; j++) {
		f->x[value[j]] = f->m[j];
		P(value[j], value[j]) = (j < MODEL ? SQ(open) : 1.0f) * var[j] + SQ(ride[j]);
	}
	// The motor is as cold as the board, until the measurements say otherwise
	f->air = f->board = f->x[X] = f->x[S] = f->x[A] = f->model_x = f->model_s = air;
	P(X, X) = P(S, S) = P(X, S) = SQ(COLD);
	P(A, A) = SQ(AIR);
	f->learn = true;
	if (keep) {
		again(f, k, air);
	}
	segment_start(f);
}

static void save(const foc_temp_t *f, const motor_all_state_t *motor, float board) {
	volatile backup_temp_t *k = backup(motor);
	memcpy((void*)k->m, f->m, sizeof(f->m));
	memcpy((void*)k->info, f->info, sizeof(f->info));
	k->launch[0] = f->x[O2];
	k->launch[1] = f->x[L2];
	k->launch[2] = P(O2, O2);
	k->launch[3] = P(L2, L2);
	k->launch[4] = P(O2, L2);
	k->launch[5] = f->x[V];
	k->launch[6] = P(V, V);
	k->launch[7] = f->x[J];
	k->launch[8] = P(J, J);
	k->board[0] = f->x[LB];
	k->board[1] = f->x[KB];
	k->board[2] = P(LB, LB);
	k->board[3] = P(KB, KB);
	k->segs = f->segs;
	k->last[0] = f->x[X];
	k->last[1] = f->x[S];
	k->last[2] = f->x[A];
	k->last[3] = board;
	k->i_full = f->i_full;
	k->speed_full = f->speed_full;
	k->r = f->r;
	k->flux = f->flux;
	g_backup.temp_est_init_flag = BACKUP_VAR_INIT_CODE;
}

// The thermal model of the filter over dt, with the copper loss c and the speed sp. The other states only drift.
static void predict(foc_temp_t *f, float c, float sp, float dt) {
	float *x = f->x;
	const float h = expf(x[LH]), q = expf(x[LQ]), r = expf(x[LR]), g = expf(x[LG]), fe = expf(x[LF]), v = expf(x[LV]);
	const float hot = 1.0f + fmaxf(x[X], 0.0f), iron = sp * (1.0f + sp), cool = g * (1.0f + v * sp);
	const float flow = q * (x[X] - x[S]), out = cool * (x[S] - x[A]);

	// The derivatives of the two lines below, for P = F P F'
	float *tx = f->work[0], *ts = f->work[1], fx[THERMAL] = {0.0f}, fs[THERMAL] = {0.0f};
	fx[X] = 1.0f + dt * (h * c - q);
	fx[S] = dt * q;
	fx[LH] = dt * h * c * hot;
	fx[LQ] = -dt * flow;
	fs[X] = dt * r * q;
	fs[S] = 1.0f - dt * (r * q + cool);
	fs[A] = dt * cool;
	fs[LQ] = fs[LR] = dt * r * flow;
	fs[LG] = -dt * out;
	fs[LF] = dt * fe * iron;
	fs[LV] = -dt * g * v * sp * (x[S] - x[A]);
	x[X] += dt * (h * c * hot - flow);
	x[S] += dt * (r * flow - out + fe * iron);
	f->heat += dt * h * c;

	for (int j = 0; j < N; j++) {
		float a = 0.0f, b = 0.0f;
		for (int k = 0; k < THERMAL; k++) {
			a += fx[k] * P(k, j);
			b += fs[k] * P(k, j);
		}
		tx[j] = a;
		ts[j] = b;
	}
	float pxx = 0.0f, pxs = 0.0f, pss = 0.0f;
	for (int k = 0; k < THERMAL; k++) {
		pxx += tx[k] * fx[k];
		pxs += tx[k] * fs[k];
		pss += ts[k] * fs[k];
	}
	for (int j = A; j < N; j++) {
		P(X, j) = tx[j];
		P(S, j) = ts[j];
	}
	P(X, X) = pxx;
	P(S, S) = pss;
	P(X, S) = pxs;
	for (int j = 0; j < N; j++) {
		P(j, j) += dt * walk[j] * (j == X ? 1.0f + HEATED * c : 1.0f);
	}
}

// The same model with the learned values and the air of the filter, without the measurements, and how winding and iron
// change with the logarithm of each value
static void model(foc_temp_t *f, float c, float sp, float dt) {
	const float h = expf(f->m[0]), q = expf(f->m[1]), r = expf(f->m[2]), g = expf(f->m[3]), fe = expf(f->m[4]), v = expf(f->m[5]);
	const float x = f->model_x, s = f->model_s, a = f->x[A];
	const float hot = 1.0f + fmaxf(x, 0.0f), iron = sp * (1.0f + sp), cool = g * (1.0f + v * sp);
	const float flow = q * (x - s), out = cool * (s - a);
	const float xx = h * c * (x > 0.0f ? 1.0f : 0.0f) - q, ss = -(r * q + cool);
	const float dx[MODEL] = {h * c * hot, -flow, 0.0f, 0.0f, 0.0f, 0.0f};
	const float ds[MODEL] = {0.0f, r * flow, r * flow, -out, fe * iron, -g * v * sp * (s - a)};
	for (int j = 0; j < MODEL; j++) {
		const float mx = f->model_dx[j], ms = f->model_ds[j];
		f->model_dx[j] = mx + dt * (xx * mx + q * ms + dx[j]);
		f->model_ds[j] = ms + dt * (r * q * mx + ss * ms + ds[j]);
	}
	f->model_x = x + dt * (h * c * hot - flow);
	f->model_s = s + dt * (r * flow - out + fe * iron);
}

// The end of a segment: what it tells about the values, and their step
static void learn(foc_temp_t *f) {
	if (f->learn && f->seg_n > SEGMENT_ROWS) {
		// The first columns of the segment are its L and slopes. With them first, the rows below are what is left
		// for the values when they are eliminated. They go to the information of all segments.
		float *row = f->work[0], *d = f->work[1], *damp = d + VALUES;
		for (int j = 0; j < VALUES; j++) {
			for (int i = 0; i <= VALUES; i++) {
				row[i] = i < j ? 0.0f : f->seg[ROOT(FIT, NUISANCE + j, NUISANCE + i)] * (1.0f / sqrtf(REPEAT));
			}
			rotate(f->info, VALUES, row);
		}
		// The step: least squares, damped on the diagonal. The segment is done with and is the work space.
		float *t = f->seg;
		for (int j = 0; j < VALUES; j++) {
			damp[j] = 0.0f;
			for (int i = 0; i <= j; i++) {
				damp[j] += SQ(f->info[ROOT(VALUES, i, j)]);
			}
		}
		memcpy(t, f->info, sizeof(f->info));
		for (int j = 0; j < VALUES; j++) {
			memset(row, 0, sizeof(f->work[0]));
			row[j] = sqrtf(DAMP * damp[j]);
			rotate(t, VALUES, row);
		}
		float scale = 1.0f;
		for (int j = VALUES - 1; j >= 0; j--) {
			float a = t[ROOT(VALUES, j, VALUES)];
			for (int i = j + 1; i < VALUES; i++) {
				a -= t[ROOT(VALUES, j, i)] * d[i];
			}
			d[j] = a / t[ROOT(VALUES, j, j)];
		}
		for (int j = 0; j < MODEL; j++) {
			scale = fminf(scale, STEP / fmaxf(fabsf(d[j]), 1e-12f));
		}
		for (int j = 0; j < VALUES; j++) {
			float to = f->m[j] + scale * d[j];
			if (j < MODEL) {
				utils_truncate_number(&to, first[value[j]] - RANGE, first[value[j]] + RANGE);
				// The model goes on from where it would be with the new value
				f->model_x += f->model_dx[j] * (to - f->m[j]);
				f->model_s += f->model_ds[j] * (to - f->m[j]);
			}
			d[j] = to - f->m[j];
			f->m[j] = to;
		}
		// A step is damped and limited. What it has not used of the right side stays for the next one.
		for (int j = 0; j < VALUES; j++) {
			for (int i = j; i < VALUES; i++) {
				f->info[ROOT(VALUES, j, VALUES)] -= f->info[ROOT(VALUES, j, i)] * d[i];
			}
		}
		f->segs = MIN(f->segs + 1, 1000);
	}
	segment_start(f);
}

// The variance of a measurement with the derivatives h and the variance noise of its own. ph is P h.
static float variance(const foc_temp_t *f, const float *h, float noise, float *ph) {
	float s = noise;
	for (int j = 0; j < N; j++) {
		float a = 0.0f;
		for (int i = 0; i < N; i++) {
			a += P(j, i) * h[i];
		}
		ph[j] = a;
		s += h[j] * a;
	}
	return s;
}

// Takes a measurement that is off by e
static void correct(foc_temp_t *f, const float *ph, float s, float e) {
	float *p = f->p;
	for (int j = 0; j < N; j++) {
		const float k = ph[j] / s;
		f->x[j] += k * e;
		for (int i = j; i < N; i++) {
			*p++ -= k * ph[i];
		}
	}
}

// Moves a state to a bound that it is beyond, and the others by their correlation with it
static void shift(foc_temp_t *f, int state, float by) {
	if (P(state, state) > 0.0f) {
		const float k = by / P(state, state);
		for (int j = 0; j < N; j++) {
			f->x[j] += k * P(j, state);
		}
	}
}

// A start that was warmer than the board: the filter is opened to the measurements, and the ride is not learned from,
// as its model starts cold
static void warm(foc_temp_t *f) {
	f->warm = true;
	f->learn = false;
	P(X, X) += SQ(WARM_START) + SQ(WARM_DIFF);
	P(S, S) += SQ(WARM_START);
	P(X, S) += SQ(WARM_START);
}

// Takes a measurement into the filter that is off by e, with the derivatives h and the variance noise of its own
static void measure(foc_temp_t *f, const float *h, float noise, float e) {
	float *ph = f->work[1];
	float s = variance(f, h, noise, ph);
	// A warm start shows in the first measurements
	if (!f->warm && f->heat < WARM_END) {
		f->odds = fmaxf(f->odds + (h[X] * WARM * e - 0.5f * SQ(h[X] * WARM)) / s, 0.0f);
		if (f->odds > WARM_ODDS) {
			warm(f);
			s = variance(f, h, noise, ph);
		}
	}
	if (SQ(e) <= SQ(GATE) * s) {
		correct(f, ph, s, e);
		// The winding is not colder than the air. Not above 25 C, as a board that was hot at the start says nothing
		// about the motor.
		const float low = fminf(f->air, 0.0f) - f->x[X];
		if (low > 0.0f) {
			shift(f, X, low);
		}
	}
}

// A measurement of the balance. part is that of the winding in the detected resistance.
static void balance(foc_temp_t *f, float c, float part, float wl, float i, float sp, float var, float y) {
	float *h = f->work[0];
	const float rest = SQ(NOISE_C * c) + SQ(NOISE_0) + NOISE_I * c * var;
	memset(h, 0, sizeof(f->work[0]));
	P(L, L) += SQ(LOCAL * (i - f->i_last)) + SQ(LOCAL * (sp - f->sp_last));
	f->i_last = i;
	f->sp_last = sp;
	h[X] = c * part;
	h[O] = c;
	h[L] = wl;
	h[B] = wl * (i - I_REF);
	h[B2] = wl * SQ(i - I_REF);
	h[W] = wl * (sp - SP_REF);
	h[V] = i;
	h[J] = SQ(c);
	const float volt = f->x[V] * i + f->x[J] * SQ(c);
	float e = y;
	for (int j = 0; j < N; j++) {
		e -= h[j] * f->x[j];
	}
	measure(f, h, SQ(f->noise_wl * wl) + rest, e);
	// The same measurement against the model, for the values. Only where the resistance is a good part of it.
	if (f->learn && fabsf(wl) < RATIO * c) {
		float *row = f->work[1];
		const float weight = 1.0f / sqrtf(SQ(NOISE_WL * wl) + rest);
		float off = y - c * part * f->model_x - volt;
		row[0] = wl;
		row[1] = wl * (2.0f * f->seg_t * (1.0f / SEGMENT) - 1.0f);
		for (int j = 0; j < MODEL; j++) {
			row[NUISANCE + j] = c * part * f->model_dx[j];
		}
		for (int j = MODEL; j < VALUES; j++) {
			row[NUISANCE + j] = h[value[j]];
			off -= f->m[j] * h[value[j]];
		}
		row[FIT] = off;
		for (int j = 0; j <= FIT; j++) {
			row[j] *= weight;
		}
		rotate(f->seg, FIT, row);
		f->seg_n++;
	}
}

// A launch or a stop is one reading of the resistance. At low speed the copper loss is most of the power, so little of
// what the flux model has wrong is in it, and it does not drift with the magnets. What is left grows with the shaft
// power over the copper loss u, so a line through the samples of the launch over u is taken to no shaft power. Its
// slope is that of the motor (L2) within a little when it drives, and free when it brakes. The reading has an offset of
// its own (O2), which the cold starts tell, and the voltage error of the inverter over the current i of the launch.
static void launch_sample(foc_temp_t *f, float c, float part, float wl, float i, bool drive, float var, float y) {
	const float weight = SQ(c) / (SQ(NOISE_WL_LOW * wl) + SQ(NOISE_C * c) + SQ(NOISE_0) + NOISE_I * c * var), u = wl / c;
	const float k = i / c, known = f->x[O2] + (drive ? f->x[L2] * u : 0.0f) + f->x[V] * k + f->x[J] * c;
	const float e = y / c - part * f->x[X] - known, m = y / c - part * f->model_x - known;
	f->launch_drive = drive;
	f->launch_n++;
	f->launch_w += weight;
	f->launch_k += weight * k;
	f->launch_j += weight * c;
	f->launch_wu += weight * u;
	f->launch_wuu += weight * u * u;
	f->launch_e += weight * e;
	f->launch_ue += weight * u * e;
	f->launch_m += weight * m;
	f->launch_um += weight * u * m;
}

static void launch_end(foc_temp_t *f, float part) {
	if (f->launch_n == 0) {
		return;
	}
	float *h = f->work[0], *ph = f->work[1];
	const float prior = 1.0f / SQ(LAUNCH_SLOPE), q = f->launch_wuu + prior, det = f->launch_w * q - SQ(f->launch_wu);
	const float noise = q / det + SQ(LAUNCH_NOISE), volt = f->launch_k / f->launch_w, junc = f->launch_j / f->launch_w;
	float e = (f->launch_e * q - f->launch_wu * f->launch_ue) / det;
	float m = (f->launch_m * q - f->launch_wu * f->launch_um) / det;
	const float slope = f->launch_drive ? f->launch_wu * prior / det : 0.0f;
	f->launch_n = 0;
	f->launch_w = f->launch_wu = f->launch_wuu = f->launch_e = f->launch_ue = f->launch_m = f->launch_um = f->launch_k = f->launch_j = 0.0f;
	memset(h, 0, sizeof(f->work[0]));
	h[X] = part;
	h[O2] = 1.0f;
	h[L2] = slope;
	h[V] = volt;
	h[J] = junc;
	if (f->cold_open) {
		// The start was taken as that of a warm motor. It may as well have been a cold one in warmer air, which the
		// board cannot tell. The first launch can: the start that it fits better is taken.
		if (!f->warm && f->heat < WARM_END && f->launch_known) {
			const float s_warm = variance(f, h, noise, ph), e_cold = e + part * (f->x[X] - f->cold);
			const float s_cold = noise + SQ(part * COLD) + P(O2, O2) + SQ(volt) * P(V, V) +
					SQ(junc) * P(J, J) + SQ(slope) * P(L2, L2);
			if (SQ(e_cold) / s_cold + logf(s_cold) < SQ(e) / s_warm + logf(s_warm)) {
				m += part * (f->model_x - f->cold);
				e = e_cold;
				for (int j = 0; j < N; j++) {
					P(X, j) = P(S, j) = 0.0f;
				}
				P(X, X) = P(S, S) = P(X, S) = SQ(COLD);
				f->x[X] = f->x[S] = f->model_x = f->model_s = f->cold;
				f->learn = true;
			}
		}
		f->cold_open = false;
	}
	if (!f->warm && f->heat < WARM_END) {
		const float s = variance(f, h, noise, ph);
		if (e < -LAUNCH_COLD * sqrtf(s)) {
			// The winding is not colder than the board at a cold start: it is the offset that is wrong
			P(O2, O2) += SQ(LAUNCH_O);
		} else if (e > LAUNCH_WARM * sqrtf(s) && f->launch_known) {
			warm(f);
		}
	}
	const float var = noise + P(O2, O2) + SQ(slope) * P(L2, L2) + 2.0f * slope * P(O2, L2) + SQ(volt) * P(V, V) +
			2.0f * volt * P(O2, V) + 2.0f * volt * slope * P(L2, V) + SQ(junc) * P(J, J) + 2.0f * junc * P(O2, J) +
			2.0f * junc * slope * P(L2, J) + 2.0f * junc * volt * P(V, J);
	measure(f, h, noise, e);
	// For the values it is one row: the reading against the model
	if (f->learn) {
		float *row = f->work[1];
		const float weight = sqrtf(REPEAT / var);
		memset(row, 0, sizeof(f->work[0]));
		for (int j = 0; j < MODEL; j++) {
			row[NUISANCE + j] = weight * part * f->model_dx[j];
		}
		row[FIT] = weight * m;
		rotate(f->seg, FIT, row);
		f->seg_n++;
	}
}

// From the timer thread
void foc_temp_update(motor_all_state_t *motor, float dt) {
	foc_temp_t *f = &motor->m_pid->temp;
	const mc_configuration *conf = motor->m_conf;
	const motor_state_t *st = &motor->m_motor_state;

	// Another motor was detected
	if (f->r != conf->foc_motor_r || f->flux != conf->foc_motor_flux_linkage) {
		f->init = false;
	}
	// The board has the temperature of the air when it starts. The filter of its sensor has to settle, and the supply has
	// to be there, as the speeds are in parts of the one that it allows.
	if (!f->init) {
		motor->m_pid->m_res_est = conf->foc_motor_r;
		f->wait = st->v_bus > conf->l_min_vin ? f->wait + dt : 0.0f;
		if (f->wait > 0.5f) {
			start(f, motor, (mc_interface_temp_fet_filtered() - base_temp(conf)) * ALPHA);
		}
		return;
	}

	f->sum_t += dt;
	f->sum_n++;
	if (motor->m_state == MC_STATE_RUNNING) {
		f->sum_i2 += SQ(st->id) + SQ(st->iq);
	}
	// In open loop the angle is not that of the rotor, and the pulses of the older HFI modes and of audio are in the
	// voltage without the current that they make. With LC-HFI the angle is that of the rotor from standstill.
	const bool hfi = motor->m_cc_was_hfi;
	const bool forced = motor->m_phase_override || (motor->m_phase_observer_override && !hfi) ||
			motor->m_control_mode >= CONTROL_MODE_HANDBRAKE;
	const bool pulses = motor->m_audio.mode != MC_AUDIO_OFF || (hfi && conf->foc_sensor_mode != FOC_SENSOR_MODE_LC_HFI);
	if (motor->m_state == MC_STATE_RUNNING && !forced && !pulses) {
		const float w = motor->m_speed_est_fast, vm = st->v_bus * (1.0f / 1.5f), lam = conf->foc_motor_flux_linkage;
		const float id = st->id, iq = st->iq, i2 = SQ(id) + SQ(iq);
		const foc_vec2_t dead = foc_dead_mod(motor, st->i_alpha, st->i_beta);
		const float va = (st->mod_alpha_raw - dead.a) * vm, vb = (st->mod_beta_raw - dead.b) * vm;
		// The flux of the current with its saturation when the flux observer runs, else from the saturation model
		const bool sat = motor->m_flux.tracking;
		const float psi_d = lam + (sat ? motor->m_flux.psi_d - motor->m_observer_state.lambda_est :
				motor->m_sat.ld * id - motor->m_sat.psi_x);
		const float psi_q = sat ? motor->m_flux.psi_q : motor->m_sat.lq * iq;
		// For the low speeds: the power as it is, the torque per pole pair, and the angle since the start of the
		// period with what the slope of a line through it takes
		f->low_u += f->low_n ? utils_angle_difference_rad(st->phase, f->phase) : 0.0f;
		f->low_su += f->low_u;
		f->low_sku += f->low_n * f->low_u;
		f->low_pd += va * st->i_alpha + vb * st->i_beta;
		f->low_tq += psi_d * iq - psi_q * id;
		f->low_q += w * (psi_d * id + psi_q * iq);
		f->low_iq += iq;
		f->low_i += sqrtf(i2);
		f->low_id += id;
		f->low_fast |= fabsf(w) >= LOW_ALIAS;
		f->low_n++;
		if (!hfi && !motor->m_phase_observer_override) {
			const float q = w * (psi_d * id + psi_q * iq);
			f->sum_run++;
			f->sum_i += sqrtf(i2);
			f->sum_id += id;
			f->sum_iq += SIGN(w) * iq;
			f->sum_y += sqrtf(fmaxf((SQ(va) + SQ(vb)) * i2 - SQ(q), 0.0f)) - w * (psi_d * iq - psi_q * id) - conf->foc_motor_r * i2;
			f->sum_wl += w * lam * iq;
		}
	}
	f->phase = st->phase;
	if (f->sum_t < PERIOD) {
		return;
	}

	const float n = 1.0f / f->sum_n, i_inv = 1.0f / f->i_full;
	const float c = f->sum_i2 * n * SQ(i_inv), iq = f->sum_iq * n * i_inv, id = f->sum_id * n * i_inv;
	const float p_inv = n * SQ(i_inv) / conf->foc_motor_r;
	const float bridge = bridge_part(conf);
	const float board = mc_interface_temp_fet_filtered() - base_temp(conf);
	const float hot = bridge * FET_ALPHA * board;
	const float sp = fabsf(motor->m_speed_est_fast) / f->speed_full;
	// A board that was hot when it started
	f->air = fminf(f->air, board * ALPHA);
	predict(f, c, sp, f->sum_t);
	if (f->learn) {
		model(f, c, sp, f->sum_t);
	}
	f->seg_t += f->sum_t;
	// Driving at a steady current. Braking and small currents, which are mostly ripple, have too large errors, and with
	// field weakening the flux of the d axis current is not known well enough. The thermal model goes on alone.
	const float var = fmaxf(c - SQ(iq) - SQ(id), 0.0f);
	// At low speed the copper loss is most of the power, driving or braking. There the power is the product of voltage
	// and current, and the shaft power is the mean torque times the speed that the angle has made over the period: the
	// slope of a line through its samples. The speed of the observer is too noisy for it there.
	const float part = 1.0f - bridge;
	bool slow = false, launch = false;
	float iq_low = 0.0f;
	f->launch_gap++;
	if (f->low_n == f->sum_n && f->low_n > 10 && !f->low_fast) {
		const float m = f->low_n, sk = 0.5f * m * (m - 1.0f), sk2 = (m - 1.0f) * m * (2.0f * m - 1.0f) * (1.0f / 6.0f);
		const float w = (m * f->low_sku - sk * f->low_su) / ((m * sk2 - SQ(sk)) * f->sum_t * n);
		const float wl = conf->foc_motor_flux_linkage * f->low_iq * w * p_inv;
		iq_low = SIGN(w) * f->low_iq * n * i_inv;
		if (fabsf(w) < LOW_SPEED && fabsf(wl) < LOW * c) {
			const float id_low = f->low_id * n * i_inv, var_low = fmaxf(c - SQ(iq_low) - SQ(id_low), 0.0f);
			slow = true;
			if (fabsf(iq_low) > DRIVE && fabsf(iq_low - f->iq_low_last) < STEADY && var_low < NOISE_MAX) {
				// The voltage is applied later than the current is sampled that it was computed from, so the product
				// has some of the reactive power in it
				const float y = (f->low_pd - f->low_tq * w + (TIMING / conf->foc_f_zv) * w * f->low_q) * p_inv - c - c * hot;
				if (f->launch_gap > LAUNCH_GAP || (iq_low > 0.0f) != f->launch_drive || f->launch_n >= LAUNCH_MOST) {
					launch_end(f, part);
				}
				launch_sample(f, c, part, wl, f->low_i * n * i_inv, iq_low > 0.0f, var_low, y);
				f->launch_gap = 0;
				launch = true;
			}
		}
	}
	if (!launch && (!slow || f->launch_gap > LAUNCH_GAP)) {
		launch_end(f, part);
	}
	f->iq_low_last = iq_low;
	if (f->sum_run == f->sum_n && iq > DRIVE && fabsf(iq - f->iq_last) < STEADY && fabsf(id) < DRIVE &&
			fabsf(motor->m_speed_est_fast) > SPEED && var < NOISE_MAX) {
		balance(f, c, part, f->sum_wl * p_inv, f->sum_i * n * i_inv, sp, var, f->sum_y * p_inv - c * hot);
	}
	f->iq_last = iq;

	// The rate of change of the board
	f->board_t += f->sum_t;
	f->board_c += f->sum_t * c;
	if (f->board_t >= BOARD_T) {
		const float now = board * ALPHA, rate = (now - f->board) / f->board_t, load = f->board_c / f->board_t;
		const float gb = expf(f->x[LB]), is = gb * (f->x[A] + f->x[KB] * load - 0.5f * (now + f->board));
		float *h = f->work[0], *ph = f->work[1];
		memset(h, 0, sizeof(f->work[0]));
		h[A] = gb;
		h[LB] = is;
		h[KB] = gb * load;
		const float s = variance(f, h, SQ(BOARD_NOISE) + SQ(BOARD_NOISE_C * load), ph);
		correct(f, ph, s, rate - is);
		f->board = now;
		f->board_t = f->board_c = 0.0f;
	}
	// The board is not colder than the air
	const float above = f->x[A] - (board * ALPHA + AIR_ABOVE);
	if (above > 0.0f) {
		shift(f, A, -above);
	}
	for (int j = LH; j <= LB; j++) {
		utils_truncate_number(&f->x[j], first[j] - RANGE, first[j] + RANGE);
	}
	f->x[KB] = fmaxf(f->x[KB], 0.0f);
	utils_truncate_number(&f->x[X], -0.5f, 2.0f);
	utils_truncate_number(&f->x[S], -0.5f, 2.0f);

	// A segment ends when it is full, and at a stop, so that a ride that ends there is not lost
	f->still = f->sum_run == 0 && fabsf(motor->m_speed_est_fast) < SPEED ? f->still + f->sum_t : 0.0f;
	if (f->seg_t >= SEGMENT || (f->seg_t >= SEGMENT_MIN && f->still >= SEGMENT_STOP)) {
		learn(f);
	}

	float sum = f->model_x + f->model_s;
	for (int j = 0; j < N; j++) {
		sum += f->x[j] + P(j, j);
	}
	for (int j = 0; j < VALUES; j++) {
		sum += f->m[j] + f->info[ROOT(VALUES, j, j)];
	}
	if (UTILS_IS_NAN(sum)) {
		// Not from what is kept
		backup(motor)->i_full = 0.0f;
		f->init = false;
		return;
	}
	if (conf->m_motor_temp_sens_type == TEMP_SENSOR_ESTIMATE) {
		save(f, motor, board * ALPHA);
	}
	motor->m_pid->m_res_est = conf->foc_motor_r * (1.0f + (1.0f - bridge) * f->x[X] + hot);
	const float low = fmaxf(f->x[X] - sqrtf(fmaxf(P(X, X), 0.0f)), fminf(f->x[X], fminf(f->air, SHOWN)));
	f->winding = base_temp(conf) + low * (1.0f / ALPHA);
	f->sum_t = f->sum_i2 = f->sum_i = f->sum_id = f->sum_iq = f->sum_y = f->sum_wl = 0.0f;
	f->sum_n = f->sum_run = 0;
	f->low_pd = f->low_tq = f->low_q = f->low_iq = f->low_id = f->low_i = f->low_u = f->low_su = f->low_sku = 0.0f;
	f->low_n = 0;
	f->low_fast = false;
}
