#include "batt_esr.h"
#include "batt_ocv_collect.h"
#include "batt_ocv_ee.h"
#include "batt_ocv_learn.h"
#include "batt_soc.h"
#include "crc.h"
#include "utils_math.h"
#include <float.h>
#include <math.h>
#include <pthread.h>
#include <sched.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static int g_failures = 0;

#define ASSERT_TRUE(cond) do { \
	if (!(cond)) { \
		fprintf(stderr, "FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		g_failures++; \
	} \
} while (0)

#define ASSERT_NEAR(actual, expected, tol) do { \
	float _a = (actual); \
	float _e = (expected); \
	if (isnan(_a) || fabsf(_a - _e) > (tol)) { \
		fprintf(stderr, "FAIL %s:%d: got %.6f, expected %.6f (tol %.6f)\n", \
				__FILE__, __LINE__, (double)_a, (double)_e, (double)(tol)); \
		g_failures++; \
	} \
} while (0)

static uint32_t g_rng = 0x13579BDFU;

static float rand_u(void) {
	g_rng = g_rng * 1664525U + 1013904223U;
	return (float)(g_rng >> 8) * (1.0f / 16777216.0f);
}

static float rand_gauss(void) {
	float u1 = rand_u();
	float u2 = rand_u();
	if (u1 < 1e-6f) {
		u1 = 1e-6f;
	}
	return sqrtf(-2.0f * logf(u1)) * cosf(6.2831853f * u2);
}

static float rc_alpha(float tau_s, float dt) {
	float x = dt / tau_s;
	return (x > 10.0f) ? 1.0f : -expm1f(-x);
}

static void test_liion_ocv_curve_and_bounds(void) {
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 2.5f), 0.0f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.2f), 0.0f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 4.2f), 1.0f, 1e-3f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 4.5f), 1.0f, 1e-3f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, NAN), 0.0f, 1e-5f);

	float prev = -1.0f;
	for (int mv = 3100; mv <= 4300; mv += 25) {
		float soc = batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, (float)mv * 0.001f);
		ASSERT_TRUE(soc >= 0.0f && soc <= 1.0f);
		ASSERT_TRUE(soc >= prev - 1e-6f);
		prev = soc;
	}
}

static void test_lifepo4_ocv_curve_and_plateau(void) {
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, 2.2f), 0.0f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, 2.6f), 0.0f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, 3.10f), 0.10f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, 3.30f), 0.50f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, 3.40f), 0.95f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, 3.60f), 1.00f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, 4.00f), 1.00f, 1e-5f);

	float prev = -1.0f;
	for (int mv = 2500; mv <= 3700; mv += 10) {
		float soc = batt_soc_ocv_to_soc(BATTERY_TYPE_LIIRON_2_6__3_6, (float)mv * 0.001f);
		ASSERT_TRUE(soc >= 0.0f && soc <= 1.0f);
		ASSERT_TRUE(soc >= prev - 1e-6f);
		prev = soc;
	}
}

static void test_lead_acid_ocv_clamping(void) {
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LEAD_ACID, 1.8f), 0.0f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LEAD_ACID, 2.1f), 0.0f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LEAD_ACID, 2.23f), 0.5f, 1e-4f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LEAD_ACID, 2.36f), 1.0f, 1e-5f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LEAD_ACID, 2.60f), 1.0f, 1e-5f);
}

static void test_capacity_and_voltage_level(void) {
	float wh = -1.0f;
	float lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 50.4f, &wh);
	ASSERT_NEAR(lvl, 1.0f, 1e-3f);
	ASSERT_NEAR(wh, lvl * 8.5f * 44.4f, 0.1f);

	// Wh-weighted level matches upstream average-remaining-voltage formula at rest (15S 6 Ah).
	lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, 15.0f * 3.4f, &wh);
	ASSERT_NEAR(lvl, 0.0981f, 0.002f);
	ASSERT_NEAR(wh, 27.8f, 0.6f);
	lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, 15.0f * 3.7f, &wh);
	ASSERT_NEAR(lvl, 0.3632f, 0.002f);
	ASSERT_NEAR(wh, 102.8f, 0.6f);
	lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, 15.0f * 4.0f, &wh);
	ASSERT_NEAR(lvl, 0.783f, 0.003f);
	ASSERT_NEAR(wh, 221.7f, 1.0f);

	// Over-voltage clamps Wh weighting so reported level never exceeds 100%.
	lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, 15.0f * 4.35f, &wh);
	ASSERT_TRUE(lvl <= 1.0f && lvl > 0.99f);

	// Zero capacity still yields valid percentage and zero remaining Wh (no NaN).
	lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 12, 0.0f, 44.4f, &wh);
	ASSERT_TRUE(isfinite(lvl) && lvl > 0.3f && lvl < 0.7f);
	ASSERT_NEAR(wh, 0.0f, 1e-5f);

	// Edge cases: NULL wh_left, invalid/negative cells, non-finite inputs, unknown type.
	ASSERT_NEAR(batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, 63.0f, NULL), 1.0f, 1e-3f);
	wh = 123.4f;
	lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 0, 10.0f, 44.4f, &wh);
	ASSERT_NEAR(lvl, 0.0f, 1e-5f);
	ASSERT_NEAR(wh, 0.0f, 1e-5f);
	wh = 123.4f;
	ASSERT_NEAR(batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, -5, 6.0f, 50.0f, &wh), 0.0f, 1e-6f);
	ASSERT_NEAR(wh, 0.0f, 1e-6f);
	wh = 123.4f;
	ASSERT_NEAR(batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, NAN, &wh), 0.0f, 1e-6f);
	ASSERT_NEAR(wh, 0.0f, 1e-6f);
	wh = 123.4f;
	ASSERT_NEAR(batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, NAN, 63.0f, &wh), 1.0f, 1e-3f);
	ASSERT_NEAR(wh, 0.0f, 1e-6f);
	ASSERT_NEAR(batt_soc_ocv_to_soc(BATTERY_TYPE_LEAD_ACID, FLT_MAX), 1.0f, 1e-6f);
	lvl = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 15, FLT_MAX, 63.0f, &wh);
	ASSERT_NEAR(lvl, 1.0f, 1e-3f);
	ASSERT_TRUE(isfinite(wh) && wh > 0.0f);
	wh = 123.4f;
	ASSERT_NEAR(batt_soc_voltage_level((BATTERY_TYPE)99, 15, 6.0f, 54.0f, &wh), 0.0f, 1e-6f);
	ASSERT_NEAR(wh, 0.0f, 1e-6f);
}

static void test_instantaneous_resistive_sag_and_regen(void) {
	batt_esr_state_t st;
	batt_esr_init(&st);

	const float r_true = 0.08f; // 80 mOhm pack
	const float dt = 0.01f;
	const float v_ocv = 48.0f;

	// Conservative startup before sufficient information is acquired.
	float v_comp = batt_esr_step(&st, v_ocv, 0.0f, dt);
	ASSERT_NEAR(v_comp, v_ocv, 1e-5f);
	ASSERT_TRUE(st.meas_valid && !st.est_valid && !st.compensated);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_MEAS_VALID) != 0U);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_LOW_EXCITATION) != 0U);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_EST_VALID) == 0U);

	// Step pulses alternating discharge and regenerative charging.
	for (int cyc = 0; cyc < 4; cyc++) {
		for (int i = 0; i < 150; i++) {
			float ib = 40.0f;
			batt_esr_step(&st, v_ocv - ib * r_true, ib, dt);
		}
		for (int i = 0; i < 150; i++) {
			float ib = -30.0f;
			batt_esr_step(&st, v_ocv - ib * r_true, ib, dt);
		}
	}

	ASSERT_TRUE(st.est_valid && st.update_count > 0U);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_true, 0.003f);
	ASSERT_NEAR(batt_esr_get_override_resistance(&st), 0.0f, 1e-6f);
	ASSERT_TRUE(batt_esr_get_r_squared(&st) > 0.99f);
	ASSERT_TRUE(batt_esr_get_uncertainty(&st) < 0.002f);

	v_comp = batt_esr_step(&st, v_ocv - 40.0f * r_true, 40.0f, dt);
	ASSERT_NEAR(v_comp, v_ocv, 0.15f);
	ASSERT_TRUE(st.compensated && !st.comp_clamped &&
			(st.status_flags & BATT_ESR_STATUS_COMPENSATED) != 0U &&
			(st.status_flags & BATT_ESR_STATUS_COMP_CLAMPED) == 0U);

	v_comp = batt_esr_step(&st, v_ocv + 30.0f * r_true, -30.0f, dt);
	ASSERT_NEAR(v_comp, v_ocv, 0.12f);

	v_comp = batt_esr_step(&st, v_ocv, 0.0f, dt);
	ASSERT_NEAR(v_comp, v_ocv, 1e-5f);
	ASSERT_TRUE(!st.compensated && (st.status_flags & BATT_ESR_STATUS_COMPENSATED) == 0U);
}

static void test_thevenin_first_and_second_order_polarization(void) {
	// Compare both 1-RC and 2-RC polarization dynamics: estimator identifies effective
	// resistance over [tau_fast, tau_slow], retains realistic SE uncertainty, and cuts OCV RMSE.
	const float dt = 0.01f;
	const float v_ocv = 46.8f;

	// 1-RC plant
	batt_esr_state_t st1;
	batt_esr_init(&st1);
	const float r0 = 0.06f, r1 = 0.04f, tau1 = 2.0f;
	float vp1 = 0.0f;
	double sse_raw1 = 0.0, sse_comp1 = 0.0;
	int n1 = 0;

	for (int k = 0; k < 4000; k++) {
		int p = (k / 200) % 4;
		float ib = (p == 1) ? 35.0f : (p == 2) ? 15.0f : (p == 3) ? -20.0f : 0.0f;
		vp1 += rc_alpha(tau1, dt) * (ib * r1 - vp1);
		float v_in = v_ocv - ib * r0 - vp1;
		float v_comp = batt_esr_step(&st1, v_in, ib, dt);
		if (k >= 1000) {
			sse_raw1 += (double)(v_in - v_ocv) * (v_in - v_ocv);
			sse_comp1 += (double)(v_comp - v_ocv) * (v_comp - v_ocv);
			n1++;
		}
	}
	float r_eff1 = batt_esr_get_learned_resistance(&st1);
	ASSERT_TRUE(st1.est_valid);
	ASSERT_TRUE(r_eff1 >= r0 - 0.005f && r_eff1 <= r0 + r1 + 0.005f);
	ASSERT_TRUE(batt_esr_get_uncertainty(&st1) > 0.0002f);
	ASSERT_TRUE(sqrt(sse_comp1 / n1) < sqrt(sse_raw1 / n1) * 0.35);

	// 2-RC plant (fast SEI + slow diffusion)
	batt_esr_state_t st2;
	batt_esr_init(&st2);
	const float r0_2 = 0.05f, r1_2 = 0.03f, tau1_2 = 1.5f, r2_2 = 0.04f, tau2_2 = 30.0f;
	vp1 = 0.0f;
	float vp2 = 0.0f;
	double sse_raw2 = 0.0, sse_comp2 = 0.0;
	int n2 = 0;

	for (int k = 0; k < 6000; k++) {
		int p = (k / 200) % 5;
		float ib = (p == 1) ? 35.0f : (p == 2) ? (15.0f + 10.0f * sinf(2.0f * k * dt)) : (p == 3) ? -20.0f : 0.0f;
		vp1 += rc_alpha(tau1_2, dt) * (ib * r1_2 - vp1);
		vp2 += rc_alpha(tau2_2, dt) * (ib * r2_2 - vp2);
		float v_in = v_ocv - ib * r0_2 - vp1 - vp2;
		float v_comp = batt_esr_step(&st2, v_in, ib, dt);
		if (k >= 2000) {
			sse_raw2 += (double)(v_in - v_ocv) * (v_in - v_ocv);
			sse_comp2 += (double)(v_comp - v_ocv) * (v_comp - v_ocv);
			n2++;
		}
	}
	float r_eff2 = batt_esr_get_learned_resistance(&st2);
	ASSERT_TRUE(st2.est_valid);
	ASSERT_TRUE(r_eff2 >= r0_2 && r_eff2 <= r0_2 + r1_2 + r2_2);
	ASSERT_TRUE(sqrt(sse_comp2 / n2) < sqrt(sse_raw2 / n2) * 0.45);
}

static void test_noise_quantization_and_vi_lag(void) {
	// 1) Heavy white current noise (2.0 A RMS) with small (6 A) excitation: matched band-pass
	// attenuates sensor noise cleanly without fragile denominator subtraction.
	g_rng = 0xCAFE1234U;
	batt_esr_state_t st;
	batt_esr_init(&st);
	const float dt = 0.01f;
	const float r_true = 0.06f;
	const float v_ocv = 46.8f;

	for (int k = 0; k < 6000; k++) {
		float ib = ((k / 200) % 2 == 0) ? 6.0f : 0.0f;
		float v_m = (v_ocv - ib * r_true) + 0.02f * rand_gauss();
		float i_m = ib + 2.0f * rand_gauss();
		batt_esr_step(&st, v_m, i_m, dt);
	}
	ASSERT_TRUE(st.est_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_true, 0.008f);

	// 2) Simulated 45 Hz synchronous LPF on V and I (colored post-filter input) + quantization + 20 ms skew.
	batt_esr_state_t st_lag;
	batt_esr_init(&st_lag);
	float i_buf[4] = { 0 };
	float v_lpf = v_ocv, i_lpf = 0.0f;
	const float a_lpf = rc_alpha(1.0f / (6.2831853f * 45.0f), dt);
	for (int k = 0; k < 4000; k++) {
		int p = (k / 150) % 4;
		float ib = (p == 1) ? 30.0f : (p == 2) ? (10.0f + 10.0f * sinf(1.5f * k * dt)) : (p == 3) ? -20.0f : 0.0f;
		float v_m = roundf(((v_ocv - ib * r_true) + 0.02f * rand_gauss()) * 10.0f) / 10.0f;
		i_buf[k % 4] = roundf((ib + 0.5f * rand_gauss()) * 4.0f) / 4.0f;
		float i_m = i_buf[(k + 2) % 4];
		v_lpf += a_lpf * (v_m - v_lpf);
		i_lpf += a_lpf * (i_m - i_lpf);
		batt_esr_step(&st_lag, v_lpf, i_lpf, dt);
	}
	ASSERT_TRUE(st_lag.est_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_lag), r_true, 0.01f);
}

static void test_irregular_dt_and_missing_discontinuities(void) {
	// 1) Irregular sampling intervals (5 ms to 50 ms jitter) preserve accuracy.
	g_rng = 0x55AA3311U;
	batt_esr_state_t st;
	batt_esr_init(&st);
	const float r_true = 0.08f;
	float t = 0.0f;
	float v_ocv = 48.0f;

	for (int k = 0; k < 2500; k++) {
		float dt = 0.005f + 0.045f * rand_u();
		t += dt;
		float ib = (fmodf(t, 4.0f) < 2.0f) ? 30.0f : 0.0f;
		batt_esr_step(&st, v_ocv - ib * r_true + 0.01f * rand_gauss(),
				ib + 0.2f * rand_gauss(), dt);
	}
	ASSERT_TRUE(st.est_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_true, 0.008f);

	// 2) Telemetry gap > BATT_ESR_DT_MAX_S (dt = 4.0 s) during -4 V OCV shift must be rejected as
	// discontinuity without fabricating elapsed time or corrupting learned R.
	const float r_before = batt_esr_get_learned_resistance(&st);
	const uint32_t upd_before = st.update_count;
	v_ocv = 44.0f;
	float v_gap = batt_esr_step(&st, v_ocv - 25.0f * r_true, 25.0f, 4.0f);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_DISCONTINUITY) != 0U);
	ASSERT_TRUE(st.update_count == upd_before);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_before, 1e-6f);
	ASSERT_NEAR(v_gap, v_ocv, 0.25f);
	ASSERT_TRUE(batt_esr_get_time_since_fit_s(&st) >= 3.9f);

	// 3) Invalid voltage/current recovery rebases band-pass filters cleanly.
	ASSERT_NEAR(batt_esr_step(&st, NAN, 10.0f, 0.01f), 0.0f, 1e-6f);
	ASSERT_TRUE(!st.meas_valid && !st.compensated);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_INVALID_VOLTAGE) != 0U);
	ASSERT_NEAR(batt_esr_step(&st, 42.0f, NAN, 0.01f), 42.0f, 1e-5f);
	ASSERT_TRUE(st.v_valid && !st.i_valid && !st.meas_valid && !st.compensated);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_INVALID_CURRENT) != 0U);
	ASSERT_NEAR(batt_esr_step(&st, 42.0f, 0.0f, 0.01f), 42.0f, 1e-5f);
	ASSERT_TRUE(st.filter_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_before, 1e-6f);

	// Explicit discontinuity notification rebases filters without forgetting learned ESR, and a
	// subsequent large sampling gap still advances age and flags DISCONTINUITY.
	batt_esr_notify_discontinuity(&st);
	ASSERT_TRUE(!st.filter_valid && st.est_valid);
	const float age_pre_gap = batt_esr_get_time_since_fit_s(&st);
	ASSERT_NEAR(batt_esr_step(&st, 42.0f, 0.0f, 4.0f), 42.0f, 1e-5f);
	ASSERT_TRUE(st.filter_valid);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_DISCONTINUITY) != 0U);
	ASSERT_NEAR(batt_esr_get_time_since_fit_s(&st), age_pre_gap + 4.0f, 1e-4f);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_before, 1e-6f);

	batt_esr_state_t fast, slow;
	batt_esr_init(&fast);
	batt_esr_init(&slow);
	for (int k = 0; k < 2000; k++) {
		float ib = ((k / 150) % 2 == 0) ? 25.0f : 0.0f;
		batt_esr_step(&fast, 48.0f - ib * r_true, ib, 0.01f);
	}
	for (int k = 0; k < 200; k++) {
		float ib = ((k / 15) % 2 == 0) ? 25.0f : 0.0f;
		batt_esr_step(&slow, 48.0f - ib * r_true, ib, 0.10f);
	}
	ASSERT_TRUE(fast.est_valid && slow.est_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&fast), batt_esr_get_learned_resistance(&slow), 0.005f);
}

static void test_zero_excitation_and_constant_load(void) {
	// 1a) Sub-floor quiet ripple (0.1 A) triggers LOW_EXCITATION and keeps stats frozen.
	batt_esr_state_t st_quiet;
	batt_esr_init(&st_quiet);
	for (int k = 0; k < 2000; k++) {
		float ib = 0.10f * sinf(0.05f * (float)k);
		batt_esr_step(&st_quiet, 48.0f - ib * 0.08f, ib, 0.01f);
	}
	ASSERT_TRUE(!st_quiet.est_valid && st_quiet.update_count == 0U);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_quiet), 0.0f, 1e-6f);
	ASSERT_TRUE((st_quiet.status_flags & BATT_ESR_STATUS_LOW_EXCITATION) != 0U);

	// 1b) Uncorrelated high-amplitude noise (0 A mean, 3 A RMS) fails linear fit -> POOR_FIT.
	g_rng = 0x77778888U;
	batt_esr_state_t st_noise;
	batt_esr_init(&st_noise);
	for (int k = 0; k < 6000; k++) {
		batt_esr_step(&st_noise, 48.0f + 0.03f * rand_gauss(), 3.0f * rand_gauss(), 0.01f);
	}
	ASSERT_TRUE(!st_noise.est_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_noise), 0.0f, 1e-6f);
	ASSERT_TRUE((st_noise.status_flags & BATT_ESR_STATUS_POOR_FIT) != 0U);

	// 2) Prolonged constant 25 A load with 6 V OCV decline freezes stats cleanly with no decay.
	batt_esr_state_t st;
	batt_esr_init(&st);
	const float r_true = 0.10f;
	float v_ocv = 50.0f;
	for (int cyc = 0; cyc < 4; cyc++) {
		for (int i = 0; i < 150; i++) {
			batt_esr_step(&st, v_ocv - 25.0f * r_true, 25.0f, 0.01f);
		}
		for (int i = 0; i < 150; i++) {
			batt_esr_step(&st, v_ocv, 0.0f, 0.01f);
		}
	}
	ASSERT_TRUE(st.est_valid);
	const float r_learned = batt_esr_get_learned_resistance(&st);
	ASSERT_NEAR(r_learned, r_true, 0.005f);

	float v_comp = 0.0f;
	for (int k = 0; k < 60000; k++) {
		v_ocv -= 6.0f / 60000.0f;
		v_comp = batt_esr_step(&st, v_ocv - 25.0f * r_true, 25.0f, 0.01f);
	}
	ASSERT_TRUE(st.est_valid && st.compensated);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_learned, 0.005f);
	ASSERT_NEAR(v_comp, v_ocv, 0.15f);
	ASSERT_TRUE(batt_esr_get_time_since_fit_s(&st) > 590.0f);

	// Idle age advances without float32 ULP stall past 72.8 hours (262,080 s).
	for (int k = 0; k < 800; k++) {
		batt_esr_step(&st, v_ocv, 0.0f, 0.01f);
	}
	st.time_since_fit_ms = 270000000U;
	for (int k = 0; k < 100; k++) {
		batt_esr_step(&st, v_ocv, 0.0f, 0.01f);
	}
	ASSERT_TRUE(batt_esr_get_time_since_fit_s(&st) > 270000.9f && !st.compensated);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_LOW_EXCITATION) != 0U);
}

static void test_thermal_and_soc_resistance_drift(void) {
	batt_esr_state_t st;
	batt_esr_init(&st);
	const float dt = 0.01f;
	const float seg_r[3] = { 0.12f, 0.06f, 0.14f };

	for (int s = 0; s < 3; s++) {
		float r_seg = seg_r[s];
		for (int k = 0; k < 6000; k++) { // 60 s per thermal/SoC regime
			int p = (k / 150) % 4;
			float ib = (p == 0) ? 35.0f : (p == 2) ? -20.0f : 5.0f;
			batt_esr_step(&st, 48.0f - ib * r_seg, ib, dt);
		}
		ASSERT_TRUE(st.est_valid);
		ASSERT_NEAR(batt_esr_get_learned_resistance(&st), r_seg, 0.02f);
	}
}

static void test_pack_diversity_and_config_independence(void) {
	struct { float v, i, r, tol; } packs[] = {
		{ 14.8f,   3.0f, 0.200f, 0.010f }, // Small 4S 3 A scooter
		{ 46.8f,  35.0f, 0.080f, 0.005f }, // Medium 12S board
		{ 48.0f,  20.0f, 0.600f, 0.025f }, // Cold/aged 12S high-ESR pack (sags 12 V to 36 V!)
		{ 74.0f, 100.0f, 0.025f, 0.003f }, // High-voltage 20S race pack
	};

	for (size_t p = 0; p < sizeof(packs) / sizeof(packs[0]); p++) {
		batt_esr_state_t st;
		batt_esr_init(&st);
		for (int k = 0; k < 3000; k++) {
			float ib = ((k / 120) % 2 == 0) ? packs[p].i : 0.0f;
			batt_esr_step(&st, packs[p].v - ib * packs[p].r, ib, 0.01f);
		}
		ASSERT_TRUE(st.est_valid);
		ASSERT_NEAR(batt_esr_get_learned_resistance(&st), packs[p].r, packs[p].tol);
		if (p == 2) {
			// 20 A * 0.600 Ohm = 12 V sag from 48 V -> 36 V; BATT_ESR_MAX_COMP_FRAC caps delta at +9 V.
			float v_clamped = batt_esr_step(&st, 36.0f, 20.0f, 0.01f);
			ASSERT_NEAR(v_clamped, 45.0f, 0.1f);
			ASSERT_TRUE(st.comp_clamped && (st.status_flags & BATT_ESR_STATUS_COMP_CLAMPED) != 0U);
		}
	}

	// Single-step event + prolonged idle must not lose accuracy or shrink resistance toward 0.
	batt_esr_state_t single;
	batt_esr_init(&single);
	for (int k = 0; k < 200; k++) {
		batt_esr_step(&single, 48.0f, 0.0f, 0.01f);
	}
	for (int k = 0; k < 350; k++) {
		batt_esr_step(&single, 48.0f - 25.0f * 0.08f, 25.0f, 0.01f);
	}
	ASSERT_TRUE(single.est_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&single), 0.080f, 0.005f);
	for (int k = 0; k < 1000; k++) {
		batt_esr_step(&single, 48.0f - 25.0f * 0.08f, 25.0f, 0.01f);
	}
	ASSERT_NEAR(batt_esr_get_learned_resistance(&single), 0.080f, 0.005f);
	ASSERT_TRUE(batt_esr_get_time_since_fit_s(&single) > 8.0f);
}

static void test_startup_reset_override_poor_fit_and_edges(void) {
	batt_esr_state_t st;
	batt_esr_init(&st);

	// Bad scalar calls never crash or turn non-finite.
	ASSERT_NEAR(batt_esr_step(NULL, 48.0f, 10.0f, 0.01f), 48.0f, 1e-5f);
	ASSERT_NEAR(batt_esr_step(NULL, NAN, 10.0f, 0.01f), 0.0f, 1e-5f);
	ASSERT_NEAR(batt_esr_step(&st, 0.0f, 10.0f, 0.01f), 0.0f, 1e-5f);
	ASSERT_TRUE(!st.meas_valid && !st.est_valid);
	ASSERT_NEAR(batt_esr_step(&st, 48.0f, 10.0f, 0.0f), 48.0f, 1e-5f);
	ASSERT_NEAR(batt_esr_step(&st, 48.0f, 10.0f, NAN), 48.0f, 1e-5f);

	// Contradictory physics (voltage rises as load increases): flags poor fit and withholds comp.
	for (int k = 0; k < 2000; k++) {
		float ib = ((k / 100) % 2 == 0) ? 35.0f : 0.0f;
		batt_esr_step(&st, 48.0f + ib * 0.05f, ib, 0.01f);
	}
	ASSERT_TRUE(!st.est_valid && !st.compensated);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_POOR_FIT) != 0U);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st), 0.0f, 1e-6f);

	// Poor fit in the hysteresis band [CONTRA_R2, MIN_R2) keeps prior est_valid, flags
	// POOR_FIT, and persists across subsequent low-excitation idle until a good fit clears it.
	batt_esr_state_t st_hyst;
	batt_esr_init(&st_hyst);
	for (int k = 0; k < 800; k++) {
		float ib = ((k / 100) % 2 == 0) ? 30.0f : 0.0f;
		batt_esr_step(&st_hyst, 48.0f - ib * 0.08f, ib, 0.01f);
	}
	ASSERT_TRUE(st_hyst.est_valid);
	st_hyst.s_ii = 100.0f;
	st_hyst.s_iv = 10.0f;
	st_hyst.s_vv = 4.0f; // R^2 = 100 / 400 = 0.25 in [CONTRA_R2=0.15, MIN_R2=0.40)
	st_hyst.x2_env = 1.0f;
	batt_esr_step(&st_hyst, 48.0f - 0.1f, 1.0f, 0.01f);
	ASSERT_TRUE(st_hyst.est_valid && st_hyst.poor_fit);
	ASSERT_TRUE((st_hyst.status_flags & BATT_ESR_STATUS_POOR_FIT) != 0U);
	for (int k = 0; k < 500; k++) {
		batt_esr_step(&st_hyst, 48.0f, 0.0f, 0.01f);
	}
	ASSERT_TRUE(st_hyst.poor_fit && st_hyst.low_excitation);
	ASSERT_TRUE((st_hyst.status_flags & (BATT_ESR_STATUS_POOR_FIT | BATT_ESR_STATUS_LOW_EXCITATION)) ==
			(BATT_ESR_STATUS_POOR_FIT | BATT_ESR_STATUS_LOW_EXCITATION));
	for (int k = 0; k < 4000; k++) {
		float ib = ((k / 100) % 2 == 0) ? 30.0f : 0.0f;
		batt_esr_step(&st_hyst, 48.0f - ib * 0.08f, ib, 0.01f);
	}
	ASSERT_TRUE(st_hyst.est_valid && !st_hyst.poor_fit);
	ASSERT_TRUE((st_hyst.status_flags & BATT_ESR_STATUS_POOR_FIT) == 0U);

	// Override policy sanitization, clamping (25% of V_in), 0 V floor, FLT_MAX, and reset.
	batt_esr_set_override(&st, true, -1.0f);
	ASSERT_NEAR(batt_esr_get_override_resistance(&st), 0.0f, 1e-6f);
	batt_esr_set_override(&st, true, NAN);
	ASSERT_NEAR(batt_esr_get_override_resistance(&st), 0.0f, 1e-6f);
	batt_esr_set_override(&st, true, -0.0f);
	ASSERT_TRUE(!signbit(batt_esr_get_override_resistance(&st)));
	batt_esr_set_override(&st, true, 0.5f);
	ASSERT_NEAR(batt_esr_compensate(&st, 40.0f, 100.0f), 50.0f, 1e-4f);  // +25% clamp
	ASSERT_NEAR(batt_esr_compensate(&st, 40.0f, -100.0f), 30.0f, 1e-4f); // -25% clamp
	ASSERT_NEAR(batt_esr_compensate(&st, FLT_MAX, 50.0f), FLT_MAX, 1.0f);
	ASSERT_NEAR(batt_esr_compensate(&st, FLT_MAX, FLT_MAX), FLT_MAX, 1.0f);

	// Clamping observability when override exceeds r_max(v_in).
	batt_esr_state_t st_clamp;
	batt_esr_init(&st_clamp);
	batt_esr_set_override(&st_clamp, true, 3.0f);
	batt_esr_step(&st_clamp, 48.0f, 1.0f, 0.01f);
	ASSERT_TRUE(st_clamp.comp_clamped && (st_clamp.status_flags & BATT_ESR_STATUS_COMP_CLAMPED) != 0U);

	// Sustained discharge preserves full compensation when within plausibility ceiling (24 V, 5 A, 560 mOhm).
	batt_esr_state_t st_sustained;
	batt_esr_init(&st_sustained);
	batt_esr_set_override(&st_sustained, true, 0.56f);
	float v_sust_comp = 0.0f;
	for (int k = 0; k < 1000; k++) {
		v_sust_comp = batt_esr_step(&st_sustained, 21.2f, 5.0f, 0.01f);
	}
	ASSERT_NEAR(v_sust_comp, 24.0f, 0.05f);
	ASSERT_TRUE(!st_sustained.comp_clamped);

	// Physically implausible fitted slope (> r_max) is rejected instead of claiming confident clamped ESR.
	batt_esr_state_t st_implaus;
	batt_esr_init(&st_implaus);
	for (int k = 0; k < 2000; k++) {
		float ib = ((k / 100) % 2 == 0) ? 2.0f : 0.0f;
		batt_esr_step(&st_implaus, 48.0f - ib * 3.0f, ib, 0.01f);
	}
	ASSERT_TRUE(!st_implaus.est_valid && !st_implaus.compensated);
	ASSERT_TRUE((st_implaus.status_flags & BATT_ESR_STATUS_POOR_FIT) != 0U);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_implaus), 0.0f, 1e-6f);

	batt_esr_reset(&st);
	ASSERT_TRUE(st.override_enabled);
	ASSERT_NEAR(batt_esr_get_override_resistance(&st), 0.5f, 1e-6f);
	ASSERT_NEAR(batt_esr_get_usable_resistance(&st, 48.0f), 0.5f, 1e-6f);
	batt_esr_set_override(&st, false, 0.0f);
	ASSERT_NEAR(batt_esr_get_override_resistance(&st), 0.0f, 1e-6f);
}

static void test_display_voltage_selection(void) {
	batt_esr_state_t st;
	batt_esr_init(&st);
	batt_esr_step(&st, 42.0f, 20.0f, 0.01f);
	float display = batt_esr_display_voltage_step(&st, 0.0f, 0.25f);
	ASSERT_NEAR(display, 42.0f, 1e-5f);

	// Enabling compensation and losing current both feed the same display filter.
	batt_esr_set_override(&st, true, 0.3f);
	batt_esr_step(&st, 42.0f, 20.0f, 0.01f);
	display = batt_esr_display_voltage_step(&st, display, 0.25f);
	ASSERT_NEAR(display, 43.5f, 1e-5f);
	batt_esr_step(&st, 41.5f, NAN, 0.01f);
	ASSERT_TRUE(st.v_valid && !st.i_valid && !st.meas_valid && !st.compensated);
	display = batt_esr_display_voltage_step(&st, display, 0.25f);
	ASSERT_NEAR(display, 43.0f, 1e-5f);
	for (int k = 0; k < 100; k++) {
		batt_esr_step(&st, 40.0f, NAN, 0.01f);
		display = batt_esr_display_voltage_step(&st, display, 0.25f);
	}
	ASSERT_NEAR(display, 40.0f, 1e-4f);
	batt_esr_step(&st, 40.0f, 20.0f, 0.01f);
	display = batt_esr_display_voltage_step(&st, display, 0.25f);
	ASSERT_NEAR(display, 41.5f, 1e-4f);

	// Let the CAN discontinuity holdoff expire so the outlier reaches EWLS.
	for (int k = 0; k < 100; k++) {
		batt_esr_step(&st, 40.0f, 20.0f, 0.01f);
	}
	ASSERT_TRUE(st.holdoff_s == 0.0f);
	// A rejected finite pair must hold even though v_comp contains terminal voltage.
	batt_esr_step(&st, 1.0e22f, 20.0f, 0.01f);
	ASSERT_TRUE(st.v_valid && st.i_valid && !st.meas_valid);
	ASSERT_NEAR(batt_esr_display_voltage_step(&st, display, 0.25f), display, 1e-6f);
	batt_esr_step(&st, 50.0f, 1.0e22f, 0.01f);
	ASSERT_TRUE(st.v_valid && !st.i_valid && !st.meas_valid);
	ASSERT_NEAR(batt_esr_display_voltage_step(&st, display, 0.25f), display, 1e-6f);
	batt_esr_step(&st, NAN, 20.0f, 0.01f);
	ASSERT_NEAR(batt_esr_display_voltage_step(&st, display, 0.25f), display, 1e-6f);

	// A new pack can seed from voltage alone, including with compensation disabled.
	batt_esr_init(&st);
	ASSERT_NEAR(batt_esr_display_voltage_step(&st, 0.0f, 0.25f), 0.0f, 1e-6f);
	batt_esr_set_override(&st, true, 0.0f);
	batt_esr_step(&st, 51.0f, NAN, 0.01f);
	ASSERT_NEAR(batt_esr_display_voltage_step(&st, 0.0f, 0.25f), 51.0f, 1e-6f);
}

static void test_overflow_asymmetric_excitation_and_gain_error(void) {
	// 1) Finite outlier large enough to overflow sufficient statistics resets regression state cleanly.
	batt_esr_state_t st_ovf;
	batt_esr_init(&st_ovf);
	batt_esr_step(&st_ovf, 48.0f, 0.0f, 0.01f);
	batt_esr_step(&st_ovf, 48.0f, 1.0e22f, 0.01f);
	ASSERT_TRUE(!st_ovf.filter_valid && st_ovf.poor_fit);
	ASSERT_TRUE(isfinite(st_ovf.s_ii) && isfinite(st_ovf.s_iv) && isfinite(st_ovf.s_vv));
	for (int k = 0; k < 2000; k++) {
		float ib = ((k / 120) % 2 == 0) ? 30.0f : 0.0f;
		batt_esr_step(&st_ovf, 48.0f - ib * 0.08f, ib, 0.01f);
	}
	ASSERT_TRUE(st_ovf.est_valid && !st_ovf.poor_fit);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_ovf), 0.08f, 0.005f);

	// 2) Asymmetric high-to-low excitation: 40 A cold pulses (120 mOhm) followed by 5 A warm pulses (60 mOhm).
	// High historical I^2 weight slows adaptation well past 30 s (~125 s equal-weight crossover).
	batt_esr_state_t st_asym;
	batt_esr_init(&st_asym);
	for (int k = 0; k < 6000; k++) {
		float ib = ((k / 120) % 2 == 0) ? 40.0f : 0.0f;
		batt_esr_step(&st_asym, 48.0f - ib * 0.12f, ib, 0.01f);
	}
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_asym), 0.12f, 0.005f);
	for (int k = 0; k < 3000; k++) { // 30 s at 5 A is still heavily weighted toward old 120 mOhm
		float ib = ((k / 120) % 2 == 0) ? 5.0f : 0.0f;
		batt_esr_step(&st_asym, 48.0f - ib * 0.06f, ib, 0.01f);
	}
	ASSERT_TRUE(batt_esr_get_learned_resistance(&st_asym) > 0.105f);
	for (int k = 0; k < 21000; k++) { // 240 s total at 5 A allows new excitation to dominate
		float ib = ((k / 120) % 2 == 0) ? 5.0f : 0.0f;
		batt_esr_step(&st_asym, 48.0f - ib * 0.06f, ib, 0.01f);
	}
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_asym), 0.06f, 0.005f);

	// 3) Identifiability limit under systematic current gain scaling (I_meas = 0.8 * I_true):
	// EWLS learns R_true / 0.8 with R^2 > 0.99 while sag compensation cancels gain error.
	batt_esr_state_t st_gain;
	batt_esr_init(&st_gain);
	const float r_true = 0.08f;
	const float k_gain = 0.8f;
	float v_comp = 0.0f;
	for (int k = 0; k < 2000; k++) {
		float i_true = ((k / 120) % 2 == 0) ? 30.0f : 0.0f;
		v_comp = batt_esr_step(&st_gain, 48.0f - i_true * r_true, i_true * k_gain, 0.01f);
	}
	ASSERT_TRUE(st_gain.est_valid && batt_esr_get_r_squared(&st_gain) > 0.99f);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&st_gain), r_true / k_gain, 0.004f);
	ASSERT_NEAR(batt_esr_step(&st_gain, 48.0f - 30.0f * r_true, 30.0f * k_gain, 0.01f), 48.0f, 0.1f);
	(void)v_comp;
}

static void test_esr_can_mode_and_discontinuity_holdoff(void) {
	batt_esr_state_t esr;
	batt_esr_init(&esr);
	esr.r_ohm = 0.12f;
	esr.est_valid = true;
	esr.filter_valid = true;
	esr.v_fast = 54.0f;
	esr.v_slow = 54.0f;
	esr.i_fast = 30.0f;
	esr.i_slow = 30.0f;

	// CAN peer disappears (i_batt jumps 30 A -> 0 A without V_in change): holdoff
	// suppresses adaptation even across a large current excursion, then resumes afterward.
	batt_esr_notify_discontinuity(&esr);
	for (int i = 0; i < 45; i++) {
		batt_esr_step_can(&esr, 54.0f, 30.0f, 0.01f, true);
	}
	ASSERT_NEAR(esr.r_ohm, 0.12f, 1e-6f);
	ASSERT_TRUE(esr.update_count == 0U);

	for (int i = 0; i < 15; i++) {
		batt_esr_step_can(&esr, 54.0f, 0.0f, 0.01f, true);
	}
	for (int cyc = 0; cyc < 3; cyc++) {
		for (int i = 0; i < 150; i++) {
			batt_esr_step_can(&esr, 54.0f - 30.0f * 0.12f, 30.0f, 0.01f, true);
		}
		for (int i = 0; i < 150; i++) {
			batt_esr_step_can(&esr, 54.0f, 0.0f, 0.01f, true);
		}
	}
	ASSERT_TRUE(esr.update_count > 0U && esr.est_valid);
	ASSERT_NEAR(esr.r_ohm, 0.12f, 0.02f);

	// Dual-rate CAN mode learns cleanly from 100 Hz steps.
	batt_esr_state_t esr_can;
	batt_esr_init(&esr_can);
	const float r_true = 0.08f;
	const float v_ocv = 48.0f;
	for (int cyc = 0; cyc < 10; cyc++) {
		for (int k = 0; k < 150; k++) {
			batt_esr_step_can(&esr_can, v_ocv - 30.0f * r_true, 30.0f, 0.01f, true);
		}
		for (int k = 0; k < 150; k++) {
			batt_esr_step_can(&esr_can, v_ocv, 0.0f, 0.01f, true);
		}
	}
	ASSERT_TRUE(esr_can.est_valid);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&esr_can), r_true, 0.01f);
}

static void test_ctrl_invalidation_vs_newer_override(void) {
	batt_esr_state_t esr;
	batt_esr_init(&esr);
	batt_esr_ctrl_sync_t timer_ctrl = {0};
	batt_esr_ctrl_sync_t published = {0};

	// Pack config change followed by a newer override BEFORE timer consumes the snapshot:
	// production helper must invalidate old pack state AND preserve the newer override.
	published.override_enabled = false;
	published.r_override_ohm = 0.0f;
	published.invalidate_gen++;
	published.override_enabled = true;
	published.r_override_ohm = 0.06f;
	published.override_gen++;
	batt_esr_apply_ctrl(&esr, &timer_ctrl, &published);
	ASSERT_TRUE(esr.override_enabled);
	ASSERT_NEAR(batt_esr_get_override_resistance(&esr), 0.06f, 1e-6f);

	// Subsequent pack config change without a newer override clears override.
	published.override_enabled = false;
	published.r_override_ohm = 0.0f;
	published.invalidate_gen++;
	batt_esr_apply_ctrl(&esr, &timer_ctrl, &published);
	ASSERT_TRUE(!esr.override_enabled);
	ASSERT_NEAR(batt_esr_get_override_resistance(&esr), 0.0f, 1e-6f);

	// Temporary telemetry dropout preserves learned resistance across discontinuity holdoff,
	// whereas explicit reset clears learned resistance and est_valid.
	batt_esr_init(&esr);
	batt_esr_step(&esr, 48.0f, 0.0f, 0.01f);
	for (int c = 0; c < 4; c++) {
		for (int i = 0; i < 100; i++) {
			batt_esr_step(&esr, 48.0f - 2.4f, 30.0f, 0.01f);
		}
		for (int i = 0; i < 100; i++) {
			batt_esr_step(&esr, 48.0f, 0.0f, 0.01f);
		}
	}
	float learned = batt_esr_get_learned_resistance(&esr);
	ASSERT_TRUE(esr.est_valid && learned > 0.05f && batt_esr_get_r_squared(&esr) > 0.8f);
	batt_esr_notify_discontinuity(&esr);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&esr), learned, 1e-6f);
	ASSERT_TRUE(esr.est_valid);
	batt_esr_reset(&esr);
	ASSERT_NEAR(batt_esr_get_learned_resistance(&esr), 0.0f, 1e-6f);
	ASSERT_TRUE(!esr.est_valid);
}

static void test_chemistry_policies(void) {
	ASSERT_TRUE(batt_soc_chemistry_policy(BATTERY_TYPE_LIION_3_0__4_2) == BATT_SOC_POLICY_FULL_HYBRID);
	ASSERT_TRUE(batt_soc_chemistry_policy(BATTERY_TYPE_LIIRON_2_6__3_6) == BATT_SOC_POLICY_KNEE_ONLY);
	ASSERT_TRUE(batt_soc_chemistry_policy(BATTERY_TYPE_LEAD_ACID) == BATT_SOC_POLICY_VOLTAGE_ONLY);
	ASSERT_TRUE(batt_soc_chemistry_policy((BATTERY_TYPE)99) == BATT_SOC_POLICY_VOLTAGE_ONLY);
}

static void test_coulomb_boot_settle_and_sag_immunity(void) {
	batt_soc_state_t st;
	batt_soc_init(&st);

	const BATTERY_TYPE type = BATTERY_TYPE_LIION_3_0__4_2;
	const int cells = 12;
	const float ah = 10.0f; // 8.5 Ah usable

	// During the 1.5 s boot settle window, initialized stays false and get_level falls back to voltage.
	for (int i = 0; i < 14; i++) {
		batt_soc_step(&st, type, cells, ah, 46.8f, 0.0f, 0.0f, 0.1f, 45);
		ASSERT_TRUE(!st.initialized);
	}
	float wh = 0.0f;
	const float fallback = batt_soc_get_level(&st, type, cells, ah, 46.8f, &wh);
	ASSERT_NEAR(fallback, batt_soc_voltage_level(type, cells, ah, 46.8f, NULL), 1e-5f);

	// Crossing 1.5 s locks initialized state at the settled OCV (~72.4% at 3.90 V/cell).
	batt_soc_step(&st, type, cells, ah, 46.8f, 0.0f, 0.0f, 0.1f, 45);
	ASSERT_TRUE(st.initialized);
	const float soc0 = batt_soc_ocv_to_soc(type, 46.8f / 12.0f);
	ASSERT_NEAR(st.soc, soc0, 1e-4f);

	// Sustained discharge under heavy voltage sag (38 V): Coulomb SoC drops only by delta_ah_net.
	const float d_ah = 0.01f;
	for (int i = 0; i < 100; i++) {
		batt_soc_step(&st, type, cells, ah, 38.0f, 36.0f, d_ah, 0.1f, 45);
	}
	const float expected_ah = soc0 * 8.5f - 1.0f;
	const float expected_soc = expected_ah / 8.5f;
	const float lvl = batt_soc_get_level(&st, type, cells, ah, 38.0f, &wh);
	// Wh-weighted level must match voltage_level at equivalent OCV, even under voltage sag.
	float equiv_v_low = 3.2f;
	float equiv_v_high = 4.2f;
	for (int i = 0; i < 32; i++) {
		const float mid_v = (equiv_v_low + equiv_v_high) * 0.5f;
		if (batt_soc_ocv_to_soc(type, mid_v) < expected_soc) {
			equiv_v_low = mid_v;
		} else {
			equiv_v_high = mid_v;
		}
	}
	const float equiv_v_pack = ((equiv_v_low + equiv_v_high) * 0.5f) * (float)cells;
	float expected_wh = 0.0f;
	const float expected_lvl = batt_soc_voltage_level(type, cells, ah, equiv_v_pack, &expected_wh);
	ASSERT_NEAR(lvl, expected_lvl, 1e-4f);
	ASSERT_NEAR(wh, expected_wh, 0.1f);

	// Regen clamps cleanly at 1.0 and 0.0.
	batt_soc_step(&st, type, cells, ah, 51.0f, -20.0f, -20.0f, 0.1f, 45);
	ASSERT_NEAR(batt_soc_get_level(&st, type, cells, ah, 51.0f, &wh), 1.0f, 1e-5f);
	ASSERT_NEAR(wh, 8.5f * 3.7f * (float)cells, 0.1f);

	batt_soc_step(&st, type, cells, ah, 36.0f, 50.0f, 50.0f, 0.1f, 45);
	ASSERT_NEAR(batt_soc_get_level(&st, type, cells, ah, 36.0f, &wh), 0.0f, 1e-5f);
	ASSERT_NEAR(wh, 0.0f, 1e-5f);
}

static void test_coulomb_fallbacks_and_live_edits(void) {
	batt_soc_state_t st;
	batt_soc_init(&st);

	// Lead-Acid and zero capacity stay uninitialized and fall back to voltage level.
	batt_soc_step(&st, BATTERY_TYPE_LEAD_ACID, 6, 10.0f, 13.38f, 0.0f, 0.0f, 2.0f, 45);
	ASSERT_TRUE(!st.initialized);
	float wh = 0.0f;
	ASSERT_NEAR(batt_soc_get_level(&st, BATTERY_TYPE_LEAD_ACID, 6, 10.0f, 13.38f, &wh),
			batt_soc_voltage_level(BATTERY_TYPE_LEAD_ACID, 6, 10.0f, 13.38f, NULL), 1e-5f);

	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 0.0f, 46.8f, 0.0f, 0.0f, 2.0f, 45);
	ASSERT_TRUE(!st.initialized);
	ASSERT_NEAR(batt_soc_get_level(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 0.0f, 46.8f, &wh),
			batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 12, 0.0f, 46.8f, NULL), 1e-5f);
	ASSERT_NEAR(wh, 0.0f, 1e-5f);

	// Settle at 12S 10 Ah, manually calibrate to 60%, then change Ah -> 20 Ah: SoC stays 60%.
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 48.0f, 0.0f, 0.0f, 2.0f, 45);
	ASSERT_TRUE(st.initialized);
	batt_soc_set_soc(&st, 0.60f);
	ASSERT_NEAR(st.ah_left, 0.60f * 8.5f, 1e-4f);

	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f, 48.0f, 0.0f, 0.0f, 0.1f, 45);
	ASSERT_NEAR(st.soc, 0.60f, 1e-4f);
	ASSERT_NEAR(st.ah_left, 0.60f * 17.0f, 1e-4f);

	// Change cell count live (12S -> 15S at 60 V): re-anchors from 4.0 V/cell OCV (~83.3%).
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 15, 20.0f, 60.0f, 0.0f, 0.0f, 0.1f, 45);
	ASSERT_NEAR(st.soc, batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 4.0f), 1e-4f);

	// Reset clears state back to unsettled fallback.
	batt_soc_reset(&st);
	ASSERT_TRUE(!st.initialized);

	// Load during boot settle keeps the initial unloaded OCV anchor and integrates delta_ah_net.
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 48.0f, 0.0f, 0.0f, 0.3f, 45);
	const float anchor_soc = batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 4.0f);
	for (int i = 0; i < 12; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 42.0f, 30.0f, 0.05f, 0.1f, 45);
	}
	ASSERT_TRUE(st.initialized);
	ASSERT_NEAR(st.ah_left, anchor_soc * 8.5f - 0.60f, 1e-4f);

	// Unknown current (NAN, e.g. STATUS_2-only CAN peer) must not overwrite an
	// established boot anchor with loaded voltage or skip delta_ah_net.
	batt_soc_reset(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 48.0f, 0.0f, 0.0f, 0.3f, 45);
	for (int i = 0; i < 12; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 42.0f, NAN, 0.05f, 0.1f, 45);
	}
	ASSERT_TRUE(st.initialized);
	ASSERT_NEAR(st.ah_left, anchor_soc * 8.5f - 0.60f, 1e-4f);

	// -0.0f normalization via batt_soc_set_soc and clamp_unit.
	batt_soc_set_soc(&st, -0.0f);
	const float zero_lvl = batt_soc_get_level(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 48.0f, &wh);
	ASSERT_TRUE(!signbit(zero_lvl));
	ASSERT_TRUE(!signbit(wh));
}

static void test_coulomb_100hz_large_pack_kahan_precision(void) {
	batt_soc_state_t st;
	batt_soc_init(&st);

	// 100 Ah LiFePO4 pack settled at 100%, then 1.0 A steady drain at 100 Hz
	// (2.778e-6 Ah/tick < half binary32 ULP at 100 Ah) for 1 hour = 1.0 Ah.
	batt_soc_step(&st, BATTERY_TYPE_LIIRON_2_6__3_6, 16, 100.0f, 16.0f * 3.6f, 0.0f, 0.0f, 1.6f, 45);
	batt_soc_set_soc(&st, 1.0f);
	const float d_ah_1a = 1.0f * 0.01f / 3600.0f;
	for (int i = 0; i < 360000; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIIRON_2_6__3_6, 16, 100.0f, 16.0f * 3.30f,
				1.0f, d_ah_1a, 0.01f, 45);
	}
	ASSERT_NEAR(st.ah_left, 99.0f, 1e-3f);
	ASSERT_NEAR(st.soc, 0.99f, 1e-4f);

	// Steady 1.0 A regen at 100 Hz for 1 hour returns cleanly to 100.0 Ah.
	for (int i = 0; i < 360000; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIIRON_2_6__3_6, 16, 100.0f, 16.0f * 3.30f,
				-1.0f, -d_ah_1a, 0.01f, 45);
	}
	ASSERT_NEAR(st.ah_left, 100.0f, 1e-3f);
	ASSERT_NEAR(st.soc, 1.0f, 1e-4f);

	// 50 Ah pack at 0.5 A over 1 hour = 0.5 Ah (must not stall at sub-ULP steps).
	batt_soc_reset(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIIRON_2_6__3_6, 16, 50.0f, 16.0f * 3.6f, 0.0f, 0.0f, 1.6f, 45);
	batt_soc_set_soc(&st, 1.0f);
	const float d_ah_05a = 0.5f * 0.01f / 3600.0f;
	for (int i = 0; i < 360000; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIIRON_2_6__3_6, 16, 50.0f, 16.0f * 3.30f,
				0.5f, d_ah_05a, 0.01f, 45);
	}
	ASSERT_NEAR(st.ah_left, 49.5f, 1e-3f);
}

static void test_coulomb_wh_energy_parity_and_monotonicity(void) {
	batt_soc_state_t st;
	batt_soc_init(&st);

	// Li-Ion parity against voltage_level across 0%, 50%, 100% OCV points and capacity edits.
	const BATTERY_TYPE liion = BATTERY_TYPE_LIION_3_0__4_2;
	const int li_cells = 12;
	const float li_ah = 10.0f;
	batt_soc_step(&st, liion, li_cells, li_ah, 48.0f, 0.0f, 0.0f, 2.0f, 45);
	ASSERT_TRUE(st.initialized);

	const float li_sample_v[] = { 3.20f, 3.60f, 3.70f, 3.90f, 4.20f };
	for (size_t i = 0; i < sizeof(li_sample_v) / sizeof(li_sample_v[0]); i++) {
		const float v_pack = li_sample_v[i] * (float)li_cells;
		const float soc = batt_soc_ocv_to_soc(liion, li_sample_v[i]);
		batt_soc_set_soc(&st, soc);
		float wh_c = -1.0f;
		float wh_v = -1.0f;
		const float lvl_c = batt_soc_get_level(&st, liion, li_cells, li_ah, 36.0f, &wh_c);
		const float lvl_v = batt_soc_voltage_level(liion, li_cells, li_ah, v_pack, &wh_v);
		ASSERT_NEAR(lvl_c, lvl_v, 1e-4f);
		ASSERT_NEAR(wh_c, wh_v, 0.05f);
	}

	// Passing an updated si_battery_ah before batt_soc_step() rescales wh_left immediately.
	batt_soc_set_soc(&st, 0.50f);
	float wh_old = 0.0f;
	float wh_new = 0.0f;
	const float lvl_old = batt_soc_get_level(&st, liion, li_cells, li_ah, 36.0f, &wh_old);
	const float lvl_new = batt_soc_get_level(&st, liion, li_cells, 20.0f, 36.0f, &wh_new);
	ASSERT_NEAR(lvl_new, lvl_old, 1e-5f);
	ASSERT_NEAR(wh_new, wh_old * 2.0f, 0.05f);

	// Strict monotonicity of batt_soc_get_level() across soc in [0, 1] for both Li-Ion and LiFePO4.
	float prev_lvl = -1.0f;
	float prev_wh = -1.0f;
	for (int k = 0; k <= 100; k++) {
		const float s = (float)k * 0.01f;
		batt_soc_set_soc(&st, s);
		float wh_k = 0.0f;
		const float lvl_k = batt_soc_get_level(&st, liion, li_cells, li_ah, 36.0f, &wh_k);
		ASSERT_TRUE(lvl_k > prev_lvl);
		ASSERT_TRUE(wh_k > prev_wh);
		prev_lvl = lvl_k;
		prev_wh = wh_k;
	}

	// LiFePO4 parity including the 2.60-2.80 V low segment (clamped to 2.8 V Wh floor).
	batt_soc_reset(&st);
	const BATTERY_TYPE lfp = BATTERY_TYPE_LIIRON_2_6__3_6;
	const int lfp_cells = 16;
	const float lfp_ah = 10.0f;
	batt_soc_step(&st, lfp, lfp_cells, lfp_ah, 3.60f * (float)lfp_cells, 0.0f, 0.0f, 2.0f, 45);
	ASSERT_TRUE(st.initialized);

	const float lfp_sample_v[] = { 2.60f, 2.70f, 2.80f, 3.30f, 3.60f };
	for (size_t i = 0; i < sizeof(lfp_sample_v) / sizeof(lfp_sample_v[0]); i++) {
		const float v_pack = lfp_sample_v[i] * (float)lfp_cells;
		const float soc = batt_soc_ocv_to_soc(lfp, lfp_sample_v[i]);
		batt_soc_set_soc(&st, soc);
		float wh_c = -1.0f;
		float wh_v = -1.0f;
		const float lvl_c = batt_soc_get_level(&st, lfp, lfp_cells, lfp_ah, 40.0f, &wh_c);
		const float lvl_v = batt_soc_voltage_level(lfp, lfp_cells, lfp_ah, v_pack, &wh_v);
		ASSERT_NEAR(lvl_c, lvl_v, 1e-4f);
		ASSERT_NEAR(wh_c, wh_v, 0.05f);
	}

	prev_lvl = -1.0f;
	prev_wh = -1.0f;
	for (int k = 0; k <= 100; k++) {
		const float s = (float)k * 0.01f;
		batt_soc_set_soc(&st, s);
		float wh_k = 0.0f;
		const float lvl_k = batt_soc_get_level(&st, lfp, lfp_cells, lfp_ah, 40.0f, &wh_k);
		ASSERT_TRUE(lvl_k > prev_lvl);
		ASSERT_TRUE(wh_k > prev_wh);
		prev_lvl = lvl_k;
		prev_wh = wh_k;
	}
}

static void test_coulomb_rest_dwell_and_liion_drift(void) {
	batt_soc_state_t st;
	batt_soc_init(&st);

	const BATTERY_TYPE type = BATTERY_TYPE_LIION_3_0__4_2;
	const int cells = 12;
	const float ah = 10.0f;
	const float v_rest = 12.0f * 4.0f; // ~83.3%
	const float soc_ocv = batt_soc_ocv_to_soc(type, 4.0f);

	batt_soc_step(&st, type, cells, ah, v_rest, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&st, 0.50f);

	// 10 s idle (< 12 s dwell): no OCV drift blending yet.
	for (int i = 0; i < 100; i++) {
		batt_soc_step(&st, type, cells, ah, v_rest, 0.1f, 0.0f, 0.1f, 45);
	}
	ASSERT_NEAR(st.soc, 0.50f, 1e-4f);

	// Current pulse >= 0.5 A resets dwell timer, so another 10 s idle still holds 0.50.
	batt_soc_step(&st, type, cells, ah, v_rest - 1.0f, 2.0f, 0.0f, 0.1f, 45);
	ASSERT_NEAR(st.rest_time_s, 0.0f, 1e-5f);
	for (int i = 0; i < 100; i++) {
		batt_soc_step(&st, type, cells, ah, v_rest, 0.0f, 0.0f, 0.1f, 45);
	}
	ASSERT_NEAR(st.soc, 0.50f, 1e-4f);

	// Higher m_batt_filter_const pulls slower than lower m_batt_filter_const after dwell.
	batt_soc_state_t st_fast = st;
	batt_soc_state_t st_slow = st;
	for (int i = 0; i < 300; i++) {
		batt_soc_step(&st_fast, type, cells, ah, v_rest, 0.0f, 0.0f, 0.1f, 15);
		batt_soc_step(&st_slow, type, cells, ah, v_rest, 0.0f, 0.0f, 0.1f, 90);
	}
	ASSERT_TRUE(st_fast.soc > st_slow.soc);
	ASSERT_TRUE(st_slow.soc > 0.52f);

	// Sustained rest converges cleanly toward soc_ocv.
	for (int i = 0; i < 6000; i++) {
		batt_soc_step(&st_fast, type, cells, ah, v_rest, 0.0f, 0.0f, 0.1f, 45);
	}
	ASSERT_NEAR(st_fast.soc, soc_ocv, 0.01f);
}

static void test_coulomb_lifepo4_plateau_and_ext_charger(void) {
	batt_soc_state_t st;
	batt_soc_init(&st);

	const BATTERY_TYPE type = BATTERY_TYPE_LIIRON_2_6__3_6;
	const int cells = 16;
	const float ah = 20.0f;

	// Settle at 3.28 V/cell (inside 3.10-3.40 V plateau), override to 75% (well above 40% OCV).
	batt_soc_step(&st, type, cells, ah, 16.0f * 3.28f, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&st, 0.75f);

	// Long rest inside plateau: LiFePO4 SoC must stay flat at 75%.
	for (int i = 0; i < 1200; i++) {
		batt_soc_step(&st, type, cells, ah, 16.0f * 3.28f, 0.0f, 0.0f, 0.1f, 15);
	}
	ASSERT_NEAR(st.soc, 0.75f, 1e-4f);

	// Resting above top knee (> 3.40 V/cell) corrects upward toward OCV.
	for (int i = 0; i < 600; i++) {
		batt_soc_step(&st, type, cells, ah, 16.0f * 3.55f, 0.0f, 0.0f, 0.1f, 15);
	}
	ASSERT_TRUE(st.soc > 0.85f);

	// Resting below bottom knee (< 3.10 V/cell) corrects downward toward OCV.
	batt_soc_set_soc(&st, 0.40f);
	for (int i = 0; i < 600; i++) {
		batt_soc_step(&st, type, cells, ah, 16.0f * 2.95f, 0.0f, 0.0f, 0.1f, 15);
	}
	ASSERT_TRUE(st.soc < 0.30f);

	// Powered-on external charger recovery on Li-Ion: rising bus voltage with |I_batt| ~ 0 recovers rapidly.
	batt_soc_init(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, 15.0f * 3.55f, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&st, 0.25f);
	for (int i = 0; i < 900; i++) {
		float v_chg = 15.0f * (3.55f + 0.60f * ((float)(i + 1) / 900.0f)); // 3.55 -> 4.15 V/cell over 90 s
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, v_chg, 0.0f, 0.0f, 0.1f, 45);
	}
	ASSERT_TRUE(st.soc > 0.80f);

	// Brief 1 s regen pulse followed by coasting (0 A) must not false-trigger charger recovery.
	batt_soc_init(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.90f, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&st, 0.659f);
	for (int i = 0; i < 10; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 4.15f, -30.0f, 0.0f, 0.1f, 45);
	}
	for (int i = 0; i < 40; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.90f, 0.0f, 0.0f, 0.1f, 45);
	}
	ASSERT_NEAR(st.soc, 0.659f, 1e-4f);

	// Brief 3 s load rebound followed by flat coasting (filter tail must not engage charger recovery).
	batt_soc_init(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.80f, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&st, 0.50f);
	for (int i = 0; i < 30; i++) {
		float v_reb = 12.0f * (3.80f + 0.15f * ((float)(i + 1) / 30.0f));
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, v_reb, 0.0f, 0.0f, 0.1f, 45);
	}
	for (int i = 0; i < 80; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.95f, 0.0f, 0.0f, 0.1f, 45);
	}
	ASSERT_NEAR(st.soc, 0.50f, 1e-4f);

	// 100 mV/cell step rebound held flat for 8 s at 100 Hz must not engage charger recovery.
	batt_soc_init(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.85f, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&st, 0.50f);
	for (int i = 0; i < 800; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.95f, 0.0f, 0.0f, 0.01f, 45);
	}
	ASSERT_NEAR(st.soc, 0.50f, 1e-4f);

	// 100 Hz charger ramp with +/- 2 mV/cell tick-to-tick ADC noise still triggers recovery.
	batt_soc_init(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, 15.0f * 3.55f, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&st, 0.25f);
	for (int i = 0; i < 9000; i++) {
		float noise = ((i % 2) == 0 ? 0.002f : -0.002f);
		float v_chg = 15.0f * (3.55f + 0.60f * ((float)(i + 1) / 9000.0f) + noise);
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f, v_chg, 0.0f, 0.0f, 0.01f, 45);
	}
	ASSERT_TRUE(st.soc > 0.80f);

	// Voltage filter stays tracking across a temporary NAN current gap.
	batt_soc_init(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.60f, 0.0f, 0.0f, 2.0f, 45);
	for (int i = 0; i < 500; i++) {
		batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 4.00f, NAN, 0.0f, 0.01f, 45);
	}
	ASSERT_TRUE(st.v_filt_valid);
	ASSERT_TRUE(st.v_cell_filt > 3.95f);

	// Non-finite v_in during loaded boot settle invalidates stale pre-gap v_cell_filt.
	batt_soc_init(&st);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 4.00f, 0.0f, 0.0f, 0.2f, 45);
	ASSERT_TRUE(st.v_filt_valid);
	batt_soc_step(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, NAN, 10.0f, 0.01f, 0.1f, 45);
	ASSERT_TRUE(!st.v_filt_valid);
}

static void test_coulomb_rest_dvdt_rebound_immunity(void) {
	// Tighter batt_soc rest dv/dt (0.5 mV/s) prevents 1.0 mV/s rebound from pulling Coulomb SoC at 15 s.
	batt_soc_state_t soc_st;
	batt_soc_init(&soc_st);
	batt_soc_step(&soc_st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, 12.0f * 3.80f, 0.0f, 0.0f, 2.0f, 45);
	batt_soc_set_soc(&soc_st, 0.70f);
	for (int t = 0; t < 200; t++) {
		const float v = 12.0f * (3.60f + 0.001f * (float)t * 0.1f); // +1.0 mV/cell/s rebound
		batt_soc_step(&soc_st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f, v, 0.0f, 0.0f, 0.1f, 15);
	}
	ASSERT_NEAR(soc_st.soc, 0.70f, 1e-4f);
}

static float synth_curve_q_rem(const float q_true[BATT_OCV_LEARN_BINS], float v_cell) {
	if (v_cell <= BATT_OCV_LEARN_LIION_VMIN_CELL) {
		return 0.0f;
	}
	if (v_cell >= BATT_OCV_LEARN_LIION_VMAX_CELL) {
		float tot = 0.0f;
		for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
			tot += q_true[i];
		}
		return tot;
	}
	const float dv = (BATT_OCV_LEARN_LIION_VMAX_CELL - BATT_OCV_LEARN_LIION_VMIN_CELL) /
			(float)BATT_OCV_LEARN_BINS;
	float q = 0.0f;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float b0 = BATT_OCV_LEARN_LIION_VMIN_CELL + (float)i * dv;
		const float b1 = b0 + dv;
		if (v_cell >= b1) {
			q += q_true[i];
		} else if (v_cell > b0) {
			q += q_true[i] * ((v_cell - b0) / dv);
			break;
		}
	}
	return q;
}

static float synth_curve_soc(const float q_true[BATT_OCV_LEARN_BINS], float v_cell) {
	float tot = 0.0f;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		tot += q_true[i];
	}
	return (tot > 0.0f) ? (synth_curve_q_rem(q_true, v_cell) / tot) : 0.0f;
}

static void test_ocv_learn_chemistry_and_prior_day0(void) {
	ASSERT_TRUE(sizeof(batt_ocv_learn_state_t) <= 240);
	ASSERT_TRUE(batt_ocv_learn_chemistry_supported(BATTERY_TYPE_LIION_3_0__4_2));
	ASSERT_TRUE(!batt_ocv_learn_chemistry_supported(BATTERY_TYPE_LIIRON_2_6__3_6));
	ASSERT_TRUE(!batt_ocv_learn_chemistry_supported(BATTERY_TYPE_LEAD_ACID));

	batt_ocv_learn_state_t st;
	batt_ocv_learn_init(&st, BATTERY_TYPE_LIIRON_2_6__3_6, 16, 20.0f);
	ASSERT_TRUE(!st.initialized);
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 3.5f, 3.3f, 1.0f));

	batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 0.0f);
	ASSERT_TRUE(!st.initialized);
	batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 0, 20.0f);
	ASSERT_TRUE(!st.initialized);

	batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f);
	ASSERT_TRUE(st.initialized);

	batt_ocv_learn_eval_t ev;
	ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.70f, &ev));
	ASSERT_NEAR(ev.coverage, 0.0f, 1e-6f);
	ASSERT_NEAR(ev.alpha, 1.0f, 1e-6f);
	ASSERT_TRUE(!ev.pack_mismatch);
	ASSERT_NEAR(ev.q_total_ah, 17.0f, 0.02f);

	// Day-0 curve closely tracks the stock VESC polynomial prior across [3.20, 4.20] V.
	for (int k = 0; k <= 20; k++) {
		const float v_cell = 3.20f + 0.05f * (float)k;
		const float learned_soc = batt_ocv_learn_ah_soc(&st, v_cell);
		const float stock_soc = batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, v_cell);
		ASSERT_NEAR(learned_soc, stock_soc, 0.005f);
	}
	float wh_l = -1.0f;
	const float lvl = batt_ocv_learn_wh_level(&st, 3.70f, &wh_l);
	ASSERT_NEAR(lvl, ev.wh_level, 1e-6f);
	ASSERT_NEAR(wh_l, ev.wh_rem, 1e-5f);
}

static void test_ocv_learn_partial_rides_convergence(void) {
	// Unknown nonlinear 20 Ah usable curve (strong mid-plateau vs stock polynomial).
	const float q_true[BATT_OCV_LEARN_BINS] = {
		0.25f, 0.35f, 0.55f, 0.85f, 1.35f,
		1.75f, 2.10f, 2.05f, 1.65f, 1.25f,
		1.15f, 1.15f, 1.10f, 0.95f, 0.85f,
		0.75f, 0.65f, 0.55f, 0.40f, 0.30f
	}; // sum = 20.00 Ah

	batt_ocv_learn_state_t st;
	// Configured 20 Ah usable (~23.53 Ah nominal -> 20.0 Ah usable).
	batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 14, 20.0f / 0.85f);
	ASSERT_TRUE(st.initialized);

	float rmse_before = 0.0f;
	for (int k = 0; k <= 100; k++) {
		const float v = 3.20f + 0.01f * (float)k;
		const float err = batt_ocv_learn_ah_soc(&st, v) - synth_curve_soc(q_true, v);
		rmse_before += err * err;
	}
	rmse_before = sqrtf(rmse_before / 101.0f) * 100.0f;
	ASSERT_TRUE(rmse_before > 5.0f);

	// Replay random partial discharge sessions with +/-0.03 Ah zero-mean noise and no SoC labels.
	uint32_t rng = 0x13572468U;
	for (int ride = 0; ride < 300; ride++) {
		rng = rng * 1664525U + 1013904223U;
		const float u0 = (float)(rng >> 16) / 65536.0f;
		rng = rng * 1664525U + 1013904223U;
		const float u1 = (float)(rng >> 16) / 65536.0f;
		float v_start = 3.35f + 0.85f * u0;
		float v_span = 0.12f + 0.38f * u1;
		float v_end = v_start - v_span;
		if (v_end < 3.20f) {
			v_end = 3.20f;
		}
		if (v_start - v_end < 0.10f) {
			continue;
		}
		const float dq_true = synth_curve_q_rem(q_true, v_start) - synth_curve_q_rem(q_true, v_end);
		rng = rng * 1664525U + 1013904223U;
		const float noise = (((float)(rng >> 16) / 65536.0f) - 0.5f) * 0.06f;
		const float dq_meas = (dq_true + noise > 0.05f) ? (dq_true + noise) : dq_true;
		ASSERT_TRUE(batt_ocv_learn_observe(&st, v_start, v_end, dq_meas));
	}

	float rmse_after = 0.0f;
	for (int k = 0; k <= 100; k++) {
		const float v = 3.20f + 0.01f * (float)k;
		const float err = batt_ocv_learn_ah_soc(&st, v) - synth_curve_soc(q_true, v);
		rmse_after += err * err;
	}
	rmse_after = sqrtf(rmse_after / 101.0f) * 100.0f;
	ASSERT_TRUE(rmse_after < 1.5f);
	ASSERT_TRUE(!st.pack_mismatch);
}

static void test_ocv_learn_unobserved_bins_and_wrong_qusable(void) {
	// Test both +25% over-configured and -25% under-configured Q_usable while riding ONLY 40-80%.
	float q_true[BATT_OCV_LEARN_BINS];
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float v0 = BATT_OCV_LEARN_LIION_VMIN_CELL + 0.05f * (float)i;
		const float v1 = v0 + 0.05f;
		q_true[i] = 20.0f * (batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, v1) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, v0));
	} // sum ~ 20.00 Ah

	const float scales[2] = { 1.25f, 0.75f };
	for (int sc = 0; sc < 2; sc++) {
		const float cfg_usable = 20.0f * scales[sc];
		batt_ocv_learn_state_t st;
		batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, cfg_usable / 0.85f);

		float q_prior_orig[BATT_OCV_LEARN_BINS];
		memcpy(q_prior_orig, st.q, sizeof(q_prior_orig));

		// Restricted riding strictly inside bins 9..15 ([3.65, 4.00] V/cell).
		for (int ride = 0; ride < 60; ride++) {
			const float v_hi = 3.85f + 0.05f * (float)(ride % 4); // 3.85..4.00 V
			const float v_lo = 3.65f + 0.05f * (float)(ride % 3); // 3.65..3.75 V
			const float dq = synth_curve_q_rem(q_true, v_hi) - synth_curve_q_rem(q_true, v_lo);
			ASSERT_TRUE(batt_ocv_learn_observe(&st, v_hi, v_lo, dq));
		}

		// Bins 0..8 (< 3.65 V) were never traversed: raw q_i and confidence must be untouched.
		for (int i = 0; i < 9; i++) {
			ASSERT_NEAR(st.q[i], q_prior_orig[i], 1e-7f);
			ASSERT_NEAR(batt_ocv_learn_bin_confidence(&st, i), 0.0f, 1e-7f);
		}
		for (int i = 9; i < 16; i++) {
			ASSERT_TRUE(batt_ocv_learn_bin_confidence(&st, i) > 0.50f);
		}

		batt_ocv_learn_eval_t ev;
		ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.80f, &ev));
		if (sc == 0) {
			ASSERT_TRUE(ev.alpha < 0.88f); // over-configured 1.25x -> alpha ~ 0.80
		} else {
			ASSERT_TRUE(ev.alpha > 1.12f); // under-configured 0.75x -> alpha ~ 1.33
		}
		float low_rmse_after = 0.0f;
		for (int k = 0; k <= 40; k++) {
			const float v = 3.20f + 0.01f * (float)k;
			const float err = batt_ocv_learn_ah_soc(&st, v) - synth_curve_soc(q_true, v);
			low_rmse_after += err * err;
		}
		low_rmse_after = sqrtf(low_rmse_after / 41.0f);
		ASSERT_TRUE(low_rmse_after < 0.005f);
		ASSERT_NEAR(ev.q_total_ah, 20.0f, 0.8f);
		ASSERT_TRUE(!ev.pack_mismatch);
	}
}

static void test_ocv_learn_monotonicity_nan_huber_and_mismatch(void) {
	batt_ocv_learn_state_t st;
	batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f); // 8.5 Ah usable

	// Invalid / non-finite observations rejected cleanly without altering update_count.
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, NAN, 3.5f, 1.0f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 4.0f, INFINITY, 1.0f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 4.0f, 3.5f, -0.5f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 4.0f, 3.5f, 0.0f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 3.5f, 4.0f, 1.0f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 3.10f, 3.00f, 1.0f));
	// Sub-minimum voltage spans (< 0.05 V, including 49.5 mV) and crossing intervals rejected;
	// 1-bin float32 endpoints (e.g. 3.25 -> 3.20 V) still clear the rounding-adjusted 50 mV gate.
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 3.702f, 3.699f, 0.05f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 3.7495f, 3.7000f, 0.20f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 4.25f, 4.10f, 1.0f));
	ASSERT_TRUE(!batt_ocv_learn_observe(&st, 3.25f, 3.15f, 1.0f));
	ASSERT_TRUE(st.update_count == 0U);

	// Out-of-range and NaN evaluation checks.
	batt_ocv_learn_eval_t ev_rng;
	ASSERT_TRUE(!batt_ocv_learn_eval(&st, NAN, &ev_rng));
	ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.10f, &ev_rng));
	ASSERT_NEAR(ev_rng.ah_soc, 0.0f, 1e-6f);
	ASSERT_NEAR(ev_rng.wh_level, 0.0f, 1e-6f);
	ASSERT_TRUE(batt_ocv_learn_eval(&st, 4.30f, &ev_rng));
	ASSERT_NEAR(ev_rng.ah_soc, 1.0f, 1e-6f);
	ASSERT_NEAR(ev_rng.wh_level, 1.0f, 1e-6f);

	// Huber clipping bounds a moderate outlier (< mismatch_hi) while freezing p[i],
	// and gross outliers / repeated 5x faults leave both st->q and st->p uncontaminated.
	const float span_37_39 = 8.5f * (
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.90f) -
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.70f));
	batt_ocv_learn_state_t st_out = st;
	const float q_before_11 = st_out.q[11];
	ASSERT_TRUE(batt_ocv_learn_observe(&st_out, 3.90f, 3.70f, 1.75f * span_37_39));
	const float delta_11 = st_out.q[11] - q_before_11;
	ASSERT_TRUE(delta_11 > 0.0f && delta_11 < 0.45f);
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		ASSERT_TRUE(isfinite(st_out.q[i]) && st_out.q[i] > 0.0f);
		ASSERT_TRUE(st_out.q[i] <= 2.5f);
	}
	ASSERT_NEAR(batt_ocv_learn_bin_confidence(&st_out, 11), 0.0f, 1e-6f);
	for (int rep = 0; rep < 300; rep++) {
		ASSERT_TRUE(batt_ocv_learn_observe(&st_out, 3.90f, 3.70f, 5.0f * span_37_39));
		ASSERT_TRUE(batt_ocv_learn_observe(&st_out, 3.90f, 3.70f, 500.0f));
	}
	ASSERT_TRUE(st_out.pack_mismatch);
	ASSERT_NEAR(batt_ocv_learn_bin_confidence(&st_out, 11), 0.0f, 1e-6f);
	batt_ocv_learn_eval_t ev_out300;
	ASSERT_TRUE(batt_ocv_learn_eval(&st_out, 3.70f, &ev_out300));
	ASSERT_TRUE(ev_out300.q_total_ah < 9.5f);

	// Independent Wh integral check + proof wh_level != ah_soc at mid-SoC.
	float wh_sum_indep = 0.0f;
	float wh_mid_indep = 0.0f;
	const float dv_bin = (BATT_OCV_LEARN_LIION_VMAX_CELL - BATT_OCV_LEARN_LIION_VMIN_CELL) /
			(float)BATT_OCV_LEARN_BINS;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float v0 = BATT_OCV_LEARN_LIION_VMIN_CELL + (float)i * dv_bin;
		const float v1 = (i + 1 >= BATT_OCV_LEARN_BINS) ?
				BATT_OCV_LEARN_LIION_VMAX_CELL :
				(BATT_OCV_LEARN_LIION_VMIN_CELL + (float)(i + 1) * dv_bin);
		const float de = 12.0f * 0.5f * (v0 + v1) * st.q[i];
		wh_sum_indep += de;
		if (i < 10) {
			wh_mid_indep += de; // cumulative through boundary 10 (~3.70 V)
		}
	}
	const float edge_10 = BATT_OCV_LEARN_LIION_VMIN_CELL + 10.0f * dv_bin;
	batt_ocv_learn_eval_t ev_wh;
	ASSERT_TRUE(batt_ocv_learn_eval(&st, edge_10, &ev_wh));
	ASSERT_NEAR(ev_wh.wh_total, wh_sum_indep, 0.05f);
	ASSERT_NEAR(ev_wh.wh_rem, wh_mid_indep, 0.05f);
	ASSERT_NEAR(ev_wh.wh_level, wh_mid_indep / wh_sum_indep, 0.002f);
	ASSERT_TRUE(fabsf(ev_wh.wh_level - ev_wh.ah_soc) > 0.02f);

	// Strict monotonicity across 101 grid points and nondecrease across ACTUAL production edges.
	float prev_q = -1.0f;
	float prev_wh_lvl = -1.0f;
	for (int k = 0; k <= 100; k++) {
		const float v = 3.20f + 0.01f * (float)k;
		batt_ocv_learn_eval_t ev;
		ASSERT_TRUE(batt_ocv_learn_eval(&st_out, v, &ev));
		ASSERT_TRUE(ev.q_rem_ah > prev_q);
		ASSERT_TRUE(ev.wh_level > prev_wh_lvl);
		prev_q = ev.q_rem_ah;
		prev_wh_lvl = ev.wh_level;
	}
	for (int i = 1; i < BATT_OCV_LEARN_BINS; i++) {
		const float edge = BATT_OCV_LEARN_LIION_VMIN_CELL + (float)i * dv_bin;
		batt_ocv_learn_eval_t e_lo, e_at, e_hi;
		ASSERT_TRUE(batt_ocv_learn_eval(&st_out, nextafterf(edge, 0.0f), &e_lo));
		ASSERT_TRUE(batt_ocv_learn_eval(&st_out, edge, &e_at));
		ASSERT_TRUE(batt_ocv_learn_eval(&st_out, nextafterf(edge, 5.0f), &e_hi));
		ASSERT_TRUE(e_lo.wh_level <= e_at.wh_level && e_at.wh_level <= e_hi.wh_level);
		ASSERT_TRUE(e_lo.q_rem_ah <= e_at.q_rem_ah && e_at.q_rem_ah <= e_hi.q_rem_ah);
	}

	// Extreme finite capacity whose pack Wh would overflow float must fail eval cleanly.
	batt_ocv_learn_state_t st_huge;
	batt_ocv_learn_init(&st_huge, BATTERY_TYPE_LIION_3_0__4_2, 12, 1e37f);
	batt_ocv_learn_eval_t ev_huge;
	ASSERT_TRUE(!batt_ocv_learn_eval(&st_huge, 3.70f, &ev_huge));

	// Disjoint 20% SoC spans on a 10 Ah pack configured at 7.5 Ah usable must NOT flag mismatch.
	batt_ocv_learn_state_t st_cfg;
	batt_ocv_learn_init(&st_cfg, BATTERY_TYPE_LIION_3_0__4_2, 12, 7.5f / 0.85f);
	const float spans[6] = { 4.20f, 3.96f, 3.80f, 3.64f, 3.48f, 3.20f };
	for (int s = 0; s < 5; s++) {
		const float dq_10ah = 10.0f * (
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, spans[s]) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, spans[s + 1]));
		ASSERT_TRUE(batt_ocv_learn_observe(&st_cfg, spans[s], spans[s + 1], dq_10ah));
		ASSERT_TRUE(!st_cfg.pack_mismatch);
	}

	// Repeated 5x readings over 3.40-3.60 V flag PACK_MISMATCH on obs 5 and stay latched through obs 300,
	// without contaminating q_total_ah or incrementing update_count on rejected outliers.
	const uint32_t upd_before_mis = st.update_count;
	const float span_34_36 = 8.5f * (
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.60f) -
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.40f));
	for (int i = 0; i < 300; i++) {
		ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.60f, 3.40f, 5.0f * span_34_36));
		if (i < 4) {
			ASSERT_TRUE(!st.pack_mismatch);
		} else {
			ASSERT_TRUE(st.pack_mismatch);
		}
	}
	ASSERT_TRUE(st.update_count == upd_before_mis);

	// Exact 1.0x on a low-prior span (3.20-3.25 V) cannot clear an active PACK_MISMATCH latch,
	// nor can a 1.55x reading inside the old padded tolerance; an in-band healthy ride clears it
	// and exposes the uncontaminated 8.5 Ah curve with healthy single-ride confidence gain.
	const float span_320_325 = 8.5f * (
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.25f) -
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.20f));
	ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.25f, 3.20f, span_320_325));
	ASSERT_TRUE(st.pack_mismatch);
	ASSERT_TRUE(st.update_count == upd_before_mis);
	const float span_34_38 = 8.5f * (
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.80f) -
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.40f));
	ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.80f, 3.40f, 1.55f * span_34_38));
	ASSERT_TRUE(st.pack_mismatch);
	ASSERT_NEAR(batt_ocv_learn_bin_confidence(&st, 5), 0.0f, 1e-6f);
	ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.80f, 3.40f, span_34_38));
	ASSERT_TRUE(!st.pack_mismatch);
	ASSERT_TRUE(st.update_count == upd_before_mis + 1U);
	batt_ocv_learn_eval_t ev_recov;
	ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.70f, &ev_recov));
	ASSERT_NEAR(ev_recov.q_total_ah, 8.50f, 0.05f);
	ASSERT_TRUE(batt_ocv_learn_bin_confidence(&st, 5) > 0.20f &&
			batt_ocv_learn_bin_confidence(&st, 5) < 0.35f);

	// Negative-sign streak and sign-flip reset: 3 high readings then 4 low readings don't latch; 5th low does.
	batt_ocv_learn_reset(&st);
	for (int i = 0; i < 3; i++) {
		ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.80f, 3.40f, 3.5f * span_34_38));
		ASSERT_TRUE(!st.pack_mismatch);
	}
	for (int i = 0; i < 4; i++) {
		ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.80f, 3.40f, 0.20f * span_34_38));
		ASSERT_TRUE(!st.pack_mismatch);
	}
	ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.80f, 3.40f, 0.20f * span_34_38));
	ASSERT_TRUE(st.pack_mismatch);

	// Reset restores stock prior, zero confidence, and clears PACK_MISMATCH.
	batt_ocv_learn_reset(&st);
	ASSERT_TRUE(!st.pack_mismatch);
	ASSERT_TRUE(st.update_count == 0U);
	ASSERT_NEAR(batt_ocv_learn_bin_confidence(&st, 10), 0.0f, 1e-6f);

	// Failure to update denom (corrupted NaN p[i]) must not mutate mismatch state.
	batt_ocv_learn_state_t st_nan = st;
	st_nan.p[10] = NAN;
	ASSERT_TRUE(!batt_ocv_learn_observe(&st_nan, 3.80f, 3.60f, 20.0f));
	ASSERT_TRUE(st_nan.consecutive_mismatch == 0U);
	ASSERT_TRUE(!st_nan.pack_mismatch);
}

static void step_collect_const(batt_ocv_collect_state_t *c, batt_ocv_learn_state_t *l,
		batt_ocv_collect_input_t *in, float duration_s, float dt,
		float v_cell_start, float v_cell_end, float total_ah, bool *emitted_any) {
	int steps = (int)roundf(duration_s / dt);
	if (steps < 1) {
		steps = 1;
	}
	const float dt_step = duration_s / (float)steps;
	const float dq_step = total_ah / (float)steps;
	for (int s = 0; s < steps; s++) {
		const float frac = (float)(s + 1) / (float)steps;
		in->v_in = (v_cell_start + (v_cell_end - v_cell_start) * frac) * (float)in->cells;
		in->delta_ah_net = dq_step;
		in->dt = dt_step;
		if (batt_ocv_collect_step(c, in, l) && emitted_any) {
			*emitted_any = true;
		}
	}
}

static void test_ocv_collect_rest_drift_and_chemistry(void) {
	ASSERT_TRUE(sizeof(batt_ocv_collect_state_t) <= 160);

	batt_ocv_learn_state_t lrn;
	batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f); // 17.0 Ah usable
	batt_ocv_collect_state_t col;
	batt_ocv_collect_init(&col, 60.0f);

	batt_ocv_collect_input_t in = {
		.type = BATTERY_TYPE_LIIRON_2_6__3_6,
		.cells = 14,
		.si_battery_ah = 20.0f,
		.can_allowlist_epoch = 1U,
		.v_in = 14.0f * 3.30f,
		.i_batt_tot = 0.0f,
		.delta_ah_net = 0.0f,
		.dt = 1.0f,
		.meas_valid = true,
		.pack_complete = true,
	};
	// LiFePO4 and Lead-Acid must never qualify or emit.
	bool em = false;
	step_collect_const(&col, &lrn, &in, 80.0f, 1.0f, 3.30f, 3.30f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(!em);
	in.type = BATTERY_TYPE_LEAD_ACID;
	step_collect_const(&col, &lrn, &in, 80.0f, 1.0f, 3.80f, 3.80f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col));

	// Switch to 12S Li-ion: settle at 4.00 V/cell for 60 s -> qualified anchor.
	batt_ocv_collect_reset(&col);
	in.type = BATTERY_TYPE_LIION_3_0__4_2;
	in.cells = 12;
	in.si_battery_ah = 20.0f;
	step_collect_const(&col, &lrn, &in, 70.0f, 1.0f, 4.00f, 4.00f, 0.0f, &em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(col.has_anchor);
	ASSERT_NEAR(col.v_start_cell, 4.00f, 0.002f);

	// Discharge 3.5 Ah down to 3.70 V under 15 A load.
	in.i_batt_tot = 15.0f;
	step_collect_const(&col, &lrn, &in, 840.0f, 1.0f, 3.90f, 3.55f, 3.50f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(col.in_trip);

	// Short 12 s rest (Track B horizon) must NOT qualify collector or emit.
	in.i_batt_tot = 0.0f;
	step_collect_const(&col, &lrn, &in, 12.0f, 1.0f, 3.70f, 3.70f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(lrn.update_count == 0U);

	// Resume load briefly (0.05 Ah) then oscillate > 5 mV/30s without tripping charger detect.
	in.i_batt_tot = 10.0f;
	step_collect_const(&col, &lrn, &in, 5.0f, 1.0f, 3.65f, 3.65f, 0.05f, &em);
	in.i_batt_tot = 0.0f;
	step_collect_const(&col, &lrn, &in, 25.0f, 1.0f, 3.670f, 3.6825f, 0.0f, &em);
	step_collect_const(&col, &lrn, &in, 25.0f, 1.0f, 3.6825f, 3.6700f, 0.0f, &em);
	step_collect_const(&col, &lrn, &in, 15.0f, 1.0f, 3.6700f, 3.6800f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(lrn.update_count == 0U);

	// Now hold flat at 3.700 V for 60 s -> qualifies and emits 4.00 -> 3.70, 3.55 Ah!
	step_collect_const(&col, &lrn, &in, 60.0f, 1.0f, 3.700f, 3.700f, 0.0f, &em);
	ASSERT_TRUE(em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(lrn.update_count == 1U);
	ASSERT_TRUE(col.intervals_emitted == 1U);
	ASSERT_NEAR(col.v_start_cell, 3.700f, 0.002f);

	// Pure drift-envelope check (kills removing rest_drift_within_limit):
	// +-0.38 mV/s wave stays strictly below 0.40 mV/s slope, yet 30s filtered envelope > 5 mV.
	batt_ocv_collect_state_t col_d;
	batt_ocv_collect_init(&col_d, 30.0f);
	in.i_batt_tot = 0.0f;
	step_collect_const(&col_d, &lrn, &in, 25.0f, 1.0f, 3.700f, 3.7095f, 0.0f, &em);
	step_collect_const(&col_d, &lrn, &in, 15.0f, 1.0f, 3.7095f, 3.7038f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col_d));

	// Pure slope check (kills removing dv_cell_dt guard):
	// Settled flat 35 s (qualified), then 4 s at 3.7048 V (~3.0 mV filtered drift < 5 mV,
	// while dv_cell_dt exceeds 0.40 mV/s).
	batt_ocv_collect_reset(&col_d);
	step_collect_const(&col_d, &lrn, &in, 35.0f, 1.0f, 3.700f, 3.700f, 0.0f, &em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col_d));
	step_collect_const(&col_d, &lrn, &in, 4.0f, 1.0f, 3.7048f, 3.7048f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col_d));

	// Steady 0.08 mV/s ramp (2.4 mV per 30 s < 2.5 mV, < 0.12 mV/s) with 1 s ticks must qualify by 30 s
	// and never toggle off/on across 5 s bucket rollovers.
	batt_ocv_collect_reset(&col_d);
	step_collect_const(&col_d, &lrn, &in, 35.0f, 1.0f, 3.700f, 3.7028f, 0.0f, &em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col_d));
	for (int s = 0; s < 25; s++) {
		const float v0 = 3.7028f + 0.00008f * (float)s;
		step_collect_const(&col_d, &lrn, &in, 1.0f, 1.0f, v0, v0 + 0.00008f, 0.0f, &em);
		ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col_d));
	}

	// A gap over one second breaks rest. Require a full new 30 s of valid samples.
	batt_ocv_collect_reset(&col_d);
	step_collect_const(&col_d, &lrn, &in, 24.0f, 1.0f, 3.700f, 3.700f, 0.0f, &em);
	step_collect_const(&col_d, &lrn, &in, 6.0f, 6.0f, 3.700f, 3.700f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col_d));
	step_collect_const(&col_d, &lrn, &in, 29.0f, 1.0f, 3.700f, 3.700f, 0.0f, &em);
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col_d));
	step_collect_const(&col_d, &lrn, &in, 1.0f, 0.5f, 3.700f, 3.700f, 0.0f, &em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col_d));

	// Dwell clamping + quiescent 0.15 A idle draw must not trigger in_trip.
	batt_ocv_collect_set_rest_dwell(&col_d, 10.0f);
	ASSERT_NEAR(col_d.rest_dwell_req_s, BATT_OCV_COLLECT_REST_DWELL_MIN_S, 1e-4f);
	batt_ocv_collect_set_rest_dwell(&col_d, 900.0f);
	ASSERT_NEAR(col_d.rest_dwell_req_s, BATT_OCV_COLLECT_REST_DWELL_MAX_S, 1e-4f);
	batt_ocv_collect_set_rest_dwell(&col_d, NAN);
	ASSERT_NEAR(col_d.rest_dwell_req_s, BATT_OCV_COLLECT_REST_DWELL_DEFAULT_S, 1e-4f);
	in.i_batt_tot = 0.15f;
	step_collect_const(&col_d, &lrn, &in, 5.0f, 1.0f, 3.700f, 3.700f, 0.15f * 5.0f / 3600.0f, &em);
	ASSERT_TRUE(!col_d.in_trip);
	in.i_batt_tot = 0.0f;

	// Float32 boundary 4.20 -> 4.10 V (0.099999905 V in float32) must qualify and emit.
	batt_ocv_collect_init(&col_d, 30.0f);
	batt_ocv_learn_state_t lrn_b;
	batt_ocv_learn_init(&lrn_b, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f);
	step_collect_const(&col_d, &lrn_b, &in, 35.0f, 1.0f, 4.20f, 4.20f, 0.0f, &em);
	in.i_batt_tot = 15.0f;
	step_collect_const(&col_d, &lrn_b, &in, 180.0f, 1.0f, 4.10f, 4.10f, 1.5f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col_d, &lrn_b, &in, 35.0f, 1.0f, 4.10f, 4.10f, 0.0f, &em);
	ASSERT_TRUE(em);
	ASSERT_TRUE(lrn_b.update_count == 1U);
}

static void test_ocv_collect_aborts_and_interval_gates(void) {
	batt_ocv_learn_state_t lrn;
	batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f);
	batt_ocv_collect_state_t col;
	batt_ocv_collect_init(&col, 60.0f);

	batt_ocv_collect_input_t in = {
		.type = BATTERY_TYPE_LIION_3_0__4_2,
		.cells = 12,
		.si_battery_ah = 20.0f,
		.can_allowlist_epoch = 1U,
		.i_batt_tot = 0.0f,
		.meas_valid = true,
		.pack_complete = true,
	};
	bool em = false;

	// 1. Anchor at 3.90 V -> discharge to 3.84 V (-0.06 V < 0.10 V) micro-hop defers,
	//    then another -0.08 V hop down to 3.76 V aggregates to 0.14 V and emits!
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.90f, 3.90f, 0.0f, &em);
	in.i_batt_tot = 12.0f;
	step_collect_const(&col, &lrn, &in, 180.0f, 1.0f, 3.84f, 3.84f, 1.2f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.84f, 3.84f, 0.0f, &em);
	ASSERT_TRUE(!em);
	ASSERT_TRUE(col.has_anchor);
	ASSERT_TRUE(col.in_trip);
	ASSERT_NEAR(col.v_start_cell, 3.90f, 0.003f);

	in.i_batt_tot = 12.0f;
	step_collect_const(&col, &lrn, &in, 180.0f, 1.0f, 3.76f, 3.76f, 1.4f, &em);
	in.i_batt_tot = 0.0f;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.76f, 3.76f, 0.0f, &em);
	ASSERT_TRUE(em);
	ASSERT_TRUE(lrn.update_count == 1U);
	ASSERT_NEAR(col.v_start_cell, 3.76f, 0.003f);

	// 1b. Minimum-Ah gate (kills removing min_dq check): dv >= 0.10 V with Ah < 5% Q_usable defers,
	//     then a physically consistent second hop clears 5% Q_usable and emits a valid update.
	in.i_batt_tot = 8.0f;
	step_collect_const(&col, &lrn, &in, 120.0f, 1.0f, 3.64f, 3.64f, 0.50f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.64f, 3.64f, 0.0f, &em);
	ASSERT_TRUE(!em);
	ASSERT_TRUE(col.has_anchor && col.in_trip);
	in.i_batt_tot = 8.0f;
	step_collect_const(&col, &lrn, &in, 120.0f, 1.0f, 3.58f, 3.58f, 2.50f, &em);
	in.i_batt_tot = 0.0f;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.58f, 3.58f, 0.0f, &em);
	ASSERT_TRUE(em);
	ASSERT_TRUE(lrn.update_count == 2U);

	// 2. Both regen rejection predicates verified independently:
	//    2a: v_end >= v_start despite positive Ah -> rejects and re-anchors.
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.75f, 3.75f, 0.0f, &em);
	in.i_batt_tot = 5.0f;
	step_collect_const(&col, &lrn, &in, 100.0f, 1.0f, 3.85f, 3.85f, 1.0f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.85f, 3.85f, 0.0f, &em);
	ASSERT_TRUE(!em);
	ASSERT_TRUE(col.intervals_rejected == 1U);
	//    2b: v_end < v_start with negative net Ah -> rejects and re-anchors.
	in.i_batt_tot = -5.0f;
	step_collect_const(&col, &lrn, &in, 100.0f, 1.0f, 3.70f, 3.70f, -0.5f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.70f, 3.70f, 0.0f, &em);
	ASSERT_TRUE(!em);
	ASSERT_TRUE(col.intervals_rejected == 2U);
	ASSERT_NEAR(col.v_start_cell, 3.70f, 0.003f);

	// 2c. Zero-time tick starting from qualified rest clears rest qualification and preserves Ah;
	//     negative-time tick aborts cleanly.
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.70f, 3.70f, 0.0f, &em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col));
	in.v_in = 3.70f * 12.0f;
	in.delta_ah_net = 0.05f;
	in.dt = 0.0f;
	ASSERT_TRUE(!batt_ocv_collect_step(&col, &in, &lrn));
	ASSERT_TRUE(!batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(col.in_trip);
	ASSERT_NEAR(col.interval_ah_sum, 0.05f, 1e-4f);
	const uint32_t aborts_before_neg_dt = col.abort_count;
	in.delta_ah_net = 0.0f;
	in.dt = -0.1f;
	ASSERT_TRUE(!batt_ocv_collect_step(&col, &in, &lrn));
	ASSERT_TRUE(col.abort_count == aborts_before_neg_dt + 1U);
	ASSERT_TRUE(!col.has_anchor);
	in.dt = 1.0f;

	// 3. Hard invalidation aborts: pack_complete=false, allowlist epoch bump,
	//    ext_charger_detected, self-contained idle rise, meas_valid=false, fault_active, config edit.
	const uint32_t aborts_before_loop = col.abort_count;
	for (int kind = 0; kind < 7; kind++) {
		step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 4.00f, 4.00f, 0.0f, &em);
		ASSERT_TRUE(col.has_anchor);
		in.i_batt_tot = 10.0f;
		step_collect_const(&col, &lrn, &in, 200.0f, 1.0f, 3.80f, 3.80f, 1.5f, &em);
		ASSERT_TRUE(col.in_trip);

		if (kind == 0) {
			in.pack_complete = false;
			step_collect_const(&col, &lrn, &in, 1.0f, 1.0f, 3.80f, 3.80f, 0.01f, &em);
			in.pack_complete = true;
		} else if (kind == 1) {
			in.can_allowlist_epoch = 2U + (uint32_t)kind;
			step_collect_const(&col, &lrn, &in, 1.0f, 1.0f, 3.80f, 3.80f, 0.01f, &em);
		} else if (kind == 2) {
			in.ext_charger_detected = true;
			step_collect_const(&col, &lrn, &in, 1.0f, 1.0f, 3.80f, 3.80f, 0.01f, &em);
			in.ext_charger_detected = false;
		} else if (kind == 3) {
			// Self-contained external charger idle ramp (+1.5 mV/cell/s for 45 s).
			in.i_batt_tot = 0.0f;
			step_collect_const(&col, &lrn, &in, 45.0f, 1.0f, 3.80f, 3.8675f, 0.0f, &em);
		} else if (kind == 4) {
			in.meas_valid = false;
			step_collect_const(&col, &lrn, &in, 1.0f, 1.0f, 3.80f, 3.80f, 0.01f, &em);
			in.meas_valid = true;
		} else if (kind == 5) {
			in.fault_active = true;
			step_collect_const(&col, &lrn, &in, 1.0f, 1.0f, 3.80f, 3.80f, 0.01f, &em);
			in.fault_active = false;
		} else {
			in.si_battery_ah = 22.0f;
			step_collect_const(&col, &lrn, &in, 1.0f, 1.0f, 3.80f, 3.80f, 0.01f, &em);
			in.si_battery_ah = 20.0f;
		}
		ASSERT_TRUE(!col.has_anchor);
		ASSERT_TRUE(!col.in_trip);
		in.i_batt_tot = 0.0f;
	}
	ASSERT_TRUE(col.abort_count == aborts_before_loop + 7U);
	ASSERT_TRUE(lrn.update_count == 2U);

	// 3b. Slow unmetered charger (+0.3 mV/cell/s) and delayed-onset idle rise must abort before
	//     emitting at 30 s dwell (and exercise chg_dwell_s <= 0.0f holdoff) at both 1 Hz and 100 Hz.
	for (int hz_idx = 0; hz_idx < 2; hz_idx++) {
		batt_ocv_collect_state_t col_s;
		batt_ocv_collect_init(&col_s, 30.0f);
		const float dt_s = (hz_idx == 0) ? 1.0f : 0.01f;
		step_collect_const(&col_s, &lrn, &in, 35.0f, dt_s, 4.00f, 4.00f, 0.0f, &em);
		in.i_batt_tot = 10.0f;
		step_collect_const(&col_s, &lrn, &in, 250.0f, 1.0f, 3.735f, 3.735f, 2.5f, &em);
		in.i_batt_tot = 0.0f;
		em = false;
		const int chg_ticks = (hz_idx == 0) ? 40 : 4000;
		for (int t = 0; t < chg_ticks; t++) {
			in.v_in = (3.720f + 0.0003f * (float)t * dt_s) * 12.0f;
			in.delta_ah_net = 0.0f;
			in.dt = dt_s;
			if (batt_ocv_collect_step(&col_s, &in, &lrn)) {
				em = true;
			}
		}
		ASSERT_TRUE(!em);
		ASSERT_TRUE(col_s.abort_count >= 1U);

		// Delayed-onset stepped ramp: flat 0..14 s, then rising across 21..35 s so chg_dwell_s > 0
		// must hold off qualification at 30 s until abort confirms at 35 s.
		batt_ocv_collect_init(&col_s, 30.0f);
		step_collect_const(&col_s, &lrn, &in, 35.0f, dt_s, 4.00f, 4.00f, 0.0f, &em);
		in.i_batt_tot = 10.0f;
		step_collect_const(&col_s, &lrn, &in, 250.0f, 1.0f, 3.720f, 3.720f, 2.5f, &em);
		in.i_batt_tot = 0.0f;
		em = false;
		const int delay_ticks = (hz_idx == 0) ? 40 : 4000;
		for (int t = 0; t < delay_ticks; t++) {
			const float ts = ((float)t + 1.0f) * dt_s;
			float v = 3.7200f;
			if (ts >= 28.0f) {
				v = 3.7264f;
			} else if (ts >= 21.0f) {
				v = 3.7236f;
			} else if (ts >= 14.0f) {
				v = 3.7218f;
			}
			in.v_in = v * 12.0f;
			in.delta_ah_net = 0.0f;
			in.dt = dt_s;
			if (batt_ocv_collect_step(&col_s, &in, &lrn)) {
				em = true;
			}
		}
		ASSERT_TRUE(!em);
		ASSERT_TRUE(col_s.abort_count >= 1U);
	}
	ASSERT_TRUE(lrn.update_count == 2U);

	// 3c. Post-ride 80 mV exponential rebound (tau = 30 s) must NOT abort and must emit once settled.
	const uint32_t aborts_before_reb = col.abort_count;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 4.00f, 4.00f, 0.0f, &em);
	in.i_batt_tot = 20.0f;
	step_collect_const(&col, &lrn, &in, 250.0f, 1.0f, 3.72f, 3.72f, 2.5f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	for (int t = 1; t <= 180; t++) {
		const float v = 3.72f + 0.080f * (1.0f - expf(-(float)t / 30.0f));
		in.v_in = v * 12.0f;
		in.delta_ah_net = 0.0f;
		in.dt = 1.0f;
		if (batt_ocv_collect_step(&col, &in, &lrn)) {
			em = true;
		}
	}
	ASSERT_TRUE(col.abort_count == aborts_before_reb);
	ASSERT_TRUE(em);
	ASSERT_TRUE(lrn.update_count == 3U);

	// 3d. Mismatched learner guard: editing collector si_battery_ah or cells without updating learner rejects.
	in.si_battery_ah = 10.0f;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 4.00f, 4.00f, 0.0f, &em);
	in.i_batt_tot = 10.0f;
	step_collect_const(&col, &lrn, &in, 200.0f, 1.0f, 3.75f, 3.75f, 1.5f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.75f, 3.75f, 0.0f, &em);
	ASSERT_TRUE(!em);
	ASSERT_TRUE(lrn.update_count == 3U);
	in.si_battery_ah = 20.0f;

	in.cells = 10;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 4.00f, 4.00f, 0.0f, &em);
	in.i_batt_tot = 10.0f;
	step_collect_const(&col, &lrn, &in, 200.0f, 1.0f, 3.75f, 3.75f, 1.5f, &em);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.75f, 3.75f, 0.0f, &em);
	ASSERT_TRUE(!em);
	ASSERT_TRUE(lrn.update_count == 3U);
	in.cells = 12;

	// 4. Max span 7200 s boundary at 100 Hz precision (active at 720,000, aborted by 720,005),
	//    plus re-anchoring after rest-time timeout & floor creep.
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 4.00f, 4.00f, 0.0f, &em);
	in.i_batt_tot = 1.0f;
	const float dt100 = 0.01f;
	for (int t = 0; t < 720000; t++) {
		in.v_in = 3.85f * 12.0f;
		in.delta_ah_net = 3.0f / 720000.0f;
		in.dt = dt100;
		batt_ocv_collect_step(&col, &in, &lrn);
	}
	ASSERT_TRUE(col.in_trip);
	in.i_batt_tot = 0.0f;
	em = false;
	step_collect_const(&col, &lrn, &in, 0.05f, dt100, 3.85f, 3.85f, 0.0f, &em);
	ASSERT_TRUE(!col.in_trip);
	ASSERT_TRUE(!col.has_anchor);
	step_collect_const(&col, &lrn, &in, 30.0f, dt100, 3.85f, 3.85f, 0.0f, &em);
	ASSERT_TRUE(!em);
	ASSERT_TRUE(!col.in_trip);

	// Defer micro-hop then sit resting across 7200 s timeout -> must re-anchor cleanly at 3.84 V.
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.90f, 3.90f, 0.0f, &em);
	in.i_batt_tot = 12.0f;
	step_collect_const(&col, &lrn, &in, 120.0f, 1.0f, 3.84f, 3.84f, 0.8f, &em);
	in.i_batt_tot = 0.0f;
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.84f, 3.84f, 0.0f, &em);
	ASSERT_TRUE(col.in_trip);
	step_collect_const(&col, &lrn, &in, 7100.0f, 1.0f, 3.84f, 3.84f, 0.0f, &em);
	ASSERT_TRUE(!col.in_trip);
	ASSERT_TRUE(col.has_anchor);
	ASSERT_NEAR(col.v_start_cell, 3.84f, 0.002f);

	// Settle just below 3.20 V (no anchor), then creep slowly into window while qualified -> anchors cleanly.
	step_collect_const(&col, &lrn, &in, 65.0f, 1.0f, 3.19f, 3.19f, 0.0f, &em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(!col.has_anchor);
	step_collect_const(&col, &lrn, &in, 300.0f, 1.0f, 3.19f, 3.21f, 0.0f, &em);
	ASSERT_TRUE(batt_ocv_collect_is_rest_qualified(&col));
	ASSERT_TRUE(col.has_anchor);
}

static void test_ocv_collect_kahan_100hz_multi_ride(void) {
	// End-to-end 100 Hz Kahan accumulation feeding batt_ocv_learn across a nonlinear pack.
	const float q_true[BATT_OCV_LEARN_BINS] = {
		0.25f, 0.35f, 0.55f, 0.85f, 1.35f,
		1.75f, 2.10f, 2.05f, 1.65f, 1.25f,
		1.15f, 1.15f, 1.10f, 0.95f, 0.85f,
		0.75f, 0.65f, 0.55f, 0.40f, 0.30f
	}; // sum = 20.00 Ah

	batt_ocv_learn_state_t lrn;
	batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f / 0.85f);
	batt_ocv_collect_state_t col;
	batt_ocv_collect_init(&col, 60.0f);

	batt_ocv_collect_input_t in = {
		.type = BATTERY_TYPE_LIION_3_0__4_2,
		.cells = 12,
		.si_battery_ah = 20.0f / 0.85f,
		.meas_valid = true,
		.pack_complete = true,
	};

	uint32_t rng = 0x55AA1234U;
	for (int ride = 0; ride < 60; ride++) {
		rng = rng * 1664525U + 1013904223U;
		float u0 = (float)(rng >> 16) / 65536.0f;
		rng = rng * 1664525U + 1013904223U;
		float u1 = (float)(rng >> 16) / 65536.0f;
		float v_start = 3.45f + 0.70f * u0;
		float v_end = v_start - (0.14f + 0.30f * u1);
		if (v_end < 3.22f) {
			v_end = 3.22f;
		}
		if (v_start - v_end < 0.12f) {
			continue;
		}
		const float dq = synth_curve_q_rem(q_true, v_start) - synth_curve_q_rem(q_true, v_end);
		if (dq < 1.2f) {
			continue;
		}

		// Reset collector cleanly between disjoint synthetic ride days and anchor pre-ride rest at 10 Hz,
		// then drive at 100 Hz (small 5e-5 Ah steps!) before resting 65 s at 10 Hz.
		batt_ocv_collect_reset(&col);
		in.i_batt_tot = 0.0f;
		bool em = false;
		step_collect_const(&col, &lrn, &in, 65.0f, 0.2f, v_start, v_start, 0.0f, &em);
		ASSERT_TRUE(col.has_anchor);

		in.i_batt_tot = 20.0f;
		const float ride_s = (dq / 20.0f) * 3600.0f;
		const int ticks_100hz = (int)roundf(ride_s * 100.0f);
		const float step_dq = dq / (float)ticks_100hz;
		const float step_dt = ride_s / (float)ticks_100hz;
		for (int k = 0; k < ticks_100hz; k++) {
			in.v_in = (v_end - 0.10f) * 12.0f; // heavy load sag during riding
			in.delta_ah_net = step_dq;
			in.dt = step_dt;
			batt_ocv_collect_step(&col, &in, &lrn);
		}
		ASSERT_NEAR(col.interval_ah_sum, dq, 1e-3f); // Kahan sum preserved over tens of thousands of 100 Hz ticks

		in.i_batt_tot = 0.0f;
		em = false;
		step_collect_const(&col, &lrn, &in, 70.0f, 0.2f, v_end, v_end, 0.0f, &em);
		ASSERT_TRUE(em);
	}
	ASSERT_TRUE(lrn.update_count >= 35U);
}

static void test_ocv_learn_proportional_snr_and_aged_mismatch(void) {
	// Proportional bin weighting preserves dQ/dV shape on uniform capacity fade:
	// small edge bin 0 (3.20-3.25 V) and large mid bin 8 (3.60-3.65 V) scale identically.
	{
		batt_ocv_learn_state_t st;
		batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f); // 8.5 Ah usable
		const float q0_before = st.q[0];
		const float q8_before = st.q[8];
		ASSERT_TRUE(q8_before > 2.5f * q0_before);
		const float span_full = 8.5f * (
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 4.20f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.20f));
		ASSERT_TRUE(batt_ocv_learn_observe(&st, 4.20f, 3.20f, 0.85f * span_full));
		const float ratio0 = st.q[0] / q0_before;
		const float ratio8 = st.q[8] / q8_before;
		ASSERT_NEAR(ratio0, ratio8, 1e-4f);
		ASSERT_TRUE(ratio0 < 0.99f && ratio0 > 0.85f);

		// A single full 20-bin discharge reaches >= 25% coverage instead of ~21 cycles.
		batt_ocv_learn_eval_t summary;
		ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.70f, &summary));
		ASSERT_TRUE(summary.coverage >= 0.25f);
	}

	// SNR confidence scaling: a clean 0.50 V ride gains strictly more per-bin confidence
	// than a noisy 0.10 V micro-hop.
	{
		batt_ocv_learn_state_t st_short, st_long;
		batt_ocv_learn_init(&st_short, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f);
		batt_ocv_learn_init(&st_long, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f);
		const float dq_short = 8.5f * (
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.30f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.20f));
		const float dq_long = 8.5f * (
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.70f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.20f));
		ASSERT_TRUE(batt_ocv_learn_observe(&st_short, 3.30f, 3.20f, dq_short));
		ASSERT_TRUE(batt_ocv_learn_observe(&st_long, 3.70f, 3.20f, dq_long));
		ASSERT_TRUE(batt_ocv_learn_bin_confidence(&st_long, 0) >
				2.0f * batt_ocv_learn_bin_confidence(&st_short, 0));
	}

	// Converged aged pack (~0.55x) does not falsely latch pack_mismatch on a 0.30x local band,
	// and a 10% SoC commute clears an active latch.
	{
		batt_ocv_learn_state_t st;
		batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f);
		const float span_full = 8.5f;
		for (int i = 0; i < 15; i++) {
			ASSERT_TRUE(batt_ocv_learn_observe(&st, 4.20f, 3.20f, 0.55f * span_full));
		}
		ASSERT_TRUE(!st.pack_mismatch);
		const float span_34_38 = 8.5f * (
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.80f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.40f));
		for (int i = 0; i < 6; i++) {
			ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.80f, 3.40f, 0.30f * span_34_38));
		}
		ASSERT_TRUE(!st.pack_mismatch);
	}
}

static void test_ocv_collect_rebound_slow_charger_and_unplug(void) {
	// 1. Slow exponential post-ride rebounds (tau = 45, 60, 120, 300 s) must NOT trip
	//    detect_idle_ext_charger() and must emit once settled below 2.5 mV / 30 s.
	const float taus[] = { 45.0f, 60.0f, 120.0f, 300.0f };
	const float amps[] = { 0.055f, 0.050f, 0.045f, 0.035f };
	for (size_t k = 0; k < sizeof(taus) / sizeof(taus[0]); k++) {
		batt_ocv_learn_state_t lrn;
		batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f); // 5.1 Ah usable
		batt_ocv_collect_state_t col;
		batt_ocv_collect_init(&col, BATT_OCV_COLLECT_REST_DWELL_DEFAULT_S);
		batt_ocv_collect_input_t in = {
			.type = BATTERY_TYPE_LIION_3_0__4_2,
			.cells = 15,
			.si_battery_ah = 6.0f,
			.can_allowlist_epoch = 1U,
			.i_batt_tot = 0.0f,
			.meas_valid = true,
			.pack_complete = true,
		};
		bool em = false;
		step_collect_const(&col, &lrn, &in, 100.0f, 1.0f, 4.10f, 4.10f, 0.0f, &em);
		ASSERT_TRUE(col.has_anchor);
		in.i_batt_tot = 15.0f;
		step_collect_const(&col, &lrn, &in, 300.0f, 1.0f, 3.70f, 3.70f, 1.50f, &em);
		in.i_batt_tot = 0.0f;
		em = false;
		for (int t = 1; t <= 480; t++) {
			const float v = 3.75f + amps[k] * (1.0f - expf(-(float)t / taus[k]));
			in.v_in = v * 15.0f;
			in.delta_ah_net = 0.0f;
			in.dt = 1.0f;
			if (batt_ocv_collect_step(&col, &in, &lrn)) {
				em = true;
			}
		}
		ASSERT_TRUE(col.abort_count == 0U);
		ASSERT_TRUE(em);
		ASSERT_TRUE(lrn.update_count == 1U);
	}

	// 1b. Stock slow charger (~0.18 mV/cell/s) aborts via slope gate, and ultra-slow mid-plateau
	//     charger (~0.06 mV/cell/s) plugged in after 60 s rest aborts once rise hits +35 mV/cell.
	{
		batt_ocv_learn_state_t lrn;
		batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f);
		batt_ocv_collect_state_t col;
		batt_ocv_collect_init(&col, 90.0f);
		batt_ocv_collect_input_t in = {
			.type = BATTERY_TYPE_LIION_3_0__4_2,
			.cells = 15,
			.si_battery_ah = 6.0f,
			.can_allowlist_epoch = 1U,
			.i_batt_tot = 0.0f,
			.meas_valid = true,
			.pack_complete = true,
		};
		bool em = false;
		step_collect_const(&col, &lrn, &in, 100.0f, 1.0f, 4.10f, 4.10f, 0.0f, &em);
		in.i_batt_tot = 12.0f;
		step_collect_const(&col, &lrn, &in, 200.0f, 1.0f, 3.85f, 3.85f, 0.50f, &em);
		in.i_batt_tot = 0.0f;
		em = false;
		for (int t = 0; t < 40; t++) {
			in.v_in = (3.85f + 0.00018f * (float)t) * 15.0f;
			in.delta_ah_net = 0.0f;
			in.dt = 1.0f;
			if (batt_ocv_collect_step(&col, &in, &lrn)) {
				em = true;
			}
		}
		ASSERT_TRUE(!em);
		ASSERT_TRUE(col.abort_count == 1U);
		ASSERT_TRUE(!col.in_trip);

		// Ultra-slow 0.06 mV/cell/s climb after sitting idle > 60 s from a micro-hop: aborts at +35 mV/cell.
		batt_ocv_collect_reset(&col);
		step_collect_const(&col, &lrn, &in, 95.0f, 1.0f, 4.10f, 4.10f, 0.0f, &em);
		in.i_batt_tot = 10.0f;
		step_collect_const(&col, &lrn, &in, 60.0f, 1.0f, 4.02f, 4.02f, 0.10f, &em);
		in.i_batt_tot = 0.0f;
		step_collect_const(&col, &lrn, &in, 95.0f, 1.0f, 4.02f, 4.02f, 0.0f, &em);
		ASSERT_TRUE(col.in_trip); // deferred micro-hop (< 0.10 V)
		em = false;
		for (int t = 0; t < 700; t++) {
			in.v_in = (4.02f + 0.00006f * (float)t) * 15.0f;
			in.delta_ah_net = 0.0f;
			in.dt = 1.0f;
			if (batt_ocv_collect_step(&col, &in, &lrn)) {
				em = true;
			}
		}
		ASSERT_TRUE(!em);
		ASSERT_TRUE(col.abort_count == 1U);
		ASSERT_TRUE(!col.in_trip);
	}

	// 1c. Unplugging during slow CV taper drops voltage while idle and immediately clears
	//     the charger-elevated pre-trip anchor so an immediate ride does not emit biased OCV,
	//     while minor idle ADC jitter (< 5 mV/cell) preserves a valid pre-trip anchor.
	{
		batt_ocv_learn_state_t lrn;
		batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 15, 6.0f);
		batt_ocv_collect_state_t col;
		batt_ocv_collect_init(&col, 90.0f);
		batt_ocv_collect_input_t in = {
			.type = BATTERY_TYPE_LIION_3_0__4_2,
			.cells = 15,
			.si_battery_ah = 6.0f,
			.can_allowlist_epoch = 1U,
			.i_batt_tot = 0.0f,
			.meas_valid = true,
			.pack_complete = true,
		};
		bool em = false;
		// Slow CV taper (+0.04 mV/cell/s for 100 s) qualifies rest and sets pre-trip anchor.
		for (int t = 0; t < 100; t++) {
			in.v_in = (4.140f + 0.00004f * (float)t) * 15.0f;
			in.delta_ah_net = 0.0f;
			in.dt = 1.0f;
			batt_ocv_collect_step(&col, &in, &lrn);
		}
		ASSERT_TRUE(col.has_anchor);
		ASSERT_TRUE(!col.in_trip);
		ASSERT_TRUE(col.rest_qualified);
		// Charger unplugged: pack relaxes -18 mV/cell at I = 0; within 3 s anchor must clear.
		for (int t = 0; t < 3; t++) {
			in.v_in = 4.126f * 15.0f;
			in.delta_ah_net = 0.0f;
			in.dt = 1.0f;
			batt_ocv_collect_step(&col, &in, &lrn);
		}
		ASSERT_TRUE(!col.has_anchor);
		ASSERT_TRUE(col.abort_count == 0U);
		// Immediate ride right after unplugging must not start an interval from stale charger V.
		in.i_batt_tot = 15.0f;
		step_collect_const(&col, &lrn, &in, 120.0f, 1.0f, 3.85f, 3.85f, 0.50f, &em);
		ASSERT_TRUE(!col.in_trip);
		in.i_batt_tot = 0.0f;
		step_collect_const(&col, &lrn, &in, 100.0f, 1.0f, 3.85f, 3.85f, 0.0f, &em);
		ASSERT_TRUE(!em);
		ASSERT_TRUE(col.intervals_emitted == 0U);
		ASSERT_TRUE(col.has_anchor); // freshly anchored at true post-ride 3.85 V

		// Small transient 2 mV/cell ADC wobble while idle must not discard a valid anchor.
		in.v_in = 3.852f * 15.0f;
		in.delta_ah_net = 0.0f;
		in.dt = 1.0f;
		batt_ocv_collect_step(&col, &in, &lrn);
		ASSERT_TRUE(col.has_anchor);

		// Immediate 100 ms unplug step (-20 mV/cell) right before load must drop the stale
		// anchor on the first sample even before the 4 s LPF moves >= 5 mV/cell.
		in.v_in = 3.830f * 15.0f;
		in.delta_ah_net = 0.0f;
		in.dt = 0.1f;
		batt_ocv_collect_step(&col, &in, &lrn);
		ASSERT_TRUE(!col.has_anchor);
		ASSERT_TRUE(!col.rest_qualified);
		in.i_batt_tot = 15.0f;
		in.delta_ah_net = 0.01f;
		in.dt = 0.1f;
		batt_ocv_collect_step(&col, &in, &lrn);
		ASSERT_TRUE(!col.in_trip);
	}
}

static void test_ocv_curve_export_and_batt_soc_substitution(void) {
	ASSERT_TRUE(sizeof(batt_ocv_curve_t) <= 108U);

	// 1. Minimum coverage gate: 1 small observation (< 25% coverage) keeps curve.valid = false
	//    while summary coverage/q_total_ah are still reported cleanly.
	batt_ocv_learn_state_t lrn;
	batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f); // 17.0 Ah usable
	batt_ocv_curve_t curve;
	batt_ocv_learn_eval_t summary;
	ASSERT_TRUE(!batt_ocv_learn_export_curve(&lrn, true, &curve, &summary));
	ASSERT_TRUE(!curve.valid);
	ASSERT_NEAR(summary.coverage, 0.0f, 1e-6f);

	ASSERT_TRUE(batt_ocv_learn_observe(&lrn, 3.85f, 3.70f, 3.5f));
	ASSERT_TRUE(!batt_ocv_learn_export_curve(&lrn, true, &curve, &summary));
	ASSERT_TRUE(!curve.valid);
	ASSERT_TRUE(summary.coverage > 0.0f && summary.coverage < BATT_OCV_LEARN_ACTIVE_MIN_COV);

	// 2. Train an aged 75%-SOH nonlinear pack above 25% coverage -> curve becomes active.
	const float q_true[BATT_OCV_LEARN_BINS] = {
		0.19f, 0.26f, 0.41f, 0.64f, 1.01f,
		1.31f, 1.58f, 1.54f, 1.24f, 0.94f,
		0.86f, 0.86f, 0.83f, 0.71f, 0.64f,
		0.56f, 0.49f, 0.41f, 0.30f, 0.23f
	};
	batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f);
	for (int round = 0; round < 12; round++) {
		const float spans[][2] = {
			{4.18f, 3.92f}, {3.92f, 3.68f}, {3.68f, 3.40f}
		};
		for (int s = 0; s < 3; s++) {
			const float dq = synth_curve_q_rem(q_true, spans[s][0]) -
					synth_curve_q_rem(q_true, spans[s][1]);
			ASSERT_TRUE(batt_ocv_learn_observe(&lrn, spans[s][0], spans[s][1], dq));
		}
	}
	ASSERT_TRUE(batt_ocv_learn_export_curve(&lrn, true, &curve, &summary));
	ASSERT_TRUE(curve.valid);
	ASSERT_TRUE(summary.coverage >= BATT_OCV_LEARN_ACTIVE_MIN_COV);

	// 3. Forward V -> (ah_soc, wh_level) and inverse ah_soc -> wh_level agree closely.
	for (int p = 0; p <= 8; p++) {
		const float v = 3.25f + 0.11f * (float)p;
		float ah_soc = 0.0f, wh_lvl_v = 0.0f, wh_rem_v = 0.0f;
		ASSERT_TRUE(batt_ocv_curve_eval_v(&curve, BATTERY_TYPE_LIION_3_0__4_2, 12,
				v, &ah_soc, &wh_lvl_v, &wh_rem_v));
		float wh_lvl_s = 0.0f, wh_rem_s = 0.0f;
		ASSERT_TRUE(batt_ocv_curve_eval_soc(&curve, BATTERY_TYPE_LIION_3_0__4_2, 12,
				ah_soc, ah_soc * curve.q_total_ah, &wh_lvl_s, &wh_rem_s));
		ASSERT_NEAR(wh_lvl_v, wh_lvl_s, 1e-4f);
		ASSERT_NEAR(wh_rem_v, wh_rem_s, 1e-2f);
	}

	// 4. batt_soc substitution vs stock fallback on mismatch / invalid curve.
	const float v_pack = 12.0f * 3.70f;
	float wh_stock = 0.0f, wh_curve = 0.0f;
	const float lvl_stock = batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			v_pack, &wh_stock);
	const float lvl_curve = batt_soc_voltage_level_curve(&curve, BATTERY_TYPE_LIION_3_0__4_2, 12,
			20.0f, v_pack, &wh_curve);
	float wh_full_stock = 0.0f, wh_full_curve = 0.0f;
	(void)batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			12.0f * 4.18f, &wh_full_stock);
	(void)batt_soc_voltage_level_curve(&curve, BATTERY_TYPE_LIION_3_0__4_2, 12,
			20.0f, 12.0f * 4.18f, &wh_full_curve);
	ASSERT_TRUE(wh_full_curve < wh_full_stock - 20.0f); // aged curve reports fewer Wh than stock 17 Ah
	ASSERT_NEAR(lvl_curve, batt_ocv_learn_wh_level(&lrn, 3.70f, NULL), 1e-5f);
	ASSERT_TRUE(wh_curve > 0.0f);

	// Chemistry / cell / capacity mismatch falls back cleanly to stock prior.
	float wh_mis = 0.0f;
	ASSERT_NEAR(batt_soc_voltage_level_curve(&curve, BATTERY_TYPE_LIION_3_0__4_2, 10, 20.0f,
			10.0f * 3.70f, &wh_mis),
			batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 10, 20.0f, 10.0f * 3.70f, NULL),
			1e-5f);
	ASSERT_NEAR(batt_soc_voltage_level_curve(&curve, BATTERY_TYPE_LIION_3_0__4_2, 12, 15.0f,
			v_pack, &wh_mis),
			batt_soc_voltage_level(BATTERY_TYPE_LIION_3_0__4_2, 12, 15.0f, v_pack, NULL),
			1e-5f);
	curve.valid = false;
	ASSERT_NEAR(batt_soc_voltage_level_curve(&curve, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			v_pack, &wh_mis), lvl_stock, 1e-5f);
	curve.valid = true;

	// Track B rest anchoring & Coulomb Wh level use learned curve when active.
	batt_soc_state_t soc_st;
	batt_soc_init(&soc_st);
	for (int s = 0; s < 50; s++) {
		batt_soc_step_curve(&soc_st, &curve, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
				v_pack, 0.0f, 0.0f, 0.5f, 15);
	}
	ASSERT_TRUE(soc_st.initialized);
	ASSERT_NEAR(soc_st.soc, batt_soc_ocv_to_soc_curve(&curve, BATTERY_TYPE_LIION_3_0__4_2,
			12, 3.70f), 1e-4f);
	float wh_get = 0.0f;
	const float lvl_get = batt_soc_get_level_curve(&curve, &soc_st,
			BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f, v_pack, &wh_get);
	ASSERT_NEAR(lvl_get, lvl_curve, 1e-4f);
	ASSERT_NEAR(wh_get, wh_curve, 0.5f);
	ASSERT_NEAR(soc_st.ah_usable, curve.q_total_ah, 1e-3f);

	// Coulomb discharge integrates against curve.q_total_ah (aged basis), then reverts on disable.
	const float soc_pre_dis = soc_st.soc;
	const float ah_step = 1.5f;
	batt_soc_step_curve(&soc_st, &curve, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			v_pack, 15.0f, ah_step, 1.0f, 15);
	ASSERT_NEAR(soc_st.soc, soc_pre_dis - ah_step / curve.q_total_ah, 1e-4f);
	float wh_dis_get = 0.0f;
	const float lvl_dis_get = batt_soc_get_level_curve(&curve, &soc_st,
			BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f, v_pack, &wh_dis_get);
	ASSERT_NEAR(lvl_dis_get, batt_soc_level_from_soc(&curve, BATTERY_TYPE_LIION_3_0__4_2,
			12, 20.0f, soc_st.soc, soc_st.ah_left, NULL), 1e-5f);
	ASSERT_TRUE(wh_dis_get > 0.0f && wh_dis_get < wh_get);

	batt_soc_step_curve(&soc_st, NULL, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			v_pack, 15.0f, 0.0f, 0.1f, 15);
	ASSERT_NEAR(soc_st.ah_usable, 17.0f, 1e-3f);

	// 5. Pack mismatch forces curve.valid=false even with >=25% coverage; out==NULL parity;
	//    LiFePO4 fallback & zero-Ah non-matching guard.
	batt_ocv_learn_state_t lrn_mis = lrn;
	lrn_mis.pack_mismatch = true;
	batt_ocv_curve_t curve_mis;
	batt_ocv_learn_eval_t ev_mis;
	ASSERT_TRUE(!batt_ocv_learn_export_curve(&lrn_mis, true, &curve_mis, &ev_mis));
	ASSERT_TRUE(!curve_mis.valid);
	ASSERT_TRUE(ev_mis.pack_mismatch);
	ASSERT_TRUE(!batt_ocv_learn_export_curve(&lrn_mis, true, NULL, NULL));
	ASSERT_TRUE(batt_ocv_learn_export_curve(&lrn, true, NULL, NULL));

	float wh_lifepo = 0.0f;
	ASSERT_NEAR(batt_soc_voltage_level_curve(&curve, BATTERY_TYPE_LIIRON_2_6__3_6, 12,
			20.0f, 12.0f * 3.30f, &wh_lifepo),
			batt_soc_voltage_level(BATTERY_TYPE_LIIRON_2_6__3_6, 12, 20.0f,
			12.0f * 3.30f, NULL),
			1e-5f);

	batt_ocv_learn_state_t lrn_micro;
	batt_ocv_learn_init(&lrn_micro, BATTERY_TYPE_LIION_3_0__4_2, 12, 5e-7f);
	batt_ocv_curve_t curve_micro;
	ASSERT_TRUE(batt_ocv_learn_export_curve(&lrn_micro, false, &curve_micro, NULL));
	float wh_zero = 123.0f;
	ASSERT_NEAR(batt_soc_voltage_level_curve(&curve_micro, BATTERY_TYPE_LIION_3_0__4_2, 12,
			0.0f, 50.4f, &wh_zero), 1.0f, 1e-5f);
	ASSERT_NEAR(wh_zero, 0.0f, 1e-6f);

	// 6. Numeric limits parity: 255-cell 1e36 Ah energy overflow cannot export valid curve;
	//    tiny positive charge (> 0, <= 1e-6 Ah) reports positive Wh cleanly.
	batt_ocv_learn_state_t lrn_huge;
	batt_ocv_learn_init(&lrn_huge, BATTERY_TYPE_LIION_3_0__4_2, 255, 1e36f);
	batt_ocv_curve_t curve_huge;
	ASSERT_TRUE(!batt_ocv_learn_export_curve(&lrn_huge, false, &curve_huge, NULL));
	ASSERT_TRUE(!curve_huge.valid);

	float lvl_tiny = 0.0f, wh_tiny = 0.0f;
	ASSERT_TRUE(batt_ocv_curve_eval_soc(&curve, BATTERY_TYPE_LIION_3_0__4_2, 12,
			1e-8f, 1e-7f, &lvl_tiny, &wh_tiny));
	ASSERT_TRUE(wh_tiny > 0.0f);
}

typedef struct {
	pthread_mutex_t ctrl_mtx;
	pthread_mutex_t sys_lock;
	BATTERY_TYPE batt_type;
	int cells;
	float batt_ah;
	uint32_t meta_gen;
	uint32_t allowlist_epoch;
	uint32_t ocv_reset_gen;
	uint32_t ocv_epoch;
	bool ocv_enabled;
	// Published snapshots protected by sys_lock
	BATTERY_TYPE tel_type;
	int tel_cells;
	float tel_ah;
	batt_ocv_curve_t pub_curve;
	uint32_t phase;
	uint32_t valid_curve_reads;
	uint32_t disabled_fallbacks_phase2;
	uint32_t allowlist_acks;
	uint32_t reset_acks;
	uint32_t epoch_resets;
	uint32_t learner_observations;
	uint32_t post_reset_observations;
	bool stop;
	int anomalies;
} ocv_conc_harness_t;

static void *ocv_conc_timer_thread(void *arg) {
	ocv_conc_harness_t *h = (ocv_conc_harness_t *)arg;
	batt_ocv_learn_state_t lrn;
	batt_ocv_collect_state_t col;
	batt_ocv_curve_t curve;
	memset(&lrn, 0, sizeof(lrn));
	batt_ocv_collect_init(&col, 30.0f);
	memset(&curve, 0, sizeof(curve));

	BATTERY_TYPE cur_type = BATTERY_TYPE_LIION_3_0__4_2;
	int cur_cells = 12;
	float cur_ah = 20.0f;
	uint32_t cur_reset_gen = 0U;
	uint32_t cur_ocv_epoch = 1U;
	uint32_t cur_allowlist = 1U;
	uint32_t eff_allowlist = 1U;
	bool cur_enabled = false;
	int phase_tick = 0;

	for (;;) {
		pthread_mutex_lock(&h->sys_lock);
		const bool stop = h->stop;
		const BATTERY_TYPE nt = h->batt_type;
		const int nc = h->cells;
		const float nah = h->batt_ah;
		const uint32_t ng = h->meta_gen;
		const uint32_t na = h->allowlist_epoch;
		const uint32_t nrg = h->ocv_reset_gen;
		const uint32_t noe = h->ocv_epoch;
		const bool nen = h->ocv_enabled;
		pthread_mutex_unlock(&h->sys_lock);
		if (stop) {
			break;
		}

		if (na != cur_allowlist) {
			cur_allowlist = na;
			eff_allowlist++;
			pthread_mutex_lock(&h->ctrl_mtx);
			h->allowlist_acks++;
			pthread_mutex_unlock(&h->ctrl_mtx);
		}
		if (nt != cur_type || nc != cur_cells || fabsf(nah - cur_ah) > 1e-6f ||
				nrg != cur_reset_gen) {
			const bool reset_seen = (nrg != cur_reset_gen);
			cur_type = nt;
			cur_cells = nc;
			cur_ah = nah;
			cur_reset_gen = nrg;
			batt_ocv_learn_init(&lrn, cur_type, cur_cells, cur_ah);
			batt_ocv_collect_reset(&col);
			memset(&curve, 0, sizeof(curve));
			phase_tick = 0;
			if (reset_seen) {
				pthread_mutex_lock(&h->ctrl_mtx);
				h->reset_acks++;
				if (cur_reset_gen == 1U) {
					h->post_reset_observations = 0U;
				}
				pthread_mutex_unlock(&h->ctrl_mtx);
			}
		}
		const bool epoch_changed = (noe != cur_ocv_epoch);
		cur_ocv_epoch = noe;
		if (nen) {
			if (!cur_enabled || epoch_changed) {
				if (!lrn.initialized) {
					batt_ocv_learn_init(&lrn, cur_type, cur_cells, cur_ah);
				}
				batt_ocv_collect_reset(&col);
				phase_tick = 0;
				if (epoch_changed) {
					pthread_mutex_lock(&h->ctrl_mtx);
					h->epoch_resets++;
					pthread_mutex_unlock(&h->ctrl_mtx);
				}
			}
			// Drive full rest -> discharge -> rest episodes through batt_ocv_collect_step().
			float v_cell = 4.10f;
			float i_tot = 0.0f;
			float dq = 0.0f;
			if (phase_tick < 60) {
				v_cell = 4.10f;
			} else if (phase_tick < 80) {
				v_cell = 4.10f - 0.55f * ((float)(phase_tick - 59) / 20.0f);
				i_tot = 80.0f;
				dq = 0.42f;
			} else if (phase_tick < 140) {
				v_cell = 3.55f;
			} else {
				v_cell = 3.55f + 0.55f * ((float)(phase_tick - 139) / 15.0f);
				i_tot = -60.0f;
				dq = -0.56f;
			}
			phase_tick = (phase_tick + 1) % 155;

			const batt_ocv_collect_input_t in = {
				.type = cur_type,
				.cells = cur_cells,
				.si_battery_ah = cur_ah,
				.can_allowlist_epoch = eff_allowlist,
				.v_in = (float)cur_cells * v_cell,
				.i_batt_tot = i_tot,
				.delta_ah_net = dq,
				.dt = 1.0f,
				.meas_valid = true,
				.pack_complete = true,
			};
			if (batt_ocv_collect_step(&col, &in, &lrn)) {
				pthread_mutex_lock(&h->ctrl_mtx);
				pthread_mutex_lock(&h->sys_lock);
				const bool same_reset_gen = (h->ocv_reset_gen == cur_reset_gen);
				pthread_mutex_unlock(&h->sys_lock);
				h->learner_observations++;
				if (cur_reset_gen >= 1U && same_reset_gen) {
					h->post_reset_observations++;
				}
				pthread_mutex_unlock(&h->ctrl_mtx);
			}
			(void)batt_ocv_learn_export_curve(&lrn, true, &curve, NULL);
		} else {
			if (cur_enabled) {
				batt_ocv_collect_reset(&col);
				phase_tick = 0;
			}
			curve.valid = false;
		}
		cur_enabled = nen;

		pthread_mutex_lock(&h->sys_lock);
		if (ng == h->meta_gen) {
			h->tel_type = cur_type;
			h->tel_cells = cur_cells;
			h->tel_ah = cur_ah;
			h->pub_curve = curve;
		}
		pthread_mutex_unlock(&h->sys_lock);
	}
	return NULL;
}

static void *ocv_conc_ctrl_thread(void *arg) {
	ocv_conc_harness_t *h = (ocv_conc_harness_t *)arg;
	// Phase 1: wait until readers observe >= 20 valid curve snapshots emitted by collector.
	for (;;) {
		pthread_mutex_lock(&h->sys_lock);
		const uint32_t vr = h->valid_curve_reads;
		pthread_mutex_unlock(&h->sys_lock);
		if (vr >= 20U) {
			break;
		}
		sched_yield();
	}

	pthread_mutex_lock(&h->sys_lock);
	h->phase = 2U;
	pthread_mutex_unlock(&h->sys_lock);

	// Phase 2a: trigger allowlist edit and verify timer acknowledges it.
	pthread_mutex_lock(&h->ctrl_mtx);
	pthread_mutex_lock(&h->sys_lock);
	h->meta_gen++;
	h->allowlist_epoch++;
	pthread_mutex_unlock(&h->sys_lock);
	pthread_mutex_unlock(&h->ctrl_mtx);
	for (;;) {
		pthread_mutex_lock(&h->ctrl_mtx);
		const uint32_t aa = h->allowlist_acks;
		pthread_mutex_unlock(&h->ctrl_mtx);
		if (aa >= 1U) {
			break;
		}
		sched_yield();
	}

	// Phase 2b: disable OCV and verify readers observe >= 5 disabled fallbacks during Phase 2.
	pthread_mutex_lock(&h->ctrl_mtx);
	pthread_mutex_lock(&h->sys_lock);
	h->meta_gen++;
	h->ocv_enabled = false;
	h->ocv_epoch++;
	h->pub_curve.valid = false;
	pthread_mutex_unlock(&h->sys_lock);
	pthread_mutex_unlock(&h->ctrl_mtx);
	for (;;) {
		pthread_mutex_lock(&h->sys_lock);
		const uint32_t df = h->disabled_fallbacks_phase2;
		pthread_mutex_unlock(&h->sys_lock);
		if (df >= 5U) {
			break;
		}
		sched_yield();
	}

	// Phase 2c: re-enable OCV and verify timer processes ocv_epoch reset.
	pthread_mutex_lock(&h->ctrl_mtx);
	pthread_mutex_lock(&h->sys_lock);
	h->meta_gen++;
	h->ocv_enabled = true;
	h->ocv_epoch++;
	pthread_mutex_unlock(&h->sys_lock);
	pthread_mutex_unlock(&h->ctrl_mtx);
	for (;;) {
		pthread_mutex_lock(&h->ctrl_mtx);
		const uint32_t er = h->epoch_resets;
		pthread_mutex_unlock(&h->ctrl_mtx);
		if (er >= 1U) {
			break;
		}
		sched_yield();
	}

	// Phase 2d: reset OCV model and verify timer acknowledges reset and completes a post-reset episode.
	pthread_mutex_lock(&h->ctrl_mtx);
	pthread_mutex_lock(&h->sys_lock);
	h->meta_gen++;
	h->ocv_reset_gen++;
	h->pub_curve.valid = false;
	pthread_mutex_unlock(&h->sys_lock);
	pthread_mutex_unlock(&h->ctrl_mtx);
	for (;;) {
		pthread_mutex_lock(&h->ctrl_mtx);
		const uint32_t ra = h->reset_acks;
		const uint32_t post_obs = h->post_reset_observations;
		pthread_mutex_unlock(&h->ctrl_mtx);
		if (ra >= 1U && post_obs >= 1U) {
			break;
		}
		sched_yield();
	}

	// Phase 2e: stress rapid disable->enable toggles, allowlist edits, resets, and config switches.
	for (int iter = 0; iter < 500; iter++) {
		pthread_mutex_lock(&h->ctrl_mtx);
		pthread_mutex_lock(&h->sys_lock);
		h->meta_gen++;
		if ((iter % 5) == 0) {
			h->ocv_enabled = false;
			h->ocv_epoch++;
			h->pub_curve.valid = false;
		} else if ((iter % 5) == 1) {
			h->ocv_enabled = true;
			h->ocv_epoch++;
		} else if ((iter % 5) == 2) {
			h->allowlist_epoch++;
		} else if ((iter % 7) == 0) {
			h->ocv_reset_gen++;
			h->pub_curve.valid = false;
		} else {
			h->cells = (h->cells == 12) ? 14 : 12;
			h->batt_ah = (h->cells == 12) ? 20.0f : 15.0f;
			h->tel_type = h->batt_type;
			h->tel_cells = h->cells;
			h->tel_ah = h->batt_ah;
			h->pub_curve.valid = false;
		}
		pthread_mutex_unlock(&h->sys_lock);
		pthread_mutex_unlock(&h->ctrl_mtx);
		if ((iter % 5) == 0 || (iter % 5) == 1) {
			sched_yield();
		}
	}

	pthread_mutex_lock(&h->sys_lock);
	h->stop = true;
	pthread_mutex_unlock(&h->sys_lock);
	return NULL;
}

static void *ocv_conc_reader_thread(void *arg) {
	ocv_conc_harness_t *h = (ocv_conc_harness_t *)arg;
	for (;;) {
		pthread_mutex_lock(&h->sys_lock);
		const bool stop = h->stop;
		const uint32_t phase = h->phase;
		const BATTERY_TYPE t = h->tel_type;
		const int c = h->tel_cells;
		const float ah = h->tel_ah;
		const batt_ocv_curve_t snap = h->pub_curve;
		if (snap.valid) {
			h->valid_curve_reads++;
		} else if (phase >= 2U) {
			h->disabled_fallbacks_phase2++;
		}
		pthread_mutex_unlock(&h->sys_lock);
		if (stop) {
			break;
		}

		if (snap.valid && ((int)snap.cells != c || snap.type != t ||
				fabsf(snap.ah_config - ah) > 1e-6f)) {
			pthread_mutex_lock(&h->ctrl_mtx);
			h->anomalies++;
			pthread_mutex_unlock(&h->ctrl_mtx);
		}
		float wh = -1.0f;
		const float lvl = batt_soc_voltage_level_curve(&snap, t, c, ah,
				(float)c * 3.75f, &wh);
		if (!isfinite(lvl) || lvl < 0.0f || lvl > 1.0f || !isfinite(wh) || wh < 0.0f) {
			pthread_mutex_lock(&h->ctrl_mtx);
			h->anomalies++;
			pthread_mutex_unlock(&h->ctrl_mtx);
		}
	}
	return NULL;
}

static void test_ocv_curve_snapshot_concurrency_tsan(void) {
	ocv_conc_harness_t h;
	memset(&h, 0, sizeof(h));
	pthread_mutex_init(&h.ctrl_mtx, NULL);
	pthread_mutex_init(&h.sys_lock, NULL);
	h.batt_type = BATTERY_TYPE_LIION_3_0__4_2;
	h.cells = 12;
	h.batt_ah = 20.0f;
	h.tel_type = h.batt_type;
	h.tel_cells = h.cells;
	h.tel_ah = h.batt_ah;
	h.allowlist_epoch = 1U;
	h.ocv_epoch = 1U;
	h.ocv_enabled = true;
	h.phase = 1U;

	pthread_t th_timer, th_ctrl, th_r1, th_r2;
	ASSERT_TRUE(pthread_create(&th_timer, NULL, ocv_conc_timer_thread, &h) == 0);
	ASSERT_TRUE(pthread_create(&th_ctrl, NULL, ocv_conc_ctrl_thread, &h) == 0);
	ASSERT_TRUE(pthread_create(&th_r1, NULL, ocv_conc_reader_thread, &h) == 0);
	ASSERT_TRUE(pthread_create(&th_r2, NULL, ocv_conc_reader_thread, &h) == 0);

	pthread_join(th_ctrl, NULL);
	pthread_join(th_timer, NULL);
	pthread_join(th_r1, NULL);
	pthread_join(th_r2, NULL);

	ASSERT_TRUE(h.anomalies == 0);
	ASSERT_TRUE(h.valid_curve_reads >= 20U);
	ASSERT_TRUE(h.disabled_fallbacks_phase2 >= 5U);
	ASSERT_TRUE(h.allowlist_acks >= 1U);
	ASSERT_TRUE(h.reset_acks >= 1U);
	ASSERT_TRUE(h.epoch_resets >= 1U);
	ASSERT_TRUE(h.learner_observations >= 2U);
	ASSERT_TRUE(h.post_reset_observations >= 1U);
	pthread_mutex_destroy(&h.ctrl_mtx);
	pthread_mutex_destroy(&h.sys_lock);
}

static void test_ocv_fw_audit_fixes(void) {
	// Single full 20-bin discharge reaches >= BATT_OCV_LEARN_ACTIVE_MIN_COV and exports a valid curve.
	{
		batt_ocv_learn_state_t st;
		batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f);
		const float span_full = 8.5f * (
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 4.20f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.20f));
		ASSERT_TRUE(batt_ocv_learn_observe(&st, 4.20f, 3.20f, 0.85f * span_full));
		batt_ocv_curve_t curve;
		batt_ocv_learn_eval_t summary;
		ASSERT_TRUE(batt_ocv_learn_export_curve(&st, true, &curve, &summary));
		ASSERT_TRUE(curve.valid);
		ASSERT_TRUE(summary.coverage >= BATT_OCV_LEARN_ACTIVE_MIN_COV);
	}

	// Curve activation mid-ride preserves discharged Ah instead of rescaling remaining Ah by stale SoC.
	{
		batt_ocv_learn_state_t lrn;
		batt_ocv_learn_init(&lrn, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f); // 8.5 Ah usable prior
		for (int i = 0; i < 12; i++) {
			ASSERT_TRUE(batt_ocv_learn_observe(&lrn, 4.20f, 3.20f, 6.80f)); // 80% SOH -> ~6.8 Ah
		}
		batt_ocv_curve_t curve;
		ASSERT_TRUE(batt_ocv_learn_export_curve(&lrn, true, &curve, NULL));
		ASSERT_NEAR(curve.q_total_ah, 6.80f, 0.25f);

		batt_soc_state_t soc_st;
		batt_soc_init(&soc_st);
		batt_soc_step_curve(&soc_st, NULL, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f,
				12.0f * 4.20f, 0.0f, 0.0f, 2.0f, 45);
		ASSERT_NEAR(soc_st.ah_left, 8.50f, 1e-3f);
		// Discharge 3.40 Ah (40% of 8.50 Ah prior -> 5.10 Ah left, soc = 0.60).
		batt_soc_step_curve(&soc_st, NULL, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f,
				12.0f * 3.70f, 15.0f, 3.40f, 1.0f, 45);
		ASSERT_NEAR(soc_st.ah_left, 5.10f, 1e-3f);
		// Now learned curve activates with q_total_ah ~ 6.80 Ah: discharged 3.40 Ah -> ~3.40 Ah left (~50% SoC).
		batt_soc_step_curve(&soc_st, &curve, BATTERY_TYPE_LIION_3_0__4_2, 12, 10.0f,
				12.0f * 3.70f, 15.0f, 0.0f, 0.1f, 45);
		ASSERT_NEAR(soc_st.ah_left, curve.q_total_ah - 3.40f, 1e-3f);
		ASSERT_NEAR(soc_st.soc, (curve.q_total_ah - 3.40f) / curve.q_total_ah, 1e-3f);
	}
}

typedef struct {
	uint16_t hw[BATT_OCV_EE_TOTAL_SLOTS * 2U];
	bool written[BATT_OCV_EE_TOTAL_SLOTS * 2U];
	int hw_writes;
	int fail_after_hw; // < 0 means unlimited
	int fail_read_slot; // < 0 means disabled
	int fail_read_nth;  // > 0 means fail only on nth read of fail_read_slot (0 = every read)
	int slot_reads[BATT_OCV_EE_TOTAL_SLOTS];
	batt_ocv_ee_op_t last_ops[BATT_OCV_EE_MAX_OPS];
	size_t last_op_count;
} mock_ocv_ee_t;

static void mock_ocv_ee_init(mock_ocv_ee_t *ee) {
	memset(ee, 0, sizeof(*ee));
	memset(ee->hw, 0xFF, sizeof(ee->hw));
	ee->fail_after_hw = -1;
	ee->fail_read_slot = -1;
}

static batt_ocv_ee_read_res_t mock_ocv_ee_read(void *ctx, int slot, uint32_t *out) {
	mock_ocv_ee_t *ee = (mock_ocv_ee_t *)ctx;
	if (!ee || !out || slot < 0 || slot >= (int)BATT_OCV_EE_TOTAL_SLOTS) {
		return BATT_OCV_EE_READ_ERR;
	}
	ee->slot_reads[slot]++;
	if (slot == ee->fail_read_slot &&
			(ee->fail_read_nth == 0 || ee->slot_reads[slot] == ee->fail_read_nth)) {
		return BATT_OCV_EE_READ_ERR;
	}
	const int idx0 = slot * 2;
	if (!ee->written[idx0] && !ee->written[idx0 + 1]) {
		*out = 0U;
		return BATT_OCV_EE_READ_EMPTY;
	}
	*out = ((uint32_t)(ee->written[idx0] ? ee->hw[idx0] : 0U) << 16) |
			(uint32_t)(ee->written[idx0 + 1] ? ee->hw[idx0 + 1] : 0U);
	return (ee->written[idx0] && ee->written[idx0 + 1]) ?
			BATT_OCV_EE_READ_OK : BATT_OCV_EE_READ_PARTIAL;
}

static bool mock_ocv_ee_write_hw(mock_ocv_ee_t *ee, int hw_idx, uint16_t val) {
	if (ee->written[hw_idx] && ee->hw[hw_idx] == val) {
		return true;
	}
	if (ee->fail_after_hw >= 0 && ee->hw_writes >= ee->fail_after_hw) {
		return false;
	}
	ee->hw[hw_idx] = val;
	ee->written[hw_idx] = true;
	ee->hw_writes++;
	return true;
}

static bool mock_ocv_ee_commit(void *ctx, const batt_ocv_ee_op_t *ops, size_t count) {
	mock_ocv_ee_t *ee = (mock_ocv_ee_t *)ctx;
	ee->last_op_count = (count <= BATT_OCV_EE_MAX_OPS) ? count : BATT_OCV_EE_MAX_OPS;
	for (size_t i = 0U; i < ee->last_op_count; i++) {
		ee->last_ops[i] = ops[i];
	}
	for (size_t i = 0U; i < count; i++) {
		if (ops[i].slot >= BATT_OCV_EE_TOTAL_SLOTS) {
			return false;
		}
		const int hw_idx = (int)ops[i].slot * 2;
		const uint16_t hi = (uint16_t)(ops[i].val >> 16);
		const uint16_t lo = (uint16_t)(ops[i].val & 0xFFFFU);
		if (!mock_ocv_ee_write_hw(ee, hw_idx, hi) ||
				!mock_ocv_ee_write_hw(ee, hw_idx + 1, lo)) {
			return false;
		}
	}
	return true;
}

static void test_ocv_ee_serialization_and_halfword_power_loss(void) {
	mock_ocv_ee_t ee;
	mock_ocv_ee_init(&ee);

	batt_ocv_learn_state_t loaded;
	bool loaded_en = true;
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_EMPTY);
	ASSERT_TRUE(!loaded.initialized);
	ASSERT_TRUE(!loaded_en);

	// Train an aged 12S Li-Ion 20 Ah learner (82% SOH across multiple voltage windows).
	batt_ocv_learn_state_t lrn_a;
	batt_ocv_learn_init(&lrn_a, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f);
	for (int rep = 0; rep < 8; rep++) {
		ASSERT_TRUE(batt_ocv_learn_observe(&lrn_a, 4.15f, 3.85f,
				0.82f * (batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 4.15f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.85f)) * 17.0f));
		ASSERT_TRUE(batt_ocv_learn_observe(&lrn_a, 3.85f, 3.55f,
				0.82f * (batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.85f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.55f)) * 17.0f));
		ASSERT_TRUE(batt_ocv_learn_observe(&lrn_a, 3.55f, 3.25f,
				0.82f * (batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.55f) -
				batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.25f)) * 17.0f));
	}

	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_a, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee));
	ASSERT_TRUE(ee.hw_writes > 0);
	const int writes_after_first = ee.hw_writes;

	// Identical payload save is a zero-write no-op.
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_a, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee));
	ASSERT_TRUE(ee.hw_writes == writes_after_first);

	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_OK);
	ASSERT_TRUE(loaded.initialized);
	ASSERT_TRUE(loaded_en);
	ASSERT_TRUE(loaded.update_count >= 1U);
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		ASSERT_NEAR(loaded.q[i], lrn_a.q[i], 1e-3f);
		ASSERT_NEAR(loaded.p[i], lrn_a.p[i], 5e-3f);
	}
	batt_ocv_curve_t curve_orig, curve_loaded;
	ASSERT_TRUE(batt_ocv_learn_export_curve(&lrn_a, true, &curve_orig, NULL));
	ASSERT_TRUE(batt_ocv_learn_export_curve(&loaded, true, &curve_loaded, NULL));
	ASSERT_TRUE(curve_loaded.valid);
	ASSERT_NEAR(curve_loaded.q_total_ah, curve_orig.q_total_ah, 0.02f);

	// Prepare an updated bank (lrn_b) and simulate power loss after EVERY dirty halfword 1..N-1.
	batt_ocv_learn_state_t lrn_b = lrn_a;
	ASSERT_TRUE(batt_ocv_learn_observe(&lrn_b, 3.55f, 3.30f,
			0.78f * (batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.55f) -
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.30f)) * 17.0f));
	lrn_b.pack_mismatch = true;
	lrn_b.mismatch_sign = -1;

	// Count total halfword writes for lrn_b update onto a clean clone first.
	mock_ocv_ee_t ee_probe = ee;
	ee_probe.hw_writes = 0;
	ee_probe.fail_after_hw = -1;
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_b, false, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_probe));
	const int total_hw = ee_probe.hw_writes;
	ASSERT_TRUE(total_hw >= 10);

	for (int cut = 1; cut < total_hw; cut++) {
		mock_ocv_ee_t ee_cut = ee;
		ee_cut.hw_writes = 0;
		ee_cut.fail_after_hw = cut;
		ASSERT_TRUE(!batt_ocv_ee_ab_save(&lrn_b, false, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_cut));

		batt_ocv_learn_state_t rec;
		bool rec_en = false;
		ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
				&rec, &rec_en, mock_ocv_ee_read, &ee_cut) == BATT_OCV_EE_LOAD_OK);
		ASSERT_TRUE(rec_en);
		ASSERT_TRUE(!rec.pack_mismatch);
		for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
			ASSERT_NEAR(rec.q[i], loaded.q[i], 1e-6f);
			ASSERT_NEAR(rec.p[i], loaded.p[i], 1e-6f);
		}
	}

	// Completing the second bank save activates lrn_b cleanly (and preserves negative pack_mismatch).
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_b, false, mock_ocv_ee_read, mock_ocv_ee_commit, &ee));
	ASSERT_TRUE(ee.last_op_count >= 2U);
	// Bank 1 was blank, so payload precedes final non-zero CRC commit.
	ASSERT_TRUE(ee.last_ops[ee.last_op_count - 1U].slot ==
			(uint16_t)(BATT_OCV_EE_BANK_WORDS + 19U));
	ASSERT_TRUE(ee.last_ops[ee.last_op_count - 1U].val != 0U);
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_OK);
	ASSERT_TRUE(!loaded_en);
	ASSERT_TRUE(loaded.pack_mismatch);
	ASSERT_TRUE(loaded.mismatch_sign == -1);
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		ASSERT_NEAR(loaded.q[i], lrn_b.q[i], 1e-3f);
		ASSERT_NEAR(loaded.p[i], lrn_b.p[i], 5e-3f);
	}

	// Overwrite ALREADY-POPULATED bank 0 with lrn_c (enabled): verify tag invalidation comes
	// first, payload/header precede commit, and every intermediate halfword cut recovers lrn_b.
	batt_ocv_learn_state_t lrn_c = lrn_b;
	lrn_c.pack_mismatch = false;
	lrn_c.mismatch_sign = 0;
	ASSERT_TRUE(batt_ocv_learn_observe(&lrn_c, 3.90f, 3.60f,
			0.75f * (batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.90f) -
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.60f)) * 17.0f));

	mock_ocv_ee_t ee_probe_c = ee;
	ee_probe_c.hw_writes = 0;
	ee_probe_c.fail_after_hw = -1;
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_c, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_probe_c));
	ASSERT_TRUE(ee_probe_c.last_op_count >= 3U);
	ASSERT_TRUE(ee_probe_c.last_ops[0].slot == 19U);
	ASSERT_TRUE(ee_probe_c.last_ops[0].val == 0U);
	for (size_t i = 1U; i < ee_probe_c.last_op_count - 1U; i++) {
		ASSERT_TRUE(ee_probe_c.last_ops[i].slot < 19U);
	}
	ASSERT_TRUE(ee_probe_c.last_ops[ee_probe_c.last_op_count - 1U].slot == 19U);
	ASSERT_TRUE(ee_probe_c.last_ops[ee_probe_c.last_op_count - 1U].val != 0U);
	const int total_hw_c = ee_probe_c.hw_writes;
	ASSERT_TRUE(total_hw_c >= 4);

	for (int cut = 1; cut < total_hw_c; cut++) {
		mock_ocv_ee_t ee_cut = ee;
		ee_cut.hw_writes = 0;
		ee_cut.fail_after_hw = cut;
		ASSERT_TRUE(!batt_ocv_ee_ab_save(&lrn_c, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_cut));

		batt_ocv_learn_state_t rec;
		bool rec_en = true;
		ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
				&rec, &rec_en, mock_ocv_ee_read, &ee_cut) == BATT_OCV_EE_LOAD_OK);
		ASSERT_TRUE(!rec_en);
		ASSERT_TRUE(rec.pack_mismatch);
		ASSERT_TRUE(rec.mismatch_sign == -1);
		for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
			ASSERT_NEAR(rec.q[i], loaded.q[i], 1e-6f);
			ASSERT_NEAR(rec.p[i], loaded.p[i], 1e-6f);
		}
		if (cut == total_hw_c - 1) {
			// Retrying ab_save directly on a half-written CRC bank succeeds cleanly.
			mock_ocv_ee_t ee_retry = ee_cut;
			ee_retry.fail_after_hw = -1;
			ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_c, true, mock_ocv_ee_read,
					mock_ocv_ee_commit, &ee_retry));
			ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
					&rec, &rec_en, mock_ocv_ee_read, &ee_retry) == BATT_OCV_EE_LOAD_OK);
			ASSERT_TRUE(rec_en);
			ASSERT_TRUE(!rec.pack_mismatch);
		}
	}

	// Completing third save activates lrn_c in bank 0 while bank 1 still holds lrn_b.
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_c, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee));
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_OK);
	ASSERT_TRUE(loaded_en);
	ASSERT_TRUE(!loaded.pack_mismatch);

	// Interrupted ab_erase when older bank (bank 1) is enabled and newer bank (bank 0) is disabled
	// must invalidate the older bank first so interruption never resurrects enabled state.
	mock_ocv_ee_t ee_erase;
	mock_ocv_ee_init(&ee_erase);
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_a, false, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_erase));
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_b, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_erase));
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_c, false, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_erase));
	for (int cut = 1; cut <= 3; cut++) {
		mock_ocv_ee_t ee_cut = ee_erase;
		ee_cut.hw_writes = 0;
		ee_cut.fail_after_hw = cut;
		ASSERT_TRUE(!batt_ocv_ee_ab_erase(mock_ocv_ee_read, mock_ocv_ee_commit, &ee_cut));
		batt_ocv_learn_state_t rec;
		bool rec_en = true;
		batt_ocv_ee_load_res_t res = batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2,
				12, 20.0f, &rec, &rec_en, mock_ocv_ee_read, &ee_cut);
		ASSERT_TRUE(res != BATT_OCV_EE_LOAD_OK || !rec_en);
	}

	// Verify ab_erase retains scan tag status without re-reading tags (single read per tag slot)
	// and erases older bank 1 before newer bank 0.
	mock_ocv_ee_t ee_erase_cnt = ee_erase;
	memset(ee_erase_cnt.slot_reads, 0, sizeof(ee_erase_cnt.slot_reads));
	ASSERT_TRUE(batt_ocv_ee_ab_erase(mock_ocv_ee_read, mock_ocv_ee_commit, &ee_erase_cnt));
	ASSERT_TRUE(ee_erase_cnt.slot_reads[19] == 1);
	ASSERT_TRUE(ee_erase_cnt.slot_reads[BATT_OCV_EE_BANK_WORDS + 19U] == 1);
	ASSERT_TRUE(ee_erase_cnt.last_op_count == 2U);
	ASSERT_TRUE(ee_erase_cnt.last_ops[0].slot == (uint16_t)(BATT_OCV_EE_BANK_WORDS + 19U));
	ASSERT_TRUE(ee_erase_cnt.last_ops[1].slot == 19U);

	// Single failed payload OR tag read on either bank must abort ab_erase, ab_save, & ab_load
	// cleanly without clearing newer bank alone or resurrecting an older enabled model.
	// Here ee_read_fail has bank 0 = newer disabled (seq 3) and bank 1 = older enabled (seq 2).
	mock_ocv_ee_t ee_read_fail = ee_erase;
	ee_read_fail.fail_read_slot = 5;
	ASSERT_TRUE(!batt_ocv_ee_ab_save(&lrn_b, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_read_fail));
	ASSERT_TRUE(!batt_ocv_ee_ab_erase(mock_ocv_ee_read, mock_ocv_ee_commit, &ee_read_fail));
	ee_read_fail.fail_read_slot = (int)BATT_OCV_EE_BANK_WORDS + 19; // older bank tag slot (slot 39)
	ASSERT_TRUE(!batt_ocv_ee_ab_save(&lrn_b, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_read_fail));
	ASSERT_TRUE(!batt_ocv_ee_ab_erase(mock_ocv_ee_read, mock_ocv_ee_commit, &ee_read_fail));
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee_read_fail) == BATT_OCV_EE_LOAD_IO_ERR);
	ASSERT_TRUE(!loaded_en);

	// Make bank 1 newer enabled (seq 4) and bank 0 older enabled (seq 2); READ_ERR on newer bank
	// tag (slot 39) must return LOAD_IO_ERR with enabled=false, never resurrecting bank 0.
	mock_ocv_ee_t ee_newer_err;
	mock_ocv_ee_init(&ee_newer_err);
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_a, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_newer_err));
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_c, false, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_newer_err));
	ee_newer_err.fail_read_slot = (int)BATT_OCV_EE_BANK_WORDS + 19; // newer disabled bank (slot 39)
	loaded_en = true;
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee_newer_err) == BATT_OCV_EE_LOAD_IO_ERR);
	ASSERT_TRUE(!loaded_en);

	// Identical save deduplicates using the bank words read during discovery (single read
	// of slot 0, zero writes), and a READ_ERR on slot 0 aborts with zero writes.
	mock_ocv_ee_t ee_dedup = ee; // bank 0 holds lrn_c (enabled) as latest
	const int writes_before_dedup = ee_dedup.hw_writes;
	memset(ee_dedup.slot_reads, 0, sizeof(ee_dedup.slot_reads));
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_c, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_dedup));
	ASSERT_TRUE(ee_dedup.hw_writes == writes_before_dedup);
	ASSERT_TRUE(ee_dedup.slot_reads[0] == 1);

	mock_ocv_ee_t ee_cmp_err = ee;
	const int writes_before_cmp_err = ee_cmp_err.hw_writes;
	memset(ee_cmp_err.slot_reads, 0, sizeof(ee_cmp_err.slot_reads));
	ee_cmp_err.fail_read_slot = 0;
	ee_cmp_err.fail_read_nth = 1;
	ASSERT_TRUE(!batt_ocv_ee_ab_save(&lrn_c, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_cmp_err));
	ASSERT_TRUE(ee_cmp_err.hw_writes == writes_before_cmp_err);

	ee_read_fail.fail_read_slot = -1;
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee_read_fail) == BATT_OCV_EE_LOAD_OK);
	ASSERT_TRUE(!loaded_en);

	// 20-bit sequence wrap-around (0xFFFFF -> 1) selects newly saved bank and rejects seq 0.
	mock_ocv_ee_t ee_wrap;
	mock_ocv_ee_init(&ee_wrap);
	uint32_t wrap_words[BATT_OCV_EE_BANK_WORDS];
	batt_ocv_ee_encode_bank(&lrn_a, false, BATT_OCV_EE_SEQ_MASK, wrap_words);
	for (uint16_t i = 0U; i < BATT_OCV_EE_BANK_WORDS; i++) {
		batt_ocv_ee_op_t op = { .slot = i, .val = wrap_words[i] };
		ASSERT_TRUE(mock_ocv_ee_commit(&ee_wrap, &op, 1U));
	}
	ASSERT_TRUE(batt_ocv_ee_ab_save(&lrn_b, true, mock_ocv_ee_read, mock_ocv_ee_commit, &ee_wrap));
	uint32_t seq_after = 0U;
	uint32_t bank1_words[BATT_OCV_EE_BANK_WORDS];
	for (int i = 0; i < (int)BATT_OCV_EE_BANK_WORDS; i++) {
		ASSERT_TRUE(mock_ocv_ee_read(&ee_wrap, (int)BATT_OCV_EE_BANK_WORDS + i,
				&bank1_words[i]) == BATT_OCV_EE_READ_OK);
	}
	ASSERT_TRUE(batt_ocv_ee_decode_bank(bank1_words, &loaded, &loaded_en, &seq_after));
	ASSERT_TRUE(seq_after == 1U);
	ASSERT_TRUE(loaded_en);
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee_wrap) == BATT_OCV_EE_LOAD_OK);
	ASSERT_TRUE(loaded_en);
	ASSERT_TRUE(loaded.pack_mismatch);

	// Single bit flip in active bank (bank 0) falls back seamlessly to intact bank 1 (lrn_b).
	mock_ocv_ee_t ee_corrupt = ee;
	ee_corrupt.hw[8U] ^= 0x0001U;
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee_corrupt) == BATT_OCV_EE_LOAD_OK);
	ASSERT_TRUE(!loaded_en);
	ASSERT_TRUE(loaded.pack_mismatch);

	// Corrupting bank 1 CRC as well forces clean EMPTY fallback.
	ee_corrupt.hw[(BATT_OCV_EE_BANK_WORDS + 19U) * 2U] ^= 0x8000U;
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee_corrupt) == BATT_OCV_EE_LOAD_EMPTY);

	// Pack fingerprint mismatches (chemistry, cells, ah_config) return MISMATCH cleanly.
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIIRON_2_6__3_6, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_MISMATCH);
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 14, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_MISMATCH);
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 15.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_MISMATCH);

	// Find a sequence whose raw CRC32 has a zero 16-bit halfword and verify non-zero fixing.
	uint32_t raw_words[BATT_OCV_EE_BANK_WORDS];
	uint32_t zero_hw_seq = 0U;
	for (uint32_t s = 1U; s < 300000U; s++) {
		batt_ocv_ee_encode_bank(&lrn_a, true, s, raw_words);
		uint8_t buf[76];
		for (int i = 0; i < 19; i++) {
			buf[4 * i + 0] = (uint8_t)(raw_words[i] & 0xFFU);
			buf[4 * i + 1] = (uint8_t)((raw_words[i] >> 8) & 0xFFU);
			buf[4 * i + 2] = (uint8_t)((raw_words[i] >> 16) & 0xFFU);
			buf[4 * i + 3] = (uint8_t)((raw_words[i] >> 24) & 0xFFU);
		}
		uint32_t raw_crc = crc32_with_init(buf, sizeof(buf), 0x4F435631U);
		if ((raw_crc & 0xFFFFU) == 0U || (raw_crc >> 16) == 0U) {
			zero_hw_seq = s;
			break;
		}
	}
	ASSERT_TRUE(zero_hw_seq > 0U);
	ASSERT_TRUE((raw_words[19] & 0xFFFFU) != 0U && (raw_words[19] >> 16) != 0U);
	ASSERT_TRUE(batt_ocv_ee_decode_bank(raw_words, &loaded, &loaded_en, NULL));
	uint32_t half_tamper[BATT_OCV_EE_BANK_WORDS];
	memcpy(half_tamper, raw_words, sizeof(raw_words));
	half_tamper[19] &= 0xFFFF0000U;
	ASSERT_TRUE(!batt_ocv_ee_decode_bank(half_tamper, &loaded, &loaded_en, NULL));
	memcpy(half_tamper, raw_words, sizeof(raw_words));
	half_tamper[19] &= 0x0000FFFFU;
	ASSERT_TRUE(!batt_ocv_ee_decode_bank(half_tamper, &loaded, &loaded_en, NULL));

	// Encode/decode rejects tampered window voltages even when CRC matches, and rejects seq 0.
	raw_words[2] ^= 0x00010000U; // tamper v_max_mv
	{
		uint8_t buf[76];
		for (int i = 0; i < 19; i++) {
			buf[4 * i + 0] = (uint8_t)(raw_words[i] & 0xFFU);
			buf[4 * i + 1] = (uint8_t)((raw_words[i] >> 8) & 0xFFU);
			buf[4 * i + 2] = (uint8_t)((raw_words[i] >> 16) & 0xFFU);
			buf[4 * i + 3] = (uint8_t)((raw_words[i] >> 24) & 0xFFU);
		}
		uint32_t rc = crc32_with_init(buf, sizeof(buf), 0x4F435631U);
		if ((rc & 0xFFFFU) == 0U) rc |= 1U;
		if ((rc >> 16) == 0U) rc |= 0x10000U;
		raw_words[19] = rc;
	}
	ASSERT_TRUE(!batt_ocv_ee_decode_bank(raw_words, &loaded, &loaded_en, NULL));

	batt_ocv_ee_encode_bank(&lrn_a, true, 1U, raw_words);
	raw_words[1] &= 0x0FFFU; // force seq = 0 with valid recomputed CRC
	{
		uint8_t buf[76];
		for (int i = 0; i < 19; i++) {
			buf[4 * i + 0] = (uint8_t)(raw_words[i] & 0xFFU);
			buf[4 * i + 1] = (uint8_t)((raw_words[i] >> 8) & 0xFFU);
			buf[4 * i + 2] = (uint8_t)((raw_words[i] >> 16) & 0xFFU);
			buf[4 * i + 3] = (uint8_t)((raw_words[i] >> 24) & 0xFFU);
		}
		uint32_t rc = crc32_with_init(buf, sizeof(buf), 0x4F435631U);
		if ((rc & 0xFFFFU) == 0U) rc |= 1U;
		if ((rc >> 16) == 0U) rc |= 0x10000U;
		raw_words[19] = rc;
	}
	ASSERT_TRUE(!batt_ocv_ee_decode_bank(raw_words, &loaded, &loaded_en, NULL));

	// Erase clears both A/B banks and subsequent erases are no-ops.
	ASSERT_TRUE(batt_ocv_ee_ab_erase(mock_ocv_ee_read, mock_ocv_ee_commit, &ee));
	ASSERT_TRUE(batt_ocv_ee_ab_load(BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f,
			&loaded, &loaded_en, mock_ocv_ee_read, &ee) == BATT_OCV_EE_LOAD_EMPTY);
	const int writes_erased = ee.hw_writes;
	ASSERT_TRUE(batt_ocv_ee_ab_erase(mock_ocv_ee_read, mock_ocv_ee_commit, &ee));
	ASSERT_TRUE(ee.hw_writes == writes_erased);
}

static void test_ocv_ee_wear_delta_hysteresis(void) {
	batt_ocv_learn_state_t a, b;
	batt_ocv_learn_init(&a, BATTERY_TYPE_LIION_3_0__4_2, 12, 20.0f);
	b = a;

	// Prior -> tiny noise below thresholds does not trigger auto-save.
	ASSERT_TRUE(!batt_ocv_ee_significant_delta(&a, true, &b, true));
	b.q[10] += 0.005f * a.q_usable;
	b.p[10] -= 0.005f;
	ASSERT_TRUE(!batt_ocv_ee_significant_delta(&a, true, &b, true));

	// Enable/disable toggle, pack mismatch, bin shift >= 1%, total shift >= 1.5%, or conf >= 2% trigger.
	ASSERT_TRUE(batt_ocv_ee_significant_delta(&a, false, &a, true));
	b = a;
	b.pack_mismatch = true;
	ASSERT_TRUE(batt_ocv_ee_significant_delta(&a, true, &b, true));
	b = a;
	b.q[10] += 0.011f * a.q_usable;
	ASSERT_TRUE(batt_ocv_ee_significant_delta(&a, true, &b, true));
	b = a;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		b.q[i] += 0.001f * a.q_usable; // +2.0% sum while each bin < 1%
	}
	ASSERT_TRUE(batt_ocv_ee_significant_delta(&a, true, &b, true));
	b = a;
	b.p[5] -= 0.025f;
	ASSERT_TRUE(batt_ocv_ee_significant_delta(&a, true, &b, true));
}

int main(void) {
	test_liion_ocv_curve_and_bounds();
	test_lifepo4_ocv_curve_and_plateau();
	test_lead_acid_ocv_clamping();
	test_capacity_and_voltage_level();
	test_instantaneous_resistive_sag_and_regen();
	test_thevenin_first_and_second_order_polarization();
	test_noise_quantization_and_vi_lag();
	test_irregular_dt_and_missing_discontinuities();
	test_zero_excitation_and_constant_load();
	test_thermal_and_soc_resistance_drift();
	test_pack_diversity_and_config_independence();
	test_startup_reset_override_poor_fit_and_edges();
	test_display_voltage_selection();
	test_overflow_asymmetric_excitation_and_gain_error();
	test_esr_can_mode_and_discontinuity_holdoff();
	test_ctrl_invalidation_vs_newer_override();
	test_chemistry_policies();
	test_coulomb_boot_settle_and_sag_immunity();
	test_coulomb_fallbacks_and_live_edits();
	test_coulomb_100hz_large_pack_kahan_precision();
	test_coulomb_wh_energy_parity_and_monotonicity();
	test_coulomb_rest_dwell_and_liion_drift();
	test_coulomb_lifepo4_plateau_and_ext_charger();
	test_coulomb_rest_dvdt_rebound_immunity();
	test_ocv_learn_chemistry_and_prior_day0();
	test_ocv_learn_partial_rides_convergence();
	test_ocv_learn_unobserved_bins_and_wrong_qusable();
	test_ocv_learn_monotonicity_nan_huber_and_mismatch();
	test_ocv_learn_proportional_snr_and_aged_mismatch();
	test_ocv_collect_rest_drift_and_chemistry();
	test_ocv_collect_aborts_and_interval_gates();
	test_ocv_collect_kahan_100hz_multi_ride();
	test_ocv_collect_rebound_slow_charger_and_unplug();
	test_ocv_curve_export_and_batt_soc_substitution();
	test_ocv_curve_snapshot_concurrency_tsan();
	test_ocv_fw_audit_fixes();
	test_ocv_ee_serialization_and_halfword_power_loss();
	test_ocv_ee_wear_delta_hysteresis();
	if (g_failures > 0) {
		fprintf(stderr, "batt_soc tests FAILED (%d failures)\n", g_failures);
		return 1;
	}
	printf("batt_soc tests PASSED\n");
	return 0;
}
