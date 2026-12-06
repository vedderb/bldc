#include "batt_esr.h"
#include "batt_soc.h"
#include "utils_math.h"
#include <float.h>
#include <math.h>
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
	ASSERT_NEAR(batt_esr_get_resistance(&st), r_true, 0.003f);
	ASSERT_TRUE(batt_esr_get_r_squared(&st) > 0.99f);
	ASSERT_TRUE(batt_esr_get_uncertainty(&st) < 0.002f);

	v_comp = batt_esr_step(&st, v_ocv - 40.0f * r_true, 40.0f, dt);
	ASSERT_NEAR(v_comp, v_ocv, 0.15f);
	ASSERT_TRUE(st.compensated && (st.status_flags & BATT_ESR_STATUS_COMPENSATED) != 0U);

	v_comp = batt_esr_step(&st, v_ocv + 30.0f * r_true, -30.0f, dt);
	ASSERT_NEAR(v_comp, v_ocv, 0.12f);

	v_comp = batt_esr_step(&st, v_ocv, 0.0f, dt);
	ASSERT_NEAR(v_comp, v_ocv, 1e-5f);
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
	float r_eff1 = batt_esr_get_resistance(&st1);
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
	float r_eff2 = batt_esr_get_resistance(&st2);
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
	ASSERT_NEAR(batt_esr_get_resistance(&st), r_true, 0.008f);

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
	ASSERT_NEAR(batt_esr_get_resistance(&st_lag), r_true, 0.01f);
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
	ASSERT_NEAR(batt_esr_get_resistance(&st), r_true, 0.008f);

	// 2) Telemetry gap > BATT_ESR_DT_MAX_S (dt = 4.0 s) during -4 V OCV shift must be rejected as
	// discontinuity without fabricating elapsed time or corrupting learned R.
	const float r_before = batt_esr_get_resistance(&st);
	const uint32_t upd_before = st.update_count;
	v_ocv = 44.0f;
	float v_gap = batt_esr_step(&st, v_ocv - 25.0f * r_true, 25.0f, 4.0f);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_DISCONTINUITY) != 0U);
	ASSERT_TRUE(st.update_count == upd_before);
	ASSERT_NEAR(batt_esr_get_resistance(&st), r_before, 1e-6f);
	ASSERT_NEAR(v_gap, v_ocv, 0.25f);
	ASSERT_TRUE(st.age_s >= 3.9f);

	// 3) Invalid voltage/current recovery rebases band-pass filters cleanly.
	ASSERT_NEAR(batt_esr_step(&st, NAN, 10.0f, 0.01f), 0.0f, 1e-6f);
	ASSERT_TRUE(!st.meas_valid && !st.compensated);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_INVALID_VOLTAGE) != 0U);
	ASSERT_NEAR(batt_esr_step(&st, 42.0f, NAN, 0.01f), 42.0f, 1e-5f);
	ASSERT_TRUE(st.meas_valid && !st.compensated);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_INVALID_CURRENT) != 0U);
	ASSERT_NEAR(batt_esr_step(&st, 42.0f, 0.0f, 0.01f), 42.0f, 1e-5f);
	ASSERT_TRUE(st.filter_valid);
	ASSERT_NEAR(batt_esr_get_resistance(&st), r_before, 1e-6f);

	// Explicit discontinuity notification rebases filters without forgetting learned ESR, and a
	// subsequent large sampling gap still advances age and flags DISCONTINUITY.
	batt_esr_notify_discontinuity(&st);
	ASSERT_TRUE(!st.filter_valid && st.est_valid);
	const float age_pre_gap = st.age_s;
	ASSERT_NEAR(batt_esr_step(&st, 42.0f, 0.0f, 4.0f), 42.0f, 1e-5f);
	ASSERT_TRUE(st.filter_valid);
	ASSERT_TRUE((st.status_flags & BATT_ESR_STATUS_DISCONTINUITY) != 0U);
	ASSERT_NEAR(st.age_s, age_pre_gap + 4.0f, 1e-4f);
	ASSERT_NEAR(batt_esr_get_resistance(&st), r_before, 1e-6f);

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
	ASSERT_NEAR(batt_esr_get_resistance(&fast), batt_esr_get_resistance(&slow), 0.005f);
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
	ASSERT_NEAR(batt_esr_get_resistance(&st_quiet), 0.0f, 1e-6f);
	ASSERT_TRUE((st_quiet.status_flags & BATT_ESR_STATUS_LOW_EXCITATION) != 0U);

	// 1b) Uncorrelated high-amplitude noise (0 A mean, 3 A RMS) fails linear fit -> POOR_FIT.
	g_rng = 0x77778888U;
	batt_esr_state_t st_noise;
	batt_esr_init(&st_noise);
	for (int k = 0; k < 6000; k++) {
		batt_esr_step(&st_noise, 48.0f + 0.03f * rand_gauss(), 3.0f * rand_gauss(), 0.01f);
	}
	ASSERT_TRUE(!st_noise.est_valid);
	ASSERT_NEAR(batt_esr_get_resistance(&st_noise), 0.0f, 1e-6f);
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
	const float r_learned = batt_esr_get_resistance(&st);
	ASSERT_NEAR(r_learned, r_true, 0.005f);

	float v_comp = 0.0f;
	for (int k = 0; k < 60000; k++) {
		v_ocv -= 6.0f / 60000.0f;
		v_comp = batt_esr_step(&st, v_ocv - 25.0f * r_true, 25.0f, 0.01f);
	}
	ASSERT_TRUE(st.est_valid && st.compensated);
	ASSERT_NEAR(batt_esr_get_resistance(&st), r_learned, 0.005f);
	ASSERT_NEAR(v_comp, v_ocv, 0.15f);
	ASSERT_TRUE(st.age_s > 590.0f);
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
		ASSERT_NEAR(batt_esr_get_resistance(&st), r_seg, 0.02f);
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
		ASSERT_NEAR(batt_esr_get_resistance(&st), packs[p].r, packs[p].tol);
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
	ASSERT_NEAR(batt_esr_get_resistance(&single), 0.080f, 0.005f);
	for (int k = 0; k < 1000; k++) {
		batt_esr_step(&single, 48.0f - 25.0f * 0.08f, 25.0f, 0.01f);
	}
	ASSERT_NEAR(batt_esr_get_resistance(&single), 0.080f, 0.005f);
	ASSERT_TRUE(batt_esr_get_age_s(&single) > 8.0f);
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
	ASSERT_NEAR(batt_esr_get_resistance(&st), 0.0f, 1e-6f);

	// Override policy sanitization, clamping (25% of V_in), 0 V floor, FLT_MAX, and reset.
	batt_esr_set_override(&st, true, -1.0f);
	ASSERT_NEAR(batt_esr_get_resistance(&st), 0.0f, 1e-6f);
	batt_esr_set_override(&st, true, NAN);
	ASSERT_NEAR(batt_esr_get_resistance(&st), 0.0f, 1e-6f);
	batt_esr_set_override(&st, true, -0.0f);
	ASSERT_TRUE(!signbit(batt_esr_get_resistance(&st)));
	batt_esr_set_override(&st, true, 0.5f);
	ASSERT_NEAR(batt_esr_compensate(&st, 40.0f, 100.0f), 50.0f, 1e-4f);  // +25% clamp
	ASSERT_NEAR(batt_esr_compensate(&st, 40.0f, -100.0f), 30.0f, 1e-4f); // -25% clamp
	ASSERT_NEAR(batt_esr_compensate(&st, FLT_MAX, 50.0f), FLT_MAX, 1.0f);
	ASSERT_NEAR(batt_esr_compensate(&st, FLT_MAX, FLT_MAX), FLT_MAX, 1.0f);

	// Sustained discharge load preserves un-sagged ESR ceiling after v_slow settles (15 V, 5 A, 560 mOhm).
	batt_esr_state_t st_sustained;
	batt_esr_init(&st_sustained);
	batt_esr_set_override(&st_sustained, true, 0.56f);
	float v_sust_comp = 0.0f;
	for (int k = 0; k < 1000; k++) {
		v_sust_comp = batt_esr_step(&st_sustained, 12.2f, 5.0f, 0.01f);
	}
	ASSERT_NEAR(v_sust_comp, 15.0f, 0.05f);

	// Physically implausible fitted slope (> r_max) is rejected instead of claiming confident clamped ESR.
	batt_esr_state_t st_implaus;
	batt_esr_init(&st_implaus);
	for (int k = 0; k < 2000; k++) {
		float ib = ((k / 100) % 2 == 0) ? 2.0f : 0.0f;
		batt_esr_step(&st_implaus, 48.0f - ib * 3.0f, ib, 0.01f);
	}
	ASSERT_TRUE(!st_implaus.est_valid && !st_implaus.compensated);
	ASSERT_TRUE((st_implaus.status_flags & BATT_ESR_STATUS_POOR_FIT) != 0U);
	ASSERT_NEAR(batt_esr_get_resistance(&st_implaus), 0.0f, 1e-6f);

	batt_esr_reset(&st);
	ASSERT_TRUE(st.override_enabled);
	ASSERT_NEAR(batt_esr_get_resistance(&st), 0.5f, 1e-6f);
	batt_esr_set_override(&st, false, 0.0f);
	ASSERT_NEAR(batt_esr_get_resistance(&st), 0.0f, 1e-6f);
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
	ASSERT_NEAR(batt_esr_get_resistance(&esr_can), r_true, 0.01f);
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
	ASSERT_NEAR(batt_esr_get_resistance(&esr), 0.06f, 1e-6f);

	// Subsequent pack config change without a newer override clears override.
	published.override_enabled = false;
	published.r_override_ohm = 0.0f;
	published.invalidate_gen++;
	batt_esr_apply_ctrl(&esr, &timer_ctrl, &published);
	ASSERT_TRUE(!esr.override_enabled);
	ASSERT_NEAR(batt_esr_get_resistance(&esr), 0.0f, 1e-6f);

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
	float learned = batt_esr_get_resistance(&esr);
	ASSERT_TRUE(esr.est_valid && learned > 0.05f && batt_esr_get_r_squared(&esr) > 0.8f);
	batt_esr_notify_discontinuity(&esr);
	ASSERT_NEAR(batt_esr_get_resistance(&esr), learned, 1e-6f);
	ASSERT_TRUE(esr.est_valid);
	batt_esr_reset(&esr);
	ASSERT_NEAR(batt_esr_get_resistance(&esr), 0.0f, 1e-6f);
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
	if (g_failures > 0) {
		fprintf(stderr, "batt_soc tests FAILED (%d failures)\n", g_failures);
		return 1;
	}
	printf("batt_soc tests PASSED\n");
	return 0;
}
