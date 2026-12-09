#include "batt_esr.h"
#include "batt_ocv_learn.h"
#include "batt_soc.h"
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

typedef struct {
	float v_cell;
	float ah_dch;
} c20_pt_t;

typedef struct {
	float t_s;
	float v_cell;
	float ah_dch;
} rest_pt_t;

typedef struct {
	char cycle[24];
	float dt_s;
	float v_cell;
	float i_cell;
	float ah_dch;
	float soc_usable;
} drive_pt_t;

typedef struct {
	const char *name;
	float nom_cell_ah;
	c20_pt_t *c20;
	int n_c20;
	float q32_cell_ah;
	rest_pt_t *rests;
	int n_rests;
	drive_pt_t *drive;
	int n_drive;
} dataset_t;

static float lcg_unit(uint32_t *rng) {
	*rng = (*rng) * 1664525U + 1013904223U;
	return (float)((*rng) >> 16) / 65536.0f;
}

static int load_c20_csv(const char *path, c20_pt_t **out_ptr, float *q32_out) {
	FILE *f = fopen(path, "r");
	if (!f) {
		fprintf(stderr, "Cannot open %s\n", path);
		return -1;
	}
	char line[128];
	if (!fgets(line, sizeof(line), f)) {
		fclose(f);
		return -1;
	}
	int cap = 512;
	int n = 0;
	c20_pt_t *arr = malloc((size_t)cap * sizeof(c20_pt_t));
	if (!arr) {
		fclose(f);
		return -1;
	}
	float ah_32 = 0.0f;
	while (fgets(line, sizeof(line), f)) {
		float v = 0.0f;
		float ah = 0.0f;
		if (sscanf(line, "%f,%f", &v, &ah) == 2 &&
				isfinite(v) && isfinite(ah) && v > 0.0f && ah >= 0.0f) {
			if (n >= cap) {
				cap *= 2;
				c20_pt_t *next = realloc(arr, (size_t)cap * sizeof(c20_pt_t));
				if (!next) {
					free(arr);
					fclose(f);
					return -1;
				}
				arr = next;
			}
			arr[n].v_cell = v;
			arr[n].ah_dch = ah;
			if (v >= BATT_OCV_LEARN_LIION_VMIN_CELL) {
				ah_32 = ah;
			}
			n++;
		}
	}
	fclose(f);
	if (q32_out) {
		*q32_out = ah_32;
	}
	*out_ptr = arr;
	return n;
}

static int load_rests_csv(const char *path, rest_pt_t **out_ptr) {
	FILE *f = fopen(path, "r");
	if (!f) {
		fprintf(stderr, "Cannot open %s\n", path);
		return -1;
	}
	char line[128];
	if (!fgets(line, sizeof(line), f)) {
		fclose(f);
		return -1;
	}
	int cap = 128;
	int n = 0;
	rest_pt_t *arr = malloc((size_t)cap * sizeof(rest_pt_t));
	if (!arr) {
		fclose(f);
		return -1;
	}
	while (fgets(line, sizeof(line), f)) {
		float t = 0.0f, v = 0.0f, ah = 0.0f;
		if (sscanf(line, "%f,%f,%f", &t, &v, &ah) == 3 &&
				isfinite(t) && isfinite(v) && isfinite(ah)) {
			if (v >= BATT_OCV_LEARN_LIION_VMIN_CELL &&
					v <= BATT_OCV_LEARN_LIION_VMAX_CELL) {
				if (n >= cap) {
					cap *= 2;
					rest_pt_t *next = realloc(arr, (size_t)cap * sizeof(rest_pt_t));
					if (!next) {
						free(arr);
						fclose(f);
						return -1;
					}
					arr = next;
				}
				arr[n].t_s = t;
				arr[n].v_cell = v;
				arr[n].ah_dch = ah;
				n++;
			}
		}
	}
	fclose(f);
	*out_ptr = arr;
	return n;
}

static int load_drive_csv(const char *path, drive_pt_t **out_ptr) {
	FILE *f = fopen(path, "r");
	if (!f) {
		fprintf(stderr, "Cannot open %s\n", path);
		return -1;
	}
	char line[256];
	if (!fgets(line, sizeof(line), f)) {
		fclose(f);
		return -1;
	}
	int cap = 4096;
	int n = 0;
	drive_pt_t *arr = malloc((size_t)cap * sizeof(drive_pt_t));
	if (!arr) {
		fclose(f);
		return -1;
	}
	while (fgets(line, sizeof(line), f)) {
		if (n >= cap) {
			cap *= 2;
			drive_pt_t *next = realloc(arr, (size_t)cap * sizeof(drive_pt_t));
			if (!next) {
				free(arr);
				fclose(f);
				return -1;
			}
			arr = next;
		}
		drive_pt_t pt;
		memset(&pt, 0, sizeof(pt));
		if (sscanf(line, "%23[^,],%f,%f,%f,%f,%f",
				pt.cycle, &pt.dt_s, &pt.v_cell, &pt.i_cell,
				&pt.ah_dch, &pt.soc_usable) == 6 &&
				isfinite(pt.dt_s) && pt.dt_s >= 0.0f && pt.dt_s <= 60.0f &&
				isfinite(pt.v_cell) && pt.v_cell > 0.0f &&
				isfinite(pt.i_cell) && isfinite(pt.ah_dch) &&
				isfinite(pt.soc_usable)) {
			arr[n++] = pt;
		}
	}
	fclose(f);
	*out_ptr = arr;
	return n;
}

static void eval_c20_band(const dataset_t *ds, const batt_ocv_learn_state_t *st,
		float v_lo, float v_hi, float *rmse_stock_pp, float *max_stock_pp,
		float *rmse_learn_pp, float *max_learn_pp) {
	float se0 = 0.0f;
	float se1 = 0.0f;
	float mx0 = 0.0f;
	float mx1 = 0.0f;
	int cnt = 0;

	for (int i = 0; i < ds->n_c20; i++) {
		const float v = ds->c20[i].v_cell;
		if (v < v_lo || v > v_hi) {
			continue;
		}
		float soc_t = (ds->q32_cell_ah - ds->c20[i].ah_dch) / ds->q32_cell_ah;
		if (soc_t < 0.0f) {
			soc_t = 0.0f;
		} else if (soc_t > 1.0f) {
			soc_t = 1.0f;
		}
		const float s0 = batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, v);
		const float s1 = batt_ocv_learn_ah_soc(st, v);
		const float e0 = fabsf(s0 - soc_t);
		const float e1 = fabsf(s1 - soc_t);
		se0 += e0 * e0;
		se1 += e1 * e1;
		if (e0 > mx0) {
			mx0 = e0;
		}
		if (e1 > mx1) {
			mx1 = e1;
		}
		cnt++;
	}

	ASSERT_TRUE(cnt > 20);
	*rmse_stock_pp = (cnt > 0) ? sqrtf(se0 / (float)cnt) * 100.0f : 0.0f;
	*max_stock_pp = mx0 * 100.0f;
	*rmse_learn_pp = (cnt > 0) ? sqrtf(se1 / (float)cnt) * 100.0f : 0.0f;
	*max_learn_pp = mx1 * 100.0f;
}

static void eval_drive_esr(const dataset_t *ds, const batt_ocv_learn_state_t *st,
		int cells, float n_p, float *rmse_stock_pp, float *max_stock_pp,
		float *rmse_learn_pp, float *max_learn_pp) {
	batt_esr_state_t esr;
	batt_esr_init(&esr);

	float se0 = 0.0f;
	float se1 = 0.0f;
	float mx0 = 0.0f;
	float mx1 = 0.0f;
	int cnt = 0;
	char prev_cyc[24] = {0};

	for (int i = 0; i < ds->n_drive; i++) {
		const drive_pt_t *p = &ds->drive[i];
		const float v_pack = p->v_cell * (float)cells;
		// Dataset sign: I < 0 is discharge; batt_esr uses I > 0 for discharge.
		const float i_pack = -p->i_cell * n_p;
		if (strcmp(prev_cyc, p->cycle) != 0) {
			batt_esr_notify_discontinuity(&esr);
			snprintf(prev_cyc, sizeof(prev_cyc), "%s", p->cycle);
		}
		const float dt = (p->dt_s > 0.05f) ? p->dt_s : 0.2f;
		// Sub-step at <= 0.2 s cadence so batt_esr_step() filter dynamics see full elapsed time;
		// clamp float count prior to int conversion so extreme intervals cannot overflow UB.
		float n_sub_f = ceilf(dt / 0.2f);
		if (n_sub_f < 1.0f) {
			n_sub_f = 1.0f;
		} else if (n_sub_f > 300.0f) {
			n_sub_f = 300.0f;
		}
		const int n_sub = (int)n_sub_f;
		const float dt_sub = dt / (float)n_sub;
		float v_ocv_pack = v_pack;
		for (int sub = 0; sub < n_sub; sub++) {
			v_ocv_pack = batt_esr_step(&esr, v_pack, i_pack, dt_sub);
		}
		const float v_ocv_cell = v_ocv_pack / (float)cells;
		const float s0 = batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, v_ocv_cell);
		const float s1 = batt_ocv_learn_ah_soc(st, v_ocv_cell);
		const float e0 = fabsf(s0 - p->soc_usable);
		const float e1 = fabsf(s1 - p->soc_usable);
		se0 += e0 * e0;
		se1 += e1 * e1;
		if (e0 > mx0) {
			mx0 = e0;
		}
		if (e1 > mx1) {
			mx1 = e1;
		}
		cnt++;
	}

	ASSERT_TRUE(cnt > 200);
	*rmse_stock_pp = (cnt > 0) ? sqrtf(se0 / (float)cnt) * 100.0f : 0.0f;
	*max_stock_pp = mx0 * 100.0f;
	*rmse_learn_pp = (cnt > 0) ? sqrtf(se1 / (float)cnt) * 100.0f : 0.0f;
	*max_learn_pp = mx1 * 100.0f;
}

static void assert_curve_monotone_and_finite(const batt_ocv_learn_state_t *st) {
	float prev_soc = -1.0f;
	float prev_wh = -1.0f;
	for (int k = 0; k <= 100; k++) {
		const float v = 3.20f + 0.01f * (float)k;
		batt_ocv_learn_eval_t ev;
		ASSERT_TRUE(batt_ocv_learn_eval(st, v, &ev));
		ASSERT_TRUE(isfinite(ev.ah_soc) && isfinite(ev.wh_level) && isfinite(ev.q_total_ah));
		ASSERT_TRUE(ev.ah_soc > prev_soc);
		ASSERT_TRUE(ev.wh_level > prev_wh);
		prev_soc = ev.ah_soc;
		prev_wh = ev.wh_level;
	}
}

static void test_gate1_partial_rides(const dataset_t *ds, float max_c20_learn_rmse_pp) {
	const int cells = 12;
	const float n_p = 4.0f;
	batt_ocv_learn_state_t st;
	batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, cells, ds->nom_cell_ah * n_p);
	ASSERT_TRUE(st.initialized);
	ASSERT_TRUE(ds->n_rests >= 20);

	// Randomized partial discharges with true SoC withheld, ±10 mV/cell ADC noise, and ±0.2 A pack bias.
	uint32_t rng = 0xCAFEBABEU;
	int accepted = 0;
	for (int ride = 0; ride < 240; ride++) {
		const int a = (int)(lcg_unit(&rng) * (float)(ds->n_rests - 2));
		const int b = a + 1 + (int)(lcg_unit(&rng) * (float)(ds->n_rests - a - 1));
		float vs = ds->rests[a].v_cell + (lcg_unit(&rng) - 0.5f) * 0.02f;
		float ve = ds->rests[b].v_cell + (lcg_unit(&rng) - 0.5f) * 0.02f;
		if (vs > BATT_OCV_LEARN_LIION_VMAX_CELL) {
			vs = BATT_OCV_LEARN_LIION_VMAX_CELL;
		}
		if (ve < BATT_OCV_LEARN_LIION_VMIN_CELL) {
			ve = BATT_OCV_LEARN_LIION_VMIN_CELL;
		}
		const float dq_true = (ds->rests[b].ah_dch - ds->rests[a].ah_dch) * n_p;
		const float bias_a = (lcg_unit(&rng) - 0.5f) * 0.4f; // ±0.2 A pack bias over ~0.25h ride
		const float dq_meas = dq_true + bias_a * 0.25f;
		if (vs - ve >= 0.055f && dq_meas > 0.05f) {
			if (batt_ocv_learn_observe(&st, vs, ve, dq_meas)) {
				accepted++;
			}
		}
	}
	ASSERT_TRUE(accepted >= 150);
	ASSERT_TRUE(!st.pack_mismatch);
	assert_curve_monotone_and_finite(&st);

	float c20_s_rmse = 0, c20_s_max = 0, c20_l_rmse = 0, c20_l_max = 0;
	eval_c20_band(ds, &st, 3.20f, 4.20f, &c20_s_rmse, &c20_s_max, &c20_l_rmse, &c20_l_max);

	float drv_s_rmse = 0, drv_s_max = 0, drv_l_rmse = 0, drv_l_max = 0;
	eval_drive_esr(ds, &st, cells, n_p, &drv_s_rmse, &drv_s_max, &drv_l_rmse, &drv_l_max);

	batt_ocv_learn_eval_t ev;
	ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.70f, &ev));

	printf("[Gate 1 | %-11s] C20 OCV stock=%.2f%% (max=%.2f%%) -> learn=%.2f%% (max=%.2f%%) | "
			"Drive(ESR) stock=%.2f%% -> learn=%.2f%% | q_tot=%.2f/%.2fAh cov=%.2f\n",
			ds->name, c20_s_rmse, c20_s_max, c20_l_rmse, c20_l_max,
			drv_s_rmse, drv_l_rmse, ev.q_total_ah, ds->q32_cell_ah * n_p, ev.coverage);

	ASSERT_TRUE(c20_l_rmse < c20_s_rmse);
	ASSERT_TRUE(c20_l_rmse < max_c20_learn_rmse_pp);
	ASSERT_TRUE(drv_l_rmse < drv_s_rmse);
}

static void test_gate2_restricted_wrong_qusable(const dataset_t *ds) {
	const int cells = 12;
	const float n_p = 4.0f;
	rest_pt_t *mid = malloc((size_t)ds->n_rests * sizeof(rest_pt_t));
	ASSERT_TRUE(mid != NULL);
	if (!mid) {
		return;
	}
	int nm = 0;
	for (int i = 0; i < ds->n_rests; i++) {
		if (ds->rests[i].v_cell >= 3.65f && ds->rests[i].v_cell <= 4.00f) {
			mid[nm++] = ds->rests[i];
		}
	}
	ASSERT_TRUE(nm >= 10);
	if (nm < 10) {
		free(mid);
		return;
	}

	const float true_usable_ah = ds->q32_cell_ah * n_p;
	const float scales[2] = { 1.25f, 0.75f };
	for (int s = 0; s < 2; s++) {
		batt_ocv_learn_state_t st;
		// Configure exact +25% / -25% error relative to measured usable [3.20, 4.20] capacity
		// (inverting batt_soc_usable_ah()'s 0.85 factor so st.q_usable == true_usable * scales[s]).
		batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, cells,
				(true_usable_ah * scales[s]) / 0.85f);

		float q_prior_low[9];
		for (int b = 0; b < 9; b++) {
			q_prior_low[b] = st.q[b];
		}

		uint32_t rng = 0x12345678U + (uint32_t)s;
		for (int r = 0; r < 120; r++) {
			const int a = (int)(lcg_unit(&rng) * (float)(nm - 2));
			const int b = a + 1 + (int)(lcg_unit(&rng) * (float)(nm - a - 1));
			float vs = mid[a].v_cell + (lcg_unit(&rng) - 0.5f) * 0.01f;
			float ve = mid[b].v_cell + (lcg_unit(&rng) - 0.5f) * 0.01f;
			if (vs > 4.00f) {
				vs = 4.00f;
			}
			if (ve < 3.65f) {
				ve = 3.65f;
			}
			const float dq = (mid[b].ah_dch - mid[a].ah_dch) * n_p;
			if (vs - ve >= 0.055f && dq > 0.05f) {
				ASSERT_TRUE(batt_ocv_learn_observe(&st, vs, ve, dq));
			}
		}

		for (int b = 0; b < 9; b++) {
			ASSERT_TRUE(fabsf(st.q[b] - q_prior_low[b]) < 1e-6f);
			ASSERT_TRUE(batt_ocv_learn_bin_confidence(&st, b) == 0.0f);
		}
		assert_curve_monotone_and_finite(&st);

		float low_s_rmse = 0, low_s_max = 0, low_l_rmse = 0, low_l_max = 0;
		eval_c20_band(ds, &st, 3.20f, 3.60f, &low_s_rmse, &low_s_max, &low_l_rmse, &low_l_max);

		batt_ocv_learn_eval_t ev;
		ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.80f, &ev));
		printf("[Gate 2 | %-11s %.2fx] alpha=%.3f q_tot=%.2f/%.2fAh | 0-40%% RMSE stock=%.2f%% -> learn=%.2f%%\n",
				ds->name, scales[s], ev.alpha, ev.q_total_ah, true_usable_ah,
				low_s_rmse, low_l_rmse);

		if (s == 0) {
			ASSERT_TRUE(ev.alpha < 0.85f);
		} else {
			ASSERT_TRUE(ev.alpha > 1.05f);
		}
		ASSERT_TRUE(!ev.pack_mismatch);
		// Unobserved 0-40% error must stay within +0.50 pp of static prior (zero low-bin corruption).
		ASSERT_TRUE(low_l_rmse <= low_s_rmse + 0.50f);
	}
	free(mid);
}

static void test_gate3_aged_fade(const dataset_t *pan_ds, const char *fade_path) {
	// Measure actual start vs end 1C discharge capacity fade from Panasonic 18650PF data.
	FILE *f = fopen(fade_path, "r");
	ASSERT_TRUE(f != NULL);
	if (!f) {
		return;
	}
	char line[128];
	ASSERT_TRUE(fgets(line, sizeof(line), f) != NULL);
	float q_start = 0.0f, q_end = 0.0f;
	char stage[16];
	float v = 0.0f, ah = 0.0f;
	while (fgets(line, sizeof(line), f)) {
		if (sscanf(line, "%15[^,],%f,%f", stage, &v, &ah) == 3 &&
				isfinite(v) && isfinite(ah)) {
			if (strcmp(stage, "start") == 0 && ah > q_start) {
				q_start = ah;
			}
			if (strcmp(stage, "end") == 0 && ah > q_end) {
				q_end = ah;
			}
		}
	}
	fclose(f);
	ASSERT_TRUE(q_start > 2.5f && q_end > 2.0f && q_end < q_start);
	const float measured_fade = q_end / q_start; // ~0.870 (-13.0% 1C fade)

	const int cells = 12;
	const float n_p = 4.0f;
	const float fade_ratios[2] = { measured_fade, 0.78f }; // measured end-of-tests + 22% aged fade
	for (int fidx = 0; fidx < 2; fidx++) {
		const float fade = fade_ratios[fidx];
		batt_ocv_learn_state_t st;
		// Pack still configured to nominal fresh capacity (11.6 Ah), while actual cell capacity faded.
		batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, cells, pan_ds->nom_cell_ah * n_p);

		uint32_t rng = 0xA9E00001U + (uint32_t)fidx;
		for (int ride = 0; ride < 240; ride++) {
			const int a = (int)(lcg_unit(&rng) * (float)(pan_ds->n_rests - 2));
			const int b = a + 1 + (int)(lcg_unit(&rng) * (float)(pan_ds->n_rests - a - 1));
			float vs = pan_ds->rests[a].v_cell;
			float ve = pan_ds->rests[b].v_cell;
			const float dq = (pan_ds->rests[b].ah_dch - pan_ds->rests[a].ah_dch) * n_p * fade;
			if (vs - ve >= 0.055f && dq > 0.05f) {
				ASSERT_TRUE(batt_ocv_learn_observe(&st, vs, ve, dq));
			}
		}
		assert_curve_monotone_and_finite(&st);

		float s_rmse = 0, s_max = 0, l_rmse = 0, l_max = 0;
		eval_c20_band(pan_ds, &st, 3.20f, 4.20f, &s_rmse, &s_max, &l_rmse, &l_max);
		batt_ocv_learn_eval_t ev;
		ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.70f, &ev));
		const float expected_usable = pan_ds->q32_cell_ah * n_p * fade;

		printf("[Gate 3 | Uniform fade %.0f%% SOH] OCV stock=%.2f%% -> learn=%.2f%% | q_tot=%.2f / %.2fAh\n",
				fade * 100.0f, s_rmse, l_rmse, ev.q_total_ah, expected_usable);

		ASSERT_TRUE(!ev.pack_mismatch);
		ASSERT_TRUE(l_rmse < 0.45f * s_rmse);
		ASSERT_TRUE(fabsf(ev.q_total_ah - expected_usable) <= 0.08f * expected_usable);
	}

	// Online aging transition: train first on 100% fresh cycles (~11.53 Ah) until p[i] shrinks,
	// then transition to 78% SOH (8.99 Ah) and verify capacity error shrinks >5x.
	batt_ocv_learn_state_t st_online;
	batt_ocv_learn_init(&st_online, BATTERY_TYPE_LIION_3_0__4_2, cells, pan_ds->nom_cell_ah * n_p);
	uint32_t rng_fresh = 0xA9E0F000U;
	for (int ride = 0; ride < 240; ride++) {
		const int a = (int)(lcg_unit(&rng_fresh) * (float)(pan_ds->n_rests - 2));
		const int b = a + 1 + (int)(lcg_unit(&rng_fresh) * (float)(pan_ds->n_rests - a - 1));
		float vs = pan_ds->rests[a].v_cell;
		float ve = pan_ds->rests[b].v_cell;
		const float dq = (pan_ds->rests[b].ah_dch - pan_ds->rests[a].ah_dch) * n_p;
		if (vs - ve >= 0.055f && dq > 0.05f) {
			ASSERT_TRUE(batt_ocv_learn_observe(&st_online, vs, ve, dq));
		}
	}
	batt_ocv_learn_eval_t ev_fresh;
	ASSERT_TRUE(batt_ocv_learn_eval(&st_online, 3.70f, &ev_fresh));
	const float exp_78 = pan_ds->q32_cell_ah * n_p * 0.78f;
	const float err_before = fabsf(ev_fresh.q_total_ah - exp_78);
	ASSERT_TRUE(err_before > 1.5f);

	uint32_t rng_age = 0xA9E0FADEU;
	for (int ride = 0; ride < 400; ride++) {
		const int a = (int)(lcg_unit(&rng_age) * (float)(pan_ds->n_rests - 2));
		const int b = a + 1 + (int)(lcg_unit(&rng_age) * (float)(pan_ds->n_rests - a - 1));
		float vs = pan_ds->rests[a].v_cell;
		float ve = pan_ds->rests[b].v_cell;
		const float dq = (pan_ds->rests[b].ah_dch - pan_ds->rests[a].ah_dch) * n_p * 0.78f;
		if (vs - ve >= 0.055f && dq > 0.05f) {
			ASSERT_TRUE(batt_ocv_learn_observe(&st_online, vs, ve, dq));
		}
	}
	batt_ocv_learn_eval_t ev_age;
	ASSERT_TRUE(batt_ocv_learn_eval(&st_online, 3.70f, &ev_age));
	const float err_after = fabsf(ev_age.q_total_ah - exp_78);
	printf("[Gate 3 | Online 100->78%% SOH] q_tot %.2f -> %.2f / %.2fAh (err %.2f -> %.2fAh)\n",
			ev_fresh.q_total_ah, ev_age.q_total_ah, exp_78, err_before, err_after);
	ASSERT_TRUE(!ev_age.pack_mismatch);
	ASSERT_TRUE(err_after < 0.25f * err_before);
	ASSERT_TRUE(err_after <= 0.06f * exp_78);
}

static void test_gate4_faults_and_dropouts(const dataset_t *ds) {
	const int cells = 12;
	const float n_p = 4.0f;
	batt_ocv_learn_state_t st;
	batt_ocv_learn_init(&st, BATTERY_TYPE_LIION_3_0__4_2, cells, ds->nom_cell_ah * n_p);

	uint32_t rng = 0xFA017000U;
	for (int step = 0; step < 260; step++) {
		const int a = (int)(lcg_unit(&rng) * (float)(ds->n_rests - 2));
		const int b = a + 1 + (int)(lcg_unit(&rng) * (float)(ds->n_rests - a - 1));
		float vs = ds->rests[a].v_cell + (lcg_unit(&rng) - 0.5f) * 0.02f;
		float ve = ds->rests[b].v_cell + (lcg_unit(&rng) - 0.5f) * 0.02f;
		if (vs > BATT_OCV_LEARN_LIION_VMAX_CELL) {
			vs = BATT_OCV_LEARN_LIION_VMAX_CELL;
		}
		if (ve < BATT_OCV_LEARN_LIION_VMIN_CELL) {
			ve = BATT_OCV_LEARN_LIION_VMIN_CELL;
		}
		const float dq_true = (ds->rests[b].ah_dch - ds->rests[a].ah_dch) * n_p;
		if (vs - ve < 0.055f || dq_true <= 0.05f) {
			continue;
		}

		// Every 10th step inject an external charge reversal (must reject cleanly).
		if (step % 10 == 3) {
			ASSERT_TRUE(!batt_ocv_learn_observe(&st, ve, vs, dq_true));
			continue;
		}
		// Every 12th step inject unmeasured off-charger charge jump (3.5x apparent Ah excess).
		if (step % 12 == 5) {
			ASSERT_TRUE(batt_ocv_learn_observe(&st, vs, ve, dq_true * 3.5f));
			continue;
		}
		// Every 15th step inject transient single-peer CAN dropout (50% current missing).
		if (step % 15 == 7) {
			ASSERT_TRUE(batt_ocv_learn_observe(&st, vs, ve, dq_true * 0.50f));
			continue;
		}

		const float bias = (lcg_unit(&rng) - 0.5f) * 0.4f * 0.25f;
		if (dq_true + bias > 0.05f) {
			ASSERT_TRUE(batt_ocv_learn_observe(&st, vs, ve, dq_true + bias));
		}
	}

	assert_curve_monotone_and_finite(&st);
	float c20_s_rmse = 0, c20_s_max = 0, c20_l_rmse = 0, c20_l_max = 0;
	eval_c20_band(ds, &st, 3.20f, 4.20f, &c20_s_rmse, &c20_s_max, &c20_l_rmse, &c20_l_max);

	batt_ocv_learn_eval_t ev;
	ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.70f, &ev));
	printf("[Gate 4 | Faults %-6s] OCV stock=%.2f%% -> learn=%.2f%% | q_tot=%.2f/%.2fAh mismatch=%d\n",
			ds->name, c20_s_rmse, c20_l_rmse, ev.q_total_ah, ds->q32_cell_ah * n_p,
			ev.pack_mismatch ? 1 : 0);

	ASSERT_TRUE(!ev.pack_mismatch);
	ASSERT_TRUE(c20_l_rmse < c20_s_rmse);

	// Sustained CAN outage (under-counted 0.2x Ah on meaningful span -> mismatch_lo) and
	// 5x over-count wrong-pack fault (mismatch_hi) both latch without corrupting q_total_ah.
	const float q_before_fault = ev.q_total_ah;
	batt_ocv_learn_state_t st_lo = st;
	const float span_34_38 = st_lo.q_usable * (
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.80f) -
			batt_soc_ocv_to_soc(BATTERY_TYPE_LIION_3_0__4_2, 3.40f));
	for (int k = 0; k < 20; k++) {
		ASSERT_TRUE(batt_ocv_learn_observe(&st_lo, 3.80f, 3.40f, 0.20f * span_34_38));
	}
	ASSERT_TRUE(st_lo.pack_mismatch);
	batt_ocv_learn_eval_t ev_lo;
	ASSERT_TRUE(batt_ocv_learn_eval(&st_lo, 3.70f, &ev_lo));
	ASSERT_TRUE(fabsf(ev_lo.q_total_ah - q_before_fault) < 1e-4f);

	for (int k = 0; k < 20; k++) {
		ASSERT_TRUE(batt_ocv_learn_observe(&st, 3.90f, 3.50f, 30.0f));
	}
	ASSERT_TRUE(st.pack_mismatch);
	ASSERT_TRUE(batt_ocv_learn_eval(&st, 3.70f, &ev));
	ASSERT_TRUE(fabsf(ev.q_total_ah - q_before_fault) < 1e-4f);
}

int main(void) {
	dataset_t lg = { .name = "LG_HG2", .nom_cell_ah = 3.0f };
	dataset_t pan = { .name = "Pan_18650PF", .nom_cell_ah = 2.9f };

	lg.n_c20 = load_c20_csv("data/lg_hg2_c20.csv", &lg.c20, &lg.q32_cell_ah);
	lg.n_rests = load_rests_csv("data/lg_hg2_rests.csv", &lg.rests);
	lg.n_drive = load_drive_csv("data/lg_hg2_drive.csv", &lg.drive);

	pan.n_c20 = load_c20_csv("data/pan_18650pf_c20.csv", &pan.c20, &pan.q32_cell_ah);
	pan.n_rests = load_rests_csv("data/pan_18650pf_rests.csv", &pan.rests);
	pan.n_drive = load_drive_csv("data/pan_18650pf_drive.csv", &pan.drive);

	ASSERT_TRUE(lg.n_c20 > 100 && lg.n_rests >= 20 && lg.n_drive > 500 &&
			isfinite(lg.q32_cell_ah) && lg.q32_cell_ah > 0.1f);
	ASSERT_TRUE(pan.n_c20 > 100 && pan.n_rests >= 20 && pan.n_drive > 500 &&
			isfinite(pan.q32_cell_ah) && pan.q32_cell_ah > 0.1f);

	if (g_failures == 0) {
		test_gate1_partial_rides(&lg, 2.0f);
		test_gate1_partial_rides(&pan, 2.5f);
		test_gate2_restricted_wrong_qusable(&lg);
		test_gate2_restricted_wrong_qusable(&pan);
		test_gate3_aged_fade(&pan, "data/pan_18650pf_fade.csv");
		test_gate4_faults_and_dropouts(&lg);
		test_gate4_faults_and_dropouts(&pan);
	}

	free(lg.c20);
	free(lg.rests);
	free(lg.drive);
	free(pan.c20);
	free(pan.rests);
	free(pan.drive);

	if (g_failures > 0) {
		fprintf(stderr, "batt_ocv_replay FAILED (%d failures)\n", g_failures);
		return 1;
	}
	printf("batt_ocv_replay ALL GATES PASSED\n");
	return 0;
}
