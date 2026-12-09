/*
	Copyright 2026 VESC Contributors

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

#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC optimize ("Os")
#endif

#include "batt_ocv_learn.h"
#include "batt_soc.h"
#include "utils_math.h"
#include <math.h>
#include <string.h>

#define BATT_OCV_LEARN_MU			0.55f
#define BATT_OCV_LEARN_CONF_DROP	0.28f
#define BATT_OCV_LEARN_REG			0.25f
#define BATT_OCV_LEARN_ALPHA_MIN	0.50f
#define BATT_OCV_LEARN_ALPHA_MAX	1.50f
#define BATT_OCV_LEARN_PRIOR_BETA	0.05f
// 50 mV (1 bin) minimum span with ULP rounding slack (~3e-7 V) for float32 endpoints.
#define BATT_OCV_LEARN_MIN_SPAN_V	0.04999f

static float clamp_unit(float x) {
	if (!isfinite(x) || x <= 0.0f) {
		return 0.0f;
	}
	if (x >= 1.0f) {
		return 1.0f;
	}
	return x;
}

static bool learn_window(BATTERY_TYPE type, float *v_min_cell, float *v_max_cell) {
	if (type == BATTERY_TYPE_LIION_3_0__4_2) {
		*v_min_cell = BATT_OCV_LEARN_LIION_VMIN_CELL;
		*v_max_cell = BATT_OCV_LEARN_LIION_VMAX_CELL;
		return true;
	}
	return false;
}

static float bin_upper_edge(float v_min_cell, float v_max_cell, float dv, int bin) {
	return (bin + 1 >= BATT_OCV_LEARN_BINS) ?
			v_max_cell : (v_min_cell + (float)(bin + 1) * dv);
}

static float bin_prior_ah(BATTERY_TYPE type, float q_usable,
		float v_min_cell, float v_max_cell, float dv, int bin, float v0) {
	const float v1 = bin_upper_edge(v_min_cell, v_max_cell, dv, bin);
	float dsoc = batt_soc_ocv_to_soc(type, v1) - batt_soc_ocv_to_soc(type, v0);
	if (!isfinite(dsoc) || dsoc < 0.0f) {
		dsoc = 0.0f;
	}
	const float floor_q = 1e-4f * q_usable;
	const float q_prior = dsoc * q_usable;
	return (q_prior > floor_q) ? q_prior : floor_q;
}

static float bin_min_ah(float q_prior, float q_usable) {
	const float floor_q = 1e-4f * q_usable;
	const float q_min = 0.05f * q_prior;
	return (q_min > floor_q) ? q_min : floor_q;
}

static float bin_max_ah(float q_prior, float q_usable) {
	const float cap_floor = 0.25f * q_usable;
	const float q_max = 4.0f * q_prior;
	return (q_max > cap_floor) ? q_max : cap_floor;
}

static float bin_confidence_raw(float p_i) {
	if (!isfinite(p_i)) {
		return 0.0f;
	}
	return clamp_unit((BATT_OCV_LEARN_P0 - p_i) / BATT_OCV_LEARN_P0);
}

static float compute_eb_alpha(const batt_ocv_learn_state_t *st,
		float v_min_cell, float v_max_cell, float dv) {
	float q_obs = 0.0f;
	float q_prior_obs = 0.0f;
	float bin_lo = v_min_cell;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float bin_hi = bin_upper_edge(v_min_cell, v_max_cell, dv, i);
		const float c_i = bin_confidence_raw(st->p[i]);
		if (c_i > 0.0f) {
			const float q_prior = bin_prior_ah(st->type, st->q_usable,
					v_min_cell, v_max_cell, dv, i, bin_lo);
			q_obs += c_i * st->q[i];
			q_prior_obs += c_i * q_prior;
		}
		bin_lo = bin_hi;
	}
	if (q_prior_obs <= 1e-6f) {
		return 1.0f;
	}
	const float prior_w = BATT_OCV_LEARN_PRIOR_BETA * st->q_usable;
	float alpha = (q_obs + prior_w) / (q_prior_obs + prior_w);
	if (!isfinite(alpha)) {
		return 1.0f;
	}
	utils_truncate_number(&alpha, BATT_OCV_LEARN_ALPHA_MIN, BATT_OCV_LEARN_ALPHA_MAX);
	return alpha;
}

bool batt_ocv_learn_chemistry_supported(BATTERY_TYPE type) {
	return type == BATTERY_TYPE_LIION_3_0__4_2;
}

void batt_ocv_learn_init(batt_ocv_learn_state_t *st, BATTERY_TYPE type,
		int cells, float si_battery_ah) {
	if (!st) {
		return;
	}
	memset(st, 0, sizeof(*st));

	float v_min_cell = 0.0f;
	float v_max_cell = 0.0f;
	const float q_usable = batt_soc_usable_ah(type, si_battery_ah);
	if (!learn_window(type, &v_min_cell, &v_max_cell) ||
			cells <= 0 || !isfinite(q_usable) || q_usable <= 0.0f) {
		return;
	}

	const float dv = (v_max_cell - v_min_cell) / (float)BATT_OCV_LEARN_BINS;
	st->type = type;
	st->cells = cells;
	st->ah_config = si_battery_ah;
	st->q_usable = q_usable;
	float bin_lo = v_min_cell;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float bin_hi = bin_upper_edge(v_min_cell, v_max_cell, dv, i);
		st->q[i] = bin_prior_ah(type, q_usable, v_min_cell, v_max_cell, dv, i, bin_lo);
		st->p[i] = BATT_OCV_LEARN_P0;
		bin_lo = bin_hi;
	}
	st->initialized = true;
}

void batt_ocv_learn_reset(batt_ocv_learn_state_t *st) {
	if (!st) {
		return;
	}
	if (st->initialized) {
		batt_ocv_learn_init(st, st->type, st->cells, st->ah_config);
	} else {
		memset(st, 0, sizeof(*st));
	}
}

bool batt_ocv_learn_observe(batt_ocv_learn_state_t *st, float v_start_cell,
		float v_end_cell, float delta_ah_discharged) {
	if (!st || !st->initialized || st->q_usable <= 0.0f ||
			!isfinite(v_start_cell) || !isfinite(v_end_cell) ||
			!isfinite(delta_ah_discharged) || delta_ah_discharged <= 0.0f ||
			v_start_cell <= v_end_cell) {
		return false;
	}

	float v_min_cell = 0.0f;
	float v_max_cell = 0.0f;
	if (!learn_window(st->type, &v_min_cell, &v_max_cell)) {
		return false;
	}

	const float v_lo = v_end_cell;
	const float v_hi = v_start_cell;
	if (v_lo < v_min_cell || v_hi > v_max_cell ||
			(v_hi - v_lo) < BATT_OCV_LEARN_MIN_SPAN_V) {
		return false;
	}

	const float dv = (v_max_cell - v_min_cell) / (float)BATT_OCV_LEARN_BINS;
	const float q_bin_avg = st->q_usable / (float)BATT_OCV_LEARN_BINS;
	float w[BATT_OCV_LEARN_BINS];
	float q_prior_arr[BATT_OCV_LEARN_BINS];
	float w_sum = 0.0f;
	float q_hat = 0.0f;
	float span_prior = 0.0f;
	float norm_p_w2_r = 0.0f;

	float bin_lo = v_min_cell;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float bin_hi = bin_upper_edge(v_min_cell, v_max_cell, dv, i);
		const float lo = (v_lo > bin_lo) ? v_lo : bin_lo;
		const float hi = (v_hi < bin_hi) ? v_hi : bin_hi;
		const float wi = (hi > lo) ? clamp_unit((hi - lo) / (bin_hi - bin_lo)) : 0.0f;
		w[i] = wi;
		q_prior_arr[i] = 0.0f;
		if (wi > 0.0f) {
			const float q_prior = bin_prior_ah(st->type, st->q_usable,
					v_min_cell, v_max_cell, dv, i, bin_lo);
			const float r_i = (q_bin_avg > 0.0f) ? (q_prior / q_bin_avg) : 1.0f;
			q_prior_arr[i] = q_prior;
			w_sum += wi;
			q_hat += wi * st->q[i];
			span_prior += wi * q_prior;
			norm_p_w2_r += st->p[i] * wi * wi * r_i;
		}
		bin_lo = bin_hi;
	}

	const float denom = BATT_OCV_LEARN_REG + norm_p_w2_r;
	if (w_sum <= 0.0f || !isfinite(q_hat) || !isfinite(span_prior) ||
			denom <= 0.0f || !isfinite(denom)) {
		return false;
	}

	const float span_hi_ref = (q_hat > span_prior) ? q_hat : span_prior;
	const float span_lo_ref = (q_hat < span_prior) ? q_hat : span_prior;
	const bool mismatch_hi = delta_ah_discharged > (2.0f * span_hi_ref + 0.08f * st->q_usable);
	const bool mismatch_lo = (span_prior > 0.15f * st->q_usable) &&
			(delta_ah_discharged < 0.35f * span_lo_ref);
	const bool is_gross_mismatch = mismatch_hi || mismatch_lo;
	if (is_gross_mismatch) {
		const int8_t sign = mismatch_hi ? 1 : -1;
		if (st->mismatch_sign == sign) {
			if (st->consecutive_mismatch < UINT32_MAX) {
				st->consecutive_mismatch++;
			}
		} else {
			st->mismatch_sign = sign;
			st->consecutive_mismatch = 1U;
		}
		if (st->consecutive_mismatch >= BATT_OCV_LEARN_MISMATCH_STREAK) {
			st->pack_mismatch = true;
		}
	} else if ((span_prior >= 0.08f * st->q_usable) &&
			(delta_ah_discharged <= 1.50f * span_hi_ref) &&
			(delta_ah_discharged >= 0.55f * span_lo_ref)) {
		st->consecutive_mismatch = 0U;
		st->mismatch_sign = 0;
		st->pack_mismatch = false;
	}

	// Never let grossly mismatched or latched-fault observations contaminate st->q or st->p.
	if (!is_gross_mismatch && !st->pack_mismatch) {
		float snr_qual = clamp_unit(span_prior / st->q_usable) / 0.20f;
		utils_truncate_number(&snr_qual, 0.15f, 1.0f);

		const float err_raw = delta_ah_discharged - q_hat;
		float e_max = 0.20f * span_hi_ref;
		const float e_min = 0.05f * st->q_usable;
		if (e_max < e_min) {
			e_max = e_min;
		}

		const float abs_err = fabsf(err_raw);
		const bool clipped = abs_err > e_max;

		float err_clipped = err_raw;
		utils_truncate_number(&err_clipped, -e_max, e_max);

		for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
			const float wi = w[i];
			if (wi > 0.0f) {
				const float q_prior = q_prior_arr[i];
				const float r_i = (q_bin_avg > 0.0f) ? (q_prior / q_bin_avg) : 1.0f;
				const float k_i = (BATT_OCV_LEARN_MU * snr_qual * st->p[i] * wi * r_i) / denom;
				float q_next = st->q[i] + k_i * err_clipped;
				utils_truncate_number(&q_next, bin_min_ah(q_prior, st->q_usable),
						bin_max_ah(q_prior, st->q_usable));
				st->q[i] = q_next;

				// Clipped outliers must not build bin confidence or shrink p[i].
				if (!clipped) {
					float p_scale = 1.0f - BATT_OCV_LEARN_CONF_DROP * snr_qual * wi;
					if (p_scale < 0.0f) {
						p_scale = 0.0f;
					}
					float p_next = st->p[i] * p_scale;
					utils_truncate_number(&p_next, BATT_OCV_LEARN_PMIN, BATT_OCV_LEARN_P0);
					st->p[i] = p_next;
				}
			}
		}
		if (st->update_count < UINT32_MAX) {
			st->update_count++;
		}
	}

	return true;
}

bool batt_ocv_learn_eval(const batt_ocv_learn_state_t *st, float v_cell,
		batt_ocv_learn_eval_t *out) {
	if (!st || !st->initialized || !out || st->cells <= 0 ||
			st->q_usable <= 0.0f || !isfinite(v_cell)) {
		return false;
	}

	float v_min_cell = 0.0f;
	float v_max_cell = 0.0f;
	if (!learn_window(st->type, &v_min_cell, &v_max_cell)) {
		return false;
	}

	const float dv = (v_max_cell - v_min_cell) / (float)BATT_OCV_LEARN_BINS;
	const float alpha = compute_eb_alpha(st, v_min_cell, v_max_cell, dv);
	float v_clamped = v_cell;
	utils_truncate_number(&v_clamped, v_min_cell, v_max_cell);

	float q_rem = 0.0f;
	float q_tot = 0.0f;
	float e_rem_cell = 0.0f;
	float e_tot_cell = 0.0f;
	float cov_prior = 0.0f;

	float bin_lo = v_min_cell;
	for (int i = 0; i < BATT_OCV_LEARN_BINS; i++) {
		const float bin_hi = bin_upper_edge(v_min_cell, v_max_cell, dv, i);
		const float bin_mid = 0.5f * (bin_lo + bin_hi);
		const float c_i = bin_confidence_raw(st->p[i]);
		const float q_prior = bin_prior_ah(st->type, st->q_usable,
				v_min_cell, v_max_cell, dv, i, bin_lo);
		const float q_eff = c_i * st->q[i] + (1.0f - c_i) * alpha * q_prior;

		q_tot += q_eff;
		e_tot_cell += q_eff * bin_mid;
		cov_prior += c_i * q_prior;

		if (v_clamped >= bin_hi) {
			q_rem += q_eff;
			e_rem_cell += q_eff * bin_mid;
		} else if (v_clamped > bin_lo) {
			const float frac = clamp_unit((v_clamped - bin_lo) / (bin_hi - bin_lo));
			const float partial_mid = bin_lo + 0.5f * frac * (bin_hi - bin_lo);
			const float q_part = frac * q_eff;
			q_rem += q_part;
			e_rem_cell += q_part * partial_mid;
		}
		bin_lo = bin_hi;
	}

	const float n_cells = (float)st->cells;
	const float wh_total = e_tot_cell * n_cells;
	const float wh_rem = (e_rem_cell > 0.0f) ? (e_rem_cell * n_cells) : 0.0f;
	if (q_tot <= 0.0f || e_tot_cell <= 0.0f || wh_total <= 0.0f ||
			!isfinite(q_tot) || !isfinite(e_tot_cell) ||
			!isfinite(wh_total) || !isfinite(wh_rem)) {
		return false;
	}

	out->q_rem_ah = q_rem;
	out->q_total_ah = q_tot;
	out->ah_soc = clamp_unit(q_rem / q_tot);
	out->wh_rem = wh_rem;
	out->wh_total = wh_total;
	out->wh_level = clamp_unit(e_rem_cell / e_tot_cell);
	out->coverage = clamp_unit(cov_prior / st->q_usable);
	out->alpha = alpha;
	out->pack_mismatch = st->pack_mismatch;
	return true;
}

float batt_ocv_learn_ah_soc(const batt_ocv_learn_state_t *st, float v_cell) {
	batt_ocv_learn_eval_t ev;
	if (!batt_ocv_learn_eval(st, v_cell, &ev)) {
		return 0.0f;
	}
	return ev.ah_soc;
}

float batt_ocv_learn_wh_level(const batt_ocv_learn_state_t *st, float v_cell,
		float *wh_left) {
	batt_ocv_learn_eval_t ev;
	if (!batt_ocv_learn_eval(st, v_cell, &ev)) {
		if (wh_left) {
			*wh_left = 0.0f;
		}
		return 0.0f;
	}
	if (wh_left) {
		*wh_left = (isfinite(ev.wh_rem) && ev.wh_rem > 0.0f) ? ev.wh_rem : 0.0f;
	}
	return ev.wh_level;
}

float batt_ocv_learn_bin_confidence(const batt_ocv_learn_state_t *st, int bin) {
	if (!st || !st->initialized || bin < 0 || bin >= BATT_OCV_LEARN_BINS) {
		return 0.0f;
	}
	return bin_confidence_raw(st->p[bin]);
}
