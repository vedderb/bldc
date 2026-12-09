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

#include "batt_soc.h"
#include "utils_math.h"
#include <float.h>
#include <math.h>
#include <stddef.h>
#include <string.h>

static float lp_alpha_tau(float tau_s, float dt_s) {
	if (!isfinite(tau_s) || tau_s <= 0.0f) {
		return 1.0f;
	}
	if (!isfinite(dt_s) || dt_s <= 0.0f) {
		return 0.0f;
	}
	float omega = dt_s / tau_s;
	if (omega > 0.5f) {
		omega = 0.5f;
	}
	return omega - 0.5f * omega * omega;
}

static float lp_next(float prev, float sample, float alpha) {
	return prev - alpha * (prev - sample);
}

typedef struct {
	float v_cell;
	float soc;
} ocv_point_t;

// Typical resting LiFePO4 (25 C) open-circuit voltage curve across 2.60-3.60 V/cell.
static const ocv_point_t m_lifepo4_ocv_table[] = {
	{ 2.60f, 0.00f },
	{ 2.80f, 0.02f },
	{ 3.00f, 0.05f },
	{ 3.10f, 0.10f },
	{ 3.20f, 0.20f },
	{ 3.25f, 0.30f },
	{ 3.28f, 0.40f },
	{ 3.30f, 0.50f },
	{ 3.31f, 0.60f },
	{ 3.32f, 0.70f },
	{ 3.33f, 0.80f },
	{ 3.35f, 0.90f },
	{ 3.40f, 0.95f },
	{ 3.60f, 1.00f },
};

static float clamp_unit(float x) {
	if (!isfinite(x) || x <= 0.0f) {
		return 0.0f;
	}
	if (x >= 1.0f) {
		return 1.0f;
	}
	return x;
}

static float interp_ocv_table(const ocv_point_t *pts, size_t count, float v_cell) {
	if (count == 0 || !isfinite(v_cell)) {
		return 0.0f;
	}
	if (v_cell <= pts[0].v_cell) {
		return pts[0].soc;
	}
	if (v_cell >= pts[count - 1].v_cell) {
		return pts[count - 1].soc;
	}

	for (size_t i = 0; i + 1 < count; i++) {
		if (v_cell <= pts[i + 1].v_cell) {
			float dv = pts[i + 1].v_cell - pts[i].v_cell;
			if (dv <= 0.0f) {
				return pts[i].soc;
			}
			float t = (v_cell - pts[i].v_cell) / dv;
			return pts[i].soc + t * (pts[i + 1].soc - pts[i].soc);
		}
	}

	return pts[count - 1].soc;
}

batt_soc_policy_t batt_soc_chemistry_policy(BATTERY_TYPE type) {
	switch (type) {
	case BATTERY_TYPE_LIION_3_0__4_2:
		return BATT_SOC_POLICY_FULL_HYBRID;

	case BATTERY_TYPE_LIIRON_2_6__3_6:
		return BATT_SOC_POLICY_KNEE_ONLY;

	case BATTERY_TYPE_LEAD_ACID:
	default:
		return BATT_SOC_POLICY_VOLTAGE_ONLY;
	}
}

float batt_soc_ocv_to_soc(BATTERY_TYPE type, float v_cell) {
	if (!isfinite(v_cell)) {
		return 0.0f;
	}

	switch (type) {
	case BATTERY_TYPE_LIION_3_0__4_2: {
		if (v_cell <= 3.2f) {
			return 0.0f;
		}
		if (v_cell >= 4.2f) {
			return 1.0f;
		}
		float norm_v = utils_map(v_cell, 3.2f, 4.2f, 0.0f, 1.0f);
		return clamp_unit(utils_batt_liion_norm_v_to_capacity(norm_v));
	}

	case BATTERY_TYPE_LIIRON_2_6__3_6: {
		const size_t n = sizeof(m_lifepo4_ocv_table) / sizeof(m_lifepo4_ocv_table[0]);
		return clamp_unit(interp_ocv_table(m_lifepo4_ocv_table, n, v_cell));
	}

	case BATTERY_TYPE_LEAD_ACID: {
		if (v_cell <= 2.1f) {
			return 0.0f;
		}
		if (v_cell >= 2.36f) {
			return 1.0f;
		}
		return clamp_unit(utils_map(v_cell, 2.1f, 2.36f, 0.0f, 1.0f));
	}

	default:
		return 0.0f;
	}
}

float batt_soc_usable_ah(BATTERY_TYPE type, float si_battery_ah) {
	if (!isfinite(si_battery_ah) || si_battery_ah <= 0.0f) {
		return 0.0f;
	}

	switch (type) {
	case BATTERY_TYPE_LIION_3_0__4_2:
		// 0.85 matches the 3.2-4.2 V/cell usable window of the Li-Ion curve.
		return si_battery_ah * 0.85f;

	case BATTERY_TYPE_LIIRON_2_6__3_6:
	case BATTERY_TYPE_LEAD_ACID:
		return si_battery_ah;

	default:
		return 0.0f;
	}
}

static bool batt_soc_wh_voltage_window(BATTERY_TYPE type, float *v_min_cell, float *v_max_cell) {
	switch (type) {
	case BATTERY_TYPE_LIION_3_0__4_2:
		*v_min_cell = 3.2f;
		*v_max_cell = 4.2f;
		return true;

	case BATTERY_TYPE_LIIRON_2_6__3_6:
		*v_min_cell = 2.8f;
		*v_max_cell = 3.6f;
		return true;

	case BATTERY_TYPE_LEAD_ACID:
		*v_min_cell = 2.1f;
		*v_max_cell = 2.36f;
		return true;

	default:
		return false;
	}
}

static float batt_soc_wh_level_from_ocv(float v_min_cell, float v_max_cell,
		float v_cell_clamped, float soc, int cells, float ah_left, float *wh_left) {
	const float v_avg_cell = (v_min_cell + v_max_cell) * 0.5f;
	const float v_left_cell = (v_min_cell + v_cell_clamped) * 0.5f;
	if (wh_left) {
		const float wh = ah_left * v_left_cell * (float)cells;
		*wh_left = (wh > 0.0f) ? (isfinite(wh) ? wh : FLT_MAX) : 0.0f;
	}
	return soc * (v_left_cell / v_avg_cell);
}

static float batt_soc_soc_to_ocv(BATTERY_TYPE type, float soc) {
	float v_min_cell = 0.0f;
	float v_max_cell = 0.0f;
	if (!batt_soc_wh_voltage_window(type, &v_min_cell, &v_max_cell)) {
		return 0.0f;
	}

	soc = clamp_unit(soc);
	float low = v_min_cell;
	float high = v_max_cell;
	for (int i = 0; i < 24; i++) {
		const float mid = (low + high) * 0.5f;
		if (batt_soc_ocv_to_soc(type, mid) < soc) {
			low = mid;
		} else {
			high = mid;
		}
	}
	return (low + high) * 0.5f;
}

static bool curve_matches_pack(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float si_battery_ah) {
	return curve && curve->valid && curve->type == type && cells > 0 &&
			(int)curve->cells == cells && isfinite(curve->q_total_ah) &&
			curve->q_total_ah > 0.0f && isfinite(si_battery_ah) &&
			si_battery_ah > 0.0f && fabsf(curve->ah_config - si_battery_ah) <= 1e-6f;
}

static float effective_usable_ah(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float si_battery_ah) {
	if (curve && curve_matches_pack(curve, type, cells, si_battery_ah)) {
		return curve->q_total_ah;
	}
	return batt_soc_usable_ah(type, si_battery_ah);
}

float batt_soc_ocv_to_soc_curve(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float v_cell) {
	if (curve) {
		float ah_soc = 0.0f;
		if (batt_ocv_curve_eval_v(curve, type, cells, v_cell, &ah_soc, NULL, NULL)) {
			return ah_soc;
		}
	}
	return batt_soc_ocv_to_soc(type, v_cell);
}

float batt_soc_voltage_level_curve(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float si_battery_ah, float v_in, float *wh_left) {
	if (cells <= 0 || !isfinite(v_in)) {
		if (wh_left) {
			*wh_left = 0.0f;
		}
		return 0.0f;
	}

	if (curve && curve_matches_pack(curve, type, cells, si_battery_ah)) {
		float wh_level = 0.0f;
		float wh_rem = 0.0f;
		if (batt_ocv_curve_eval_v(curve, type, cells, v_in / (float)cells,
				NULL, &wh_level, &wh_rem)) {
			if (wh_left) {
				*wh_left = wh_rem;
			}
			return wh_level;
		}
	}

	float v_min_cell = 0.0f;
	float v_max_cell = 0.0f;
	if (!batt_soc_wh_voltage_window(type, &v_min_cell, &v_max_cell)) {
		if (wh_left) {
			*wh_left = 0.0f;
		}
		return 0.0f;
	}

	const float v_cell = v_in / (float)cells;
	const float soc = batt_soc_ocv_to_soc(type, v_cell);
	float v_cell_wh = v_cell;
	utils_truncate_number(&v_cell_wh, v_min_cell, v_max_cell);
	const float ah_usable = batt_soc_usable_ah(type, si_battery_ah);
	return batt_soc_wh_level_from_ocv(v_min_cell, v_max_cell, v_cell_wh,
			soc, cells, soc * ah_usable, wh_left);
}

float batt_soc_voltage_level(BATTERY_TYPE type, int cells, float si_battery_ah,
		float v_in, float *wh_left) {
	return batt_soc_voltage_level_curve(NULL, type, cells, si_battery_ah, v_in, wh_left);
}

void batt_soc_init(batt_soc_state_t *st) {
	if (st) {
		memset(st, 0, sizeof(*st));
	}
}

void batt_soc_reset(batt_soc_state_t *st) {
	batt_soc_init(st);
}

static void reset_charge_window(batt_soc_state_t *st) {
	st->charge_time_s = 0.0f;
	st->charge_win_v_sum = 0.0f;
	st->charge_win_dt = 0.0f;
	st->charge_prev_win_v = 0.0f;
	st->charge_prev_win_dt = 0.0f;
	st->charge_prev_win_valid = false;
}

void batt_soc_set_soc(batt_soc_state_t *st, float soc) {
	if (!st || !isfinite(soc) || st->ah_usable <= 0.0f) {
		return;
	}

	st->soc = clamp_unit(soc);
	st->ah_left = st->soc * st->ah_usable;
	st->ah_comp = 0.0f;
	st->boot_anchored = true;
	st->initialized = true;
	st->boot_settle_s = BATT_SOC_BOOT_SETTLE_S;
	st->rest_time_s = 0.0f;
	reset_charge_window(st);
}

static void apply_ah_delta(batt_soc_state_t *st, float delta_ah_net) {
	if (isfinite(delta_ah_net)) {
		const float adj = delta_ah_net + st->ah_comp;
		const float next = st->ah_left - adj;
		st->ah_comp = adj - (st->ah_left - next);
		st->ah_left = next;
	}
	if (!isfinite(st->ah_left) || st->ah_left <= 0.0f) {
		st->ah_left = 0.0f;
		if (st->ah_comp >= 0.0f || !isfinite(st->ah_comp)) {
			st->ah_comp = 0.0f;
		}
	} else if (st->ah_left >= st->ah_usable) {
		st->ah_left = st->ah_usable;
		if (st->ah_comp <= 0.0f || !isfinite(st->ah_comp)) {
			st->ah_comp = 0.0f;
		}
	}
	st->soc = clamp_unit(st->ah_left / st->ah_usable);
}

static void anchor_from_ocv(batt_soc_state_t *st, const batt_ocv_curve_t *active_curve,
		BATTERY_TYPE type, int cells, float si_battery_ah, float usable, float v_in,
		bool set_boot_settle) {
	const float v_cell = v_in / (float)cells;
	const float soc_ocv = batt_soc_ocv_to_soc_curve(active_curve, type, cells, v_cell);
	st->ah_usable = usable;
	st->soc = soc_ocv;
	st->ah_left = soc_ocv * usable;
	st->ah_comp = 0.0f;
	st->boot_anchored = true;
	if (set_boot_settle) {
		st->boot_settle_s = BATT_SOC_BOOT_SETTLE_S;
	}
	st->rest_time_s = 0.0f;
	reset_charge_window(st);
	st->v_cell_filt = v_cell;
	st->dv_cell_dt = 0.0f;
	st->v_filt_valid = true;
	st->type = type;
	st->cells = cells;
	st->ah_config = si_battery_ah;
}

void batt_soc_step_curve(batt_soc_state_t *st, const batt_ocv_curve_t *curve,
		BATTERY_TYPE type, int cells, float si_battery_ah, float v_in,
		float i_batt_tot, float delta_ah_net, float dt, int batt_filter_const) {
	if (!st) {
		return;
	}

	const batt_soc_policy_t policy = batt_soc_chemistry_policy(type);
	const batt_ocv_curve_t *active_curve = (curve && curve_matches_pack(curve, type, cells, si_battery_ah)) ?
			curve : NULL;
	const float usable = effective_usable_ah(active_curve, type, cells, si_battery_ah);
	if (cells <= 0 || usable <= 0.0f || policy == BATT_SOC_POLICY_VOLTAGE_ONLY) {
		batt_soc_reset(st);
		st->type = type;
		st->cells = cells;
		st->ah_config = si_battery_ah;
		return;
	}

	const float dt_pos = (isfinite(dt) && dt > 0.0f) ? dt : 0.0f;

	if (st->initialized && (type != st->type || cells != st->cells)) {
		if (isfinite(v_in)) {
			anchor_from_ocv(st, active_curve, type, cells, si_battery_ah, usable, v_in, true);
		} else {
			batt_soc_reset(st);
		}
		return;
	}

	if (st->initialized && fabsf(usable - st->ah_usable) > 1e-6f) {
		if (fabsf(si_battery_ah - st->ah_config) <= 1e-6f) {
			const float discharged_ah = st->ah_usable - st->ah_left;
			st->ah_usable = usable;
			st->ah_left = usable - discharged_ah;
			utils_truncate_number(&st->ah_left, 0.0f, usable);
			st->soc = (usable > 0.0f) ? clamp_unit(st->ah_left / usable) : 0.0f;
		} else {
			st->ah_usable = usable;
			st->ah_left = st->soc * usable;
		}
		st->ah_comp = 0.0f;
		st->ah_config = si_battery_ah;
	}

	if (!st->initialized) {
		if (st->cells > 0 && (type != st->type || cells != st->cells)) {
			st->boot_settle_s = 0.0f;
			st->boot_anchored = false;
			st->v_filt_valid = false;
		}
		const bool idle_boot = isfinite(i_batt_tot) &&
				fabsf(i_batt_tot) < BATT_SOC_BOOT_IDLE_THRESH_A;
		if (!st->boot_anchored || idle_boot) {
			if (!isfinite(v_in)) {
				return;
			}
			anchor_from_ocv(st, active_curve, type, cells, si_battery_ah, usable, v_in, false);
		} else {
			if (fabsf(usable - st->ah_usable) > 1e-6f) {
				st->ah_usable = usable;
				st->ah_left = st->soc * usable;
				st->ah_comp = 0.0f;
				st->ah_config = si_battery_ah;
			}
			apply_ah_delta(st, delta_ah_net);
			if (isfinite(v_in)) {
				const float v_cell = v_in / (float)cells;
				st->v_cell_filt = v_cell;
				st->dv_cell_dt = 0.0f;
				st->v_filt_valid = true;
			} else {
				st->v_filt_valid = false;
			}
		}
		st->boot_settle_s += dt_pos;
		if (st->boot_settle_s >= BATT_SOC_BOOT_SETTLE_S) {
			st->initialized = true;
		}
		return;
	}

	apply_ah_delta(st, delta_ah_net);

	if (!isfinite(v_in) || dt_pos <= 0.0f) {
		if (!isfinite(v_in)) {
			st->v_filt_valid = false;
		}
		st->rest_time_s = 0.0f;
		reset_charge_window(st);
		return;
	}

	const float v_cell = v_in / (float)cells;
	if (!st->v_filt_valid) {
		st->v_cell_filt = v_cell;
		st->dv_cell_dt = 0.0f;
		st->v_filt_valid = true;
	} else {
		const float alpha_v = lp_alpha_tau(BATT_SOC_REST_VFILT_TAU_S, dt_pos);
		const float prev_vf = st->v_cell_filt;
		st->v_cell_filt = lp_next(prev_vf, v_cell, alpha_v);
		const float filt_dvdt = (st->v_cell_filt - prev_vf) / dt_pos;
		if (isfinite(filt_dvdt)) {
			st->dv_cell_dt = lp_next(st->dv_cell_dt, filt_dvdt, alpha_v);
		}
	}

	if (!isfinite(i_batt_tot) || fabsf(i_batt_tot) >= BATT_SOC_REST_CURRENT_THRESH_A) {
		st->rest_time_s = 0.0f;
		reset_charge_window(st);
		return;
	}

	const bool in_lifepo4_plateau = (policy == BATT_SOC_POLICY_KNEE_ONLY) &&
			(st->v_cell_filt >= BATT_SOC_LIFEPO4_PLAT_LOW_V) &&
			(st->v_cell_filt <= BATT_SOC_LIFEPO4_PLAT_HIGH_V);
	const float soc_ocv = batt_soc_ocv_to_soc_curve(active_curve, type, cells, st->v_cell_filt);
	const bool charge_eligible = (soc_ocv > st->soc + BATT_SOC_EXT_CHARGE_SOC_MARGIN) &&
			!in_lifepo4_plateau;

	if (!charge_eligible) {
		reset_charge_window(st);
	} else {
		st->charge_win_v_sum += v_cell * dt_pos;
		st->charge_win_dt += dt_pos;
		if (st->charge_win_dt >= BATT_SOC_EXT_CHARGE_WIN_S) {
			const float win_avg = st->charge_win_v_sum / st->charge_win_dt;
			if (st->charge_prev_win_valid) {
				const float win_span = 0.5f * (st->charge_win_dt + st->charge_prev_win_dt);
				const float win_dvdt = (win_span > 0.0f) ?
						(win_avg - st->charge_prev_win_v) / win_span : 0.0f;
				if (win_dvdt > BATT_SOC_EXT_CHARGE_DVDT_V_CELL_S) {
					st->charge_time_s += st->charge_win_dt;
				} else {
					st->charge_time_s = 0.0f;
				}
			}
			st->charge_prev_win_v = win_avg;
			st->charge_prev_win_dt = st->charge_win_dt;
			st->charge_prev_win_valid = true;
			st->charge_win_v_sum = 0.0f;
			st->charge_win_dt = 0.0f;
		}
	}

	if (st->charge_time_s >= BATT_SOC_EXT_CHARGE_DWELL_S && charge_eligible) {
		st->rest_time_s = 0.0f;
		const float alpha = lp_alpha_tau(BATT_SOC_EXT_CHARGE_TAU_S, dt_pos);
		st->soc = clamp_unit(lp_next(st->soc, soc_ocv, alpha));
		st->ah_left = st->soc * st->ah_usable;
		st->ah_comp = 0.0f;
		return;
	}

	if (fabsf(st->dv_cell_dt) < BATT_SOC_REST_DVDT_THRESH_V_CELL_S) {
		st->rest_time_s += dt_pos;
		if (st->rest_time_s >= BATT_SOC_REST_DWELL_S && !in_lifepo4_plateau) {
			const float fc = (batt_filter_const > 0) ? (float)batt_filter_const : 0.0f;
			const float tau_rest = BATT_SOC_REST_BLEND_BASE_TAU_S * (1.0f + fc / 15.0f);
			const float alpha = lp_alpha_tau(tau_rest, dt_pos);
			st->soc = clamp_unit(lp_next(st->soc, soc_ocv, alpha));
			st->ah_left = st->soc * st->ah_usable;
			st->ah_comp = 0.0f;
		}
	} else {
		st->rest_time_s = 0.0f;
	}
}

void batt_soc_step(batt_soc_state_t *st, BATTERY_TYPE type, int cells,
		float si_battery_ah, float v_in, float i_batt_tot, float delta_ah_net,
		float dt, int batt_filter_const) {
	batt_soc_step_curve(st, NULL, type, cells, si_battery_ah, v_in,
			i_batt_tot, delta_ah_net, dt, batt_filter_const);
}

float batt_soc_level_from_soc(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float si_battery_ah, float soc, float ah_left, float *wh_left) {
	if (cells <= 0 || !isfinite(si_battery_ah) || si_battery_ah <= 0.0f ||
			batt_soc_chemistry_policy(type) == BATT_SOC_POLICY_VOLTAGE_ONLY) {
		if (wh_left) {
			*wh_left = 0.0f;
		}
		return 0.0f;
	}

	const float usable = effective_usable_ah(curve, type, cells, si_battery_ah);
	float ah_clamped = isfinite(ah_left) ? ah_left : 0.0f;
	utils_truncate_number(&ah_clamped, 0.0f, usable);
	const float soc_clamped = clamp_unit(soc);

	if (curve && curve_matches_pack(curve, type, cells, si_battery_ah)) {
		float wh_level = 0.0f;
		float wh_rem = 0.0f;
		if (batt_ocv_curve_eval_soc(curve, type, cells, soc_clamped, ah_clamped,
				&wh_level, &wh_rem)) {
			if (wh_left) {
				*wh_left = wh_rem;
			}
			return wh_level;
		}
	}

	float v_min_cell = 0.0f;
	float v_max_cell = 0.0f;
	if (!batt_soc_wh_voltage_window(type, &v_min_cell, &v_max_cell)) {
		if (wh_left) {
			*wh_left = 0.0f;
		}
		return 0.0f;
	}

	const float v_soc_cell = batt_soc_soc_to_ocv(type, soc_clamped);
	return batt_soc_wh_level_from_ocv(v_min_cell, v_max_cell, v_soc_cell,
			soc_clamped, cells, ah_clamped, wh_left);
}

float batt_soc_get_level_curve(const batt_ocv_curve_t *curve, const batt_soc_state_t *st,
		BATTERY_TYPE type, int cells, float si_battery_ah, float v_in, float *wh_left) {
	if (!st || !st->initialized || cells <= 0 ||
			!isfinite(si_battery_ah) || si_battery_ah <= 0.0f ||
			st->ah_usable <= 0.0f || st->type != type || st->cells != cells ||
			batt_soc_chemistry_policy(type) == BATT_SOC_POLICY_VOLTAGE_ONLY) {
		return batt_soc_voltage_level_curve(curve, type, cells, si_battery_ah, v_in, wh_left);
	}

	const float soc = clamp_unit(st->soc);
	const float usable = effective_usable_ah(curve, type, cells, si_battery_ah);
	float ah_left = (fabsf(usable - st->ah_usable) > 1e-6f) ?
			(soc * usable) : st->ah_left;
	return batt_soc_level_from_soc(curve, type, cells, si_battery_ah, soc, ah_left, wh_left);
}

float batt_soc_get_level(const batt_soc_state_t *st, BATTERY_TYPE type, int cells,
		float si_battery_ah, float v_in, float *wh_left) {
	return batt_soc_get_level_curve(NULL, st, type, cells, si_battery_ah, v_in, wh_left);
}
