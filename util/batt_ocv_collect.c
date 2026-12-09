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

#include "batt_ocv_collect.h"
#include "batt_soc.h"
#include "utils_math.h"
#include <math.h>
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

#define BATT_OCV_COLLECT_VFILT_TAU_S		4.0f
#define BATT_OCV_COLLECT_DVDT_TAU_S			4.0f
#define BATT_OCV_COLLECT_EXT_CHG_DVDT_V_S	0.00012f
#define BATT_OCV_COLLECT_EXT_CHG_DWELL_MS	14000U
#define BATT_OCV_COLLECT_EXT_CHG_WIN_S		7.0f
#define BATT_OCV_COLLECT_EXT_CHG_DECEL_MIN	0.97f
#define BATT_OCV_COLLECT_EXT_CHG_RISE_BASE_S 60.0f
#define BATT_OCV_COLLECT_EXT_CHG_RISE_V		0.035f
#define BATT_OCV_COLLECT_ANCHOR_STALE_V		0.005f
#define BATT_OCV_COLLECT_ANCHOR_STALE_RAW_V	0.010f
#define BATT_OCV_COLLECT_TRIVIAL_AH			1e-5f
#define BATT_OCV_COLLECT_DV_EPS_V			1e-5f

static float clamp_dwell_s(float rest_dwell_req_s) {
	if (!isfinite(rest_dwell_req_s)) {
		return BATT_OCV_COLLECT_REST_DWELL_DEFAULT_S;
	}
	utils_truncate_number(&rest_dwell_req_s,
			BATT_OCV_COLLECT_REST_DWELL_MIN_S,
			BATT_OCV_COLLECT_REST_DWELL_MAX_S);
	return rest_dwell_req_s;
}

static void reset_ext_charge_detector(batt_ocv_collect_state_t *st) {
	st->chg_win_v_sum = 0.0f;
	st->chg_win_dt = 0.0f;
	st->chg_prev_win_v = 0.0f;
	st->chg_prev_win_dt_ms = 0U;
	st->chg_prev_dvdt = 0.0f;
	st->chg_dwell_ms = 0U;
	st->chg_post60_base_v = 0.0f;
	st->chg_prev_valid = false;
}

static void reset_rest_tracking(batt_ocv_collect_state_t *st) {
	st->rest_time_s = 0.0f;
	st->rest_qualified = false;
	st->rest_endpoint_handled = false;
	st->bucket_dt = 0.0f;
	st->bucket_idx = 0U;
	st->bucket_count = 0U;
	st->cur_bucket_min = 0.0f;
	st->cur_bucket_max = 0.0f;
	memset(st->bucket_min, 0, sizeof(st->bucket_min));
	memset(st->bucket_max, 0, sizeof(st->bucket_max));
	reset_ext_charge_detector(st);
}

static void abort_interval(batt_ocv_collect_state_t *st, bool count_abort) {
	if (count_abort && st->in_trip) {
		if (st->abort_count < UINT32_MAX) {
			st->abort_count++;
		}
	}
	st->has_anchor = false;
	st->in_trip = false;
	st->rest_endpoint_handled = false;
	st->v_start_cell = 0.0f;
	st->interval_ah_sum = 0.0f;
	st->interval_ah_comp = 0.0f;
	st->interval_elapsed_s = 0.0f;
	st->interval_elapsed_comp = 0.0f;
}

static void reset_interval_anchor(batt_ocv_collect_state_t *st, float v_cell) {
	if (v_cell >= BATT_OCV_LEARN_LIION_VMIN_CELL &&
			v_cell <= BATT_OCV_LEARN_LIION_VMAX_CELL) {
		st->has_anchor = true;
		st->in_trip = false;
		st->v_start_cell = v_cell;
		st->interval_ah_sum = 0.0f;
		st->interval_ah_comp = 0.0f;
		st->interval_elapsed_s = 0.0f;
		st->interval_elapsed_comp = 0.0f;
	} else {
		abort_interval(st, false);
	}
}

static void kahan_add(float *sum, float *comp, float delta) {
	const float y = delta - *comp;
	const float t = *sum + y;
	*comp = (t - *sum) - y;
	*sum = t;
}

static void push_drift_bucket(batt_ocv_collect_state_t *st, float bmin, float bmax) {
	st->bucket_min[st->bucket_idx] = bmin;
	st->bucket_max[st->bucket_idx] = bmax;
	st->bucket_idx = (uint8_t)((st->bucket_idx + 1U) % BATT_OCV_COLLECT_DRIFT_BUCKETS);
	if (st->bucket_count < BATT_OCV_COLLECT_DRIFT_BUCKETS) {
		st->bucket_count++;
	}
}

static void update_drift_buckets(batt_ocv_collect_state_t *st, float v_cell, float dt) {
	if (st->bucket_dt <= 0.0f) {
		st->cur_bucket_min = v_cell;
		st->cur_bucket_max = v_cell;
	} else {
		if (v_cell < st->cur_bucket_min) {
			st->cur_bucket_min = v_cell;
		}
		if (v_cell > st->cur_bucket_max) {
			st->cur_bucket_max = v_cell;
		}
	}
	st->bucket_dt += dt;

	// Carry excess dt cleanly across bucket rollovers without inflating or truncating intervals.
	for (uint8_t step = 0U;
			step < BATT_OCV_COLLECT_DRIFT_BUCKETS &&
			st->bucket_dt >= (BATT_OCV_COLLECT_DRIFT_BUCKET_S - 1e-4f);
			step++) {
		push_drift_bucket(st, st->cur_bucket_min, st->cur_bucket_max);
		st->bucket_dt -= BATT_OCV_COLLECT_DRIFT_BUCKET_S;
		if (st->bucket_dt <= 1e-4f) {
			st->bucket_dt = 0.0f;
			break;
		}
		st->cur_bucket_min = v_cell;
		st->cur_bucket_max = v_cell;
	}
	if (st->bucket_dt >= BATT_OCV_COLLECT_DRIFT_BUCKET_S) {
		push_drift_bucket(st, v_cell, v_cell);
		st->bucket_dt = 0.0f;
	}
}

static bool rest_drift_within_limit(const batt_ocv_collect_state_t *st) {
	const float req_window_s = (float)BATT_OCV_COLLECT_DRIFT_BUCKETS *
			BATT_OCV_COLLECT_DRIFT_BUCKET_S;
	if (st->rest_time_s < (req_window_s - 1e-4f)) {
		return false;
	}

	const bool include_cur = st->bucket_dt > 0.0f;
	uint8_t max_completed = BATT_OCV_COLLECT_DRIFT_BUCKETS;
	if (include_cur) {
		if (st->bucket_count < (BATT_OCV_COLLECT_DRIFT_BUCKETS - 1U)) {
			return false;
		}
		max_completed = BATT_OCV_COLLECT_DRIFT_BUCKETS - 1U;
	} else if (st->bucket_count < BATT_OCV_COLLECT_DRIFT_BUCKETS) {
		return false;
	}

	const uint8_t n_completed = (st->bucket_count < max_completed) ?
			st->bucket_count : max_completed;
	const uint8_t latest = (uint8_t)((st->bucket_idx + BATT_OCV_COLLECT_DRIFT_BUCKETS - 1U) %
			BATT_OCV_COLLECT_DRIFT_BUCKETS);
	float v_min = include_cur ? st->cur_bucket_min : st->bucket_min[latest];
	float v_max = include_cur ? st->cur_bucket_max : st->bucket_max[latest];

	for (uint8_t k = 0U; k < n_completed; k++) {
		const uint8_t idx = (uint8_t)((st->bucket_idx + BATT_OCV_COLLECT_DRIFT_BUCKETS - 1U - k) %
				BATT_OCV_COLLECT_DRIFT_BUCKETS);
		if (st->bucket_min[idx] < v_min) {
			v_min = st->bucket_min[idx];
		}
		if (st->bucket_max[idx] > v_max) {
			v_max = st->bucket_max[idx];
		}
	}
	return (v_max - v_min) < BATT_OCV_COLLECT_REST_DRIFT_30S_V;
}

static uint16_t sat_ms_from_s(float sec) {
	if (!isfinite(sec) || sec <= 0.0f) {
		return 0U;
	}
	const float ms = sec * 1000.0f + 0.5f;
	if (ms >= 65535.0f) {
		return 65535U;
	}
	return (uint16_t)ms;
}

static bool detect_idle_ext_charger(batt_ocv_collect_state_t *st,
		float v_cell, float dt) {
	if (st->rest_time_s >= BATT_OCV_COLLECT_EXT_CHG_RISE_BASE_S && st->v_filt_valid) {
		if (st->chg_post60_base_v <= 0.0f || st->v_cell_filt < st->chg_post60_base_v) {
			st->chg_post60_base_v = st->v_cell_filt;
		} else if ((st->v_cell_filt - st->chg_post60_base_v) >= BATT_OCV_COLLECT_EXT_CHG_RISE_V &&
				st->dv_cell_dt > 0.0f) {
			return true;
		}
	}

	st->chg_win_v_sum += v_cell * dt;
	st->chg_win_dt += dt;
	if (st->chg_win_dt >= BATT_OCV_COLLECT_EXT_CHG_WIN_S) {
		const float win_avg = st->chg_win_v_sum / st->chg_win_dt;
		if (st->chg_prev_valid) {
			const float prev_win_dt = (float)st->chg_prev_win_dt_ms * 0.001f;
			const float span = 0.5f * (st->chg_win_dt + prev_win_dt);
			const float win_dvdt = (span > 0.0f) ?
					((win_avg - st->chg_prev_win_v) / span) : 0.0f;
			// Require sustained non-decelerating positive slope so exponential
			// post-load polarization rebound decays without aborting, while steady
			// or slow unmetered charging trips cleanly across windows.
			if (win_dvdt > BATT_OCV_COLLECT_EXT_CHG_DVDT_V_S &&
					st->chg_prev_dvdt > BATT_OCV_COLLECT_EXT_CHG_DVDT_V_S &&
					win_dvdt >= BATT_OCV_COLLECT_EXT_CHG_DECEL_MIN * st->chg_prev_dvdt) {
				const uint32_t next_dwell = (uint32_t)st->chg_dwell_ms +
						(uint32_t)sat_ms_from_s(st->chg_win_dt);
				st->chg_dwell_ms = (next_dwell >= 65535U) ? 65535U : (uint16_t)next_dwell;
			} else {
				st->chg_dwell_ms = 0U;
			}
			st->chg_prev_dvdt = win_dvdt;
		}
		st->chg_prev_win_v = win_avg;
		st->chg_prev_win_dt_ms = sat_ms_from_s(st->chg_win_dt);
		st->chg_prev_valid = true;
		st->chg_win_v_sum = 0.0f;
		st->chg_win_dt = 0.0f;
	}

	return st->chg_dwell_ms >= BATT_OCV_COLLECT_EXT_CHG_DWELL_MS;
}

void batt_ocv_collect_init(batt_ocv_collect_state_t *st, float rest_dwell_req_s) {
	if (!st) {
		return;
	}
	memset(st, 0, sizeof(*st));
	st->rest_dwell_req_s = clamp_dwell_s(rest_dwell_req_s);
}

void batt_ocv_collect_reset(batt_ocv_collect_state_t *st) {
	if (!st) {
		return;
	}
	const float dwell = clamp_dwell_s(st->rest_dwell_req_s);
	memset(st, 0, sizeof(*st));
	st->rest_dwell_req_s = dwell;
}

void batt_ocv_collect_set_rest_dwell(batt_ocv_collect_state_t *st, float rest_dwell_req_s) {
	if (!st) {
		return;
	}
	st->rest_dwell_req_s = clamp_dwell_s(rest_dwell_req_s);
}

bool batt_ocv_collect_is_rest_qualified(const batt_ocv_collect_state_t *st) {
	if (!st || !st->initialized) {
		return false;
	}
	return st->rest_qualified;
}

bool batt_ocv_collect_step(batt_ocv_collect_state_t *st,
		const batt_ocv_collect_input_t *in, batt_ocv_learn_state_t *learner) {
	if (!st || !in) {
		return false;
	}

	const float q_usable = batt_soc_usable_ah(in->type, in->si_battery_ah);
	if (!batt_ocv_learn_chemistry_supported(in->type) ||
			in->cells <= 0 || in->cells > INT16_MAX ||
			!isfinite(q_usable) || q_usable <= 0.0f) {
		abort_interval(st, true);
		reset_rest_tracking(st);
		st->v_filt_valid = false;
		st->initialized = false;
		st->type = in->type;
		st->cells = (in->cells > 0 && in->cells <= INT16_MAX) ?
				(int16_t)in->cells : 0;
		st->ah_config = in->si_battery_ah;
		st->q_usable = 0.0f;
		st->allowlist_epoch = in->can_allowlist_epoch;
		return false;
	}

	if (!st->initialized) {
		st->type = in->type;
		st->cells = (int16_t)in->cells;
		st->ah_config = in->si_battery_ah;
		st->q_usable = q_usable;
		st->allowlist_epoch = in->can_allowlist_epoch;
		st->rest_dwell_req_s = clamp_dwell_s(st->rest_dwell_req_s);
		st->initialized = true;
	} else if (in->type != st->type || in->cells != (int)st->cells ||
			fabsf(in->si_battery_ah - st->ah_config) > 1e-6f ||
			in->can_allowlist_epoch != st->allowlist_epoch) {
		abort_interval(st, true);
		reset_rest_tracking(st);
		if (in->type != st->type || in->cells != (int)st->cells) {
			st->v_filt_valid = false;
		}
		st->type = in->type;
		st->cells = (int16_t)in->cells;
		st->ah_config = in->si_battery_ah;
		st->q_usable = q_usable;
		st->allowlist_epoch = in->can_allowlist_epoch;
		return false;
	}

	if (!in->meas_valid || !in->pack_complete || in->ext_charger_detected ||
			in->fault_active || !isfinite(in->v_in) || in->v_in <= 0.0f ||
			!isfinite(in->i_batt_tot) || !isfinite(in->delta_ah_net) ||
			!isfinite(in->dt) || in->dt < 0.0f) {
		abort_interval(st, true);
		reset_rest_tracking(st);
		if (!isfinite(in->v_in) || in->v_in <= 0.0f) {
			st->v_filt_valid = false;
		}
		return false;
	}

	const bool step_load = (in->dt > 0.0f) ?
			(fabsf(in->delta_ah_net) * 3600.0f >= BATT_OCV_COLLECT_REST_CURRENT_A * in->dt) :
			(fabsf(in->delta_ah_net) > BATT_OCV_COLLECT_TRIVIAL_AH);
	const bool is_idle = (fabsf(in->i_batt_tot) < BATT_OCV_COLLECT_REST_CURRENT_A) &&
			!step_load;
	if (st->has_anchor && !is_idle) {
		st->in_trip = true;
	}

	if (st->has_anchor && st->in_trip) {
		kahan_add(&st->interval_ah_sum, &st->interval_ah_comp, in->delta_ah_net);
		if (in->dt > 0.0f) {
			kahan_add(&st->interval_elapsed_s, &st->interval_elapsed_comp, in->dt);
		}
		if (!isfinite(st->interval_ah_sum) || !isfinite(st->interval_elapsed_s) ||
				st->interval_elapsed_s > BATT_OCV_COLLECT_MAX_SPAN_S) {
			abort_interval(st, true);
		}
	}

	if (in->dt <= 0.0f) {
		if (!is_idle) {
			reset_rest_tracking(st);
		}
		return false;
	}

	const float v_cell = in->v_in / (float)in->cells;
	if (!st->v_filt_valid) {
		st->v_cell_filt = v_cell;
		st->dv_cell_dt = 0.0f;
		st->v_filt_valid = true;
	} else {
		const float prev_vf = st->v_cell_filt;
		const float alpha_v = lp_alpha_tau(BATT_OCV_COLLECT_VFILT_TAU_S, in->dt);
		st->v_cell_filt = lp_next(prev_vf, v_cell, alpha_v);
		const float raw_dvdt = (st->v_cell_filt - prev_vf) / in->dt;
		if (isfinite(raw_dvdt)) {
			const float alpha_dv = lp_alpha_tau(BATT_OCV_COLLECT_DVDT_TAU_S, in->dt);
			st->dv_cell_dt = lp_next(st->dv_cell_dt, raw_dvdt, alpha_dv);
		}
	}

	if (!is_idle) {
		reset_rest_tracking(st);
		return false;
	}

	// Catch an immediate idle voltage step (e.g. unplugging or plugging in a charger
	// < 1 s before riding, before the 4 s LPF moves) and clear the stale pre-trip anchor.
	if (!st->in_trip && st->has_anchor &&
			fabsf(v_cell - st->v_start_cell) >= BATT_OCV_COLLECT_ANCHOR_STALE_RAW_V) {
		abort_interval(st, false);
		reset_rest_tracking(st);
		return false;
	}

	st->rest_time_s += in->dt;
	if (detect_idle_ext_charger(st, v_cell, in->dt)) {
		abort_interval(st, true);
		reset_rest_tracking(st);
		return false;
	}

	update_drift_buckets(st, st->v_cell_filt, in->dt);
	const bool qualified = (st->rest_time_s >= st->rest_dwell_req_s) &&
			st->v_filt_valid &&
			(st->chg_dwell_ms == 0U) &&
			(fabsf(st->dv_cell_dt) < BATT_OCV_COLLECT_REST_DVDT_V_S) &&
			rest_drift_within_limit(st);

	if (!qualified) {
		st->rest_qualified = false;
		st->rest_endpoint_handled = false;
		// While still idle before a trip starts, clear a pre-trip anchor if filtered
		// voltage moves materially away (e.g. charger unplugged or plugged in) so an
		// immediate ride cannot inherit charger IR bias.
		if (!st->in_trip && st->has_anchor &&
				fabsf(st->v_cell_filt - st->v_start_cell) >= BATT_OCV_COLLECT_ANCHOR_STALE_V) {
			abort_interval(st, false);
		}
		return false;
	}

	st->rest_qualified = true;
	const float v_end = st->v_cell_filt;

	if (!st->rest_endpoint_handled) {
		st->rest_endpoint_handled = true;
		if (!st->has_anchor) {
			reset_interval_anchor(st, v_end);
			return false;
		}
		if (st->in_trip) {
			// Regen-only / net charge intervals never feed discharge OCV learning.
			if (v_end >= st->v_start_cell || st->interval_ah_sum <= 0.0f) {
				if (st->intervals_rejected < UINT32_MAX) {
					st->intervals_rejected++;
				}
				reset_interval_anchor(st, v_end);
				return false;
			}
			const float dv_drop = st->v_start_cell - v_end;
			const float min_dq = BATT_OCV_COLLECT_MIN_DQ_FRAC * st->q_usable;
			if (dv_drop >= (BATT_OCV_COLLECT_MIN_DV_CELL_V - BATT_OCV_COLLECT_DV_EPS_V) &&
					st->interval_ah_sum >= min_dq) {
				bool emitted = false;
				const bool learner_matches = learner && learner->initialized &&
						(learner->type == st->type) &&
						(learner->cells == (int)st->cells) &&
						(fabsf(learner->ah_config - st->ah_config) <= 1e-6f);
				if (learner_matches &&
						st->v_start_cell <= BATT_OCV_LEARN_LIION_VMAX_CELL &&
						v_end >= BATT_OCV_LEARN_LIION_VMIN_CELL) {
					emitted = batt_ocv_learn_observe(learner,
							st->v_start_cell, v_end, st->interval_ah_sum);
				}
				if (emitted) {
					if (st->intervals_emitted < UINT32_MAX) {
						st->intervals_emitted++;
					}
				} else {
					if (st->intervals_rejected < UINT32_MAX) {
						st->intervals_rejected++;
					}
				}
				reset_interval_anchor(st, v_end);
				return emitted;
			}
			// Small discharge hop (< 0.10 V or < 5% Q_usable): preserve pre-hop anchor
			// so consecutive micro-trips can still aggregate before timeout.
			return false;
		}
	}

	if (!st->in_trip) {
		// Still waiting before riding, recovering from rest-time timeout, or creeping
		// back into [3.20, 4.20] V: keep anchor refreshed at current qualified OCV.
		reset_interval_anchor(st, v_end);
	}
	return false;
}
