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

#ifndef BATT_OCV_COLLECT_H_
#define BATT_OCV_COLLECT_H_

#include "batt_ocv_learn.h"
#include "datatypes.h"
#include <stdbool.h>
#include <stdint.h>

#define BATT_OCV_COLLECT_DRIFT_BUCKETS			6U
#define BATT_OCV_COLLECT_DRIFT_BUCKET_S			5.0f
#define BATT_OCV_COLLECT_REST_CURRENT_A			0.3f
#define BATT_OCV_COLLECT_REST_DVDT_V_S			0.00012f
#define BATT_OCV_COLLECT_REST_DRIFT_30S_V		0.0025f
#define BATT_OCV_COLLECT_REST_DWELL_MIN_S		30.0f
#define BATT_OCV_COLLECT_REST_DWELL_MAX_S		300.0f
#define BATT_OCV_COLLECT_REST_DWELL_DEFAULT_S	90.0f
#define BATT_OCV_COLLECT_MIN_DV_CELL_V			0.10f
#define BATT_OCV_COLLECT_MIN_DQ_FRAC			0.05f
#define BATT_OCV_COLLECT_MAX_SPAN_S				7200.0f

typedef struct {
	BATTERY_TYPE type;
	int cells;
	float si_battery_ah;
	uint32_t can_allowlist_epoch;
	float v_in;
	float i_batt_tot;
	// Net discharged Ah since last step (positive = discharge, negative = regen/charge).
	// Driven from raw coulomb integration; never read from displayed blended SoC.
	float delta_ah_net;
	float dt;
	bool meas_valid;
	bool pack_complete;
	bool ext_charger_detected;
	bool fault_active;
} batt_ocv_collect_input_t;

typedef struct {
	BATTERY_TYPE type;
	float ah_config;
	float q_usable;
	uint32_t allowlist_epoch;
	float rest_dwell_req_s;

	float v_cell_filt;
	float dv_cell_dt;
	float rest_time_s;

	// Trailing 30 s filtered voltage envelope tracked in 5 s circular buckets.
	float bucket_min[BATT_OCV_COLLECT_DRIFT_BUCKETS];
	float bucket_max[BATT_OCV_COLLECT_DRIFT_BUCKETS];
	float cur_bucket_min;
	float cur_bucket_max;
	float bucket_dt;

	// Self-contained external charger idle-rise detector (independent of SoC).
	float chg_win_v_sum;
	float chg_win_dt;
	float chg_prev_win_v;
	float chg_prev_dvdt;
	float chg_post60_base_v;

	// In-flight discharge interval anchored between qualified rest equilibria.
	float v_start_cell;
	float interval_ah_sum;
	float interval_ah_comp;
	float interval_elapsed_s;
	float interval_elapsed_comp;

	uint32_t intervals_emitted;
	uint32_t intervals_rejected;
	uint32_t abort_count;

	int16_t cells;
	uint16_t chg_prev_win_dt_ms;
	uint16_t chg_dwell_ms;
	uint8_t bucket_idx;
	uint8_t bucket_count;
	bool v_filt_valid;
	bool chg_prev_valid;
	bool initialized;
	bool has_anchor;
	bool in_trip;
	bool rest_qualified;
	bool rest_endpoint_handled;
} batt_ocv_collect_state_t;

void batt_ocv_collect_init(batt_ocv_collect_state_t *st, float rest_dwell_req_s);
void batt_ocv_collect_reset(batt_ocv_collect_state_t *st);
void batt_ocv_collect_set_rest_dwell(batt_ocv_collect_state_t *st, float rest_dwell_req_s);
bool batt_ocv_collect_is_rest_qualified(const batt_ocv_collect_state_t *st);

// Advance interval collector one step from raw current/voltage/coulomb inputs.
// Caller must keep `learner` initialized to matching (type, cells, si_battery_ah);
// mismatched learners are rejected without mutation. Returns true when emitted.
bool batt_ocv_collect_step(batt_ocv_collect_state_t *st,
		const batt_ocv_collect_input_t *in, batt_ocv_learn_state_t *learner);

#endif /* BATT_OCV_COLLECT_H_ */
