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

#ifndef BATT_OCV_LEARN_H_
#define BATT_OCV_LEARN_H_

#include "datatypes.h"
#include <stdbool.h>
#include <stdint.h>

#define BATT_OCV_LEARN_BINS				20
#define BATT_OCV_LEARN_LIION_VMIN_CELL	3.20f
#define BATT_OCV_LEARN_LIION_VMAX_CELL	4.20f
#define BATT_OCV_LEARN_P0				1.0f
#define BATT_OCV_LEARN_PMIN				0.05f
#define BATT_OCV_LEARN_MISMATCH_STREAK	5U

typedef struct {
	float q[BATT_OCV_LEARN_BINS];
	float p[BATT_OCV_LEARN_BINS];
	BATTERY_TYPE type;
	int cells;
	float ah_config;
	float q_usable;
	uint32_t update_count;
	uint32_t consecutive_mismatch;
	int8_t mismatch_sign;
	bool pack_mismatch;
	bool initialized;
} batt_ocv_learn_state_t;

typedef struct {
	float q_rem_ah;
	float q_total_ah;
	float ah_soc;
	float wh_rem;
	float wh_total;
	float wh_level;
	// Accumulated prior-weighted bin confidence over traversed voltage spans
	// (reflects sampled voltage range rather than full independent identifiability).
	float coverage;
	float alpha;
	bool pack_mismatch;
} batt_ocv_learn_eval_t;

bool batt_ocv_learn_chemistry_supported(BATTERY_TYPE type);
void batt_ocv_learn_init(batt_ocv_learn_state_t *st, BATTERY_TYPE type,
		int cells, float si_battery_ah);
void batt_ocv_learn_reset(batt_ocv_learn_state_t *st);

// Ingest one strictly qualified relaxed net-discharge observation over
// per-cell OCV interval [v_end_cell, v_start_cell] with v_start_cell > v_end_cell,
// both endpoints inside the chemistry learning window, and positive discharged Ah.
bool batt_ocv_learn_observe(batt_ocv_learn_state_t *st, float v_start_cell,
		float v_end_cell, float delta_ah_discharged);

// Evaluate effective curve at per-cell OCV v_cell using empirical-Bayes capacity scaling.
bool batt_ocv_learn_eval(const batt_ocv_learn_state_t *st, float v_cell,
		batt_ocv_learn_eval_t *out);

float batt_ocv_learn_ah_soc(const batt_ocv_learn_state_t *st, float v_cell);
float batt_ocv_learn_wh_level(const batt_ocv_learn_state_t *st, float v_cell,
		float *wh_left);
// Per-bin confidence (P0 - p_i) / P0 in [0, 0.95] (floored by PMIN = 0.05 for
// ongoing aging adaptation), matching the weighting used for coverage and alpha.
float batt_ocv_learn_bin_confidence(const batt_ocv_learn_state_t *st, int bin);

#endif /* BATT_OCV_LEARN_H_ */
