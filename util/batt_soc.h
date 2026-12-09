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

#ifndef BATT_SOC_H_
#define BATT_SOC_H_

#include "batt_ocv_learn.h"
#include "datatypes.h"
#include <stdbool.h>

#define BATT_SOC_BOOT_SETTLE_S		1.5f
#define BATT_SOC_BOOT_IDLE_THRESH_A	0.5f
#define BATT_SOC_REST_CURRENT_THRESH_A		0.5f
#define BATT_SOC_REST_DVDT_THRESH_V_CELL_S	0.0005f
#define BATT_SOC_REST_DWELL_S				12.0f
#define BATT_SOC_REST_VFILT_TAU_S			2.0f
#define BATT_SOC_REST_BLEND_BASE_TAU_S		30.0f
#define BATT_SOC_LIFEPO4_PLAT_LOW_V			3.10f
#define BATT_SOC_LIFEPO4_PLAT_HIGH_V		3.40f
#define BATT_SOC_EXT_CHARGE_SOC_MARGIN		0.03f
#define BATT_SOC_EXT_CHARGE_DVDT_V_CELL_S	0.0005f
#define BATT_SOC_EXT_CHARGE_WIN_S			1.0f
#define BATT_SOC_EXT_CHARGE_DWELL_S			5.0f
#define BATT_SOC_EXT_CHARGE_TAU_S			10.0f

typedef enum {
	BATT_SOC_POLICY_VOLTAGE_ONLY = 0,
	BATT_SOC_POLICY_FULL_HYBRID,
	BATT_SOC_POLICY_KNEE_ONLY,
} batt_soc_policy_t;

typedef struct {
	float ah_left;
	float ah_comp;
	float ah_usable;
	float soc;
	float boot_settle_s;
	float rest_time_s;
	float charge_time_s;
	float v_cell_filt;
	float dv_cell_dt;
	float charge_win_v_sum;
	float charge_win_dt;
	float charge_prev_win_v;
	float charge_prev_win_dt;
	bool charge_prev_win_valid;
	bool v_filt_valid;
	bool boot_anchored;
	bool initialized;
	BATTERY_TYPE type;
	int cells;
	float ah_config;
} batt_soc_state_t;

batt_soc_policy_t batt_soc_chemistry_policy(BATTERY_TYPE type);
float batt_soc_ocv_to_soc(BATTERY_TYPE type, float v_cell);
float batt_soc_ocv_to_soc_curve(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float v_cell);
float batt_soc_usable_ah(BATTERY_TYPE type, float si_battery_ah);
float batt_soc_voltage_level(BATTERY_TYPE type, int cells, float si_battery_ah,
		float v_in, float *wh_left);
float batt_soc_voltage_level_curve(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float si_battery_ah, float v_in, float *wh_left);

void batt_soc_init(batt_soc_state_t *st);
void batt_soc_reset(batt_soc_state_t *st);
// Override Coulomb charge fraction st->soc (Ah SoC in [0, 1]).
void batt_soc_set_soc(batt_soc_state_t *st, float soc);
// Step coulomb state. Caller provides pre-integrated delta_ah_net (independent
// of dt); dt governs boot settle, voltage filtering, and rest dwell timers.
void batt_soc_step(batt_soc_state_t *st, BATTERY_TYPE type, int cells,
		float si_battery_ah, float v_in, float i_batt_tot, float delta_ah_net,
		float dt, int batt_filter_const);
void batt_soc_step_curve(batt_soc_state_t *st, const batt_ocv_curve_t *curve,
		BATTERY_TYPE type, int cells, float si_battery_ah, float v_in,
		float i_batt_tot, float delta_ah_net, float dt, int batt_filter_const);
// Returns Wh-weighted energy fraction in [0, 1] matching batt_soc_voltage_level(),
// converting st->soc (Ah SoC) via the inverse OCV curve when initialized.
float batt_soc_get_level(const batt_soc_state_t *st, BATTERY_TYPE type, int cells,
		float si_battery_ah, float v_in, float *wh_left);
float batt_soc_get_level_curve(const batt_ocv_curve_t *curve, const batt_soc_state_t *st,
		BATTERY_TYPE type, int cells, float si_battery_ah, float v_in, float *wh_left);
// Convert an arbitrary Coulomb Ah SoC fraction [0, 1] and remaining Ah into Wh level/Wh.
float batt_soc_level_from_soc(const batt_ocv_curve_t *curve, BATTERY_TYPE type,
		int cells, float si_battery_ah, float soc, float ah_left, float *wh_left);

#endif /* BATT_SOC_H_ */
