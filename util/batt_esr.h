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

#ifndef BATT_ESR_H_
#define BATT_ESR_H_

#include <stdbool.h>
#include <stdint.h>

// Matched continuous-time band-pass constants [s] isolating transient dV/dI while
// attenuating switching/sensor ripple (< tau_fast) and slow OCV/diffusion drift (> tau_slow).
#define BATT_ESR_TAU_FAST_S			0.08f
#define BATT_ESR_TAU_SLOW_S			1.20f
// Slower matched band-pass constants [s] accommodating asynchronous CAN peer latency.
#define BATT_ESR_CAN_TAU_FAST_S		0.40f
#define BATT_ESR_CAN_TAU_SLOW_S		2.00f
// Fast envelope constant [s] bridging brief zero-crossings without multi-second dead-calm tails.
#define BATT_ESR_ENV_TAU_S			(2.0f * BATT_ESR_TAU_FAST_S)
// Timing gap threshold [s] above which a step is rejected as a discontinuity (> 5 * tau_fast).
#define BATT_ESR_DT_MAX_S			0.50f
// Active-excitation forgetting horizon [s]; paused whenever excitation falls below floor.
#define BATT_ESR_MEM_TAU_S			30.0f
// Band-pass current amplitude floor [A] separating load transients from sensor ripple.
#define BATT_ESR_EX_FLOOR_A			0.30f
// Minimum active integration window [s] and excitation energy [A^2*s] for fitting.
#define BATT_ESR_MIN_WINDOW_S		(2.0f * BATT_ESR_TAU_SLOW_S)
#define BATT_ESR_MIN_EX_ENERGY_A2S	1.50f
// Goodness-of-fit R^2 acceptance and contradiction hysteresis bounds.
#define BATT_ESR_MIN_R2				0.40f
#define BATT_ESR_CONTRA_R2			0.15f
// Numerical safety and output clamping sanity limits (not a battery-specific physical model).
#define BATT_ESR_MAX_OHM_PER_V		0.040f
#define BATT_ESR_MIN_OHM_BOUND		0.50f
#define BATT_ESR_MAX_COMP_FRAC		0.25f

typedef enum {
	BATT_ESR_STATUS_NONE            = 0,
	BATT_ESR_STATUS_MEAS_VALID      = (1U << 0),
	BATT_ESR_STATUS_EST_VALID       = (1U << 1),
	BATT_ESR_STATUS_COMPENSATED     = (1U << 2),
	BATT_ESR_STATUS_OVERRIDE        = (1U << 3),
	BATT_ESR_STATUS_INVALID_VOLTAGE = (1U << 4),
	BATT_ESR_STATUS_INVALID_CURRENT = (1U << 5),
	BATT_ESR_STATUS_DISCONTINUITY   = (1U << 6),
	BATT_ESR_STATUS_LOW_EXCITATION  = (1U << 7),
	BATT_ESR_STATUS_POOR_FIT        = (1U << 8),
	BATT_ESR_STATUS_COMP_CLAMPED    = (1U << 9),
} batt_esr_status_flags_t;

typedef struct {
	bool filter_valid;
	// Retains the last accepted fit across low-excitation/idle periods; callers must check
	// time_since_fit_ms because est_valid does not guarantee freshness across temperature or SoC changes.
	bool est_valid;
	bool override_enabled;
	// Explicit per-channel validity and combined voltage+current validity.
	bool v_valid;
	bool i_valid;
	bool meas_valid;
	// True only when nonzero voltage compensation was applied on the last step.
	bool compensated;
	// True when numerical resistance limits or BATT_ESR_MAX_COMP_FRAC clipped compensation.
	bool comp_clamped;
	// Persistent live model/excitation state preserved across idle steps until updated.
	bool poor_fit;
	bool low_excitation;
	uint32_t status_flags;
	uint32_t update_count;

	// Matched band-pass states and fast excitation envelope.
	float v_fast;
	float v_slow;
	float i_fast;
	float i_slow;
	float x2_env;

	// EWLS sufficient statistics accumulated strictly over active excitation [s].
	float s_ii;
	float s_iv;
	float s_vv;
	float w_ex;
	// Elapsed time since the last accepted fit in milliseconds, saturating after ~49 days.
	uint32_t time_since_fit_ms;
	float holdoff_s;

	// Effective resistance [Ohm], uncalibrated fit-derived uncertainty proxy (not a
	// validated confidence/SOP bound), uncentered fit R^2, manual override, and output.
	float r_ohm;
	float r_std_ohm;
	float r_sq;
	float r_override_ohm;
	float v_comp;
} batt_esr_state_t;

typedef struct {
	bool override_enabled;
	float r_override_ohm;
	uint32_t reset_gen;
	uint32_t invalidate_gen;
	uint32_t override_gen;
} batt_esr_ctrl_sync_t;

void batt_esr_init(batt_esr_state_t *st);
void batt_esr_reset(batt_esr_state_t *st);
void batt_esr_apply_ctrl(batt_esr_state_t *st, batt_esr_ctrl_sync_t *cur,
		const batt_esr_ctrl_sync_t *next);
void batt_esr_notify_discontinuity(batt_esr_state_t *st);
void batt_esr_set_override(batt_esr_state_t *st, bool enable, float r_ohm);
float batt_esr_max_ohm(float v_ref);
float batt_esr_get_learned_resistance(const batt_esr_state_t *st);
float batt_esr_get_override_resistance(const batt_esr_state_t *st);
float batt_esr_get_usable_resistance(const batt_esr_state_t *st, float v_ref);
float batt_esr_get_uncertainty(const batt_esr_state_t *st);
float batt_esr_get_r_squared(const batt_esr_state_t *st);
float batt_esr_get_time_since_fit_s(const batt_esr_state_t *st);
// Pass zero for an unseeded display or after changing packs.
float batt_esr_display_voltage_step(const batt_esr_state_t *st, float previous, float alpha);
float batt_esr_compensate(const batt_esr_state_t *st, float v_in, float i_batt);
float batt_esr_step(batt_esr_state_t *st, float v_in, float i_batt, float dt);
float batt_esr_step_can(batt_esr_state_t *st, float v_in, float i_batt, float dt, bool can_mode);

#endif /* BATT_ESR_H_ */
