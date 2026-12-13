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

#include "batt_esr.h"
#include "utils_math.h"
#include <float.h>
#include <math.h>
#include <string.h>

static float exact_alpha(float tau_s, float dt) {
	if (dt <= 0.0f) {
		return 0.0f;
	}
	if (tau_s <= 0.0f) {
		return 1.0f;
	}
	const float x = dt / tau_s;
	if (x >= 10.0f) {
		return 1.0f;
	}
	if (x < 0.1f) {
		// 4th-order Taylor matches (1 - e^-x) with ~1e-7 relative accuracy without cancellation.
		return x * (1.0f - x * (0.5f - x * ((1.0f / 6.0f) - x * (1.0f / 24.0f))));
	}
	return 1.0f - expf(-x);
}

static void advance_fit_age(batt_esr_state_t *st, float dt) {
	if (isfinite(dt) && dt > 0.0f) {
		if (dt >= 4294967.0f) {
			st->time_since_fit_ms = UINT32_MAX;
		} else {
			const uint32_t dt_ms = (uint32_t)(dt * 1000.0f);
			if (UINT32_MAX - st->time_since_fit_ms < dt_ms) {
				st->time_since_fit_ms = UINT32_MAX;
			} else {
				st->time_since_fit_ms += dt_ms;
			}
		}
	}
}

static void reset_ewls_stats(batt_esr_state_t *st) {
	st->s_ii = 0.0f;
	st->s_iv = 0.0f;
	st->s_vv = 0.0f;
	st->w_ex = 0.0f;
	st->x2_env = 0.0f;
}

static float voltage_ref_baseline(const batt_esr_state_t *st, float v_in) {
	if (st && st->filter_valid && isfinite(st->v_slow) && st->v_slow > v_in) {
		return st->v_slow;
	}
	return v_in;
}

static float selected_resistance_unclamped(const batt_esr_state_t *st) {
	if (!st) {
		return 0.0f;
	}
	if (st->override_enabled) {
		return (isfinite(st->r_override_ohm) && st->r_override_ohm > 0.0f) ? st->r_override_ohm : 0.0f;
	}
	return (st->est_valid && isfinite(st->r_ohm) && st->r_ohm > 0.0f) ? st->r_ohm : 0.0f;
}

float batt_esr_max_ohm(float v_ref) {
	float r = (isfinite(v_ref) && v_ref > 0.0f) ? (BATT_ESR_MAX_OHM_PER_V * v_ref) : 1.0f;
	return (r > BATT_ESR_MIN_OHM_BOUND) ? r : BATT_ESR_MIN_OHM_BOUND;
}

static uint32_t build_status_flags(const batt_esr_state_t *st, uint32_t event_flags) {
	uint32_t flags = event_flags;
	if (!st->v_valid) flags |= BATT_ESR_STATUS_INVALID_VOLTAGE;
	if (!st->i_valid) flags |= BATT_ESR_STATUS_INVALID_CURRENT;
	if (st->meas_valid) flags |= BATT_ESR_STATUS_MEAS_VALID;
	if (st->est_valid) flags |= BATT_ESR_STATUS_EST_VALID;
	if (st->override_enabled) flags |= BATT_ESR_STATUS_OVERRIDE;
	if (st->compensated) flags |= BATT_ESR_STATUS_COMPENSATED;
	if (st->comp_clamped) flags |= BATT_ESR_STATUS_COMP_CLAMPED;
	if (st->low_excitation) flags |= BATT_ESR_STATUS_LOW_EXCITATION;
	if (st->poor_fit) flags |= BATT_ESR_STATUS_POOR_FIT;
	return flags;
}

void batt_esr_init(batt_esr_state_t *st) {
	if (!st) {
		return;
	}
	memset(st, 0, sizeof(*st));
	st->low_excitation = true;
	st->status_flags = build_status_flags(st, BATT_ESR_STATUS_NONE);
}

void batt_esr_reset(batt_esr_state_t *st) {
	if (!st) {
		return;
	}
	const bool override_enabled = st->override_enabled;
	const float r_override_ohm = st->r_override_ohm;
	memset(st, 0, sizeof(*st));
	st->low_excitation = true;
	st->override_enabled = override_enabled;
	st->r_override_ohm = r_override_ohm;
	st->status_flags = build_status_flags(st, BATT_ESR_STATUS_NONE);
}

void batt_esr_apply_ctrl(batt_esr_state_t *st, batt_esr_ctrl_sync_t *cur,
		const batt_esr_ctrl_sync_t *next) {
	if (!st || !cur || !next) {
		return;
	}
	if (next->invalidate_gen != cur->invalidate_gen) {
		batt_esr_reset(st);
		batt_esr_set_override(st, false, 0.0f);
		cur->invalidate_gen = next->invalidate_gen;
		cur->override_enabled = false;
		cur->r_override_ohm = 0.0f;
	}
	if (next->reset_gen != cur->reset_gen) {
		batt_esr_reset(st);
		cur->reset_gen = next->reset_gen;
	}
	if (next->override_gen != cur->override_gen ||
			next->override_enabled != cur->override_enabled ||
			next->r_override_ohm != cur->r_override_ohm) {
		batt_esr_set_override(st, next->override_enabled, next->r_override_ohm);
		cur->override_enabled = next->override_enabled;
		cur->r_override_ohm = next->r_override_ohm;
		cur->override_gen = next->override_gen;
	}
}

void batt_esr_notify_discontinuity(batt_esr_state_t *st) {
	if (!st) {
		return;
	}
	st->filter_valid = false;
	st->x2_env = 0.0f;
	st->holdoff_s = BATT_ESR_TAU_SLOW_S * 0.5f;
}

void batt_esr_set_override(batt_esr_state_t *st, bool enable, float r_ohm) {
	if (!st) {
		return;
	}
	st->override_enabled = enable;
	if (enable && isfinite(r_ohm) && r_ohm >= 0.0f) {
		st->r_override_ohm = (r_ohm == 0.0f) ? 0.0f : r_ohm;
	} else if (enable) {
		st->r_override_ohm = 0.0f;
	}
}

float batt_esr_get_learned_resistance(const batt_esr_state_t *st) {
	return (st && st->est_valid && isfinite(st->r_ohm) && st->r_ohm > 0.0f) ? st->r_ohm : 0.0f;
}

float batt_esr_get_override_resistance(const batt_esr_state_t *st) {
	return (st && st->override_enabled && isfinite(st->r_override_ohm) && st->r_override_ohm > 0.0f) ?
			st->r_override_ohm : 0.0f;
}

float batt_esr_get_usable_resistance(const batt_esr_state_t *st, float v_ref) {
	float r_use = selected_resistance_unclamped(st);
	utils_truncate_number(&r_use, 0.0f, batt_esr_max_ohm(v_ref));
	return r_use;
}

float batt_esr_get_uncertainty(const batt_esr_state_t *st) {
	return st ? st->r_std_ohm : 0.0f;
}

float batt_esr_get_r_squared(const batt_esr_state_t *st) {
	return st ? st->r_sq : 0.0f;
}

float batt_esr_get_time_since_fit_s(const batt_esr_state_t *st) {
	return st ? (float)st->time_since_fit_ms * 0.001f : 0.0f;
}

float batt_esr_display_voltage_step(const batt_esr_state_t *st, float previous, float alpha) {
	// v_comp falls back to terminal voltage when current is missing. A finite
	// pair rejected by the estimator must instead leave the display unchanged.
	if (!st || !st->v_valid || (!st->meas_valid && (st->status_flags & BATT_ESR_STATUS_DISCONTINUITY)) ||
			!isfinite(st->v_comp) || st->v_comp <= 0.0f ||
			!isfinite(alpha) || alpha <= 0.0f || alpha > 1.0f) {
		return previous;
	}
	return previous > 0.0f ? previous + alpha * (st->v_comp - previous) : st->v_comp;
}

static float compensate_with_ref(const batt_esr_state_t *st, float v_in, float i_batt, float v_ref,
		bool *compensated_out, bool *clamped_out) {
	if (compensated_out) {
		*compensated_out = false;
	}
	if (clamped_out) {
		*clamped_out = false;
	}
	if (!isfinite(v_in) || v_in <= 0.0f) {
		return 0.0f;
	}
	if (!st || !isfinite(i_batt) || i_batt == 0.0f) {
		return v_in;
	}

	const float r_raw = selected_resistance_unclamped(st);
	const float r_max = batt_esr_max_ohm(v_ref);
	bool clamped = false;
	float r_use = r_raw;
	if (r_use > r_max) {
		r_use = r_max;
		clamped = true;
	}
	if (r_use <= 0.0f) {
		return v_in;
	}

	float delta_v = i_batt * r_use;
	const float delta_max = BATT_ESR_MAX_COMP_FRAC * v_in;
	if (!isfinite(delta_v)) {
		delta_v = (i_batt > 0.0f) ? delta_max : -delta_max;
		clamped = true;
	} else if (delta_v > delta_max) {
		delta_v = delta_max;
		clamped = true;
	} else if (delta_v < -delta_max) {
		delta_v = -delta_max;
		clamped = true;
	}

	float v_comp = v_in + delta_v;
	if (v_comp < 0.0f) {
		v_comp = 0.0f;
		clamped = true;
	} else if (!isfinite(v_comp)) {
		v_comp = v_in;
		clamped = true;
	}

	if (compensated_out) {
		*compensated_out = (v_comp != v_in);
	}
	if (clamped_out) {
		*clamped_out = clamped;
	}
	return v_comp;
}

float batt_esr_compensate(const batt_esr_state_t *st, float v_in, float i_batt) {
	return compensate_with_ref(st, v_in, i_batt, voltage_ref_baseline(st, v_in), NULL, NULL);
}

static bool update_ewls_stats(batt_esr_state_t *st, float v_in, float i_batt, float dt,
		bool can_mode) {
	const float tau_fast = can_mode ? BATT_ESR_CAN_TAU_FAST_S : BATT_ESR_TAU_FAST_S;
	const float tau_slow = can_mode ? BATT_ESR_CAN_TAU_SLOW_S : BATT_ESR_TAU_SLOW_S;
	const float af = exact_alpha(tau_fast, dt);
	const float as = exact_alpha(tau_slow, dt);
	const float a_env = exact_alpha(can_mode ? (2.0f * BATT_ESR_CAN_TAU_FAST_S) : BATT_ESR_ENV_TAU_S, dt);

	st->v_fast += af * (v_in - st->v_fast);
	st->v_slow += as * (v_in - st->v_slow);
	st->i_fast += af * (i_batt - st->i_fast);
	st->i_slow += as * (i_batt - st->i_slow);

	const float x = st->i_fast - st->i_slow;
	const float y = -(st->v_fast - st->v_slow);
	const float xx = x * x;
	const float xy = x * y;
	const float yy = y * y;

	st->x2_env += a_env * (xx - st->x2_env);
	if (!isfinite(xx) || !isfinite(xy) || !isfinite(yy) ||
			!isfinite(st->x2_env) || st->x2_env < 0.0f) {
		reset_ewls_stats(st);
		st->filter_valid = false;
		st->poor_fit = true;
		st->low_excitation = true;
		return false;
	}

	const float floor2 = BATT_ESR_EX_FLOOR_A * BATT_ESR_EX_FLOOR_A;
	const bool active = (st->x2_env > floor2) || (xx > floor2);

	if (!active) {
		st->low_excitation = true;
		return true;
	}

	const float forget = 1.0f - exact_alpha(BATT_ESR_MEM_TAU_S, dt);
	st->s_ii = st->s_ii * forget + dt * xx;
	st->s_iv = st->s_iv * forget + dt * xy;
	st->s_vv = st->s_vv * forget + dt * yy;
	st->w_ex = st->w_ex * forget + dt;

	if (!isfinite(st->s_ii) || !isfinite(st->s_iv) || !isfinite(st->s_vv) ||
			!isfinite(st->w_ex) || !isfinite(st->s_ii * st->s_vv) ||
			st->s_ii < 0.0f || st->s_vv < 0.0f || st->w_ex < 0.0f) {
		reset_ewls_stats(st);
		st->filter_valid = false;
		st->poor_fit = true;
		st->low_excitation = true;
		return false;
	}

	if (st->w_ex < BATT_ESR_MIN_WINDOW_S || st->s_ii <= BATT_ESR_MIN_EX_ENERGY_A2S ||
			st->s_vv <= 1e-8f) {
		st->low_excitation = true;
		return true;
	}

	st->low_excitation = false;

	const float r_cand = st->s_iv / st->s_ii;
	// For zero-intercept OLS R = s_iv / s_ii, SSE = s_vv - R * s_iv (clamped for cancellation).
	float s_ee = st->s_vv - r_cand * st->s_iv;
	if (s_ee < 0.0f) {
		s_ee = 0.0f;
	}

	// Uncentered coefficient of determination (1 - SSE / s_vv = s_iv^2 / (s_ii * s_vv)).
	float r2_cand = (st->s_iv > 0.0f) ? ((st->s_iv * st->s_iv) / (st->s_ii * st->s_vv)) : 0.0f;
	if (r2_cand > 1.0f) {
		r2_cand = 1.0f;
	}

	// Fit-derived uncertainty proxy: heuristic slow-filter autocorrelation DOF (not calibrated for SOP bounds).
	float dof = st->w_ex / tau_slow - 1.0f;
	if (dof < 1.0f) {
		dof = 1.0f;
	}
	const float var_r = (s_ee / dof) / st->s_ii;
	const float std_cand = sqrtf((var_r > 0.0f) ? var_r : 0.0f);

	const float v_ref = voltage_ref_baseline(st, v_in);
	const float r_max = batt_esr_max_ohm(v_ref);

	if (st->s_iv > 0.0f && r2_cand >= BATT_ESR_MIN_R2 && isfinite(r_cand) &&
			r_cand >= 0.0f && r_cand <= r_max) {
		st->r_ohm = r_cand;
		st->r_std_ohm = std_cand;
		st->r_sq = r2_cand;
		st->est_valid = true;
		st->poor_fit = false;
		st->time_since_fit_ms = 0U;
		st->update_count++;
	} else {
		st->poor_fit = true;
		const bool contradicted = (st->s_iv <= 0.0f) || (r2_cand < BATT_ESR_CONTRA_R2) ||
				!isfinite(r_cand) || (r_cand > r_max);
		if (contradicted) {
			st->est_valid = false;
			st->r_ohm = 0.0f;
			st->r_std_ohm = std_cand;
			st->r_sq = r2_cand;
		}
	}
	return true;
}

float batt_esr_step_can(batt_esr_state_t *st, float v_in, float i_batt, float dt, bool can_mode) {
	const bool v_valid = isfinite(v_in) && v_in > 0.0f;
	if (!st) {
		return v_valid ? v_in : 0.0f;
	}

	const bool dt_valid = isfinite(dt) && dt > 0.0f;
	// Keep even the first post-reset sample inside the range whose squared excursion
	// and voltage-current products remain representable as finite floats.
	const bool i_valid = isfinite(i_batt) && fabsf(i_batt) <= (0.5f * sqrtf(FLT_MAX));
	st->status_flags = BATT_ESR_STATUS_NONE;
	st->v_valid = v_valid;
	st->i_valid = i_valid;
	if (dt_valid) {
		advance_fit_age(st, dt);
	}

	if (!v_valid || !i_valid || !dt_valid) {
		batt_esr_notify_discontinuity(st);
		st->meas_valid = false;
		st->compensated = false;
		st->comp_clamped = false;
		st->v_comp = v_valid ? v_in : 0.0f;
		// A finite outlier is a numerical rejection, not a missing current reading.
		const uint32_t events = (v_valid && isfinite(i_batt)) ? BATT_ESR_STATUS_DISCONTINUITY :
				BATT_ESR_STATUS_NONE;
		st->status_flags = build_status_flags(st, events);
		return st->v_comp;
	}

	st->meas_valid = true;
	st->status_flags = BATT_ESR_STATUS_MEAS_VALID;

	bool sample_ok = true;
	uint32_t event_flags = BATT_ESR_STATUS_NONE;
	if (!st->filter_valid || dt > BATT_ESR_DT_MAX_S || st->holdoff_s > 0.0f) {
		if (st->holdoff_s > 0.0f) {
			st->holdoff_s -= dt;
			if (st->holdoff_s < 0.0f) {
				st->holdoff_s = 0.0f;
			}
			event_flags |= BATT_ESR_STATUS_DISCONTINUITY;
		} else if (dt > BATT_ESR_DT_MAX_S) {
			event_flags |= BATT_ESR_STATUS_DISCONTINUITY;
		}
		st->low_excitation = true;
		st->v_fast = v_in;
		st->v_slow = v_in;
		st->i_fast = i_batt;
		st->i_slow = i_batt;
		st->x2_env = 0.0f;
		st->filter_valid = true;
	} else {
		if (!update_ewls_stats(st, v_in, i_batt, dt, can_mode)) {
			sample_ok = false;
			event_flags |= BATT_ESR_STATUS_DISCONTINUITY;
		}
	}

	st->meas_valid = sample_ok;
	if (sample_ok) {
		const float v_ref = voltage_ref_baseline(st, v_in);
		st->v_comp = compensate_with_ref(st, v_in, i_batt, v_ref,
				&st->compensated, &st->comp_clamped);
	} else {
		st->compensated = false;
		st->comp_clamped = false;
		st->v_comp = v_in;
	}
	st->status_flags = build_status_flags(st, event_flags);

	return st->v_comp;
}

float batt_esr_step(batt_esr_state_t *st, float v_in, float i_batt, float dt) {
	return batt_esr_step_can(st, v_in, i_batt, dt, false);
}
