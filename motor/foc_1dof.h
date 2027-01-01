/*
	Copyright 2026 Benjamin Vedder	benjamin@vedder.se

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

#ifndef FOC_1DOF_H_
#define FOC_1DOF_H_

#include <stdbool.h>
#include <stdint.h>

// State of the 1-DOF control, see foc_1dof.c. foc_1dof_update is declared in foc_math.h, as it
// uses the motor state that contains this.
typedef struct {
	bool active;
	bool at_limit;
	bool cc_clipped; // The current controllers clipped vq in the last cycle
	uint8_t cnt; // Cycles that the condition for entering or leaving has been met
	bool esc_init; // esc_torque_lp has been seeded
	float id_set; // MTPA currents before field weakening, for the torque target
	float iq_set;
	float delta; // Integrator of the torque loop
	float delta_out; // With the damping, as applied
	float lim_trim; // Correction of the MTPV angle in the flux and ESC modes
	float i_trim; // Reduction of the limit from the current limit
	float i_abs_filter;
	float i_hp; // High-passed current in the direction the voltage moves with delta
	float i_damp; // i_hp low-passed
	float i_proj_last;
	float torque_est; // Normalized, torque / (1.5 * pole pairs)
	float vd_last; // Fundamental voltage of the last output, which is the one applied now
	float vq_last;
	float esc_s; // Symplectic quadrature ESC dither sine
	float esc_c; // Symplectic quadrature ESC dither cosine
	float esc_torque_lp;
	float esc_grad;
	// Precomputed config and dt terms (updated in foc_precalc_values / foc_precalc_live_values)
	float p_overmod; // MAX(foc_overmod_factor, 1.0)
	float p_vleave_scale; // 0.95 * MIN(p_overmod, FOC_OVERMOD_MAX_CURRENT_CTRL)
	float p_torque_alpha; // MIN(1.0, 2*pi*500 * p_dt)
	float p_bw_dt; // p_1dof_bandwidth * p_dt
	float p_02_dt; // 0.2 * p_dt
	float p_035_dt; // 0.35 * p_dt
	float p_3_dt; // 3.0 * p_dt
	float p_esc_filter; // ESC_FILTER * p_dt
	float p_esc_trim_dt; // ESC_TRIM_SCALED * p_dt
	float p_damp_ld; // foc_1dof_damping * p_ld
	float p_r_inv_ld_dt; // foc_motor_r * p_inv_ld * p_dt
	float p_ld_minus_lq; // p_ld - p_lq
} foc_1dof_state;

#endif /* FOC_1DOF_H_ */
