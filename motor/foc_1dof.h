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
	uint8_t cnt; // Cycles that the condition for entering or leaving has been met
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
	float esc_phase;
	float esc_torque_lp;
	float esc_grad;
} foc_1dof_state;

#endif /* FOC_1DOF_H_ */
