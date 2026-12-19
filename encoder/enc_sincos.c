/*
	Copyright 2016 - 2022 Benjamin Vedder	benjamin@vedder.se
	Copyright 2022 Marcos Chaparro	mchaparro@powerdesigns.ca
	Copyright 2022 Jakub Tomczak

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

#include "enc_sincos.h"

#include "conf_general.h"
#include "ch.h"
#include "hal.h"
#include "stm32f4xx_conf.h"
#include "mcpwm_foc.h"
#include "mc_interface.h"
#include "ema.h"
#include "utils_math.h"
#include "hw.h"
#include "timer.h"

#include <math.h>
#include <string.h>

#define SINCOS_MIN_AMPLITUDE        0.7         // sqrt(sin^2 + cos^2) has to be larger than this
#define SINCOS_MAX_AMPLITUDE        1.3         // sqrt(sin^2 + cos^2) has to be smaller than this

#define PROFILE_LINE()
//#define PROFILE_LINE() FOC_PROFILE_LINE()

bool enc_sincos_init(ENCSINCOS_config_t *cfg) {
	memset(&cfg->state, 0, sizeof(ENCSINCOS_state));
	return true;
}

void enc_sincos_deinit(ENCSINCOS_config_t *cfg) {
	memset(&cfg->state, 0, sizeof(ENCSINCOS_state));
}

// The signals are outside of the valid area. Count the error and keep the last angle.
static __attribute__((noinline, cold)) void enc_sincos_error(ENCSINCOS_config_t *cfg, bool above_max, float alpha) {
	if (above_max) {
		++cfg->state.signal_above_max_error_cnt;
		ema_step(&cfg->state.signal_above_max_error_rate, 1.0, alpha);
	} else {
		++cfg->state.signal_below_min_error_cnt;
		ema_step(&cfg->state.signal_low_error_rate, 1.0, alpha);
	}
}

/**
 * Read the encoder. In RAM, as the control loop reads it in every interrupt.
 *
 * @param speed_rad_s
 * The electrical speed of the motor, to compensate for the delay of the filter.
 *
 * @return
 * The angle in degrees, range 0 to 360.
 */
FOC_ICODERAM float enc_sincos_read_deg_speed(ENCSINCOS_config_t *cfg, float speed_rad_s) {
	PROFILE_LINE();

	float sin = (ENCODER_SIN_VOLTS - cfg->s_offset) * cfg->s_gain;
	float cos = (ENCODER_COS_VOLTS - cfg->c_offset) * cfg->c_gain;

	ema_step(&cfg->state.sin_filter, sin, cfg->filter_constant);
	ema_step(&cfg->state.cos_filter, cos, cfg->filter_constant);
	sin = cfg->state.sin_filter;
	cos = cfg->state.cos_filter;

	PROFILE_LINE();

	// phase error compensation
	cos = cos * cfg->cph_inv + sin * cfg->tph;

	PROFILE_LINE();

	float module = SQ(sin) + SQ(cos);

	const uint32_t time_now = timer_time_now();
	float timestep = (float)(time_now - cfg->state.last_update_time) * (float)(1.0 / TIMER_HZ);
	cfg->state.last_update_time = time_now;
	if (timestep > 1.0) {
		timestep = 1.0;
	}
	const float alpha = ema_alpha_tau(1.0, timestep);

	PROFILE_LINE();

	if (UTILS_UNLIKELY(module > SQ(SINCOS_MAX_AMPLITUDE) || module < SQ(SINCOS_MIN_AMPLITUDE))) {
		enc_sincos_error(cfg, module > SQ(SINCOS_MAX_AMPLITUDE), alpha);
	} else {
		ema_step(&cfg->state.signal_above_max_error_rate, 0.0, alpha);
		ema_step(&cfg->state.signal_low_error_rate, 0.0, alpha);

		PROFILE_LINE();
		float angle = RAD2DEG_f(utils_fast_atan2(sin, cos) + speed_rad_s * timestep * cfg->delay_comp) + 180.0;
		PROFILE_LINE();
		utils_norm_angle(&angle);
		PROFILE_LINE();

		cfg->state.last_enc_angle = angle;
	}

	return cfg->state.last_enc_angle;
}

float enc_sincos_read_deg(ENCSINCOS_config_t *cfg) {
	return enc_sincos_read_deg_speed(cfg, RPM2RADPS_f(mcpwm_foc_get_rpm_fast()));
}
