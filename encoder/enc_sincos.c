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
#include "foc_math.h"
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

// ENCODER_SIN_VOLTS and ENCODER_COS_VOLTS are ADC_VOLTS(ch) or 0.0 on all boards. s_adc_gain and
// c_adc_gain include V_REG / 4096, so ADC_VOLTS gives the ADC counts here.
#ifdef ADC_VOLTS
#undef ADC_VOLTS
#define ADC_VOLTS(ch) ((float)ADC_Value[ch])
#endif

bool enc_sincos_init(ENCSINCOS_config_t *cfg) {
	memset(&cfg->state, 0, sizeof(ENCSINCOS_state));
	return true;
}

void enc_sincos_deinit(ENCSINCOS_config_t *cfg) {
	memset(&cfg->state, 0, sizeof(ENCSINCOS_state));
}

// Filter the signals and compensate the phase error
static inline __attribute__((always_inline)) void read_signals(ENCSINCOS_config_t *cfg, float *sin_out, float *cos_out) {
	const float one_m_fc = cfg->one_minus_fc;
	const float sin = cfg->state.sin_filter * one_m_fc + (ENCODER_SIN_VOLTS * cfg->s_adc_gain - cfg->s_ofs_gain);
	const float cos = cfg->state.cos_filter * one_m_fc + (ENCODER_COS_VOLTS * cfg->c_adc_gain - cfg->c_ofs_gain);
	cfg->state.sin_filter = sin;
	cfg->state.cos_filter = cos;
	*sin_out = sin;
	*cos_out = cos * cfg->cph_inv + sin * cfg->tph;
}

// atan2(sin, cos) + 180 in degrees, approximated as in utils_fast_atan2. r is the ratio of that
// function with the sign of the quadrant folded in, and enc_qdeg the angle at the middle of each
// quadrant. The amplitude check before keeps |sin| + |cos| > 0.
static inline __attribute__((always_inline)) float signals_to_deg(const foc_consts_t *fk, float sin, float cos) {
	uint32_t sin_bits, cos_bits;
	memcpy(&sin_bits, &sin, sizeof(sin_bits));
	memcpy(&cos_bits, &cos, sizeof(cos_bits));
	const float ac = fabsf(cos);
	const float as = fabsf(sin);
	const float r = (((int32_t)(sin_bits ^ cos_bits) < 0) ? (as - ac) : (ac - as)) / (ac + as);
	const uint32_t quadrant = ((sin_bits >> 30) & 2u) | (cos_bits >> 31);
	return fk->enc_qdeg[quadrant] + (fk->enc_a1 * (r * r) + fk->enc_a2) * r;
}

// The signals are out of range. Count the error and keep the last angle.
static __attribute__((noinline, cold)) float enc_sincos_error(ENCSINCOS_config_t *cfg, bool above_max, uint32_t dt_ticks) {
	float timestep = (float)dt_ticks * (float)(1.0 / TIMER_HZ);
	if (timestep > 1.0f) {
		timestep = 1.0f;
	}
	const float alpha = ema_alpha_tau(1.0f, timestep);
	if (above_max) {
		++cfg->state.signal_above_max_error_cnt;
		ema_step(&cfg->state.signal_above_max_error_rate, 1.0f, alpha);
	} else {
		++cfg->state.signal_below_min_error_cnt;
		ema_step(&cfg->state.signal_low_error_rate, 1.0f, alpha);
	}
	return cfg->state.last_enc_angle;
}

// The angle from valid signals, for any time since the last read
static __attribute__((noinline, cold)) float enc_sincos_angle(
		ENCSINCOS_config_t *cfg, float speed_rad_s, float sin, float cos, uint32_t dt_ticks) {
	float timestep = (float)dt_ticks * (float)(1.0 / TIMER_HZ);
	if (timestep > 1.0f) {
		timestep = 1.0f;
	}
	const float decay = 1.0f - ema_alpha_tau(1.0f, timestep);
	cfg->state.signal_above_max_error_rate *= decay;
	cfg->state.signal_low_error_rate *= decay;

	float angle = signals_to_deg(&g_foc_k, sin, cos) +
			speed_rad_s * (timestep * (float)TIMER_HZ) * cfg->delay_comp_tick;
	utils_norm_angle(&angle);
	cfg->state.last_enc_angle = angle;
	return angle;
}

// The rest of enc_sincos_read_phase_fast for any angle and with the encoder correction
static __attribute__((noinline, cold, noipa)) void enc_sincos_phase_finish_slow(
		ENCSINCOS_config_t *cfg, motor_all_state_t *motor_now, float angle) {
	const mc_configuration *conf_now = motor_now->m_conf;
	utils_norm_angle(&angle);
	cfg->state.last_enc_angle = angle;

	const bool encoder_mode = conf_now->foc_sensor_mode == FOC_SENSOR_MODE_ENCODER ||
			conf_now->foc_sensor_mode == FOC_SENSOR_MODE_ENCODER_AB;
	motor_now->m_phase_out_advance = (encoder_mode && motor_now->m_using_encoder) ?
			(motor_now->m_speed_est_fast * motor_now->p_out_delay) : 0.0f;

	float turns = angle * motor_now->p_enc_scale + motor_now->p_enc_ofs;
	if (UTILS_UNLIKELY(g_backup.enc_corr_en == 1)) {
		int corr_ind = (int)angle;
		utils_truncate_number_int(&corr_ind, 0, 359);
		turns -= (float)g_backup.enc_corr[corr_ind] * (float)(1.0 / 360.0);
	}
	turns -= (float)(int)(turns + 0.5f);
	if (UTILS_UNLIKELY(turns > 0.5f)) {
		turns -= 1.0f;
	}
	motor_now->m_phase_now_encoder = turns * (float)(2.0 * M_PI);
	motor_now->m_enc_ang_deg = angle;
}

static __attribute__((noinline, cold, noipa)) void enc_sincos_phase_error_slow(
		ENCSINCOS_config_t *cfg, motor_all_state_t *motor_now, bool above_max) {
	const uint32_t time_now = timer_time_now();
	const uint32_t dt_ticks = time_now - cfg->state.last_update_time;
	cfg->state.last_update_time = time_now;
	enc_sincos_phase_finish_slow(cfg, motor_now, enc_sincos_error(cfg, above_max, dt_ticks));
}

static __attribute__((noinline, cold, noipa)) void enc_sincos_phase_dt_slow(
		ENCSINCOS_config_t *cfg, motor_all_state_t *motor_now,
		uint32_t dt_ticks, float sin, float cos) {
	enc_sincos_phase_finish_slow(cfg, motor_now,
			enc_sincos_angle(cfg, motor_now->m_speed_est_fast, sin, cos, dt_ticks));
}

/**
 * Read the encoder and set the encoder angle and phase of the motor. In RAM, as the control loop
 * calls it in every interrupt. Reads that are out of range, more than 10 ms apart or that need the
 * encoder correction take the slow functions above.
 */
FOC_ICODERAM void enc_sincos_read_phase_fast(ENCSINCOS_config_t *cfg, motor_all_state_t *motor_now) {
	PROFILE_LINE();
	const foc_consts_t *fk = &g_foc_k;

	float sin, cos;
	read_signals(cfg, &sin, &cos);

	const float module = SQ(sin) + SQ(cos);
	if (UTILS_UNLIKELY(module > fk->enc_amp_hi || module < fk->enc_amp_lo)) {
		enc_sincos_phase_error_slow(cfg, motor_now, module > fk->enc_amp_hi);
		return;
	}
	const float deg180 = signals_to_deg(fk, sin, cos);

	const uint32_t time_now = timer_time_now();
	const uint32_t dt_ticks = time_now - cfg->state.last_update_time;
	cfg->state.last_update_time = time_now;
	if (UTILS_UNLIKELY(dt_ticks >= (uint32_t)(TIMER_HZ / 100))) {
		enc_sincos_phase_dt_slow(cfg, motor_now, dt_ticks, sin, cos);
		return;
	}

	PROFILE_LINE();

	// The error rates decay with a time constant of 1 s. They are >= 0, so their bits are 0 only
	// when both are 0.
	const float dt_f = (float)dt_ticks;
	uint32_t err_hi_bits, err_lo_bits;
	memcpy(&err_hi_bits, &cfg->state.signal_above_max_error_rate, sizeof(err_hi_bits));
	memcpy(&err_lo_bits, &cfg->state.signal_low_error_rate, sizeof(err_lo_bits));
	if (UTILS_UNLIKELY((err_hi_bits | err_lo_bits) != 0u)) {
		const float decay = 1.0f - dt_f * fk->enc_inv_thz;
		cfg->state.signal_above_max_error_rate *= decay;
		cfg->state.signal_low_error_rate *= decay;
	}

	const float speed = motor_now->m_speed_est_fast;
	float angle = deg180 + speed * (dt_f * cfg->delay_comp_tick);
	const float d360 = fk->enc_360;
	if (UTILS_UNLIKELY(!(angle >= 0.0f && angle < d360))) {
		if (angle >= d360) {
			angle -= d360;
		} else if (angle < 0.0f) {
			angle += d360;
		}
		if (UTILS_UNLIKELY(!(angle >= 0.0f && angle < d360))) {
			enc_sincos_phase_finish_slow(cfg, motor_now, angle);
			return;
		}
	}
	if (UTILS_UNLIKELY(g_backup.enc_corr_en == 1)) {
		enc_sincos_phase_finish_slow(cfg, motor_now, angle);
		return;
	}
	PROFILE_LINE();

	cfg->state.last_enc_angle = angle;
	motor_now->m_enc_ang_deg = angle;
	float adv = fk->zero;
	if (motor_now->m_using_encoder) {
		const uint32_t smode = motor_now->m_conf->foc_sensor_mode;
		if (smode == FOC_SENSOR_MODE_ENCODER || smode == FOC_SENSOR_MODE_ENCODER_AB) {
			adv = speed * motor_now->p_out_delay;
		}
	}
	motor_now->m_phase_out_advance = adv;

	float turns = angle * motor_now->p_enc_scale + motor_now->p_enc_ofs;
	turns -= (float)(int)(turns + 0.5f);
	if (UTILS_UNLIKELY(turns > 0.5f)) {
		turns -= 1.0f;
	}
	motor_now->m_phase_now_encoder = turns * fk->two_pi;
}

/**
 * Read the encoder.
 *
 * @param speed_rad_s
 * The electrical speed of the motor, to compensate for the delay of the filter.
 *
 * @return
 * The angle in degrees, range 0 to 360.
 */
float enc_sincos_read_deg_speed(ENCSINCOS_config_t *cfg, float speed_rad_s) {
	float sin, cos;
	read_signals(cfg, &sin, &cos);

	const uint32_t time_now = timer_time_now();
	const uint32_t dt_ticks = time_now - cfg->state.last_update_time;
	cfg->state.last_update_time = time_now;

	const float module = SQ(sin) + SQ(cos);
	if (module > SQ(SINCOS_MAX_AMPLITUDE) || module < SQ(SINCOS_MIN_AMPLITUDE)) {
		return enc_sincos_error(cfg, module > SQ(SINCOS_MAX_AMPLITUDE), dt_ticks);
	}
	return enc_sincos_angle(cfg, speed_rad_s, sin, cos, dt_ticks);
}

float enc_sincos_read_deg(ENCSINCOS_config_t *cfg) {
	return enc_sincos_read_deg_speed(cfg, RPM2RADPS_f(mcpwm_foc_get_rpm_fast()));
}
