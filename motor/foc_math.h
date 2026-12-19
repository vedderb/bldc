/*
	Copyright 2016 - 2022 Benjamin Vedder	benjamin@vedder.se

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

#ifndef FOC_MATH_H_
#define FOC_MATH_H_

#include "datatypes.h"
#include "utils_math.h"
#include "ema.h"
#include "foc_1dof.h"
#ifdef FOC_FLUX_OBSERVER
#include "hw.h" // Voltage timing depends on the shunt layout.
#endif

// Types
typedef struct {
	float v_mag_filter;
	float mod_alpha_filter;
	float mod_beta_filter;
	float mod_alpha_measured;
	float mod_beta_measured;
	float mod_alpha_raw;
	float mod_beta_raw;
	float id_target;
	bool id_override_hfi;
	float iq_target;
	float max_duty;
	float duty_now;
	float phase;
	float phase_cos;
	float phase_sin;
	float i_alpha;
	float i_beta;
	float i_abs;
	float i_abs_filter;
	float i_bus;
	float v_bus;
	float v_alpha;
	float v_beta;
	float mod_d;
	float mod_q;
	float mod_q_filter;
	float id;
	float iq;
	float id_filter;
	float iq_filter;
	float vd;
	float vq;
	float vd_int;
	float vq_int;
	bool is_using_phase_filters;
} motor_state_t;

typedef struct {
	int sample_num;
	float avg_current_tot;
	float avg_voltage_tot;
} mc_sample_t;

typedef struct {
	void(*fft_bin0_func)(float*, float*, float*);
	void(*fft_bin1_func)(float*, float*, float*);
	void(*fft_bin2_func)(float*, float*, float*);

	int samples;
	int table_fact;
	float buffer[32];
	float buffer_current[32];
	bool ready;
	int ind;
	bool is_samp_n;
	float sign_last_sample;
	float cos_last, sin_last;
	float prev_sample;
	float prev_sample_d;
	float angle;
	float double_integrator;
	int est_done_cnt;
	float observer_zero_time;
	int flip_cnt;
} hfi_state_t;

typedef struct {
	float x1;
	float x2;
	float lambda_est;
	float l_ia_last; // L * i_alpha of the last update, as L changes with saliency and saturation
	float l_ib_last;
} observer_state;

#ifdef FOC_FLUX_OBSERVER
typedef struct {
	float ld, lq, leak, knee, cross, coupling, gain, dead;
	// From the coefficients, see publish in foc_flux.c
	float iron0; // lq - leak
	float cross_lq; // cross * lq
	float dead_a, dead_b; // dead / 3 and dead / sqrt(3)
	bool ipm;
	bool lq_set; // foc_flux_lq is set
	float angle, speed;
	float psi_d, psi_q;
	float lqq; // Incremental q-axis inductance for current control
	float first_alpha, first_beta;
	float r_bias, z_alpha, z_beta;
	bool tracking;
} foc_flux_state_t;
#endif

#define MC_AUDIO_CHANNELS	4

// Overmodulation limit for the current controllers. Above it most of the request is clipped, so the
// voltage angle follows vd and vq slowly and the integrators need long to leave saturation.
#define FOC_OVERMOD_MAX_CURRENT_CTRL	1.08

typedef enum {
	MC_AUDIO_OFF = 0,
	MC_AUDIO_TABLE,
	MC_AUDIO_SAMPLED,
} mc_audio_mode;

typedef struct {
	mc_audio_mode mode;

	const float *table[MC_AUDIO_CHANNELS];
	int table_len[MC_AUDIO_CHANNELS];
	float table_voltage[MC_AUDIO_CHANNELS];
	float table_freq[MC_AUDIO_CHANNELS];
	float table_pos[MC_AUDIO_CHANNELS];

	// Double-buffered sampled audio
	const int8_t *sample_table[2];
	int sample_table_len[2];
	bool sample_table_filled[2];
	int sample_table_now;
	float sample_freq;
	float sample_pos;
	float sample_voltage;
} mc_audio_state;

typedef enum {
	FOC_PWM_DISABLED = 0,
	FOC_PWM_ENABLED,
	FOC_PWM_FULL_BRAKE
} foc_pwm_mode;

// Dead time compensation as modulation
typedef struct {
	float alpha;
	float beta;
} foc_dt_comp_t;

typedef struct {
	mc_configuration *m_conf;
	mc_state m_state;
	mc_control_mode m_control_mode;
	// The single-byte values are kept together, as each one between floats leaves a 3-byte hole
	bool m_phase_override;
	foc_pwm_mode m_pwm_mode;
	bool m_phase_observer_override;
	bool m_using_encoder;
	bool m_duty_next_set;
	bool m_i_alpha_beta_has_offset;
	bool m_was_control_duty;
	bool duty_was_pi;
	bool m_cc_was_hfi;
	bool m_using_hall;
	bool m_motor_released;
	motor_state_t m_motor_state;
	float m_curr_unbalance;
	float m_currents_adc[3];
	float m_phase_now_override;
	float m_duty_cycle_set;
	float m_id_set;
	float m_iq_set;
	float m_i_fw_set;
	float m_i_fw_override;
	float m_id_override;
	bool m_id_override_en;
	float m_i_in_trim_max;
	float m_i_in_trim_min;
	float m_current_off_delay;
	float m_openloop_speed;
	float m_openloop_phase;
	float m_pos_pid_set;
	float m_speed_pid_set_rpm;
	float m_speed_command_rpm;
	float m_phase_now_observer;
	float m_phase_now_observer_override;
	float m_observer_x1_override;
	float m_observer_x2_override;
	float m_phase_now_encoder;
	float m_phase_now_encoder_no_index;
	float m_enc_ang_deg; // Encoder angle from this control loop iteration
	observer_state m_observer_state;
#ifdef FOC_FLUX_OBSERVER
	foc_flux_state_t m_flux;
#endif
	float m_pll_phase;
	float m_pll_speed;
	float m_speed_est_fast;
	float m_speed_est_faster;
	mc_sample_t m_samples;
	int m_tachometer;
	int m_tachometer_abs;
	float m_pos_pid_now;
	float m_gamma_now;
	float m_phase_out_advance; // Added to the phase in the inverse Park transform, see p_out_delay
	foc_1dof_state m_1dof;
	int m_duty1_next, m_duty2_next, m_duty3_next;
	float m_i_alpha_sample_next;
	float m_i_beta_sample_next;
	float m_i_alpha_sample_with_offset;
	float m_i_beta_sample_with_offset;
	int m_hfi_plot_en;
	float m_hfi_plot_sample;

	// For braking
	float m_br_speed_before;
	float m_br_vq_before;
	int m_br_no_duty_samples;

	float m_duty_abs_filtered;
	float m_duty_filtered;
	float m_duty_i_term;
	float duty_pi_duty_last;
	float duty_pi_iq;
	float duty_pi_limit;
	float m_openloop_angle;
	float m_x1_prev;
	float m_x2_prev;
	float m_phase_before_speed_est;
	int m_tacho_step_last;
	float m_pid_div_angle_last;
	float m_pid_div_angle_accumulator;
	float m_min_rpm_hyst_timer;
	float m_min_rpm_timer;
	float m_pos_i_term;
	float m_pos_prev_error;
	float m_pos_dt_int;
	float m_pos_prev_proc;
	float m_pos_dt_int_proc;
	float m_pos_d_filter;
	float m_pos_d_filter_proc;
	float m_speed_i_term;
	float m_speed_prev_error;
	float m_speed_d_filter;
	int m_ang_hall_int_prev;
	float m_ang_hall;
	float m_ang_hall_rate_limited;
	float m_hall_dt_diff_last;
	float m_hall_dt_diff_now;
	float m_hall_rad_per_sec; // (pi / 3) / m_hall_dt_diff_last

	// Resistance observer
	float m_res_est;
	float m_r_est_state;

	// Temperature-compensated parameters
	float m_res_temp_comp;
	float m_current_ki_temp_comp;

	// Pre-calculated values
	float p_lq;
	float p_ld;
	float p_inv_ld; // 1.0 / p_ld
	float p_inv_ld_lq; // (1.0/lq - 1.0/ld)
	float p_inv_ld_lq_inv; // 1.0 / p_inv_ld_lq
	float p_v2_v3_inv_avg_half; // (0.5/ld + 0.5/lq)
	float p_overmod_radius; // Modulation request for the fundamental foc_overmod_factor, see foc_overmod_radius
	float p_mtpa_gain; // 1.0 / (4.0 * foc_motor_ld_lq_diff) for MTPA, 0.0 without saliency
	float p_1dof_radius; // Same without the limit for the current controllers
	float p_1dof_bandwidth;
	float p_duty_norm;
	float p_fs;
	float p_dt;
	float p_out_delay; // Time from the current sample to the centre of the voltage computed from it
	float p_alpha_vdq;
	float p_alpha_duty;
	float p_alpha_v_bus;
	float p_alpha_mod_q;
	float p_alpha_speed_fast;
	float p_alpha_speed_faster;
	foc_dt_comp_t p_dt_comp[8]; // Indexed with the signs of the phase currents, see foc_precalc_values
	float p_sl_erpm_span_inv; // 1.0 / (sl_erpm - sl_erpm_start)
	float p_pid_ang_div_inv; // 1.0 / p_pid_ang_div
	float p_fw_backoff_gain; // fw_backoff / fw_current_max
	float p_fw_ramp_rate; // Field weakening ramp rate in A/s
	bool p_fw_enabled; // Field weakening is configured (see foc_run_fw)
	bool p_pid_ang_div_active; // p_pid_ang_div is not 1.0

	// Values from parameters that can be written directly to the active configuration, such
	// as the limits. They are updated at 1 kHz, see foc_precalc_live_values.
	float p_fw_duty_start; // Duty cycle where field weakening starts, 2.0 when foc_fw_duty_start turns it off
	float p_fw_duty_span_inv; // 1.0 / (l_max_duty - p_fw_duty_start)
	float p_hfi_voltage_slope; // Increase of the HFI voltage with the q-axis current in V/A
	float p_sat_comp_gain; // foc_sat_comp / l_current_max
	float p_flux_linkage_inv; // 1.0 / foc_motor_flux_linkage
#ifdef FOC_FLUX_OBSERVER
	float p_flux_current_inv; // Inverse drive current for the flux pickup gain
	float p_flux_kp_per_rad; // Pickup gain per rad/s of electrical speed
#endif
	float p_1dof_mtpv_k; // (p_lq - p_ld) / (foc_motor_flux_linkage * p_lq), 0 without saliency

	// Values for foc_svm, see foc_precalc_svm
	uint32_t p_svm_top; // Top value of the PWM timer
	float p_svm_half_top;
	float p_svm_alpha_gain; // -1/3 * p_svm_top
	float p_svm_beta_gain; // ONE_BY_SQRT3 * p_svm_top
	int p_svm_t_max; // Highest compare value, from l_max_duty

	// The large ones are last, so that the values above can be reached with
	// the offset of a single load or store instruction.
	hfi_state_t m_hfi;

	// Audio Modulation
	mc_audio_state m_audio;
} motor_all_state_t;

// Functions
void foc_run_pid_control_pos(bool index_found, float dt, motor_all_state_t *motor);
void foc_run_pid_control_speed(bool index_found, float dt, motor_all_state_t *motor);
float foc_correct_hall(float angle, float dt, motor_all_state_t *motor, int hall_val);
void foc_run_fw(motor_all_state_t *motor, float dt);
void foc_precalc_values(motor_all_state_t *motor);
float foc_overmod_radius(float fund, float max_duty);
bool foc_1dof_run(motor_all_state_t *motor, float dt, float v_lin, float *voltage_normalize);
bool foc_1dof_enter(motor_all_state_t *motor, float dt, float v_lin, float *voltage_normalize);
void foc_precalc_live_values(motor_all_state_t *motor);
void foc_precalc_svm(motor_all_state_t *motor, uint32_t top);
#ifdef FOC_FLUX_OBSERVER
void foc_flux_configure(motor_all_state_t *motor);
void foc_observer_update_legacy_call(float v_alpha, float v_beta, float i_alpha, float i_beta,
		float dt, observer_state *state, float *phase, motor_all_state_t *motor);
void foc_flux_update(motor_all_state_t *motor, observer_state *state, float *phase,
		float i_alpha, float i_beta, float dt);
void foc_flux_stop(motor_all_state_t *motor);

static inline bool foc_flux_controls_angle(const motor_all_state_t *motor) {
	return motor->m_flux.tracking && !motor->m_using_encoder &&
			!motor->m_using_hall && !motor->m_phase_override;
}

// The observer needs both voltage vectors even while a sensor supplies
// the control angle. Save the first just before interpolation replaces it.
static inline float foc_flux_interpolate(motor_all_state_t *motor, float dt) {
	const motor_state_t *st = &motor->m_motor_state;
	motor->m_flux.first_alpha = st->mod_alpha_raw;
	motor->m_flux.first_beta = st->mod_beta_raw;
	if (foc_flux_controls_angle(motor)) {
		return st->phase + 1.25f * motor->m_flux.speed * motor->p_dt;
	}
	return st->phase + motor->m_speed_est_fast * dt * 0.5f;
}

// The ADC samples at a zero vector and the new compares latch at the
// following zero vector. Lead only the voltage by the time to its centre.
// The Park transform must keep the angle at which current was sampled.
static inline __attribute__((always_inline)) float foc_flux_lead(const motor_all_state_t *motor) {
	mc_foc_control_sample_mode mode = motor->m_conf->foc_control_sample_mode;
	float lead = motor->m_flux.speed * motor->p_dt;
#ifdef HW_HAS_PHASE_SHUNTS
	if (mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		lead *= 1.5f;
	}
#endif
	if (mode == FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL) {
		lead *= .75f;
	}
	if (UTILS_UNLIKELY(fabsf(lead) > .7f)) {
		lead = lead > 0.f ? .7f : -.7f;
	}
	return lead;
}

#endif

/**
 * Rotate the output voltage by the angle that the rotor turns until it is applied. That is
 * a small angle, which the series give more exactly than the sine and cosine of the whole
 * angle, and with much less work.
 */
static inline __attribute__((always_inline)) void foc_rotate_lead(float lead, float *alpha, float *beta) {
	float s, c;
	if (UTILS_UNLIKELY(fabsf(lead) > .7f)) {
		utils_fast_sincos_call(lead, &s, &c);
	} else {
		const float u = lead * lead;
		s = lead * (1.f + u * (u * (1.f / 120.f) - 1.f / 6.f));
		c = 1.f + u * (u * (1.f / 24.f) - .5f);
	}
	const float a = *alpha, b = *beta;
	*alpha = c * a - s * b;
	*beta = c * b + s * a;
}

#ifdef FOC_FLUX_OBSERVER
static inline float foc_deadtime_fraction(const mc_configuration *conf) {
	return conf->foc_dt_us * (1e-6f * conf->foc_f_zv);
}

// Fundamental of the bridge drop as a fraction of the DC link. The
// phase-current sign has a 4/pi fundamental, and modulation maps to
// phase voltage with a factor of 2/3.
static inline float foc_deadtime_fundamental(float dead) {
	return (8.f / (3.f * (float)M_PI)) * dead;
}
#endif

// The functions below are inlined as they are small and called from the FOC interrupt

// Speed is least reliable around an HFI reversal. Below the electrical
// pole, let the current controller supply more of the back-EMF voltage.
// Coast and catch must subtract the same amount from the PI preload.
static inline float foc_bemf(const mc_configuration *conf, float speed) {
	float emf = speed * conf->foc_motor_flux_linkage;
#ifdef HFI_SAT_FOC
	if (conf->foc_sensor_mode == FOC_SENSOR_MODE_HFI_SAT &&
			conf->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX) {
		float x = fabsf(speed) * conf->foc_motor_l;
		emf *= x / (x + conf->foc_motor_r);
	}
#endif
	return emf;
}

/**
 * Run 1-DOF control instead of the current controllers when they have saturated at the
 * voltage limit. Call it before the current controllers.
 *
 * @param v_lin
 * Voltage limit without overmodulation, see control_current.
 *
 * @param voltage_normalize
 * Set to 1.5 / v_bus when true is returned, as 1-DOF control gets it together with what it divides by.
 *
 * @return
 * True if 1-DOF control has set vd and vq, false if the current controllers should run.
 */
static inline bool foc_1dof_update(motor_all_state_t *motor, float dt, float v_lin, float *voltage_normalize) {
	foc_1dof_state *st = &motor->m_1dof;

	if (st->active) {
		return foc_1dof_run(motor, dt, v_lin, voltage_normalize);
	}

	const mc_configuration *conf = motor->m_conf;
	if (conf->foc_1dof_mode == FOC_1DOF_MODE_OFF) {
		return false;
	}

	// The conditions for entering that are seldom met, so that the rest of them, which is in flash, is not
	// called before that. The flux estimate divides by the speed, and at low back-EMF there is voltage left
	// anyway. Braking and speed control below their minimum speed set the voltage to 0, where the model
	// would divide by it. The integrators wind up to the voltage limit when the current controllers saturate.
	const motor_state_t *state_m = &motor->m_motor_state;
	const float v_int_sq = SQ(state_m->vd_int) + SQ(state_m->vq_int);
	if (!(v_lin > 0.0) || !(fabsf(motor->m_speed_est_fast) * conf->foc_motor_flux_linkage > 0.5 * v_lin) ||
			!(v_int_sq >= SQ(0.98 * v_lin * motor->p_overmod_radius))) {
		st->cnt = 0;
		return false;
	}

	return foc_1dof_enter(motor, dt, v_lin, voltage_normalize);
}

// Used in two places of the HFI injection, so the compiler has to be told to inline it.
static inline __attribute__((always_inline)) void foc_hfi_adjust_angle(float ang_err,
		motor_all_state_t *motor, float dt) {
	mc_configuration *conf = motor->m_conf;
	utils_truncate_number_abs(&ang_err, conf->foc_hfi_max_err);

	// TODO: Check if ratio between these is sane or introduce separate gains
	const float gain_int = 4000.0 * conf->foc_hfi_gain;
	const float gain_int2 = 10.0 * conf->foc_hfi_gain;
	motor->m_hfi.double_integrator += ang_err * gain_int2;
	utils_truncate_number_abs(&motor->m_hfi.double_integrator, fabsf(motor->m_speed_est_fast));
	motor->m_hfi.angle -= dt * (gain_int * ang_err + motor->m_hfi.double_integrator);
	utils_norm_angle_rad((float*)&motor->m_hfi.angle);
	motor->m_hfi.ready = true;
}

/**
 * @brief svm Space vector modulation. Magnitude must not be larger than sqrt(3)/2, or 0.866 to avoid overmodulation.
 *        See https://github.com/vedderb/bldc/pull/372#issuecomment-962499623 for a full description.
 * @param alpha voltage
 * @param beta Park transformed and normalized voltage
 * @param motor has the values that depend on the peak value of the PWM counter, see foc_precalc_svm.
 * @param tAout PWM duty cycle phase A (0 = off all of the time, the peak value = on all of the time)
 * @param tBout PWM duty cycle phase B
 * @param tCout PWM duty cycle phase C
 */
static inline void foc_svm(float alpha, float beta, const motor_all_state_t *motor,
				uint32_t* tAout, uint32_t* tBout, uint32_t* tCout) {
	// Inverse Clarke transform, scaled to timer counts. The difference between two
	// phases is the on-time of the vector between them, e.g. va - vb = t1 in sector 1.
	//   va = 2/3 * alpha
	//   vb = -1/3 * alpha + 1/sqrt(3) * beta
	//   vc = -1/3 * alpha - 1/sqrt(3) * beta
	const float va_half_neg = alpha * motor->p_svm_alpha_gain;
	const float vbc_diff_half = beta * motor->p_svm_beta_gain;
	const float va = -2.0 * va_half_neg;
	const float vb = va_half_neg + vbc_diff_half;
	const float vc = va_half_neg - vbc_diff_half;

	// Centre the pulses, so that the highest and the lowest phase are equally far from the
	// ends of the PWM period. That splits the zero vectors V0 and V7 equally. As the phases
	// sum to zero, -(max + min) is the middle one. vb and vc are equally far from va_half_neg
	// on either side, so the middle one is va limited to the range between them.
	// The comparisons are written so that NaN ends up in all three phases, which then
	// get the compare value 0.
	const float vbc_span = fabsf(vbc_diff_half);
	const float middle_min = va_half_neg - vbc_span;
	const float middle_max = va_half_neg + vbc_span;
	float middle = va;
	if (!(middle <= middle_max)) {
		middle = middle_max;
	}
	if (!(middle >= middle_min)) {
		middle = middle_min;
	}
	const float offset = motor->p_svm_half_top + 0.5f * middle;

	// PWM timings
	int tA = va + offset;
	int tB = vb + offset;
	int tC = vc + offset;

	const int t_max = motor->p_svm_t_max;
	utils_truncate_number_int(&tA, 0, t_max);
	utils_truncate_number_int(&tB, 0, t_max);
	utils_truncate_number_int(&tC, 0, t_max);

	*tAout = tA;
	*tBout = tB;
	*tCout = tC;
}

/**
 * foc_svm for the code that runs from RAM, which is short of space. All of that code calls
 * this one copy.
 */
void foc_svm_ram(float alpha, float beta, const motor_all_state_t *motor,
		uint32_t *tAout, uint32_t *tBout, uint32_t *tCout);

/**
 * Limit the modulation to what foc_svm applies, without the rounding to timer counts.
 * With overmodulation foc_svm clips it to the hexagon, so the voltage estimates must
 * use this instead of the requested modulation.
 *
 * @param alpha voltage, normalized as for foc_svm
 * @param beta voltage
 * @param max_duty l_max_duty, which foc_svm also clips to
 */
static inline void foc_svm_limit(float *alpha, float *beta, float max_duty) {
	if (SQ(*alpha) + SQ(*beta) <= SQ(SQRT3_BY_2 * max_duty)) {
		return;
	}

	// The same centring as in foc_svm, with the phases relative to the middle of the period
	const float va_half_neg = *alpha * (-1.0 / 3.0);
	const float vbc_diff_half = *beta * ONE_BY_SQRT3;
	const float va = -2.0 * va_half_neg;
	const float vbc_span = fabsf(vbc_diff_half);
	float middle = va;
	utils_truncate_number(&middle, va_half_neg - vbc_span, va_half_neg + vbc_span);
	const float offset = 0.5 * middle;

	float ua = va + offset;
	float ub = va_half_neg + vbc_diff_half + offset;
	float uc = va_half_neg - vbc_diff_half + offset;
	utils_truncate_number(&ua, -0.5, 0.5 * max_duty);
	utils_truncate_number(&ub, -0.5, 0.5 * max_duty);
	utils_truncate_number(&uc, -0.5, 0.5 * max_duty);

	*alpha = ua - 0.5 * (ub + uc);
	*beta = SQRT3_BY_2 * (ub - uc);
}

/**
 * Check if the modulation is zero, which is when both active vectors are on for less than
 * one timer count. foc_svm rounds each phase to a count on its own, so its compare values
 * are almost never all equal and cannot be compared for this.
 *
 * @param alpha voltage
 * @param beta Park transformed and normalized voltage
 * @param motor has the peak value of the PWM counter, see foc_precalc_svm.
 * @return True if both active vectors are on for less than one timer count. Also for NaN,
 *         which gives the compare value 0 for all phases.
 */
static inline bool foc_svm_is_zero(float alpha, float beta, const motor_all_state_t *motor) {
	// The on-times of the two active vectors. The sectors are symmetric, so the absolute
	// values give the times of the first two sectors.
	const float x = fabsf(alpha);
	const float y = ONE_BY_SQRT3 * fabsf(beta);
	const float t1 = fabsf(x - y);
	const float t2 = x > y ? 2.0 * y : x + y;
	const float top = motor->p_svm_top;

	return !(t1 * top >= 1.0 || t2 * top >= 1.0);
}

// See http://cas.ensmp.fr/~praly/Telechargement/Journaux/2010-IEEE_TPEL-Lee-Hong-Nam-Ortega-Praly-Astolfi.pdf
//
// With the flux observer built in, the other observers are one function
// that the flux observer is selected before. Without it they are part of
// the control loop, which runs from RAM.
#ifdef FOC_FLUX_OBSERVER
static inline __attribute__((unused, always_inline))
void foc_observer_update_legacy(float v_alpha, float v_beta,
		float i_alpha, float i_beta, float dt, observer_state *state, float *phase, motor_all_state_t *motor) {
#else
static inline __attribute__((always_inline)) void foc_observer_update(float v_alpha, float v_beta,
		float i_alpha, float i_beta, float dt, observer_state *state, float *phase, motor_all_state_t *motor) {
#endif

	mc_configuration *conf_now = motor->m_conf;

	float R = conf_now->foc_motor_r;
	float L = conf_now->foc_motor_l;
	float lambda = conf_now->foc_motor_flux_linkage;

	// Saturation compensation
	switch(conf_now->foc_sat_comp_mode) {
	case SAT_COMP_LAMBDA:
		// Here we assume that the inductance drops by the same amount as the flux linkage. I have
		// no idea if this is a valid or even a reasonable assumption.
		if (conf_now->foc_observer_type >= FOC_OBSERVER_ORTEGA_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXLEMMING_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP_LIN) {
			L = L * state->lambda_est * motor->p_flux_linkage_inv;
		}
		break;

	case SAT_COMP_FACTOR: {
		const float comp_fact = motor->m_motor_state.i_abs_filter * motor->p_sat_comp_gain;
		L -= L * comp_fact;
		lambda -= lambda * comp_fact;
	} break;

	case SAT_COMP_LAMBDA_AND_FACTOR: {
		if (conf_now->foc_observer_type >= FOC_OBSERVER_ORTEGA_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXLEMMING_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP ||
				conf_now->foc_observer_type >= FOC_OBSERVER_MXV_LAMBDA_COMP_LIN) {
			L = L * state->lambda_est * motor->p_flux_linkage_inv;
		}
		const float comp_fact = motor->m_motor_state.i_abs_filter * motor->p_sat_comp_gain;
		L -= L * comp_fact;
	} break;

	default:
		break;
	}

	// Temperature compensation
	if (conf_now->foc_temp_comp) {
		R = motor->m_res_temp_comp;
	}

	float ld_lq_diff = conf_now->foc_motor_ld_lq_diff;
	float id = motor->m_motor_state.id;
	float iq = motor->m_motor_state.iq;

	// Adjust inductance for saliency. This has no effect without saliency,
	// so the division is skipped in that case.
	if (ld_lq_diff != 0.0 && (fabsf(id) > 0.1 || fabsf(iq) > 0.1)) {
		L = L - ld_lq_diff / 2.0 + ld_lq_diff * SQ(iq) / (SQ(id) + SQ(iq));
	}

	float L_ia = L * i_alpha;
	float L_ib = L * i_beta;
	const float R_ia = R * i_alpha;
	const float R_ib = R * i_beta;
	const float gamma_half = motor->m_gamma_now * 0.5;

	// Work on local copies of the state so that it can stay in registers
	float x1 = state->x1;
	float x2 = state->x2;

	switch (conf_now->foc_observer_type) {
#ifdef FOC_FLUX_OBSERVER
	case FOC_OBSERVER_SATURATED_FLUX:
#endif
	case FOC_OBSERVER_ORTEGA_ORIGINAL: {
		float err = SQ(lambda) - (SQ(x1 - L_ia) + SQ(x2 - L_ib));

		// Forcing this term to stay negative helps convergence according to
		//
		// http://cas.ensmp.fr/Publications/Publications/Papers/ObserverPermanentMagnet.pdf
		// and
		// https://arxiv.org/pdf/1905.00833.pdf
		if (err > 0.0) {
			err = 0.0;
		}

		float x1_dot = v_alpha - R_ia + gamma_half * (x1 - L_ia) * err;
		float x2_dot = v_beta - R_ib + gamma_half * (x2 - L_ib) * err;

		x1 += x1_dot * dt;
		x2 += x2_dot * dt;
	} break;

	case FOC_OBSERVER_MXLEMMING:
	case FOC_OBSERVER_MXLEMMING_LAMBDA_COMP:
		// LICENCE NOTE:
		// This function deviates slightly from the BSD 3 clause licence.
		// The work here is entirely original to the MESC FOC project, and not based
		// on any appnotes, or borrowed from another project. This work is free to
		// use, as granted in BSD 3 clause, with the exception that this note must
		// be included in where this code is implemented/modified to use your
		// variable names, structures containing variables or other minor
		// rearrangements in place of the original names I have chosen, and credit
		// to David Molony as the original author must be noted.

		// The change of L * i, so that x stays the flux minus L * i when L changes. With
		// L * (i - i_last) the changes of L are summed up, which near six-step, where the
		// current angle that sets L swings with the harmonics, gives a large angle error.
		x1 += (v_alpha - R_ia) * dt - (L_ia - state->l_ia_last);
		x2 += (v_beta - R_ib) * dt - (L_ib - state->l_ib_last);

		if (conf_now->foc_observer_type == FOC_OBSERVER_MXLEMMING_LAMBDA_COMP) {
			float err = SQ(state->lambda_est) - (SQ(x1) + SQ(x2));
			state->lambda_est += 0.1 * gamma_half * state->lambda_est * -err * dt;
			utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);

			utils_truncate_number_abs(&x1, state->lambda_est);
			utils_truncate_number_abs(&x2, state->lambda_est);
		} else {
			utils_truncate_number_abs(&x1, lambda);
			utils_truncate_number_abs(&x2, lambda);
		}

		// Set these to 0 to allow using the same atan2-code as for Ortega
		L_ia = 0.0;
		L_ib = 0.0;
		break;

	case FOC_OBSERVER_ORTEGA_LAMBDA_COMP: {
		float err = SQ(state->lambda_est) - (SQ(x1 - L_ia) + SQ(x2 - L_ib));

		// FLux linkage observer. See:
		// https://cas.mines-paristech.fr/~praly/Telechargement/Conferences/2017_IFAC_Bernard-Praly.pdf
		state->lambda_est += 0.2 * gamma_half * state->lambda_est * -err * dt;

		// Clamp the observed flux linkage (not sure if this is needed)
		utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);

		if (err > 0.0) {
			err = 0.0;
		}

		float x1_dot = v_alpha - R_ia + gamma_half * (x1 - L_ia) * err;
		float x2_dot = v_beta - R_ib + gamma_half * (x2 - L_ib) * err;

		x1 += x1_dot * dt;
		x2 += x2_dot * dt;
	} break;

	case FOC_OBSERVER_MXV:
	case FOC_OBSERVER_MXV_LAMBDA_COMP:
	case FOC_OBSERVER_MXV_LAMBDA_COMP_LIN: {
		x1 += (v_alpha - R_ia) * dt;
		x2 += (v_beta - R_ib) * dt;

		// The flux magnitude is limited to lambda_limit below. The squared magnitudes are
		// compared so that the square root and the division are only needed when limiting.
		const float mag_sq = SQ(x1 - L_ia) + SQ(x2 - L_ib);
		float lambda_limit = lambda;

		if (conf_now->foc_observer_type == FOC_OBSERVER_MXV_LAMBDA_COMP_LIN) {
			ema_step(&state->lambda_est, sqrtf(mag_sq), 0.1 * gamma_half * dt * SQ(state->lambda_est));
			utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);
			lambda_limit = state->lambda_est;
		} else if (conf_now->foc_observer_type == FOC_OBSERVER_MXV_LAMBDA_COMP) {
			float err = SQ(state->lambda_est) - mag_sq;
			state->lambda_est += 0.2 * gamma_half * state->lambda_est * -err * dt;
			utils_truncate_number(&(state->lambda_est), lambda * 0.3, lambda * 2.5);
			lambda_limit = state->lambda_est;
		}

		if (mag_sq > SQ(lambda_limit)) {
			const float scale = lambda_limit / sqrtf(mag_sq);
			x1 *= scale;
			x2 *= scale;
		}
	} break;

	default:
		break;
	}

	state->l_ia_last = L * i_alpha;
	state->l_ib_last = L * i_beta;

	UTILS_NAN_ZERO(x1);
	UTILS_NAN_ZERO(x2);

	// Prevent the magnitude from getting too low, as that makes the angle very unstable. That is the rotor
	// flux x - L * i, as with Ortega and MXV x is the stator flux, which is small with shorted phases, and
	// raising it then turned the angle away. Comparing the squared magnitude avoids the square root.
	const float flux1 = x1 - L_ia;
	const float flux2 = x2 - L_ib;
	if ((SQ(flux1) + SQ(flux2)) < SQ(lambda * 0.5)) {
		x1 += 0.1 * flux1;
		x2 += 0.1 * flux2;
	}

	state->x1 = x1;
	state->x2 = x2;

	if (phase) {
		*phase = utils_fast_atan2(x2 - L_ib, x1 - L_ia);
	}

	// Can we clamp the flux in dq with q flux = 0 and d flux is lambda
	// Then the state->x1 and state->x2 (which are the alpha and beta fluxes) are set as lambda*sin and lambda*cos
	// The d flux each time would have a residual after transform from ab to dq. This can be used as an input to the flux estimator
}

#ifdef FOC_FLUX_OBSERVER
static inline __attribute__((always_inline)) void foc_observer_update(float v_alpha, float v_beta,
		float i_alpha, float i_beta, float dt, observer_state *state, float *phase, motor_all_state_t *motor) {
	const mc_configuration *conf_now = motor->m_conf;
	if (conf_now->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX) {
		bool forced = motor->m_phase_observer_override || motor->m_cc_was_hfi;
#ifdef HFI_SAT_FOC
		// The open-loop timer runs in every sensor mode. Saturation
		// HFI skips this call during injection and owns the handover.
		forced = forced && conf_now->foc_sensor_mode != FOC_SENSOR_MODE_HFI_SAT;
#endif
		if (phase && motor->m_flux.lq > 0.0f && motor->m_control_mode < CONTROL_MODE_HANDBRAKE && !forced) {
			foc_flux_update(motor, state, phase, i_alpha, i_beta, dt);
			return;
		}
		// Off-state voltage sensing and forced angles use the ordinary flux integrator.
		if (motor->m_flux.tracking) {
			foc_flux_stop(motor);
		}
	}
	// The RAM for the interrupt code holds the flux observer, which is the one with the most work.
	// The other observers are a call into flash, so that the slowest of them stays faster than it.
	foc_observer_update_legacy_call(v_alpha, v_beta, i_alpha, i_beta, dt, state, phase, motor);
}
#endif

static inline void foc_norm_rad_fast(float *angle) {
	float wrapped = *angle;
	if (UTILS_UNLIKELY(fabsf(wrapped) >= (float)M_PI)) {
		// One turn is the usual wrap, once in every electrical turn.
		wrapped += wrapped < 0.0f ? (float)(2.0 * M_PI) : (float)(-2.0 * M_PI);
		if (UTILS_UNLIKELY(fabsf(wrapped) >= (float)M_PI)) {
			// Only this path needs an address. Keep the PLL state in registers.
			utils_norm_angle_rad_call(&wrapped);
		}
		*angle = wrapped;
	}
}

// Return the wrapped angle as well so callers can reuse it.
static inline float foc_sincos_fast(float angle, float *s_out, float *c_out) {
	foc_norm_rad_fast(&angle);
	utils_fast_sincos_normalized(angle, s_out, c_out);
	return angle;
}

static inline void foc_pll_run(float phase, float dt, float *phase_var,
					float *speed_var, mc_configuration *conf) {
	// Work on local copies of the state so that it can stay in registers
	float phase_now = *phase_var;
	float speed_now = *speed_var;

	UTILS_NAN_ZERO(phase_now);
	float delta_theta = phase - phase_now;
	foc_norm_rad_fast(&delta_theta);
	UTILS_NAN_ZERO(speed_now);
	phase_now += (speed_now + conf->foc_pll_kp * delta_theta) * dt;
	foc_norm_rad_fast(&phase_now);
	speed_now += conf->foc_pll_ki * delta_theta * dt;

	*phase_var = phase_now;
	*speed_var = speed_now;
}

static inline float foc_correct_encoder(float obs_angle, float enc_angle, float speed,
							 float sl_erpm, motor_all_state_t *motor) {
	float rpm_abs = fabsf(RADPS2RPM_f(speed));

	// Hysteresis 5 % of total speed
	float hyst = sl_erpm * 0.05;
	if (motor->m_using_encoder) {
		if (rpm_abs > (sl_erpm + hyst)) {
			motor->m_using_encoder = false;
		}
	} else {
		if (rpm_abs < (sl_erpm- hyst)) {
			motor->m_using_encoder = true;
		}
	}

	return motor->m_using_encoder ? enc_angle : obs_angle;
}

#endif /* FOC_MATH_H_ */
