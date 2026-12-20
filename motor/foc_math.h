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

// The inductances and the flux at the present currents, see foc_sat_update
typedef struct {
	// The apparent inductances, for the observer, MTPA and the decoupling
	float lq; // psi_q / iq
	float ld; // The change of psi_d with id around the flux linkage, without the cross term
	float psi_x; // The drop of psi_d with iq from cross saturation
	float lambda; // The active flux psi_d - lq * id, the flux linkage that the observer sees with lq
	// The incremental inductances, that the current controllers see, and for MTPA
	float lqq; // d psi_q / d iq
	float ldd; // d psi_d / d id
	float ldq; // d psi_q / d id, which by reciprocity is d psi_d / d iq
} foc_sat_state_t;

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
	foc_sat_state_t m_sat; // Updated every control cycle, see foc_sat_update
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
	float p_sat_iq_inv; // 1.0 / foc_sat_iq, 0 when off
	float p_sat_id_inv; // 1.0 / foc_sat_id, 0 when off
	float p_sat_ix_inv; // 1.0 / foc_sat_ix, 0 when off
	float p_sat_ixx_inv2; // 1.0 / foc_sat_ixx^2, 0 when off
	float p_sat_cross; // 1.0 / (4 * p_lq), for the drop of psi_d with iq
	float p_cc_l_inv; // 1.0 / foc_motor_l with SAT_COMP_CC_KP, else 0
	float p_flux_linkage_inv; // 1.0 / foc_motor_flux_linkage
	float p_1dof_mtpv_k; // (p_lq - p_ld) / (foc_motor_flux_linkage * p_lq), 0 without saliency

	// Values for foc_svm, see foc_precalc_svm
	uint32_t p_svm_top; // Top value of the PWM timer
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

// The functions below are inlined as they are small and called from the FOC interrupt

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
	const float offset = 0.5 * ((float)motor->p_svm_top + middle);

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

/**
 * Updates the inductances and the flux in motor->m_sat at the currents id and iq, once every
 * control cycle, for the observer, MTPA, the decoupling and the current controllers. When any bit
 * of foc_sat_comp_mode is set from the saturation model of the configuration, and each bit selects
 * what uses it, see SAT_COMP_OBSERVER and the others:
 *
 * Lq    = Lq0 / (1 + (sqrt(iq^2 + Ik^2) - Ik) / foc_sat_iq + id / foc_sat_ix + (id / foc_sat_ixx)^2)
 * Ld    = Ld0 / (1 + id / foc_sat_id)
 * psi_q = Lq * iq
 * psi_d = lambda + Ld * id - psi_q * (psi_q + Lq0 * iq) * (1 / foc_sat_ix + 2 * id / foc_sat_ixx^2) / (4 * Lq0)
 *
 * Lq0 and Ld0 are the inductances at zero current, from foc_motor_l and foc_motor_ld_lq_diff,
 * and each saturation current is 0 when off. Ik is the knee current foc_sat_ik: below it Lq
 * stays nearly flat, and above it 1 / Lq grows about linearly with |iq|, which many motors
 * follow better than saturation from zero current. With Ik = 0, 1 / Lq grows linearly with |iq|
 * from zero. Ik should be below foc_sat_iq, as otherwise d psi_q / d iq becomes negative at high
 * current. 1 / Lq grows linearly with id, and with id^2, as on motors where id of either sign
 * saturates the iron of the q axis. As the flux is reciprocal, d psi_d / d iq = d psi_q / d id,
 * the change of those cross terms of Lq with id sets the drop of psi_d with iq, which with the
 * id^2 term also makes Ld fall with iq. The exact integral of that has a log, which the last term
 * is within 4 % of until Lq has halved. The denominators are limited, as beyond the measured currents they can
 * reach zero, and where they are the inductance is constant. The Standstill Saturation package
 * measures the parameters.
 *
 * With Lq as the inductance of the observer its angle is on the rotor d axis, also with saliency
 * and saturation, and the flux linkage that it sees is the active flux psi_d - Lq * id. That is
 * kept positive, as the observers limit and check their flux with it. The current controllers
 * see the incremental inductances, the change of the flux with the current, which with
 * saturation fall faster than the apparent ones.
 *
 * Without the model the inductances are those of the configuration at all currents.
 */
static inline __attribute__((always_inline)) void foc_sat_update(motor_all_state_t *motor, float id, float iq) {
	const mc_configuration *conf_now = motor->m_conf;
	foc_sat_state_t *sat = &motor->m_sat;

	if (conf_now->foc_sat_comp_mode != 0) {
		// Below 1 mA the knee is off, so that iq_knee stays well above zero with it
		const float ik = conf_now->foc_sat_ik > 1e-3 ? conf_now->foc_sat_ik : 0.0;
		const float iq_knee = ik > 0.0 ? sqrtf(SQ(iq) + SQ(ik)) : fabsf(iq);
		// The id terms of den_q are id * x_id, and their change with id is cross
		const float x_id = motor->p_sat_ix_inv + id * motor->p_sat_ixx_inv2;
		const float cross = x_id + id * motor->p_sat_ixx_inv2;
		const float den_q = 1.0 + (iq_knee - ik) * motor->p_sat_iq_inv + id * x_id;
		const float den_d = 1.0 + id * motor->p_sat_id_inv;
		// The limits are compared directly, as fmaxf is a function call that takes as long as several
		// divisions. A NaN gives the limit, as with fmaxf.
		const float den_q_lim = den_q > 0.5 ? den_q : 0.5;
		const float den_d_lim = den_d > 0.5 ? den_d : 0.5;

		// The reciprocals of den_q_lim, den_d_lim and iq_knee from one division, as each one takes as
		// long as several multiplications. iq_knee is only needed with the knee, and is 1 in the
		// product without it, as it can be zero then.
		const float knee_div = ik > 0.0 ? iq_knee : 1.0;
		const float den_qd = den_q_lim * den_d_lim;
		const float inv_all = 1.0 / (den_qd * knee_div);
		const float inv_den_qd = inv_all * knee_div;
		const float den_q_inv = inv_den_qd * den_d_lim;
		const float den_d_inv = inv_den_qd * den_q_lim;
		const float iq_knee_inv = inv_all * den_qd;

		const float lq = motor->p_lq * den_q_inv;
		const float ld = motor->p_ld * den_d_inv;
		const float psi_x_unit = SQ(iq) * lq * (lq + motor->p_lq) * motor->p_sat_cross;
		const float psi_x = psi_x_unit * cross;
		const float lambda = conf_now->foc_motor_flux_linkage;
		const float lambda_act = lambda + (ld - lq) * id - psi_x;
		const float lambda_min = 0.1 * lambda;

		sat->lq = lq;
		sat->ld = ld;
		sat->psi_x = psi_x;
		sat->lambda = lambda_act > lambda_min ? lambda_act : lambda_min;

		// d psi_q / d iq = Lq * (1 + id * x_id - Ik * (iq_knee - Ik) / (iq_knee * foc_sat_iq)) / den_q,
		// d (Ld * id) / d id = Ld / den_d, and psi_x changes with id through d Lq / d id =
		// -Lq * cross / den_q and through d cross / d id = 2 * p_sat_ixx_inv2
		const bool q_lin = den_q > 0.5;
		const float knee = ik * (iq_knee - ik) * motor->p_sat_iq_inv * iq_knee_inv;
		const float dlq_did = q_lin ? -lq * cross * den_q_inv : 0.0;
		sat->lqq = q_lin ? lq * (1.0 + id * x_id - knee) * den_q_inv : lq;
		sat->ldd = (den_d > 0.5 ? ld * den_d_inv : ld) -
				SQ(iq) * (2.0 * lq + motor->p_lq) * motor->p_sat_cross * cross * dlq_did -
				2.0 * motor->p_sat_ixx_inv2 * psi_x_unit;
		sat->ldq = iq * dlq_did;
	} else {
		sat->lq = motor->p_lq;
		sat->ld = motor->p_ld;
		sat->psi_x = 0.0;
		sat->lambda = conf_now->foc_motor_flux_linkage;
		sat->lqq = motor->p_lq;
		sat->ldd = motor->p_ld;
		sat->ldq = 0.0;
	}
}

// See http://cas.ensmp.fr/~praly/Telechargement/Journaux/2010-IEEE_TPEL-Lee-Hong-Nam-Ortega-Praly-Astolfi.pdf
//
// This one is not small, so the compiler has to be told to inline it. Otherwise it
// would be a function in flash that the control loop calls from RAM.
static inline __attribute__((always_inline)) void foc_observer_update(float v_alpha, float v_beta,
		float i_alpha, float i_beta, float dt, observer_state *state, float *phase, motor_all_state_t *motor) {

	mc_configuration *conf_now = motor->m_conf;

	float R = conf_now->foc_motor_r;
	float L = conf_now->foc_motor_l;
	float lambda = conf_now->foc_motor_flux_linkage;

	// Temperature compensation
	if (conf_now->foc_temp_comp) {
		R = motor->m_res_temp_comp;
	}

	float ld_lq_diff = conf_now->foc_motor_ld_lq_diff;
	float id = motor->m_motor_state.id;
	float iq = motor->m_motor_state.iq;

	if (conf_now->foc_sat_comp_mode & SAT_COMP_OBSERVER) {
		// Saturation compensation. The q axis inductance of the model puts x - L * i on the rotor
		// d axis, also with saliency and saturation, and its magnitude is then the active flux.
		L = motor->m_sat.lq;
		lambda = motor->m_sat.lambda;
	} else if (ld_lq_diff != 0.0 && (fabsf(id) > 0.1 || fabsf(iq) > 0.1)) {
		// Adjust inductance for saliency. This has no effect without saliency,
		// so the division is skipped in that case.
		L = L - ld_lq_diff / 2.0 + ld_lq_diff * SQ(iq) / (SQ(id) + SQ(iq));
	}

	float L_ia = L * i_alpha;
	float L_ib = L * i_beta;
	const float R_ia = R * i_alpha;
	const float R_ib = R * i_beta;
	const float gamma_half = motor->m_gamma_now * 0.5;
	const float lambda_conf = conf_now->foc_motor_flux_linkage;

	// lambda_est of the observers with lambda compensation is the flux linkage, and with
	// SAT_COMP_OBSERVER the change of the active flux with the current is added from the model.
	// Otherwise lambda_est has to follow the active flux, and on a salient motor the lag of it
	// lets a small angle error grow.
	const float lambda_act_diff = lambda - lambda_conf;

	// Work on local copies of the state so that it can stay in registers
	float x1 = state->x1;
	float x2 = state->x2;

	switch (conf_now->foc_observer_type) {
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
			const float lambda_act = state->lambda_est + lambda_act_diff;
			float err = SQ(lambda_act) - (SQ(x1) + SQ(x2));
			state->lambda_est += 0.1 * gamma_half * lambda_act * -err * dt;
			utils_truncate_number(&(state->lambda_est), lambda_conf * 0.3, lambda_conf * 2.5);

			utils_truncate_number_abs(&x1, state->lambda_est + lambda_act_diff);
			utils_truncate_number_abs(&x2, state->lambda_est + lambda_act_diff);
		} else {
			utils_truncate_number_abs(&x1, lambda);
			utils_truncate_number_abs(&x2, lambda);
		}

		// Set these to 0 to allow using the same atan2-code as for Ortega
		L_ia = 0.0;
		L_ib = 0.0;
		break;

	case FOC_OBSERVER_ORTEGA_LAMBDA_COMP: {
		const float lambda_act = state->lambda_est + lambda_act_diff;
		float err = SQ(lambda_act) - (SQ(x1 - L_ia) + SQ(x2 - L_ib));

		// FLux linkage observer. See:
		// https://cas.mines-paristech.fr/~praly/Telechargement/Conferences/2017_IFAC_Bernard-Praly.pdf
		state->lambda_est += 0.2 * gamma_half * lambda_act * -err * dt;

		// Clamp the observed flux linkage (not sure if this is needed)
		utils_truncate_number(&(state->lambda_est), lambda_conf * 0.3, lambda_conf * 2.5);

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
			const float lambda_act = state->lambda_est + lambda_act_diff;
			ema_step(&state->lambda_est, sqrtf(mag_sq) - lambda_act_diff, 0.1 * gamma_half * dt * SQ(lambda_act));
			utils_truncate_number(&(state->lambda_est), lambda_conf * 0.3, lambda_conf * 2.5);
			lambda_limit = state->lambda_est + lambda_act_diff;
		} else if (conf_now->foc_observer_type == FOC_OBSERVER_MXV_LAMBDA_COMP) {
			const float lambda_act = state->lambda_est + lambda_act_diff;
			float err = SQ(lambda_act) - mag_sq;
			state->lambda_est += 0.2 * gamma_half * lambda_act * -err * dt;
			utils_truncate_number(&(state->lambda_est), lambda_conf * 0.3, lambda_conf * 2.5);
			lambda_limit = state->lambda_est + lambda_act_diff;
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

static inline void foc_pll_run(float phase, float dt, float *phase_var,
					float *speed_var, mc_configuration *conf) {
	// Work on local copies of the state so that it can stay in registers
	float phase_now = *phase_var;
	float speed_now = *speed_var;

	UTILS_NAN_ZERO(phase_now);
	float delta_theta = phase - phase_now;
	utils_norm_angle_rad(&delta_theta);
	UTILS_NAN_ZERO(speed_now);
	phase_now += (speed_now + conf->foc_pll_kp * delta_theta) * dt;
	utils_norm_angle_rad(&phase_now);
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
