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
#include <string.h>
#include "hw.h" // Shunt and phase-filter layout

// Out-of-line paths of the interrupt: GCC neither clones them with constants of their callers nor
// lets the callers rely on what it knows of them, so the hot callers keep their code.
#define FOC_NOIPA __attribute__((noipa))

// Constants of the ISR math. RAM code reads them from CCM: its literal pools would sit in SRAM1
// next to the code, where data loads stall instruction fetches, and each function would have its own
// copies. Read them through a local pointer, so that a function loads the base once.
typedef struct {
	float half_pi;
	float pi;
	float two_pi;
	float neg_two_pi;
	float one_by_sqrt3;
	float sqrt3_by_2;
	float inv_3;
	float two_by_3;
	float inv_6;
	float inv_24;
	float inv_120;
	// Parabolic utils_fast_sincos_normalized constants
	float par_b;
	float par_c;
	float par_p;
	float par_q;
	// 1-ppm sincos coefficients (foc_flux + foc_1dof)
	float sc_c1;
	float sc_c2;
	float sc_s2;
	float sc_s3;
	// saturation_reciprocals_u coefficients (foc_flux)
	float sat_c0;
	float sat_c1;
	float sat_c2;
	float sat_c3;
	// foc_flux misc constants
	float flux_dn_min;
	float flux_gain_hi;
	float flux_w_cap;
	float flux_d_lim;
	float flux_rb_lo;
	float flux_rb_hi;
	float flux_rb_min;
	float flux_d_rev;
	float flux_cop_k;
	// foc_1dof constants
	float dof_mtpv_c;
	float dof_mtpv_a0;
	float dof_mtpv_a1;
	float dof_mtpv_a2;
	float dof_mtpv_a3;
	float dof_esc_amp;
	float dof_deg2rad;
	float dof_trim_lo;
	float dof_p05;
	float dof_p20;
	// enc_sincos constants
	float enc_inv_thz;
	float enc_amp_lo;
	float enc_amp_hi;
	float enc_a1;
	float enc_a2;
	float enc_qdeg[4];
	float enc_360;
	// foc_correct_hall & audio & svm constants
	float hall_scale;
	float hall_pi_3;
	float hall_pi_6;
	float hall_p01;
	float audio_lim;
	float audio_lim_sq;
	float neg_inv_3;
	float three_by_pi;
	float rad_to_deg;
	float sqrt3;
	float vbus_err_lim;
	float zero;
	uint32_t rsqrt_magic; // Not a Thumb-2 immediate
#ifdef HW_HAS_PHASE_FILTERS
	float pf_10k_rad;
	float pf_slope;
	float pf_1p1;
	float pf_min_mod_sq;
	float pf_min_v_sq;
#endif
} foc_consts_t;

#define FOC_CONSTS_INIT { \
	.half_pi       = (float)(0.5 * M_PI), \
	.pi            = (float)M_PI, \
	.two_pi        = (float)(2.0 * M_PI), \
	.neg_two_pi    = (float)(-2.0 * M_PI), \
	.one_by_sqrt3  = (float)ONE_BY_SQRT3, \
	.sqrt3_by_2    = (float)SQRT3_BY_2, \
	.inv_3         = 1.0f / 3.0f, \
	.two_by_3      = 2.0f / 3.0f, \
	.inv_6         = 1.0f / 6.0f, \
	.inv_24        = 1.0f / 24.0f, \
	.inv_120       = 1.0f / 120.0f, \
	.par_b         = 1.27323954f, \
	.par_c         = -0.405284735f, \
	.par_p         = 0.775f, \
	.par_q         = 0.225f, \
	.sc_c1         = -0.166041979f, \
	.sc_c2         = 0.007607000f, \
	.sc_s2         = 0.041574780f, \
	.sc_s3         = -0.001292100f, \
	.sat_c0        = 0.998520704f, \
	.sat_c1        = -0.946894006f, \
	.sat_c2        = 0.675892880f, \
	.sat_c3        = -0.228565598f, \
	.flux_dn_min   = 0.09f, \
	.flux_gain_hi  = 0.55f, \
	.flux_w_cap    = 300.0f, \
	.flux_d_lim    = 0.4f, \
	.flux_rb_lo    = -0.38f, \
	.flux_rb_hi    = 0.68f, \
	.flux_rb_min   = 0.001f, \
	.flux_d_rev    = 0.1f, \
	.flux_cop_k    = 0.7f, \
	.dof_mtpv_c    = 0.28f, \
	.dof_mtpv_a0   = 0.30364382f, \
	.dof_mtpv_a1   = 0.05679770f, \
	.dof_mtpv_a2   = 0.89787996f, \
	.dof_mtpv_a3   = -0.47384406f, \
	.dof_esc_amp   = 0.015f, \
	.dof_deg2rad   = (float)(M_PI / 180.0), \
	.dof_trim_lo   = -0.35f, \
	.dof_p05       = 0.05f, \
	.dof_p20       = 0.20f, \
	.enc_inv_thz   = (float)(1.0 / TIMER_HZ), \
	.enc_amp_lo    = 0.7f * 0.7f, \
	.enc_amp_hi    = 1.3f * 1.3f, \
	.enc_a1        = 11.247162f, \
	.enc_a2        = -56.247266f, \
	.enc_qdeg      = {225.0f, 315.0f, 135.0f, 45.0f}, \
	.enc_360       = 360.0f, \
	.hall_scale    = (float)(2.0 * M_PI / 200.0), \
	.hall_pi_3     = (float)(M_PI / 3.0), \
	.hall_pi_6     = (float)(M_PI / 6.0), \
	.hall_p01      = 0.01f, \
	.audio_lim     = (float)(SQRT3_BY_2 * 0.95), \
	.audio_lim_sq  = (float)((SQRT3_BY_2 * 0.95) * (SQRT3_BY_2 * 0.95)), \
	.neg_inv_3     = -1.0f / 3.0f, \
	.three_by_pi   = (float)(3.0 / M_PI), \
	.rad_to_deg    = (float)(180.0 / M_PI), \
	.sqrt3         = (float)(2.0 * SQRT3_BY_2), \
	.vbus_err_lim  = 0.005f, \
	.zero          = 0.0f, \
	.rsqrt_magic   = 0x5f375800u, \
	FOC_CONSTS_PF_INIT \
}

#ifdef HW_HAS_PHASE_FILTERS
#define FOC_CONSTS_PF_INIT \
	.pf_10k_rad    = (float)(10000.0 * (2.0 * M_PI / 60.0)), \
	.pf_slope      = (float)(0.99 / (10000.0 * (2.0 * M_PI / 60.0))), \
	.pf_1p1        = 1.1f, \
	.pf_min_mod_sq = 0.04f * 0.04f, \
	.pf_min_v_sq   = 1e-12f,
#else
#define FOC_CONSTS_PF_INIT
#endif

extern foc_consts_t g_foc_k;
void foc_consts_init(void);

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
	bool id_override_hfi;
	bool is_using_phase_filters;
} motor_state_t;

typedef struct {
	int sample_num;
	// Sums of the vectors. A sum of magnitudes would add the voltage across the current.
	float id_tot, iq_tot, vd_tot, vq_tot;
} mc_sample_t;

typedef struct {
	void(*fft_bin0_func)(float*, float*, float*);
	void(*fft_bin1_func)(float*, float*, float*);
	void(*fft_bin2_func)(float*, float*, float*);

	float buffer[32];
	float buffer_current[32];
	float sign_last_sample;
	float cos_last, sin_last;
	float prev_sample;
	float prev_sample_d;
	float angle;
	float double_integrator;
	float observer_zero_time;
	uint16_t est_done_cnt; // Up to foc_hfi_start_samples
	uint16_t flip_cnt;
	uint8_t samples;
	uint8_t table_fact;
	uint8_t ind;
	bool ready;
	bool is_samp_n;
} hfi_state_t;

typedef struct {
	float x1;
	float x2;
	float lambda_est;
	float l_ia_last; // L * i_alpha of the last update, as L changes with saliency and saturation
	float l_ib_last;
} observer_state;

typedef struct {
	float ld, lq, leak, knee, cross, coupling, gain;
	// From the coefficients, see publish in foc_flux.c
	float iron0; // lq - leak
	float cross_lq; // cross * lq
	float ld_inv_pm_sq_q; // 0.25 * (ld / pm)^2
	float knee_k; // knee * coupling
	float inv_pm_4; // 4 / pm
	float lq_inv_pm; // lq / pm
	float em_w_k; // 0.38 * pm
	float pm_lim; // 0.16 * pm
	float fs_quarter; // 0.25 * p_fs
	float max_spd; // 1.5 * p_fs
	// Precomputed dt-scaled terms, refreshed in publish and on dt change
	float dt;
	float half_volt_dt; // (1/3) * dt
	float gain_dt; // gain * dt
	float dt_06; // 0.6 * dt
	float dt_24; // 24 * dt
	float dt_056; // 0.56 * dt
	float dt_08; // 0.8 * dt
	bool ipm;
	bool lq_set; // foc_flux_lq is set
	bool tracking;
	float angle, speed;
	float psi_d, psi_q;
	float lqq; // Incremental q-axis inductance for current control
	float first_alpha, first_beta;
	float r_bias, z_alpha, z_beta;
} foc_flux_state_t;

#define MC_AUDIO_CHANNELS	4

// Overmodulation limit for the current controllers. Above it most of the request is clipped, so the
// voltage angle follows vd and vq slowly and the integrators need long to leave saturation.
#define FOC_OVERMOD_MAX_CURRENT_CTRL	1.08

// Below this part of the speed at which the back-EMF takes the whole voltage the rotor counts as slow
#define FOC_SLOW_PART					0.02f

typedef enum {
	MC_AUDIO_OFF = 0,
	MC_AUDIO_TABLE,
	MC_AUDIO_SAMPLED,
} mc_audio_mode;

typedef struct {
	const float *table;
	uint32_t pos;
	uint32_t step;
	float voltage;
	uint16_t len;
	uint8_t shift;
} mc_audio_ch_t;

typedef struct {
	mc_audio_mode mode;
	uint8_t active_mask;
	uint8_t fast_pow2_mask;
	uint8_t fast_mode;
	float last_dt;
	mc_audio_ch_t ch[MC_AUDIO_CHANNELS];

	// Double-buffered sampled audio
	const int8_t *sample_table[2];
	uint16_t sample_table_len[2];
	bool sample_table_filled[2];
	uint8_t sample_table_now;
	float sample_freq;
	float sample_pos;
	float sample_voltage;
} mc_audio_state;

typedef enum {
	FOC_PWM_DISABLED = 0,
	FOC_PWM_ENABLED,
	FOC_PWM_FULL_BRAKE
} foc_pwm_mode;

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

// See foc_temp.c
#define FOC_TEMP_STATES	20
#define FOC_TEMP_FIT	(FOC_TEMP_VALUES + 2)
typedef struct {
	// The filter of the ride, and the upper triangle of its covariance
	float x[FOC_TEMP_STATES], p[FOC_TEMP_STATES * (FOC_TEMP_STATES + 1) / 2];
	float air, board; // The lowest reading of the board, and that of the last comparison, as rise of the resistance
	float board_t, board_c;
	float heat, odds; // The heating since the start, and how much more likely a warm start is than a cold one
	// What all rides have told: the values, and the root of their information with a right side. The same of the
	// segment, with its L and slope first. The thermal model that it is fitted to, and how that changes with each value.
	float m[FOC_TEMP_VALUES], info[FOC_TEMP_ROOT(FOC_TEMP_VALUES)];
	float seg[FOC_TEMP_ROOT(FOC_TEMP_FIT)], seg_t, still;
	float model_x, model_s, model_dx[6], model_ds[6];
	float work[2][FOC_TEMP_STATES]; // Not on the stack of the thread
	float i_full, speed_full, r, flux, wait, iq_last, i_last, sp_last, noise_wl;
	float sum_t, sum_i2, sum_i, sum_id, sum_iq, sum_y, sum_wl;
	// Of every sample with the angle of the rotor: power, torque per pole pair, currents, and the angle
	float low_pd, low_tq, low_q, low_iq, low_id, low_i, low_u, low_su, low_sku, phase, iq_low_last;
	// Of a launch: the sums of the line through its samples over the shaft power, against the filter and the model
	float launch_w, launch_wu, launch_wuu, launch_e, launch_ue, launch_m, launch_um, launch_k, launch_j;
	float cold; // The start as cold as the board, while a start as warm as the last ride left it is open

	int sum_n, sum_run, seg_n, segs, low_n, launch_n, launch_gap;
	bool low_fast, launch_drive, launch_known, cold_open;
	bool init, warm, learn;
	float winding; // At least this hot, C
} foc_temp_t;

// Thread-only PID and resistance-estimator state (kept in SRAM1 .bss to free CCM).
typedef struct {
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
	float m_res_est;
	foc_temp_t temp;
	float m_pos_pid_set;
	float m_speed_command_rpm;
	float m_min_rpm_hyst_timer;
	float m_min_rpm_timer;
} motor_pid_state_t;

typedef struct motor_all_state_s {
	mc_configuration *m_conf;
	motor_pid_state_t *m_pid;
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
	bool m_id_override_en;
	bool p_fw_enabled; // Field weakening is configured (see foc_run_fw)
	bool p_pid_ang_div_active; // p_pid_ang_div is not 1.0
	motor_state_t m_motor_state;
	float m_vbus_inv; // Cached 1 / m_motor_state.v_bus, tracked by 1-step Newton-Raphson
	float m_curr_unbalance;
	float m_currents_adc[3];
	float m_phase_now_override;
	float m_duty_cycle_set;
	float m_id_set;
	float m_iq_set;
	float m_i_fw_set;
	float m_i_fw_override;
	float m_id_override;
	float m_i_in_trim_max;
	float m_i_in_trim_min;
	float m_current_off_delay;
	float m_openloop_speed;
	float m_openloop_phase;
	float m_speed_pid_set_rpm;
	float m_phase_now_observer;
	float m_phase_now_observer_override;
	float m_observer_x1_override;
	float m_observer_x2_override;
	float m_phase_now_encoder;
	float m_phase_now_encoder_no_index;
	float m_enc_ang_deg; // Encoder angle from this control loop iteration
	observer_state m_observer_state;
	foc_flux_state_t m_flux;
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
#ifdef HW_HAS_PHASE_SHUNTS
	float m_i_alpha_sample_next;
	float m_i_beta_sample_next;
	float m_i_alpha_sample_with_offset;
	float m_i_beta_sample_with_offset;
#endif
	float m_hfi_plot_sample;

	// For braking
	float m_br_speed_before;
	float m_br_vq_before;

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
	float m_pid_div_angle_last;
	float m_pid_div_angle_accumulator;
	float m_ang_hall;
	float m_ang_hall_rate_limited;
	float m_hall_dt_diff_last;
	float m_hall_dt_diff_now;
	float m_hall_rad_per_sec; // (pi / 3) / m_hall_dt_diff_last
	uint16_t m_br_no_duty_samples;
	int16_t m_ang_hall_int_prev;
	int8_t m_tacho_step_last;
	int8_t m_hfi_plot_en;
	bool m_flux_controls_angle; // Cached foc_flux_controls_angle() in padding byte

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
	float p_overmod_radius_inv; // 1.0 / p_overmod_radius
	float p_mtpa_gain; // 1.0 / (4.0 * foc_motor_ld_lq_diff) for MTPA, 0.0 without saliency
#ifdef HW_HAS_PHASE_FILTERS
	float p_v_alpha_ofs; // Pre-scaled phase-filter voltage offset (alpha)
	float p_v_beta_ofs; // Pre-scaled phase-filter voltage offset (beta)
	float p_pf_max_rad; // RPM2RADPS_f(foc_phase_filter_max_erpm), 0 when disabled
	float p_pf_warmup_rad; // Warm-up speed ceiling in rad/s, 0 when disabled
	float p_pf_tol_sq; // (l_max_vin * 0.05)^2
#endif
	float p_enc_scale; // Pre-scaled encoder deg->turns factor with inversion
	float p_enc_ofs; // Pre-scaled encoder offset in turns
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
	// Values for foc_svm, kept under the 1020-byte Thumb-2 VLDR offset limit.
	uint32_t p_svm_top; // Top value of the PWM timer
	float p_svm_half_top;
	float p_svm_alpha_gain; // -1/3 * p_svm_top
	float p_svm_beta_gain; // ONE_BY_SQRT3 * p_svm_top
	int p_svm_t_max; // Highest compare value, from l_max_duty
	float p_dead; // Dead time as modulation, foc_dt_us * foc_f_zv
	float p_dead_a, p_dead_b; // p_dead / 6 and p_dead / (2 * sqrt(3)), see foc_dead_mod
	float p_dead_ld; // Ld / (p_dead * p_dt), the inverse of the current ripple of the dead time at 1 V
	float p_sl_rad_s; // RPM2RADPS_f(foc_sl_erpm)
	float p_sl_rad_hi; // p_sl_rad_s * 1.05
	float p_sl_rad_lo; // p_sl_rad_s * 0.95
	float p_sl_rad_start; // RPM2RADPS_f(foc_sl_erpm_start)
	float p_sl_rad_span_inv; // 1.0 / (p_sl_rad_s - p_sl_rad_start)
	float p_hall_interp_rad; // RPM2RADPS_f(foc_hall_interp_erpm)
	float p_pid_ang_div_inv; // 1.0 / p_pid_ang_div
	float p_fw_backoff_gain; // fw_backoff / fw_current_max
	float p_fw_ramp_rate; // Field weakening ramp rate in A/s

	// Values from parameters that can be written directly to the active configuration, such
	// as the limits. They are updated at 1 kHz, see foc_precalc_live_values.
	float p_fw_duty_start; // Duty cycle where field weakening starts, 2.0 when foc_fw_duty_start turns it off
	float p_fw_duty_span_inv; // 1.0 / (l_max_duty - p_fw_duty_start)
	float p_hfi_voltage_slope; // Increase of the HFI voltage with the q-axis current in V/A
	// The saturation model, see foc_sat_update. Each term is 0 when its current is.
	float p_sat_ll; // The part of Lq that does not saturate, Lq0 * foc_sat_lq_floor
	float p_sat_l1; // The part of Lq that saturates, Lq0 - p_sat_ll
	float p_sat_ld0; // Ld at zero current
	float p_sat_q; // sqrt(3) / foc_sat_iq
	float p_sat_qx; // p_sat_q / foc_sat_iqx
	float p_sat_x; // 1.0 / foc_sat_ix
	float p_sat_xx; // 1.0 / foc_sat_ixx^2 with the sign of foc_sat_ixx
	float p_sat_d; // 1.0 / foc_sat_id
	float p_sat_dd; // 1.0 / foc_sat_idd^2 with the sign of foc_sat_idd
	float p_cc_l_inv; // 1.0 / foc_motor_l with SAT_COMP_CC_KP, else 0
	float p_flux_linkage_inv; // 1.0 / foc_motor_flux_linkage
	float p_flux_current_inv; // Inverse drive current for the flux pickup gain
	float p_flux_kp_per_rad; // Pickup gain per rad/s of electrical speed
	float p_current_max_abs; // max(|lo_current_max|, |lo_current_min|), updated at 1 kHz
	float p_1dof_mtpv_k; // (p_lq - p_ld) / (foc_motor_flux_linkage * p_lq), 0 without saliency
	float p_1dof_vfund_scale_inv; // 1 / (ONE_BY_SQRT3 * l_max_duty * MAX(foc_overmod_factor, 1.0))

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
void foc_precalc_duty(motor_all_state_t *motor);
float foc_overmod_radius(float fund, float max_duty);
bool foc_1dof_run(motor_all_state_t *motor, float v_lin);
bool foc_1dof_enter(motor_all_state_t *motor, float dt, float v_lin);
void foc_precalc_live_values(motor_all_state_t *motor);
void foc_precalc_svm(motor_all_state_t *motor, uint32_t top);
void foc_flux_configure(motor_all_state_t *motor);
void foc_temp_update(motor_all_state_t *motor, float dt);
void foc_observer_update_legacy_call(float v_alpha, float v_beta, float i_alpha, float i_beta,
		float dt, observer_state *state, float *phase, motor_all_state_t *motor);
void foc_flux_update(motor_all_state_t *motor, observer_state *state, float *phase,
		float i_alpha, float i_beta, float dt);
void foc_flux_stop(motor_all_state_t *motor);
void foc_flux_follow_pm(foc_flux_state_t *f, const motor_all_state_t *motor);

static inline bool foc_flux_controls_angle(const motor_all_state_t *motor) {
	return motor->m_flux.tracking && !motor->m_using_encoder &&
			!motor->m_using_hall && !motor->m_phase_override;
}

static inline bool foc_flux_controls_angle_fast(const motor_all_state_t *motor) {
	return motor->m_flux_controls_angle && !motor->m_phase_override;
}

// The ADC samples at a zero vector and the new compares latch at the
// following zero vector. Lead only the voltage by the time to its centre.
// The Park transform must keep the angle at which current was sampled.
// In all three sample modes (V0, V0_V7, V0_V7_INTERPOL), the lead time equals p_out_delay.
// The flux observer has its own speed, which is closer to that of its angle.
static inline __attribute__((always_inline)) float foc_out_lead(const motor_all_state_t *motor, bool use_flux) {
	const foc_consts_t *fk = &g_foc_k;
	const float lim = fk->flux_cop_k;
	float lead = (use_flux ? motor->m_flux.speed : motor->m_speed_est_fast) * motor->p_out_delay;
	if (UTILS_UNLIKELY(fabsf(lead) > lim)) {
		lead = lead > 0.f ? lim : -lim;
	}
	return lead;
}

/**
 * Rotate the output voltage by the angle that the rotor turns until it is applied. That is
 * a small angle, which the series give more exactly than the sine and cosine of the whole
 * angle, and with much less work.
 */
static inline __attribute__((always_inline)) void foc_rotate_lead(float lead, float *alpha, float *beta) {
	float s, c;
	const foc_consts_t *fk = &g_foc_k;
	if (UTILS_UNLIKELY(fabsf(lead) > fk->flux_cop_k)) {
		utils_fast_sincos_call(lead, &s, &c);
	} else {
		const float u = lead * lead;
		s = lead * (1.f + u * (u * fk->inv_120 - fk->inv_6));
		c = 1.f + u * (u * fk->inv_24 - .5f);
	}
	const float a = *alpha, b = *beta;
	*alpha = c * a - s * b;
	*beta = c * b + s * a;
}

// Fundamental of the bridge drop as a fraction of the DC link. The
// phase-current sign has a 4/pi fundamental, and modulation maps to
// phase voltage with a factor of 2/3.
static inline float foc_deadtime_fundamental(float dead) {
	return (8.f / (3.f * (float)M_PI)) * dead;
}

// The functions below are inlined as they are small and called from the FOC interrupt

// Speed is least reliable around an HFI reversal. Below the electrical
// pole, let the current controller supply more of the back-EMF voltage.
// Coast and catch must subtract the same amount from the PI preload.
static inline float foc_bemf(const mc_configuration *conf, float speed) {
	float emf = speed * conf->foc_motor_flux_linkage;
	if (conf->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI &&
			conf->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX) {
		float x = fabsf(speed) * conf->foc_motor_l;
		emf *= x / (x + conf->foc_motor_r);
	}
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
// 1 / sqrtf(x) for positive finite x, within 1e-4: one Householder step from the magic number.
// The coefficients are vmov.f32 immediates, the magic number is in the table.
static inline __attribute__((always_inline)) float foc_fast_rsqrt(const foc_consts_t *fk, float x) {
	uint32_t i;
	memcpy(&i, &x, sizeof(i));
	i = fk->rsqrt_magic - (i >> 1);
	float y;
	memcpy(&y, &i, sizeof(y));
	const float z = x * (y * y);
	return y * (1.875f + z * (-1.25f + z * 0.375f));
}

float foc_vbus_inv_slow(float v_bus) __attribute__((noinline, cold));

// Keep cached 1 / v_bus accurate to float32 precision with 1 Newton-Raphson step (~6 cycles
// vs 14-cycle vdiv). Falls back to exact division on init or large jumps (>0.5%).
static inline __attribute__((always_inline)) float foc_vbus_inv_update(motor_all_state_t *motor, float v_bus) {
	const foc_consts_t *fk = &g_foc_k;
	float inv = motor->m_vbus_inv;
	const float err = 1.0f - v_bus * inv;
	if (UTILS_UNLIKELY(fabsf(err) > fk->vbus_err_lim)) {
		inv = foc_vbus_inv_slow(v_bus);
	} else {
		inv += inv * err;
	}
	motor->m_vbus_inv = inv;
	return inv;
}

static inline bool foc_1dof_update(motor_all_state_t *motor, float dt, float v_lin) {
	foc_1dof_state *st = &motor->m_1dof;

	if (st->active) {
		return foc_1dof_run(motor, v_lin);
	}

	const mc_configuration *conf = motor->m_conf;
	if (conf->foc_1dof_mode == FOC_1DOF_MODE_OFF) {
		return false;
	}

	// The conditions for entering that are seldom met, so that the rest of them, which is in flash, is not
	// called before that. The flux estimate divides by the speed, and at low back-EMF there is voltage left
	// anyway. Braking and speed control below their minimum speed set the voltage to 0, where the model
	// would divide by it. Whether the current controllers clipped is tested, as their integrators stay below the
	// voltage limit when decoupling supplies the back-EMF or the anti-windup holds them, and the applied
	// voltage is below their limit in overmodulation.
	// When braking (iq_set and speed oppose) with non-positive battery/motor min limits,
	// power_set() is guaranteed <= 0 so 1-DOF cannot enter. Skip the clip check and flash call.
	const float speed = motor->m_speed_est_fast;
	if (UTILS_UNLIKELY(st->iq_set * speed <= 0.0f &&
			conf->lo_in_current_min <= 0.0f && conf->lo_current_min <= 0.0f)) {
		st->cnt = 0;
		return false;
	}

	if (!(v_lin > 0.0f) || !(fabsf(speed) * conf->foc_motor_flux_linkage > 0.5f * v_lin) || !st->cc_clipped) {
		st->cnt = 0;
		return false;
	}

	return foc_1dof_enter(motor, dt, v_lin);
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

typedef struct {
	float a;
	float b;
} foc_vec2_t;

// Branchless clamp to [-1, 1] scaled by 2
static inline __attribute__((always_inline)) float clamp_unit_2x(float x) {
	return fabsf(x + 1.f) - fabsf(x - 1.f);
}

// The modulation that the dead time takes. Within the current ripple of the dead time a
// phase current has both signs during the period, so its sign goes linearly through zero.
static inline __attribute__((always_inline)) foc_vec2_t foc_dead_mod(const motor_all_state_t *motor,
		float i_alpha, float i_beta) {
	const float inv = motor->p_dead_ld * motor->m_vbus_inv;
	const float a = i_alpha * inv;
	const float half_a = -.5f * a;
	const float b = (float)SQRT3_BY_2 * i_beta * inv;
	const float sa = clamp_unit_2x(a);
	const float sb = clamp_unit_2x(half_a + b);
	const float sc = clamp_unit_2x(half_a - b);
	return (foc_vec2_t){motor->p_dead_a * (2.f * sa - sb - sc), motor->p_dead_b * (sb - sc)};
}

/**
 * foc_svm for the code that runs from RAM, which is short of space. All of that code calls
 * this one copy.
 */
void foc_svm_ram(float alpha, float beta, const motor_all_state_t *motor,
		uint32_t *tAout, uint32_t *tBout, uint32_t *tCout);
void foc_svm_apply(float alpha, float beta, const motor_all_state_t *motor, TIM_TypeDef *tim);
foc_vec2_t foc_svm_apply_and_limit(float alpha, float beta, const motor_all_state_t *motor,
		TIM_TypeDef *tim);

/**
 * Limit the modulation to what foc_svm applies, without the rounding to timer counts.
 * With overmodulation foc_svm clips it to the hexagon, so the voltage estimates must
 * use this instead of the requested modulation.
 *
 * @param alpha voltage, normalized as for foc_svm
 * @param beta voltage
 * @param max_duty l_max_duty, which foc_svm also clips to
 */

float foc_norm_rad_slow(float a) __attribute__((cold));
float foc_norm_rad_wrap(float a) __attribute__((cold));
foc_vec2_t foc_svm_limit_clip(float alpha, float beta, float max_duty);

static inline void foc_svm_limit(float *alpha, float *beta, float max_duty) {
	if (UTILS_LIKELY(SQ(*alpha) + SQ(*beta) <= SQ((float)SQRT3_BY_2 * max_duty))) {
		return;
	}
	const foc_vec2_t clipped = foc_svm_limit_clip(*alpha, *beta, max_duty);
	*alpha = clipped.a;
	*beta = clipped.b;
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
 * Lq    = Lq0 * (f + (1 - f) / r), r = sqrt(a^2 + (c * iq)^2)
 * a     = 1 + id / foc_sat_ix +- (id / foc_sat_ixx)^2
 * c     = sqrt(3) / foc_sat_iq * (1 + id / foc_sat_iqx)
 * Ld    = Ld0 / (1 + id / foc_sat_id +- (id / foc_sat_idd)^2)
 * psi_q = Lq * iq
 * psi_d = lambda + Ld * id + d W / d id, W = Lq0 * (f / 2 + (1 - f) / (r + a)) * iq^2
 *
 * Lq0 and Ld0 are foc_sat_lq0 and foc_sat_ld0, or the inductances of foc_motor_l and
 * foc_motor_ld_lq_diff where those are 0, f is foc_sat_lq_floor, the part of Lq that does not
 * saturate, and a current of 0 turns its term off. The quadratic terms have the sign of their
 * current. At id = 0 the saturating part of Lq halves at |iq| = foc_sat_iq. c makes it saturate
 * faster or slower with id, and a moves it with id as cross saturation does. W is the q axis part
 * of the co-energy, whose change with iq is psi_q, and its change with id is the drop of psi_d
 * with iq that reciprocity, d psi_d / d iq = d psi_q / d id, requires. a and the denominator of
 * Ld are limited to 0.3, as beyond the measured currents they can reach zero, and where they are
 * those terms are constant. The Standstill Saturation and Saturation Detection packages fit the
 * parameters, with the incremental inductances positive up to 1.5 times the measured current.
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
		const float u = SQ(iq);

		// a and its first and second change with id. The limits are compared directly, as fmaxf is
		// a function call that takes as long as several divisions. A NaN gives the limit, as with fmaxf.
		float a = 1.0 + id * (motor->p_sat_x + id * motor->p_sat_xx);
		float a_1 = motor->p_sat_x + 2.0 * id * motor->p_sat_xx;
		float a_2 = 2.0 * motor->p_sat_xx;
		if (!(a > 0.3)) {
			a = 0.3;
			a_1 = 0.0;
			a_2 = 0.0;
		}
		const float c = motor->p_sat_q + id * motor->p_sat_qx;
		const float r = sqrtf(SQ(a) + SQ(c) * u);
		const float ra = r + a;

		// The denominator of Ld and its change with id
		float den_d = 1.0 + id * (motor->p_sat_d + id * motor->p_sat_dd);
		float den_d_1 = motor->p_sat_d + 2.0 * id * motor->p_sat_dd;
		if (!(den_d > 0.3)) {
			den_d = 0.3;
			den_d_1 = 0.0;
		}

		// The reciprocals of r, r + a and den_d from one division, as each one takes as long as
		// several multiplications. r >= a >= 0.3.
		const float r_ra = r * ra;
		const float inv_all = 1.0 / (r_ra * den_d);
		const float inv_r_ra = inv_all * den_d;
		const float inv_r = inv_r_ra * ra;
		const float inv_ra = inv_r_ra * r;
		const float inv_d = inv_all * r_ra;

		// The first and second change of r with id, through a and through c^2, whose changes are
		// 2 * c * p_sat_qx and 2 * p_sat_qx^2
		const float r_1 = (a * a_1 + c * motor->p_sat_qx * u) * inv_r;
		const float r_2 = (SQ(a_1) + a * a_2 + SQ(motor->p_sat_qx) * u - SQ(r_1)) * inv_r;
		// The q part of the co-energy that saturates, l1 * iq^2 / (r + a), and the change of the
		// log of its denominator with id. psi_x is minus its change with id.
		const float l1 = motor->p_sat_l1;
		const float w = l1 * u * inv_ra;
		const float s1 = (r_1 + a_1) * inv_ra;

		const float lq = motor->p_sat_ll + l1 * inv_r;
		const float ld = motor->p_sat_ld0 * inv_d;
		const float psi_x = w * s1;
		const float lambda = conf_now->foc_motor_flux_linkage;
		const float lambda_act = lambda + (ld - lq) * id - psi_x;
		const float lambda_min = 0.1 * lambda;

		sat->lq = lq;
		sat->ld = ld;
		sat->psi_x = psi_x;
		sat->lambda = lambda_act > lambda_min ? lambda_act : lambda_min;

		// d psi_q / d iq = ll + l1 * a^2 / r^3, d psi_q / d id = -l1 * iq * r_1 / r^2,
		// d (Ld * id) / d id = Ld * (den_d - id * den_d_1) / den_d and d psi_x / d id from w and s1
		sat->lqq = motor->p_sat_ll + l1 * SQ(a * inv_r) * inv_r;
		sat->ldq = -l1 * iq * r_1 * SQ(inv_r);
		sat->ldd = ld * (den_d - id * den_d_1) * inv_d + w * (2.0 * SQ(s1) - (r_2 + a_2) * inv_ra);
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
static inline __attribute__((unused, always_inline))
void foc_observer_update_legacy(float v_alpha, float v_beta,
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
	case FOC_OBSERVER_SATURATED_FLUX:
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

	default:
		break;
	}

	state->l_ia_last = L * i_alpha;
	state->l_ib_last = L * i_beta;

	UTILS_NAN_ZERO(x1);
	UTILS_NAN_ZERO(x2);

	// Prevent the magnitude from getting too low, as that makes the angle very unstable. That is the rotor
	// flux x - L * i, as with Ortega x is the stator flux, which is small with shorted phases, and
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

static inline __attribute__((always_inline)) void foc_observer_update(float v_alpha, float v_beta,
		float i_alpha, float i_beta, float dt, observer_state *state, float *phase, motor_all_state_t *motor) {
	const mc_configuration *conf_now = motor->m_conf;
	if (conf_now->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX) {
		bool forced = motor->m_phase_observer_override || motor->m_cc_was_hfi;
		// The open-loop timer runs in every sensor mode. Saturation
		// HFI skips this call during injection and owns the handover.
		forced = forced && conf_now->foc_sensor_mode != FOC_SENSOR_MODE_LC_HFI;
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

static inline void foc_norm_rad_fast(float *angle) {
	const foc_consts_t *fk = &g_foc_k;
	float wrapped = *angle;
	if (UTILS_UNLIKELY(fabsf(wrapped) >= fk->pi)) {
		*angle = foc_norm_rad_wrap(wrapped);
	}
}

// Return the wrapped angle as well so callers can reuse it.
static inline float foc_sincos_fast(float angle, float *s_out, float *c_out) {
	const foc_consts_t *fk = &g_foc_k;
	if (UTILS_UNLIKELY(fabsf(angle) >= fk->pi)) {
		angle = foc_norm_rad_wrap(angle);
	}
	float s = angle * (fk->par_b + fk->par_c * fabsf(angle));
	s *= fk->par_p + fk->par_q * fabsf(s);
	const float ca = fk->half_pi - fabsf(angle);
	float c = ca * (fk->par_b + fk->par_c * fabsf(ca));
	c *= fk->par_p + fk->par_q * fabsf(c);
	*s_out = s;
	*c_out = c;
	return angle;
}

static inline void foc_pll_run(float phase, float dt, float *phase_var,
					float *speed_var, mc_configuration *conf) {
	// Work on local copies of the state so that it can stay in registers
	float phase_now = *phase_var;
	float speed_now = *speed_var;

	if (UTILS_UNLIKELY(UTILS_IS_NAN(phase_now + speed_now))) {
		UTILS_NAN_ZERO(phase_now);
		UTILS_NAN_ZERO(speed_now);
	}
	float delta_theta = phase - phase_now;
	foc_norm_rad_fast(&delta_theta);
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

static inline float foc_correct_encoder_sl(float obs_angle, float enc_angle, float speed,
							 motor_all_state_t *motor) {
	const float spd_abs = fabsf(speed);
	if (motor->m_using_encoder) {
		if (spd_abs > motor->p_sl_rad_hi) {
			motor->m_using_encoder = false;
		}
	} else {
		if (spd_abs < motor->p_sl_rad_lo) {
			motor->m_using_encoder = true;
		}
	}

	return motor->m_using_encoder ? enc_angle : obs_angle;
}

_Static_assert(offsetof(TIM_TypeDef, CR1) == 0 && offsetof(TIM_TypeDef, CCR1) == 52 &&
		offsetof(TIM_TypeDef, CCR2) == 56 && offsetof(TIM_TypeDef, CCR3) == 60 &&
		TIM_CR1_UDIS == 2, "The timer writes below use these offsets");

// Write the three compare values with the update event disabled, so that the timer does not take
// some of them from this cycle and some from the last one. In asm, as GCC needs two more registers
// for this, which makes foc_svm_apply push and pop.
static inline __attribute__((always_inline)) void foc_svm_write_one(
		TIM_TypeDef *tim, uint32_t tA, uint32_t tB, uint32_t tC) {
#ifdef HW_HAS_3_SHUNTS
	const uint32_t c2 = tB, c3 = tC;
#else
	const uint32_t c2 = tC, c3 = tB;
#endif
	const uint32_t cr1 = tim->CR1 | TIM_CR1_UDIS;
	tim->CR1 = cr1;
	tim->CCR1 = tA;
	tim->CCR2 = c2;
	tim->CCR3 = c3;
	tim->CR1 = cr1 & ~TIM_CR1_UDIS;
}

// Convert three centered timer counts to [0, *t_max_ptr] and write them as foc_svm_write_one does.
// It needs only r0-r3 and ip, so foc_svm_apply pushes nothing.
static inline __attribute__((always_inline)) void foc_svm_clamp_write_f(
		TIM_TypeDef *tim, const int *t_max_ptr, float fa, float fb, float fc) {
#ifdef HW_HAS_DUAL_PARALLEL
	// Both bridges drive the same motor and must never differ
	(void)tim;
	int tA = (int)fa, tB = (int)fb, tC = (int)fc;
	utils_truncate_number_int(&tA, 0, *t_max_ptr);
	utils_truncate_number_int(&tB, 0, *t_max_ptr);
	utils_truncate_number_int(&tC, 0, *t_max_ptr);
	foc_svm_write_one(TIM1, (uint32_t)tA, (uint32_t)tB, (uint32_t)tC);
	foc_svm_write_one(TIM8, (uint32_t)tA, (uint32_t)tB, (uint32_t)tC);
#else
	int tA = (int)fa, tB = (int)fb, tC = (int)fc;
	utils_truncate_number_int(&tA, 0, *t_max_ptr);
	utils_truncate_number_int(&tB, 0, *t_max_ptr);
	utils_truncate_number_int(&tC, 0, *t_max_ptr);
	foc_svm_write_one(tim, (uint32_t)tA, (uint32_t)tB, (uint32_t)tC);
#endif
}

#endif /* FOC_MATH_H_ */
