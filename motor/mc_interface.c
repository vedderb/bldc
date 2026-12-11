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

#pragma GCC push_options
#pragma GCC optimize ("Os")

#include "mc_interface.h"
#include "mcpwm.h"
#include "mcpwm_foc.h"
#include "ledpwm.h"
#include "stm32f4xx_conf.h"
#include "hw.h"
#include "terminal.h"
#include "batt_esr.h"
#include "batt_soc.h"
#if BATT_OCV_LEARN_ENABLE
#include "batt_ocv_collect.h"
#include "batt_ocv_ee.h"
#endif
#include "utils_math.h"
#include "utils_sys.h"
#include "ch.h"
#include "hal.h"
#include "commands.h"
#include "encoder/encoder.h"
#include "buffer.h"
#include "comm_can.h"
#include "shutdown.h"
#include "app.h"
#include "mempools.h"
#include "crc.h"
#include "bms.h"
#include "events.h"
#include "timer.h"
#include "confgenerator.h"
#include "conf_general.h"
#include "main.h"
#include <float.h>

#include <math.h>
#include <stdlib.h>
#include <string.h>

// Macros
#define DIR_MULT		(motor_now()->m_conf.m_invert_direction ? -1.0 : 1.0)

// Global variables
volatile uint16_t ADC_Value[HW_ADC_CHANNELS + HW_ADC_CHANNELS_EXTRA];
volatile float ADC_curr_norm_value[6];
volatile float ADC_curr_raw[6];

typedef struct {
	mc_configuration m_conf;
	mc_fault_code m_fault_now;
	setup_stats m_stats;
	int m_ignore_iterations;
	int m_drv_fault_iterations;
	unsigned int m_cycles_running;
	bool m_lock_enabled;
	bool m_lock_override_once;
	float m_motor_current_sum;
	float m_input_current_sum;
	float m_motor_current_iterations;
	float m_input_current_iterations;
	float m_motor_id_sum;
	float m_motor_iq_sum;
	float m_motor_id_iterations;
	float m_motor_iq_iterations;
	float m_motor_vd_sum;
	float m_motor_vq_sum;
	float m_motor_vd_iterations;
	float m_motor_vq_iterations;
	float m_amp_seconds;
	float m_amp_seconds_charged;
	float m_batt_amp_seconds_delta;
	float m_watt_seconds;
	float m_watt_seconds_charged;
	float m_position_set;
	float m_temp_fet;
	float m_temp_motor;
	float m_gate_driver_voltage;
	float m_motor_current_unbalance;
	float m_motor_current_unbalance_error_rate;
	float m_input_voltage_filtered;
	float m_input_voltage_filtered_slower;
	float m_input_current_filtered;
	uint8_t m_batt_isr_bad;
	bool m_batt_i_needs_seed;
	float m_temp_override;
	float m_i_in_filter;

	// Backup data counters
	uint64_t m_odometer_last;
	uint64_t m_runtime_last;
} motor_if_state_t;

// Private variables
static volatile motor_if_state_t m_motor_1;
#ifdef HW_HAS_DUAL_MOTORS
static volatile motor_if_state_t m_motor_2;
#endif
typedef struct {
	BATTERY_TYPE batt_type;
	int cells;
	float batt_ah;
	batt_esr_ctrl_sync_t sync;
	uint32_t meta_gen;
	mc_batt_soc_mode_t soc_mode;
	uint32_t soc_reset_gen;
	uint32_t soc_set_gen;
	float soc_set_val;
	bool boot_seeded;
#if BATT_OCV_LEARN_ENABLE
	uint32_t ocv_reset_gen;
	uint32_t ocv_epoch;
	bool ocv_enabled;
#endif
} batt_esr_ctrl_t;

#define BATT_MEAS_V_INVALID		(1U << 0)
#define BATT_MEAS_I_INVALID		(1U << 1)

typedef struct {
	float v_in;
	float v_term_filt;
	float v_comp;
	float v_ocv_est;
	float i_batt_tot;
	float r_learned_ohm;
	float r_selected_ohm;
	float r_uncertainty_proxy_ohm;
	float r_sq;
	float time_since_fit_s;
	bool est_valid;
	bool esr_override;
	bool v_valid;
	bool i_valid;
	bool meas_valid;
	bool ocv_valid;
	bool compensated;
	uint32_t status_flags;
	uint32_t esr_updates;
	BATTERY_TYPE batt_type;
	int cells;
	float batt_ah;
	int can_active_peers;
	uint8_t can_peer_ids[10];
	mc_batt_soc_mode_t mode;
	bool coulomb_initialized;
	float coulomb_soc;
	float coulomb_ah_left;
	float coulomb_ah_usable;
	float coulomb_level;
	float coulomb_wh_left;
#if BATT_OCV_LEARN_ENABLE
	bool ocv_enabled;
	bool ocv_active;
	bool ocv_levels_valid;
	bool ocv_pack_mismatch;
	bool ocv_collecting;
	bool ocv_rest_qualified;
	float ocv_v_level;
	float ocv_v_wh_left;
	float ocv_slower_level;
	float ocv_slower_wh_left;
#ifdef HW_HAS_DUAL_MOTORS
	float ocv_v2_level;
	float ocv_v2_wh_left;
	float ocv_slower2_level;
	float ocv_slower2_wh_left;
#endif
	float ocv_coverage;
	float ocv_alpha;
	float ocv_q_total_ah;
	float ocv_q_usable_config_ah;
	uint32_t ocv_updates;
	uint32_t ocv_aborts;
#endif
} batt_esr_telemetry_t;

static bool batt_tel_eval_voltage(const batt_esr_telemetry_t *tel, float *v_eval_out) {
	const bool have_display_voltage = isfinite(tel->v_ocv_est) && tel->v_ocv_est > 0.0f;
	float v_eval = have_display_voltage &&
			(tel->v_valid || tel->r_selected_ohm > 0.0f) ? tel->v_ocv_est : tel->v_term_filt;
	if (!isfinite(v_eval) || v_eval <= 0.0f) {
		v_eval = tel->v_in;
	}
	*v_eval_out = v_eval;
	return isfinite(v_eval) && v_eval > 0.0f;
}

// Single-owner estimator state (mutated exclusively by timer_thread).
static batt_esr_state_t m_batt_esr;
static batt_soc_state_t m_batt_soc;
#if BATT_OCV_LEARN_ENABLE
static batt_ocv_learn_state_t m_batt_ocv_learn;
static batt_ocv_learn_state_t m_batt_ocv_learn_prev;
static batt_ocv_curve_t m_batt_curve_prev;
static batt_soc_state_t m_batt_soc_prev;
static uint32_t m_batt_soc_set_gen_prev;
static float m_batt_rb_v;
static float m_batt_rb_i;
static float m_batt_rb_dq;
static float m_batt_rb_dt;
static bool m_batt_rb_can_incomplete;
static batt_ocv_collect_state_t m_batt_ocv_collect;
static batt_ocv_curve_t m_timer_ocv_curve;
static uint32_t m_timer_ocv_eff_epoch = 1U;
#endif
#if CAN_ENABLE
_Static_assert(sizeof(((batt_esr_telemetry_t *)0)->can_peer_ids) >= CAN_STATUS_MSGS_TO_STORE,
		"can_peer_ids buffer too small for CAN_STATUS_MSGS_TO_STORE");
_Static_assert(sizeof(((mc_batt_soc_status_t *)0)->can_peer_ids) == sizeof(((batt_esr_telemetry_t *)0)->can_peer_ids),
		"mc_batt_soc_status_t.can_peer_ids size mismatch");
static uint8_t m_prev_can_peer_ids[10];
static int m_prev_can_peers = 0;
#endif
static batt_esr_ctrl_t m_timer_ctrl;
static systime_t m_batt_esr_last_time = 0;
static float m_batt_acc_v = 0.0f;
static float m_batt_acc_i = 0.0f;
static int m_batt_acc_n = 0;
static uint8_t m_batt_acc_bad_flags = 0;
static float m_batt_v_comp_last = 0.0f;
static float m_batt_v_ocv_est = 0.0f;
static bool m_batt_v_ocv_seeded = false;
static int m_batt_esr_div = 0;

static float take_batt_amp_seconds_delta(void);

// Bounded critical-section snapshots (timer_thread never acquires m_batt_ctrl_mtx).
static mutex_t m_batt_ctrl_mtx;
static batt_esr_ctrl_t m_batt_ctrl;
static batt_esr_telemetry_t m_batt_tel;
#if BATT_OCV_LEARN_ENABLE
static batt_ocv_curve_t m_batt_ocv_curve;
static batt_ocv_learn_state_t m_batt_ocv_pub;
static batt_ocv_learn_state_t m_batt_ocv_saved_st;
static uint32_t m_batt_ocv_pub_seq = 0U;
static bool m_batt_ocv_unsaved = false;
static bool m_batt_ocv_pending_erase = false;
static bool m_batt_ocv_saved_enabled = false;
static bool m_batt_ocv_boot_io_err = false;
static systime_t m_batt_ocv_last_save_time = 0;
#endif

static void batt_ctrl_publish_locked(const batt_esr_ctrl_t *next) {
	utils_sys_lock_cnt();
	m_batt_ctrl = *next;
	utils_sys_unlock_cnt();
}

static void batt_ctrl_read(batt_esr_ctrl_t *out) {
	utils_sys_lock_cnt();
	*out = m_batt_ctrl;
	utils_sys_unlock_cnt();
}

static void batt_tel_publish_checked(const batt_esr_telemetry_t *snap,
#if BATT_OCV_LEARN_ENABLE
		const batt_ocv_curve_t *curve_snap, const batt_esr_ctrl_t *ctrl_snap,
		bool ocv_emitted,
#endif
		uint32_t meta_gen) {
#if BATT_OCV_LEARN_ENABLE
	bool rollback_ocv = false;
	bool rollback_same_pack = false;
	bool rollback_keep_prev_curve = false;
#endif
	utils_sys_lock_cnt();
#if BATT_OCV_LEARN_ENABLE
	const bool ocv_ctrl_diverged =
			(m_batt_ctrl.sync.invalidate_gen != ctrl_snap->sync.invalidate_gen) ||
			(m_batt_ctrl.ocv_reset_gen != ctrl_snap->ocv_reset_gen) ||
			(m_batt_ctrl.ocv_epoch != ctrl_snap->ocv_epoch) ||
			(m_batt_ctrl.ocv_enabled != ctrl_snap->ocv_enabled) ||
			(m_batt_ctrl.batt_type != ctrl_snap->batt_type) ||
			(m_batt_ctrl.cells != ctrl_snap->cells) ||
			(fabsf(m_batt_ctrl.batt_ah - ctrl_snap->batt_ah) > 1e-6f);
#endif
	if (meta_gen == m_batt_ctrl.meta_gen) {
		m_batt_tel = *snap;
	}
#if BATT_OCV_LEARN_ENABLE
	if (meta_gen == m_batt_ctrl.meta_gen || !ocv_ctrl_diverged) {
		if (curve_snap) {
			m_batt_ocv_curve = *curve_snap;
		} else {
			m_batt_ocv_curve.valid = false;
		}
		if (ocv_emitted) {
			m_batt_ocv_pub = m_batt_ocv_learn;
			m_batt_ocv_pub_seq++;
			m_batt_ocv_unsaved = true;
			m_batt_ocv_pending_erase = false;
		}
	} else if (ocv_emitted) {
		rollback_ocv = true;
		rollback_same_pack = (m_batt_ctrl.sync.invalidate_gen == ctrl_snap->sync.invalidate_gen);
		rollback_keep_prev_curve = rollback_same_pack &&
				m_batt_ctrl.ocv_enabled &&
				(m_batt_ctrl.ocv_reset_gen == ctrl_snap->ocv_reset_gen);
	}
#endif
	utils_sys_unlock_cnt();
#if BATT_OCV_LEARN_ENABLE
	if (rollback_ocv) {
		m_batt_ocv_learn = m_batt_ocv_learn_prev;
		m_timer_ocv_curve = m_batt_curve_prev;
		m_batt_soc = m_batt_soc_prev;
		m_timer_ctrl.soc_set_gen = m_batt_soc_set_gen_prev;
		batt_ocv_collect_reset(&m_batt_ocv_collect);
		if (rollback_same_pack && !m_batt_rb_can_incomplete) {
			const batt_ocv_curve_t *prev_c =
					(rollback_keep_prev_curve && m_batt_curve_prev.valid) ?
					&m_batt_curve_prev : NULL;
			batt_soc_step_curve(&m_batt_soc, prev_c, m_timer_ctrl.batt_type,
					m_timer_ctrl.cells, m_timer_ctrl.batt_ah,
					m_batt_rb_v, m_batt_rb_i, m_batt_rb_dq, m_batt_rb_dt,
					m_motor_1.m_conf.m_batt_filter_const);
		}
	}
#endif
}

static bool motor_is_idle_for_flash(const volatile motor_if_state_t *motor, bool is_second_motor) {
	if (motor->m_conf.motor_type == MOTOR_TYPE_FOC) {
		return mcpwm_foc_get_state() == MC_STATE_OFF &&
				mcpwm_foc_is_pwm_disabled(is_second_motor);
	}
	return mc_interface_get_state() == MC_STATE_OFF;
}

bool mc_interface_is_motor_idle_for_flash(void) {
	if (!main_init_done()) {
		return true;
	}
	int motor_old = mc_interface_get_motor_thread();
	mc_interface_select_motor_thread(1);
	bool idle = motor_is_idle_for_flash(&m_motor_1, false);
#ifdef HW_HAS_DUAL_MOTORS
	mc_interface_select_motor_thread(2);
	idle = idle && motor_is_idle_for_flash(&m_motor_2, true);
#endif
	mc_interface_select_motor_thread(motor_old);
	return idle;
}

#if BATT_OCV_LEARN_ENABLE
static batt_ocv_ee_read_res_t batt_ocv_ee_read_cb(void *ctx,
		int slot, uint32_t *out) {
	(void)ctx;
	return conf_general_read_eeprom_var_batt_ocv(out, slot);
}

static bool batt_ocv_ee_commit_cb(void *ctx,
		const batt_ocv_ee_op_t *ops, size_t count) {
	return conf_general_store_eeprom_ops_batt_ocv(ops, count, ctx != NULL);
}

static void batt_ocv_ee_boot_init(bool reset_conf,
		batt_ocv_learn_eval_t *ev_boot) {
	m_batt_ctrl.ocv_epoch = 1U;
	m_batt_ctrl.ocv_enabled = false;
	m_timer_ocv_eff_epoch = 1U;
	memset(&m_batt_ocv_learn, 0, sizeof(m_batt_ocv_learn));
	batt_ocv_collect_init(&m_batt_ocv_collect, BATT_OCV_COLLECT_REST_DWELL_DEFAULT_S);
	memset(&m_timer_ocv_curve, 0, sizeof(m_timer_ocv_curve));
	memset(&m_batt_ocv_curve, 0, sizeof(m_batt_ocv_curve));
	memset(&m_batt_ocv_pub, 0, sizeof(m_batt_ocv_pub));
	memset(&m_batt_ocv_saved_st, 0, sizeof(m_batt_ocv_saved_st));
	memset(ev_boot, 0, sizeof(*ev_boot));
	m_batt_ocv_pub_seq = 0U;
	m_batt_ocv_unsaved = false;
	m_batt_ocv_pending_erase = false;
	m_batt_ocv_saved_enabled = false;
	m_batt_ocv_boot_io_err = false;
	m_batt_ocv_last_save_time = chVTGetSystemTimeX();

	if (reset_conf) {
		if (!batt_ocv_ee_ab_erase(batt_ocv_ee_read_cb, batt_ocv_ee_commit_cb, NULL)) {
			m_batt_ocv_unsaved = true;
			m_batt_ocv_pending_erase = true;
		}
		return;
	}

	bool loaded_enabled = false;
	const batt_ocv_ee_load_res_t ee_res = batt_ocv_ee_ab_load(
			m_batt_ctrl.batt_type, m_batt_ctrl.cells, m_batt_ctrl.batt_ah,
			&m_batt_ocv_learn, &loaded_enabled, batt_ocv_ee_read_cb, NULL);
	if (ee_res == BATT_OCV_EE_LOAD_OK) {
		m_batt_ctrl.ocv_enabled = loaded_enabled;
		m_batt_ocv_pub = m_batt_ocv_learn;
		m_batt_ocv_pub_seq = 1U;
		m_batt_ocv_saved_st = m_batt_ocv_learn;
		m_batt_ocv_saved_enabled = loaded_enabled;
		(void)batt_ocv_learn_export_curve(&m_batt_ocv_learn, true,
				loaded_enabled ? &m_timer_ocv_curve : NULL, ev_boot);
		if (!loaded_enabled) {
			m_timer_ocv_curve.valid = false;
		}
		m_batt_ocv_curve = m_timer_ocv_curve;
	} else if (ee_res == BATT_OCV_EE_LOAD_MISMATCH) {
		memset(&m_batt_ocv_learn, 0, sizeof(m_batt_ocv_learn));
		if (!batt_ocv_ee_ab_erase(batt_ocv_ee_read_cb, batt_ocv_ee_commit_cb, NULL)) {
			m_batt_ocv_unsaved = true;
			m_batt_ocv_pending_erase = true;
		}
	} else if (ee_res == BATT_OCV_EE_LOAD_IO_ERR) {
		memset(&m_batt_ocv_learn, 0, sizeof(m_batt_ocv_learn));
		m_batt_ocv_boot_io_err = true;
	}
}
#endif
// Sampling variables
#ifndef ADC_SAMPLE_MAX_LEN
#define ADC_SAMPLE_MAX_LEN		1000 // 20 byte per sample
#endif
__attribute__((section(".ram4"))) static volatile int16_t m_curr0_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_curr1_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_curr2_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_ph1_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_ph2_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_ph3_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_vzero_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile uint8_t m_status_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_curr_fir_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int16_t m_f_sw_samples[ADC_SAMPLE_MAX_LEN];
__attribute__((section(".ram4"))) static volatile int8_t m_phase_samples[ADC_SAMPLE_MAX_LEN];

static volatile int m_sample_len;
static volatile int m_sample_int;
static volatile bool m_sample_raw;
static volatile debug_sampling_mode m_sample_mode;
static volatile debug_sampling_mode m_sample_mode_last;
static volatile int m_sample_offset_last;
static volatile int m_sample_now;
static volatile int m_sample_trigger;
static volatile float m_last_adc_duration_sample;
static volatile bool m_sample_is_second_motor;
static volatile gnss_data m_gnss = {0};
static volatile bool m_wheel_speed_override = false;
static volatile float m_wheel_speed_override_value = 0.0;

typedef struct {
	bool is_second_motor;
	mc_fault_code fault_code;
	const char *info_str;
	int info_argn;
	float info_args[2];
} fault_data_local;

static volatile fault_data_local m_fault_data = {0, FAULT_CODE_NONE, 0, 0, {0, 0}};

// Private functions
static void update_override_limits(volatile motor_if_state_t *motor, volatile mc_configuration *conf);
static void run_timer_tasks(volatile motor_if_state_t *motor);
static void update_stats(volatile motor_if_state_t *motor);
static volatile motor_if_state_t *motor_now(void);
static void send_sample_block(int ind, int offset);

// Function pointers
static void(*pwn_done_func)(void) = 0;
static void(* volatile send_func_sample)(unsigned char *data, unsigned int len) = 0;

// Threads
static THD_WORKING_AREA(timer_thread_wa, 768);
static THD_FUNCTION(timer_thread, arg);
static THD_WORKING_AREA(sample_send_thread_wa, 512);
static THD_FUNCTION(sample_send_thread, arg);
static thread_t *sample_send_tp;
static THD_WORKING_AREA(fault_stop_thread_wa, 512);
static THD_FUNCTION(fault_stop_thread, arg);
static thread_t *fault_stop_tp;
static THD_WORKING_AREA(stat_thread_wa, 512);
static THD_FUNCTION(stat_thread, arg);

void mc_interface_init(bool reset_conf) {
	memset((void*)&m_motor_1, 0, sizeof(motor_if_state_t));
#ifdef HW_HAS_DUAL_MOTORS
	memset((void*)&m_motor_2, 0, sizeof(motor_if_state_t));
#endif

	if (reset_conf) {
		confgenerator_set_defaults_mcconf((mc_configuration*)&m_motor_1.m_conf);
		conf_general_store_mc_configuration((mc_configuration*)&m_motor_1.m_conf, false);
#ifdef HW_HAS_DUAL_MOTORS
		confgenerator_set_defaults_mcconf((mc_configuration*)&m_motor_2.m_conf);
		conf_general_store_mc_configuration((mc_configuration*)&m_motor_2.m_conf, true);
#endif
	} else {
		conf_general_read_mc_configuration((mc_configuration*)&m_motor_1.m_conf, false);
#ifdef HW_HAS_DUAL_MOTORS
		conf_general_read_mc_configuration((mc_configuration*)&m_motor_2.m_conf, true);
#endif
	}

#ifdef HW_HAS_DUAL_MOTORS
	m_motor_1.m_conf.motor_type = MOTOR_TYPE_FOC;
	m_motor_2.m_conf.motor_type = MOTOR_TYPE_FOC;
#endif

	m_last_adc_duration_sample = 0.0;
	m_sample_len = 1000;
	m_sample_int = 1;
	m_sample_now = 0;
	m_sample_raw = false;
	m_sample_trigger = 0;
	m_sample_mode = DEBUG_SAMPLING_OFF;
	m_sample_mode_last = DEBUG_SAMPLING_OFF;
	m_sample_offset_last = 0;
	m_sample_is_second_motor = false;

	mc_interface_stat_reset();
	chMtxObjectInit(&m_batt_ctrl_mtx);
	memset(&m_batt_ctrl, 0, sizeof(m_batt_ctrl));
	m_batt_ctrl.batt_type = m_motor_1.m_conf.si_battery_type;
	m_batt_ctrl.cells = m_motor_1.m_conf.si_battery_cells;
	m_batt_ctrl.batt_ah = m_motor_1.m_conf.si_battery_ah;
	m_batt_ctrl.soc_mode = MC_BATT_SOC_MODE_ESR;
	m_batt_ctrl.soc_set_val = -1.0f;
#if BATT_OCV_LEARN_ENABLE
	batt_ocv_learn_eval_t ev_boot;
	batt_ocv_ee_boot_init(reset_conf, &ev_boot);
#endif
	m_timer_ctrl = m_batt_ctrl;
	memset(&m_batt_tel, 0, sizeof(m_batt_tel));
	batt_esr_init(&m_batt_esr);
	m_batt_acc_v = 0.0f;
	m_batt_acc_i = 0.0f;
	m_batt_acc_n = 0;
	m_batt_acc_bad_flags = 0;
	m_motor_1.m_batt_isr_bad = 0;
	m_motor_1.m_batt_i_needs_seed = false;
#ifdef HW_HAS_DUAL_MOTORS
	m_motor_2.m_batt_isr_bad = 0;
	m_motor_2.m_batt_i_needs_seed = false;
#endif
	batt_soc_init(&m_batt_soc);
	(void)take_batt_amp_seconds_delta();
#if CAN_ENABLE
	m_prev_can_peers = 0;
	memset(m_prev_can_peer_ids, 0, sizeof(m_prev_can_peer_ids));
#endif
	m_batt_v_comp_last = 0.0f;
	m_batt_v_ocv_est = 0.0f;
	m_batt_v_ocv_seeded = false;
	m_batt_esr_div = 0;
	m_batt_esr_last_time = chVTGetSystemTimeX();

	// Start threads
	chThdCreateStatic(timer_thread_wa, sizeof(timer_thread_wa), NORMALPRIO, timer_thread, NULL);
	chThdCreateStatic(sample_send_thread_wa, sizeof(sample_send_thread_wa), NORMALPRIO - 1, sample_send_thread, NULL);
	chThdCreateStatic(fault_stop_thread_wa, sizeof(fault_stop_thread_wa), HIGHPRIO - 3, fault_stop_thread, NULL);
	chThdCreateStatic(stat_thread_wa, sizeof(stat_thread_wa), NORMALPRIO, stat_thread, NULL);

	int motor_old = mc_interface_get_motor_thread();
	mc_interface_select_motor_thread(1);
#ifdef HW_HAS_DRV8301
	drv8301_set_oc_mode(motor_now()->m_conf.m_drv8301_oc_mode);
	drv8301_set_oc_adj(motor_now()->m_conf.m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8320S)
	drv8320s_set_oc_mode(motor_now()->m_conf.m_drv8301_oc_mode);
	drv8320s_set_oc_adj(motor_now()->m_conf.m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8323S)
	drv8323s_set_oc_mode(motor_now()->m_conf.m_drv8301_oc_mode);
	drv8323s_set_oc_adj(motor_now()->m_conf.m_drv8301_oc_adj);
	DRV8323S_CUSTOM_SETTINGS();
#endif

#if defined HW_HAS_DUAL_MOTORS || defined HW_HAS_DUAL_PARALLEL
	mc_interface_select_motor_thread(2);
#ifdef HW_HAS_DRV8301
	drv8301_set_oc_mode(motor_now()->m_conf.m_drv8301_oc_mode);
	drv8301_set_oc_adj(motor_now()->m_conf.m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8320S)
	drv8320s_set_oc_mode(motor_now()->m_conf.m_drv8301_oc_mode);
	drv8320s_set_oc_adj(motor_now()->m_conf.m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8323S)
	drv8323s_set_oc_mode(motor_now()->m_conf.m_drv8301_oc_mode);
	drv8323s_set_oc_adj(motor_now()->m_conf.m_drv8301_oc_adj);
	DRV8323S_CUSTOM_SETTINGS();
#endif
#endif
	mc_interface_select_motor_thread(motor_old);

	encoder_init(&motor_now()->m_conf);

	// Initialize selected implementation
	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_init(&motor_now()->m_conf);
		break;

	case MOTOR_TYPE_FOC:
#ifdef HW_HAS_DUAL_MOTORS
		mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_2.m_conf);
#else
		mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_1.m_conf);
#endif
		break;

	default:
		break;
	}

	// Seed the filters from live reading so consumers don't see them slowly
	// converge from 0 after boot. Preserve each motor's already-converged
	// ADC filter (used by discharge/regen cutoffs) and only overwrite it when
	// calibration was skipped or the filter is still uninitialized.
	chMtxLock(&m_batt_ctrl_mtx);
	chSysLock();
	float v_raw = GET_INPUT_VOLTAGE();
	bool raw_ok = isfinite(v_raw) && v_raw > 0.0f;
	float v_filt1 = m_motor_1.m_input_voltage_filtered;
	bool filt1_converged = isfinite(v_filt1) && v_filt1 > 0.0f &&
			(!raw_ok || fabsf(v_filt1 - v_raw) < 0.25f * v_raw);
	float v_seed = filt1_converged ? v_filt1 : (raw_ok ? v_raw : 0.0f);
	if (!filt1_converged) {
		m_motor_1.m_input_voltage_filtered = v_seed;
	}
	m_motor_1.m_input_voltage_filtered_slower = v_seed;
#ifdef HW_HAS_DUAL_MOTORS
	float v_filt2 = m_motor_2.m_input_voltage_filtered;
	bool filt2_converged = isfinite(v_filt2) && v_filt2 > 0.0f &&
			(!raw_ok || fabsf(v_filt2 - v_raw) < 0.25f * v_raw);
	if (!filt2_converged) {
		m_motor_2.m_input_voltage_filtered = raw_ok ? v_raw : v_seed;
	}
	m_motor_2.m_input_voltage_filtered_slower = v_seed;
#endif
	m_batt_acc_v = 0.0f;
	m_batt_acc_i = 0.0f;
	m_batt_acc_n = 0;
	m_batt_acc_bad_flags = 0;
	m_motor_1.m_batt_isr_bad = 0;
	m_motor_1.m_batt_i_needs_seed = false;
#ifdef HW_HAS_DUAL_MOTORS
	m_motor_2.m_batt_isr_bad = 0;
	m_motor_2.m_batt_i_needs_seed = false;
#endif
	m_batt_v_comp_last = v_seed;
	m_batt_v_ocv_est = v_seed;
	m_batt_v_ocv_seeded = (raw_ok || filt1_converged) && (v_seed > 0.0f);
	batt_esr_telemetry_t tel_seed = {0};
	tel_seed.v_in = v_seed;
	tel_seed.v_term_filt = v_seed;
	tel_seed.v_comp = v_seed;
	tel_seed.v_ocv_est = v_seed;
	tel_seed.v_valid = (raw_ok || filt1_converged) && (v_seed > 0.0f);
	tel_seed.i_valid = false;
	tel_seed.meas_valid = false;
	tel_seed.ocv_valid = false;
	tel_seed.status_flags = (tel_seed.v_valid ? 0U : BATT_ESR_STATUS_INVALID_VOLTAGE) |
			BATT_ESR_STATUS_INVALID_CURRENT | BATT_ESR_STATUS_LOW_EXCITATION;
	tel_seed.batt_type = m_motor_1.m_conf.si_battery_type;
	tel_seed.cells = m_motor_1.m_conf.si_battery_cells;
	tel_seed.batt_ah = m_motor_1.m_conf.si_battery_ah;
	tel_seed.mode = MC_BATT_SOC_MODE_ESR;
	tel_seed.coulomb_ah_usable = batt_soc_usable_ah(tel_seed.batt_type, tel_seed.batt_ah);
	tel_seed.coulomb_level = batt_soc_voltage_level(tel_seed.batt_type, tel_seed.cells,
			tel_seed.batt_ah, tel_seed.v_ocv_est, &tel_seed.coulomb_wh_left);
#if BATT_OCV_LEARN_ENABLE
	tel_seed.ocv_enabled = m_batt_ctrl.ocv_enabled;
	tel_seed.ocv_active = m_batt_ocv_curve.valid;
	tel_seed.ocv_pack_mismatch = m_batt_ocv_learn.pack_mismatch;
	tel_seed.ocv_coverage = ev_boot.coverage;
	tel_seed.ocv_alpha = m_batt_ocv_learn.initialized ? ev_boot.alpha : 1.0f;
	tel_seed.ocv_q_total_ah = ev_boot.q_total_ah;
	tel_seed.ocv_q_usable_config_ah = tel_seed.coulomb_ah_usable;
	tel_seed.ocv_updates = m_batt_ocv_learn.update_count;
	if (m_batt_ocv_curve.valid && tel_seed.cells > 0) {
		tel_seed.ocv_v_level = batt_soc_voltage_level_curve(&m_batt_ocv_curve,
				tel_seed.batt_type, tel_seed.cells, tel_seed.batt_ah,
				tel_seed.v_term_filt, &tel_seed.ocv_v_wh_left);
		tel_seed.ocv_slower_level = batt_soc_voltage_level_curve(&m_batt_ocv_curve,
				tel_seed.batt_type, tel_seed.cells, tel_seed.batt_ah,
				tel_seed.v_ocv_est, &tel_seed.ocv_slower_wh_left);
#ifdef HW_HAS_DUAL_MOTORS
		tel_seed.ocv_v2_level = batt_soc_voltage_level_curve(&m_batt_ocv_curve,
				tel_seed.batt_type, tel_seed.cells, tel_seed.batt_ah,
				m_motor_2.m_input_voltage_filtered, &tel_seed.ocv_v2_wh_left);
		tel_seed.ocv_slower2_level = batt_soc_voltage_level_curve(&m_batt_ocv_curve,
				tel_seed.batt_type, tel_seed.cells, tel_seed.batt_ah,
				m_motor_2.m_input_voltage_filtered_slower, &tel_seed.ocv_slower2_wh_left);
#endif
		tel_seed.ocv_levels_valid = true;
		tel_seed.coulomb_level = tel_seed.ocv_slower_level;
		tel_seed.coulomb_wh_left = tel_seed.ocv_slower_wh_left;
	}
#endif
	m_batt_tel = tel_seed;

	m_batt_ctrl.meta_gen++;
	m_batt_ctrl.sync.override_enabled = false;
	m_batt_ctrl.sync.r_override_ohm = 0.0f;
	m_batt_ctrl.soc_set_val = -1.0f;
	m_batt_ctrl.boot_seeded = true;
	chSysUnlock();
	chMtxUnlock(&m_batt_ctrl_mtx);
	bms_init((bms_config*)&m_motor_1.m_conf.bms);
}

int mc_interface_motor_now(void) {
#if defined HW_HAS_DUAL_MOTORS || defined HW_HAS_DUAL_PARALLEL
	int isr_motor = mcpwm_foc_isr_motor();
	int thd_motor = chThdGetSelfX()->motor_selected;

	if (isr_motor > 0) {
		return isr_motor;
	} else if (thd_motor > 0) {
		return thd_motor;
	} else {
		return 1;
	}
#else
	return 1;
#endif
}

/**
 * Select motor for current thread. When a thread has a motor selected,
 * the mc_interface functions will use that motor for that thread. This
 * is only relevant for dual motor hardware.
 *
 * @param motor
 * 0: no specific motor selected, the last motor will be used.
 * 1: motor 1 selected (default).
 * 2: motor 2 selected.
 */
void mc_interface_select_motor_thread(int motor) {
#if defined HW_HAS_DUAL_MOTORS || defined HW_HAS_DUAL_PARALLEL
	if (motor == 0 || motor == 1 || motor == 2) {
		chThdGetSelfX()->motor_selected = motor;
	}
#else
	(void)motor;
#endif
}

/**
 * Get the motor selected for the current thread.
 *
 * @return
 * 0: no specific motor selected, the last motor will be used.
 * 1: motor 1 selected (default).
 * 2: motor 2 selected.
 */
int mc_interface_get_motor_thread(void) {
	return chThdGetSelfX()->motor_selected;
}

const volatile mc_configuration* mc_interface_get_configuration(void) {
	return &motor_now()->m_conf;
}

#if BATT_OCV_LEARN_ENABLE
static void batt_tel_refresh_coulomb_stock_locked(void) {
	const float stock_usable = batt_soc_usable_ah(m_batt_tel.batt_type, m_batt_tel.batt_ah);
	const bool valid_chem = stock_usable > 0.0f &&
			batt_soc_chemistry_policy(m_batt_tel.batt_type) != BATT_SOC_POLICY_VOLTAGE_ONLY;
	if (m_batt_tel.coulomb_initialized && valid_chem) {
		m_batt_tel.coulomb_ah_usable = stock_usable;
		float ah_left = m_batt_tel.coulomb_soc * stock_usable;
		utils_truncate_number(&ah_left, 0.0f, stock_usable);
		m_batt_tel.coulomb_ah_left = ah_left;
		m_batt_tel.coulomb_level = batt_soc_level_from_soc(NULL,
				m_batt_tel.batt_type, m_batt_tel.cells, m_batt_tel.batt_ah,
				m_batt_tel.coulomb_soc, ah_left, &m_batt_tel.coulomb_wh_left);
	} else {
		m_batt_tel.coulomb_initialized = false;
		m_batt_tel.coulomb_soc = 0.0f;
		m_batt_tel.coulomb_ah_left = 0.0f;
		m_batt_tel.coulomb_ah_usable = valid_chem ? stock_usable : 0.0f;
		m_batt_tel.coulomb_level = batt_soc_voltage_level(m_batt_tel.batt_type,
				m_batt_tel.cells, m_batt_tel.batt_ah,
				m_batt_tel.v_ocv_est, &m_batt_tel.coulomb_wh_left);
	}
}

static void batt_tel_clear_ocv_locked(bool clear_learn_stats) {
	m_batt_ocv_curve.valid = false;
	m_batt_tel.ocv_active = false;
	m_batt_tel.ocv_levels_valid = false;
	m_batt_tel.ocv_collecting = false;
	m_batt_tel.ocv_rest_qualified = false;
	if (clear_learn_stats) {
		m_batt_tel.ocv_pack_mismatch = false;
		m_batt_tel.ocv_coverage = 0.0f;
		m_batt_tel.ocv_alpha = 1.0f;
		m_batt_tel.ocv_q_total_ah = 0.0f;
		m_batt_tel.ocv_updates = 0U;
		m_batt_tel.ocv_aborts = 0U;
	}
	batt_tel_refresh_coulomb_stock_locked();
}
#endif

static void batt_ctrl_sync_conf_mtx_locked(BATTERY_TYPE batt_type, int cells,
		float batt_ah) {
	bool batt_pack_changed = (m_batt_ctrl.batt_type != batt_type) ||
			(m_batt_ctrl.cells != cells);
	bool batt_meta_changed = batt_pack_changed || (m_batt_ctrl.batt_ah != batt_ah);
	if (!batt_meta_changed) {
		return;
	}

	batt_esr_ctrl_t next = m_batt_ctrl;
	next.batt_type = batt_type;
	next.cells = cells;
	next.batt_ah = batt_ah;
	next.meta_gen++;
#if BATT_OCV_LEARN_ENABLE
	next.ocv_reset_gen++;
#endif
	if (batt_pack_changed) {
		next.sync.invalidate_gen++;
		next.sync.override_enabled = false;
		next.sync.r_override_ohm = 0.0f;
		next.soc_set_val = -1.0f;
	}
	utils_sys_lock_cnt();
	m_batt_ctrl = next;
	const float old_usable = m_batt_tel.coulomb_ah_usable;
	m_batt_tel.batt_type = next.batt_type;
	m_batt_tel.cells = next.cells;
	m_batt_tel.batt_ah = next.batt_ah;
	m_batt_tel.coulomb_ah_usable = batt_soc_usable_ah(next.batt_type, next.batt_ah);
#if BATT_OCV_LEARN_ENABLE
	m_batt_tel.ocv_q_usable_config_ah = m_batt_tel.coulomb_ah_usable;
	batt_tel_clear_ocv_locked(true);
	memset(&m_batt_ocv_pub, 0, sizeof(m_batt_ocv_pub));
	if (next.ocv_enabled) {
		batt_ocv_learn_init(&m_batt_ocv_pub, next.batt_type, next.cells, next.batt_ah);
	}
	m_batt_ocv_pending_erase = !m_batt_ocv_pub.initialized;
	m_batt_ocv_unsaved = true;
	m_batt_ocv_pub_seq++;
	if (batt_pack_changed) {
		const float v_raw = m_motor_1.m_input_voltage_filtered;
		if (isfinite(v_raw) && v_raw > 0.0f) {
			m_motor_1.m_input_voltage_filtered_slower = v_raw;
#ifdef HW_HAS_DUAL_MOTORS
			m_motor_2.m_input_voltage_filtered_slower = v_raw;
#endif
			m_batt_v_comp_last = v_raw;
			m_batt_v_ocv_est = v_raw;
			m_batt_v_ocv_seeded = true;
			m_batt_tel.v_in = v_raw;
			m_batt_tel.v_term_filt = v_raw;
			m_batt_tel.v_comp = v_raw;
			m_batt_tel.v_ocv_est = v_raw;
			m_batt_tel.v_valid = true;
		} else {
			m_batt_tel.v_in = 0.0f;
			m_batt_tel.v_term_filt = 0.0f;
			m_batt_tel.v_comp = 0.0f;
			m_batt_tel.v_ocv_est = 0.0f;
			m_batt_tel.v_valid = false;
			m_batt_tel.i_valid = false;
			m_batt_tel.meas_valid = false;
		}
		m_batt_tel.r_learned_ohm = 0.0f;
		m_batt_tel.r_selected_ohm = 0.0f;
		m_batt_tel.r_uncertainty_proxy_ohm = 0.0f;
		m_batt_tel.r_sq = 0.0f;
		m_batt_tel.time_since_fit_s = 0.0f;
		m_batt_tel.est_valid = false;
		m_batt_tel.esr_override = false;
		m_batt_tel.ocv_valid = false;
		m_batt_tel.compensated = false;
		m_batt_tel.esr_updates = 0U;
		m_batt_tel.coulomb_initialized = false;
		m_batt_tel.status_flags = (m_batt_tel.v_valid ? 0U : BATT_ESR_STATUS_INVALID_VOLTAGE) |
				(m_batt_tel.i_valid ? 0U : BATT_ESR_STATUS_INVALID_CURRENT) |
				(m_batt_tel.meas_valid ? BATT_ESR_STATUS_MEAS_VALID : 0U) |
				BATT_ESR_STATUS_LOW_EXCITATION;
	}
	batt_tel_refresh_coulomb_stock_locked();
	(void)old_usable;
#else
	if (batt_pack_changed) {
		const float v_raw = m_motor_1.m_input_voltage_filtered;
		if (isfinite(v_raw) && v_raw > 0.0f) {
			m_motor_1.m_input_voltage_filtered_slower = v_raw;
#ifdef HW_HAS_DUAL_MOTORS
			m_motor_2.m_input_voltage_filtered_slower = v_raw;
#endif
			m_batt_v_comp_last = v_raw;
			m_batt_v_ocv_est = v_raw;
			m_batt_v_ocv_seeded = true;
			m_batt_tel.v_in = v_raw;
			m_batt_tel.v_term_filt = v_raw;
			m_batt_tel.v_comp = v_raw;
			m_batt_tel.v_ocv_est = v_raw;
			m_batt_tel.v_valid = true;
		} else {
			m_batt_tel.v_in = 0.0f;
			m_batt_tel.v_term_filt = 0.0f;
			m_batt_tel.v_comp = 0.0f;
			m_batt_tel.v_ocv_est = 0.0f;
			m_batt_tel.v_valid = false;
			m_batt_tel.i_valid = false;
			m_batt_tel.meas_valid = false;
		}
		m_batt_tel.r_learned_ohm = 0.0f;
		m_batt_tel.r_selected_ohm = 0.0f;
		m_batt_tel.r_uncertainty_proxy_ohm = 0.0f;
		m_batt_tel.r_sq = 0.0f;
		m_batt_tel.time_since_fit_s = 0.0f;
		m_batt_tel.est_valid = false;
		m_batt_tel.esr_override = false;
		m_batt_tel.ocv_valid = false;
		m_batt_tel.compensated = false;
		m_batt_tel.esr_updates = 0;
		m_batt_tel.status_flags = (m_batt_tel.v_valid ? 0U : BATT_ESR_STATUS_INVALID_VOLTAGE) |
				(m_batt_tel.i_valid ? 0U : BATT_ESR_STATUS_INVALID_CURRENT) |
				(m_batt_tel.meas_valid ? BATT_ESR_STATUS_MEAS_VALID : 0U) |
				BATT_ESR_STATUS_LOW_EXCITATION;
		m_batt_tel.coulomb_initialized = false;
		m_batt_tel.coulomb_soc = 0.0f;
		m_batt_tel.coulomb_ah_left = 0.0f;
		m_batt_tel.coulomb_level = batt_soc_voltage_level(next.batt_type, next.cells,
				next.batt_ah, m_batt_tel.v_ocv_est, &m_batt_tel.coulomb_wh_left);
	} else if (m_batt_tel.coulomb_initialized && old_usable > 0.0f &&
			m_batt_tel.coulomb_ah_usable > 0.0f &&
			batt_soc_chemistry_policy(next.batt_type) != BATT_SOC_POLICY_VOLTAGE_ONLY) {
		const float ratio = m_batt_tel.coulomb_ah_usable / old_usable;
		float ah_left = m_batt_tel.coulomb_soc * m_batt_tel.coulomb_ah_usable;
		utils_truncate_number(&ah_left, 0.0f, m_batt_tel.coulomb_ah_usable);
		m_batt_tel.coulomb_ah_left = ah_left;
		const float wh = m_batt_tel.coulomb_wh_left * ratio;
		m_batt_tel.coulomb_wh_left = (wh > 0.0f) ? (isfinite(wh) ? wh : FLT_MAX) : 0.0f;
	} else {
		m_batt_tel.coulomb_initialized = false;
		m_batt_tel.coulomb_soc = 0.0f;
		m_batt_tel.coulomb_ah_left = 0.0f;
		m_batt_tel.coulomb_level = batt_soc_voltage_level(next.batt_type, next.cells,
				next.batt_ah, m_batt_tel.v_ocv_est, &m_batt_tel.coulomb_wh_left);
	}
#endif
	utils_sys_unlock_cnt();
}

void mc_interface_refresh_batt_conf(void) {
	if (motor_now() != &m_motor_1) {
		return;
	}
	chMtxLock(&m_batt_ctrl_mtx);
	batt_ctrl_sync_conf_mtx_locked(m_motor_1.m_conf.si_battery_type,
			m_motor_1.m_conf.si_battery_cells, m_motor_1.m_conf.si_battery_ah);
	chMtxUnlock(&m_batt_ctrl_mtx);
}
static void mc_conf_apply_locked(volatile motor_if_state_t *motor,
		const mc_configuration *configuration) {
	chMtxLock(&m_batt_ctrl_mtx);
	motor->m_conf = *configuration;
	if (motor == &m_motor_1) {
		batt_ctrl_sync_conf_mtx_locked(m_motor_1.m_conf.si_battery_type,
				m_motor_1.m_conf.si_battery_cells, m_motor_1.m_conf.si_battery_ah);
	}
	chMtxUnlock(&m_batt_ctrl_mtx);
}

void mc_interface_set_configuration(mc_configuration *configuration) {
	volatile motor_if_state_t *motor = motor_now();

#if defined HW_HAS_DUAL_PARALLEL
	configuration->motor_type = MOTOR_TYPE_FOC;
#else
#ifdef HW_HAS_DUAL_MOTORS
#ifndef HW_SET_SINGLE_MOTOR
	configuration->motor_type = MOTOR_TYPE_FOC;
#endif
#endif
#endif

	if (motor->m_conf.m_sensor_port_mode != configuration->m_sensor_port_mode) {
		encoder_deinit();
		encoder_init(configuration);
	} else {
		encoder_update_config(configuration);
	}

#ifdef HW_HAS_DRV8301
	drv8301_set_oc_mode(configuration->m_drv8301_oc_mode);
	drv8301_set_oc_adj(configuration->m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8320S)
	drv8320s_set_oc_mode(configuration->m_drv8301_oc_mode);
	drv8320s_set_oc_adj(configuration->m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8323S)
	drv8323s_set_oc_mode(configuration->m_drv8301_oc_mode);
	drv8323s_set_oc_adj(configuration->m_drv8301_oc_adj);
#endif

#ifdef HW_HAS_DUAL_PARALLEL
	mc_interface_select_motor_thread(2);
#ifdef HW_HAS_DRV8301
	drv8301_set_oc_mode(configuration->m_drv8301_oc_mode);
	drv8301_set_oc_adj(configuration->m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8320S)
	drv8320s_set_oc_mode(configuration->m_drv8301_oc_mode);
	drv8320s_set_oc_adj(configuration->m_drv8301_oc_adj);
#elif defined(HW_HAS_DRV8323S)
	drv8323s_set_oc_mode(configuration->m_drv8301_oc_mode);
	drv8323s_set_oc_adj(configuration->m_drv8301_oc_adj);
#endif
	mc_interface_select_motor_thread(1);
#endif

	if (motor->m_conf.motor_type != configuration->motor_type) {
		mcpwm_deinit();
		mcpwm_foc_deinit();

#ifdef HW_SET_SINGLE_MOTOR
		if (configuration->motor_type == MOTOR_TYPE_FOC) {
			hw_init_gpio();
		} else {
			HW_SET_SINGLE_MOTOR();
		}
#endif

		mc_conf_apply_locked(motor, configuration);

		switch (motor->m_conf.motor_type) {
		case MOTOR_TYPE_BLDC:
		case MOTOR_TYPE_DC:
			mcpwm_init(&motor->m_conf);
			break;

		case MOTOR_TYPE_FOC:
#ifdef HW_HAS_DUAL_MOTORS
			mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_2.m_conf);
#else
			mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_1.m_conf);
#endif
			break;

		default:
			break;
		}
	} else {
		mc_conf_apply_locked(motor, configuration);
	}

	update_override_limits(motor, &motor->m_conf);

	switch (motor->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_set_configuration(&motor->m_conf);
		break;

	case MOTOR_TYPE_FOC:
#ifdef HW_HAS_DUAL_MOTORS
		if (motor == &m_motor_1) {
			m_motor_2.m_conf.foc_f_zv = motor->m_conf.foc_f_zv;
			m_motor_2.m_conf.motor_type = motor->m_conf.motor_type;
		} else {
			m_motor_1.m_conf.foc_f_zv = motor->m_conf.foc_f_zv;
			m_motor_1.m_conf.motor_type = motor->m_conf.motor_type;
		}
#endif
		mcpwm_foc_set_configuration((mc_configuration*)&motor->m_conf);
		break;

	default:
		break;
	}

	bms_init(&configuration->bms);
}

bool mc_interface_dccal_done(void) {
	bool ret = false;
	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_is_dccal_done();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_is_dccal_done();
		break;

	default:
		break;
	}

	return ret;
}

/**
 * Set a function that should be called after each PWM cycle.
 *
 * Note: this function is called from an interrupt.
 *
 * @param p_func
 * The function to be called. 0 will not call any function.
 */
void mc_interface_set_pwm_callback(void (*p_func)(void)) {
	pwn_done_func = p_func;
}

/**
 * Lock the control by disabling all control commands.
 */
void mc_interface_lock(void) {
	motor_now()->m_lock_enabled = true;
}

/**
 * Unlock all control commands.
 */
void mc_interface_unlock(void) {
	motor_now()->m_lock_enabled = false;
}

/**
 * Allow just one motor control command in the locked state.
 */
void mc_interface_lock_override_once(void) {
	motor_now()->m_lock_override_once = true;
}

mc_fault_code mc_interface_get_fault(void) {
	return motor_now()->m_fault_now;
}

const char* mc_interface_fault_to_string(mc_fault_code fault) {
	switch (fault) {
	case FAULT_CODE_NONE: return "FAULT_CODE_NONE"; break;
	case FAULT_CODE_OVER_VOLTAGE: return "FAULT_CODE_OVER_VOLTAGE"; break;
	case FAULT_CODE_UNDER_VOLTAGE: return "FAULT_CODE_UNDER_VOLTAGE"; break;
	case FAULT_CODE_DRV: return "FAULT_CODE_DRV"; break;
	case FAULT_CODE_ABS_OVER_CURRENT: return "FAULT_CODE_ABS_OVER_CURRENT"; break;
	case FAULT_CODE_OVER_TEMP_FET: return "FAULT_CODE_OVER_TEMP_FET"; break;
	case FAULT_CODE_OVER_TEMP_MOTOR: return "FAULT_CODE_OVER_TEMP_MOTOR"; break;
	case FAULT_CODE_GATE_DRIVER_OVER_VOLTAGE: return "FAULT_CODE_GATE_DRIVER_OVER_VOLTAGE"; break;
	case FAULT_CODE_GATE_DRIVER_UNDER_VOLTAGE: return "FAULT_CODE_GATE_DRIVER_UNDER_VOLTAGE"; break;
	case FAULT_CODE_MCU_UNDER_VOLTAGE: return "FAULT_CODE_MCU_UNDER_VOLTAGE"; break;
	case FAULT_CODE_BOOTING_FROM_WATCHDOG_RESET: return "FAULT_CODE_BOOTING_FROM_WATCHDOG_RESET"; break;
	case FAULT_CODE_ENCODER_SPI: return "FAULT_CODE_ENCODER_SPI"; break;
	case FAULT_CODE_ENCODER_SINCOS_BELOW_MIN_AMPLITUDE: return "FAULT_CODE_ENCODER_SINCOS_BELOW_MIN_AMPLITUDE"; break;
	case FAULT_CODE_ENCODER_SINCOS_ABOVE_MAX_AMPLITUDE: return "FAULT_CODE_ENCODER_SINCOS_ABOVE_MAX_AMPLITUDE"; break;
    case FAULT_CODE_FLASH_CORRUPTION: return "FAULT_CODE_FLASH_CORRUPTION";
    case FAULT_CODE_FLASH_CORRUPTION_APP_CFG: return "FAULT_CODE_FLASH_CORRUPTION_APP_CFG";
    case FAULT_CODE_FLASH_CORRUPTION_MC_CFG: return "FAULT_CODE_FLASH_CORRUPTION_MC_CFG";
    case FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_1: return "FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_1";
    case FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_2: return "FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_2";
    case FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_3: return "FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_3";
    case FAULT_CODE_UNBALANCED_CURRENTS: return "FAULT_CODE_UNBALANCED_CURRENTS";
    case FAULT_CODE_BRK: return "FAULT_CODE_BRK";
    case FAULT_CODE_RESOLVER_LOT: return "FAULT_CODE_RESOLVER_LOT";
    case FAULT_CODE_RESOLVER_DOS: return "FAULT_CODE_RESOLVER_DOS";
    case FAULT_CODE_RESOLVER_LOS: return "FAULT_CODE_RESOLVER_LOS";
    case FAULT_CODE_ENCODER_NO_MAGNET: return "FAULT_CODE_ENCODER_NO_MAGNET";
	case FAULT_CODE_ENCODER_SLIP: return "FAULT_CODE_ENCODER_SLIP";
    case FAULT_CODE_ENCODER_MAGNET_TOO_STRONG: return "FAULT_CODE_ENCODER_MAGNET_TOO_STRONG";
    case FAULT_CODE_PHASE_FILTER: return "FAULT_CODE_PHASE_FILTER";
    case FAULT_CODE_ENCODER_FAULT: return "FAULT_CODE_ENCODER_FAULT";
	case FAULT_CODE_LV_OUTPUT_FAULT: return "FAULT_CODE_LV_OUTPUT_FAULT";
	case FAULT_CODE_OVERSPEED: return "FAULT_CODE_OVERSPEED";
	case FAULT_CODE_UNDERSPEED: return "FAULT_CODE_UNDERSPEED";
	case FAULT_CODE_ABS_OVERSPEED: return "FAULT_CODE_ABS_OVERSPEED";
	}

	return "Unknown fault";
}

mc_state mc_interface_get_state(void) {
	mc_state ret = MC_STATE_OFF;
	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_state();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_state();
		break;

	default:
		break;
	}

	return ret;
}

mc_control_mode mc_interface_get_control_mode(void) {
	mc_control_mode ret = CONTROL_MODE_NONE;
	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_control_mode();
		break;

	default:
		break;
	}
	return ret;
}

void mc_interface_set_duty(float dutyCycle) {
	if (fabsf(dutyCycle) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_set_duty(DIR_MULT * dutyCycle);
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_duty(DIR_MULT * dutyCycle);
		break;

	default:
		break;
	}

	events_add("set_duty", dutyCycle);
}

void mc_interface_set_duty_noramp(float dutyCycle) {
	if (fabsf(dutyCycle) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_set_duty_noramp(DIR_MULT * dutyCycle);
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_duty_noramp(DIR_MULT * dutyCycle);
		break;

	default:
		break;
	}

	events_add("set_duty_noramp", dutyCycle);
}

void mc_interface_set_pid_speed(float rpm) {
	if (fabsf(rpm) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_set_pid_speed(DIR_MULT * rpm);
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_pid_speed(DIR_MULT * rpm);
		break;

	default:
		break;
	}

	events_add("set_pid_speed", rpm);
}

void mc_interface_set_pid_pos(float pos) {
	SHUTDOWN_RESET();

	if (mc_interface_try_input()) {
		return;
	}

	volatile mc_configuration *conf = &motor_now()->m_conf;

	motor_now()->m_position_set = pos;

	pos += motor_now()->m_conf.p_pid_offset;
	pos *= DIR_MULT;

	if (encoder_is_configured()) {
		if (conf->foc_encoder_inverted) {
			pos *= -1.0;
		}
	}

	utils_norm_angle(&pos);

	switch (conf->motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_set_pid_pos(pos);
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_pid_pos(pos);
		break;

	default:
		break;
	}

	events_add("set_pid_pos", pos);
}

void mc_interface_set_current(float current) {
	if (fabsf(current) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_set_current(DIR_MULT * current);
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_current(DIR_MULT * current);
		break;

	default:
		break;
	}

	events_add("set_current", current);
}

void mc_interface_set_brake_current(float current) {
	if (fabsf(current) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_set_brake_current(DIR_MULT * current);
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_brake_current(DIR_MULT * current);
		break;

	default:
		break;
	}

	events_add("set_current_brake", current);
}

/**
 * Set current relative to the minimum and maximum current limits.
 *
 * @param current
 * The relative current value, range [-1.0 1.0]
 */
void mc_interface_set_current_rel(float val) {
	if (fabsf(val) > 0.001) {
		SHUTDOWN_RESET();
	}

	volatile mc_configuration *cfg = &motor_now()->m_conf;
	float duty = mc_interface_get_duty_cycle_now();

	if (fabsf(duty) < 0.02 || SIGN(val) == SIGN(duty)) {
		mc_interface_set_current(val * cfg->lo_current_max);
	} else {
		mc_interface_set_current(val * fabsf(cfg->lo_current_min));
	}

	if (fabsf(val * cfg->l_abs_current_max) > cfg->cc_min_current) {
		mc_interface_set_current_off_delay(0.1);
	}
}

/**
 * Set brake current relative to the minimum current limit.
 *
 * @param current
 * The relative current value, range [0.0 1.0]
 */
void mc_interface_set_brake_current_rel(float val) {
	if (fabsf(val) > 0.001) {
		SHUTDOWN_RESET();
	}

	volatile mc_configuration *cfg = &motor_now()->m_conf;

	mc_interface_set_brake_current(val * fabsf(cfg->lo_current_min));
	if (fabsf(val * cfg->lo_current_min) > cfg->cc_min_current) {
		mc_interface_set_current_off_delay(0.1);
	}
}

/**
 * Set open loop current vector to brake motor.
 *
 * @param current
 * The current value.
 */
void mc_interface_set_handbrake(float current) {
	if (fabsf(current) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		// TODO: Not implemented yet, use brake mode for now.
		mcpwm_set_brake_current(current);
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_handbrake(current);
		break;

	default:
		break;
	}

	events_add("set_handbrake", current);
}

/**
 * Set handbrake brake current relative to the minimum current limit.
 *
 * @param current
 * The relative current value, range [0.0 1.0]
 */
void mc_interface_set_handbrake_rel(float val) {
	if (fabsf(val) > 0.001) {
		SHUTDOWN_RESET();
	}

	mc_interface_set_handbrake(val * fabsf(motor_now()->m_conf.lo_current_min));
}

void mc_interface_set_openloop_current(float current, float rpm) {
	if (fabsf(current) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_openloop_current(current, DIR_MULT * rpm);
		break;

	default:
		break;
	}

	events_add("set_openloop_current", current);
}
void mc_interface_set_openloop_phase(float current, float phase){
	if (fabsf(current) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_openloop_phase(current, DIR_MULT * phase);
		break;

	default:
		break;
	}

	events_add("set_openloop_phase", phase);
}
void mc_interface_set_openloop_duty(float dutyCycle, float rpm){
	if (fabsf(dutyCycle) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_openloop_duty(dutyCycle, DIR_MULT * rpm);
		break;

	default:
		break;
	}

	events_add("set_openloop_duty", dutyCycle);
}
void mc_interface_set_openloop_duty_phase(float dutyCycle, float phase){
	if (fabsf(dutyCycle) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_openloop_duty_phase(dutyCycle, phase); // Should this use DIR_MULT?
		break;

	default:
		break;
	}

	events_add("set_openloop_duty_phase", phase);
}

void mc_interface_brake_now(void) {
	SHUTDOWN_RESET();

	mc_interface_set_duty(0.0);
}

/**
 * Disconnect the motor and let it turn freely.
 */
void mc_interface_release_motor(void) {
	if (mc_interface_try_input()) {
		return;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_release_motor();
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_release_motor();
		break;

	default:
		break;
	}

	events_add("release_motor", 0.0);
}

void mc_interface_release_motor_override(void) {
	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_release_motor();
		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_release_motor();
		break;

	default:
		break;
	}

	events_add("release_motor_override", 0.0);
}

bool mc_interface_wait_for_motor_release(float timeout) {
	systime_t time_start = chVTGetSystemTimeX();
	bool res = false;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		while (UTILS_AGE_S(time_start) < timeout) {
			if (mcpwm_get_state() == MC_STATE_OFF) {
				res = true;
				break;
			}

			chThdSleepMilliseconds(1);
		}
		break;

	case MOTOR_TYPE_FOC:
		while (UTILS_AGE_S(time_start) < timeout) {
			if (mcpwm_foc_get_state() == MC_STATE_OFF) {
				res = true;
				break;
			}

			chThdSleepMilliseconds(1);
		}
		break;

	default:
		break;
	}

	return res;
}

/**
 * Stop the motor and use braking.
 */
float mc_interface_get_duty_cycle_set(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_duty_cycle_set();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_duty_cycle_set();
		break;

	default:
		break;
	}

	return DIR_MULT * ret;
}

float mc_interface_get_duty_cycle_now(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_duty_cycle_now();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_duty_cycle_now();
		break;

	default:
		break;
	}

	return DIR_MULT * ret;
}

float mc_interface_get_sampling_frequency_now(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_switching_frequency_now();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_sampling_frequency_now();
		break;

	default:
		break;
	}

	return ret;
}

float mc_interface_get_rpm(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_rpm();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_rpm();
		break;

	default:
		break;
	}

	return DIR_MULT * ret;
}

/**
 * Get the amount of amp hours drawn from the input source.
 *
 * @param reset
 * If true, the counter will be reset after this call.
 *
 * @return
 * The amount of amp hours drawn.
 */
float mc_interface_get_amp_hours(bool reset) {
	float val = motor_now()->m_amp_seconds / 3600;

	if (reset) {
		motor_now()->m_amp_seconds = 0.0;
	}

	return val;
}

/**
 * Get the amount of amp hours fed back into the input source.
 *
 * @param reset
 * If true, the counter will be reset after this call.
 *
 * @return
 * The amount of amp hours fed back.
 */
float mc_interface_get_amp_hours_charged(bool reset) {
	float val = motor_now()->m_amp_seconds_charged / 3600;

	if (reset) {
		motor_now()->m_amp_seconds_charged = 0.0;
	}

	return val;
}

static float take_batt_amp_seconds_delta(void) {
	chSysLock();
	float delta_as = m_motor_1.m_batt_amp_seconds_delta;
	m_motor_1.m_batt_amp_seconds_delta = 0.0f;
#ifdef HW_HAS_DUAL_MOTORS
	delta_as += m_motor_2.m_batt_amp_seconds_delta;
	m_motor_2.m_batt_amp_seconds_delta = 0.0f;
#endif
	chSysUnlock();
	return delta_as;
}

/**
 * Get the amount of watt hours drawn from the input source.
 *
 * @param reset
 * If true, the counter will be reset after this call.
 *
 * @return
 * The amount of watt hours drawn.
 */
float mc_interface_get_watt_hours(bool reset) {
	float val = motor_now()->m_watt_seconds / 3600;

	if (reset) {
		motor_now()->m_watt_seconds = 0.0;
	}

	return val;
}

/**
 * Get the amount of watt hours fed back into the input source.
 *
 * @param reset
 * If true, the counter will be reset after this call.
 *
 * @return
 * The amount of watt hours fed back.
 */
float mc_interface_get_watt_hours_charged(bool reset) {
	float val = motor_now()->m_watt_seconds_charged / 3600;

	if (reset) {
		motor_now()->m_watt_seconds_charged = 0.0;
	}

	return val;
}

float mc_interface_get_tot_current(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tot_current();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tot_current();
		break;

	default:
		break;
	}

	return ret;
}

float mc_interface_get_tot_current_filtered(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tot_current_filtered();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tot_current_filtered();
		break;

	default:
		break;
	}

	return ret;
}

float mc_interface_get_tot_current_directional(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tot_current_directional();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tot_current_directional();
		break;

	default:
		break;
	}

	return DIR_MULT * ret;
}

float mc_interface_get_tot_current_directional_filtered(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tot_current_directional_filtered();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tot_current_directional_filtered();
		break;

	default:
		break;
	}

	return DIR_MULT * ret;
}

float mc_interface_get_tot_current_in(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tot_current_in();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tot_current_in();
		break;

	default:
		break;
	}

	return ret;
}

float mc_interface_get_tot_current_in_filtered(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tot_current_in_filtered();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tot_current_in_filtered();
		break;

	default:
		break;
	}

	return ret;
}

float mc_interface_get_input_voltage_filtered(void) {
	return motor_now()->m_input_voltage_filtered;
}

float mc_interface_get_abs_motor_current_unbalance(void) {
	float ret = 0.0;

#ifdef HW_HAS_3_SHUNTS
	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_abs_motor_current_unbalance();
		break;

	default:
		break;
	}
#endif
	return ret;
}

int mc_interface_set_tachometer_value(int steps) {
	int ret = 0;
	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_set_tachometer_value(DIR_MULT * steps);
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_set_tachometer_value(DIR_MULT * steps);
		break;

	default:
		break;
	}

	return DIR_MULT * ret;
}

int mc_interface_get_tachometer_value(bool reset) {
	int ret = 0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tachometer_value(reset);
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tachometer_value(reset);
		break;

	default:
		break;
	}

	return DIR_MULT * ret;
}

int mc_interface_get_tachometer_abs_value(bool reset) {
	int ret = 0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_tachometer_abs_value(reset);
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_tachometer_abs_value(reset);
		break;

	default:
		break;
	}

	return ret;
}

float mc_interface_get_last_inj_adc_isr_duration(void) {
	float ret = 0.0;

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = mcpwm_get_last_inj_adc_isr_duration();
		break;

	case MOTOR_TYPE_FOC:
		ret = -1.0;
		break;

	default:
		break;
	}

	return ret;
}

float mc_interface_read_reset_avg_motor_current(void) {
	float res = motor_now()->m_motor_current_sum / motor_now()->m_motor_current_iterations;
	motor_now()->m_motor_current_sum = 0.0;
	motor_now()->m_motor_current_iterations = 0.0;
	return res;
}

float mc_interface_read_reset_avg_input_current(void) {
	float res = motor_now()->m_input_current_sum / motor_now()->m_input_current_iterations;
	motor_now()->m_input_current_sum = 0.0;
	motor_now()->m_input_current_iterations = 0.0;
	return res;
}

/**
 * Read and reset the average direct axis motor current. (FOC only)
 *
 * @return
 * The average D axis current.
 */
float mc_interface_read_reset_avg_id(void) {
	float res = motor_now()->m_motor_id_sum / motor_now()->m_motor_id_iterations;
	motor_now()->m_motor_id_sum = 0.0;
	motor_now()->m_motor_id_iterations = 0.0;
	return res;
}

/**
 * Read and reset the average quadrature axis motor current. (FOC only)
 *
 * @return
 * The average Q axis current.
 */
float mc_interface_read_reset_avg_iq(void) {
	float res = motor_now()->m_motor_iq_sum / motor_now()->m_motor_iq_iterations;
	motor_now()->m_motor_iq_sum = 0.0;
	motor_now()->m_motor_iq_iterations = 0.0;
	return DIR_MULT * res;
}

/**
 * Read and reset the average direct axis motor voltage. (FOC only)
 *
 * @return
 * The average D axis voltage.
 */
float mc_interface_read_reset_avg_vd(void) {
	float res = motor_now()->m_motor_vd_sum / motor_now()->m_motor_vd_iterations;
	motor_now()->m_motor_vd_sum = 0.0;
	motor_now()->m_motor_vd_iterations = 0.0;
	return res;
}

/**
 * Read and reset the average quadrature axis motor voltage. (FOC only)
 *
 * @return
 * The average Q axis voltage.
 */
float mc_interface_read_reset_avg_vq(void) {
	float res = motor_now()->m_motor_vq_sum / motor_now()->m_motor_vq_iterations;
	motor_now()->m_motor_vq_sum = 0.0;
	motor_now()->m_motor_vq_iterations = 0.0;
	return DIR_MULT * res;
}

float mc_interface_get_pid_pos_set(void) {
	return motor_now()->m_position_set;
}

float mc_interface_get_pid_pos_now(void) {
	float ret = 0.0;

	volatile mc_configuration *conf = &motor_now()->m_conf;

	switch (conf->motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		ret = encoder_read_deg();
		break;

	case MOTOR_TYPE_FOC:
		ret = mcpwm_foc_get_pid_pos_now();
		break;

	default:
		break;
	}

	if (encoder_is_configured()) {
		if (conf->foc_encoder_inverted) {
			ret *= -1.0;
		}
	}

	ret *= DIR_MULT;
	ret -= motor_now()->m_conf.p_pid_offset;
	utils_norm_angle(&ret);

	return ret;
}

/**
 * Update the offset such that the current angle becomes angle_now
 */
void mc_interface_update_pid_pos_offset(float angle_now, bool store) {
	mc_configuration *mcconf = mempools_alloc_mcconf();
	*mcconf = *mc_interface_get_configuration();

	mcconf->p_pid_offset += mc_interface_get_pid_pos_now() - angle_now;
	utils_norm_angle(&mcconf->p_pid_offset);

	if (store) {
		conf_general_store_mc_configuration(mcconf, mc_interface_get_motor_thread() == 2);
	}

	mc_interface_set_configuration(mcconf);

	mempools_free_mcconf(mcconf);
}

float mc_interface_get_last_sample_adc_isr_duration(void) {
	return m_last_adc_duration_sample;
}

void mc_interface_sample_print_data(debug_sampling_mode mode, uint16_t len, uint8_t decimation, bool raw, 
		void(*reply_func)(unsigned char *data, unsigned int len)) {

	send_func_sample = reply_func;

	if (len > ADC_SAMPLE_MAX_LEN) {
		len = ADC_SAMPLE_MAX_LEN;
	}

	if (mode == DEBUG_SAMPLING_SEND_LAST_SAMPLES) {
		chEvtSignal(sample_send_tp, (eventmask_t) 1);
	} else if (mode == DEBUG_SAMPLING_SEND_SINGLE_SAMPLE) {
		send_sample_block(len, m_sample_offset_last);
	} else {
		m_sample_trigger = -1;
		m_sample_now = 0;
		m_sample_len = len;
		m_sample_int = decimation;
		m_sample_mode = mode;
		m_sample_raw = raw;
#ifdef HW_HAS_DUAL_MOTORS
		m_sample_is_second_motor = motor_now() == &m_motor_2;
#endif
	}
}

/**
 * Get filtered MOSFET temperature. The temperature is pre-calculated, so this
 * functions is fast.
 *
 * @return
 * The filtered MOSFET temperature.
 */
float mc_interface_temp_fet_filtered(void) {
	return motor_now()->m_temp_fet;
}

/**
 * Get filtered motor temperature. The temperature is pre-calculated, so this
 * functions is fast.
 *
 * @return
 * The filtered motor temperature.
 */
float mc_interface_temp_motor_filtered(void) {
	return motor_now()->m_temp_motor;
}

/**
 * Get the battery level, based on battery settings in configuration. Notice that
 * this function is based on remaining watt hours, and not amp hours.
 *
 * @param wh_left
 * Pointer to where to store the remaining watt hours, can be null.
 *
 * @return
 * Battery level, range 0 to 1
 */
static float battery_pack_wh_tot(BATTERY_TYPE batt_type, int cells, float ah_tot) {
	if (cells <= 0 || !isfinite(ah_tot) || ah_tot <= 0.0f) {
		return 0.0f;
	}

	float avg_v = 0.0f;
	switch (batt_type) {
	case BATTERY_TYPE_LIION_3_0__4_2:
		avg_v = ((3.2f + 4.2f) / 2.0f) * (float)cells;
		ah_tot *= 0.85f; // 0.85 because the battery is not fully depleted below 3.2V / cell.
		break;

	case BATTERY_TYPE_LIIRON_2_6__3_6:
		avg_v = ((2.8f + 3.6f) / 2.0f) * (float)cells;
		break;

	case BATTERY_TYPE_LEAD_ACID:
		// TODO: This does not really work for lead-acid batteries
		avg_v = ((2.1f + 2.36f) / 2.0f) * (float)cells;
		break;

	default:
		return 0.0f;
	}

	return (isfinite(avg_v) && avg_v > 0.0f) ? (ah_tot * avg_v) : 0.0f;
}

float mc_interface_get_battery_wh_tot(void) {
	batt_esr_telemetry_t tel;
	utils_sys_lock_cnt();
	tel = m_batt_tel;
	utils_sys_unlock_cnt();

	return battery_pack_wh_tot(tel.batt_type, tel.cells, tel.batt_ah);
}

float mc_interface_get_battery_level(float *wh_left) {
	const volatile motor_if_state_t *motor = motor_now();
	batt_esr_telemetry_t tel;
	mc_batt_soc_mode_t mode;
	BATTERY_TYPE conf_type;
	int conf_cells;
	float conf_ah;
	bool coulomb_ok;

	utils_sys_lock_cnt();
	tel = m_batt_tel;
	mode = m_batt_ctrl.soc_mode;
	coulomb_ok = (mode == MC_BATT_SOC_MODE_COULOMB) && tel.coulomb_initialized &&
			(tel.cells > 0) && (tel.coulomb_ah_usable > 0.0f) &&
			(batt_soc_chemistry_policy(tel.batt_type) != BATT_SOC_POLICY_VOLTAGE_ONLY);
	conf_type = motor->m_conf.si_battery_type;
	conf_cells = motor->m_conf.si_battery_cells;
	conf_ah = motor->m_conf.si_battery_ah;
#if BATT_OCV_LEARN_ENABLE && defined(HW_HAS_DUAL_MOTORS)
	const bool use_m2_ocv = (motor == &m_motor_2);
#endif
	utils_sys_unlock_cnt();

	float v_eval = 0.0f;
	const bool have_eval_v = batt_tel_eval_voltage(&tel, &v_eval);
	if (mode == MC_BATT_SOC_MODE_COULOMB) {
		if (coulomb_ok) {
			if (wh_left) {
				*wh_left = tel.coulomb_wh_left;
			}
			return tel.coulomb_level;
		}
		if (!have_eval_v) {
			if (wh_left) {
				*wh_left = 0.0f;
			}
			return 0.0f;
		}
#if BATT_OCV_LEARN_ENABLE
		if (tel.ocv_active && tel.ocv_levels_valid) {
			if (wh_left) {
				*wh_left = tel.ocv_slower_wh_left;
			}
			return tel.ocv_slower_level;
		}
#endif
		// Coulomb fallback remains anchored to the shared primary-pack voltage snapshot.
		return batt_soc_voltage_level(tel.batt_type, tel.cells, tel.batt_ah, v_eval, wh_left);
	}

	if (!have_eval_v) {
		if (wh_left) {
			*wh_left = 0.0f;
		}
		return 0.0f;
	}
#if BATT_OCV_LEARN_ENABLE
	if (tel.ocv_active && tel.ocv_levels_valid && conf_type == tel.batt_type &&
			conf_cells == tel.cells && fabsf(conf_ah - tel.batt_ah) <= 1e-6f) {
		if (mode == MC_BATT_SOC_MODE_VOLTAGE && tel.v_valid) {
			if (wh_left) {
				*wh_left =
#ifdef HW_HAS_DUAL_MOTORS
						use_m2_ocv ? tel.ocv_v2_wh_left :
#endif
						tel.ocv_v_wh_left;
			}
			return
#ifdef HW_HAS_DUAL_MOTORS
					use_m2_ocv ? tel.ocv_v2_level :
#endif
					tel.ocv_v_level;
		}
		if (wh_left) {
			*wh_left =
#ifdef HW_HAS_DUAL_MOTORS
					(use_m2_ocv && mode != MC_BATT_SOC_MODE_COULOMB) ? tel.ocv_slower2_wh_left :
#endif
					tel.ocv_slower_wh_left;
		}
		return
#ifdef HW_HAS_DUAL_MOTORS
				(use_m2_ocv && mode != MC_BATT_SOC_MODE_COULOMB) ? tel.ocv_slower2_level :
#endif
				tel.ocv_slower_level;
	}
#endif
	if (mode == MC_BATT_SOC_MODE_VOLTAGE && tel.v_valid &&
			isfinite(tel.v_term_filt) && tel.v_term_filt > 0.0f) {
		v_eval = tel.v_term_filt;
	}
	return batt_soc_voltage_level(tel.batt_type, tel.cells, tel.batt_ah, v_eval, wh_left);
}

void mc_interface_get_batt_soc_status(mc_batt_soc_status_t *out) {
	if (!out) {
		return;
	}

	batt_esr_telemetry_t tel;
#if BATT_OCV_LEARN_ENABLE
	bool ocv_unsaved;
#endif
	utils_sys_lock_cnt();
	tel = m_batt_tel;
#if BATT_OCV_LEARN_ENABLE
	ocv_unsaved = m_batt_ocv_unsaved;
#endif
	utils_sys_unlock_cnt();

	float raw_wh_left = 0.0f;
	float esr_wh_left = 0.0f;
	float v_eval = 0.0f;
	const bool have_eval_v = batt_tel_eval_voltage(&tel, &v_eval);
#if BATT_OCV_LEARN_ENABLE
	float raw_level = 0.0f;
	float esr_level = 0.0f;
	if (tel.ocv_active && tel.ocv_levels_valid) {
		if (tel.v_valid) {
			raw_level = tel.ocv_v_level;
			raw_wh_left = tel.ocv_v_wh_left;
		}
		if (have_eval_v) {
			esr_level = tel.ocv_slower_level;
			esr_wh_left = tel.ocv_slower_wh_left;
		}
	} else {
		raw_level = tel.v_valid ?
				batt_soc_voltage_level(tel.batt_type, tel.cells, tel.batt_ah, tel.v_term_filt, &raw_wh_left) : 0.0f;
		esr_level = have_eval_v ?
				batt_soc_voltage_level(tel.batt_type, tel.cells, tel.batt_ah, v_eval, &esr_wh_left) : 0.0f;
	}
#else
	const float raw_level = tel.v_valid ?
			batt_soc_voltage_level(tel.batt_type, tel.cells, tel.batt_ah, tel.v_term_filt, &raw_wh_left) : 0.0f;
	const float esr_level = have_eval_v ?
			batt_soc_voltage_level(tel.batt_type, tel.cells, tel.batt_ah, v_eval, &esr_wh_left) : 0.0f;
#endif
	out->v_in = tel.v_in;
	out->v_term_filt = tel.v_term_filt;
	out->v_comp = tel.v_comp;
	out->v_ocv_est = tel.v_ocv_est;
	out->i_batt_tot = tel.i_batt_tot;
	out->r_learned_ohm = tel.r_learned_ohm;
	out->r_selected_ohm = tel.r_selected_ohm;
	out->r_uncertainty_proxy_ohm = tel.r_uncertainty_proxy_ohm;
	out->r_sq = tel.r_sq;
	out->time_since_fit_s = tel.time_since_fit_s;
	out->est_valid = tel.est_valid;
	out->esr_override = tel.esr_override;
	out->v_valid = tel.v_valid;
	out->i_valid = tel.i_valid;
	out->meas_valid = tel.meas_valid;
	out->ocv_valid = tel.ocv_valid;
	out->compensated = tel.compensated;
	out->status_flags = tel.status_flags;
	out->esr_updates = tel.esr_updates;
	out->raw_level = raw_level;
	out->can_active_peers = tel.can_active_peers;
	memcpy(out->can_peer_ids, tel.can_peer_ids, sizeof(out->can_peer_ids));
	out->mode = tel.mode;
	out->coulomb_initialized = tel.coulomb_initialized;
	out->coulomb_soc = tel.coulomb_soc;
	out->coulomb_ah_left = tel.coulomb_ah_left;
	out->coulomb_ah_usable = tel.coulomb_ah_usable;
	out->coulomb_level = tel.coulomb_level;
	out->coulomb_wh_left = tel.coulomb_wh_left;
#if BATT_OCV_LEARN_ENABLE
	out->ocv_enabled = tel.ocv_enabled;
	out->ocv_active = tel.ocv_active;
	out->ocv_pack_mismatch = tel.ocv_pack_mismatch;
	out->ocv_collecting = tel.ocv_collecting;
	out->ocv_rest_qualified = tel.ocv_rest_qualified;
	out->ocv_unsaved = ocv_unsaved;
	out->ocv_coverage = tel.ocv_coverage;
	out->ocv_alpha = tel.ocv_alpha;
	out->ocv_q_total_ah = tel.ocv_q_total_ah;
	out->ocv_q_usable_config_ah = tel.ocv_q_usable_config_ah;
	out->ocv_updates = tel.ocv_updates;
	out->ocv_aborts = tel.ocv_aborts;
#endif

	if (tel.mode == MC_BATT_SOC_MODE_COULOMB) {
		out->level = tel.coulomb_level;
		out->wh_left = tel.coulomb_wh_left;
	} else if (tel.mode == MC_BATT_SOC_MODE_VOLTAGE) {
		if (tel.v_valid) {
			out->level = raw_level;
			out->wh_left = raw_wh_left;
		} else {
			out->level = esr_level;
			out->wh_left = esr_wh_left;
		}
	} else {
		out->level = esr_level;
		out->wh_left = esr_wh_left;
	}
}

void mc_interface_batt_esr_reset(void) {
	chMtxLock(&m_batt_ctrl_mtx);
	batt_esr_ctrl_t next = m_batt_ctrl;
	next.sync.reset_gen++;
	batt_ctrl_publish_locked(&next);
	chMtxUnlock(&m_batt_ctrl_mtx);
}

float mc_interface_batt_esr_set_override(bool enable, float r_ohm) {
	chMtxLock(&m_batt_ctrl_mtx);
	if (enable && isfinite(r_ohm) && r_ohm >= 0.0f) {
		r_ohm = (r_ohm == 0.0f) ? 0.0f : r_ohm;
	} else {
		r_ohm = 0.0f;
	}
	batt_esr_ctrl_t next = m_batt_ctrl;
	next.sync.override_enabled = enable;
	next.sync.r_override_ohm = r_ohm;
	next.sync.override_gen++;
	batt_ctrl_publish_locked(&next);
	chMtxUnlock(&m_batt_ctrl_mtx);
	return r_ohm;
}

bool mc_interface_batt_conf_is_owner(void) {
	return motor_now() == &m_motor_1;
}

void mc_interface_batt_soc_set_mode(mc_batt_soc_mode_t mode) {
	switch (mode) {
	case MC_BATT_SOC_MODE_VOLTAGE:
	case MC_BATT_SOC_MODE_ESR:
	case MC_BATT_SOC_MODE_COULOMB:
		break;
	default:
		return;
	}
	chMtxLock(&m_batt_ctrl_mtx);
	batt_esr_ctrl_t next = m_batt_ctrl;
	next.soc_mode = mode;
	next.meta_gen++;
	utils_sys_lock_cnt();
	m_batt_ctrl = next;
	m_batt_tel.mode = mode;
	utils_sys_unlock_cnt();
	chMtxUnlock(&m_batt_ctrl_mtx);
}

mc_batt_soc_mode_t mc_interface_batt_soc_get_mode(void) {
	utils_sys_lock_cnt();
	mc_batt_soc_mode_t mode = m_batt_ctrl.soc_mode;
	utils_sys_unlock_cnt();
	return mode;
}

void mc_interface_batt_soc_reset(void) {
	chMtxLock(&m_batt_ctrl_mtx);
	batt_esr_ctrl_t next = m_batt_ctrl;
	next.soc_reset_gen++;
	next.meta_gen++;
	next.soc_set_val = -1.0f;
	utils_sys_lock_cnt();
	m_batt_ctrl = next;
	m_batt_tel.coulomb_initialized = false;
	m_batt_tel.coulomb_soc = 0.0f;
	m_batt_tel.coulomb_ah_left = 0.0f;
#if BATT_OCV_LEARN_ENABLE
	if (m_batt_tel.ocv_active && m_batt_tel.ocv_levels_valid) {
		m_batt_tel.coulomb_level = m_batt_tel.ocv_slower_level;
		m_batt_tel.coulomb_wh_left = m_batt_tel.ocv_slower_wh_left;
	} else {
		m_batt_tel.coulomb_level = batt_soc_voltage_level(m_batt_tel.batt_type,
				m_batt_tel.cells, m_batt_tel.batt_ah,
				m_batt_tel.v_ocv_est, &m_batt_tel.coulomb_wh_left);
	}
#else
	m_batt_tel.coulomb_level = batt_soc_voltage_level(m_batt_tel.batt_type,
			m_batt_tel.cells, m_batt_tel.batt_ah,
			m_batt_tel.v_ocv_est, &m_batt_tel.coulomb_wh_left);
#endif
	utils_sys_unlock_cnt();
	chMtxUnlock(&m_batt_ctrl_mtx);
}

#if BATT_OCV_LEARN_ENABLE
void mc_interface_batt_ocv_set_enabled(bool enable) {
	chMtxLock(&m_batt_ctrl_mtx);
	batt_esr_ctrl_t next = m_batt_ctrl;
	const bool changed = (next.ocv_enabled != enable);
	if (changed || (!enable && m_batt_ocv_boot_io_err)) {
		next.ocv_epoch++;
	}
	next.ocv_enabled = enable;
	next.meta_gen++;
	utils_sys_lock_cnt();
	m_batt_ctrl = next;
	m_batt_tel.ocv_enabled = enable;
	if (!enable) {
		batt_tel_clear_ocv_locked(false);
	}
	if (changed || (!enable && m_batt_ocv_boot_io_err)) {
		if (enable && !m_batt_ocv_pub.initialized) {
			batt_ocv_learn_init(&m_batt_ocv_pub, next.batt_type, next.cells, next.batt_ah);
		}
		m_batt_ocv_pending_erase = !m_batt_ocv_pub.initialized;
		m_batt_ocv_unsaved = true;
		m_batt_ocv_pub_seq++;
	}
	utils_sys_unlock_cnt();
	chMtxUnlock(&m_batt_ctrl_mtx);
}

bool mc_interface_batt_ocv_get_enabled(void) {
	utils_sys_lock_cnt();
	bool en = m_batt_ctrl.ocv_enabled;
	utils_sys_unlock_cnt();
	return en;
}

void mc_interface_batt_ocv_reset(void) {
	chMtxLock(&m_batt_ctrl_mtx);
	batt_esr_ctrl_t next = m_batt_ctrl;
	next.ocv_reset_gen++;
	next.meta_gen++;
	utils_sys_lock_cnt();
	m_batt_ctrl = next;
	batt_tel_clear_ocv_locked(true);
	memset(&m_batt_ocv_pub, 0, sizeof(m_batt_ocv_pub));
	if (next.ocv_enabled) {
		batt_ocv_learn_init(&m_batt_ocv_pub, next.batt_type, next.cells, next.batt_ah);
	}
	m_batt_ocv_pending_erase = !m_batt_ocv_pub.initialized;
	m_batt_ocv_unsaved = true;
	m_batt_ocv_pub_seq++;
	utils_sys_unlock_cnt();
	chMtxUnlock(&m_batt_ctrl_mtx);
}

bool mc_interface_batt_ocv_get_curve_snapshot(batt_ocv_curve_t *out) {
	if (!out) {
		return false;
	}
	utils_sys_lock_cnt();
	*out = m_batt_ocv_curve;
	utils_sys_unlock_cnt();
	return out->valid;
}

#define BATT_OCV_EE_AUTO_SAVE_COOLDOWN_S	300.0f

static mc_batt_ocv_save_res_t batt_ocv_save_impl(bool auto_mode) {
	if (auto_mode) {
		if (!main_init_done()) {
			return MC_BATT_OCV_SAVE_OK;
		}
		utils_sys_lock_cnt();
		const systime_t last_save = m_batt_ocv_last_save_time;
		const bool any_pending = m_batt_ocv_unsaved || m_batt_ocv_pending_erase;
		utils_sys_unlock_cnt();
		if (!any_pending || UTILS_AGE_S(last_save) < BATT_OCV_EE_AUTO_SAVE_COOLDOWN_S) {
			return MC_BATT_OCV_SAVE_OK;
		}
	}

	chMtxLock(&m_batt_ctrl_mtx);
	static batt_ocv_learn_state_t s_ocv_save_st;
	utils_sys_lock_cnt();
	const bool idle = mc_interface_is_motor_idle_for_flash();
	const float i_tot = m_batt_tel.i_batt_tot;
	const bool collecting = m_batt_tel.ocv_collecting;
	s_ocv_save_st = m_batt_ocv_pub;
	const bool snap_en = m_batt_ctrl.ocv_enabled;
	const uint32_t snap_seq = m_batt_ocv_pub_seq;
	const uint32_t snap_meta = m_batt_ctrl.meta_gen;
	const bool snap_erase = m_batt_ocv_pending_erase;
	const bool snap_unsaved = m_batt_ocv_unsaved;
	const systime_t last_save = m_batt_ocv_last_save_time;
	utils_sys_unlock_cnt();

	if (!snap_unsaved && !snap_erase) {
		chMtxUnlock(&m_batt_ctrl_mtx);
		return MC_BATT_OCV_SAVE_OK;
	}
	if (!idle || (auto_mode && (!isfinite(i_tot) ||
			fabsf(i_tot) >= BATT_OCV_COLLECT_REST_CURRENT_A || collecting ||
			UTILS_AGE_S(last_save) < BATT_OCV_EE_AUTO_SAVE_COOLDOWN_S))) {
		chMtxUnlock(&m_batt_ctrl_mtx);
		return MC_BATT_OCV_SAVE_MOTOR_ACTIVE;
	}
	if (auto_mode && !snap_erase && !batt_ocv_ee_significant_delta(
			&m_batt_ocv_saved_st, m_batt_ocv_saved_enabled, &s_ocv_save_st, snap_en)) {
		chMtxUnlock(&m_batt_ctrl_mtx);
		return MC_BATT_OCV_SAVE_OK;
	}

	const bool do_erase = snap_erase || !s_ocv_save_st.initialized;
	bool ok = false;
	if (do_erase) {
		ok = batt_ocv_ee_ab_erase(batt_ocv_ee_read_cb, batt_ocv_ee_commit_cb, (void *)1);
	} else {
		ok = batt_ocv_ee_ab_save(&s_ocv_save_st, snap_en,
				batt_ocv_ee_read_cb, batt_ocv_ee_commit_cb, (void *)1);
	}

	if (ok) {
		if (do_erase) {
			memset(&m_batt_ocv_saved_st, 0, sizeof(m_batt_ocv_saved_st));
			m_batt_ocv_saved_enabled = false;
		} else {
			m_batt_ocv_saved_st = s_ocv_save_st;
			m_batt_ocv_saved_enabled = snap_en;
		}
		utils_sys_lock_cnt();
		m_batt_ocv_last_save_time = chVTGetSystemTimeX();
		if (m_batt_ocv_pub_seq == snap_seq && m_batt_ctrl.meta_gen == snap_meta) {
			m_batt_ocv_unsaved = false;
			m_batt_ocv_pending_erase = false;
			m_batt_ocv_boot_io_err = false;
		}
		utils_sys_unlock_cnt();
	} else {
		if (!mc_interface_is_motor_idle_for_flash()) {
			chMtxUnlock(&m_batt_ctrl_mtx);
			return MC_BATT_OCV_SAVE_MOTOR_ACTIVE;
		}
		if (auto_mode) {
			utils_sys_lock_cnt();
			m_batt_ocv_last_save_time = chVTGetSystemTimeX();
			utils_sys_unlock_cnt();
		}
	}

	chMtxUnlock(&m_batt_ctrl_mtx);
	return ok ? MC_BATT_OCV_SAVE_OK : MC_BATT_OCV_SAVE_FAILED;
}

mc_batt_ocv_save_res_t mc_interface_batt_ocv_save(void) {
	return batt_ocv_save_impl(false);
}

void mc_interface_batt_ocv_poll_persist(void) {
	(void)batt_ocv_save_impl(true);
}
#endif

bool mc_interface_batt_soc_set_soc(float soc) {
	if (!isfinite(soc)) {
		return false;
	}
	utils_truncate_number(&soc, 0.0f, 1.0f);
	if (soc == 0.0f) {
		soc = 0.0f;
	}
	bool applied = false;
	chMtxLock(&m_batt_ctrl_mtx);
	const BATTERY_TYPE type = m_batt_ctrl.batt_type;
	const int cells = m_batt_ctrl.cells;
	const float usable = batt_soc_usable_ah(type, m_batt_ctrl.batt_ah);
	utils_sys_lock_cnt();
	if (cells > 0 && usable > 0.0f &&
			batt_soc_chemistry_policy(type) != BATT_SOC_POLICY_VOLTAGE_ONLY) {
		batt_esr_ctrl_t next = m_batt_ctrl;
		next.soc_set_val = soc;
		next.soc_set_gen++;
		m_batt_ctrl = next;
		applied = true;
	}
	utils_sys_unlock_cnt();
	chMtxUnlock(&m_batt_ctrl_mtx);
	return applied;
}

/**
 * Get the speed based on wheel diameter, gearing and motor pole settings.
 *
 * @return
 * Speed, in m/s
 */
float mc_interface_get_speed(void) {
	if (m_wheel_speed_override) {
		return m_wheel_speed_override_value;
	} else {
#ifdef HW_HAS_WHEEL_SPEED_SENSOR
		return hw_get_speed();
#else
		const volatile mc_configuration *conf = mc_interface_get_configuration();
		const float rpm = mc_interface_get_rpm() / (conf->si_motor_poles / 2.0);
		return (rpm / 60.0) * conf->si_wheel_diameter * M_PI / conf->si_gear_ratio;
#endif
	}
}

/**
 * Get the distance traveled based on wheel diameter, gearing and motor pole settings.
 *
 * @return
 * Distance traveled since boot, in meters
 */
float mc_interface_get_distance(void) {
	const volatile mc_configuration *conf = mc_interface_get_configuration();
	const float tacho_scale = (conf->si_wheel_diameter * M_PI) / (3.0 * conf->si_motor_poles * conf->si_gear_ratio);
	return mc_interface_get_tachometer_value(false) * tacho_scale;
}

/**
 * Get the absolute distance traveled based on wheel diameter, gearing and motor pole settings.
 *
 * @return
 * Absolute distance traveled since boot, in meters
 */
float mc_interface_get_distance_abs(void) {
#ifdef HW_HAS_WHEEL_SPEED_SENSOR
	return hw_get_distance_abs();
#else
	const volatile mc_configuration *conf = mc_interface_get_configuration();
	const float tacho_scale = (conf->si_wheel_diameter * M_PI) / (3.0 * conf->si_motor_poles * conf->si_gear_ratio);
	return mc_interface_get_tachometer_abs_value(false) * tacho_scale;
#endif
}

void mc_interface_override_wheel_speed(bool ovr, float speed) {
	m_wheel_speed_override = ovr;
	m_wheel_speed_override_value = speed;
}

setup_values mc_interface_get_setup_values(void) {
	setup_values val = {0, 0, 0, 0, 0, 0, 0};
	val.num_vescs = 1;

	val.ah_tot += mc_interface_get_amp_hours(false);
	val.ah_charge_tot += mc_interface_get_amp_hours_charged(false);
	val.wh_tot += mc_interface_get_watt_hours(false);
	val.wh_charge_tot += mc_interface_get_watt_hours_charged(false);
	val.current_tot += mc_interface_get_tot_current_filtered();
	val.current_in_tot += mc_interface_get_tot_current_in_filtered();

	for (int i = 0;i < CAN_STATUS_MSGS_TO_STORE;i++) {
		can_status_msg *msg = comm_can_get_status_msg_index(i);
		if (msg->id >= 0 && UTILS_AGE_S(msg->rx_time) < 0.1) {
			val.current_tot += msg->current;
			val.num_vescs++;
		}

		can_status_msg_2 *msg2 = comm_can_get_status_msg_2_index(i);
		if (msg2->id >= 0 && UTILS_AGE_S(msg2->rx_time) < 0.1) {
			val.ah_tot += msg2->amp_hours;
			val.ah_charge_tot += msg2->amp_hours_charged;
		}

		can_status_msg_3 *msg3 = comm_can_get_status_msg_3_index(i);
		if (msg3->id >= 0 && UTILS_AGE_S(msg3->rx_time) < 0.1) {
			val.wh_tot += msg3->watt_hours;
			val.wh_charge_tot += msg3->watt_hours_charged;
		}

		can_status_msg_4 msg4_snap;
		if (comm_can_get_status_msg_4_snapshot_index(i, &msg4_snap) &&
				UTILS_AGE_S(msg4_snap.rx_time) < 1.0) {
			val.current_in_tot += msg4_snap.current_in;
		}
	}

	return val;
}

volatile gnss_data *mc_interface_gnss(void) {
	return &m_gnss;
}

/**
 * Set odometer value in meters.
 *
 * @param new_odometer_meters
 * new odometer value in meters
 */
void mc_interface_set_odometer(uint64_t new_odometer_meters) {
	g_backup.odometer = new_odometer_meters;
}

/**
 * Return current odometer value in meters.
 *
 * @return
 * Odometer value in meters, including current trip
 */
uint64_t mc_interface_get_odometer(void) {
	return g_backup.odometer;
}

/**
 * Ignore motor control commands for this amount of time.
 */
void mc_interface_ignore_input(int time_ms) {
	volatile motor_if_state_t *motor = motor_now();
	motor->m_ignore_iterations = time_ms;
}

/**
 * Ignore motor control commands for this amount of time on both motors.
 */
void mc_interface_ignore_input_both(int time_ms) {
	m_motor_1.m_ignore_iterations = time_ms;

#ifdef HW_HAS_DUAL_MOTORS
	m_motor_2.m_ignore_iterations = time_ms;
#endif
}

void mc_interface_release_motor_override_both(void) {
#ifdef HW_HAS_DUAL_MOTORS
	int motor_last = mc_interface_get_motor_thread();
	mc_interface_select_motor_thread(1);
	mc_interface_release_motor_override();
	mc_interface_select_motor_thread(2);
	mc_interface_release_motor_override();
	mc_interface_select_motor_thread(motor_last);
#else
	mc_interface_release_motor_override();
#endif
}

bool mc_interface_wait_for_motor_release_both(float timeout) {
	int motor_last = mc_interface_get_motor_thread();

	mc_interface_select_motor_thread(1);
	if (!mc_interface_wait_for_motor_release(timeout)) {
		mc_interface_select_motor_thread(motor_last);
		return false;
	}

	mc_interface_select_motor_thread(2);
	if (!mc_interface_wait_for_motor_release(timeout)) {
		mc_interface_select_motor_thread(motor_last);
		return false;
	}

	mc_interface_select_motor_thread(motor_last);

	return true;
}

void mc_interface_set_current_off_delay(float delay_sec) {
	if (mc_interface_try_input()) {
		return;
	}

	UTILS_NAN_ZERO(delay_sec);
	if (delay_sec > 5.0) {
		delay_sec = 5.0;
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:

		break;

	case MOTOR_TYPE_FOC:
		mcpwm_foc_set_current_off_delay(delay_sec);
		break;

	default:
		break;
	}
}

void mc_interface_override_temp_motor(float temp) {
	motor_now()->m_temp_override = temp;
}

// MC implementation functions

/**
 * A helper function that should be called before sending commands to control
 * the motor. If the state is detecting, the detection will be stopped.
 *
 * @return
 * The amount if milliseconds left until user commands are allowed again.
 *
 */
int mc_interface_try_input(void) {
	// TODO: Remove this later
	if (mc_interface_get_state() == MC_STATE_DETECTING) {
		mcpwm_stop_pwm();
		motor_now()->m_ignore_iterations = MCPWM_DETECT_STOP_TIME;
	}

	int retval = motor_now()->m_ignore_iterations;

	if (!motor_now()->m_ignore_iterations && motor_now()->m_lock_enabled) {
		if (!motor_now()->m_lock_override_once) {
			retval = 1;
		} else {
			motor_now()->m_lock_override_once = false;
		}
	}

	switch (motor_now()->m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		if (!mcpwm_init_done()) {
			retval = 1;
		}
		break;

	case MOTOR_TYPE_FOC:
		if (!mcpwm_foc_init_done()) {
			retval = 1;
		}
		break;

	default:
		break;
	}

	return retval;
}

void mc_interface_set_fault_info(const char *str, int argn, float arg0, float arg1) {
	m_fault_data.info_str = str;
	m_fault_data.info_argn = argn;
	m_fault_data.info_args[0] = arg0;
	m_fault_data.info_args[1] = arg1;
}

void mc_interface_fault_stop(mc_fault_code fault, bool is_second_motor, bool is_isr) {
	m_fault_data.fault_code = fault;
	m_fault_data.is_second_motor = is_second_motor;

	if (is_isr) {
		chSysLockFromISR();
		chEvtSignalI(fault_stop_tp, (eventmask_t) 1);
		chSysUnlockFromISR();
	} else {
		chEvtSignal(fault_stop_tp, (eventmask_t) 1);
	}
}

#pragma GCC pop_options

void mc_interface_mc_timer_isr(bool is_second_motor, float dt) {
	FOC_PROFILE_LINE_FINE()
	ledpwm_update_pwm();
	FOC_PROFILE_LINE_FINE()

#ifdef HW_HAS_DUAL_MOTORS
	motor_if_state_t *motor = is_second_motor ? (motor_if_state_t*)&m_motor_2 : (motor_if_state_t*)&m_motor_1;
#else
	motor_if_state_t *motor = (motor_if_state_t*)&m_motor_1;
	(void)is_second_motor;
#endif

	mc_configuration *conf_now = (mc_configuration*)&motor->m_conf;
	const float input_voltage = GET_INPUT_VOLTAGE();
	// Keep motor-control voltage limits isolated from non-finite ADC readings, and latch
	// estimator voltage validity separately so transient faults never leak into current limits.
	if (isfinite(input_voltage) && input_voltage > 0.0f) {
		if (!isfinite(motor->m_input_voltage_filtered)) {
			motor->m_input_voltage_filtered = input_voltage;
		} else {
			UTILS_LP_FAST(motor->m_input_voltage_filtered, input_voltage, 0.02);
		}
	} else {
		motor->m_batt_isr_bad |= BATT_MEAS_V_INVALID;
	}

	FOC_PROFILE_LINE_FINE()

	// Check for faults that should stop the motor

	static float wrong_voltage_integrator = 0.0;
	float voltage_diff_now = 0.0;

	if (input_voltage < conf_now->l_min_vin) {
		voltage_diff_now = conf_now->l_min_vin - input_voltage;
	} else if (input_voltage > conf_now->l_max_vin) {
		voltage_diff_now = input_voltage - conf_now->l_max_vin;
	}

	if (voltage_diff_now > 1.0e-3) {
		wrong_voltage_integrator += voltage_diff_now;

		const float max_voltage = (conf_now->l_max_vin * 0.05);
		if (wrong_voltage_integrator > max_voltage) {
			mc_interface_fault_stop(input_voltage < conf_now->l_min_vin ?
					FAULT_CODE_UNDER_VOLTAGE : FAULT_CODE_OVER_VOLTAGE, is_second_motor, true);

			// Windup protection
			wrong_voltage_integrator = max_voltage * 2.0;
		}
	} else {
		if (wrong_voltage_integrator > 1.0) {
			wrong_voltage_integrator -= 1.0;
		} else {
			wrong_voltage_integrator = 0.0;
		}
	}

	FOC_PROFILE_LINE_FINE()

	// Fetch these values in a config-specific way to avoid some overhead of the general
	// functions. That will make this interrupt run a bit faster.
	mc_state state;
	float current;
	float current_filtered;
	float current_in_filtered;
	float abs_current;
	float abs_current_filtered;
	float current_in_esr;
	if (conf_now->motor_type == MOTOR_TYPE_FOC) {
		state = mcpwm_foc_get_state_motor(is_second_motor);
		current = mcpwm_foc_get_tot_current_motor(is_second_motor);
		current_filtered = mcpwm_foc_get_tot_current_filtered_motor(is_second_motor);
		current_in_filtered = mcpwm_foc_get_tot_current_in_filtered_motor(is_second_motor);
		abs_current = mcpwm_foc_get_abs_motor_current_motor(is_second_motor);
		abs_current_filtered = mcpwm_foc_get_abs_motor_current_filtered_motor(is_second_motor);
		current_in_esr = mcpwm_foc_get_tot_current_in_motor(is_second_motor);
	} else {
		state = mcpwm_get_state();
		current = mcpwm_get_tot_current();
		current_filtered = mcpwm_get_tot_current_filtered();
		current_in_filtered = mcpwm_get_tot_current_in_filtered();
		abs_current = mcpwm_get_tot_current();
		abs_current_filtered = current_filtered;
		current_in_esr = mcpwm_get_tot_current_in();
	}

	FOC_PROFILE_LINE_FINE()

	// Additional input current filter for the mapped current limit
	UTILS_LP_FAST(motor->m_i_in_filter, current_in_filtered, motor->m_conf.l_in_current_map_filter);
	// Match input voltage LPF dynamics at PWM ISR rate; latch invalidity explicitly without
	// leaving NAN in filtered state or allowing transient ISR drops to escape 1 ms sampling.
	if (isfinite(current_in_esr)) {
		if (motor->m_batt_i_needs_seed || !isfinite(motor->m_input_current_filtered)) {
			motor->m_input_current_filtered = current_in_esr;
			motor->m_batt_i_needs_seed = false;
		} else {
			UTILS_LP_FAST(motor->m_input_current_filtered, current_in_esr, 0.02f);
		}
	} else {
		motor->m_batt_i_needs_seed = true;
		motor->m_batt_isr_bad |= BATT_MEAS_I_INVALID;
	}

	if (state == MC_STATE_RUNNING) {
		motor->m_cycles_running++;
	} else {
		motor->m_cycles_running = 0;
	}

	if (pwn_done_func) {
		pwn_done_func();
	}

	motor->m_motor_current_sum += current_filtered;
	motor->m_input_current_sum += current_in_filtered;
	motor->m_motor_current_iterations++;
	motor->m_input_current_iterations++;

	motor->m_motor_id_sum += mcpwm_foc_get_id();
	motor->m_motor_iq_sum += mcpwm_foc_get_iq();
	motor->m_motor_id_iterations++;
	motor->m_motor_iq_iterations++;

	motor->m_motor_vd_sum += mcpwm_foc_get_vd();
	motor->m_motor_vq_sum += mcpwm_foc_get_vq();
	motor->m_motor_vd_iterations++;
	motor->m_motor_vq_iterations++;

	// Current fault code
	if (conf_now->l_slow_abs_current) {
		if (fabsf(abs_current_filtered) > conf_now->l_abs_current_max) {
			mc_interface_fault_stop(FAULT_CODE_ABS_OVER_CURRENT, is_second_motor, true);
		}
	} else {
		if (fabsf(abs_current) > conf_now->l_abs_current_max) {
			mc_interface_fault_stop(FAULT_CODE_ABS_OVER_CURRENT, is_second_motor, true);
		}
	}

	FOC_PROFILE_LINE_FINE()

	// DRV fault code
#ifdef HW_HAS_DUAL_PARALLEL
	if (IS_DRV_FAULT() || IS_DRV_FAULT_2()) {
		is_second_motor = IS_DRV_FAULT_2();
#else
	if (is_second_motor ? IS_DRV_FAULT_2() : IS_DRV_FAULT()) {
#endif
		mc_interface_fault_stop(FAULT_CODE_DRV, is_second_motor, true);
	}

#ifdef HW_USE_BRK
	// BRK fault code
	if (TIM_GetFlagStatus(TIM1, TIM_FLAG_Break) != RESET) {
		mc_interface_fault_stop(FAULT_CODE_BRK, is_second_motor, true);
		// latch the BRK/FAULT pin to low until next MCU reset
		palSetPadMode(BRK_GPIO, BRK_PIN, PAL_MODE_OUTPUT_PUSHPULL);
		palClearPad(BRK_GPIO, BRK_PIN);
	}
#endif

#ifdef HW_HAS_GATE_DRIVER_SUPPLY_MONITOR
	if(motor->m_gate_driver_voltage > HW_GATE_DRIVER_SUPPLY_MAX_VOLTAGE) {
		mc_interface_fault_stop(FAULT_CODE_GATE_DRIVER_OVER_VOLTAGE, is_second_motor, true);
	}

	if(motor->m_gate_driver_voltage < HW_GATE_DRIVER_SUPPLY_MIN_VOLTAGE) {
		mc_interface_fault_stop(FAULT_CODE_GATE_DRIVER_UNDER_VOLTAGE, is_second_motor, true);
	}
#endif

#ifdef HW_HAS_LV_OUTPUT_PROTECTION
	if(IS_LV_OUTPUT_FAULT()) {
		mc_interface_fault_stop(FAULT_CODE_LV_OUTPUT_FAULT, is_second_motor, true);
	}
#endif

	// Watt and ah counters
	if (fabsf(current_filtered) > 1.0) {
		if (current_in_filtered > 0.0) {
			motor->m_amp_seconds += current_in_filtered * dt;
			motor->m_watt_seconds += current_in_filtered * dt * input_voltage;
		} else {
			motor->m_amp_seconds_charged -= current_in_filtered * dt;
			motor->m_watt_seconds_charged -= current_in_filtered * dt * input_voltage;
		}
	}

	const float batt_as_step = current_in_filtered * dt;
#ifdef HW_HAS_INPUT_CURRENT_SENSOR
	const bool batt_as_active = fabsf(current_in_filtered) > 0.05f;
#else
	const bool batt_as_active = (state == MC_STATE_RUNNING) || (fabsf(current_filtered) > 1.0f);
#endif
	if (batt_as_active && isfinite(batt_as_step)) {
		motor->m_batt_amp_seconds_delta += batt_as_step;
	}

	bool sample = false;
	debug_sampling_mode sample_mode =
			m_sample_is_second_motor == is_second_motor ?
					m_sample_mode : DEBUG_SAMPLING_OFF;

	FOC_PROFILE_LINE_FINE()

	switch (sample_mode) {
	case DEBUG_SAMPLING_NOW:
		if (m_sample_now == m_sample_len) {
			m_sample_mode = DEBUG_SAMPLING_OFF;
			m_sample_mode_last = DEBUG_SAMPLING_NOW;
			chSysLockFromISR();
			chEvtSignalI(sample_send_tp, (eventmask_t) 1);
			chSysUnlockFromISR();
		} else {
			sample = true;
		}
		break;

	case DEBUG_SAMPLING_START:
		if (state == MC_STATE_RUNNING || m_sample_now > 0) {
			sample = true;
		}

		if (m_sample_now == m_sample_len) {
			m_sample_mode_last = m_sample_mode;
			m_sample_mode = DEBUG_SAMPLING_OFF;
			chSysLockFromISR();
			chEvtSignalI(sample_send_tp, (eventmask_t) 1);
			chSysUnlockFromISR();
		}
		break;

	case DEBUG_SAMPLING_TRIGGER_START:
	case DEBUG_SAMPLING_TRIGGER_START_NOSEND: {
		sample = true;

		int sample_last = -1;
		if (m_sample_trigger >= 0) {
			sample_last = m_sample_trigger - m_sample_len;
			if (sample_last < 0) {
				sample_last += ADC_SAMPLE_MAX_LEN;
			}
		}

		if (m_sample_now == sample_last) {
			m_sample_mode_last = m_sample_mode;
			sample = false;

			if (m_sample_mode == DEBUG_SAMPLING_TRIGGER_START) {
				chSysLockFromISR();
				chEvtSignalI(sample_send_tp, (eventmask_t) 1);
				chSysUnlockFromISR();
			}

			m_sample_mode = DEBUG_SAMPLING_OFF;
		}

		if (state == MC_STATE_RUNNING && m_sample_trigger < 0) {
			m_sample_trigger = m_sample_now;
		}
	} break;

	case DEBUG_SAMPLING_TRIGGER_FAULT:
	case DEBUG_SAMPLING_TRIGGER_FAULT_NOSEND: {
		sample = true;

		int sample_last = -1;
		if (m_sample_trigger >= 0) {
			sample_last = m_sample_trigger - m_sample_len;
			if (sample_last < 0) {
				sample_last += ADC_SAMPLE_MAX_LEN;
			}
		}

		if (m_sample_now == sample_last) {
			m_sample_mode_last = m_sample_mode;
			sample = false;

			if (m_sample_mode == DEBUG_SAMPLING_TRIGGER_FAULT) {
				chSysLockFromISR();
				chEvtSignalI(sample_send_tp, (eventmask_t) 1);
				chSysUnlockFromISR();
			}

			m_sample_mode = DEBUG_SAMPLING_OFF;
		}

		if (motor->m_fault_now != FAULT_CODE_NONE && m_sample_trigger < 0) {
			m_sample_trigger = m_sample_now;
		}
	} break;

	default:
		break;
	}

	if (sample) {
		static int a = 0;
		a++;

		if (a >= m_sample_int) {
			a = 0;

			if (m_sample_now >= ADC_SAMPLE_MAX_LEN) {
				m_sample_now = 0;
			}

			int16_t zero;
			if (conf_now->motor_type == MOTOR_TYPE_FOC) {
				if (is_second_motor) {
					zero = (ADC_V_L4 + ADC_V_L5 + ADC_V_L6) / 3;
				} else {
					zero = (ADC_V_L1 + ADC_V_L2 + ADC_V_L3) / 3;
				}
				m_phase_samples[m_sample_now] = (uint8_t)(mcpwm_foc_get_phase() / 360.0 * 250.0);
//				m_phase_samples[m_sample_now] = (uint8_t)(mcpwm_foc_get_phase_observer() / 360.0 * 250.0);
//				float ang = utils_angle_difference(mcpwm_foc_get_phase_observer(), mcpwm_foc_get_phase_encoder()) + 180.0;
//				m_phase_samples[m_sample_now] = (uint8_t)(ang / 360.0 * 250.0);
			} else {
				zero = mcpwm_vzero;
				m_phase_samples[m_sample_now] = 0;
			}

			if (state == MC_STATE_DETECTING) {
				m_curr0_samples[m_sample_now] = (int16_t)(mcpwm_detect_currents[mcpwm_get_comm_step() - 1] * (8.0 / FAC_CURRENT));
				m_curr1_samples[m_sample_now] = (int16_t)(mcpwm_detect_currents_diff[mcpwm_get_comm_step() - 1] * (8.0 / FAC_CURRENT));
				m_curr2_samples[m_sample_now] = 0;

				m_ph1_samples[m_sample_now] = (int16_t)mcpwm_detect_voltages[0];
				m_ph2_samples[m_sample_now] = (int16_t)mcpwm_detect_voltages[1];
				m_ph3_samples[m_sample_now] = (int16_t)mcpwm_detect_voltages[2];
			} else {
				if (is_second_motor) {
					if (m_sample_raw) {
						m_curr0_samples[m_sample_now] = ADC_curr_raw[3];
						m_curr1_samples[m_sample_now] = ADC_curr_raw[4];
						m_curr2_samples[m_sample_now] = ADC_curr_raw[5];
					} else {
						m_curr0_samples[m_sample_now] = ADC_curr_norm_value[3] * (8.0 / FAC_CURRENT);
						m_curr1_samples[m_sample_now] = ADC_curr_norm_value[4] * (8.0 / FAC_CURRENT);
						m_curr2_samples[m_sample_now] = ADC_curr_norm_value[5] * (8.0 / FAC_CURRENT);	
					}

					m_ph1_samples[m_sample_now] = ADC_V_L4 - zero;
					m_ph2_samples[m_sample_now] = ADC_V_L5 - zero;
					m_ph3_samples[m_sample_now] = ADC_V_L6 - zero;
				} else {
					if (m_sample_raw) {
						m_curr0_samples[m_sample_now] = ADC_curr_raw[0];
						m_curr1_samples[m_sample_now] = ADC_curr_raw[1];
						m_curr2_samples[m_sample_now] = ADC_curr_raw[2];
					} else {
						m_curr0_samples[m_sample_now] = ADC_curr_norm_value[0] * (8.0 / FAC_CURRENT);
						m_curr1_samples[m_sample_now] = ADC_curr_norm_value[1] * (8.0 / FAC_CURRENT);
						m_curr2_samples[m_sample_now] = ADC_curr_norm_value[2] * (8.0 / FAC_CURRENT);
					}					

					m_ph1_samples[m_sample_now] = ADC_V_L1 - zero;
					m_ph2_samples[m_sample_now] = ADC_V_L2 - zero;
					m_ph3_samples[m_sample_now] = ADC_V_L3 - zero;
				}
			}

			m_vzero_samples[m_sample_now] = zero;
			m_curr_fir_samples[m_sample_now] = (int16_t)(current * (8.0 / FAC_CURRENT));
			m_f_sw_samples[m_sample_now] = (int16_t)(0.1 / dt / m_sample_int);
			m_status_samples[m_sample_now] = mcpwm_get_comm_step() | (mcpwm_read_hall_phase() << 3);

			m_sample_now++;

			m_last_adc_duration_sample = mc_interface_get_last_inj_adc_isr_duration();
		}
	}

	FOC_PROFILE_LINE_FINE()
}

void mc_interface_adc_inj_int_handler(void) {
	switch (m_motor_1.m_conf.motor_type) {
	case MOTOR_TYPE_BLDC:
	case MOTOR_TYPE_DC:
		mcpwm_adc_inj_int_handler();
		break;

	case MOTOR_TYPE_FOC:
		break;

	default:
		break;
	}
}

/**
 * Update the override limits for a configuration based on MOSFET temperature etc.
 *
 * @param conf
 * The configaration to update.
 */
static void update_override_limits(volatile motor_if_state_t *motor, volatile mc_configuration *conf) {
	bool is_motor_1 = motor == &m_motor_1;

	const float v_in = motor->m_input_voltage_filtered;
	float rpm_now = 0.0;
	float rpm_slow = 0.0; // Slow ERPM for fault codes

	if (motor->m_conf.motor_type == MOTOR_TYPE_FOC) {
		// Low latency is important for avoiding oscillations
		rpm_now = DIR_MULT * mcpwm_foc_get_rpm_fast();
		rpm_slow = DIR_MULT * mcpwm_foc_get_rpm();
	} else {
		rpm_now = mc_interface_get_rpm();
		rpm_slow = rpm_now;
	}

	float rpm_abs = fabsf(rpm_now);

	const float duty_now_abs = fabsf(mc_interface_get_duty_cycle_now());

#ifdef HW_HAS_DUAL_PARALLEL
	UTILS_LP_FAST(motor->m_temp_fet, fmaxf(NTC_TEMP(ADC_IND_TEMP_MOS), NTC_TEMP(ADC_IND_TEMP_MOS_M2)), 0.1);
#else
	UTILS_LP_FAST(motor->m_temp_fet, NTC_TEMP(is_motor_1 ? ADC_IND_TEMP_MOS : ADC_IND_TEMP_MOS_M2), 0.1);
#endif

	float temp_motor = 0.0;

	switch(conf->m_motor_temp_sens_type) {
	case TEMP_SENSOR_NTC_10K_25C:
		temp_motor = is_motor_1 ? NTC_TEMP_MOTOR(conf->m_ntc_motor_beta) : NTC_TEMP_MOTOR_2(conf->m_ntc_motor_beta);
		break;

	case TEMP_SENSOR_NTC_100K_25C:
		temp_motor = is_motor_1 ? NTC100K_TEMP_MOTOR(conf->m_ntc_motor_beta) : NTC100K_TEMP_MOTOR_2(conf->m_ntc_motor_beta);
		break;

	case TEMP_SENSOR_PTC_1K_100C:
		temp_motor = is_motor_1 ? PTC_TEMP_MOTOR(1000.0, conf->m_ptc_motor_coeff, 100) : PTC_TEMP_MOTOR_2(1000.0, conf->m_ptc_motor_coeff, 100);
		break;

	case TEMP_SENSOR_KTY83_122: {
		// KTY83_122 datasheet used to approximate resistance at given temperature to cubic polynom
		// https://docs.google.com/spreadsheets/d/1iJA66biczfaXRNClSsrVF9RJuSAKoDG-bnRZFMOcuwU/edit?usp=sharing
		// Thanks to: https://vasilisks.wordpress.com/2017/12/14/getting-temperature-from-ntc-kty83-kty84-on-mcu/#more-645
		// You can change pull up resistor and update NTC_RES_MOTOR for your hardware without changing polynom
		float res = NTC_RES_MOTOR(ADC_Value[is_motor_1 ? ADC_IND_TEMP_MOTOR : ADC_IND_TEMP_MOTOR_2]);
		float pow2 = res * res;
		temp_motor = 0.0000000102114874947423 * pow2 * res - 0.000069967997703501 * pow2 +
				0.243402040973194 * res - 160.145048329356;
	} break;

	case TEMP_SENSOR_KTY84_130: {
		float res = NTC_RES_MOTOR(ADC_Value[is_motor_1 ? ADC_IND_TEMP_MOTOR : ADC_IND_TEMP_MOTOR_2]);
		temp_motor = -7.82531699e-12 * res * res * res * res + 6.34445902e-8 * res * res * res -
				0.00020119157  * res * res + 0.407683016 * res - 161.357536;
	} break;

	case TEMP_SENSOR_NTCX:
		temp_motor = is_motor_1 ? NTCX_TEMP_MOTOR(conf->m_ntcx_ptcx_res, conf->m_ntc_motor_beta, conf->m_ntcx_ptcx_temp_base) :
				NTCX_TEMP_MOTOR_2(conf->m_ntcx_ptcx_res, conf->m_ntc_motor_beta, conf->m_ntcx_ptcx_temp_base);
		break;

	case TEMP_SENSOR_PTCX:
		temp_motor = is_motor_1 ? PTC_TEMP_MOTOR(conf->m_ntcx_ptcx_res, conf->m_ptc_motor_coeff, conf->m_ntcx_ptcx_temp_base) :
				PTC_TEMP_MOTOR_2(conf->m_ntcx_ptcx_res, conf->m_ptc_motor_coeff, conf->m_ntcx_ptcx_temp_base);
		break;

	case TEMP_SENSOR_PT1000: {
		float res = NTC_RES_MOTOR(ADC_Value[is_motor_1 ? ADC_IND_TEMP_MOTOR : ADC_IND_TEMP_MOTOR_2]);
		temp_motor = -(sqrtf(-0.00232 * res + 17.59246) - 3.908) / 0.00116;
	} break;

	case TEMP_SENSOR_DISABLED:
		temp_motor = motor->m_temp_override;
		break;
	}

	// If the reading is messed up (by e.g. reading 0 on the ADC and dividing by 0) we avoid putting an
	// invalid value in the filter, as it will never recover. It is probably safest to keep running the
	// motor even if the temperature reading fails. A config option to reduce power on invalid temperature
	// readings might be useful.
	if (UTILS_IS_NAN(temp_motor) || UTILS_IS_INF(temp_motor) || temp_motor > 600.0 || temp_motor < -200.0) {
		temp_motor = -100.0;
	}

	UTILS_LP_FAST(motor->m_temp_motor, temp_motor, MOTOR_TEMP_LPF);

#ifdef HW_HAS_GATE_DRIVER_SUPPLY_MONITOR
	UTILS_LP_FAST(motor->m_gate_driver_voltage, GET_GATE_DRIVER_SUPPLY_VOLTAGE(), 0.01);
#endif

	const float l_current_min_tmp = conf->l_current_min * conf->l_current_min_scale;
	const float l_current_max_tmp = conf->l_current_max * conf->l_current_max_scale;

	// Temperature MOSFET
	float lo_min_mos = l_current_min_tmp;
	float lo_max_mos = l_current_max_tmp;
	if (motor->m_temp_fet < (conf->l_temp_fet_start + 0.1)) {
		// Keep values
	} else if (motor->m_temp_fet > (conf->l_temp_fet_end - 0.1)) {
		lo_min_mos = 0.0;
		lo_max_mos = 0.0;
		mc_interface_fault_stop(FAULT_CODE_OVER_TEMP_FET, !is_motor_1, false);
	} else {
		float maxc = fabsf(l_current_max_tmp);
		if (fabsf(l_current_min_tmp) > maxc) {
			maxc = fabsf(l_current_min_tmp);
		}

		maxc = utils_map(motor->m_temp_fet, conf->l_temp_fet_start, conf->l_temp_fet_end, maxc, 0.0);

		if (fabsf(l_current_min_tmp) > maxc) {
			lo_min_mos = SIGN(l_current_min_tmp) * maxc;
		}

		if (fabsf(l_current_max_tmp) > maxc) {
			lo_max_mos = SIGN(l_current_max_tmp) * maxc;
		}
	}

	// Temperature MOTOR
	float lo_min_mot = l_current_min_tmp;
	float lo_max_mot = l_current_max_tmp;
	if (motor->m_temp_motor < (conf->l_temp_motor_start + 0.1)) {
		// Keep values
	} else if (motor->m_temp_motor > (conf->l_temp_motor_end - 0.1)) {
		lo_min_mot = 0.0;
		lo_max_mot = 0.0;
		mc_interface_fault_stop(FAULT_CODE_OVER_TEMP_MOTOR, !is_motor_1, false);
	} else {
		float maxc = fabsf(l_current_max_tmp);
		if (fabsf(l_current_min_tmp) > maxc) {
			maxc = fabsf(l_current_min_tmp);
		}

		maxc = utils_map(motor->m_temp_motor, conf->l_temp_motor_start, conf->l_temp_motor_end, maxc, 0.0);

		if (fabsf(l_current_min_tmp) > maxc) {
			lo_min_mot = SIGN(l_current_min_tmp) * maxc;
		}

		if (fabsf(l_current_max_tmp) > maxc) {
			lo_max_mot = SIGN(l_current_max_tmp) * maxc;
		}
	}

	// Decreased temperatures during acceleration
	// in order to still have braking torque available
	const float temp_fet_accel_start = utils_map(conf->l_temp_accel_dec, 0.0, 1.0, conf->l_temp_fet_start, 25.0);
	const float temp_fet_accel_end = utils_map(conf->l_temp_accel_dec, 0.0, 1.0, conf->l_temp_fet_end, 25.0);
	const float temp_motor_accel_start = utils_map(conf->l_temp_accel_dec, 0.0, 1.0, conf->l_temp_motor_start, 25.0);
	const float temp_motor_accel_end = utils_map(conf->l_temp_accel_dec, 0.0, 1.0, conf->l_temp_motor_end, 25.0);

	float lo_fet_temp_accel = 0.0;
	if (motor->m_temp_fet < (temp_fet_accel_start + 0.1)) {
		lo_fet_temp_accel = l_current_max_tmp;
	} else if (motor->m_temp_fet > (temp_fet_accel_end - 0.1)) {
		lo_fet_temp_accel = 0.0;
	} else {
		lo_fet_temp_accel = utils_map(motor->m_temp_fet, temp_fet_accel_start,
				temp_fet_accel_end, l_current_max_tmp, 0.0);
	}

	float lo_motor_temp_accel = 0.0;
	if (motor->m_temp_motor < (temp_motor_accel_start + 0.1)) {
		lo_motor_temp_accel = l_current_max_tmp;
	} else if (motor->m_temp_motor > (temp_motor_accel_end - 0.1)) {
		lo_motor_temp_accel = 0.0;
	} else {
		lo_motor_temp_accel = utils_map(motor->m_temp_motor, temp_motor_accel_start,
				temp_motor_accel_end, l_current_max_tmp, 0.0);
	}

	// RPM max
	float lo_max_rpm = 0.0;
	const float rpm_pos_cut_start = conf->l_max_erpm * conf->l_erpm_start;
	const float rpm_pos_cut_end = conf->l_max_erpm;
	if (rpm_now < (rpm_pos_cut_start + 0.1)) {
		lo_max_rpm = l_current_max_tmp;
	} else if (rpm_now > (rpm_pos_cut_end - 0.1)) {
		lo_max_rpm = 0.0;
	} else {
		lo_max_rpm = utils_map(rpm_now, rpm_pos_cut_start, rpm_pos_cut_end, l_current_max_tmp, 0.0);
	}

	// RPM min
	float lo_min_rpm = 0.0;
	const float rpm_neg_cut_start = conf->l_min_erpm * conf->l_erpm_start;
	const float rpm_neg_cut_end = conf->l_min_erpm;
	if (rpm_now > (rpm_neg_cut_start - 0.1)) {
		lo_min_rpm = l_current_max_tmp;
	} else if (rpm_now < (rpm_neg_cut_end + 0.1)) {
		lo_min_rpm = 0.0;
	} else {
		lo_min_rpm = utils_map(rpm_now, rpm_neg_cut_start, rpm_neg_cut_end, l_current_max_tmp, 0.0);
	}

	// RPM Faults
	if ((conf->l_additional_faults & (1 << 1)) && rpm_slow > conf->l_max_erpm) {
		mc_interface_fault_stop(FAULT_CODE_OVERSPEED, !is_motor_1, false);
	}
	if ((conf->l_additional_faults & (1 << 2)) && rpm_slow < conf->l_min_erpm) {
		mc_interface_fault_stop(FAULT_CODE_UNDERSPEED, !is_motor_1, false);
	}
	if ((conf->l_additional_faults & (1 << 3)) &&
			fabsf(rpm_slow) > fabsf(utils_max_abs(conf->l_min_erpm, conf->l_max_erpm))) {
		mc_interface_fault_stop(FAULT_CODE_ABS_OVERSPEED, !is_motor_1, false);
	}

	// Start Current Decrease
	float lo_max_curr_dec = l_current_max_tmp;
	if (rpm_abs < conf->foc_start_curr_dec_rpm) {
		lo_max_curr_dec = utils_map(rpm_abs, 0, conf->foc_start_curr_dec_rpm,
				conf->foc_start_curr_dec * l_current_max_tmp, l_current_max_tmp);
	}

	// Duty max
	float lo_max_duty = 0.0;
	if (duty_now_abs < (conf->l_duty_start * conf->l_max_duty) || conf->l_duty_start > 0.99) {
		lo_max_duty = l_current_max_tmp;
	} else {
		lo_max_duty = utils_map(duty_now_abs, (conf->l_duty_start * conf->l_max_duty),
				conf->l_max_duty, l_current_max_tmp, conf->cc_min_current * 5.0);
	}

	// Input current limits

	// Battery cutoff
	float lo_in_max_batt = 0.0;
	if (v_in > (conf->l_battery_cut_start - 0.1)) {
		lo_in_max_batt = conf->l_in_current_max;
	} else if (v_in < (conf->l_battery_cut_end + 0.1)) {
		lo_in_max_batt = 0.0;
	} else {
		lo_in_max_batt = utils_map(v_in, conf->l_battery_cut_start,
				conf->l_battery_cut_end, conf->l_in_current_max, 0.0);
	}

	// Regen overvoltage cutoff
	float lo_in_min_batt = 0.0;
	if (v_in < (conf->l_battery_regen_cut_start + 0.1)) {
		lo_in_min_batt = conf->l_in_current_min;
	} else if (v_in > (conf->l_battery_regen_cut_end - 0.1)) {
		lo_in_min_batt = 0.0;
	} else {
		lo_in_min_batt = utils_map(v_in, conf->l_battery_regen_cut_start,
				conf->l_battery_regen_cut_end, conf->l_in_current_min, 0.0);
	}

	// Wattage limits
	const float lo_in_max_watt = conf->l_watt_max / v_in;
	const float lo_in_min_watt = conf->l_watt_min / v_in;

	float lo_in_max = utils_min_abs(lo_in_max_watt, lo_in_max_batt);
	float lo_in_min = utils_min_abs(lo_in_min_watt, lo_in_min_batt);

	// BMS limits
	bms_update_limits(&lo_in_min,  &lo_in_max, conf->l_in_current_min, conf->l_in_current_max);

	conf->lo_in_current_max = utils_min_abs(conf->l_in_current_max, lo_in_max);
	conf->lo_in_current_min = utils_min_abs(conf->l_in_current_min, lo_in_min);

	// Limit iq based on the input current. The input current depends on id and iq combined, but id is determined
	// from iq based on MTPA and field weakening, which makes it tricky to limit them together in the fast
	// current loop. For now that is done here. Note that iq is updated recursively depending on the resulting
	// input current from id and iq.

	float lo_max_i_in = l_current_max_tmp;
	if (motor->m_i_in_filter > 0.0 && conf->l_in_current_map_start < 0.98) {
		float frac = motor->m_i_in_filter / conf->lo_in_current_max;
		if (frac > conf->l_in_current_map_start) {
			lo_max_i_in = utils_map(frac, conf->l_in_current_map_start,
					1.0, l_current_max_tmp, 0.0);
		}

		if (lo_max_i_in < 0.0) {
			lo_max_i_in = 0.0;
		}
	}

	float lo_max = utils_min_abs(lo_max_mos, lo_max_mot);
	float lo_min = utils_min_abs(lo_min_mos, lo_min_mot);

	lo_max = utils_min_abs(lo_max, lo_max_rpm);
	lo_max = utils_min_abs(lo_max, lo_min_rpm);
	lo_max = utils_min_abs(lo_max, lo_max_curr_dec);
	lo_max = utils_min_abs(lo_max, lo_fet_temp_accel);
	lo_max = utils_min_abs(lo_max, lo_motor_temp_accel);
	lo_max = utils_min_abs(lo_max, lo_max_duty);
	lo_max = utils_min_abs(lo_max, lo_max_i_in);

	if (lo_max < conf->cc_min_current) {
		lo_max = conf->cc_min_current;
	}

	if (lo_min > -conf->cc_min_current) {
		lo_min = -conf->cc_min_current;
	}

	conf->lo_current_max = lo_max;
	conf->lo_current_min = lo_min;
}

static volatile motor_if_state_t *motor_now(void) {
#ifdef HW_HAS_DUAL_MOTORS
	return mc_interface_motor_now() == 1 ? &m_motor_1 : &m_motor_2;
#else
	return &m_motor_1;
#endif
}

#if CAN_ENABLE
#define BATT_CAN_COMP_FRESH_S	1.000f

static bool is_local_controller_id(int id) {
	if (!main_init_done()) {
		return false;
	}
	const app_configuration *appconf = app_get_configuration();
	if (id == appconf->controller_id) {
		return true;
	}
#ifdef HW_HAS_DUAL_MOTORS
	if (id == utils_second_motor_id()) {
		return true;
	}
#endif
	return false;
}

static bool peer_voltage_compatible(int id, float v_local) {
	if (!isfinite(v_local) || v_local <= 5.0f) {
		return false;
	}
	can_status_msg_5 msg5_snap = {0};
	if (!comm_can_get_status_msg_5_snapshot_id(id, &msg5_snap)) {
		// Standard VESC CAN status masks omit STATUS_5 unless enabled; match
		// mc_interface_get_setup_values() until voltage telemetry says otherwise.
		return true;
	}
	if (UTILS_AGE_S(msg5_snap.rx_time) >= BATT_CAN_COMP_FRESH_S || !isfinite(msg5_snap.v_in)) {
		return false;
	}
	const float tol = fmaxf(4.0f, 0.12f * v_local);
	return fabsf(msg5_snap.v_in - v_local) <= tol;
}

static bool peer_sets_equal(const uint8_t *a, int n_a, const uint8_t *b, int n_b) {
	if (n_a != n_b) {
		return false;
	}
	for (int i = 0; i < n_a; i++) {
		bool found = false;
		for (int j = 0; j < n_b; j++) {
			if (a[i] == b[j]) {
				found = true;
				break;
			}
		}
		if (!found) {
			return false;
		}
	}
	return true;
}

static float collect_can_batt_current(float v_local, systime_t pass_now,
		uint8_t *peer_ids, int *active_out) {
	*active_out = 0;
	if (!main_init_done()) {
		return 0.0f;
	}

	float i_sum = 0.0f;
	int count = 0;
	for (int i = 0; i < CAN_STATUS_MSGS_TO_STORE; i++) {
		can_status_msg_4 msg4_snap;
		if (!comm_can_get_status_msg_4_snapshot_index(i, &msg4_snap)) {
			continue;
		}
		const int32_t age_ticks = (int32_t)(pass_now - msg4_snap.rx_time);
		if (age_ticks < 0) {
			continue;
		}
		const float msg4_age_s = (float)age_ticks / (float)CH_CFG_ST_FREQUENCY;
		if (msg4_snap.id >= 0 && msg4_snap.id <= 255 &&
				!is_local_controller_id(msg4_snap.id) &&
				msg4_age_s <= BATT_CAN_COMP_FRESH_S &&
				isfinite(msg4_snap.current_in) &&
				peer_voltage_compatible(msg4_snap.id, v_local)) {
			i_sum += msg4_snap.current_in;
			if (count < 10) {
				peer_ids[count++] = (uint8_t)msg4_snap.id;
			}
		}
	}

	*active_out = count;
	return i_sum;
}
#endif

#if BATT_OCV_LEARN_ENABLE
static bool ocv_ctrl_diverged_locked(const batt_esr_ctrl_t *snap) {
	return (m_batt_ctrl.sync.invalidate_gen != snap->sync.invalidate_gen) ||
			(m_batt_ctrl.ocv_reset_gen != snap->ocv_reset_gen) ||
			(m_batt_ctrl.ocv_epoch != snap->ocv_epoch) ||
			(m_batt_ctrl.ocv_enabled != snap->ocv_enabled) ||
			(m_batt_ctrl.batt_type != snap->batt_type) ||
			(m_batt_ctrl.cells != snap->cells) ||
			(fabsf(m_batt_ctrl.batt_ah - snap->batt_ah) > 1e-6f);
}

static __attribute__((noinline)) bool run_batt_ocv_task(
		const batt_esr_ctrl_t *ctrl_next, bool pack_invalidated,
		bool allowlist_changed, float v_in, float i_batt_tot,
		float delta_ah_net, float dt, bool meas_valid, bool pack_complete,
		batt_esr_telemetry_t *tel_snap) {
	if (allowlist_changed) {
		m_timer_ocv_eff_epoch++;
	}

	const bool ocv_reset = (ctrl_next->ocv_reset_gen != m_timer_ctrl.ocv_reset_gen);
	if (ocv_reset) {
		m_timer_ctrl.ocv_reset_gen = ctrl_next->ocv_reset_gen;
	}

	// Wipe learned model unconditionally on pack, reset, or ah_config change (even while disabled).
	const bool pack_or_ah_changed = m_batt_ocv_learn.initialized &&
			((m_batt_ocv_learn.type != m_timer_ctrl.batt_type) ||
			(m_batt_ocv_learn.cells != m_timer_ctrl.cells) ||
			(fabsf(m_batt_ocv_learn.ah_config - m_timer_ctrl.batt_ah) > 1e-6f));

	if (pack_invalidated || ocv_reset || pack_or_ah_changed) {
		memset(&m_batt_ocv_learn, 0, sizeof(m_batt_ocv_learn));
		batt_ocv_collect_init(&m_batt_ocv_collect, BATT_OCV_COLLECT_REST_DWELL_DEFAULT_S);
		memset(&m_timer_ocv_curve, 0, sizeof(m_timer_ocv_curve));
	}

	const bool ocv_epoch_changed = (ctrl_next->ocv_epoch != m_timer_ctrl.ocv_epoch);
	m_timer_ctrl.ocv_epoch = ctrl_next->ocv_epoch;

	bool ocv_emitted = false;
	if (ctrl_next->ocv_enabled) {
		const bool need_init = !m_batt_ocv_learn.initialized;
		if (!m_timer_ctrl.ocv_enabled || ocv_epoch_changed || need_init) {
			if (need_init) {
				batt_ocv_learn_init(&m_batt_ocv_learn, m_timer_ctrl.batt_type,
						m_timer_ctrl.cells, m_timer_ctrl.batt_ah);
			}
			batt_ocv_collect_reset(&m_batt_ocv_collect);
		}
		bool stale = false;
		utils_sys_lock_cnt();
		stale = ocv_ctrl_diverged_locked(ctrl_next);
		utils_sys_unlock_cnt();
		if (stale) {
			batt_ocv_collect_reset(&m_batt_ocv_collect);
		} else {
			m_batt_ocv_learn_prev = m_batt_ocv_learn;
			m_batt_curve_prev = m_timer_ocv_curve;
			bool fault_active = (m_motor_1.m_fault_now != FAULT_CODE_NONE);
#ifdef HW_HAS_DUAL_MOTORS
			fault_active = fault_active || (m_motor_2.m_fault_now != FAULT_CODE_NONE);
#endif
			static batt_ocv_collect_input_t ocv_in;
			ocv_in.type = m_timer_ctrl.batt_type;
			ocv_in.cells = m_timer_ctrl.cells;
			ocv_in.si_battery_ah = m_timer_ctrl.batt_ah;
			ocv_in.can_allowlist_epoch = m_timer_ocv_eff_epoch;
			ocv_in.v_in = v_in;
			ocv_in.i_batt_tot = i_batt_tot;
			ocv_in.delta_ah_net = delta_ah_net;
			ocv_in.dt = dt;
			ocv_in.meas_valid = meas_valid;
			ocv_in.pack_complete = pack_complete;
			ocv_in.ext_charger_detected = false;
			ocv_in.fault_active = fault_active;
			if (batt_ocv_collect_step(&m_batt_ocv_collect, &ocv_in, &m_batt_ocv_learn)) {
				utils_sys_lock_cnt();
				stale = ocv_ctrl_diverged_locked(ctrl_next);
				utils_sys_unlock_cnt();
				if (stale) {
					m_batt_ocv_learn = m_batt_ocv_learn_prev;
					batt_ocv_collect_reset(&m_batt_ocv_collect);
				} else if (m_batt_ocv_learn.update_count != m_batt_ocv_learn_prev.update_count ||
						m_batt_ocv_learn.pack_mismatch != m_batt_ocv_learn_prev.pack_mismatch) {
					ocv_emitted = true;
				}
			}
		}
	} else if (m_timer_ctrl.ocv_enabled) {
		batt_ocv_collect_reset(&m_batt_ocv_collect);
	}
	m_timer_ctrl.ocv_enabled = ctrl_next->ocv_enabled;

	static batt_ocv_learn_eval_t ev_summary;
	(void)batt_ocv_learn_export_curve(&m_batt_ocv_learn, true,
			ctrl_next->ocv_enabled ? &m_timer_ocv_curve : NULL, &ev_summary);
	if (!ctrl_next->ocv_enabled) {
		m_timer_ocv_curve.valid = false;
	}

	tel_snap->ocv_enabled = ctrl_next->ocv_enabled;
	tel_snap->ocv_active = m_timer_ocv_curve.valid;
	tel_snap->ocv_pack_mismatch = m_batt_ocv_learn.pack_mismatch;
	tel_snap->ocv_collecting = ctrl_next->ocv_enabled && m_batt_ocv_collect.in_trip;
	tel_snap->ocv_rest_qualified = ctrl_next->ocv_enabled &&
			batt_ocv_collect_is_rest_qualified(&m_batt_ocv_collect);
	tel_snap->ocv_coverage = ev_summary.coverage;
	tel_snap->ocv_alpha = m_batt_ocv_learn.initialized ? ev_summary.alpha : 1.0f;
	tel_snap->ocv_q_total_ah = ev_summary.q_total_ah;
	tel_snap->ocv_q_usable_config_ah = batt_soc_usable_ah(m_timer_ctrl.batt_type, m_timer_ctrl.batt_ah);
	tel_snap->ocv_updates = m_batt_ocv_learn.update_count;
	tel_snap->ocv_aborts = m_batt_ocv_collect.abort_count;
	return ocv_emitted;
}
#endif

static __attribute__((noinline)) void accumulate_batt_esr_1ms(void) {
	utils_sys_lock_cnt();
	const float v_1ms = m_motor_1.m_input_voltage_filtered;
	float i_1ms = m_motor_1.m_input_current_filtered;
	uint8_t bad_flags = m_motor_1.m_batt_isr_bad;
	m_motor_1.m_batt_isr_bad = 0;
#ifdef HW_HAS_DUAL_MOTORS
	i_1ms += m_motor_2.m_input_current_filtered;
	bad_flags |= (m_motor_2.m_batt_isr_bad & BATT_MEAS_I_INVALID);
	m_motor_2.m_batt_isr_bad = 0;
#endif
	utils_sys_unlock_cnt();

	if (!isfinite(v_1ms) || v_1ms <= 0.0f) {
		bad_flags |= BATT_MEAS_V_INVALID;
	}
	if (!isfinite(i_1ms)) {
		bad_flags |= BATT_MEAS_I_INVALID;
	}

	if (bad_flags != 0U) {
		m_batt_acc_bad_flags |= bad_flags;
		return;
	}

	m_batt_acc_v += v_1ms;
	m_batt_acc_i += i_1ms;
	m_batt_acc_n++;
}

static __attribute__((noinline)) void run_batt_esr_task(void) {
	const systime_t now = chVTGetSystemTimeX();
	const float dt = (float)(systime_t)(now - m_batt_esr_last_time) / (float)CH_CFG_ST_FREQUENCY;
	if (dt <= 0.0f) {
		return;
	}
	m_batt_esr_last_time = now;

	static batt_esr_ctrl_t ctrl_next;
	batt_ctrl_read(&ctrl_next);
	if (!ctrl_next.boot_seeded) {
		m_batt_acc_v = 0.0f;
		m_batt_acc_i = 0.0f;
		m_batt_acc_n = 0;
		m_batt_acc_bad_flags = 0;
		(void)take_batt_amp_seconds_delta();
		return;
	}
	m_timer_ctrl.batt_type = ctrl_next.batt_type;
	m_timer_ctrl.cells = ctrl_next.cells;
	m_timer_ctrl.batt_ah = ctrl_next.batt_ah;
	m_timer_ctrl.soc_mode = ctrl_next.soc_mode;

	utils_sys_lock_cnt();
	float v_in = m_motor_1.m_input_voltage_filtered;
	float i_batt_tot = m_motor_1.m_input_current_filtered;
#ifdef HW_HAS_DUAL_MOTORS
	i_batt_tot += m_motor_2.m_input_current_filtered;
#endif
	uint8_t fallback_bad = m_motor_1.m_batt_isr_bad;
#ifdef HW_HAS_DUAL_MOTORS
	fallback_bad |= (m_motor_2.m_batt_isr_bad & BATT_MEAS_I_INVALID);
#endif
	utils_sys_unlock_cnt();

	if (m_batt_acc_bad_flags != 0U || m_batt_acc_n <= 0) {
		const uint8_t bad_flags = m_batt_acc_bad_flags | fallback_bad;
		if ((bad_flags & BATT_MEAS_V_INVALID) != 0U || !(isfinite(v_in) && v_in > 0.0f)) {
			v_in = NAN;
		}
		if ((bad_flags & BATT_MEAS_I_INVALID) != 0U || !isfinite(i_batt_tot)) {
			i_batt_tot = NAN;
		}
	} else {
		v_in = m_batt_acc_v / (float)m_batt_acc_n;
		i_batt_tot = m_batt_acc_i / (float)m_batt_acc_n;
	}
	m_batt_acc_v = 0.0f;
	m_batt_acc_i = 0.0f;
	m_batt_acc_n = 0;
	m_batt_acc_bad_flags = 0;

	float delta_ah_net = take_batt_amp_seconds_delta() / 3600.0f;

	const uint32_t prev_invalidate_gen = m_timer_ctrl.sync.invalidate_gen;
	batt_esr_apply_ctrl(&m_batt_esr, &m_timer_ctrl.sync, &ctrl_next.sync);
	const bool pack_invalidated = (m_timer_ctrl.sync.invalidate_gen != prev_invalidate_gen);
	if (pack_invalidated) {
		// Discard measurements and retained voltage state from the previous pack.
		m_batt_acc_v = 0.0f;
		m_batt_acc_i = 0.0f;
		m_batt_acc_n = 0;
		m_batt_acc_bad_flags = 0;
		batt_soc_reset(&m_batt_soc);
		m_batt_v_ocv_seeded = false;
		m_batt_v_ocv_est = 0.0f;
		m_batt_v_comp_last = 0.0f;
		m_motor_1.m_input_voltage_filtered_slower = NAN;
		v_in = NAN;
		i_batt_tot = NAN;
#if CAN_ENABLE
		m_prev_can_peers = 0;
		memset(m_prev_can_peer_ids, 0, sizeof(m_prev_can_peer_ids));
#endif
	}
	if (ctrl_next.soc_reset_gen != m_timer_ctrl.soc_reset_gen) {
		batt_soc_reset(&m_batt_soc);
		m_timer_ctrl.soc_reset_gen = ctrl_next.soc_reset_gen;
	}
	const bool soc_set_pending = (ctrl_next.soc_set_gen != m_timer_ctrl.soc_set_gen);
	const bool soc_set_valid = soc_set_pending &&
			isfinite(ctrl_next.soc_set_val) && ctrl_next.soc_set_val >= 0.0f;

	int can_active = 0;
	bool peer_set_changed = false;
	uint8_t can_peer_ids[10] = {0};
#if CAN_ENABLE
	float can_current_sum = collect_can_batt_current(v_in, now, can_peer_ids, &can_active);
	if (isfinite(i_batt_tot)) {
		i_batt_tot += can_current_sum;
	}
	delta_ah_net += (can_current_sum * dt) / 3600.0f;
	if (!peer_sets_equal(can_peer_ids, can_active, m_prev_can_peer_ids, m_prev_can_peers)) {
		peer_set_changed = true;
		batt_esr_notify_discontinuity(&m_batt_esr);
		m_prev_can_peers = can_active;
		memset(m_prev_can_peer_ids, 0, sizeof(m_prev_can_peer_ids));
		if (can_active > 0) {
			memcpy(m_prev_can_peer_ids, can_peer_ids, (size_t)can_active);
		}
		// Topology changed across auto-discovered CAN peers -> re-settle Coulomb SoC.
		batt_soc_reset(&m_batt_soc);
	}
#endif

	float v_comp = batt_esr_step_can(&m_batt_esr, v_in, i_batt_tot, dt, can_active > 0);
	if (m_batt_esr.v_valid) {
		m_batt_v_comp_last = v_comp;
		if (!m_batt_v_ocv_seeded) {
			batt_esr_voltage_estimate_step(&m_batt_v_ocv_est,
					&m_batt_v_ocv_seeded, v_comp, 1.0f);
		}
	}

	static batt_esr_telemetry_t tel_snap;
	memset(&tel_snap, 0, sizeof(tel_snap));
#if BATT_OCV_LEARN_ENABLE
	const bool ocv_emitted = run_batt_ocv_task(&ctrl_next, pack_invalidated,
			peer_set_changed, v_in, i_batt_tot, delta_ah_net, dt,
			m_batt_esr.meas_valid, true, &tel_snap);
	const batt_ocv_curve_t *ocv_curve = m_timer_ocv_curve.valid ?
			&m_timer_ocv_curve : NULL;
	if (ocv_emitted) {
		m_batt_soc_prev = m_batt_soc;
		m_batt_soc_set_gen_prev = m_timer_ctrl.soc_set_gen;
		m_batt_rb_v = m_batt_esr.meas_valid ? v_comp : NAN;
		m_batt_rb_i = m_batt_esr.meas_valid ? i_batt_tot : NAN;
		m_batt_rb_dq = delta_ah_net;
		m_batt_rb_dt = dt;
		m_batt_rb_can_incomplete = false;
	}
#else
	(void)peer_set_changed;
#endif

	const float coulomb_v = m_batt_esr.meas_valid ? v_comp : NAN;
	const float coulomb_i = m_batt_esr.meas_valid ? i_batt_tot : NAN;
#if BATT_OCV_LEARN_ENABLE
	batt_soc_step_curve(&m_batt_soc, ocv_curve, m_timer_ctrl.batt_type,
			m_timer_ctrl.cells, m_timer_ctrl.batt_ah,
			coulomb_v, coulomb_i, delta_ah_net, dt, m_motor_1.m_conf.m_batt_filter_const);
#else
	batt_soc_step(&m_batt_soc, m_timer_ctrl.batt_type,
			m_timer_ctrl.cells, m_timer_ctrl.batt_ah,
			coulomb_v, coulomb_i, delta_ah_net, dt, m_motor_1.m_conf.m_batt_filter_const);
#endif
	if (soc_set_pending) {
		m_timer_ctrl.soc_set_gen = ctrl_next.soc_set_gen;
		if (soc_set_valid) {
#if BATT_OCV_LEARN_ENABLE
			const float usable = ocv_curve ? ocv_curve->q_total_ah :
					batt_soc_usable_ah(m_timer_ctrl.batt_type, m_timer_ctrl.batt_ah);
#else
			const float usable = batt_soc_usable_ah(m_timer_ctrl.batt_type, m_timer_ctrl.batt_ah);
#endif
			if (m_timer_ctrl.cells > 0 && usable > 0.0f &&
					batt_soc_chemistry_policy(m_timer_ctrl.batt_type) != BATT_SOC_POLICY_VOLTAGE_ONLY) {
				if (m_batt_soc.type != m_timer_ctrl.batt_type || m_batt_soc.cells != m_timer_ctrl.cells) {
					m_batt_soc.v_filt_valid = false;
					m_batt_soc.dv_cell_dt = 0.0f;
				}
				m_batt_soc.ah_usable = usable;
				m_batt_soc.type = m_timer_ctrl.batt_type;
				m_batt_soc.cells = m_timer_ctrl.cells;
				m_batt_soc.ah_config = m_timer_ctrl.batt_ah;
				batt_soc_set_soc(&m_batt_soc, ctrl_next.soc_set_val);
			}
		}
	}
	float coulomb_wh_left = 0.0f;
#if BATT_OCV_LEARN_ENABLE
	const float coulomb_level = batt_soc_get_level_curve(ocv_curve, &m_batt_soc,
			m_timer_ctrl.batt_type, m_timer_ctrl.cells, m_timer_ctrl.batt_ah,
			m_batt_v_ocv_est, &coulomb_wh_left);
#else
	const float coulomb_level = batt_soc_get_level(&m_batt_soc,
			m_timer_ctrl.batt_type, m_timer_ctrl.cells, m_timer_ctrl.batt_ah,
			m_batt_v_ocv_est, &coulomb_wh_left);
#endif

	tel_snap.v_in = isfinite(v_in) ? v_in : 0.0f;
	tel_snap.v_term_filt = m_motor_1.m_input_voltage_filtered_slower;
	tel_snap.v_comp = v_comp;
	tel_snap.v_ocv_est = m_batt_v_ocv_est;
	const float v_ref = (m_batt_esr.filter_valid && isfinite(m_batt_esr.v_slow) &&
			(!isfinite(v_in) || m_batt_esr.v_slow > v_in)) ? m_batt_esr.v_slow :
			(isfinite(v_in) ? v_in : 0.0f);
	tel_snap.i_batt_tot = isfinite(i_batt_tot) ? i_batt_tot : 0.0f;
	tel_snap.r_learned_ohm = batt_esr_get_learned_resistance(&m_batt_esr);
	tel_snap.r_selected_ohm = batt_esr_get_usable_resistance(&m_batt_esr, v_ref);
	tel_snap.r_uncertainty_proxy_ohm = batt_esr_get_uncertainty(&m_batt_esr);
	tel_snap.r_sq = batt_esr_get_r_squared(&m_batt_esr);
	tel_snap.time_since_fit_s = batt_esr_get_time_since_fit_s(&m_batt_esr);
	tel_snap.est_valid = m_batt_esr.est_valid;
	tel_snap.esr_override = m_batt_esr.override_enabled;
	tel_snap.v_valid = m_batt_esr.v_valid;
	tel_snap.i_valid = m_batt_esr.i_valid;
	tel_snap.meas_valid = m_batt_esr.meas_valid;
	tel_snap.ocv_valid = m_batt_v_ocv_seeded && m_batt_esr.meas_valid &&
			(m_batt_esr.est_valid || m_batt_esr.override_enabled) &&
			!m_batt_esr.poor_fit && !m_batt_esr.comp_clamped;
	tel_snap.compensated = m_batt_esr.compensated;
	tel_snap.status_flags = m_batt_esr.status_flags;
	tel_snap.esr_updates = m_batt_esr.update_count;
	tel_snap.batt_type = m_timer_ctrl.batt_type;
	tel_snap.cells = m_timer_ctrl.cells;
	tel_snap.batt_ah = m_timer_ctrl.batt_ah;
	tel_snap.can_active_peers = can_active;
	memcpy(tel_snap.can_peer_ids, can_peer_ids, sizeof(tel_snap.can_peer_ids));
	tel_snap.mode = m_timer_ctrl.soc_mode;
	tel_snap.coulomb_initialized = m_batt_soc.initialized;
	tel_snap.coulomb_soc = m_batt_soc.initialized ? m_batt_soc.soc : 0.0f;
	tel_snap.coulomb_ah_left = m_batt_soc.ah_left;
	tel_snap.coulomb_ah_usable = m_batt_soc.ah_usable;
	tel_snap.coulomb_level = coulomb_level;
	tel_snap.coulomb_wh_left = coulomb_wh_left;
#if BATT_OCV_LEARN_ENABLE
	if (ocv_curve && m_timer_ctrl.cells > 0) {
		tel_snap.ocv_slower_level = m_batt_soc.initialized ?
				batt_soc_voltage_level_curve(ocv_curve, m_timer_ctrl.batt_type,
						m_timer_ctrl.cells, m_timer_ctrl.batt_ah,
						tel_snap.v_ocv_est, &tel_snap.ocv_slower_wh_left) :
				coulomb_level;
		if (!m_batt_soc.initialized) {
			tel_snap.ocv_slower_wh_left = coulomb_wh_left;
		}
		tel_snap.ocv_v_level = batt_soc_voltage_level_curve(ocv_curve,
				m_timer_ctrl.batt_type, m_timer_ctrl.cells,
				m_timer_ctrl.batt_ah, tel_snap.v_term_filt, &tel_snap.ocv_v_wh_left);
#ifdef HW_HAS_DUAL_MOTORS
		tel_snap.ocv_v2_level = batt_soc_voltage_level_curve(ocv_curve,
				m_timer_ctrl.batt_type, m_timer_ctrl.cells,
				m_timer_ctrl.batt_ah, m_motor_2.m_input_voltage_filtered,
				&tel_snap.ocv_v2_wh_left);
		tel_snap.ocv_slower2_level = batt_soc_voltage_level_curve(ocv_curve,
				m_timer_ctrl.batt_type, m_timer_ctrl.cells,
				m_timer_ctrl.batt_ah, m_motor_2.m_input_voltage_filtered_slower,
				&tel_snap.ocv_slower2_wh_left);
#endif
		tel_snap.ocv_levels_valid = true;
	}
	batt_tel_publish_checked(&tel_snap, ocv_curve, &ctrl_next, ocv_emitted,
			ctrl_next.meta_gen);
#else
	batt_tel_publish_checked(&tel_snap, ctrl_next.meta_gen);
#endif
}

static void run_timer_tasks(volatile motor_if_state_t *motor) {
	bool is_motor_1 = motor == &m_motor_1;
	mc_interface_select_motor_thread(is_motor_1 ? 1 : 2);

	if (is_motor_1) {
		accumulate_batt_esr_1ms();
		if (++m_batt_esr_div >= 10) {
			m_batt_esr_div = 0;
			run_batt_esr_task();
		}
	}

	float voltage_fc = powf(2.0, -(float)motor->m_conf.m_batt_filter_const * 0.25);
	if (UTILS_AGE_S(0) < 10) {
		// Run the filter faster in the beginning to avoid convergence latency at boot
		voltage_fc = 0.01;
	}
	const float v_filt_now = motor->m_input_voltage_filtered;
	if (isfinite(v_filt_now)) {
		if (!isfinite(motor->m_input_voltage_filtered_slower)) {
			motor->m_input_voltage_filtered_slower = v_filt_now;
		} else {
			UTILS_LP_FAST(motor->m_input_voltage_filtered_slower, v_filt_now, voltage_fc);
		}
	}
	if (is_motor_1 && m_batt_esr.v_valid) {
		batt_esr_voltage_estimate_step(&m_batt_v_ocv_est, &m_batt_v_ocv_seeded,
				m_batt_v_comp_last, voltage_fc);
	}

	// Update backup data (for motor 1 only)
	if (is_motor_1) {
		uint64_t odometer = mc_interface_get_distance_abs();
		g_backup.odometer += odometer - m_motor_1.m_odometer_last;
		m_motor_1.m_odometer_last = odometer;

		uint64_t runtime = chVTGetSystemTimeX() / CH_CFG_ST_FREQUENCY;

		// Handle wrap around
		if (runtime < m_motor_1.m_runtime_last) {
			m_motor_1.m_runtime_last = 0;
		}

		g_backup.runtime += runtime - m_motor_1.m_runtime_last;
		m_motor_1.m_runtime_last = runtime;
	}

	utils_sys_lock_cnt();
	// Decrease fault iterations
	if (motor->m_ignore_iterations > 0) {
		motor->m_ignore_iterations--;
	}
	if (motor->m_ignore_iterations == 0) {
		if (!(is_motor_1 ? IS_DRV_FAULT() : IS_DRV_FAULT_2())) {
			motor->m_fault_now = FAULT_CODE_NONE;
		}
	}
	utils_sys_unlock_cnt();

	if (is_motor_1 ? IS_DRV_FAULT() : IS_DRV_FAULT_2()) {
		motor->m_drv_fault_iterations++;
		if (motor->m_drv_fault_iterations >= motor->m_conf.m_fault_stop_time_ms) {
			HW_RESET_DRV_FAULTS();
			motor->m_drv_fault_iterations = 0;
		}
	} else {
		motor->m_drv_fault_iterations = 0;
	}

	update_override_limits(motor, &motor->m_conf);

	// Update auxiliary output
	if (is_motor_1) {
		switch (motor->m_conf.m_out_aux_mode) {
		case OUT_AUX_MODE_UNUSED:
			break;

		case OUT_AUX_MODE_OFF:
			AUX_OFF();
			break;

		case OUT_AUX_MODE_ON_AFTER_2S:
			if (chVTGetSystemTimeX() >= MS2ST(2000)) {
				AUX_ON();
			}
			break;

		case OUT_AUX_MODE_ON_AFTER_5S:
			if (chVTGetSystemTimeX() >= MS2ST(5000)) {
				AUX_ON();
			}
			break;

		case OUT_AUX_MODE_ON_AFTER_10S:
			if (chVTGetSystemTimeX() >= MS2ST(10000)) {
				AUX_ON();
			}
			break;

		case OUT_AUX_MODE_ON_WHEN_RUNNING:
			if (mc_interface_get_state() == MC_STATE_RUNNING) {
				AUX_ON();
			} else {
				AUX_OFF();
			}
			break;

		case OUT_AUX_MODE_ON_WHEN_NOT_RUNNING:
			if (mc_interface_get_state() == MC_STATE_RUNNING) {
				AUX_OFF();
			} else {
				AUX_ON();
			}
			break;

		case OUT_AUX_MODE_MOTOR_50:
			if (mc_interface_temp_motor_filtered() > 50.0) {AUX_ON();} else {AUX_OFF();}
			break;

		case OUT_AUX_MODE_MOSFET_50:
			if (mc_interface_temp_fet_filtered() > 50.0) {AUX_ON();} else {AUX_OFF();}
			break;

		case OUT_AUX_MODE_MOTOR_70:
			if (mc_interface_temp_motor_filtered() > 70.0) {AUX_ON();} else {AUX_OFF();}
			break;

		case OUT_AUX_MODE_MOSFET_70:
			if (mc_interface_temp_fet_filtered() > 70.0) {AUX_ON();} else {AUX_OFF();}
			break;

		case OUT_AUX_MODE_MOTOR_MOSFET_50:
			if (mc_interface_temp_motor_filtered() > 50.0 ||
					mc_interface_temp_fet_filtered() > 50.0) {AUX_ON();} else {AUX_OFF();}
			break;

		case OUT_AUX_MODE_MOTOR_MOSFET_70:
			if (mc_interface_temp_motor_filtered() > 70.0 ||
					mc_interface_temp_fet_filtered() > 70.0) {AUX_ON();} else {AUX_OFF();}
			break;
		}
	}

	encoder_check_faults(&motor->m_conf, !is_motor_1);

	bool dc_cal_done = mc_interface_dccal_done();
	// TODO: Implement for BLDC and GPDRIVE
	if(motor->m_conf.motor_type == MOTOR_TYPE_FOC && dc_cal_done) {
		float curr0_offset;
		float curr1_offset;
		float curr2_offset;

#ifdef HW_HAS_DUAL_MOTORS
		mcpwm_foc_get_current_offsets(&curr0_offset, &curr1_offset, &curr2_offset, motor == &m_motor_2);
#else
		mcpwm_foc_get_current_offsets(&curr0_offset, &curr1_offset, &curr2_offset, false);
#endif

#ifdef HW_HAS_DUAL_PARALLEL
#define MIDDLE_ADC 4096
#else
#define MIDDLE_ADC 2048
#endif

		if (fabsf(curr0_offset - MIDDLE_ADC) > HW_MAX_CURRENT_OFFSET) {
			mc_interface_fault_stop(FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_1, !is_motor_1, false);
		}
		if (fabsf(curr1_offset - MIDDLE_ADC) > HW_MAX_CURRENT_OFFSET) {
			mc_interface_fault_stop(FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_2, !is_motor_1, false);
		}
#ifdef HW_HAS_3_SHUNTS
		if (fabsf(curr2_offset - MIDDLE_ADC) > HW_MAX_CURRENT_OFFSET) {
			mc_interface_fault_stop(FAULT_CODE_HIGH_OFFSET_CURRENT_SENSOR_3, !is_motor_1, false);
		}
#endif
	}

	// Monitor currents balance. The sum of the 3 currents should be zero
#ifdef HW_HAS_3_SHUNTS

#ifdef HW_HAS_PHASE_SHUNTS
	bool too_high_duty_for_unbalance_check = false;
#else
	const float duty_now_abs = fabsf(mc_interface_get_duty_cycle_now());
	bool too_high_duty_for_unbalance_check = duty_now_abs > 0.8;
#endif

	if (motor->m_conf.foc_current_sample_mode != FOC_CURRENT_SAMPLE_MODE_HIGH_CURRENT  &&
			dc_cal_done && !too_high_duty_for_unbalance_check) {
		motor->m_motor_current_unbalance = mc_interface_get_abs_motor_current_unbalance();

		if (fabsf(motor->m_motor_current_unbalance) > fabsf(MCCONF_MAX_CURRENT_UNBALANCE)) {
			UTILS_LP_FAST(motor->m_motor_current_unbalance_error_rate, 1.0, (1 / 1000.0));
		} else {
			UTILS_LP_FAST(motor->m_motor_current_unbalance_error_rate, 0.0, (1 / 1000.0));
		}

		if (motor->m_motor_current_unbalance_error_rate > MCCONF_MAX_CURRENT_UNBALANCE_RATE) {
			mc_interface_fault_stop(FAULT_CODE_UNBALANCED_CURRENTS, !is_motor_1, false);
		}
	}
#endif

#ifdef HW_HAS_WHEEL_SPEED_SENSOR
	hw_update_speed_sensor();
#endif
}

static THD_FUNCTION(timer_thread, arg) {
	(void)arg;

	chRegSetThreadName("mcif timer");

	for(;;) {
		run_timer_tasks(&m_motor_1);
#ifdef HW_HAS_DUAL_MOTORS
		run_timer_tasks(&m_motor_2);
#endif

		chThdSleepMilliseconds(1);
	}
}

static void update_stats(volatile motor_if_state_t *motor) {
	mc_interface_select_motor_thread(motor == (&m_motor_1) ? 1 : 2);

	setup_values val = mc_interface_get_setup_values();

	const double power = mc_interface_get_input_voltage_filtered() * fabsf(val.current_in_tot);
	const double speed = mc_interface_get_speed();
	const double temp_mos = mc_interface_temp_fet_filtered();
	const double temp_mot = mc_interface_temp_motor_filtered();

	motor->m_stats.power_sum += power;
	motor->m_stats.speed_sum += fabs(speed);
	motor->m_stats.temp_mos_sum += temp_mos;
	motor->m_stats.temp_motor_sum += temp_mot;
	motor->m_stats.current_sum += fabs((double)(val.current_tot));
	motor->m_stats.samples += (double)1.0;

	if (power > (double)motor->m_stats.max_power) {
		motor->m_stats.max_power = power;
	}

	if (fabs(speed) > (double)motor->m_stats.max_speed) {
		motor->m_stats.max_speed = fabsf(speed);
	}

	if (temp_mos > (double)motor->m_stats.max_temp_mos) {
		motor->m_stats.max_temp_mos = temp_mos;
	}

	if (temp_mot > (double)motor->m_stats.max_temp_motor) {
		motor->m_stats.max_temp_motor = temp_mot;
	}

	if (fabsf(val.current_tot) > motor->m_stats.max_current) {
		motor->m_stats.max_current = fabsf(val.current_tot);
	}
}

float mc_interface_stat_speed_avg(void) {
	volatile setup_stats *s = &motor_now()->m_stats;
	double res = s->speed_sum / s->samples;
	return res;
}

float mc_interface_stat_speed_max(void) {
	return motor_now()->m_stats.max_speed;
}

float mc_interface_stat_power_avg(void) {
	volatile setup_stats *s = &motor_now()->m_stats;
	double res = s->power_sum / s->samples;
	return res;
}

float mc_interface_stat_power_max(void) {
	return motor_now()->m_stats.max_power;
}

float mc_interface_stat_current_avg(void) {
	volatile setup_stats *s = &motor_now()->m_stats;
	double res = s->current_sum / s->samples;
	return res;
}

float mc_interface_stat_current_max(void) {
	return motor_now()->m_stats.max_current;
}

float mc_interface_stat_temp_mosfet_avg(void) {
	volatile setup_stats *s = &motor_now()->m_stats;
	double res = s->temp_mos_sum / s->samples;
	return res;
}

float mc_interface_stat_temp_mosfet_max(void) {
	return motor_now()->m_stats.max_temp_mos;
}

float mc_interface_stat_temp_motor_avg(void) {
	volatile setup_stats *s = &motor_now()->m_stats;
	double res = s->temp_motor_sum / s->samples;
	return res;
}

float mc_interface_stat_temp_motor_max(void) {
	return motor_now()->m_stats.max_temp_motor;
}

float mc_interface_stat_count_time(void) {
	return UTILS_AGE_S(motor_now()->m_stats.time_start);
}

void mc_interface_stat_reset(void) {
	volatile setup_stats *s = &motor_now()->m_stats;
	memset((void*)s, 0, sizeof(setup_stats));
	s->time_start = chVTGetSystemTimeX();
	s->max_temp_mos = -300.0;
	s->max_temp_motor = -300.0;
}

static THD_FUNCTION(stat_thread, arg) {
	(void)arg;

	chRegSetThreadName("StatCounter");

	for(;;) {
		update_stats(&m_motor_1);
#ifdef HW_HAS_DUAL_MOTORS
		update_stats(&m_motor_2);
#endif

		chThdSleepMilliseconds(10);
	}
}

static void send_sample_block(int ind, int offset) {
	uint8_t buffer[50];
	int32_t index = 0;
	int ind_samp = ind + offset;

	while (ind_samp >= ADC_SAMPLE_MAX_LEN) {
		ind_samp -= ADC_SAMPLE_MAX_LEN;
	}

	while (ind_samp < 0) {
		ind_samp += ADC_SAMPLE_MAX_LEN;
	}

	buffer[index++] = COMM_SAMPLE_PRINT;

	buffer_append_int16(buffer, ind, &index);

	if (m_sample_raw) {
		buffer_append_float32_auto(buffer, (float)m_curr0_samples[ind_samp], &index);
		buffer_append_float32_auto(buffer, (float)m_curr1_samples[ind_samp], &index);
		buffer_append_float32_auto(buffer, (float)m_curr2_samples[ind_samp], &index);
		buffer_append_float32_auto(buffer, (float)m_ph1_samples[ind_samp], &index);
		buffer_append_float32_auto(buffer, (float)m_ph2_samples[ind_samp], &index);
		buffer_append_float32_auto(buffer, (float)m_ph3_samples[ind_samp], &index);
		buffer_append_float32_auto(buffer, (float)m_vzero_samples[ind_samp], &index);
		buffer_append_float32_auto(buffer, (float)m_curr_fir_samples[ind_samp], &index);
	} else {
		buffer_append_float32_auto(buffer, (float)m_curr0_samples[ind_samp] / (8.0 / FAC_CURRENT), &index);
		buffer_append_float32_auto(buffer, (float)m_curr1_samples[ind_samp] / (8.0 / FAC_CURRENT), &index);
		buffer_append_float32_auto(buffer, (float)m_curr2_samples[ind_samp] / (8.0 / FAC_CURRENT), &index);
		buffer_append_float32_auto(buffer, ((float)m_ph1_samples[ind_samp] / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_PH_FACTOR, &index);
		buffer_append_float32_auto(buffer, ((float)m_ph2_samples[ind_samp] / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_PH_FACTOR, &index);
		buffer_append_float32_auto(buffer, ((float)m_ph3_samples[ind_samp] / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_PH_FACTOR, &index);
		buffer_append_float32_auto(buffer, ((float)m_vzero_samples[ind_samp] / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_INPUT_FACTOR, &index);
		buffer_append_float32_auto(buffer, (float)m_curr_fir_samples[ind_samp] / (8.0 / FAC_CURRENT), &index);
	}

	buffer_append_float32_auto(buffer, (float)m_f_sw_samples[ind_samp] * 10.0, &index);
	buffer[index++] = m_status_samples[ind_samp];
	buffer[index++] = m_phase_samples[ind_samp];
	buffer_append_int32(buffer, ind, &index);

	send_func_sample(buffer, index);
}

static THD_FUNCTION(sample_send_thread, arg) {
	(void)arg;

	chRegSetThreadName("SampleSender");
	sample_send_tp = chThdGetSelfX();

	for(;;) {
		chEvtWaitAny((eventmask_t) 1);

		int len = 0;
		int offset = 0;

		switch (m_sample_mode_last) {
		case DEBUG_SAMPLING_NOW:
		case DEBUG_SAMPLING_START:
			len = m_sample_len;
			break;

		case DEBUG_SAMPLING_TRIGGER_START:
		case DEBUG_SAMPLING_TRIGGER_FAULT:
		case DEBUG_SAMPLING_TRIGGER_START_NOSEND:
		case DEBUG_SAMPLING_TRIGGER_FAULT_NOSEND:
			len = ADC_SAMPLE_MAX_LEN;
			offset = m_sample_trigger - m_sample_len;
			break;

		default:
			break;
		}

		m_sample_offset_last = offset;

		for (int i = 0;i < len;i++) {
			send_sample_block(i, offset);
		}
	}
}

static THD_FUNCTION(fault_stop_thread, arg) {
	(void)arg;

	chRegSetThreadName("Fault Stop");
	fault_stop_tp = chThdGetSelfX();

	for(;;) {
		chEvtWaitAny((eventmask_t) 1);

		fault_data_local fault_data_copy = m_fault_data;

#ifdef HW_HAS_DUAL_MOTORS
		volatile motor_if_state_t *motor = fault_data_copy.is_second_motor ? &m_motor_2 : &m_motor_1;
#else
		volatile motor_if_state_t *motor = &m_motor_1;
#endif

		mc_interface_select_motor_thread(fault_data_copy.is_second_motor ? 2 : 1);

		if (motor->m_fault_now == fault_data_copy.fault_code) {
			motor->m_ignore_iterations = motor->m_conf.m_fault_stop_time_ms;
			continue;
		}

		// Some hardwares always have a DRV-fault at boot. Therefore we do not log it in the
		// beginning to avoid confusing the user. After dccal all faults should be gone if
		// everything is ok.
		bool is_log_ok = (mc_interface_dccal_done() || motor->m_fault_now != FAULT_CODE_DRV);

		if (is_log_ok && motor->m_fault_now == FAULT_CODE_NONE) {
			// Send to terminal fault logger so that all faults and their conditions
			// can be printed for debugging.
			utils_sys_lock_cnt();
			volatile int val_samp = TIM8->CCR1;
			volatile int current_samp = TIM1->CCR4;
			volatile int tim_top = TIM1->ARR;
			utils_sys_unlock_cnt();

			fault_data fdata;
			fdata.motor = fault_data_copy.is_second_motor ? 2 : 1;
			fdata.fault = fault_data_copy.fault_code;
			fdata.current = mc_interface_get_tot_current();
			fdata.current_filtered = mc_interface_get_tot_current_filtered();
			fdata.voltage = GET_INPUT_VOLTAGE();
			fdata.gate_driver_voltage = motor->m_gate_driver_voltage;
			fdata.duty = mc_interface_get_duty_cycle_now();
			fdata.rpm = mc_interface_get_rpm();
			fdata.tacho = mc_interface_get_tachometer_value(false);
			fdata.cycles_running = motor->m_cycles_running;
			fdata.tim_val_samp = val_samp;
			fdata.tim_current_samp = current_samp;
			fdata.tim_top = tim_top;
			fdata.comm_step = mcpwm_get_comm_step();
			fdata.temperature = NTC_TEMP(ADC_IND_TEMP_MOS);
#ifdef HW_HAS_DRV8301
			if (fault_data_copy.fault_code == FAULT_CODE_DRV) {
				fdata.drv8301_faults = drv8301_read_faults();
			}
#elif defined(HW_HAS_DRV8320S)
			if (fault_data_copy.fault_code == FAULT_CODE_DRV) {
				fdata.drv8301_faults = drv8320s_read_faults();
			}
#elif defined(HW_HAS_DRV8323S)
			if (fault_data_copy.fault_code == FAULT_CODE_DRV) {
				fdata.drv8301_faults = drv8323s_read_faults();
			}
#endif
			fdata.info_str = fault_data_copy.info_str;
			fdata.info_argn = fault_data_copy.info_argn;
			fdata.info_args[0] = fault_data_copy.info_args[0];
			fdata.info_args[1] = fault_data_copy.info_args[1];
			fault_data_copy.info_str = 0;
			fault_data_copy.info_argn = 0;
			terminal_add_fault_data(&fdata);
		}

		motor->m_ignore_iterations = motor->m_conf.m_fault_stop_time_ms;

		switch (motor->m_conf.motor_type) {
		case MOTOR_TYPE_BLDC:
		case MOTOR_TYPE_DC:
			mcpwm_stop_pwm();
			break;

		case MOTOR_TYPE_FOC:
			mcpwm_foc_stop_pwm(fault_data_copy.is_second_motor);
			break;

		default:
			break;
		}

		motor->m_fault_now = fault_data_copy.fault_code;
	}
}

/**
 * Get mc_configuration CRC (motor 1 or 2)
 *
 * @param conf
 * Pointer to mc_configuration or NULL for current config
 *
 * @param is_motor_2
 * true if motor2, false if motor1
 * 
 * @return
 * CRC16 (with crc field in struct temporarily set to zero).
 */
unsigned mc_interface_calc_crc(mc_configuration* conf_in, bool is_motor_2) {
	volatile mc_configuration* conf = conf_in;

	if (conf == NULL) {
		if(is_motor_2) {
#ifdef HW_HAS_DUAL_MOTORS
			conf = &(m_motor_2.m_conf);
#else
			return 0; //shouldn't be here
#endif
		} else {
			conf = &(m_motor_1.m_conf);
		}
	}

	unsigned crc_old = conf->crc;
	conf->crc = 0;
	unsigned crc_new = crc16((uint8_t*)conf, sizeof(mc_configuration));
	conf->crc = crc_old;
	return crc_new;
}
