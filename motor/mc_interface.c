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
#include "mcpwm_dc.h"
#include "mcpwm_foc.h"
#include "ledpwm.h"
#include "stm32f4xx_conf.h"
#include "hw.h"
#include "terminal.h"
#include "ema.h"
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
#include "hfi_saturation.h"

#include <math.h>
#include <stdlib.h>
#include <string.h>

// Macros
#define DIR_MULT		(motor_now()->m_conf.m_invert_direction ? -1.0 : 1.0)
#define INPUT_VOLTAGE_CUTOFF_HZ	45.0

// Global variables
FOC_SRAM2_DMA volatile uint16_t ADC_Value[HW_ADC_CHANNELS + HW_ADC_CHANNELS_EXTRA];
FOC_CCMRAM volatile float ADC_curr_norm_value[6];
FOC_CCMRAM volatile float ADC_curr_raw[6];

typedef struct {
	// Hot ISR fields first (offset 0..76) for compact 16-bit Thumb addressing and pipelined loads.
	const motor_all_state_t *m_foc;
	unsigned int m_cycles_running;
	uint32_t m_avg_samples;
	float m_motor_current_sum;
	float m_input_current_sum;
	float m_motor_id_sum;
	float m_motor_iq_sum;
	float m_motor_vd_sum;
	float m_motor_vq_sum;
	float m_amp_seconds_partial; // Raw A sum over m_partial_reload ticks; scaled by dt on 10 ms flush
	float m_watt_seconds_partial; // Raw W sum over m_partial_reload ticks; scaled by dt on 10 ms flush
	float m_input_voltage_filtered;
	float m_i_in_sign_filter;
	float m_isr_dt; // The dt that m_isr_alpha_* and m_partial_reload are for
	float m_isr_alpha_vin; // Filter constant of the input voltage
	float m_isr_alpha_sign; // 2*pi*50 * dt for m_i_in_sign_filter
	float m_gate_driver_voltage;
	uint16_t m_partial_cnt;
	uint16_t m_partial_reload;

	mc_configuration m_conf;

	uint32_t m_motor_current_samples_start;
	uint32_t m_input_current_samples_start;
	uint32_t m_motor_id_samples_start;
	uint32_t m_motor_iq_samples_start;
	uint32_t m_motor_vd_samples_start;
	uint32_t m_motor_vq_samples_start;
	float m_amp_seconds;
	float m_amp_seconds_charged;
	float m_watt_seconds;
	float m_watt_seconds_charged;
	float m_position_set;
	float m_temp_fet;
	float m_temp_motor;
	float m_motor_current_unbalance;
	float m_motor_current_unbalance_error_rate;
	float m_input_voltage_filtered_slower;
	float m_temp_override;
	int m_ignore_iterations;
	int m_drv_fault_iterations;
	mc_fault_code m_fault_now;
	bool m_lock_enabled;
	bool m_lock_override_once;
} motor_if_state_t;

// Private variables
FOC_CCMRAM static volatile motor_if_state_t m_motor_1;
static volatile setup_stats m_stats_1;
static uint64_t m_odometer_last;
static uint64_t m_runtime_last;
#ifdef HW_HAS_DUAL_MOTORS
FOC_CCMRAM static volatile motor_if_state_t m_motor_2;
static volatile setup_stats m_stats_2;
#endif

static inline volatile setup_stats *stats_of(volatile motor_if_state_t *motor) {
#ifdef HW_HAS_DUAL_MOTORS
	return (motor == &m_motor_1) ? &m_stats_1 : &m_stats_2;
#else
	(void)motor;
	return &m_stats_1;
#endif
}

// Sampling variables
#ifndef ADC_SAMPLE_MAX_LEN
#define ADC_SAMPLE_MAX_LEN		1000 // 20 byte per sample
#endif
// One struct for each sample, so that a sample is stored and read through a single pointer.
typedef struct {
	int16_t curr0;
	int16_t curr1;
	int16_t curr2;
	int16_t ph1;
	int16_t ph2;
	int16_t ph3;
	int16_t vzero;
	int16_t curr_fir;
	int16_t f_sw;
	uint8_t status;
	int8_t phase;
} adc_sample_t;

__attribute__((section(".ram4"))) static volatile adc_sample_t m_samples[ADC_SAMPLE_MAX_LEN];

typedef struct {
	volatile uint16_t now;
	uint16_t stop_ind;
	uint16_t decim_cnt;
	int16_t f_sw;
	volatile uint8_t decim_int;
	volatile uint8_t fast_ready;
	volatile uint8_t is_second_motor;
	volatile uint8_t active_motor; // 0 = off, 1 = motor 1, 2 = motor 2
	float curr_scale;
	float psi_scale;
	float psi_250;
	const volatile float *norm_ptr;
	volatile adc_sample_t *samples_ptr;
} mc_sample_fast_t;

typedef struct {
	float wrong_voltage_integrator;
	void (*pwm_done_func)(void);
	volatile debug_sampling_mode sample_mode;
	mc_sample_fast_t samp;
} mc_isr_shared_t;

static volatile int m_sample_len;
static volatile bool m_sample_raw;
static volatile debug_sampling_mode m_sample_mode_last;
static volatile int m_sample_offset_last;
static volatile int m_sample_trigger;
FOC_CCMRAM static mc_isr_shared_t m_isr_shared;
#define m_sample_mode (m_isr_shared.sample_mode)
#define m_samp (m_isr_shared.samp)
#define pwn_done_func (m_isr_shared.pwm_done_func)
#define m_wrong_voltage_integrator (m_isr_shared.wrong_voltage_integrator)
static float m_sample_f_sw_dt = 0.0f;
static int m_sample_f_sw_int = 0;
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

// DC where the hardware can run it and the configuration selects it, FOC otherwise
#define IS_DC(conf)		(MCPWM_DC_SUPPORTED && (conf)->motor_type == MOTOR_TYPE_DC)

// Function pointers
static void(* volatile send_func_sample)(unsigned char *data, unsigned int len) = 0;

// Threads
static THD_WORKING_AREA(timer_thread_wa, 512);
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
	m_motor_1.m_foc = mcpwm_foc_get_motor_state(false);
#ifdef HW_HAS_DUAL_MOTORS
	memset((void*)&m_motor_2, 0, sizeof(motor_if_state_t));
	m_motor_2.m_foc = mcpwm_foc_get_motor_state(true);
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
	// Both motors start with FOC. A board that can switch to a single DC motor does that with a new configuration.
	m_motor_1.m_conf.motor_type = MOTOR_TYPE_FOC;
	m_motor_2.m_conf.motor_type = MOTOR_TYPE_FOC;
	mc_interface_sanitize_configuration((mc_configuration*)&m_motor_2.m_conf);
#endif
	mc_interface_sanitize_configuration((mc_configuration*)&m_motor_1.m_conf);

	m_sample_len = 1000;
	m_samp.decim_int = 1;
	m_samp.now = 0;
	m_samp.fast_ready = 0;
	m_sample_raw = false;
	m_sample_trigger = 0;
	m_sample_mode = DEBUG_SAMPLING_OFF;
	m_sample_mode_last = DEBUG_SAMPLING_OFF;
	m_sample_offset_last = 0;
	m_samp.is_second_motor = 0;
	m_samp.active_motor = 0;

	mc_interface_stat_reset();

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
	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_init(&motor_now()->m_conf);
	} else {
#ifdef HW_HAS_DUAL_MOTORS
		mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_2.m_conf);
#else
		mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_1.m_conf);
#endif
	}

	// Seed the filters from live reading so consumers don't see them slowly
	// converge from 0 after boot.
	m_motor_1.m_input_voltage_filtered = GET_INPUT_VOLTAGE();
	m_motor_1.m_input_voltage_filtered_slower = m_motor_1.m_input_voltage_filtered;
#ifdef HW_HAS_DUAL_MOTORS
	m_motor_2.m_input_voltage_filtered = m_motor_1.m_input_voltage_filtered;
	m_motor_2.m_input_voltage_filtered_slower = m_motor_1.m_input_voltage_filtered;
#endif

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

// NaN becomes min
static void clamp_setting(float *x, float min, float max) {
	if (!(*x >= min)) {
		*x = min;
	} else if (*x > max) {
		*x = max;
	}
}

/**
 * Make a configuration one that this firmware runs. The motor type is DC when the configuration
 * selects it and the hardware supports it, FOC for every other number. Sensor and observer modes
 * that this build does not have fall back to sensorless and to the default observer, and the HFI
 * Saturation and flux observer settings are kept in their ranges.
 */
void mc_interface_sanitize_configuration(mc_configuration *conf) {
	if (!MCPWM_DC_SUPPORTED || conf->motor_type != MOTOR_TYPE_DC) {
		conf->motor_type = MOTOR_TYPE_FOC;
	}

#ifdef HFI_SAT_FOC
	const mc_foc_sensor_mode sensor_last = FOC_SENSOR_MODE_LC_HFI;
#else
	const mc_foc_sensor_mode sensor_last = FOC_SENSOR_MODE_ENCODER_AB;
#endif
	if (conf->foc_sensor_mode > sensor_last) {
		conf->foc_sensor_mode = FOC_SENSOR_MODE_SENSORLESS;
	}

#ifdef FOC_FLUX_OBSERVER
	const mc_foc_observer_type observer_last = FOC_OBSERVER_SATURATED_FLUX;
#else
	const mc_foc_observer_type observer_last = FOC_OBSERVER_MXLEMMING_LAMBDA_COMP;
#endif
	if (conf->foc_observer_type > observer_last) {
		// The flux observer reads the saturation compensation differently
		conf->foc_observer_type = MCCONF_FOC_OBSERVER_TYPE;
		conf->foc_flux_drop = MCCONF_FOC_FLUX_DROP;
	}

	clamp_setting(&conf->foc_flux_lq, 35.0, 255.0);
	clamp_setting(&conf->foc_flux_drop, 0.0, 0.95);
	clamp_setting(&conf->foc_lc_hfi_load, 0.0, 3276.7);
	clamp_setting(&conf->foc_lc_hfi_bias, 0.0, 100.0 * HFI_SAT_BIAS_MAX);
	// A floor of the whole load current leaves no q current
	clamp_setting(&conf->foc_lc_hfi_floor, 0.0, 95.0);
}

void mc_interface_set_configuration(mc_configuration *configuration) {
	volatile motor_if_state_t *motor = motor_now();

	mc_interface_sanitize_configuration(configuration);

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
		m_samp.fast_ready = 0;
		if (MCPWM_DC_SUPPORTED) {
			mcpwm_dc_deinit();
		}
		mcpwm_foc_deinit();

#ifdef HW_SET_SINGLE_MOTOR
		if (configuration->motor_type == MOTOR_TYPE_FOC) {
			hw_init_gpio();
		} else {
			HW_SET_SINGLE_MOTOR();
		}
#endif

		motor->m_conf = *configuration;

		if (IS_DC(&motor->m_conf)) {
			mcpwm_dc_init(&motor->m_conf);
		} else {
#ifdef HW_HAS_DUAL_MOTORS
			mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_2.m_conf);
#else
			mcpwm_foc_init((mc_configuration*)&m_motor_1.m_conf, (mc_configuration*)&m_motor_1.m_conf);
#endif
		}
	} else {
		motor->m_conf = *configuration;
	}

	update_override_limits(motor, &motor->m_conf);

	if (IS_DC(&motor->m_conf)) {
		mcpwm_dc_set_configuration(&motor->m_conf);
	} else {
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
	}

	bms_init(&configuration->bms);
}

bool mc_interface_dccal_done(void) {
	bool ret = false;
	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_is_dccal_done();
	} else {
		ret = mcpwm_foc_is_dccal_done();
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
	case FAULT_CODE_THROTTLE_RANGE: return "FAULT_CODE_THROTTLE_RANGE";
	}

	return "Unknown fault";
}

mc_state mc_interface_get_state(void) {
	mc_state ret = MC_STATE_OFF;
	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_state();
	} else {
		ret = mcpwm_foc_get_state();
	}

	return ret;
}

mc_control_mode mc_interface_get_control_mode(void) {
	mc_control_mode ret = CONTROL_MODE_NONE;
	if (!IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_foc_control_mode();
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

	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_set_duty(DIR_MULT * dutyCycle);
	} else {
		mcpwm_foc_set_duty(DIR_MULT * dutyCycle);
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

	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_set_duty_noramp(DIR_MULT * dutyCycle);
	} else {
		mcpwm_foc_set_duty_noramp(DIR_MULT * dutyCycle);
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

	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_set_pid_speed(DIR_MULT * rpm);
	} else {
		mcpwm_foc_set_pid_speed(DIR_MULT * rpm);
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

	if (IS_DC(conf)) {
		mcpwm_dc_set_pid_pos(pos);
	} else {
		mcpwm_foc_set_pid_pos(pos);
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

	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_set_current(DIR_MULT * current);
	} else {
		mcpwm_foc_set_current(DIR_MULT * current);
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

	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_set_brake_current(DIR_MULT * current);
	} else {
		mcpwm_foc_set_brake_current(DIR_MULT * current);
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

	if (IS_DC(&motor_now()->m_conf)) {
		// TODO: Not implemented yet, use brake mode for now.
		mcpwm_dc_set_brake_current(current);
	} else {
		mcpwm_foc_set_handbrake(current);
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

	if (!IS_DC(&motor_now()->m_conf)) {
		mcpwm_foc_set_openloop_current(current, DIR_MULT * rpm);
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

	if (!IS_DC(&motor_now()->m_conf)) {
		mcpwm_foc_set_openloop_phase(current, DIR_MULT * phase);
	}

	events_add("set_openloop_phase", phase);
}

/**
 * Change the current and phase of an open loop phase command that mc_interface_set_openloop_phase started,
 * without starting the motor. Safe to call from the PWM callback in the control loop interrupt, as it logs no
 * event and takes no lock. Ignored while the motor is locked.
 */
void mc_interface_update_openloop_phase(float current, float phase) {
	if (motor_now()->m_lock_enabled) {
		return;
	}

	if (motor_now()->m_conf.motor_type == MOTOR_TYPE_FOC) {
		mcpwm_foc_update_openloop_phase(current, DIR_MULT * phase);
	}
}
void mc_interface_set_openloop_duty(float dutyCycle, float rpm){
	if (fabsf(dutyCycle) > 0.001) {
		SHUTDOWN_RESET();
	}

	if (mc_interface_try_input()) {
		return;
	}

	if (!IS_DC(&motor_now()->m_conf)) {
		mcpwm_foc_set_openloop_duty(dutyCycle, DIR_MULT * rpm);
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

	if (!IS_DC(&motor_now()->m_conf)) {
		mcpwm_foc_set_openloop_duty_phase(dutyCycle, phase); // Should this use DIR_MULT?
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

	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_release_motor();
	} else {
		mcpwm_foc_release_motor();
	}

	events_add("release_motor", 0.0);
}

void mc_interface_release_motor_override(void) {
	if (IS_DC(&motor_now()->m_conf)) {
		mcpwm_dc_release_motor();
	} else {
		mcpwm_foc_release_motor();
	}

	events_add("release_motor_override", 0.0);
}

bool mc_interface_wait_for_motor_release(float timeout) {
	systime_t time_start = chVTGetSystemTimeX();
	bool res = false;

	if (IS_DC(&motor_now()->m_conf)) {
		while (UTILS_AGE_S(time_start) < timeout) {
			if (mcpwm_dc_get_state() == MC_STATE_OFF) {
				res = true;
				break;
			}

			chThdSleepMilliseconds(1);
		}
	} else {
		while (UTILS_AGE_S(time_start) < timeout) {
			if (mcpwm_foc_get_state() == MC_STATE_OFF) {
				res = true;
				break;
			}

			chThdSleepMilliseconds(1);
		}
	}

	return res;
}

/**
 * Stop the motor and use braking.
 */
float mc_interface_get_duty_cycle_set(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_duty_cycle_set();
	} else {
		ret = mcpwm_foc_get_duty_cycle_set();
	}

	return DIR_MULT * ret;
}

float mc_interface_get_duty_cycle_now(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_duty_cycle_now();
	} else {
		ret = mcpwm_foc_get_duty_cycle_now();
	}

	return DIR_MULT * ret;
}

float mc_interface_get_sampling_frequency_now(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_switching_frequency_now();
	} else {
		ret = mcpwm_foc_get_sampling_frequency_now();
	}

	return ret;
}

float mc_interface_get_rpm(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_rpm();
	} else {
		ret = mcpwm_foc_get_rpm();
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
		motor_now()->m_amp_seconds_partial = 0.0;
		motor_now()->m_watt_seconds_partial = 0.0;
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
		motor_now()->m_amp_seconds_partial = 0.0;
		motor_now()->m_watt_seconds_partial = 0.0;
	}

	return val;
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
		motor_now()->m_amp_seconds_partial = 0.0;
		motor_now()->m_watt_seconds_partial = 0.0;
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
		motor_now()->m_amp_seconds_partial = 0.0;
		motor_now()->m_watt_seconds_partial = 0.0;
	}

	return val;
}

float mc_interface_get_tot_current(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tot_current();
	} else {
		ret = mcpwm_foc_get_tot_current();
	}

	return ret;
}

float mc_interface_get_tot_current_filtered(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tot_current_filtered();
	} else {
		ret = mcpwm_foc_get_tot_current_filtered();
	}

	return ret;
}

float mc_interface_get_tot_current_directional(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tot_current_directional();
	} else {
		ret = mcpwm_foc_get_tot_current_directional();
	}

	return DIR_MULT * ret;
}

float mc_interface_get_tot_current_directional_filtered(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tot_current_directional_filtered();
	} else {
		ret = mcpwm_foc_get_tot_current_directional_filtered();
	}

	return DIR_MULT * ret;
}

float mc_interface_get_tot_current_in(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tot_current_in();
	} else {
		ret = mcpwm_foc_get_tot_current_in();
	}

	return ret;
}

float mc_interface_get_tot_current_in_filtered(void) {
	float ret = 0.0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tot_current_in_filtered();
	} else {
		ret = mcpwm_foc_get_tot_current_in_filtered();
	}

	return ret;
}

float mc_interface_get_input_voltage_filtered(void) {
	return motor_now()->m_input_voltage_filtered;
}

float mc_interface_get_abs_motor_current_unbalance(void) {
	float ret = 0.0;

#ifdef HW_HAS_3_SHUNTS
	if (!IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_foc_get_abs_motor_current_unbalance();
	}
#endif
	return ret;
}

int mc_interface_set_tachometer_value(int steps) {
	int ret = 0;
	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_set_tachometer_value(DIR_MULT * steps);
	} else {
		ret = mcpwm_foc_set_tachometer_value(DIR_MULT * steps);
	}

	return DIR_MULT * ret;
}

int mc_interface_get_tachometer_value(bool reset) {
	int ret = 0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tachometer_value(reset);
	} else {
		ret = mcpwm_foc_get_tachometer_value(reset);
	}

	return DIR_MULT * ret;
}

int mc_interface_get_tachometer_abs_value(bool reset) {
	int ret = 0;

	if (IS_DC(&motor_now()->m_conf)) {
		ret = mcpwm_dc_get_tachometer_abs_value(reset);
	} else {
		ret = mcpwm_foc_get_tachometer_abs_value(reset);
	}

	return ret;
}

/**
 * Read and reset the average of a value that is summed in mc_interface_mc_timer_isr.
 *
 * @param sum
 * The sum of the samples.
 *
 * @param samples_start
 * The sample count from when the sum was reset.
 *
 * @return
 * The average since the last reset.
 */
static float read_reset_avg(volatile float *sum, volatile uint32_t *samples_start) {
	const uint32_t samples = motor_now()->m_avg_samples;

	// Limit the count to what a float counts to in steps of one. The float sum stops
	// growing after about that many samples too.
	float samples_now = samples - *samples_start;
	if (samples_now > 16777216.0) {
		samples_now = 16777216.0;
	}

	const float res = *sum / samples_now;
	*sum = 0.0;
	*samples_start = samples;
	return res;
}

float mc_interface_read_reset_avg_motor_current(void) {
	return read_reset_avg(&motor_now()->m_motor_current_sum, &motor_now()->m_motor_current_samples_start);
}

float mc_interface_read_reset_avg_input_current(void) {
	return read_reset_avg(&motor_now()->m_input_current_sum, &motor_now()->m_input_current_samples_start);
}

/**
 * Read and reset the average direct axis motor current. (FOC only)
 *
 * @return
 * The average D axis current.
 */
float mc_interface_read_reset_avg_id(void) {
	return read_reset_avg(&motor_now()->m_motor_id_sum, &motor_now()->m_motor_id_samples_start);
}

/**
 * Read and reset the average quadrature axis motor current. (FOC only)
 *
 * @return
 * The average Q axis current.
 */
float mc_interface_read_reset_avg_iq(void) {
	return DIR_MULT * read_reset_avg(&motor_now()->m_motor_iq_sum, &motor_now()->m_motor_iq_samples_start);
}

/**
 * Read and reset the average direct axis motor voltage. (FOC only)
 *
 * @return
 * The average D axis voltage.
 */
float mc_interface_read_reset_avg_vd(void) {
	return read_reset_avg(&motor_now()->m_motor_vd_sum, &motor_now()->m_motor_vd_samples_start);
}

/**
 * Read and reset the average quadrature axis motor voltage. (FOC only)
 *
 * @return
 * The average Q axis voltage.
 */
float mc_interface_read_reset_avg_vq(void) {
	return DIR_MULT * read_reset_avg(&motor_now()->m_motor_vq_sum, &motor_now()->m_motor_vq_samples_start);
}

float mc_interface_get_pid_pos_set(void) {
	return motor_now()->m_position_set;
}

float mc_interface_get_pid_pos_now(void) {
	float ret = 0.0;

	volatile mc_configuration *conf = &motor_now()->m_conf;

	if (IS_DC(conf)) {
		ret = encoder_read_deg();
	} else {
		ret = mcpwm_foc_get_pid_pos_now();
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

static void mc_timer_isr_sample_fill_fast_consts(void) {
	m_samp.curr_scale = (float)(8.0 / FAC_CURRENT);
	m_samp.psi_scale = (float)(250.0 / (2.0 * M_PI));
	m_samp.psi_250 = 250.0f;
	m_samp.norm_ptr = m_samp.is_second_motor ? &ADC_curr_norm_value[3] : &ADC_curr_norm_value[0];
	m_samp.samples_ptr = m_samples;
}

static void mc_timer_isr_update_sample_fsw(const mc_configuration *conf_now, debug_sampling_mode mode, float dt, int sample_int) {
	if (dt > 0.0f && sample_int > 0) {
		m_sample_f_sw_dt = dt;
		m_sample_f_sw_int = sample_int;
		m_samp.f_sw = (int16_t)(0.1f / (dt * (float)sample_int));
	}
	if (!m_sample_raw && !IS_DC(conf_now) && dt > 0.0f && dt == m_sample_f_sw_dt && sample_int == m_sample_f_sw_int) {
		if (mode == DEBUG_SAMPLING_NOW) {
			mc_timer_isr_sample_fill_fast_consts();
			m_samp.stop_ind = (uint16_t)m_sample_len;
			m_samp.fast_ready = 1;
			return;
		}
		if (mode == DEBUG_SAMPLING_TRIGGER_FAULT || mode == DEBUG_SAMPLING_TRIGGER_FAULT_NOSEND) {
			mc_timer_isr_sample_fill_fast_consts();
			m_samp.stop_ind = 0xFFFFu;
			m_samp.fast_ready = 1;
			return;
		}
	}
	m_samp.fast_ready = 0;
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
		// The ADC interrupt can run during setup, including inside motor_now().
		// Arm it only after the sample format and motor have been selected.
		m_samp.active_motor = 0;
		m_sample_mode = DEBUG_SAMPLING_OFF;
		m_samp.fast_ready = 0;
		m_samp.decim_cnt = 0;
		m_sample_trigger = -1;
		m_samp.now = 0;
		m_sample_len = len;
		m_samp.decim_int = decimation;
		m_sample_raw = raw;
#ifdef HW_HAS_DUAL_MOTORS
		m_samp.is_second_motor = (motor_now() == &m_motor_2) ? 1u : 0u;
#else
		m_samp.is_second_motor = 0u;
#endif
		if (motor_now()->m_fault_now == FAULT_CODE_NONE) {
			mc_timer_isr_update_sample_fsw((const mc_configuration*)&motor_now()->m_conf, mode, motor_now()->m_isr_dt, decimation);
		}
		m_sample_mode = mode;
		m_samp.active_motor = (mode != DEBUG_SAMPLING_OFF) ? (uint8_t)(m_samp.is_second_motor + 1u) : 0u;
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
float mc_interface_get_battery_level(float *wh_left) {
	const volatile mc_configuration *conf = mc_interface_get_configuration();
	const float v_in = motor_now()->m_input_voltage_filtered_slower;
	float battery_avg_voltage = 0.0;
	float battery_avg_voltage_left = 0.0;
	float ah_left = 0;
	float ah_tot = conf->si_battery_ah;

	switch (conf->si_battery_type) {
	case BATTERY_TYPE_LIION_3_0__4_2:
		battery_avg_voltage = ((3.2 + 4.2) / 2.0) * (float)(conf->si_battery_cells);
		battery_avg_voltage_left = ((3.2 * (float)(conf->si_battery_cells) + v_in) / 2.0);
		float batt_left = utils_map(v_in / (float)(conf->si_battery_cells),
									3.2, 4.2, 0.0, 1.0);
		batt_left = utils_batt_liion_norm_v_to_capacity(batt_left);
		ah_tot *= 0.85; // 0.85 because the battery is not fully depleted at 3.2V / cell
		ah_left = batt_left * ah_tot;
		break;

	case BATTERY_TYPE_LIIRON_2_6__3_6:
		battery_avg_voltage = ((2.8 + 3.6) / 2.0) * (float)(conf->si_battery_cells);
		battery_avg_voltage_left = ((2.8 * (float)(conf->si_battery_cells) + v_in) / 2.0);
		ah_left = utils_map(v_in / (float)(conf->si_battery_cells),
				2.6, 3.6, 0.0, conf->si_battery_ah);
		break;

	case BATTERY_TYPE_LEAD_ACID:
		// TODO: This does not really work for lead-acid batteries
		battery_avg_voltage = ((2.1 + 2.36) / 2.0) * (float)(conf->si_battery_cells);
		battery_avg_voltage_left = ((2.1 * (float)(conf->si_battery_cells) + v_in) / 2.0);
		ah_left = utils_map(v_in / (float)(conf->si_battery_cells),
				2.1, 2.36, 0.0, conf->si_battery_ah);
		break;

	default:
		break;
	}

	const float wh_batt_tot = ah_tot * battery_avg_voltage;
	const float wh_batt_left = ah_left * battery_avg_voltage_left;

	if (wh_left) {
		*wh_left = wh_batt_left;
	}

	return wh_batt_left / wh_batt_tot;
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
		if (msg->id >= 0 && UTILS_AGE_S(msg->rx_time) < 1.0) {
			val.current_tot += msg->current;
			val.num_vescs++;
		}

		can_status_msg_2 *msg2 = comm_can_get_status_msg_2_index(i);
		if (msg2->id >= 0 && UTILS_AGE_S(msg2->rx_time) < 1.0) {
			val.ah_tot += msg2->amp_hours;
			val.ah_charge_tot += msg2->amp_hours_charged;
		}

		can_status_msg_3 *msg3 = comm_can_get_status_msg_3_index(i);
		if (msg3->id >= 0 && UTILS_AGE_S(msg3->rx_time) < 1.0) {
			val.wh_tot += msg3->watt_hours;
			val.wh_charge_tot += msg3->watt_hours_charged;
		}

		can_status_msg_4 *msg4 = comm_can_get_status_msg_4_index(i);
		if (msg4->id >= 0 && UTILS_AGE_S(msg4->rx_time) < 1.0) {
			val.current_in_tot += msg4->current_in;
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

	if (!IS_DC(&motor_now()->m_conf)) {
		mcpwm_foc_set_current_off_delay(delay_sec);
	}
}

void mc_interface_override_temp_motor(float temp) {
	motor_now()->m_temp_override = temp;
}

// MC implementation functions

/**
 * A helper function that should be called before sending commands to control
 * the motor.
 *
 * @return
 * The amount if milliseconds left until user commands are allowed again.
 *
 */
int mc_interface_try_input(void) {
	int retval = motor_now()->m_ignore_iterations;

	if (!motor_now()->m_ignore_iterations && motor_now()->m_lock_enabled) {
		if (!motor_now()->m_lock_override_once) {
			retval = 1;
		} else {
			motor_now()->m_lock_override_once = false;
		}
	}

	if (IS_DC(&motor_now()->m_conf)) {
		if (!mcpwm_dc_init_done()) {
			retval = 1;
		}
	} else {
		if (!mcpwm_foc_init_done()) {
			retval = 1;
		}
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
	// Interrupts can raise faults before mc_interface_init() starts the fault stop
	// thread (e.g. the PVD early in boot), when there is no motor to stop yet
	if (!fault_stop_tp) {
		return;
	}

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

// The input voltage is a fault when it stays outside of the limits.
static __attribute__((noinline, cold)) void mc_timer_isr_wrong_voltage(
		float input_voltage, const mc_configuration *conf_now, bool is_second_motor) {
	float voltage_diff_now = 0.0;

	if (input_voltage < conf_now->l_min_vin) {
		voltage_diff_now = conf_now->l_min_vin - input_voltage;
	} else if (input_voltage > conf_now->l_max_vin) {
		voltage_diff_now = input_voltage - conf_now->l_max_vin;
	}

	if (voltage_diff_now > 1.0e-3) {
		m_wrong_voltage_integrator += voltage_diff_now;

		const float max_voltage = (conf_now->l_max_vin * 0.05);
		if (m_wrong_voltage_integrator > max_voltage) {
			mc_interface_fault_stop(input_voltage < conf_now->l_min_vin ?
					FAULT_CODE_UNDER_VOLTAGE : FAULT_CODE_OVER_VOLTAGE, is_second_motor, true);

			// Windup protection
			m_wrong_voltage_integrator = max_voltage * 2.0;
		}
	} else if (m_wrong_voltage_integrator > 1.0) {
		m_wrong_voltage_integrator -= 1.0;
	} else {
		m_wrong_voltage_integrator = 0.0;
	}
}

// Every 10 ms, and in RAM so that the interrupt in which it falls is not slower than a call into flash.
static __attribute__((noinline)) void mc_timer_isr_flush_partial(motor_if_state_t *motor);

// The filter constants have dt dependencies, and dt only changes with the switching frequency.
static __attribute__((noinline, cold)) void mc_timer_isr_set_dt(motor_if_state_t *motor, float dt) {
	if (motor->m_isr_dt > 0.0f) {
		mc_timer_isr_flush_partial(motor);
	}
	motor->m_isr_dt = dt;
	motor->m_isr_alpha_vin = ema_alpha(INPUT_VOLTAGE_CUTOFF_HZ, dt);
	motor->m_isr_alpha_sign = (float)(2.0 * M_PI * 50.0) * dt;
	uint32_t reload = dt > 0.0f ? (uint32_t)(0.01f / dt + 0.5f) : 1u;
	if (reload < 1u) {
		reload = 1u;
	} else if (reload > 65535u) {
		reload = 65535u;
	}
	motor->m_partial_reload = (uint16_t)reload;
	motor->m_partial_cnt = (uint16_t)reload;
	m_samp.fast_ready = 0;
}

// The end of a capture. The nosend modes leave sending to single sample requests.
static __attribute__((noinline, cold)) void mc_timer_isr_debug_done(debug_sampling_mode sample_mode) {
	m_samp.active_motor = 0;
	m_samp.fast_ready = 0;
	m_sample_mode_last = sample_mode;
	m_sample_mode = DEBUG_SAMPLING_OFF;

	if (sample_mode != DEBUG_SAMPLING_NOW && sample_mode != DEBUG_SAMPLING_START) {
		m_sample_offset_last = m_sample_trigger - m_sample_len;
	}

	if (sample_mode != DEBUG_SAMPLING_TRIGGER_START_NOSEND &&
			sample_mode != DEBUG_SAMPLING_TRIGGER_FAULT_NOSEND) {
		chSysLockFromISR();
		chEvtSignalI(sample_send_tp, (eventmask_t) 1);
		chSysUnlockFromISR();
	}
}

static __attribute__((noinline, cold)) void mc_timer_isr_debug_sample_slow(
		motor_if_state_t *motor, const mc_configuration *conf_now, mc_state state,
		float current, bool is_second_motor, float dt) {
	const debug_sampling_mode sample_mode = m_sample_mode;
	int ind = m_samp.now;

	if (sample_mode == DEBUG_SAMPLING_NOW || sample_mode == DEBUG_SAMPLING_START) {
		if (ind == m_sample_len) {
			mc_timer_isr_debug_done(sample_mode);
			return;
		}
		if (sample_mode == DEBUG_SAMPLING_START && state != MC_STATE_RUNNING && ind == 0) {
			return;
		}
	} else {
		const bool is_start = sample_mode == DEBUG_SAMPLING_TRIGGER_START ||
				sample_mode == DEBUG_SAMPLING_TRIGGER_START_NOSEND;
		const bool is_fault = sample_mode == DEBUG_SAMPLING_TRIGGER_FAULT ||
				sample_mode == DEBUG_SAMPLING_TRIGGER_FAULT_NOSEND;
		if (!is_start && !is_fault) {
			return;
		}
		if (ind >= ADC_SAMPLE_MAX_LEN) {
			ind = 0;
		}
		const int trigger = m_sample_trigger;
		if (trigger >= 0) {
			int sample_last = trigger - m_sample_len;
			if (sample_last < 0) {
				sample_last += ADC_SAMPLE_MAX_LEN;
			}
			if (ind == sample_last) {
				mc_timer_isr_debug_done(sample_mode);
				return;
			}
		} else if (is_start ? state == MC_STATE_RUNNING : motor->m_fault_now != FAULT_CODE_NONE) {
			m_sample_trigger = ind;
		}
	}

	const int sample_int = m_samp.decim_int;
	if (++m_samp.decim_cnt < sample_int) {
		return;
	}
	m_samp.decim_cnt = 0;

	if (ind >= ADC_SAMPLE_MAX_LEN) {
		ind = 0;
	}

	if (dt != m_sample_f_sw_dt || sample_int != m_sample_f_sw_int) {
		m_sample_f_sw_dt = dt;
		m_sample_f_sw_int = sample_int;
		m_samp.f_sw = (int16_t)(0.1f / (dt * (float)sample_int));
	}
	if (!m_sample_raw && !IS_DC(conf_now)) {
		if (sample_mode == DEBUG_SAMPLING_NOW || sample_mode == DEBUG_SAMPLING_START) {
			mc_timer_isr_sample_fill_fast_consts();
			m_samp.stop_ind = (uint16_t)m_sample_len;
			m_samp.fast_ready = 1;
		} else if (m_sample_trigger >= 0) {
			int sample_last = m_sample_trigger - m_sample_len;
			if (sample_last < 0) {
				sample_last += ADC_SAMPLE_MAX_LEN;
			}
			mc_timer_isr_sample_fill_fast_consts();
			m_samp.stop_ind = (uint16_t)((sample_last == 0) ? ADC_SAMPLE_MAX_LEN : sample_last);
			m_samp.fast_ready = 1;
		} else if (sample_mode == DEBUG_SAMPLING_TRIGGER_FAULT ||
				sample_mode == DEBUG_SAMPLING_TRIGGER_FAULT_NOSEND) {
			mc_timer_isr_sample_fill_fast_consts();
			m_samp.stop_ind = 0xFFFFu;
			m_samp.fast_ready = 1;
		}
	}

	adc_sample_t *s = (adc_sample_t*)&m_samples[ind];
	const bool is_foc = !IS_DC(conf_now);
	const int curr_ofs = is_second_motor ? 3 : 0;

	int v1, v2, v3;
	if (is_second_motor) {
		v1 = ADC_V_L4; v2 = ADC_V_L5; v3 = ADC_V_L6;
	} else {
		v1 = ADC_V_L1; v2 = ADC_V_L2; v3 = ADC_V_L3;
	}

	int zero = 0;
	if (is_foc) {
		zero = (int)(((uint32_t)(v1 + v2 + v3) * 21846u) >> 16);
		float phase_steps = motor->m_foc->m_motor_state.phase * (float)(250.0 / (2.0 * M_PI));
		while (phase_steps < 0.0f) { phase_steps += 250.0f; }
		while (phase_steps >= 250.0f) { phase_steps -= 250.0f; }
		s->phase = (uint8_t)phase_steps;
	} else {
		s->phase = 0;
	}

	if (m_sample_raw) {
		s->curr0 = ADC_curr_raw[curr_ofs];
		s->curr1 = ADC_curr_raw[curr_ofs + 1];
		s->curr2 = ADC_curr_raw[curr_ofs + 2];
	} else {
		s->curr0 = ADC_curr_norm_value[curr_ofs] * (float)(8.0 / FAC_CURRENT);
		s->curr1 = ADC_curr_norm_value[curr_ofs + 1] * (float)(8.0 / FAC_CURRENT);
		s->curr2 = ADC_curr_norm_value[curr_ofs + 2] * (float)(8.0 / FAC_CURRENT);
	}

	s->ph1 = v1 - zero;
	s->ph2 = v2 - zero;
	s->ph3 = v3 - zero;
	s->vzero = zero;
	s->curr_fir = (int16_t)(current * (float)(8.0 / FAC_CURRENT));
	s->f_sw = m_samp.f_sw;
	s->status = 0;

	m_samp.now = ind + 1;
}

// Cold FOC wrapper with matching (motor) signature so mc_timer_isr_debug_sample_foc
// can tail-call it cleanly and mc_interface_mc_timer_isr_foc needs not keep state live.
static __attribute__((noinline, cold, noipa)) void mc_timer_isr_debug_sample_foc_slow(
		motor_if_state_t *motor) {
	const motor_all_state_t *foc = motor->m_foc;
	const motor_state_t *fs = &foc->m_motor_state;
	const float current = fs->i_bus < 0.0f ? -fs->i_abs : fs->i_abs;
	mc_timer_isr_debug_sample_slow(motor, (const mc_configuration*)&motor->m_conf, foc->m_state, current,
			(bool)m_samp.is_second_motor, motor->m_isr_dt);
}

#pragma GCC pop_options

// Every 10 ms, and in RAM so that the interrupt in which it falls is not slower than a call into flash.
FOC_ICODERAM __attribute__((aligned(16))) static __attribute__((noinline)) void mc_timer_isr_flush_partial(motor_if_state_t *motor) {
	const float dt = motor->m_isr_dt;
	const float amp_s = motor->m_amp_seconds_partial * dt;
	const float watt_s = motor->m_watt_seconds_partial * dt;
	if (amp_s > 0.0f) {
		motor->m_amp_seconds += amp_s;
		motor->m_watt_seconds += watt_s;
	} else {
		motor->m_amp_seconds_charged -= amp_s;
		motor->m_watt_seconds_charged -= watt_s;
	}

	motor->m_amp_seconds_partial = 0.0f;
	motor->m_watt_seconds_partial = 0.0f;
	motor->m_partial_cnt = motor->m_partial_reload;
}

// lo in the low and hi in the high halfword
static inline uint32_t mc_pack_h16(uint32_t lo, uint32_t hi) {
	return (lo & 0xFFFFu) | (hi << 16);
}

// Fast FOC debug sampling pure tail-call leaf in zero-wait-state RAM (zero lr push, zero SRAM1 float literals).
FOC_ICODERAM __attribute__((aligned(16))) static __attribute__((noinline)) void mc_timer_isr_debug_sample_foc(
		motor_if_state_t *motor) {
	mc_sample_fast_t *sf = &m_samp;
	uint32_t ind = sf->now;

	if (UTILS_UNLIKELY(!sf->fast_ready || ind == sf->stop_ind)) {
		mc_timer_isr_debug_sample_foc_slow(motor);
		return;
	}

	const uint32_t decim = (uint32_t)sf->decim_cnt + 1u;
	if (decim < sf->decim_int) {
		sf->decim_cnt = (uint16_t)decim;
		return;
	}
	sf->decim_cnt = 0;

	if (UTILS_UNLIKELY(ind >= ADC_SAMPLE_MAX_LEN)) {
		ind = 0;
	}
	sf->now = (uint16_t)(ind + 1u);

	const motor_state_t *fs = &motor->m_foc->m_motor_state;
	const float curr_scale = sf->curr_scale;
	const float *norm = (const float *)sf->norm_ptr;
	// Keep c2 and cf in VFP registers across the ADC voltage pack so integer register pressure stays minimal.
	const float f_c0 = norm[0] * curr_scale;
	const float f_c1 = norm[1] * curr_scale;
	const float f_c2 = norm[2] * curr_scale;
	const float f_cf = (fs->i_bus < 0.0f ? -fs->i_abs : fs->i_abs) * curr_scale;
	// phase is wrapped to [-pi, pi] by control_loop; shifting by +250 keeps conversion non-negative.
	uint32_t psi = (uint32_t)(int32_t)(fs->phase * sf->psi_scale + sf->psi_250);
	if (psi >= 250u) {
		psi -= 250u;
	}

	// Pack 20-byte adc_sample_t into 5 aligned 32-bit word stores.
	_Static_assert(sizeof(adc_sample_t) == 20, "adc_sample_t must stay 20 bytes");
	uint32_t *dst = (uint32_t *)&sf->samples_ptr[ind];
	dst[0] = mc_pack_h16((uint32_t)(int32_t)f_c0, (uint32_t)(int32_t)f_c1);
	dst[4] = (uint32_t)(uint16_t)sf->f_sw | (psi << 24);
	uint32_t v1, v2, v3;
#ifdef HW_HAS_DUAL_MOTORS
	if (sf->is_second_motor) {
		v1 = ADC_V_L4; v2 = ADC_V_L5; v3 = ADC_V_L6;
	} else
#endif
	{
		v1 = ADC_V_L1; v2 = ADC_V_L2; v3 = ADC_V_L3;
	}

	// Exact for all 12-bit ADC sums 0..12285: (sum * 21846) >> 16 == sum / 3
	const uint32_t zero = ((v1 + v2 + v3) * 21846u) >> 16;
	dst[1] = mc_pack_h16((uint32_t)(int32_t)f_c2, v1 - zero);
	dst[2] = mc_pack_h16(v2 - zero, v3 - zero);
	dst[3] = zero | ((uint32_t)(int32_t)f_cf << 16);
}

static __attribute__((noinline, cold)) void mc_timer_isr_foc_dt_changed(
		motor_if_state_t *motor, bool is_second_motor, float dt, float input_voltage) {
	mc_timer_isr_set_dt(motor, dt);
	if (dt == motor->m_isr_dt) {
		mc_interface_mc_timer_isr_foc(is_second_motor, dt, input_voltage);
	}
}

// Hardware fault checks shared between FOC and DC timer ISRs.
static inline __attribute__((always_inline)) void mc_timer_isr_hw_faults(
		motor_if_state_t *motor, bool is_second_motor) {
	(void)motor;
	// DRV fault code
#ifdef HW_HAS_DUAL_PARALLEL
	if (UTILS_UNLIKELY(IS_DRV_FAULT() || IS_DRV_FAULT_2())) {
		is_second_motor = IS_DRV_FAULT_2();
#else
	if (UTILS_UNLIKELY(is_second_motor ? IS_DRV_FAULT_2() : IS_DRV_FAULT())) {
#endif
		mc_interface_fault_stop(FAULT_CODE_DRV, is_second_motor, true);
	}

#ifdef HW_USE_BRK
	// BRK fault code
	if (UTILS_UNLIKELY(TIM_GetFlagStatus(TIM1, TIM_FLAG_Break) != RESET)) {
		mc_interface_fault_stop(FAULT_CODE_BRK, is_second_motor, true);
		// latch the BRK/FAULT pin to low until next MCU reset
		palSetPadMode(BRK_GPIO, BRK_PIN, PAL_MODE_OUTPUT_PUSHPULL);
		palClearPad(BRK_GPIO, BRK_PIN);
	}
#endif

#ifdef HW_HAS_GATE_DRIVER_SUPPLY_MONITOR
	if (UTILS_UNLIKELY(motor->m_gate_driver_voltage > HW_GATE_DRIVER_SUPPLY_MAX_VOLTAGE)) {
		mc_interface_fault_stop(FAULT_CODE_GATE_DRIVER_OVER_VOLTAGE, is_second_motor, true);
	}

	if (UTILS_UNLIKELY(motor->m_gate_driver_voltage < HW_GATE_DRIVER_SUPPLY_MIN_VOLTAGE)) {
		mc_interface_fault_stop(FAULT_CODE_GATE_DRIVER_UNDER_VOLTAGE, is_second_motor, true);
	}
#endif

#ifdef HW_HAS_LV_OUTPUT_PROTECTION
	if (UTILS_UNLIKELY(IS_LV_OUTPUT_FAULT())) {
		mc_interface_fault_stop(FAULT_CODE_LV_OUTPUT_FAULT, is_second_motor, true);
	}
#endif
}

/**
 * The part of the FOC control loop that is common to the motor types. The motor has to be a FOC motor.
 *
 * All floating-point math finishes before any cold call so the function needs zero FP callee-saved
 * registers (eliminating vpush/vpop {d8-d11} on every FOC interrupt).
 *
 * @param input_voltage
 * The input voltage of this interrupt, which the control loop has read already.
 */
// The optimize pragma above disables -falign-functions=16 for the whole file,
// even after pop_options. Align the hot functions explicitly.
FOC_ICODERAM __attribute__((aligned(16))) void mc_interface_mc_timer_isr_foc(
		bool is_second_motor, float dt, float input_voltage) {
	FOC_PROFILE_LINE_FINE()

#ifdef HW_HAS_DUAL_MOTORS
	motor_if_state_t *motor = is_second_motor ? (motor_if_state_t*)&m_motor_2 : (motor_if_state_t*)&m_motor_1;
#else
	motor_if_state_t *motor = (motor_if_state_t*)&m_motor_1;
	is_second_motor = false;
#endif

	if (UTILS_UNLIKELY(dt != motor->m_isr_dt)) {
		mc_timer_isr_foc_dt_changed(motor, is_second_motor, dt, input_voltage);
		return;
	}

	// Fetch these values directly to avoid the overhead of the general
	// functions. That will make this interrupt run a bit faster.
	const mc_configuration *conf_now = (const mc_configuration*)&motor->m_conf;
	const motor_all_state_t *foc = motor->m_foc;
	const motor_state_t *foc_state = &foc->m_motor_state;
	const mc_state state = foc->m_state;
	const float abs_current = foc_state->i_abs;
	const float abs_current_filtered = foc_state->i_abs_filter;
	const float i_bus = foc_state->i_bus;
	// The sign from the filtered input current, as the instantaneous one flips with the ripple when the
	// power is low, such as without load in field weakening, which made the average far too low. 50 Hz
	// is well below that ripple and reacts within a few ms.
	float sign_step = motor->m_isr_alpha_sign * (motor->m_i_in_sign_filter - i_bus);
	const float sign_filter = motor->m_i_in_sign_filter - sign_step;
	motor->m_i_in_sign_filter = sign_filter;
	motor->m_motor_id_sum += foc_state->id;
	motor->m_motor_iq_sum += foc_state->iq;
	motor->m_motor_vd_sum += foc_state->vd;
	motor->m_motor_vq_sum += foc_state->vq;

	float vin_step = motor->m_isr_alpha_vin * (motor->m_input_voltage_filtered - input_voltage);
	motor->m_input_voltage_filtered -= vin_step;

	FOC_PROFILE_LINE_FINE()

	if (UTILS_LIKELY(state == MC_STATE_RUNNING)) {
		motor->m_cycles_running++;
	} else {
		motor->m_cycles_running = 0;
	}

	motor->m_avg_samples++;
	motor->m_motor_current_sum += (sign_filter < 0.0f ? -abs_current_filtered : abs_current_filtered);
	motor->m_input_current_sum += i_bus;

	// Watt and ah counters. Sum raw amps/watts and scale by dt once every 10 ms flush.
	if (abs_current_filtered > 1.0f) {
		motor->m_amp_seconds_partial += i_bus;
		float power_now = i_bus * input_voltage;
		motor->m_watt_seconds_partial += power_now;
	}

	mc_isr_shared_t *isr = &m_isr_shared;
	const float abs_current_fault = conf_now->l_slow_abs_current ? abs_current_filtered : abs_current;
	int oc_bad = (abs_current_fault > conf_now->l_abs_current_max);
	// wrong_voltage_integrator is strictly >= +0.0f, so raw word != 0 is exact without an FP compare.
	uint32_t wv_bits;
	memcpy(&wv_bits, &isr->wrong_voltage_integrator, sizeof(wv_bits));
	// Check for faults that should stop the motor (only input_voltage is live into vin_bad, zero floats after).
	if (UTILS_UNLIKELY(input_voltage < conf_now->l_min_vin || input_voltage > conf_now->l_max_vin ||
			wv_bits != 0u)) {
		mc_timer_isr_wrong_voltage(input_voltage, conf_now, is_second_motor);
	}

	FOC_PROFILE_LINE_FINE()

	if (UTILS_UNLIKELY(isr->pwm_done_func)) {
		isr->pwm_done_func();
	}

	if (UTILS_UNLIKELY(oc_bad)) {
		mc_interface_fault_stop(FAULT_CODE_ABS_OVER_CURRENT, is_second_motor, true);
	}

	FOC_PROFILE_LINE_FINE()

	mc_timer_isr_hw_faults(motor, is_second_motor);

	const uint32_t partial_cnt = (uint32_t)motor->m_partial_cnt - 1u;
	motor->m_partial_cnt = (uint16_t)partial_cnt;
	if (UTILS_UNLIKELY(partial_cnt == 0u)) {
		mc_timer_isr_flush_partial(motor);
	}

	FOC_PROFILE_LINE_FINE()

	if (UTILS_UNLIKELY(isr->samp.active_motor == (uint8_t)(is_second_motor ? 2u : 1u))) {
		mc_timer_isr_debug_sample_foc(motor);
	}

	FOC_PROFILE_LINE_FINE()

	ledpwm_update_pwm();
}

#if MCPWM_DC_SUPPORTED
/**
 * The same for DC motors (runs from flash).
 */
void mc_interface_mc_timer_isr(bool is_second_motor, float dt) {
#ifdef HW_HAS_DUAL_MOTORS
	motor_if_state_t *motor = is_second_motor ? (motor_if_state_t*)&m_motor_2 : (motor_if_state_t*)&m_motor_1;
#else
	motor_if_state_t *motor = (motor_if_state_t*)&m_motor_1;
#endif

	if (UTILS_UNLIKELY(dt != motor->m_isr_dt)) {
		mc_timer_isr_set_dt(motor, dt);
	}

	const mc_configuration *conf_now = (const mc_configuration*)&motor->m_conf;
	const float input_voltage = GET_INPUT_VOLTAGE();
	const mc_state state = mcpwm_dc_get_state();
	const float current = mcpwm_dc_get_tot_current();
	const float current_filtered = mcpwm_dc_get_tot_current_filtered();
	const float current_in_filtered = mcpwm_dc_get_tot_current_in_filtered();
	const float abs_current = fabsf(current);
	const float abs_current_filtered = fabsf(current_filtered);

	ema_step(&motor->m_input_voltage_filtered, input_voltage, motor->m_isr_alpha_vin);

	if (UTILS_UNLIKELY(input_voltage < conf_now->l_min_vin || input_voltage > conf_now->l_max_vin ||
			m_wrong_voltage_integrator > 0.0f)) {
		mc_timer_isr_wrong_voltage(input_voltage, conf_now, is_second_motor);
	}

	if (UTILS_LIKELY(state == MC_STATE_RUNNING)) {
		motor->m_cycles_running++;
	} else {
		motor->m_cycles_running = 0;
	}

	motor->m_avg_samples++;
	motor->m_motor_current_sum += current_filtered;
	motor->m_input_current_sum += current_in_filtered;

	if (UTILS_UNLIKELY(pwn_done_func)) {
		pwn_done_func();
	}

	const float abs_current_fault = conf_now->l_slow_abs_current ? abs_current_filtered : abs_current;
	if (UTILS_UNLIKELY(abs_current_fault > conf_now->l_abs_current_max)) {
		mc_interface_fault_stop(FAULT_CODE_ABS_OVER_CURRENT, is_second_motor, true);
	}

	mc_timer_isr_hw_faults(motor, is_second_motor);

	if (abs_current_filtered > 1.0f) {
		motor->m_amp_seconds_partial += current_in_filtered;
		motor->m_watt_seconds_partial += current_in_filtered * input_voltage;
	}

	if (UTILS_UNLIKELY(--motor->m_partial_cnt == 0u)) {
		mc_timer_isr_flush_partial(motor);
	}

	if (UTILS_UNLIKELY(m_sample_mode != DEBUG_SAMPLING_OFF && (bool)m_samp.is_second_motor == is_second_motor)) {
		mc_timer_isr_debug_sample_slow(motor, conf_now, state, current, is_second_motor, dt);
	}

	ledpwm_update_pwm();
}
#endif

#ifdef HFI_SAT_FOC
#pragma GCC push_options
#pragma GCC optimize ("Os")
#endif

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

	if (!IS_DC(&motor->m_conf)) {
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
	motor->m_temp_fet = ema_next(motor->m_temp_fet, fmaxf(NTC_TEMP(ADC_IND_TEMP_MOS), NTC_TEMP(ADC_IND_TEMP_MOS_M2)), 0.1);
#else
	motor->m_temp_fet = ema_next(motor->m_temp_fet, NTC_TEMP(is_motor_1 ? ADC_IND_TEMP_MOS : ADC_IND_TEMP_MOS_M2), 0.1);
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

	motor->m_temp_motor = ema_next(motor->m_temp_motor, temp_motor, MOTOR_TEMP_LPF);

#ifdef HW_HAS_GATE_DRIVER_SUPPLY_MONITOR
	motor->m_gate_driver_voltage = ema_next(motor->m_gate_driver_voltage, GET_GATE_DRIVER_SUPPLY_VOLTAGE(), 0.01);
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
	if ((conf->l_additional_faults & (1 << 3)) && fabsf(rpm_slow) > fabsf(conf->l_erpm_abs_overspeed)) {
		mc_interface_fault_stop(FAULT_CODE_ABS_OVERSPEED, !is_motor_1, false);
	}

	// Start Current Decrease
	float lo_max_curr_dec = l_current_max_tmp;
	if (rpm_abs < conf->foc_start_curr_dec_rpm) {
		lo_max_curr_dec = utils_map(rpm_abs, 0, conf->foc_start_curr_dec_rpm,
				conf->foc_start_curr_dec * l_current_max_tmp, l_current_max_tmp);
	}

	const bool one_dof_active = !IS_DC(conf) && mcpwm_foc_get_1dof_active();

	// Duty max. 1-DOF control reports the maximum duty cycle all the time.
	float lo_max_duty = 0.0;
	if (duty_now_abs < (conf->l_duty_start * conf->l_max_duty) || conf->l_duty_start > 0.99 || one_dof_active) {
		lo_max_duty = l_current_max_tmp;
	} else {
		lo_max_duty = utils_map(duty_now_abs, (conf->l_duty_start * conf->l_max_duty),
				conf->l_max_duty, l_current_max_tmp, conf->cc_min_current * 5.0);
	}

	// Input current limits

	const float l_in_current_min_tmp = conf->l_in_current_min * conf->l_in_current_min_scale;
	const float l_in_current_max_tmp = conf->l_in_current_max * conf->l_in_current_max_scale;

	// Battery cutoff
	float lo_in_max_batt = 0.0;
	if (v_in > (conf->l_battery_cut_start - 0.1)) {
		lo_in_max_batt = l_in_current_max_tmp;
	} else if (v_in < (conf->l_battery_cut_end + 0.1)) {
		lo_in_max_batt = 0.0;
	} else {
		lo_in_max_batt = utils_map(v_in, conf->l_battery_cut_start,
				conf->l_battery_cut_end, l_in_current_max_tmp, 0.0);
	}

	// Regen overvoltage cutoff
	float lo_in_min_batt = 0.0;
	if (v_in < (conf->l_battery_regen_cut_start + 0.1)) {
		lo_in_min_batt = l_in_current_min_tmp;
	} else if (v_in > (conf->l_battery_regen_cut_end - 0.1)) {
		lo_in_min_batt = 0.0;
	} else {
		lo_in_min_batt = utils_map(v_in, conf->l_battery_regen_cut_start,
				conf->l_battery_regen_cut_end, l_in_current_min_tmp, 0.0);
	}

	// Wattage limits
	const float lo_in_max_watt = conf->l_watt_max / v_in;
	const float lo_in_min_watt = conf->l_watt_min / v_in;

	float lo_in_max = utils_min_abs(lo_in_max_watt, lo_in_max_batt);
	float lo_in_min = utils_min_abs(lo_in_min_watt, lo_in_min_batt);

	// BMS limits
	bms_update_limits(&lo_in_min,  &lo_in_max, l_in_current_min_tmp, l_in_current_max_tmp, (bms_config*)&conf->bms);

	conf->lo_in_current_max = utils_min_abs(l_in_current_max_tmp, lo_in_max);
	conf->lo_in_current_min = utils_min_abs(l_in_current_min_tmp, lo_in_min);

	float lo_max = utils_min_abs(lo_max_mos, lo_max_mot);
	float lo_min = utils_min_abs(lo_min_mos, lo_min_mot);

	lo_max = utils_min_abs(lo_max, lo_max_rpm);
	lo_max = utils_min_abs(lo_max, lo_min_rpm);
	lo_max = utils_min_abs(lo_max, lo_max_curr_dec);
	lo_max = utils_min_abs(lo_max, lo_fet_temp_accel);
	lo_max = utils_min_abs(lo_max, lo_motor_temp_accel);
	lo_max = utils_min_abs(lo_max, lo_max_duty);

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

// Bit of m_fault_short_phases and m_fault_short_release. Only faults where the gate drivers, the current measurement and the
// configuration can be trusted, and where the short does not heat what is already too hot.
static uint8_t fault_short_bit(mc_fault_code fault) {
	switch (fault) {
	case FAULT_CODE_OVER_VOLTAGE:
		return 1 << 0;
	case FAULT_CODE_OVERSPEED:
	case FAULT_CODE_ABS_OVERSPEED:
		return 1 << 1;
	case FAULT_CODE_ENCODER_SPI:
	case FAULT_CODE_ENCODER_SINCOS_BELOW_MIN_AMPLITUDE:
	case FAULT_CODE_ENCODER_SINCOS_ABOVE_MAX_AMPLITUDE:
	case FAULT_CODE_RESOLVER_LOT:
	case FAULT_CODE_RESOLVER_DOS:
	case FAULT_CODE_RESOLVER_LOS:
	case FAULT_CODE_ENCODER_NO_MAGNET:
	case FAULT_CODE_ENCODER_MAGNET_TOO_STRONG:
	case FAULT_CODE_ENCODER_FAULT:
	case FAULT_CODE_ENCODER_SLIP:
		return 1 << 2;
	default:
		return 0;
	}
}

static void run_timer_tasks(volatile motor_if_state_t *motor) {
	bool is_motor_1 = motor == &m_motor_1;
	mc_interface_select_motor_thread(is_motor_1 ? 1 : 2);

	float voltage_fc = powf(2.0, -(float)motor->m_conf.m_batt_filter_const * 0.25);
	if (UTILS_AGE_S(0) < 10) {
		// Run the filter faster in the beginning to avoid convergence latency at boot
		voltage_fc = 0.01;
	}
	motor->m_input_voltage_filtered_slower = ema_next(motor->m_input_voltage_filtered_slower, motor->m_input_voltage_filtered, voltage_fc);

	// Update backup data (for motor 1 only)
	if (is_motor_1) {
		uint64_t odometer = mc_interface_get_distance_abs();
		g_backup.odometer += odometer - m_odometer_last;
		m_odometer_last = odometer;

		uint64_t runtime = chVTGetSystemTimeX() / CH_CFG_ST_FREQUENCY;

		// Handle wrap around
		if (runtime < m_runtime_last) {
			m_runtime_last = 0;
		}

		g_backup.runtime += runtime - m_runtime_last;
		m_runtime_last = runtime;
	}

	utils_sys_lock_cnt();
	bool drv_fault = is_motor_1 ? IS_DRV_FAULT() : IS_DRV_FAULT_2();
#ifdef HW_HAS_DUAL_PARALLEL
	drv_fault |= IS_DRV_FAULT_2();
#endif

	// Decrease fault iterations. Not while the phases are shorted after a fault, unless selected, so
	// that the fault and the short are held until the back-EMF is below the input voltage.
	const bool hold_short = mcpwm_foc_is_shorted(!is_motor_1) &&
			!(motor->m_conf.m_fault_short_release & fault_short_bit(motor->m_fault_now));
	if (motor->m_ignore_iterations > 0 && !hold_short) {
		motor->m_ignore_iterations--;
	}
	if (motor->m_ignore_iterations == 0) {
		if (!drv_fault) {
			motor->m_fault_now = FAULT_CODE_NONE;
		}
	}
	utils_sys_unlock_cnt();

	if (drv_fault) {
		motor->m_drv_fault_iterations++;
		if (motor->m_drv_fault_iterations >= motor->m_conf.m_fault_stop_time_ms) {
			HW_RESET_DRV_FAULTS();
#ifdef HW_HAS_DUAL_PARALLEL
			mc_interface_select_motor_thread(2);
			HW_RESET_DRV_FAULTS();
			mc_interface_select_motor_thread(1);
#endif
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
	// The current offsets are only checked for FOC
	if (!IS_DC(&motor->m_conf) && dc_cal_done) {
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
			motor->m_motor_current_unbalance_error_rate = ema_next(motor->m_motor_current_unbalance_error_rate, 1.0, (1 / 1000.0));
		} else {
			motor->m_motor_current_unbalance_error_rate = ema_next(motor->m_motor_current_unbalance_error_rate, 0.0, (1 / 1000.0));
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
	volatile setup_stats *s = stats_of(motor);

	const double power = mc_interface_get_input_voltage_filtered() * fabsf(val.current_in_tot);
	const double speed = mc_interface_get_speed();
	const double temp_mos = mc_interface_temp_fet_filtered();
	const double temp_mot = mc_interface_temp_motor_filtered();

	s->power_sum += power;
	s->speed_sum += fabs(speed);
	s->temp_mos_sum += temp_mos;
	s->temp_motor_sum += temp_mot;
	s->current_sum += fabs((double)(val.current_tot));
	s->samples += (double)1.0;

	if (power > (double)s->max_power) {
		s->max_power = power;
	}

	if (fabs(speed) > (double)s->max_speed) {
		s->max_speed = fabs(speed);
	}

	if (temp_mos > (double)s->max_temp_mos) {
		s->max_temp_mos = temp_mos;
	}

	if (temp_mot > (double)s->max_temp_motor) {
		s->max_temp_motor = temp_mot;
	}

	if (fabsf(val.current_tot) > s->max_current) {
		s->max_current = fabsf(val.current_tot);
	}
}

float mc_interface_stat_speed_avg(void) {
	volatile setup_stats *s = stats_of(motor_now());
	double res = s->speed_sum / s->samples;
	return res;
}

float mc_interface_stat_speed_max(void) {
	return stats_of(motor_now())->max_speed;
}

float mc_interface_stat_power_avg(void) {
	volatile setup_stats *s = stats_of(motor_now());
	double res = s->power_sum / s->samples;
	return res;
}

float mc_interface_stat_power_max(void) {
	return stats_of(motor_now())->max_power;
}

float mc_interface_stat_current_avg(void) {
	volatile setup_stats *s = stats_of(motor_now());
	double res = s->current_sum / s->samples;
	return res;
}

float mc_interface_stat_current_max(void) {
	return stats_of(motor_now())->max_current;
}

float mc_interface_stat_temp_mosfet_avg(void) {
	volatile setup_stats *s = stats_of(motor_now());
	double res = s->temp_mos_sum / s->samples;
	return res;
}

float mc_interface_stat_temp_mosfet_max(void) {
	return stats_of(motor_now())->max_temp_mos;
}

float mc_interface_stat_temp_motor_avg(void) {
	volatile setup_stats *s = stats_of(motor_now());
	double res = s->temp_motor_sum / s->samples;
	return res;
}

float mc_interface_stat_temp_motor_max(void) {
	return stats_of(motor_now())->max_temp_motor;
}

float mc_interface_stat_count_time(void) {
	return UTILS_AGE_S(stats_of(motor_now())->time_start);
}

void mc_interface_stat_reset(void) {
	volatile setup_stats *s = stats_of(motor_now());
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

	volatile adc_sample_t *s = &m_samples[ind_samp];

	buffer[index++] = COMM_SAMPLE_PRINT;

	buffer_append_int16(buffer, ind, &index);

	if (m_sample_raw) {
		buffer_append_float32_auto(buffer, (float)s->curr0, &index);
		buffer_append_float32_auto(buffer, (float)s->curr1, &index);
		buffer_append_float32_auto(buffer, (float)s->curr2, &index);
		buffer_append_float32_auto(buffer, (float)s->ph1, &index);
		buffer_append_float32_auto(buffer, (float)s->ph2, &index);
		buffer_append_float32_auto(buffer, (float)s->ph3, &index);
		buffer_append_float32_auto(buffer, (float)s->vzero, &index);
		buffer_append_float32_auto(buffer, (float)s->curr_fir, &index);
	} else {
		buffer_append_float32_auto(buffer, (float)s->curr0 / (8.0 / FAC_CURRENT), &index);
		buffer_append_float32_auto(buffer, (float)s->curr1 / (8.0 / FAC_CURRENT), &index);
		buffer_append_float32_auto(buffer, (float)s->curr2 / (8.0 / FAC_CURRENT), &index);
		buffer_append_float32_auto(buffer, ((float)s->ph1 / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_PH_FACTOR, &index);
		buffer_append_float32_auto(buffer, ((float)s->ph2 / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_PH_FACTOR, &index);
		buffer_append_float32_auto(buffer, ((float)s->ph3 / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_PH_FACTOR, &index);
		buffer_append_float32_auto(buffer, ((float)s->vzero / 4096.0 * V_REG) * ((VIN_R1 + VIN_R2) / VIN_R2) * ADC_VOLTS_INPUT_FACTOR, &index);
		buffer_append_float32_auto(buffer, (float)s->curr_fir / (8.0 / FAC_CURRENT), &index);
	}

	buffer_append_float32_auto(buffer, (float)s->f_sw * 10.0, &index);
	buffer[index++] = s->status;
	buffer[index++] = s->phase;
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

		if (IS_DC(&motor->m_conf)) {
			mcpwm_dc_stop_pwm();
		} else {
			// Only shorted from a state without a fault, as shorting after a fault that switched the phases off
			// alternated with that fault while it repeated, e.g. over temperature every millisecond. A short
			// that is active stays for other faults that short, as starting again would check the current
			// at the fault, which is the short-circuit current then.
			const bool shorted = mcpwm_foc_is_shorted(fault_data_copy.is_second_motor);
			if ((motor->m_conf.m_fault_short_phases & fault_short_bit(fault_data_copy.fault_code)) &&
					(shorted || motor->m_fault_now == FAULT_CODE_NONE)) {
				if (!shorted) {
					mcpwm_foc_short_phases(fault_data_copy.is_second_motor);
				}
			} else {
				mcpwm_foc_stop_pwm(fault_data_copy.is_second_motor);
			}
		}

		motor->m_fault_now = fault_data_copy.fault_code;
		m_samp.fast_ready = 0;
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

#ifdef HFI_SAT_FOC
#pragma GCC pop_options
#endif
