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

/*
 * Brushed DC motor between phase 1 and phase 3, phase 2 is open. Forward switches phase 1
 * with synchronous PWM and holds phase 3 low, reverse does the opposite. The motor current
 * flows through the low side that is held on, which is where it is measured.
 *
 * The control runs once per PWM period in the DMA interrupt of the regular ADC conversions.
 */

#include "mcpwm_dc.h"

#if MCPWM_DC_SUPPORTED

#include "ch.h"
#include "hal.h"
#include "stm32f4xx_conf.h"
#include <math.h>
#include "mc_interface.h"
#include "ema.h"
#include "utils_math.h"
#include "utils_sys.h"
#include "timeout.h"
#include "irq_handlers.h"
#include "encoder/encoder.h"

// Period of the speed controller in seconds
#define SPEED_PID_DT				0.001
// Cutoff of the filter that follows the back-EMF of the motor when the bridge is off
#define BEMF_FILTER_HZ				300.0
// A motor that coasts faster than this duty cycle is ramped down instead of braked at once
#define COAST_RAMP_DOWN_DUTY		0.1
// Samples averaged for the current offsets
#define OFFSET_SAMPLES				4000

// Current FIR filter
#define CURR_FIR_TAPS_BITS			4
#define CURR_FIR_LEN				(1 << CURR_FIR_TAPS_BITS)

typedef struct {
	uint32_t top;
	uint32_t duty;
	uint32_t val_sample;
	bool updated;
} timer_settings_t;

// Private variables
static volatile mc_configuration *m_conf;
static volatile bool m_init_done = false;
static volatile bool m_dccal_done;
static volatile mc_state m_state;
static volatile mc_control_mode m_control_mode;
static volatile bool m_forward;
static volatile bool m_bridge_forward;
static volatile float m_duty_set;
static volatile float m_duty_now;
static volatile float m_current_set;
static volatile float m_speed_set;
static volatile float m_pos_set;
static volatile float m_current;
static volatile float m_current_filtered;
static volatile float m_f_sw;
static volatile uint32_t m_top;
static volatile float m_bemf;
static volatile float m_bemf_alpha;
static volatile float m_pll_phase;
static volatile float m_pll_speed;
static volatile int m_tachometer;
static volatile int m_tachometer_abs;
static volatile float m_offset[3];
static volatile float m_offset_sum[3];
static volatile int m_offset_samples;
static volatile timer_settings_t m_timer;
// Precomputed from filter_create_fir_lowpass(buf, 0.15f, CURR_FIR_TAPS_BITS, 1)
// on Cortex-M4F. Full-length: the taps are centered on index 8, the Hamming window on 7.5.
static const float m_curr_fir_coeffs[CURR_FIR_LEN] = {
	0.0f, -0.00105286262f, -0.00601127278f, -0.0117484154f,
	0.0f, 0.0509287752f, 0.137632489f, 0.219945773f,
	0.247486979f, 0.202660188f, 0.116184041f, 0.0388965607f,
	0.0f, -0.00685677351f, -0.00310062524f, -0.000703263388f,
};
static float m_curr_fir_samples[CURR_FIR_LEN];
static uint32_t m_curr_fir_index;

// Private functions
static void adc_int_handler(void *p, uint32_t flags);
static void run_control(float current);
static void run_pid_control_speed(void);
static void run_pid_control_pos(float dt, float pos_now);
static void pll_run(float phase, float dt);
static void set_duty_hl(float duty);
static void set_duty_ll(float duty);
static void run(float duty);
static void stop_pwm_ll(void);
static void full_brake_ll(void);
static void set_bridge(bool forward);
static void set_timer(uint32_t duty);
static void update_timer_attempt(void);
static void set_switching_frequency(float f_sw);
static void do_dc_cal(void);

// Threads
static THD_WORKING_AREA(speed_thread_wa, 512);
static THD_FUNCTION(speed_thread, arg);
static thread_t *m_speed_thread;

void mcpwm_dc_init(volatile mc_configuration *conf) {
	m_init_done = false;
	utils_sys_stop_threads(&m_speed_thread, 1);

	utils_sys_lock_cnt();

	m_conf = conf;
	m_dccal_done = false;
	m_state = MC_STATE_OFF;
	m_control_mode = CONTROL_MODE_NONE;
	m_forward = true;
	m_bridge_forward = true;
	m_duty_set = 0.0;
	m_duty_now = 0.0;
	m_current_set = 0.0;
	m_speed_set = 0.0;
	m_pos_set = 0.0;
	m_current = 0.0;
	m_current_filtered = 0.0;
	m_bemf = 0.0;
	m_pll_phase = 0.0;
	m_pll_speed = 0.0;
	m_tachometer = 0;
	m_tachometer_abs = 0;

	// Mid-scale until the offsets are measured
	for (int i = 0;i < 3;i++) {
		m_offset[i] = 2048.0;
		m_offset_sum[i] = 0.0;
	}
	m_offset_samples = OFFSET_SAMPLES;

	for (int i = 0;i < CURR_FIR_LEN;i++) {
		m_curr_fir_samples[i] = 0.0;
	}
	m_curr_fir_index = 0;

	set_switching_frequency(m_conf->m_dc_f_sw);

	TIM_TimeBaseInitTypeDef TIM_TimeBaseStructure;
	TIM_OCInitTypeDef TIM_OCInitStructure;
	TIM_BDTRInitTypeDef TIM_BDTRInitStructure;

	TIM_DeInit(TIM1);
	TIM_DeInit(TIM8);
	TIM1->CNT = 0;
	TIM8->CNT = 0;

	RCC_APB2PeriphClockCmd(RCC_APB2Periph_TIM1, ENABLE);

	TIM_TimeBaseStructure.TIM_Prescaler = 0;
	TIM_TimeBaseStructure.TIM_CounterMode = TIM_CounterMode_Up;
	TIM_TimeBaseStructure.TIM_Period = m_top;
	TIM_TimeBaseStructure.TIM_ClockDivision = 0;
	TIM_TimeBaseStructure.TIM_RepetitionCounter = 0;
	TIM_TimeBaseInit(TIM1, &TIM_TimeBaseStructure);

	// Channel 1, 2 and 3 in PWM mode
	TIM_OCInitStructure.TIM_OCMode = TIM_OCMode_PWM1;
	TIM_OCInitStructure.TIM_OutputState = TIM_OutputState_Enable;
	TIM_OCInitStructure.TIM_OutputNState = TIM_OutputNState_Enable;
	TIM_OCInitStructure.TIM_Pulse = 0;

#ifndef INVERTED_TOP_DRIVER_INPUT
	TIM_OCInitStructure.TIM_OCPolarity = TIM_OCPolarity_High; // gpio high = top fets on
#else
	TIM_OCInitStructure.TIM_OCPolarity = TIM_OCPolarity_Low;
#endif
	TIM_OCInitStructure.TIM_OCIdleState = TIM_OCIdleState_Set;

#ifndef INVERTED_BOTTOM_DRIVER_INPUT
	TIM_OCInitStructure.TIM_OCNPolarity = TIM_OCNPolarity_High;  // gpio high = bottom fets on
#else
	TIM_OCInitStructure.TIM_OCNPolarity = TIM_OCNPolarity_Low;
#endif
	TIM_OCInitStructure.TIM_OCNIdleState = TIM_OCNIdleState_Set;

	TIM_OC1Init(TIM1, &TIM_OCInitStructure);
	TIM_OC2Init(TIM1, &TIM_OCInitStructure);
	TIM_OC3Init(TIM1, &TIM_OCInitStructure);

	TIM_OC1PreloadConfig(TIM1, TIM_OCPreload_Enable);
	TIM_OC2PreloadConfig(TIM1, TIM_OCPreload_Enable);
	TIM_OC3PreloadConfig(TIM1, TIM_OCPreload_Enable);

	// Automatic Output enable, Break, dead time and lock configuration
	TIM_BDTRInitStructure.TIM_OSSRState = TIM_OSSRState_Enable;
	TIM_BDTRInitStructure.TIM_OSSIState = TIM_OSSIState_Enable;
	TIM_BDTRInitStructure.TIM_LOCKLevel = TIM_LOCKLevel_OFF;
	TIM_BDTRInitStructure.TIM_DeadTime = conf_general_calculate_deadtime(HW_DEAD_TIME_NSEC, SYSTEM_CORE_CLOCK);
	TIM_BDTRInitStructure.TIM_Break = TIM_Break_Disable;
	TIM_BDTRInitStructure.TIM_BreakPolarity = TIM_BreakPolarity_High;
	TIM_BDTRInitStructure.TIM_AutomaticOutput = TIM_AutomaticOutput_Disable;

	TIM_BDTRConfig(TIM1, &TIM_BDTRInitStructure);
	TIM_CCPreloadControl(TIM1, ENABLE);
	TIM_ARRPreloadConfig(TIM1, ENABLE);

	ADC_CommonInitTypeDef ADC_CommonInitStructure;
	DMA_InitTypeDef DMA_InitStructure;
	ADC_InitTypeDef ADC_InitStructure;

	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_DMA2 | RCC_AHB1Periph_GPIOA | RCC_AHB1Periph_GPIOC, ENABLE);
	RCC_APB2PeriphClockCmd(RCC_APB2Periph_ADC1 | RCC_APB2Periph_ADC2 | RCC_APB2Periph_ADC3, ENABLE);

	dmaStreamAllocate(STM32_DMA_STREAM(STM32_DMA_STREAM_ID(2, 4)),
			5,
			(stm32_dmaisr_t)adc_int_handler,
			(void *)0);

	// DMA for the ADC
	DMA_InitStructure.DMA_Channel = DMA_Channel_0;
	DMA_InitStructure.DMA_Memory0BaseAddr = (uint32_t)&ADC_Value;
	DMA_InitStructure.DMA_PeripheralBaseAddr = (uint32_t)&ADC->CDR;
	DMA_InitStructure.DMA_DIR = DMA_DIR_PeripheralToMemory;
	DMA_InitStructure.DMA_BufferSize = HW_ADC_CHANNELS;
	DMA_InitStructure.DMA_PeripheralInc = DMA_PeripheralInc_Disable;
	DMA_InitStructure.DMA_MemoryInc = DMA_MemoryInc_Enable;
	DMA_InitStructure.DMA_PeripheralDataSize = DMA_PeripheralDataSize_HalfWord;
	DMA_InitStructure.DMA_MemoryDataSize = DMA_MemoryDataSize_HalfWord;
	DMA_InitStructure.DMA_Mode = DMA_Mode_Circular;
	// VeryHigh so the ADC wins DMA2 arbitration over other things running at
	// High priority (e.g. the IMU SPI)
	DMA_InitStructure.DMA_Priority = DMA_Priority_VeryHigh;
	DMA_InitStructure.DMA_FIFOMode = DMA_FIFOMode_Disable;
	DMA_InitStructure.DMA_FIFOThreshold = DMA_FIFOThreshold_1QuarterFull;
	DMA_InitStructure.DMA_MemoryBurst = DMA_MemoryBurst_Single;
	DMA_InitStructure.DMA_PeripheralBurst = DMA_PeripheralBurst_Single;
	DMA_Init(DMA2_Stream4, &DMA_InitStructure);

	DMA_Cmd(DMA2_Stream4, ENABLE);

	DMA_ITConfig(DMA2_Stream4, DMA_IT_TC, ENABLE);

	// ADC Common Init
	// Note that the ADC is running at 42MHz, which is higher than the
	// specified 36MHz in the data sheet, but it works.
	ADC_CommonInitStructure.ADC_Mode = ADC_TripleMode_RegSimult;
	ADC_CommonInitStructure.ADC_Prescaler = ADC_Prescaler_Div2;
	ADC_CommonInitStructure.ADC_DMAAccessMode = ADC_DMAAccessMode_1;
	ADC_CommonInitStructure.ADC_TwoSamplingDelay = ADC_TwoSamplingDelay_5Cycles;
	ADC_CommonInit(&ADC_CommonInitStructure);

	// Channel-specific settings
	ADC_InitStructure.ADC_Resolution = ADC_Resolution_12b;
	ADC_InitStructure.ADC_ScanConvMode = ENABLE;
	ADC_InitStructure.ADC_ContinuousConvMode = DISABLE;
	ADC_InitStructure.ADC_ExternalTrigConvEdge = ADC_ExternalTrigConvEdge_Falling;
	ADC_InitStructure.ADC_ExternalTrigConv = ADC_ExternalTrigConv_T8_CC1;
	ADC_InitStructure.ADC_DataAlign = ADC_DataAlign_Right;
	ADC_InitStructure.ADC_NbrOfConversion = HW_ADC_NBR_CONV;

	ADC_Init(ADC1, &ADC_InitStructure);
	ADC_InitStructure.ADC_ExternalTrigConvEdge = ADC_ExternalTrigConvEdge_None;
	ADC_InitStructure.ADC_ExternalTrigConv = 0;
	ADC_Init(ADC2, &ADC_InitStructure);
	ADC_Init(ADC3, &ADC_InitStructure);

	ADC_TempSensorVrefintCmd(ENABLE);

	// Enable DMA request after last transfer (Multi-ADC mode)
	ADC_MultiModeDMARequestAfterLastTransferCmd(ENABLE);

	hw_setup_adc_channels();

	ADC_Cmd(ADC1, ENABLE);
	ADC_Cmd(ADC2, ENABLE);
	ADC_Cmd(ADC3, ENABLE);

	// Timer8 triggers the regular conversions
	RCC_APB2PeriphClockCmd(RCC_APB2Periph_TIM8, ENABLE);

	TIM_TimeBaseStructure.TIM_Prescaler = 0;
	TIM_TimeBaseStructure.TIM_CounterMode = TIM_CounterMode_Up;
	TIM_TimeBaseStructure.TIM_Period = 0xFFFF;
	TIM_TimeBaseStructure.TIM_ClockDivision = 0;
	TIM_TimeBaseStructure.TIM_RepetitionCounter = 0;
	TIM_TimeBaseInit(TIM8, &TIM_TimeBaseStructure);

	TIM_OCInitStructure.TIM_OCMode = TIM_OCMode_PWM1;
	TIM_OCInitStructure.TIM_OutputState = TIM_OutputState_Enable;
	TIM_OCInitStructure.TIM_Pulse = 500;
	TIM_OCInitStructure.TIM_OCPolarity = TIM_OCPolarity_High;
	TIM_OCInitStructure.TIM_OCNPolarity = TIM_OCNPolarity_High;
	TIM_OCInitStructure.TIM_OCIdleState = TIM_OCIdleState_Set;
	TIM_OCInitStructure.TIM_OCNIdleState = TIM_OCNIdleState_Set;
	TIM_OC1Init(TIM8, &TIM_OCInitStructure);
	TIM_OC1PreloadConfig(TIM8, TIM_OCPreload_Enable);

	TIM_ARRPreloadConfig(TIM8, ENABLE);
	TIM_CCPreloadControl(TIM8, ENABLE);

	// PWM outputs have to be enabled in order to trigger ADC on CCx
	TIM_CtrlPWMOutputs(TIM8, ENABLE);

	// TIM1 Master and TIM8 slave
	TIM_SelectOutputTrigger(TIM1, TIM_TRGOSource_Update);
	TIM_SelectMasterSlaveMode(TIM1, TIM_MasterSlaveMode_Enable);
	TIM_SelectInputTrigger(TIM8, TIM_TS_ITR0);
	TIM_SelectSlaveMode(TIM8, TIM_SlaveMode_Reset);

	// Enable TIM1 and TIM8
	TIM_Cmd(TIM1, ENABLE);
	TIM_Cmd(TIM8, ENABLE);

	// Main Output Enable
	TIM_CtrlPWMOutputs(TIM1, ENABLE);

	stop_pwm_ll();

	utils_sys_unlock_cnt();

	CURRENT_FILTER_ON();
	CURRENT_FILTER_ON_M2();

	// Calibrate current offset
	ENABLE_GATE();
	DCCAL_OFF();
	do_dc_cal();

	m_speed_thread = chThdCreateStatic(speed_thread_wa, sizeof(speed_thread_wa), NORMALPRIO, speed_thread, NULL);

	// Check if the system has resumed from IWDG reset
	if (timeout_had_IWDG_reset()) {
		mc_interface_fault_stop(FAULT_CODE_BOOTING_FROM_WATCHDOG_RESET, false, false);
	}

	m_init_done = true;
}

void mcpwm_dc_deinit(void) {
	if (!m_init_done) {
		return;
	}

	m_init_done = false;

	utils_sys_stop_threads(&m_speed_thread, 1);

	TIM_DeInit(TIM1);
	TIM_DeInit(TIM8);
	ADC_DeInit();
	DMA_DeInit(DMA2_Stream4);
	dmaStreamRelease(STM32_DMA_STREAM(STM32_DMA_STREAM_ID(2, 4)));
}

bool mcpwm_dc_init_done(void) {
	return m_init_done;
}

bool mcpwm_dc_is_dccal_done(void) {
	return m_dccal_done;
}

void mcpwm_dc_set_configuration(volatile mc_configuration *conf) {
	utils_sys_lock_cnt();
	m_control_mode = CONTROL_MODE_NONE;
	m_conf = conf;
	set_switching_frequency(m_conf->m_dc_f_sw);
	stop_pwm_ll();
	utils_sys_unlock_cnt();
}

/**
 * Duty cycle control with ramping. An absolute value below l_min_duty brakes the motor.
 */
void mcpwm_dc_set_duty(float duty) {
	m_control_mode = CONTROL_MODE_DUTY;
	set_duty_hl(duty);
}

/**
 * Duty cycle control without ramping. A large step with a large motor can destroy the hardware.
 */
void mcpwm_dc_set_duty_noramp(float duty) {
	utils_sys_lock_cnt();
	m_control_mode = CONTROL_MODE_DUTY;

	if (m_state != MC_STATE_RUNNING) {
		set_duty_hl(duty);
	} else {
		utils_truncate_number(&duty, -m_conf->l_max_duty, m_conf->l_max_duty);
		m_duty_set = duty;
		m_duty_now = duty;
		set_duty_ll(duty);
	}
	utils_sys_unlock_cnt();
}

/**
 * Speed control. The speed comes from the encoder, so this needs one.
 */
void mcpwm_dc_set_pid_speed(float rpm) {
	m_control_mode = CONTROL_MODE_SPEED;
	m_speed_set = rpm;
}

/**
 * Position control in degrees. This needs an encoder.
 */
void mcpwm_dc_set_pid_pos(float pos) {
	m_control_mode = CONTROL_MODE_POS;
	m_pos_set = pos;

	if (m_state != MC_STATE_RUNNING) {
		set_duty_hl(m_conf->l_min_duty);
	}
}

/**
 * Current control. The sign is the direction of the torque, and an absolute value
 * below cc_min_current releases the motor.
 */
void mcpwm_dc_set_current(float current) {
	if (fabsf(current) < m_conf->cc_min_current) {
		mcpwm_dc_stop_pwm();
		return;
	}

	utils_truncate_number(&current, -m_conf->l_current_max * m_conf->l_current_max_scale,
			m_conf->l_current_max * m_conf->l_current_max_scale);

	m_control_mode = CONTROL_MODE_CURRENT;
	m_current_set = current;

	if (m_state != MC_STATE_RUNNING) {
		set_duty_hl(SIGN(current) * m_conf->l_min_duty);
	}
}

/**
 * Brake with a current. The sign does not matter, and an absolute value below
 * cc_min_current releases the motor.
 */
void mcpwm_dc_set_brake_current(float current) {
	if (fabsf(current) < m_conf->cc_min_current) {
		mcpwm_dc_stop_pwm();
		return;
	}

	utils_truncate_number(&current, -fabsf(m_conf->lo_current_min), fabsf(m_conf->lo_current_min));

	utils_sys_lock_cnt();
	m_control_mode = CONTROL_MODE_CURRENT_BRAKE;
	m_current_set = current;

	if (m_state != MC_STATE_RUNNING && m_state != MC_STATE_FULL_BRAKE) {
		if (fabsf(m_duty_now) > COAST_RAMP_DOWN_DUTY) {
			run(m_duty_now);
		} else {
			full_brake_ll();
		}
	}
	utils_sys_unlock_cnt();
}

void mcpwm_dc_release_motor(void) {
	m_current_set = 0.0;
	mcpwm_dc_stop_pwm();
}

/**
 * Switch off all FETs.
 */
void mcpwm_dc_stop_pwm(void) {
	utils_sys_lock_cnt();
	m_control_mode = CONTROL_MODE_NONE;
	stop_pwm_ll();
	utils_sys_unlock_cnt();
}

mc_state mcpwm_dc_get_state(void) {
	return m_state;
}

float mcpwm_dc_get_duty_cycle_set(void) {
	return m_duty_set;
}

float mcpwm_dc_get_duty_cycle_now(void) {
	return m_duty_now;
}

float mcpwm_dc_get_switching_frequency_now(void) {
	return m_f_sw;
}

/**
 * The speed from the encoder, or 0 without one.
 */
float mcpwm_dc_get_rpm(void) {
	return RADPS2RPM_f(m_pll_speed);
}

/**
 * The motor current, positive when the motor draws current and negative when it generates.
 */
float mcpwm_dc_get_tot_current(void) {
	return m_current;
}

float mcpwm_dc_get_tot_current_filtered(void) {
	return m_current_filtered;
}

/**
 * The motor current with the sign of the torque.
 */
float mcpwm_dc_get_tot_current_directional(void) {
	return m_duty_now > 0.0 ? m_current : -m_current;
}

float mcpwm_dc_get_tot_current_directional_filtered(void) {
	return m_duty_now > 0.0 ? m_current_filtered : -m_current_filtered;
}

float mcpwm_dc_get_tot_current_in(void) {
	return m_current * fabsf(m_duty_now);
}

float mcpwm_dc_get_tot_current_in_filtered(void) {
	return m_current_filtered * fabsf(m_duty_now);
}

// Nothing counts motor steps in DC mode, so the tachometer only keeps the value it was set to.
int mcpwm_dc_set_tachometer_value(int steps) {
	int val = m_tachometer;
	m_tachometer = steps;
	return val;
}

int mcpwm_dc_get_tachometer_value(bool reset) {
	int val = m_tachometer;

	if (reset) {
		m_tachometer = 0;
	}

	return val;
}

int mcpwm_dc_get_tachometer_abs_value(bool reset) {
	int val = m_tachometer_abs;

	if (reset) {
		m_tachometer_abs = 0;
	}

	return val;
}

static void do_dc_cal(void) {
	DCCAL_ON();

	// Wait max 5 seconds
	int cnt = 0;
	while (IS_DRV_FAULT()) {
		chThdSleepMilliseconds(1);
		cnt++;
		if (cnt > 5000) {
			break;
		}
	}

	chThdSleepMilliseconds(1000);

	utils_sys_lock_cnt();
	for (int i = 0;i < 3;i++) {
		m_offset_sum[i] = 0.0;
	}
	m_offset_samples = 0;
	utils_sys_unlock_cnt();

	while (m_offset_samples < OFFSET_SAMPLES) {
		chThdSleepMilliseconds(1);
	}

	for (int i = 0;i < 3;i++) {
		m_offset[i] = m_offset_sum[i] / (float)OFFSET_SAMPLES;
	}

	DCCAL_OFF();
	m_dccal_done = true;
}

/**
 * Sets the duty cycle to ramp to. When the motor is not running it starts at the duty
 * cycle of its back-EMF, or brakes when the duty cycle is below l_min_duty.
 */
static void set_duty_hl(float duty) {
	utils_truncate_number(&duty, -m_conf->l_max_duty, m_conf->l_max_duty);

	utils_sys_lock_cnt();
	m_duty_set = duty;

	if (m_state != MC_STATE_RUNNING) {
		if (fabsf(duty) >= m_conf->l_min_duty) {
			if (fabsf(m_duty_now) < m_conf->l_min_duty) {
				m_duty_now = SIGN(duty) * m_conf->l_min_duty;
			}

			run(m_duty_now);
		} else if (fabsf(m_duty_now) > COAST_RAMP_DOWN_DUTY) {
			run(m_duty_now);
		} else {
			full_brake_ll();
		}
	}

	utils_sys_unlock_cnt();
}

/**
 * Runs the motor at a duty cycle, or brakes a running motor when it is below l_min_duty.
 */
static void set_duty_ll(float duty) {
	if (fabsf(duty) < m_conf->l_min_duty) {
		if (m_state == MC_STATE_RUNNING) {
			full_brake_ll();
		}
		return;
	}

	run(duty);
}

/**
 * Drives the motor with the absolute value of the duty cycle in the direction of its sign.
 */
static void run(float duty) {
	const bool forward = duty >= 0.0f;
	float duty_abs = fabsf(duty);
	utils_truncate_number(&duty_abs, m_conf->l_min_duty, m_conf->l_max_duty);

	utils_sys_lock_cnt();
	set_timer((uint32_t)((float)m_top * duty_abs));
	if (m_state != MC_STATE_RUNNING || forward != m_bridge_forward) {
		set_bridge(forward);
	}
	m_forward = forward;
	m_state = MC_STATE_RUNNING;
	utils_sys_unlock_cnt();
}

static void stop_pwm_ll(void) {
	utils_sys_lock_cnt();
	m_state = MC_STATE_OFF;

#ifdef HW_HAS_DRV8313
	DISABLE_BR();
#endif

	TIM_SelectOCxM(TIM1, TIM_Channel_1, TIM_ForcedAction_InActive);
	TIM_CCxCmd(TIM1, TIM_Channel_1, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_1, TIM_CCxN_Disable);

	TIM_SelectOCxM(TIM1, TIM_Channel_2, TIM_ForcedAction_InActive);
	TIM_CCxCmd(TIM1, TIM_Channel_2, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_2, TIM_CCxN_Disable);

	TIM_SelectOCxM(TIM1, TIM_Channel_3, TIM_ForcedAction_InActive);
	TIM_CCxCmd(TIM1, TIM_Channel_3, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_3, TIM_CCxN_Disable);

	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

	// A start then begins with the outputs off for the rest of the period, not with an old duty cycle
	set_timer(0);
	utils_sys_unlock_cnt();
}

static void full_brake_ll(void) {
	utils_sys_lock_cnt();
	m_state = MC_STATE_FULL_BRAKE;

#ifdef HW_HAS_DRV8313
	ENABLE_BR();
#endif

	TIM_SelectOCxM(TIM1, TIM_Channel_1, TIM_ForcedAction_InActive);
	TIM_CCxCmd(TIM1, TIM_Channel_1, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_1, TIM_CCxN_Enable);

	TIM_SelectOCxM(TIM1, TIM_Channel_2, TIM_ForcedAction_InActive);
	TIM_CCxCmd(TIM1, TIM_Channel_2, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_2, TIM_CCxN_Enable);

	TIM_SelectOCxM(TIM1, TIM_Channel_3, TIM_ForcedAction_InActive);
	TIM_CCxCmd(TIM1, TIM_Channel_3, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_3, TIM_CCxN_Enable);

	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

	set_timer(0);
	utils_sys_unlock_cnt();
}

/**
 * Phase 2 open, one of phase 1 and 3 switching and the other one held low.
 */
static void set_bridge(bool forward) {
	const uint16_t ch_pwm = forward ? TIM_Channel_1 : TIM_Channel_3;
	const uint16_t ch_low = forward ? TIM_Channel_3 : TIM_Channel_1;

#ifdef HW_HAS_DRV8313
	ENABLE_BR1();
	DISABLE_BR2();
	ENABLE_BR3();
#endif

	TIM_SelectOCxM(TIM1, TIM_Channel_2, TIM_OCMode_Inactive);
	TIM_CCxCmd(TIM1, TIM_Channel_2, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_2, TIM_CCxN_Disable);

	TIM_SelectOCxM(TIM1, ch_pwm, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM1, ch_pwm, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, ch_pwm, TIM_CCxN_Enable);

	TIM_SelectOCxM(TIM1, ch_low, TIM_OCMode_Inactive);
	TIM_CCxCmd(TIM1, ch_low, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, ch_low, TIM_CCxN_Enable);

	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);
	m_bridge_forward = forward;
}

/**
 * Sets the compare value of the next PWM periods. The ADC samples in the middle of the
 * on-time, or shortly after it when the on-time is short.
 */
static void set_timer(uint32_t duty) {
	utils_sys_lock_cnt();
	m_timer.top = m_top;
	m_timer.duty = duty;
	m_timer.val_sample = duty > 1000 ? duty / 2 : duty + 800;
	m_timer.updated = false;
	update_timer_attempt();
	utils_sys_unlock_cnt();
}

/**
 * Writes the timer settings when the next update event is far enough away for all of them
 * to take effect in the same period. Otherwise the control interrupt tries again.
 */
static void update_timer_attempt(void) {
	utils_sys_lock_cnt();

	if (!m_timer.updated && TIM1->CNT > 10 && TIM1->CNT < (TIM1->ARR - 500)) {
		// Disable preload register updates
		TIM1->CR1 |= TIM_CR1_UDIS;
		TIM8->CR1 |= TIM_CR1_UDIS;

		TIM1->ARR = m_timer.top;
		TIM1->CCR1 = m_timer.duty;
		TIM1->CCR2 = m_timer.duty;
		TIM1->CCR3 = m_timer.duty;
		TIM8->CCR1 = m_timer.val_sample;

		// Enables preload register updates
		TIM1->CR1 &= ~TIM_CR1_UDIS;
		TIM8->CR1 &= ~TIM_CR1_UDIS;
		m_timer.updated = true;
	}

	utils_sys_unlock_cnt();
}

static void set_switching_frequency(float f_sw) {
	m_f_sw = f_sw;
	m_top = SYSTEM_CORE_CLOCK / (int)f_sw;
	m_bemf_alpha = ema_alpha(BEMF_FILTER_HZ, 1.0 / f_sw);
}

/**
 * The control loop, once per PWM period after the regular ADC conversions.
 */
static void adc_int_handler(void *p, uint32_t flags) {
	(void)p;
	(void)flags;

	irq_deadline_start();

	update_timer_attempt();

	timeout_feed_WDT(THREAD_MCPWM);

	float curr0 = GET_CURRENT1();
	float curr1 = GET_CURRENT2();
#ifdef HW_HAS_3_SHUNTS
	float curr2 = GET_CURRENT3();
#endif

	if (m_offset_samples < OFFSET_SAMPLES) {
		m_offset_sum[0] += curr0;
		m_offset_sum[1] += curr1;
#ifdef HW_HAS_3_SHUNTS
		m_offset_sum[2] += curr2;
#endif
		m_offset_samples++;
	}

	curr0 -= m_offset[0];
	curr1 -= m_offset[1];
	ADC_curr_raw[0] = curr0;
	ADC_curr_raw[1] = curr1;
	curr0 *= FAC_CURRENT1;
	curr1 *= FAC_CURRENT2;

#ifdef HW_HAS_3_SHUNTS
	curr2 -= m_offset[2];
	ADC_curr_raw[2] = curr2;
	curr2 *= FAC_CURRENT3;
	const float curr_ph3 = curr2;
#else
	const float curr2 = -(curr0 + curr1);
	// With two shunts the second one is on phase 3
	const float curr_ph3 = curr1;
#endif

	ADC_curr_norm_value[0] = curr0;
	ADC_curr_norm_value[1] = curr1;
	ADC_curr_norm_value[2] = curr2;

	float current = m_forward ? -curr_ph3 : -curr0;

	// Filter out outliers
	const float current_lim = m_conf->l_abs_current_max * 1.2;
	utils_truncate_number(&current, -current_lim, current_lim);

	m_current = current;
	m_curr_fir_samples[m_curr_fir_index] = current;
	uint32_t fir_idx = (m_curr_fir_index + 1) & (CURR_FIR_LEN - 1);
	m_curr_fir_index = fir_idx;
	float curr_filt = 0.0f;
	for (int i = 0; i < CURR_FIR_LEN; i++) {
		curr_filt += m_curr_fir_coeffs[i] * m_curr_fir_samples[fir_idx];
		fir_idx = (fir_idx + 1) & (CURR_FIR_LEN - 1);
	}
	m_current_filtered = curr_filt;

	const float vin_raw = (float)ADC_Value[ADC_IND_VIN_SENS];

	if (m_state == MC_STATE_RUNNING) {
		run_control(current);
		m_bemf = m_duty_now * vin_raw;
	} else {
		m_bemf = ema_next(m_bemf, (float)(ADC_V_L1 - ADC_V_L3), m_bemf_alpha);

		// Follow a coasting motor, so that a start continues at its speed and in its direction
		if (m_state == MC_STATE_OFF && vin_raw > 0.0) {
			float duty = m_bemf / vin_raw;
			utils_truncate_number(&duty, -m_conf->l_max_duty, m_conf->l_max_duty);
			m_duty_now = duty;
			m_forward = duty >= 0.0;
		}
	}

	const float dt = 1.0 / m_f_sw;

	mc_interface_mc_timer_isr(false, dt);

	if (encoder_is_configured()) {
		float pos = encoder_read_deg();
		run_pid_control_pos(dt, pos);
		pll_run(-DEG2RAD_f(pos), dt);
	}

	irq_deadline_stop();
}

/**
 * One step of the duty cycle while the motor runs: ramping or current control, then the
 * current limits.
 */
static void run_control(float current) {
	const float voltage_scale = 20.0 / GET_INPUT_VOLTAGE();
	const float f_sw_khz = m_f_sw / 1000.0;
	const float ramp_step = m_conf->m_duty_ramp_step / f_sw_khz;
	const float max_duty = m_conf->l_max_duty;
	const float min_duty = m_conf->l_min_duty;
	const float current_in = current * fabsf(m_duty_now);
	float duty = m_duty_now;

	switch (m_control_mode) {
	case CONTROL_MODE_CURRENT:
	case CONTROL_MODE_POS:
	case CONTROL_MODE_SPEED: {
		const float error = m_current_set - (m_forward ? current : -current);
		float step = error * m_conf->cc_gain * voltage_scale;
		const float start_boost = m_conf->cc_startup_boost_duty * voltage_scale;

		// Do not ramp too much
		utils_truncate_number(&step, -m_conf->cc_ramp_step_max, m_conf->cc_ramp_step_max);

		// Switching frequency correction
		step /= f_sw_khz;

		// Optionally apply startup boost
		if (fabsf(duty) < start_boost) {
			utils_step_towards(&duty, m_current_set > 0.0 ? start_boost : -start_boost, ramp_step);
		} else {
			duty += step;
		}

		utils_truncate_number(&duty, -max_duty, max_duty);

		// Below the minimum duty cycle keep the direction of the set current
		if (fabsf(duty) < min_duty) {
			if (duty < 0.0 && m_current_set > 0.0) {
				duty = min_duty;
			} else if (duty > 0.0 && m_current_set < 0.0) {
				duty = -min_duty;
			}
		}

		// The set duty cycle is in this direction, so that the motor starts again in it after
		// it has been stopped by the limits below
		m_duty_set = duty >= 0.0 ? min_duty : -min_duty;
	} break;

	case CONTROL_MODE_CURRENT_BRAKE: {
		const float error = -fabsf(m_current_set) - current;
		float step = error * m_conf->cc_gain * voltage_scale;

		// Do not ramp too much
		utils_truncate_number(&step, -m_conf->cc_ramp_step_max, m_conf->cc_ramp_step_max);

		// Switching frequency correction
		step /= f_sw_khz;

		duty += SIGN(duty) * step;
		utils_truncate_number(&duty, -max_duty, max_duty);

		// Full brake below the minimum duty cycle
		if (fabsf(duty) < min_duty) {
			duty = 0.0;
			m_duty_set = 0.0;
		}
	} break;

	default:
		utils_step_towards(&duty, m_duty_set, ramp_step);
		break;
	}

	// Apply limits in priority order. A limit moves the duty cycle on its own, and the
	// step above is not used in that period.
	const float backoff = ramp_step * m_conf->m_current_backoff_gain;
	const float duty_dir_max = m_forward ? max_duty : -max_duty;
	float duty_now = m_duty_now;

	if (current > m_conf->lo_current_max) {
		utils_step_towards(&duty_now, 0.0, backoff * fabsf(current - m_conf->lo_current_max));
	} else if (current < m_conf->lo_current_min) {
		utils_step_towards(&duty_now, duty_dir_max, backoff * fabsf(current - m_conf->lo_current_min));
	} else if (current_in > m_conf->lo_in_current_max) {
		utils_step_towards(&duty_now, 0.0, backoff * fabsf(current_in - m_conf->lo_in_current_max));
	} else if (current_in < m_conf->lo_in_current_min) {
		utils_step_towards(&duty_now, duty_dir_max, backoff * fabsf(current_in - m_conf->lo_in_current_min));
	} else {
		duty_now = duty;
	}

	// When the set duty cycle is in the opposite direction, make sure that the motor
	// starts again after stopping completely
	if (fabsf(duty_now) < min_duty) {
		if (m_duty_set >= min_duty) {
			duty_now = min_duty;
		} else if (m_duty_set <= -min_duty) {
			duty_now = -min_duty;
		}
	}

	m_duty_now = duty_now;
	set_duty_ll(duty_now);
}

static void run_pid_control_speed(void) {
	static float i_term = 0.0;
	static float prev_error = 0.0;
	static float d_filter = 0.0;

	// PID is off. Return.
	if (m_control_mode != CONTROL_MODE_SPEED) {
		i_term = 0.0;
		prev_error = 0.0;
		return;
	}

	const float rpm = mcpwm_dc_get_rpm();
	const float error = m_speed_set - rpm;

	// Too low RPM set. Stop and return.
	if (fabsf(m_speed_set) < m_conf->s_pid_min_erpm) {
		i_term = 0.0;
		prev_error = error;
		mcpwm_dc_set_duty(0.0);
		return;
	}

	// Compute parameters
	const float p_term = error * m_conf->s_pid_kp * (1.0 / 20.0);
	i_term += error * (m_conf->s_pid_ki * SPEED_PID_DT) * (1.0 / 20.0);
	float d_term = (error - prev_error) * (m_conf->s_pid_kd / SPEED_PID_DT) * (1.0 / 20.0);

	// Filter D
	ema_step(&d_filter, d_term, m_conf->s_pid_kd_filter);
	d_term = d_filter;

	// I-term wind-up protection
	utils_truncate_number(&i_term, -1.0, 1.0);

	// Store previous error
	prev_error = error;

	// Calculate output
	float output = p_term + i_term + d_term;
	utils_truncate_number(&output, -1.0, 1.0);

	// Optionally disable braking
	if (!m_conf->s_pid_allow_braking) {
		if (rpm > 0.0 && output < 0.0) {
			output = 0.0;
		}

		if (rpm < 0.0 && output > 0.0) {
			output = 0.0;
		}
	}

	m_current_set = output * m_conf->lo_current_max;

	if (m_state != MC_STATE_RUNNING) {
		set_duty_hl(SIGN(output) * m_conf->l_min_duty);
	}
}

static void run_pid_control_pos(float dt, float pos_now) {
	static float i_term = 0.0;
	static float prev_error = 0.0;
	static float d_filter = 0.0;

	// PID is off. Return.
	if (m_control_mode != CONTROL_MODE_POS) {
		i_term = 0.0;
		prev_error = 0.0;
		return;
	}

	// Compute error
	const float error = utils_angle_difference(pos_now, m_pos_set);

	// Compute parameters
	const float p_term = error * m_conf->p_pid_kp;
	i_term += error * (m_conf->p_pid_ki * dt);
	float d_term = (error - prev_error) * (m_conf->p_pid_kd / dt);

	// Filter D
	ema_step(&d_filter, d_term, m_conf->p_pid_kd_filter);
	d_term = d_filter;

	// I-term wind-up protection
	utils_truncate_number(&i_term, -1.0, 1.0);

	// Store previous error
	prev_error = error;

	// Calculate output
	float output = p_term + i_term + d_term;
	utils_truncate_number(&output, -1.0, 1.0);

	m_current_set = output * m_conf->lo_current_max;
}

static void pll_run(float phase, float dt) {
	UTILS_NAN_ZERO(m_pll_phase);
	float delta_theta = phase - m_pll_phase;
	utils_norm_angle_rad(&delta_theta);
	UTILS_NAN_ZERO(m_pll_speed);
	m_pll_phase += (m_pll_speed + m_conf->foc_pll_kp * delta_theta) * dt;
	utils_norm_angle_rad((float*)&m_pll_phase);
	m_pll_speed += m_conf->foc_pll_ki * delta_theta * dt;
}

static THD_FUNCTION(speed_thread, arg) {
	(void)arg;

	chRegSetThreadName("mcpwm dc");

	while (!chThdShouldTerminateX()) {
		run_pid_control_speed();
		chThdSleepMilliseconds(1);
	}
}

#endif
