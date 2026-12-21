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

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

#include "mcpwm_foc.h"
#include "mc_interface.h"
#include "ch.h"
#include "hal.h"
#include "stm32f4xx_conf.h"
#include "digital_filter.h"
#include "ema.h"
#include "utils_math.h"
#include "utils_sys.h"
#include "ledpwm.h"
#include "terminal.h"
#include "encoder/encoder.h"
#include "encoder/encoder_cfg.h"
#include "commands.h"
#include "timeout.h"
#include "timer.h"
#include <math.h>
#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include "virtual_motor.h"
#include "foc_math.h"
#ifdef HFI_SAT_FOC
#include "foc_raw.h"
#include "hfi_foc.h"
#ifdef HW_HAS_DUAL_MOTORS
FOC_CCMRAM static hfi_foc_t m_sat[2];
#define M_SAT(m) ((m) == &m_motor_1 ? &m_sat[0] : &m_sat[1])
#else
FOC_CCMRAM static hfi_foc_t m_sat;
#define M_SAT(m) (&m_sat)
#endif
#endif

// Private variables
static volatile bool m_dccal_done = false;
static volatile bool m_init_done = false;
FOC_CCMRAM static volatile motor_all_state_t m_motor_1;
static motor_pid_state_t m_pid_1;
#ifdef HW_HAS_DUAL_MOTORS
FOC_CCMRAM static volatile motor_all_state_t m_motor_2;
static motor_pid_state_t m_pid_2;
#endif
#ifndef HFI_SAT_FOC
// Without LC-HFI, keep the legacy HFI FFT buffers in SRAM1 .bss to preserve CCM headroom.
static float m_hfi_buf_1[32];
static float m_hfi_buf_curr_1[32];
#ifdef HW_HAS_DUAL_MOTORS
static float m_hfi_buf_2[32];
static float m_hfi_buf_curr_2[32];
#endif
#endif
FOC_CCMRAM static volatile int m_isr_motor;

// Leave the interrupt path optimized for speed. The motor setup and
// secondary helpers can share the size optimization of the rest of FOC.
// That goes for the helpers of the interrupt that are in RAM as well:
// RAM is short, and what they save is the calls into flash.
#ifdef HFI_SAT_FOC
#define FOC_AUX __attribute__((optimize("Os", "no-align-functions")))
#else
#define FOC_AUX
#endif

// Private functions
static void control_current(motor_all_state_t *motor, float dt);
// Keep RAM for the HFI interrupt path.
#ifndef HFI_SAT_FOC
FOC_ICODERAM
#endif
FOC_AUX static __attribute__((noinline)) void hfi_inject(motor_all_state_t *motor, float dt, float voltage_normalize);
static inline __attribute__((always_inline)) void update_valpha_vbeta(motor_all_state_t *motor,
		float mod_alpha, float mod_beta, float voltage_normalize, bool is_running);
static __attribute__((noinline)) void control_loop(motor_all_state_t *motor_now,
		bool is_second_motor, bool is_v7);
FOC_AUX static void stop_pwm_hw(motor_all_state_t *motor);

// Parts of the control loop that are rarely used. They are not inlined, so that the
// path that is used all the time stays small. That path runs from RAM, these stay in flash.
FOC_AUX static __attribute__((noinline)) void start_pwm_hw(motor_all_state_t *motor);
FOC_AUX static __attribute__((noinline)) void full_brake_hw(motor_all_state_t *motor);
FOC_AUX static __attribute__((noinline)) float control_loop_off(motor_all_state_t *motor_now, float dt,
		bool is_second_motor);
FOC_ICODERAM FOC_AUX static __attribute__((noinline)) float control_mode_other(motor_all_state_t *motor_now,
		const mc_configuration *conf_now, mc_control_mode control_mode, float dt, float iq_set_tmp);
FOC_AUX static __attribute__((noinline)) float sensor_mode_other(motor_all_state_t *motor_now,
		const mc_configuration *conf_now, float dt, float iq_set_tmp);
static __attribute__((noinline)) float sensor_openloop_assist(motor_all_state_t *motor_now,
		const mc_configuration *conf_now, float iq_set_tmp);
FOC_AUX static __attribute__((noinline)) void read_encoder_phase_other(motor_all_state_t *motor_now,
		const mc_configuration *conf_now, encoder_type_t type);
FOC_ICODERAM static __attribute__((noinline)) void update_pos_pid_div(motor_all_state_t *motor_now, float angle_now);
FOC_ICODERAM static __attribute__((noinline)) void audio_inject(motor_all_state_t *motor, float dt,
		float voltage_normalize, float s, float c);
FOC_AUX static __attribute__((noinline)) void audio_inject_cold(motor_all_state_t *motor, float dt,
		float voltage_normalize, float s, float c, bool apply_svm);
FOC_AUX static __attribute__((noinline)) void hfi_inject_v1(motor_all_state_t *motor, float hfi_voltage,
		float hfi_mod, float *mod_alpha, float *mod_beta);
FOC_AUX static void terminal_plot_hfi(int argc, const char **argv);
static void timer_update(motor_all_state_t *motor, float dt);
static void hfi_update(volatile motor_all_state_t *motor, float dt);

// Threads
enum {
	WORKER_THD_TIMER = 0,
	WORKER_THD_HFI,
	WORKER_THD_PID,
	WORKER_THD_NUM,
};
static THD_WORKING_AREA(timer_thread_wa, 512);
static THD_FUNCTION(timer_thread, arg);
static THD_WORKING_AREA(hfi_thread_wa, 512);
static THD_FUNCTION(hfi_thread, arg);
static THD_WORKING_AREA(pid_thread_wa, 256);
static THD_FUNCTION(pid_thread, arg);
static thread_t *worker_thds[WORKER_THD_NUM];

// Macros
#ifdef HW_HAS_3_SHUNTS
#define TIMER_UPDATE_DUTY_M1(duty1, duty2, duty3) TIMER_UPDATE_DUTY(TIM1, duty1, duty2, duty3)
#define TIMER_UPDATE_DUTY_M2(duty1, duty2, duty3) TIMER_UPDATE_DUTY(TIM8, duty1, duty2, duty3)
#define TIMER_UPDATE_DUTY(tim, duty1, duty2, duty3) do { \
		TIM_TypeDef *const _tim = (tim); \
		const uint32_t _cr1 = _tim->CR1; \
		_tim->CR1 = _cr1 | TIM_CR1_UDIS; \
		_tim->CCR1 = (duty1); \
		_tim->CCR2 = (duty2); \
		_tim->CCR3 = (duty3); \
		_tim->CR1 = _cr1; \
	} while (0)
#else
#define TIMER_UPDATE_DUTY_M1(duty1, duty2, duty3) TIMER_UPDATE_DUTY(TIM1, duty1, duty2, duty3)
#define TIMER_UPDATE_DUTY_M2(duty1, duty2, duty3) TIMER_UPDATE_DUTY(TIM8, duty1, duty2, duty3)
#define TIMER_UPDATE_DUTY(tim, duty1, duty2, duty3) do { \
		TIM_TypeDef *const _tim = (tim); \
		const uint32_t _cr1 = _tim->CR1; \
		_tim->CR1 = _cr1 | TIM_CR1_UDIS; \
		_tim->CCR1 = (duty1); \
		_tim->CCR2 = (duty3); \
		_tim->CCR3 = (duty2); \
		_tim->CR1 = _cr1; \
	} while (0)
#endif

#define TIMER_UPDATE_SAMP(samp) \
		TIM2->CCR2 = (samp / 2);

#define TIMER_UPDATE_SAMP_TOP_M1(samp, top) \
		TIM1->CR1 |= TIM_CR1_UDIS; \
		TIM2->CR1 |= TIM_CR1_UDIS; \
		TIM1->ARR = top; \
		TIM2->CCR2 = samp / 2; \
		TIM1->CR1 &= ~TIM_CR1_UDIS; \
		TIM2->CR1 &= ~TIM_CR1_UDIS;
#define TIMER_UPDATE_SAMP_TOP_M2(samp, top) \
		TIM8->CR1 |= TIM_CR1_UDIS; \
		TIM2->CR1 |= TIM_CR1_UDIS; \
		TIM8->ARR = top; \
		TIM2->CCR2 = samp / 2; \
		TIM8->CR1 &= ~TIM_CR1_UDIS; \
		TIM2->CR1 &= ~TIM_CR1_UDIS;

// #define M_MOTOR: For single motor compilation, expands to &m_motor_1.
// For dual motors, expands to &m_motor_1 or _2, depending on is_second_motor.
#ifdef HW_HAS_DUAL_MOTORS
#define M_MOTOR(is_second_motor) (is_second_motor ? &m_motor_2 : &m_motor_1)
#else
#define M_MOTOR(is_second_motor)  (((void)is_second_motor), &m_motor_1)
#endif

#ifdef HW_HAS_PHASE_FILTERS
static inline __attribute__((always_inline)) void phase_volts(const motor_all_state_t *motor,
		float *v_alpha, float *v_beta) {
	int32_t v0, v1, v2;
#ifdef HW_HAS_DUAL_MOTORS
#ifdef HW_HAS_3_SHUNTS
	if (&m_motor_1 != motor) {
		v0 = ADC_V_L4; v1 = ADC_V_L5; v2 = ADC_V_L6;
	} else {
		v0 = ADC_V_L1; v1 = ADC_V_L2; v2 = ADC_V_L3;
	}
#else
	if (&m_motor_1 != motor) {
		v0 = ADC_V_L4; v1 = ADC_V_L6; v2 = ADC_V_L5;
	} else {
		v0 = ADC_V_L1; v1 = ADC_V_L3; v2 = ADC_V_L2;
	}
#endif
#else
#ifdef HW_HAS_3_SHUNTS
	v0 = ADC_V_L1; v1 = ADC_V_L2; v2 = ADC_V_L3;
#else
	v0 = ADC_V_L1; v1 = ADC_V_L3; v2 = ADC_V_L2;
#endif
#endif
	const float ph_adc = ((float)(VIN_R1 + VIN_R2) / (float)VIN_R2) *
			(float)ADC_VOLTS_PH_FACTOR * (float)(V_REG / 4096.0);
	*v_alpha = (float)(2 * v0 - v1 - v2) * (ph_adc * (1.0f / 3.0f)) - motor->p_v_alpha_ofs;
	*v_beta  = (float)(v1 - v2) * (ph_adc * (float)ONE_BY_SQRT3) - motor->p_v_beta_ofs;
}
#endif

#ifdef HFI_SAT_FOC
static bool hfi_bridge_idle(const volatile motor_all_state_t *m) {
	return m->m_state == MC_STATE_OFF && m->m_pwm_mode == FOC_PWM_DISABLED &&
			!m->m_duty_next_set && !m->m_phase_override && m->m_audio.mode == MC_AUDIO_OFF;
}

static bool release_timeout_brake(volatile motor_all_state_t *m, float current) {
	// The timeout thread brakes both motors. Leave any other command
	// alone, including a brake that is still slowing a moving motor.
	if (m->m_state == MC_STATE_RUNNING && m->m_control_mode == CONTROL_MODE_CURRENT_BRAKE &&
			fabsf(m->m_iq_set) == fabsf(current) && fabsf(RADPS2RPM_f(m->m_pll_speed)) < 10.f &&
			!m->m_phase_override && m->m_audio.mode == MC_AUDIO_OFF) {
		m->m_iq_set = 0.0f;
		m->m_motor_released = true;
		return true;
	}
	return false;
}

bool mcpwm_foc_raw_release_brake(float current) {
	utils_sys_lock_cnt();
	bool released = release_timeout_brake(&m_motor_1, current);
#ifdef HW_HAS_DUAL_MOTORS
	released |= release_timeout_brake(&m_motor_2, current);
#endif
	utils_sys_unlock_cnt();
	return released;
}

motor_all_state_t *mcpwm_foc_raw_thread_motor(void) {
	if (!m_init_done) {
		return NULL;
	}
#ifdef HW_HAS_DUAL_MOTORS
	if (mc_interface_get_motor_thread() == 2) {
		return (motor_all_state_t*)&m_motor_2;
	}
#endif
	return (motor_all_state_t*)&m_motor_1;
}

motor_all_state_t *mcpwm_foc_raw_idle(void) {
	if (!m_init_done || !m_dccal_done || virtual_motor_is_connected() || !hfi_bridge_idle(&m_motor_1)) {
		return NULL;
	}
#ifdef HW_HAS_DUAL_MOTORS
	if (!hfi_bridge_idle(&m_motor_2)) {
		return NULL;
	}
	if (mc_interface_get_motor_thread() == 2) {
		return (motor_all_state_t*)&m_motor_2;
	}
#endif
	return (motor_all_state_t*)&m_motor_1;
}

const motor_all_state_t *mcpwm_foc_raw_peer(const motor_all_state_t *m) {
#ifdef HW_HAS_DUAL_MOTORS
	return (const motor_all_state_t*)(m == &m_motor_1 ? &m_motor_2 : &m_motor_1);
#else
	(void)m;
	return NULL;
#endif
}

#ifdef HW_HAS_PHASE_FILTERS
void mcpwm_foc_raw_phase_volts(const motor_all_state_t *m, float *alpha, float *beta) {
	phase_volts(m, alpha, beta);
}
#endif

void mcpwm_foc_raw_duty(const motor_all_state_t *m, uint32_t a, uint32_t b, uint32_t c) {
#ifdef HW_HAS_DUAL_MOTORS
	if (m != &m_motor_1) {
		TIMER_UPDATE_DUTY_M2(a, b, c);
		return;
	}
#else
	(void)m;
#endif
	TIMER_UPDATE_DUTY_M1(a, b, c);
#ifdef HW_HAS_DUAL_PARALLEL
	TIMER_UPDATE_DUTY_M2(a, b, c);
#endif
}

void mcpwm_foc_raw_switch(motor_all_state_t *m, bool run) {
	bool second = m != &m_motor_1;
	m->m_motor_released = !run;
	m->m_phase_override = run;
	m->m_phase_now_override = 0;
	m->m_motor_state.id_target = 0;
	m->m_motor_state.iq_target = 0;
	m->m_motor_state.vd_int = 0;
	m->m_motor_state.vq_int = 0;
	if (run) {
		m->m_control_mode = CONTROL_MODE_OPENLOOP_PHASE;
		m->m_state = MC_STATE_RUNNING;
		if (second) {
			CURRENT_FILTER_OFF_M2();
		} else {
			CURRENT_FILTER_OFF();
		}
		start_pwm_hw(m);
	} else {
		uint32_t mid = m->p_svm_top / 2;
		mcpwm_foc_stop_pwm(second);
		m->m_duty_next_set = false;
		m->m_motor_state.duty_now = 0;
		mcpwm_foc_raw_duty(m, mid, mid, mid);
		if (second) {
			CURRENT_FILTER_ON_M2();
		} else {
			CURRENT_FILTER_ON();
		}
	}
}

#endif

static void update_hfi_samples(foc_hfi_samples samples, volatile motor_all_state_t *motor) {
	utils_sys_lock_cnt();

#ifndef HFI_SAT_FOC
	// The buffers are outside of the state here
	float *buffer = motor->m_hfi.buffer;
	float *buffer_current = motor->m_hfi.buffer_current;
	memset(buffer, 0, sizeof(m_hfi_buf_1));
	memset(buffer_current, 0, sizeof(m_hfi_buf_curr_1));
	memset((void*)&motor->m_hfi, 0, sizeof(motor->m_hfi));
	motor->m_hfi.buffer = buffer;
	motor->m_hfi.buffer_current = buffer_current;
#else
	memset((void*)&motor->m_hfi, 0, sizeof(motor->m_hfi));
#endif
	switch (samples) {
	case HFI_SAMPLES_8:
		motor->m_hfi.samples = 8;
		motor->m_hfi.table_fact = 4;
		motor->m_hfi.fft_bin0_func = utils_fft8_bin0;
		motor->m_hfi.fft_bin1_func = utils_fft8_bin1;
		motor->m_hfi.fft_bin2_func = utils_fft8_bin2;
		break;

	case HFI_SAMPLES_16:
		motor->m_hfi.samples = 16;
		motor->m_hfi.table_fact = 2;
		motor->m_hfi.fft_bin0_func = utils_fft16_bin0;
		motor->m_hfi.fft_bin1_func = utils_fft16_bin1;
		motor->m_hfi.fft_bin2_func = utils_fft16_bin2;
		break;

	case HFI_SAMPLES_32:
		motor->m_hfi.samples = 32;
		motor->m_hfi.table_fact = 1;
		motor->m_hfi.fft_bin0_func = utils_fft32_bin0;
		motor->m_hfi.fft_bin1_func = utils_fft32_bin1;
		motor->m_hfi.fft_bin2_func = utils_fft32_bin2;
		break;
	}

	utils_sys_unlock_cnt();
}

#pragma GCC push_options
#pragma GCC optimize ("Os")

static void timer_reinit(int f_zv) {
	utils_sys_lock_cnt();

	TIM_DeInit(TIM1);
	TIM_DeInit(TIM8);
	TIM_DeInit(TIM2);

	TIM_TimeBaseInitTypeDef TIM_TimeBaseStructure;
	TIM_OCInitTypeDef TIM_OCInitStructure;
	TIM_BDTRInitTypeDef TIM_BDTRInitStructure;

	TIM1->CNT = 0;
	TIM2->CNT = 0;
	TIM8->CNT = 0;

	RCC_APB2PeriphClockCmd(RCC_APB2Periph_TIM1, ENABLE);
	RCC_APB2PeriphClockCmd(RCC_APB2Periph_TIM8, ENABLE);

	const uint32_t tim_top = (uint32_t)(SYSTEM_CORE_CLOCK / f_zv);
	TIM_TimeBaseStructure.TIM_Prescaler = 0;
	TIM_TimeBaseStructure.TIM_CounterMode = TIM_CounterMode_CenterAligned1;
	TIM_TimeBaseStructure.TIM_Period = tim_top;
	TIM_TimeBaseStructure.TIM_ClockDivision = 0;
	TIM_TimeBaseStructure.TIM_RepetitionCounter = 0;

	TIM_TimeBaseInit(TIM1, &TIM_TimeBaseStructure);
	TIM_TimeBaseInit(TIM8, &TIM_TimeBaseStructure);

	foc_precalc_svm((motor_all_state_t*)&m_motor_1, tim_top);
#ifdef HW_HAS_DUAL_MOTORS
	foc_precalc_svm((motor_all_state_t*)&m_motor_2, tim_top);
#endif

	TIM_OCInitStructure.TIM_OCMode = TIM_OCMode_PWM1;
	TIM_OCInitStructure.TIM_OutputState = TIM_OutputState_Enable;
	TIM_OCInitStructure.TIM_OutputNState = TIM_OutputNState_Enable;
	TIM_OCInitStructure.TIM_Pulse = TIM1->ARR / 2;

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
	TIM_OC4Init(TIM1, &TIM_OCInitStructure);

	TIM_OC1PreloadConfig(TIM1, TIM_OCPreload_Enable);
	TIM_OC2PreloadConfig(TIM1, TIM_OCPreload_Enable);
	TIM_OC3PreloadConfig(TIM1, TIM_OCPreload_Enable);
	TIM_OC4PreloadConfig(TIM1, TIM_OCPreload_Enable);

	TIM_OC1Init(TIM8, &TIM_OCInitStructure);
	TIM_OC2Init(TIM8, &TIM_OCInitStructure);
	TIM_OC3Init(TIM8, &TIM_OCInitStructure);
	TIM_OC4Init(TIM8, &TIM_OCInitStructure);

	TIM_OC1PreloadConfig(TIM8, TIM_OCPreload_Enable);
	TIM_OC2PreloadConfig(TIM8, TIM_OCPreload_Enable);
	TIM_OC3PreloadConfig(TIM8, TIM_OCPreload_Enable);
	TIM_OC4PreloadConfig(TIM8, TIM_OCPreload_Enable);

	// Automatic Output enable, Break, dead time and lock configuration
	TIM_BDTRInitStructure.TIM_OSSRState = TIM_OSSRState_Enable;
	TIM_BDTRInitStructure.TIM_OSSIState = TIM_OSSIState_Enable;
	TIM_BDTRInitStructure.TIM_LOCKLevel = TIM_LOCKLevel_OFF;
	TIM_BDTRInitStructure.TIM_DeadTime =  conf_general_calculate_deadtime(HW_DEAD_TIME_NSEC, SYSTEM_CORE_CLOCK);
	TIM_BDTRInitStructure.TIM_AutomaticOutput = TIM_AutomaticOutput_Disable;

#ifdef HW_USE_BRK
	// Enable BRK function. Hardware will asynchronously stop any PWM activity upon an
	// external fault signal. PWM outputs remain disabled until MCU is reset.
	// software will catch the BRK flag to report the fault code
	TIM_BDTRInitStructure.TIM_Break = TIM_Break_Enable;
	#ifdef BRK_HIGH
	TIM_BDTRInitStructure.TIM_BreakPolarity = TIM_BreakPolarity_High;
	#else
	TIM_BDTRInitStructure.TIM_BreakPolarity = TIM_BreakPolarity_Low;
	#endif
	
#else
	TIM_BDTRInitStructure.TIM_Break = TIM_Break_Disable;
	#ifdef BRK_HIGH
	TIM_BDTRInitStructure.TIM_BreakPolarity = TIM_BreakPolarity_Low;
	#else
	TIM_BDTRInitStructure.TIM_BreakPolarity = TIM_BreakPolarity_High;
	#endif
#endif

	TIM_BDTRConfig(TIM1, &TIM_BDTRInitStructure);
	TIM_CCPreloadControl(TIM1, ENABLE);
	TIM_ARRPreloadConfig(TIM1, ENABLE);

	TIM_BDTRConfig(TIM8, &TIM_BDTRInitStructure);
	TIM_CCPreloadControl(TIM8, ENABLE);
	TIM_ARRPreloadConfig(TIM8, ENABLE);

	RCC_APB1PeriphClockCmd(RCC_APB1Periph_TIM2, ENABLE);

	TIM_TimeBaseStructure.TIM_Prescaler = 0;
	TIM_TimeBaseStructure.TIM_CounterMode = TIM_CounterMode_Up;
	TIM_TimeBaseStructure.TIM_Period = 0xFFFF;
	TIM_TimeBaseStructure.TIM_ClockDivision = 0;
	TIM_TimeBaseStructure.TIM_RepetitionCounter = 0;
	TIM_TimeBaseInit(TIM2, &TIM_TimeBaseStructure);

	TIM_OCInitStructure.TIM_OCMode = TIM_OCMode_PWM1;
	TIM_OCInitStructure.TIM_OutputState = TIM_OutputState_Enable;
	TIM_OCInitStructure.TIM_Pulse = 250;
	TIM_OCInitStructure.TIM_OCPolarity = TIM_OCPolarity_High;
	TIM_OCInitStructure.TIM_OCNPolarity = TIM_OCNPolarity_High;
	TIM_OCInitStructure.TIM_OCIdleState = TIM_OCIdleState_Set;
	TIM_OCInitStructure.TIM_OCNIdleState = TIM_OCNIdleState_Set;
	TIM_OC1Init(TIM2, &TIM_OCInitStructure);
	TIM_OC1PreloadConfig(TIM2, TIM_OCPreload_Enable);
	TIM_OC2Init(TIM2, &TIM_OCInitStructure);
	TIM_OC2PreloadConfig(TIM2, TIM_OCPreload_Enable);
	TIM_OC3Init(TIM2, &TIM_OCInitStructure);
	TIM_OC3PreloadConfig(TIM2, TIM_OCPreload_Enable);

	TIM_ARRPreloadConfig(TIM2, ENABLE);
	TIM_CCPreloadControl(TIM2, ENABLE);

	// PWM outputs have to be enabled in order to trigger ADC on CCx
	TIM_CtrlPWMOutputs(TIM2, ENABLE);

#if defined HW_HAS_DUAL_MOTORS || defined HW_HAS_DUAL_PARALLEL
	// See: https://www.cnblogs.com/shangdawei/p/4758988.html
	TIM_SelectOutputTrigger(TIM1, TIM_TRGOSource_Enable);
	TIM_SelectMasterSlaveMode(TIM1, TIM_MasterSlaveMode_Enable);
	TIM_SelectInputTrigger(TIM8, TIM_TS_ITR0);
	TIM_SelectSlaveMode(TIM8, TIM_SlaveMode_Trigger);
	TIM_SelectOutputTrigger(TIM8, TIM_TRGOSource_Enable);
	TIM_SelectOutputTrigger(TIM8, TIM_TRGOSource_Update);
	TIM_SelectInputTrigger(TIM2, TIM_TS_ITR1);
	TIM_SelectSlaveMode(TIM2, TIM_SlaveMode_Reset);
#else
	TIM_SelectOutputTrigger(TIM1, TIM_TRGOSource_Update);
	TIM_SelectMasterSlaveMode(TIM1, TIM_MasterSlaveMode_Enable);
	TIM_SelectInputTrigger(TIM2, TIM_TS_ITR0);
	TIM_SelectSlaveMode(TIM2, TIM_SlaveMode_Reset);
#endif

#ifdef HW_HAS_DUAL_MOTORS
	TIM8->CNT = TIM1->ARR;
#else
	TIM8->CNT = 0;
#endif
	TIM1->CNT = 0;
	TIM_Cmd(TIM1, ENABLE);
	TIM_Cmd(TIM2, ENABLE);

	// Prevent all low side FETs from switching on
	stop_pwm_hw((motor_all_state_t*)&m_motor_1);
#ifdef HW_HAS_DUAL_MOTORS
	stop_pwm_hw((motor_all_state_t*)&m_motor_2);
#endif

	TIM_CtrlPWMOutputs(TIM1, ENABLE);
	TIM_CtrlPWMOutputs(TIM8, ENABLE);

	TIMER_UPDATE_SAMP(MCPWM_FOC_CURRENT_SAMP_OFFSET);

	// Enable CC2 interrupt, which will be fired in V0 and V7
	TIM_ITConfig(TIM2, TIM_IT_CC2, ENABLE);
	utils_sys_unlock_cnt();

	nvicEnableVector(TIM2_IRQn, 6);
}

#ifdef HW_HAS_DUAL_MOTORS
static float m_audio_freq[2][MC_AUDIO_CHANNELS];
static inline int audio_motor_idx(const volatile mc_audio_state *s) {
	return s == &m_motor_2.m_audio ? 1 : 0;
}
#else
static float m_audio_freq[1][MC_AUDIO_CHANNELS];
static inline int audio_motor_idx(const volatile mc_audio_state *s) {
	(void)s;
	return 0;
}
#endif

static void audio_update_fast_mode(volatile mc_audio_state *s) {
	if (s->mode == MC_AUDIO_TABLE && (s->active_mask & (uint8_t)~s->fast_pow2_mask) == 0u) {
		if (s->active_mask == 0x0Fu &&
				s->ch[1].table == s->ch[0].table && s->ch[2].table == s->ch[0].table && s->ch[3].table == s->ch[0].table &&
				s->ch[1].shift == s->ch[0].shift && s->ch[2].shift == s->ch[0].shift && s->ch[3].shift == s->ch[0].shift) {
			s->fast_mode = 3u;
		} else {
			s->fast_mode = (s->active_mask == 0x0Fu) ? 2u : 1u;
		}
	} else {
		s->fast_mode = 0u;
	}
}

static void init_audio_state(volatile mc_audio_state *s) {
	memset((void*)s, 0, sizeof(mc_audio_state));

	const int midx = audio_motor_idx(s);
	s->mode = MC_AUDIO_OFF;
	s->active_mask = 0;
	s->fast_pow2_mask = (1u << MC_AUDIO_CHANNELS) - 1u;
	s->fast_mode = 0;
	s->last_dt = 0.0f;
	for (int i = 0;i < MC_AUDIO_CHANNELS;i++) {
		s->ch[i].table = utils_tab_sin_32_1;
		s->ch[i].pos = 0;
		s->ch[i].step = 0;
		s->ch[i].len = 32;
		s->ch[i].shift = 27;
		s->ch[i].voltage = 0.0f;
		m_audio_freq[midx][i] = 1000.0f;
	}
}

void mcpwm_foc_init(mc_configuration *conf_m1, mc_configuration *conf_m2) {
	m_init_done = false;
	utils_sys_stop_threads(worker_thds, WORKER_THD_NUM);

	utils_sys_lock_cnt();

#ifndef HW_HAS_DUAL_MOTORS
	(void)conf_m2;
#elif defined(HFI_SAT_FOC)
	// Older records can disagree. Both timers use motor 1's period.
	conf_m2->foc_f_zv = conf_m1->foc_f_zv;
#endif

	memset((void*)&m_motor_1, 0, sizeof(motor_all_state_t));
	memset(&m_pid_1, 0, sizeof(m_pid_1));
	m_motor_1.m_pid = &m_pid_1;
#ifdef HFI_SAT_FOC
	hfi_foc_reset(M_SAT(&m_motor_1));
	M_SAT(&m_motor_1)->step = FAC_CURRENT1;
#endif
	m_isr_motor = 0;

	m_motor_1.m_conf = conf_m1;
#ifndef HFI_SAT_FOC
	m_motor_1.m_hfi.buffer = m_hfi_buf_1;
	m_motor_1.m_hfi.buffer_current = m_hfi_buf_curr_1;
#endif
	m_motor_1.m_state = MC_STATE_OFF;
	m_motor_1.m_control_mode = CONTROL_MODE_NONE;
	m_motor_1.m_hall_dt_diff_last = 1.0;
	m_motor_1.m_hall_dt_diff_now = 1.0;
	m_motor_1.m_hall_rad_per_sec = M_PI / 3.0;
	m_motor_1.m_ang_hall_int_prev = -1;
	foc_precalc_values((motor_all_state_t*)&m_motor_1);
	update_hfi_samples(m_motor_1.m_conf->foc_hfi_samples, &m_motor_1);
	init_audio_state(&m_motor_1.m_audio);

#ifdef HW_HAS_DUAL_MOTORS
	memset((void*)&m_motor_2, 0, sizeof(motor_all_state_t));
	memset(&m_pid_2, 0, sizeof(m_pid_2));
	m_motor_2.m_pid = &m_pid_2;
#ifdef HFI_SAT_FOC
	hfi_foc_reset(M_SAT(&m_motor_2));
	M_SAT(&m_motor_2)->step = FAC_CURRENT1_M2;
#endif
	m_motor_2.m_conf = conf_m2;
#ifndef HFI_SAT_FOC
	m_motor_2.m_hfi.buffer = m_hfi_buf_2;
	m_motor_2.m_hfi.buffer_current = m_hfi_buf_curr_2;
#endif
	m_motor_2.m_state = MC_STATE_OFF;
	m_motor_2.m_control_mode = CONTROL_MODE_NONE;
	m_motor_2.m_hall_dt_diff_last = 1.0;
	m_motor_2.m_hall_dt_diff_now = 1.0;
	m_motor_2.m_hall_rad_per_sec = M_PI / 3.0;
	m_motor_2.m_ang_hall_int_prev = -1;
	foc_precalc_values((motor_all_state_t*)&m_motor_2);
	update_hfi_samples(m_motor_2.m_conf->foc_hfi_samples, &m_motor_2);
	init_audio_state(&m_motor_2.m_audio);
#endif

	virtual_motor_init(conf_m1);

	TIM_DeInit(TIM1);
	TIM_DeInit(TIM2);
	TIM_DeInit(TIM8);

	TIM1->CNT = 0;
	TIM2->CNT = 0;
	TIM8->CNT = 0;

	ADC_CommonInitTypeDef ADC_CommonInitStructure;
	DMA_InitTypeDef DMA_InitStructure;
	ADC_InitTypeDef ADC_InitStructure;

	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_DMA2 | RCC_AHB1Periph_GPIOA | RCC_AHB1Periph_GPIOC, ENABLE);
	RCC_APB2PeriphClockCmd(RCC_APB2Periph_ADC1 | RCC_APB2Periph_ADC2 | RCC_APB2Periph_ADC3, ENABLE);

	dmaStreamAllocate(STM32_DMA_STREAM(STM32_DMA_STREAM_ID(2, 4)),
					  5,
					  (stm32_dmaisr_t)mcpwm_foc_adc_int_handler,
					  (void *)0);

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

	// Note: The half transfer interrupt is used as we already have all current and voltage
	// samples by then and we can start processing them. Entering the interrupt earlier gives
	// more cycles to finish it and update the timer before the next zero vector. This helps
	// at higher f_zv. Only use this if the three first samples are current samples.
#if ADC_IND_CURR1 < 3 && ADC_IND_CURR2 < 3 && ADC_IND_CURR3 < 3
	DMA_ITConfig(DMA2_Stream4, DMA_IT_HT, ENABLE);
#else
	DMA_ITConfig(DMA2_Stream4, DMA_IT_TC, ENABLE);
#endif

	// Note that the ADC is running at 42MHz, which is higher than the
	// specified 36MHz in the data sheet, but it works.
	ADC_CommonInitStructure.ADC_Mode = ADC_TripleMode_RegSimult;
	ADC_CommonInitStructure.ADC_Prescaler = ADC_Prescaler_Div2;
	ADC_CommonInitStructure.ADC_DMAAccessMode = ADC_DMAAccessMode_1;
	ADC_CommonInitStructure.ADC_TwoSamplingDelay = ADC_TwoSamplingDelay_5Cycles;
	ADC_CommonInit(&ADC_CommonInitStructure);

	ADC_InitStructure.ADC_Resolution = ADC_Resolution_12b;
	ADC_InitStructure.ADC_ScanConvMode = ENABLE;
	ADC_InitStructure.ADC_ContinuousConvMode = DISABLE;
	ADC_InitStructure.ADC_ExternalTrigConvEdge = ADC_ExternalTrigConvEdge_Falling;
	ADC_InitStructure.ADC_ExternalTrigConv = ADC_ExternalTrigConv_T2_CC2;
	ADC_InitStructure.ADC_DataAlign = ADC_DataAlign_Right;
	ADC_InitStructure.ADC_NbrOfConversion = HW_ADC_NBR_CONV;

	ADC_Init(ADC1, &ADC_InitStructure);
	ADC_InitStructure.ADC_ExternalTrigConvEdge = ADC_ExternalTrigConvEdge_None;
	ADC_InitStructure.ADC_ExternalTrigConv = 0;
	ADC_Init(ADC2, &ADC_InitStructure);
	ADC_Init(ADC3, &ADC_InitStructure);

	ADC_TempSensorVrefintCmd(ENABLE);
	ADC_MultiModeDMARequestAfterLastTransferCmd(ENABLE);

	hw_setup_adc_channels();

	ADC_Cmd(ADC1, ENABLE);
	ADC_Cmd(ADC2, ENABLE);
	ADC_Cmd(ADC3, ENABLE);

	timer_reinit((int)m_motor_1.m_conf->foc_f_zv);

	stop_pwm_hw((motor_all_state_t*)&m_motor_1);
#ifdef HW_HAS_DUAL_MOTORS
	stop_pwm_hw((motor_all_state_t*)&m_motor_2);
#endif

	utils_sys_unlock_cnt();

	CURRENT_FILTER_ON();
	CURRENT_FILTER_ON_M2();
	ENABLE_GATE();
	DCCAL_OFF();
#ifdef HW_USE_ALTERNATIVE_DC_CAL
	m_dccal_done = true;
#else
	if (m_motor_1.m_conf->foc_offsets_cal_mode & (1 << 0)) {
		systime_t cal_start_time = chVTGetSystemTimeX();
		float cal_start_timeout = 10.0;

		// Wait for input voltage to rise above minimum voltage
		while (mc_interface_get_input_voltage_filtered() < m_motor_1.m_conf->l_min_vin) {
			chThdSleepMilliseconds(1);
			if (UTILS_AGE_S(cal_start_time) >= cal_start_timeout) {
				m_dccal_done = true;
				break;
			}
		}

		// Wait for input voltage to settle
		if (!m_dccal_done) {
			float v_in_last = mc_interface_get_input_voltage_filtered();
			systime_t v_in_stable_time = chVTGetSystemTimeX();
			while (UTILS_AGE_S(v_in_stable_time) < 2.0) {
				chThdSleepMilliseconds(1);

				float v_in_now = mc_interface_get_input_voltage_filtered();
				if (fabsf(v_in_now - v_in_last) > 1.5) {
					v_in_last = v_in_now;
					v_in_stable_time = chVTGetSystemTimeX();
				}

				if (UTILS_AGE_S(cal_start_time) >= cal_start_timeout) {
					m_dccal_done = true;
					break;
				}
			}
		}

		// Wait for fault codes to go away
		if (!m_dccal_done) {
			while ((mc_interface_get_fault() != FAULT_CODE_NONE) &&
					(mc_interface_get_fault() != FAULT_CODE_OVER_TEMP_MOTOR)) {

				chThdSleepMilliseconds(1);

				if (UTILS_AGE_S(cal_start_time) >= cal_start_timeout) {
					m_dccal_done = true;
					break;
				}
			}
		}

		if (!m_dccal_done) {
			m_motor_1.m_conf->foc_offsets_voltage[0] = MCCONF_FOC_OFFSETS_VOLTAGE_0;
			m_motor_1.m_conf->foc_offsets_voltage[1] = MCCONF_FOC_OFFSETS_VOLTAGE_1;
			m_motor_1.m_conf->foc_offsets_voltage[2] = MCCONF_FOC_OFFSETS_VOLTAGE_2;

			m_motor_1.m_conf->foc_offsets_voltage_undriven[0] = MCCONF_FOC_OFFSETS_VOLTAGE_UNDRIVEN_0;
			m_motor_1.m_conf->foc_offsets_voltage_undriven[1] = MCCONF_FOC_OFFSETS_VOLTAGE_UNDRIVEN_1;
			m_motor_1.m_conf->foc_offsets_voltage_undriven[2] = MCCONF_FOC_OFFSETS_VOLTAGE_UNDRIVEN_2;

			m_motor_1.m_conf->foc_offsets_current[0] = MCCONF_FOC_OFFSETS_CURRENT_0;
			m_motor_1.m_conf->foc_offsets_current[1] = MCCONF_FOC_OFFSETS_CURRENT_1;
			m_motor_1.m_conf->foc_offsets_current[2] = MCCONF_FOC_OFFSETS_CURRENT_2;

#ifdef HW_HAS_DUAL_MOTORS
			m_motor_2.m_conf->foc_offsets_voltage[0] = MCCONF_FOC_OFFSETS_VOLTAGE_0;
			m_motor_2.m_conf->foc_offsets_voltage[1] = MCCONF_FOC_OFFSETS_VOLTAGE_1;
			m_motor_2.m_conf->foc_offsets_voltage[2] = MCCONF_FOC_OFFSETS_VOLTAGE_2;

			m_motor_2.m_conf->foc_offsets_voltage_undriven[0] = MCCONF_FOC_OFFSETS_VOLTAGE_UNDRIVEN_0;
			m_motor_2.m_conf->foc_offsets_voltage_undriven[1] = MCCONF_FOC_OFFSETS_VOLTAGE_UNDRIVEN_1;
			m_motor_2.m_conf->foc_offsets_voltage_undriven[2] = MCCONF_FOC_OFFSETS_VOLTAGE_UNDRIVEN_2;

			m_motor_2.m_conf->foc_offsets_current[0] = MCCONF_FOC_OFFSETS_CURRENT_0;
			m_motor_2.m_conf->foc_offsets_current[1] = MCCONF_FOC_OFFSETS_CURRENT_1;
			m_motor_2.m_conf->foc_offsets_current[2] = MCCONF_FOC_OFFSETS_CURRENT_2;
#endif

			mcpwm_foc_dc_cal(false);
		}
	} else {
		m_dccal_done = true;
	}
#endif
	// Start threads
	worker_thds[WORKER_THD_TIMER] = chThdCreateStatic(timer_thread_wa, sizeof(timer_thread_wa), NORMALPRIO, timer_thread, NULL);
	worker_thds[WORKER_THD_HFI] = chThdCreateStatic(hfi_thread_wa, sizeof(hfi_thread_wa), NORMALPRIO, hfi_thread, NULL);
	worker_thds[WORKER_THD_PID] = chThdCreateStatic(pid_thread_wa, sizeof(pid_thread_wa), NORMALPRIO, pid_thread, NULL);

	// Check if the system has resumed from IWDG reset and generate fault if it has. This can be used to
	// tell if some frozen thread caused a watchdog reset. Note that this also will trigger after running
	// the bootloader and after the reset command.
	if (timeout_had_IWDG_reset()) {
		mc_interface_fault_stop(FAULT_CODE_BOOTING_FROM_WATCHDOG_RESET, false, false);
	}

	terminal_register_command_callback(
			"foc_plot_hfi_en",
			"Enable HFI plotting. 0: off, 1: DFT, 2: Raw",
			"[en]",
			terminal_plot_hfi);

	m_init_done = true;
}

void mcpwm_foc_deinit(void) {
	if (!m_init_done) {
		return;
	}

	m_init_done = false;

	utils_sys_stop_threads(worker_thds, WORKER_THD_NUM);

	TIM_DeInit(TIM1);
	TIM_DeInit(TIM2);
	TIM_DeInit(TIM8);
	ADC_DeInit();
	DMA_DeInit(DMA2_Stream4);
	nvicDisableVector(ADC_IRQn);
	dmaStreamRelease(STM32_DMA_STREAM(STM32_DMA_STREAM_ID(2, 4)));
}

static volatile motor_all_state_t *get_motor_now(void) {
#ifdef HW_HAS_DUAL_MOTORS
	// In the FOC interrupt the motor is known, which is the first thing that
	// mc_interface_motor_now checks. Doing that check here saves two function calls.
	const int isr_motor = m_isr_motor;
	if (isr_motor > 0) {
		return isr_motor == 1 ? &m_motor_1 : &m_motor_2;
	}

	return mc_interface_motor_now() == 1 ? &m_motor_1 : &m_motor_2;
#else
	return &m_motor_1;
#endif
}

bool mcpwm_foc_init_done(void) {
	return m_init_done;
}

// For foc_overmod_factor changes written directly to the active configuration, as foc_precalc_values
// only runs on a full reconfiguration.
void mcpwm_foc_update_duty_norm(void) {
	// m_conf is not set when FOC is not in use
	if (!m_init_done) {
		return;
	}

	foc_precalc_duty((motor_all_state_t*)get_motor_now());
}

void mcpwm_foc_set_configuration(mc_configuration *configuration) {
	motor_all_state_t *motor = (motor_all_state_t*)get_motor_now();
	motor->m_conf = configuration;
	foc_precalc_values(motor);

#ifdef HFI_SAT_FOC
	// Current limits can be updated over CAN while holding torque.
	// Stop only when the running injection no longer matches the motor.
	utils_sys_lock_cnt();
	if (!hfi_foc_reconfigure(M_SAT(motor), motor)) {
		mcpwm_foc_stop_pwm(motor != &m_motor_1);
	}
	utils_sys_unlock_cnt();
#endif

	// Below we check if anything in the configuration changed that requires stopping the motor.

	uint32_t top = SYSTEM_CORE_CLOCK / (int)configuration->foc_f_zv;
	if (TIM1->ARR != top) {
#ifdef HW_HAS_DUAL_MOTORS
		m_motor_1.m_control_mode = CONTROL_MODE_NONE;
		m_motor_1.m_state = MC_STATE_OFF;
		stop_pwm_hw((motor_all_state_t*)&m_motor_1);

		m_motor_2.m_control_mode = CONTROL_MODE_NONE;
		m_motor_2.m_state = MC_STATE_OFF;
		stop_pwm_hw((motor_all_state_t*)&m_motor_2);

		timer_reinit((int)configuration->foc_f_zv);

#ifdef HFI_SAT_FOC
		// Motor detection can change a rate in place, bypassing the
		// normal mirror in mc_interface_set_configuration.
		m_motor_1.m_conf->foc_f_zv = configuration->foc_f_zv;
		m_motor_2.m_conf->foc_f_zv = configuration->foc_f_zv;
#endif
		foc_precalc_values((motor_all_state_t*)&m_motor_1);
		foc_precalc_values((motor_all_state_t*)&m_motor_2);
#else
		get_motor_now()->m_control_mode = CONTROL_MODE_NONE;
		get_motor_now()->m_state = MC_STATE_OFF;
		stop_pwm_hw((motor_all_state_t*)get_motor_now());

		// Locked, so that the interrupt does not see the new top value with the old SVM values
		utils_sys_lock_cnt();
		TIMER_UPDATE_SAMP_TOP_M1(MCPWM_FOC_CURRENT_SAMP_OFFSET, top);
#ifdef  HW_HAS_DUAL_PARALLEL
		TIMER_UPDATE_SAMP_TOP_M2(MCPWM_FOC_CURRENT_SAMP_OFFSET, top);
#endif
		foc_precalc_svm((motor_all_state_t*)get_motor_now(), top);
		utils_sys_unlock_cnt();
#endif
	}

	if (((1 << get_motor_now()->m_conf->foc_hfi_samples) * 8) != get_motor_now()->m_hfi.samples) {
		get_motor_now()->m_control_mode = CONTROL_MODE_NONE;
		get_motor_now()->m_state = MC_STATE_OFF;
		stop_pwm_hw((motor_all_state_t*)get_motor_now());
		update_hfi_samples(get_motor_now()->m_conf->foc_hfi_samples, get_motor_now());
	}

	virtual_motor_set_configuration(configuration);
}

mc_state mcpwm_foc_get_state(void) {
	return get_motor_now()->m_state;
}

mc_control_mode mcpwm_foc_control_mode(void) {
	return get_motor_now()->m_control_mode;
}

bool mcpwm_foc_is_dccal_done(void) {
	return m_dccal_done;
}

/**
 * Get the current motor used in the mcpwm ISR. This is only tracked on
 * hardware with two motors or two parallel power stages.
 *
 * @return
 * 0: Not in ISR, or hardware with one motor
 * 1: Motor 1
 * 2: Motor 2
 */
int mcpwm_foc_isr_motor(void) {
	return m_isr_motor;
}

/**
 * Switch off all FETs.
 */
void mcpwm_foc_stop_pwm(bool is_second_motor) {
	motor_all_state_t *motor = (motor_all_state_t*)M_MOTOR(is_second_motor);

	motor->m_control_mode = CONTROL_MODE_NONE;
	motor->m_state = MC_STATE_OFF;
	stop_pwm_hw(motor);
}

/**
 * Short all phases with the low-side FETs, for faults where switching them off would charge the input
 * through the body diodes at high speed. They stay shorted until the back-EMF is below the input voltage
 * or the motor is driven again, and mc_interface holds the fault until then unless m_fault_short_release
 * is set for it. Switches all FETs off instead when the current could reach the absolute current limit.
 * The short-circuit current approaches lambda / Ld and peaked at 1.7 times that in simulation when the
 * short starts from zero current. The current at the fault adds to that, and it is large in regenerative
 * braking, where the over voltage fault happens.
 */
void mcpwm_foc_short_phases(bool is_second_motor) {
	motor_all_state_t *motor = (motor_all_state_t*)M_MOTOR(is_second_motor);
	const mc_configuration *conf = motor->m_conf;

	if (2.0 * conf->foc_motor_flux_linkage + motor->m_motor_state.i_abs_filter * motor->p_ld >
			conf->l_abs_current_max * motor->p_ld) {
		mcpwm_foc_stop_pwm(is_second_motor);
		return;
	}

	// From a thread, so that the control loop does not run between the timers of parallel bridges
	utils_sys_lock_cnt();
	motor->m_control_mode = CONTROL_MODE_NONE;
	motor->m_state = MC_STATE_OFF;
	full_brake_hw(motor);
	utils_sys_unlock_cnt();
}

static void start_motor_if_needed(volatile motor_all_state_t *motor) {
	if (motor->m_state != MC_STATE_RUNNING) {
		motor->m_motor_released = false;
		motor->m_state = MC_STATE_RUNNING;
	}
}

static void start_motor_for_current(volatile motor_all_state_t *motor, float current) {
	if (fabsf(current) < motor->m_conf->cc_min_current) {
		return;
	}
	start_motor_if_needed(motor);
}

/**
 * Use duty cycle control. Absolute values less than MCPWM_MIN_DUTY_CYCLE will
 * stop the motor.
 *
 * @param dutyCycle
 * The duty cycle to use
 */
void mcpwm_foc_set_duty(float dutyCycle) {
	volatile motor_all_state_t *motor = get_motor_now();
	motor->m_control_mode = CONTROL_MODE_DUTY;
	motor->m_duty_cycle_set = dutyCycle;

	start_motor_if_needed(motor);
}

/**
 * Use duty cycle control. Absolute values less than MCPWM_MIN_DUTY_CYCLE will
 * stop the motor.
 *
 * WARNING: This function does not use ramping. A too large step with a large motor
 * can destroy hardware.
 *
 * @param dutyCycle
 * The duty cycle to use.
 */
void mcpwm_foc_set_duty_noramp(float dutyCycle) {
	// TODO: Actually do this without ramping
	mcpwm_foc_set_duty(dutyCycle);
}

/**
 * Use PID rpm control. Note that this value has to be multiplied by half of
 * the number of motor poles.
 *
 * @param rpm
 * The electrical RPM goal value to use.
 */
void mcpwm_foc_set_pid_speed(float rpm) {
	volatile motor_all_state_t *motor = get_motor_now();

	if (motor->m_conf->s_pid_ramp_erpms_s > 0.0 ) {
		if (motor->m_control_mode != CONTROL_MODE_SPEED ||
				motor->m_state != MC_STATE_RUNNING) {
			motor->m_speed_pid_set_rpm = mcpwm_foc_get_rpm();
		}
	} else {
		motor->m_speed_pid_set_rpm = rpm;
	}

	if (motor->m_pid) {
		motor->m_pid->m_speed_command_rpm = rpm;
	}
	motor->m_control_mode = CONTROL_MODE_SPEED;

	if (motor->m_state != MC_STATE_RUNNING &&
			fabsf(rpm) >= motor->m_conf->s_pid_min_erpm) {
		motor->m_motor_released = false;
		motor->m_state = MC_STATE_RUNNING;
	}
}

/**
 * Use PID position control. Note that this only works when encoder support
 * is enabled.
 *
 * @param pos
 * The desired position of the motor in degrees.

 */
void mcpwm_foc_set_pid_pos(float pos) {
	volatile motor_all_state_t *motor = get_motor_now();
	motor->m_control_mode = CONTROL_MODE_POS;
	if (motor->m_pid) {
		motor->m_pid->m_pos_pid_set = pos;
	}

	start_motor_if_needed(motor);
}

/**
 * Use current control and specify a goal current to use. The sign determines
 * the direction of the torque. Absolute values less than
 * conf->cc_min_current will release the motor.
 *
 * @param current
 * The current to use.
 */
void mcpwm_foc_set_current(float current) {
	volatile motor_all_state_t *motor = get_motor_now();

	motor->m_control_mode = CONTROL_MODE_CURRENT;
	motor->m_iq_set = current;
	motor->m_id_set = 0;
	
	if (fabsf(current) < motor->m_conf->cc_min_current) {
		return;
	}

	if (motor->m_state != MC_STATE_RUNNING) {
		motor->m_motor_released = false;
		motor->m_state = MC_STATE_RUNNING;
	}
}

void mcpwm_foc_release_motor(void) {
	get_motor_now()->m_control_mode = CONTROL_MODE_CURRENT;
	get_motor_now()->m_iq_set = 0.0;
	get_motor_now()->m_id_set = 0.0;
	get_motor_now()->m_motor_released = true;
}

/**
 * Brake the motor with a desired current. Absolute values less than
 * conf->cc_min_current will release the motor.
 *
 * @param current
 * The current to use. Positive and negative values give the same effect.
 */
void mcpwm_foc_set_brake_current(float current) {
	volatile motor_all_state_t *motor = get_motor_now();
	motor->m_control_mode = CONTROL_MODE_CURRENT_BRAKE;
	motor->m_iq_set = current;

	start_motor_for_current(motor, current);
}

/**
 * Apply a fixed static current vector in open loop to emulate an electric
 * handbrake.
 *
 * @param current
 * The brake current to use.
 */
void mcpwm_foc_set_handbrake(float current) {
	volatile motor_all_state_t *motor = get_motor_now();
	motor->m_control_mode = CONTROL_MODE_HANDBRAKE;
	motor->m_iq_set = current;

	start_motor_for_current(motor, current);
}

static float clamp_openloop_current(const mc_configuration *conf, float current) {
	const float limit = conf->l_current_max * conf->l_current_max_scale;
	utils_truncate_number(&current, -limit, limit);
	return current;
}

/**
 * Produce an openloop rotating current.
 *
 * @param current
 * The current to use.
 *
 * @param rpm
 * The RPM to use.
 *
 */
void mcpwm_foc_set_openloop_current(float current, float rpm) {
	volatile motor_all_state_t *motor = get_motor_now();
	current = clamp_openloop_current(motor->m_conf, current);

	motor->m_control_mode = CONTROL_MODE_OPENLOOP;
	motor->m_iq_set = current;
	motor->m_openloop_speed = RPM2RADPS_f(rpm);

	start_motor_for_current(motor, current);
}

/**
 * Produce an openloop current at a fixed phase.
 *
 * @param current
 * The current to use.
 *
 * @param phase
 * The phase to use in degrees, range [0.0 360.0]
 */
void mcpwm_foc_set_openloop_phase(float current, float phase) {
	volatile motor_all_state_t *motor = get_motor_now();
	current = clamp_openloop_current(motor->m_conf, current);

	motor->m_control_mode = CONTROL_MODE_OPENLOOP_PHASE;
	motor->m_id_set = current;
	motor->m_iq_set = 0;

	motor->m_openloop_phase = DEG2RAD_f(phase);
	utils_norm_angle_rad((float*)&motor->m_openloop_phase);

	start_motor_for_current(motor, current);
}

/**
 * Change the current and phase of a running open loop phase command, such as for a current profile that
 * steps every control cycle from the PWM callback. Unlike mcpwm_foc_set_openloop_phase this never starts
 * the motor: it does nothing unless the motor already runs in that mode, so that a fault or a release in
 * between stays. It only writes the set values, so it can be called from the control loop interrupt.
 * Currents below cc_min_current release the motor as usual, unless the current off delay is set.
 *
 * @param current
 * The current to use.
 *
 * @param phase
 * The phase to use in degrees
 */
void mcpwm_foc_update_openloop_phase(float current, float phase) {
	volatile motor_all_state_t *motor = get_motor_now();

	if (motor->m_state != MC_STATE_RUNNING || motor->m_control_mode != CONTROL_MODE_OPENLOOP_PHASE) {
		return;
	}

	const float i_max = motor->m_conf->l_current_max * motor->m_conf->l_current_max_scale;
	utils_truncate_number(&current, -i_max, i_max);

	float phase_rad = DEG2RAD_f(phase);
	utils_norm_angle_rad(&phase_rad);

	motor->m_id_set = current;
	motor->m_openloop_phase = phase_rad;
}

/**
 * Get current offsets,
 * this is used by the virtual motor to save the current offsets,
 * when it is connected
 */
void mcpwm_foc_get_current_offsets(
		volatile float *curr0_offset,
		volatile float *curr1_offset,
		volatile float *curr2_offset,
		bool is_second_motor) {
	volatile motor_all_state_t *motor = M_MOTOR(is_second_motor);
	*curr0_offset = motor->m_conf->foc_offsets_current[0];
	*curr1_offset = motor->m_conf->foc_offsets_current[1];
	*curr2_offset = motor->m_conf->foc_offsets_current[2];
}

/**
 * Set current offsets values,
 * this is used by the virtual motor to set the previously saved offsets back,
 * when it is disconnected
 */
void mcpwm_foc_set_current_offsets(volatile float curr0_offset,
								   volatile float curr1_offset,
								   volatile float curr2_offset) {
	get_motor_now()->m_conf->foc_offsets_current[0] = curr0_offset;
	get_motor_now()->m_conf->foc_offsets_current[1] = curr1_offset;
	get_motor_now()->m_conf->foc_offsets_current[2] = curr2_offset;
}

void mcpwm_foc_get_voltage_offsets(
		float *v0_offset,
		float *v1_offset,
		float *v2_offset,
		bool is_second_motor) {
	volatile motor_all_state_t *motor = M_MOTOR(is_second_motor);
	*v0_offset = motor->m_conf->foc_offsets_voltage[0];
	*v1_offset = motor->m_conf->foc_offsets_voltage[1];
	*v2_offset = motor->m_conf->foc_offsets_voltage[2];
}

void mcpwm_foc_get_voltage_offsets_undriven(
		float *v0_offset,
		float *v1_offset,
		float *v2_offset,
		bool is_second_motor) {
	volatile motor_all_state_t *motor = M_MOTOR(is_second_motor);
	*v0_offset = motor->m_conf->foc_offsets_voltage_undriven[0];
	*v1_offset = motor->m_conf->foc_offsets_voltage_undriven[1];
	*v2_offset = motor->m_conf->foc_offsets_voltage_undriven[2];
}

void mcpwm_foc_get_currents_adc(
		float *ph0,
		float *ph1,
		float *ph2,
		bool is_second_motor) {
	volatile motor_all_state_t *motor = M_MOTOR(is_second_motor);
	*ph0 = motor->m_currents_adc[0];
	*ph1 = motor->m_currents_adc[1];
	*ph2 = motor->m_currents_adc[2];
}

/**
 * Produce an openloop rotating voltage.
 *
 * @param dutyCycle
 * The duty cycle to use.
 *
 * @param rpm
 * The RPM to use.
 */
void mcpwm_foc_set_openloop_duty(float dutyCycle, float rpm) {
	volatile motor_all_state_t *motor = get_motor_now();
	motor->m_control_mode = CONTROL_MODE_OPENLOOP_DUTY;
	motor->m_duty_cycle_set = dutyCycle;
	motor->m_openloop_speed = RPM2RADPS_f(rpm);

	start_motor_if_needed(motor);
}

/**
 * Produce an openloop voltage at a fixed phase.
 *
 * @param dutyCycle
 * The duty cycle to use.
 *
 * @param phase
 * The phase to use in degrees, range [0.0 360.0]
 */
void mcpwm_foc_set_openloop_duty_phase(float dutyCycle, float phase) {
	volatile motor_all_state_t *motor = get_motor_now();
	motor->m_control_mode = CONTROL_MODE_OPENLOOP_DUTY_PHASE;
	motor->m_duty_cycle_set = dutyCycle;
	motor->m_openloop_phase = DEG2RAD_f(phase);
	utils_norm_angle_rad((float*)&motor->m_openloop_phase);

	start_motor_if_needed(motor);
}

void mcpwm_foc_set_fw_override(float current) {
	get_motor_now()->m_i_fw_override = current;
}

/**
 * Set the d axis current directly, in place of MTPA and field weakening, so that native libraries can
 * measure the motor at any current angle. The q axis current is set as usual, e.g. with
 * mc_interface_set_current, and the current limits still apply. Stays until disabled.
 */
void mcpwm_foc_set_id_override(bool enabled, float id) {
	volatile motor_all_state_t *motor = get_motor_now();
	motor->m_id_override = id;
	motor->m_id_override_en = enabled;
}

float mcpwm_foc_get_duty_cycle_set(void) {
	return get_motor_now()->m_duty_cycle_set;
}

float mcpwm_foc_get_duty_cycle_now(void) {
	return get_motor_now()->m_motor_state.duty_now;
}

float mcpwm_foc_get_duty_cycle_abs_filter(void) {
	return get_motor_now()->m_duty_abs_filtered;
}

float mcpwm_foc_get_pid_speed_set(void) {
	const motor_pid_state_t *pid = get_motor_now()->m_pid;
	return pid ? pid->m_speed_command_rpm : 0.0f;
}

float mcpwm_foc_get_pid_pos_set(void) {
	const motor_pid_state_t *pid = get_motor_now()->m_pid;
	return pid ? pid->m_pos_pid_set : 0.0f;
}

float mcpwm_foc_get_pid_pos_now(void) {
	return get_motor_now()->m_pos_pid_now;
}

/**
 * Get the current switching frequency.
 *
 * @return
 * The switching frequency in Hz.
 */
float mcpwm_foc_get_switching_frequency_now(void) {
	return get_motor_now()->m_conf->foc_f_zv;
}

/**
 * Get the current sampling frequency.
 *
 * @return
 * The sampling frequency in Hz.
 */
float mcpwm_foc_get_sampling_frequency_now(void) {
#ifdef HW_HAS_PHASE_SHUNTS
	if (get_motor_now()->m_conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		return get_motor_now()->m_conf->foc_f_zv;
	} else {
		return get_motor_now()->m_conf->foc_f_zv * 0.5;
	}
#else
	return get_motor_now()->m_conf->foc_f_zv * 0.5;
#endif
}

/**
 * Returns Ts used for virtual motor sync
 */
float mcpwm_foc_get_ts(void) {
#ifdef HW_HAS_PHASE_SHUNTS
	if (get_motor_now()->m_conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		return (1.0 / get_motor_now()->m_conf->foc_f_zv) ;
	} else {
		return (1.0 / (get_motor_now()->m_conf->foc_f_zv / 2.0));
	}
#else
	return (1.0 / get_motor_now()->m_conf->foc_f_zv) ;
#endif
}

bool mcpwm_foc_is_using_encoder(void) {
	return get_motor_now()->m_using_encoder;
}

void mcpwm_foc_get_observer_state(float *x1, float *x2) {
	volatile motor_all_state_t *motor = get_motor_now();
	*x1 = motor->m_observer_state.x1;
	*x2 = motor->m_observer_state.x2;
}

/**
 * Set current off delay. Prevent the current controller from switching off modulation
 * for target currents < cc_min_current for this amount of time.
 */
void mcpwm_foc_set_current_off_delay(float delay_sec) {
	if (get_motor_now()->m_current_off_delay < delay_sec) {
		get_motor_now()->m_current_off_delay = delay_sec;
	}
}

float mcpwm_foc_get_tot_current_motor(bool is_second_motor) {
	volatile motor_all_state_t *motor = M_MOTOR(is_second_motor);
	return SIGN(motor->m_motor_state.i_bus) * motor->m_motor_state.i_abs;
}

float mcpwm_foc_get_tot_current_filtered_motor(bool is_second_motor) {
	volatile motor_all_state_t *motor = M_MOTOR(is_second_motor);
	return SIGN(motor->m_motor_state.i_bus) * motor->m_motor_state.i_abs_filter;
}

float mcpwm_foc_get_tot_current_in_motor(bool is_second_motor) {
	return M_MOTOR(is_second_motor)->m_motor_state.i_bus;
}

float mcpwm_foc_get_tot_current_in_filtered_motor(bool is_second_motor) {
	// TODO: Filter current?
	return M_MOTOR(is_second_motor)->m_motor_state.i_bus;
}

float mcpwm_foc_get_abs_motor_current_motor(bool is_second_motor) {
	return M_MOTOR(is_second_motor)->m_motor_state.i_abs;
}

float mcpwm_foc_get_abs_motor_current_filtered_motor(bool is_second_motor) {
	return M_MOTOR(is_second_motor)->m_motor_state.i_abs_filter;
}

mc_state mcpwm_foc_get_state_motor(bool is_second_motor) {
	return M_MOTOR(is_second_motor)->m_state;
}

/**
 * The phases are shorted after a fault, see mcpwm_foc_short_phases.
 */
bool mcpwm_foc_is_shorted(bool is_second_motor) {
	volatile motor_all_state_t *motor = M_MOTOR(is_second_motor);
	return motor->m_state == MC_STATE_OFF && motor->m_pwm_mode == FOC_PWM_FULL_BRAKE;
}

/**
 * Get a pointer to the state of a motor. This is for reading several values
 * from the interrupt without one function call for each of them.
 *
 * The state is not volatile through this pointer, so it must only be read
 * in the FOC interrupt. Code that waits for the interrupt to update a
 * value has to use the other functions.
 */
const motor_all_state_t *mcpwm_foc_get_motor_state(bool is_second_motor) {
	return (const motor_all_state_t*)M_MOTOR(is_second_motor);
}

/**
 * Calculate the current RPM of the motor. This is a signed value and the sign
 * depends on the direction the motor is rotating in. Note that this value has
 * to be divided by half the number of motor poles.
 *
 * @return
 * The RPM value.
 */
float mcpwm_foc_get_rpm(void) {
	return RADPS2RPM_f(get_motor_now()->m_pll_speed);
	//	return get_motor_now()->m_speed_est_fast * RADPS2RPM_f;
}

/**
 * Same as above, but uses the fast and noisier estimator.
 */
float mcpwm_foc_get_rpm_fast(void) {
	return RADPS2RPM_f(get_motor_now()->m_speed_est_fast);
}

/**
 * Same as above, but uses the faster and noisier estimator.
 */
float mcpwm_foc_get_rpm_faster(void) {
	return RADPS2RPM_f(get_motor_now()->m_speed_est_faster);
}

bool mcpwm_foc_get_1dof_active(void) {
	return get_motor_now()->m_1dof.active;
}

/**
 * Get the motor current. The sign of this value will
 * represent whether the motor is drawing (positive) or generating
 * (negative) current. This is the q-axis current which produces torque.
 *
 * @return
 * The motor current.
 */
float mcpwm_foc_get_tot_current(void) {
	volatile motor_all_state_t *motor = get_motor_now();
	return SIGN(motor->m_motor_state.vq * motor->m_motor_state.iq) * motor->m_motor_state.i_abs;
}

/**
 * Get the filtered motor current. The sign of this value will
 * represent whether the motor is drawing (positive) or generating
 * (negative) current. This is the q-axis current which produces torque.
 *
 * @return
 * The filtered motor current.
 */
float mcpwm_foc_get_tot_current_filtered(void) {
	volatile motor_all_state_t *motor = get_motor_now();
	return SIGN(motor->m_motor_state.vq * motor->m_motor_state.iq_filter) * motor->m_motor_state.i_abs_filter;
}

/**
 * Get the magnitude of the motor current, which includes both the
 * D and Q axis.
 *
 * @return
 * The magnitude of the motor current.
 */
float mcpwm_foc_get_abs_motor_current(void) {
	return get_motor_now()->m_motor_state.i_abs;
}

/**
 * Get the magnitude of the motor current unbalance
 *
 * @return
 * The magnitude of the phase currents unbalance.
 */
float mcpwm_foc_get_abs_motor_current_unbalance(void) {
	return get_motor_now()->m_curr_unbalance * FAC_CURRENT;
}

/**
 * Get the magnitude of the motor voltage.
 *
 * @return
 * The magnitude of the motor voltage.
 */
float mcpwm_foc_get_abs_motor_voltage(void) {
	const float vd_tmp = get_motor_now()->m_motor_state.vd;
	const float vq_tmp = get_motor_now()->m_motor_state.vq;
	return NORM2_f(vd_tmp, vq_tmp);
}

/**
 * Get the filtered magnitude of the motor current, which includes both the
 * D and Q axis.
 *
 * @return
 * The magnitude of the motor current.
 */
float mcpwm_foc_get_abs_motor_current_filtered(void) {
	return get_motor_now()->m_motor_state.i_abs_filter;
}

/**
 * Get the motor current. The sign of this value represents the direction
 * in which the motor generates torque.
 *
 * @return
 * The motor current.
 */
float mcpwm_foc_get_tot_current_directional(void) {
	return get_motor_now()->m_motor_state.iq;
}

/**
 * Get the filtered motor current. The sign of this value represents the
 * direction in which the motor generates torque.
 *
 * @return
 * The filtered motor current.
 */
float mcpwm_foc_get_tot_current_directional_filtered(void) {
	return get_motor_now()->m_motor_state.iq_filter;
}

/**
 * Get the direct axis motor current.
 *
 * @return
 * The D axis current.
 */
float mcpwm_foc_get_id(void) {
	return get_motor_now()->m_motor_state.id;
}

/**
 * Get the quadrature axis motor current.
 *
 * @return
 * The Q axis current.
 */
float mcpwm_foc_get_iq(void) {
	return get_motor_now()->m_motor_state.iq;
}

float mcpwm_foc_get_id_set(void) {
	return get_motor_now()->m_id_set;
}

float mcpwm_foc_get_iq_set(void) {
	return get_motor_now()->m_iq_set;
}

float mcpwm_foc_get_id_target(void) {
	return get_motor_now()->m_motor_state.id_target;
}

float mcpwm_foc_get_iq_target(void) {
	return get_motor_now()->m_motor_state.iq_target;
}

/**
 * Get the filtered direct axis motor current.
 *
 * @return
 * The D axis current.
 */
float mcpwm_foc_get_id_filter(void) {
	return get_motor_now()->m_motor_state.id_filter;
}

/**
 * Get the filtered quadrature axis motor current.
 *
 * @return
 * The Q axis current.
 */
float mcpwm_foc_get_iq_filter(void) {
	return get_motor_now()->m_motor_state.iq_filter;
}

/**
 * Get the input current to the motor controller.
 *
 * @return
 * The input current.
 */
float mcpwm_foc_get_tot_current_in(void) {
	return get_motor_now()->m_motor_state.i_bus;
}

/**
 * Get the filtered input current to the motor controller.
 *
 * @return
 * The filtered input current.
 */
float mcpwm_foc_get_tot_current_in_filtered(void) {
	return get_motor_now()->m_motor_state.i_bus; // TODO: Calculate filtered current?
}

/**
 * Set the number of steps the motor has rotated. This number is signed and
 * becomes a negative when the motor is rotating backwards.
 *
 * @param steps
 * New number of steps will be set after this call.
 *
 * @return
 * The previous tachometer value in motor steps. The number of motor revolutions will
 * be this number divided by (3 * MOTOR_POLE_NUMBER).
 */
int mcpwm_foc_set_tachometer_value(int steps) {
	int val = get_motor_now()->m_tachometer;
	get_motor_now()->m_tachometer = steps;
	return val;
}

/**
 * Read the number of steps the motor has rotated. This number is signed and
 * will return a negative number when the motor is rotating backwards.
 *
 * @param reset
 * If true, the tachometer counter will be reset after this call.
 *
 * @return
 * The tachometer value in motor steps. The number of motor revolutions will
 * be this number divided by (3 * MOTOR_POLE_NUMBER).
 */
int mcpwm_foc_get_tachometer_value(bool reset) {
	int val = get_motor_now()->m_tachometer;

	if (reset) {
		get_motor_now()->m_tachometer = 0;
	}

	return val;
}

/**
 * Read the absolute number of steps the motor has rotated.
 *
 * @param reset
 * If true, the tachometer counter will be reset after this call.
 *
 * @return
 * The tachometer value in motor steps. The number of motor revolutions will
 * be this number divided by (3 * MOTOR_POLE_NUMBER).
 */
int mcpwm_foc_get_tachometer_abs_value(bool reset) {
	int val = get_motor_now()->m_tachometer_abs;

	if (reset) {
		get_motor_now()->m_tachometer_abs = 0;
	}

	return val;
}

float mcpwm_foc_get_phase(void) {
	float angle = RAD2DEG_f(get_motor_now()->m_motor_state.phase);
	utils_norm_angle(&angle);
	return angle;
}

float mcpwm_foc_get_phase_observer(void) {
	float angle = RAD2DEG_f(get_motor_now()->m_phase_now_observer);
	utils_norm_angle(&angle);
	return angle;
}

float mcpwm_foc_get_phase_bemf(void) {
	float phase_bemf = RAD2DEG_f(atan2f(mcpwm_foc_get_v_beta(), mcpwm_foc_get_v_alpha()));
	phase_bemf -= SIGN(get_motor_now()->m_pll_speed) * 90.0;
	utils_norm_angle(&phase_bemf);
	return phase_bemf;
}

float mcpwm_foc_get_phase_encoder(void) {
	float angle = RAD2DEG_f(get_motor_now()->m_phase_now_encoder);
	utils_norm_angle(&angle);
	return angle;
}

float mcpwm_foc_get_phase_hall(void) {
	float angle = RAD2DEG_f(get_motor_now()->m_ang_hall_rate_limited);
	utils_norm_angle(&angle);
	return angle;
}

float mcpwm_foc_get_vd(void) {
	return get_motor_now()->m_motor_state.vd;
}

float mcpwm_foc_get_vq(void) {
	return get_motor_now()->m_motor_state.vq;
}

/**
 * The d and q axis voltages that the last control cycle set, from the modulation before the dead time
 * compensation and before the filter that v_alpha and v_beta, and so vd and vq, have at low speed for the
 * observer. That filter makes the integral of vd and vq lag the flux by milliseconds at standstill. The
 * compensation takes the sign of the filtered current, which lags the current and keeps its sign at zero
 * current, so that over current triangles it added a voltage that the dead time does not take: in a
 * simulation that put the inductance at zero current up to 87 % high. The voltage that the dead time takes is
 * odd in the current, so that it cancels where a measurement has both signs of the current.
 */
float mcpwm_foc_get_vd_raw(void) {
	volatile motor_state_t *s = &get_motor_now()->m_motor_state;
	return (2.0 / 3.0) * s->v_bus * (s->phase_cos * s->mod_alpha_raw + s->phase_sin * s->mod_beta_raw);
}

float mcpwm_foc_get_vq_raw(void) {
	volatile motor_state_t *s = &get_motor_now()->m_motor_state;
	return (2.0 / 3.0) * s->v_bus * (s->phase_cos * s->mod_beta_raw - s->phase_sin * s->mod_alpha_raw);
}

float mcpwm_foc_get_mod_alpha_raw(void) {
	return get_motor_now()->m_motor_state.mod_alpha_raw;
}

float mcpwm_foc_get_mod_beta_raw(void) {
	return get_motor_now()->m_motor_state.mod_beta_raw;
}

float mcpwm_foc_get_mod_alpha_measured(void) {
	return get_motor_now()->m_motor_state.mod_alpha_measured;
}

float mcpwm_foc_get_mod_beta_measured(void) {
	return get_motor_now()->m_motor_state.mod_beta_measured;
}

float mcpwm_foc_get_v_alpha(void) {
	return get_motor_now()->m_motor_state.v_alpha;
}

float mcpwm_foc_get_v_beta(void) {
	return get_motor_now()->m_motor_state.v_beta;
}

float mcpwm_foc_get_est_lambda(void) {
	return get_motor_now()->m_observer_state.lambda_est;
}

float mcpwm_foc_get_est_res(void) {
	const motor_pid_state_t *pid = get_motor_now()->m_pid;
	return pid ? pid->m_res_est : 0.0f;
}

// NOTE: Requires the regular HFI sensor mode to run
float mcpwm_foc_get_est_ind(void) {
	float real_bin0, imag_bin0;
	float real_bin2, imag_bin2;
	get_motor_now()->m_hfi.fft_bin0_func((float*)get_motor_now()->m_hfi.buffer, &real_bin0, &imag_bin0); // real_bin0 contains the average of the inverse of the inductance
	get_motor_now()->m_hfi.fft_bin2_func((float*)get_motor_now()->m_hfi.buffer, &real_bin2, &imag_bin2); // real_bin2 (cosine) and imag_bin2 (sine) contain the magnitude of the measured 2nd harmonic. Note: dual sided and length normalized FFT, so signal magnitude is twice the bin value.
	float offset = real_bin0;
	float amplitude = NORM2_f(real_bin2, imag_bin2) * 2.0;
	float Ld_est = 1.0 / (offset + amplitude);
	float Lq_est = 1.0 / (offset - amplitude);
	return (Ld_est + Lq_est) / 2.0;
}

volatile const hfi_state_t *mcpwm_foc_get_hfi_state(void) {
	return &get_motor_now()->m_hfi;
}

/**
 * Measure encoder offset and direction.
 *
 * @param current
 * The locking open loop current for the motor.
 *
 * @param print
 * Controls logging during the detection procedure. Set to true to enable
 * logging.
 *
 * @param offset
 * The detected offset.
 *
 * @param ratio
 * The ratio between electrical and mechanical revolutions
 *
 * @param direction
 * The detected direction.
 *
 * @param inverted
 * Is set to true if the encoder reports an increase in angle in the opposite
 * direction of the motor.
 *
 * @return
 * The fault code
 */
int mcpwm_foc_encoder_detect(float current, bool print, float *offset, float *ratio, bool *inverted) {
	int fault = FAULT_CODE_NONE;
	mc_interface_lock();

	volatile motor_all_state_t *motor = get_motor_now();

	motor->m_phase_override = true;
	motor->m_id_set = current;
	motor->m_iq_set = 0.0;
	motor->m_control_mode = CONTROL_MODE_CURRENT;
	motor->m_motor_released = false;
	motor->m_state = MC_STATE_RUNNING;

	// Disable timeout
	systime_t tout = timeout_get_timeout_msec();
	float tout_c = timeout_get_brake_current();
	KILL_SW_MODE tout_ksw = timeout_get_kill_sw_mode();
	timeout_reset();
	timeout_configure(60000, 0.0, KILL_SW_MODE_DISABLED);

	// Save configuration
	float offset_old = motor->m_conf->foc_encoder_offset;
	float inverted_old = motor->m_conf->foc_encoder_inverted;
	float ratio_old = motor->m_conf->foc_encoder_ratio;
	float ldiff_old = motor->m_conf->foc_motor_ld_lq_diff;
	uint8_t sat_comp_mode_old = motor->m_conf->foc_sat_comp_mode;

	motor->m_conf->foc_encoder_offset = 0.0;
	motor->m_conf->foc_encoder_inverted = false;
	motor->m_conf->foc_encoder_ratio = 1.0;
	// No MTPA, which also runs with the saturation model
	motor->m_conf->foc_motor_ld_lq_diff = 0.0;
	motor->m_conf->foc_sat_comp_mode = 0;

	// Find index
	int cnt = 0;
	while(!encoder_index_found()) {
		for (float i = 0.0;i < 2.0 * M_PI;i += (2.0 * M_PI) / 500.0) {
			motor->m_phase_now_override = i;
			fault = mc_interface_get_fault();
			if (fault != FAULT_CODE_NONE) {
				goto exit_encoder_detect;
			}
			chThdSleepMilliseconds(1);
		}

		cnt++;
		if (cnt > 30) {
			// Give up
			break;
		}
	}

	if (print) {
		commands_printf("Index found");
	}

	// Rotate
	for (float i = 0.0;i < 2.0 * M_PI;i += (2.0 * M_PI) / 500.0) {
		motor->m_phase_now_override = i;
		fault = mc_interface_get_fault();
		if (fault != FAULT_CODE_NONE) {
			goto exit_encoder_detect;
		}
		chThdSleepMilliseconds(1);
	}

	if (print) {
		commands_printf("Rotated for sync");
	}

	// Inverted and ratio
	chThdSleepMilliseconds(1000);

	const int it_rat = 30;
	float s_sum = 0.0;
	float c_sum = 0.0;
	float first = motor->m_phase_now_encoder;

	for (int i = 0; i < it_rat; i++) {
		float phase_old = motor->m_phase_now_encoder;
		float phase_ovr_tmp = motor->m_phase_now_override;
		for (float j = phase_ovr_tmp; j < phase_ovr_tmp + (2.0 / 3.0) * M_PI;
			 j += (2.0 * M_PI) / 500.0) {
			motor->m_phase_now_override = j;
			fault = mc_interface_get_fault();
			if (fault != FAULT_CODE_NONE) {
				goto exit_encoder_detect;
			}
			chThdSleepMilliseconds(1);
		}

		utils_norm_angle_rad((float*)&motor->m_phase_now_override);
		chThdSleepMilliseconds(300);
		timeout_reset();
		float diff = utils_angle_difference_rad(motor->m_phase_now_encoder, phase_old);

		float s, c;
		sincosf(diff, &s, &c);
		s_sum += s;
		c_sum += c;

		if (print) {
			commands_printf("Diff: %.2f", (double)RAD2DEG_f(diff));
		}

		if (i > 3 && fabsf(utils_angle_difference_rad(motor->m_phase_now_encoder, first)) < fabsf(diff / 2.0)) {
			break;
		}
	}

	first = motor->m_phase_now_encoder;

	for (int i = 0; i < it_rat; i++) {
		float phase_old = motor->m_phase_now_encoder;
		float phase_ovr_tmp = motor->m_phase_now_override;
		for (float j = phase_ovr_tmp; j > phase_ovr_tmp - (2.0 / 3.0) * M_PI; j -= (2.0 * M_PI) / 500.0) {
			motor->m_phase_now_override = j;
			fault = mc_interface_get_fault();
			if (fault != FAULT_CODE_NONE) {
				goto exit_encoder_detect;
			}
			chThdSleepMilliseconds(1);
		}
		utils_norm_angle_rad((float*)&motor->m_phase_now_override);
		chThdSleepMilliseconds(300);
		timeout_reset();
		float diff = utils_angle_difference_rad(phase_old, motor->m_phase_now_encoder);

		float s, c;
		sincosf(diff, &s, &c);
		s_sum += s;
		c_sum += c;

		if (print) {
			commands_printf("Diff: %.2f", (double)RAD2DEG_f(diff));
		}

		if (i > 3 && fabsf(utils_angle_difference_rad(motor->m_phase_now_encoder, first)) < fabsf(diff / 2.0)) {
			break;
		}
	}

	float diff = RAD2DEG_f(atan2f(s_sum, c_sum));
	*inverted = diff < 0.0;
	*ratio = roundf(((2.0 / 3.0) * 180.0) / fabsf(diff));

	motor->m_conf->foc_encoder_inverted = *inverted;
	motor->m_conf->foc_encoder_ratio = *ratio;

	if (print) {
		commands_printf("Inversion and ratio detected");
		commands_printf("Ratio: %.2f", (double)*ratio);
	}

	// Rotate
	for (float i = motor->m_phase_now_override;i < 2.0 * M_PI;i += (2.0 * M_PI) / 500.0) {
		motor->m_phase_now_override = i;
		fault = mc_interface_get_fault();
		if (fault != FAULT_CODE_NONE) {
			goto exit_encoder_detect;
		}
		chThdSleepMilliseconds(2);
	}

	if (print) {
		commands_printf("Rotated for sync");
		commands_printf("Enc: %.2f", (double)encoder_read_deg());
	}

	const int it_ofs = motor->m_conf->foc_encoder_ratio * 3.0;
	s_sum = 0.0;
	c_sum = 0.0;

	for (int i = 0;i < it_ofs;i++) {
		float step = (2.0 * M_PI * motor->m_conf->foc_encoder_ratio) / ((float)it_ofs);
		float override = (float)i * step;

		while (motor->m_phase_now_override != override) {
			utils_step_towards((float*)&motor->m_phase_now_override, override, step / 100.0);
			fault = mc_interface_get_fault();
			if (fault != FAULT_CODE_NONE) {
				goto exit_encoder_detect;
			}
			chThdSleepMilliseconds(4);
		}

		chThdSleepMilliseconds(100);
		timeout_reset();

		float angle_diff = utils_angle_difference_rad(motor->m_phase_now_encoder, motor->m_phase_now_override);
		float s, c;
		sincosf(angle_diff, &s, &c);
		s_sum += s;
		c_sum += c;

		if (print) {
			commands_printf("Ovr: %.2f/%.2f Diff: %.2f", (double)override, (double)(it_ofs * step), (double)RAD2DEG_f(angle_diff));
		}
	}

	for (int i = it_ofs;i > 0;i--) {
		float step = (2.0 * M_PI * motor->m_conf->foc_encoder_ratio) / ((float)it_ofs);
		float override = (float)i * step;

		while (motor->m_phase_now_override != override) {
			utils_step_towards((float*)&motor->m_phase_now_override, override, step / 100.0);
			fault = mc_interface_get_fault();
			if (fault != FAULT_CODE_NONE) {
				goto exit_encoder_detect;
			}
			chThdSleepMilliseconds(4);
		}

		chThdSleepMilliseconds(100);
		timeout_reset();

		float angle_diff = utils_angle_difference_rad(motor->m_phase_now_encoder, motor->m_phase_now_override);
		float s, c;
		sincosf(angle_diff, &s, &c);
		s_sum += s;
		c_sum += c;

		if (print) {
			commands_printf("Ovr: %.2f/%.2f Diff: %.2f", (double)override, (double)(it_ofs * step), (double)RAD2DEG_f(angle_diff));
		}
	}

	*offset = RAD2DEG_f(atan2f(s_sum, c_sum));

	if (print) {
		commands_printf("Avg: %.2f", (double)*offset);
	}

	utils_norm_angle(offset);

	if (print) {
		commands_printf("Offset detected");
	}

	exit_encoder_detect:
	motor->m_id_set = 0.0;
	motor->m_iq_set = 0.0;
	motor->m_phase_override = false;
	motor->m_control_mode = CONTROL_MODE_NONE;
	motor->m_state = MC_STATE_OFF;
	stop_pwm_hw((motor_all_state_t*)motor);

	// Restore configuration
	motor->m_conf->foc_encoder_inverted = inverted_old;
	motor->m_conf->foc_encoder_offset = offset_old;
	motor->m_conf->foc_encoder_ratio = ratio_old;
	motor->m_conf->foc_motor_ld_lq_diff = ldiff_old;
	motor->m_conf->foc_sat_comp_mode = sat_comp_mode_old;

	// Enable timeout
	timeout_configure(tout, tout_c, tout_ksw);

	mc_interface_unlock();
	return fault;
}

/**
 * Lock the motor with a current and sample the voltage and current to
 * calculate the motor resistance.
 *
 * @param current
 * The locking current.
 *
 * @param samples
 * The number of samples to take.
 *
 * @param stop_after
 * Stop motor after finishing the measurement. Otherwise, the current will
 * still be applied after returning. Setting this to false is useful if you want
 * to run this function again right away, without stopping the motor in between.
 *
 * @param resistance
 * The calculated motor resistance
 *
 * @return
 * The fault code.
 */
int mcpwm_foc_measure_resistance(float current, int samples, bool stop_after, float *resistance) {
	mc_interface_lock();

	volatile motor_all_state_t *motor = get_motor_now();
	int fault = FAULT_CODE_NONE;

	motor->m_phase_override = true;
	motor->m_phase_now_override = 0.0;
	motor->m_id_set = 0.0;
	motor->m_control_mode = CONTROL_MODE_CURRENT;
	motor->m_motor_released = false;
	motor->m_state = MC_STATE_RUNNING;

	// Disable timeout
	systime_t tout = timeout_get_timeout_msec();
	float tout_c = timeout_get_brake_current();
	KILL_SW_MODE tout_ksw = timeout_get_kill_sw_mode();
	timeout_reset();
	timeout_configure(60000, 0.0, KILL_SW_MODE_DISABLED);

	// Ramp up the current slowly
	while (fabsf(motor->m_iq_set - current) > 0.001) {
		utils_step_towards((float*)&motor->m_iq_set, current, fabsf(current) / 200.0);
		fault = mc_interface_get_fault();
		if (fault != FAULT_CODE_NONE) {
			motor->m_id_set = 0.0;
			motor->m_iq_set = 0.0;
			motor->m_phase_override = false;
			motor->m_control_mode = CONTROL_MODE_NONE;
			motor->m_state = MC_STATE_OFF;
			stop_pwm_hw((motor_all_state_t*)motor);

			timeout_configure(tout, tout_c, tout_ksw);
			mc_interface_unlock();

			return fault;
		}
		chThdSleepMilliseconds(1);
	}

	// Wait for the current to rise and the motor to lock.
	chThdSleepMilliseconds(50);

	// Sample
	motor->m_samples.avg_current_tot = 0.0;
	motor->m_samples.avg_voltage_tot = 0.0;
	motor->m_samples.sample_num = 0;

	int cnt = 0;
	while (motor->m_samples.sample_num < samples) {
		chThdSleepMilliseconds(1);
		cnt++;
		// Timeout
		if (cnt > 10000) {
			break;
		}
		fault = mc_interface_get_fault();
		if (fault != FAULT_CODE_NONE) {
			motor->m_id_set = 0.0;
			motor->m_iq_set = 0.0;
			motor->m_phase_override = false;
			motor->m_control_mode = CONTROL_MODE_NONE;
			motor->m_state = MC_STATE_OFF;
			stop_pwm_hw((motor_all_state_t*)motor);

			timeout_configure(tout, tout_c, tout_ksw);
			mc_interface_unlock();

			return fault;
		}
	}

	const float current_avg = motor->m_samples.avg_current_tot / (float)motor->m_samples.sample_num;
	const float voltage_avg = motor->m_samples.avg_voltage_tot / (float)motor->m_samples.sample_num;

	// Stop
	if (stop_after) {
		motor->m_id_set = 0.0;
		motor->m_iq_set = 0.0;
		motor->m_phase_override = false;
		motor->m_control_mode = CONTROL_MODE_NONE;
		motor->m_state = MC_STATE_OFF;
		stop_pwm_hw((motor_all_state_t*)motor);
	}

	// Enable timeout
	timeout_configure(tout, tout_c, tout_ksw);
	mc_interface_unlock();

	*resistance = voltage_avg / current_avg;

	return fault;
}

/**
 * Measure the motor inductance with short voltage pulses.
 *
 * @param duty
 * The duty cycle to use in the pulses.
 *
 * @param samples
 * The number of samples to average over.
 *
 * @param
 * The current that was used for this measurement.
 *
 * @inductance
 * The average d and q axis inductance in uH.
 *
 * @return
 * The fault code
 */
int mcpwm_foc_measure_inductance(float duty, int samples, float *curr, float *ld_lq_diff, float *inductance) {
	volatile motor_all_state_t *motor = get_motor_now();
	int fault = FAULT_CODE_NONE;

	mc_foc_sensor_mode sensor_mode_old = motor->m_conf->foc_sensor_mode;
	mc_foc_hfi_amb_mode amb_mode_old = motor->m_conf->foc_hfi_amb_mode;
	float f_zv_old = motor->m_conf->foc_f_zv;
	float hfi_voltage_start_old = motor->m_conf->foc_hfi_voltage_start;
	float hfi_voltage_run_old = motor->m_conf->foc_hfi_voltage_run;
	float hfi_voltage_max_old = motor->m_conf->foc_hfi_voltage_max;
	float sl_erpm_hfi_old = motor->m_conf->foc_sl_erpm_hfi;
	mc_foc_control_sample_mode foc_control_sample_mode_old = motor->m_conf->foc_control_sample_mode;
	foc_hfi_samples samples_old = motor->m_conf->foc_hfi_samples;
	mc_foc_current_sample_mode foc_current_sample_mode_old = motor->m_conf->foc_current_sample_mode;

	mc_interface_lock();
	motor->m_control_mode = CONTROL_MODE_NONE;
	motor->m_state = MC_STATE_OFF;
	stop_pwm_hw((motor_all_state_t*)motor);

	motor->m_conf->foc_sensor_mode = FOC_SENSOR_MODE_HFI;
	motor->m_conf->foc_hfi_amb_mode = FOC_AMB_MODE_SIX_VECTOR;
	motor->m_conf->foc_hfi_voltage_start = duty * mc_interface_get_input_voltage_filtered() * (2.0 / 3.0) * SQRT3_BY_2;
	motor->m_conf->foc_hfi_voltage_run = duty * mc_interface_get_input_voltage_filtered() * (2.0 / 3.0) * SQRT3_BY_2;
	motor->m_conf->foc_hfi_voltage_max = duty * mc_interface_get_input_voltage_filtered() * (2.0 / 3.0) * SQRT3_BY_2;
	motor->m_conf->foc_sl_erpm_hfi = 20000.0;
	motor->m_conf->foc_control_sample_mode = FOC_CONTROL_SAMPLE_MODE_V0;
	motor->m_conf->foc_hfi_samples = HFI_SAMPLES_32;
	motor->m_conf->foc_current_sample_mode = FOC_CURRENT_SAMPLE_MODE_LONGEST_ZERO;

	if (motor->m_conf->foc_f_zv > 30.0e3) {
		motor->m_conf->foc_f_zv = 30.0e3;
	}

	mcpwm_foc_set_configuration(motor->m_conf);

	chThdSleepMilliseconds(1);

	timeout_reset();
	mcpwm_foc_set_duty(0.0);
	chThdSleepMilliseconds(1);

	int ready_cnt = 0;
	while (!motor->m_hfi.ready) {
		chThdSleepMilliseconds(1);
		ready_cnt++;
		if (ready_cnt > 100) {
			break;
		}
	}

	if (samples < 10) {
		samples = 10;
	}

	float l_sum = 0.0;
	float ld_lq_diff_sum = 0.0;
	float i_sum = 0.0;
	float iterations = 0.0;

	for (int i = 0;i < (samples / 10);i++) {
		timeout_reset();
		mcpwm_foc_set_duty(0.0);

		fault = mc_interface_get_fault();
		if (fault != FAULT_CODE_NONE) {
			motor->m_id_set = 0.0;
			motor->m_iq_set = 0.0;
			motor->m_control_mode = CONTROL_MODE_NONE;
			motor->m_state = MC_STATE_OFF;
			stop_pwm_hw((motor_all_state_t*)motor);

			motor->m_conf->foc_sensor_mode = sensor_mode_old;
			motor->m_conf->foc_hfi_amb_mode = amb_mode_old;
			motor->m_conf->foc_f_zv = f_zv_old;
			motor->m_conf->foc_hfi_voltage_start = hfi_voltage_start_old;
			motor->m_conf->foc_hfi_voltage_run = hfi_voltage_run_old;
			motor->m_conf->foc_hfi_voltage_max = hfi_voltage_max_old;
			motor->m_conf->foc_sl_erpm_hfi = sl_erpm_hfi_old;
			motor->m_conf->foc_control_sample_mode = foc_control_sample_mode_old;
			motor->m_conf->foc_hfi_samples = samples_old;
			motor->m_conf->foc_current_sample_mode = foc_current_sample_mode_old;

			mcpwm_foc_set_configuration(motor->m_conf);

			mc_interface_unlock();

			return fault;
		}

		chThdSleepMilliseconds(10);

		float real_bin0, imag_bin0;
		float real_bin2, imag_bin2;
		float real_bin0_i, imag_bin0_i;

		motor->m_hfi.fft_bin0_func((float*)motor->m_hfi.buffer, &real_bin0, &imag_bin0); // real_bin0 contains the average of the inverse of the inductance
		motor->m_hfi.fft_bin2_func((float*)motor->m_hfi.buffer, &real_bin2, &imag_bin2); // real_bin2 (cosine) and imag_bin2 (sine) contain the magnitude of the measured 2nd harmonic. Note: dual sided and length normalized FFT, so signal magnitude is twice the bin value.
		motor->m_hfi.fft_bin0_func((float*)motor->m_hfi.buffer_current, &real_bin0_i, &imag_bin0_i); // real_bin0_i contains the average delta current

		//l_sum += real_bin0;
		//i_sum += real_bin0_i;

		// See https://vesc-project.com/comment/8338#comment-8338
		//ld_lq_diff_sum += 4.0 * NORM2_f(real_bin2, imag_bin2);

		// Above was an approximation that is only valid for motors with not too much LdLq difference. Below is correct (assuming Ld < Lq).
		float offset = real_bin0;
		float amplitude = NORM2_f(real_bin2, imag_bin2) * 2.0;
		float Ld_est = 1.0 / (offset + amplitude);
		float Lq_est = 1.0 / (offset - amplitude);
		
		l_sum += (Ld_est + Lq_est) / 2.0;
		ld_lq_diff_sum += (Lq_est - Ld_est);
		
		i_sum += real_bin0_i;

		iterations++;
	}

	mcpwm_foc_set_current(0.0);

	motor->m_conf->foc_sensor_mode = sensor_mode_old;
	motor->m_conf->foc_hfi_amb_mode = amb_mode_old;
	motor->m_conf->foc_f_zv = f_zv_old;
	motor->m_conf->foc_hfi_voltage_start = hfi_voltage_start_old;
	motor->m_conf->foc_hfi_voltage_run = hfi_voltage_run_old;
	motor->m_conf->foc_hfi_voltage_max = hfi_voltage_max_old;
	motor->m_conf->foc_sl_erpm_hfi = sl_erpm_hfi_old;
	motor->m_conf->foc_control_sample_mode = foc_control_sample_mode_old;
	motor->m_conf->foc_hfi_samples = samples_old;
	motor->m_conf->foc_current_sample_mode = foc_current_sample_mode_old;

	mcpwm_foc_set_configuration(motor->m_conf);

	mc_interface_unlock();

	// The observer is more stable when the inductance is underestimated compared to overestimated,
	// so scale it by 0.8. This helps motors that start to saturate at higher currents and when
	// the hardware has problems measuring the inductance correctly. Another reason for decreasing the
	// measured value is that delays in the hardware and/or a high resistance compared to inductance
	// will cause the value to be overestimated.
	// NOTE: This used to be 0.8, but was changed to 0.9 as that works better with HFIv2 on most motors.
	float ind_scale_factor = 0.9;

	if (curr) {
		*curr = i_sum / iterations;
	}

	if (ld_lq_diff) {
		*ld_lq_diff = (ld_lq_diff_sum / iterations) * 1e6 * ind_scale_factor;
	}

	if (inductance) {
		*inductance = (l_sum / iterations) * 1e6 * ind_scale_factor;
	}

	return fault;
}

/**
 * Measure the motor inductance with short voltage pulses. The difference from the
 * other function is that this one will aim for a specific measurement current. It
 * will also use an appropriate switching frequency.
 *
 * @param curr_goal
 * The measurement current to aim for.
 *
 * @param samples
 * The number of samples to average over.
 *
 * @param *curr
 * The current that was used for this measurement.
 *
 * @inductance
 * The average d and q axis inductance in uH.
 *
 * @return
 * The fault code
 */
int mcpwm_foc_measure_inductance_current(float curr_goal, int samples, float *curr, float *ld_lq_diff, float *inductance) {
	int fault = FAULT_CODE_NONE;
	float duty_last = 0.0;
	for (float i = 0.02;i < 0.5;i *= 1.5) {
		utils_truncate_number_abs(&i, 0.6);
		float i_tmp;
		fault = mcpwm_foc_measure_inductance(i, 10, &i_tmp, 0, 0);
		if (fault != FAULT_CODE_NONE) {
			return fault;
		}

		duty_last = i;
		if (i_tmp >= curr_goal) {
			break;
		}
	}
	fault = mcpwm_foc_measure_inductance(duty_last, samples, curr, ld_lq_diff, inductance);
	return fault;
}

bool mcpwm_foc_beep(float freq, float time, float voltage) {
	if (mc_interface_get_fault() != FAULT_CODE_NONE) {
		return false;
	}

	volatile motor_all_state_t *motor = get_motor_now();

	mc_foc_sensor_mode sensor_mode_old = motor->m_conf->foc_sensor_mode;
	mc_foc_hfi_amb_mode amb_mode_old = motor->m_conf->foc_hfi_amb_mode;
	float f_zv_old = motor->m_conf->foc_f_zv;
	float hfi_voltage_start_old = motor->m_conf->foc_hfi_voltage_start;
	float hfi_voltage_run_old = motor->m_conf->foc_hfi_voltage_run;
	float hfi_voltage_max_old = motor->m_conf->foc_hfi_voltage_max;
	float sl_erpm_hfi_old = motor->m_conf->foc_sl_erpm_hfi;
	mc_foc_control_sample_mode foc_control_sample_mode_old = motor->m_conf->foc_control_sample_mode;
	foc_hfi_samples samples_old = motor->m_conf->foc_hfi_samples;
	uint16_t start_samples_old = motor->m_conf->foc_hfi_start_samples;

	mc_interface_lock();
	motor->m_control_mode = CONTROL_MODE_NONE;
	motor->m_state = MC_STATE_OFF;
	stop_pwm_hw((motor_all_state_t*)motor);

	motor->m_conf->foc_sensor_mode = FOC_SENSOR_MODE_HFI;
	motor->m_conf->foc_hfi_amb_mode = FOC_AMB_MODE_SIX_VECTOR;
	motor->m_conf->foc_hfi_voltage_start = voltage;
	motor->m_conf->foc_hfi_voltage_run = voltage;
	motor->m_conf->foc_hfi_voltage_max = voltage;
	motor->m_conf->foc_sl_erpm_hfi = 20000.0;
	motor->m_conf->foc_control_sample_mode = FOC_CONTROL_SAMPLE_MODE_V0;
	motor->m_conf->foc_hfi_samples = HFI_SAMPLES_8;
	motor->m_conf->foc_hfi_start_samples = 10;

	freq *= 4.0;

	if (freq > 3500) {
		motor->m_conf->foc_sensor_mode = FOC_SENSOR_MODE_HFI_V3;
		freq /= 8.0;
	}

	motor->m_conf->foc_f_zv = freq * 8.0;

	utils_truncate_number(&motor->m_conf->foc_f_zv, 3.0e3, 30.0e3);

	mcpwm_foc_set_configuration(motor->m_conf);

	chThdSleepMilliseconds(1);

	timeout_reset();
	mcpwm_foc_set_duty(0.0);

	int ms_sleep = (time * 1000.0) - 1;
	if (ms_sleep > 0) {
		chThdSleepMilliseconds(ms_sleep);
	}

	mcpwm_foc_set_current(0.0);

	motor->m_conf->foc_sensor_mode = sensor_mode_old;
	motor->m_conf->foc_hfi_amb_mode = amb_mode_old;
	motor->m_conf->foc_f_zv = f_zv_old;
	motor->m_conf->foc_hfi_voltage_start = hfi_voltage_start_old;
	motor->m_conf->foc_hfi_voltage_run = hfi_voltage_run_old;
	motor->m_conf->foc_hfi_voltage_max = hfi_voltage_max_old;
	motor->m_conf->foc_sl_erpm_hfi = sl_erpm_hfi_old;
	motor->m_conf->foc_control_sample_mode = foc_control_sample_mode_old;
	motor->m_conf->foc_hfi_samples = samples_old;
	motor->m_conf->foc_hfi_start_samples = start_samples_old;

	mcpwm_foc_set_configuration(motor->m_conf);

	mc_interface_unlock();

	return true;
}

static uint32_t audio_calc_step(uint16_t len, uint8_t shift, float freq, float dt) {
	if (shift != 0) {
		double cyc = (double)freq * (double)dt;
		cyc -= (double)(uint32_t)cyc;
		return (uint32_t)(cyc * (double)4294967296.0f + (double)0.5f);
	}
	return (uint32_t)((float)len * freq * dt * 65536.0f + 0.5f);
}

bool mcpwm_foc_play_tone(int channel, float freq, float voltage) {
	if (mc_interface_get_fault() != FAULT_CODE_NONE) {
		return false;
	}

	if (channel < 0 || channel >= MC_AUDIO_CHANNELS) {
		return false;
	}

	volatile motor_all_state_t *motor = get_motor_now();

	if (freq <= 0.1 || freq > motor->m_conf->foc_f_zv * 0.5) {
		return false;
	}

	volatile mc_audio_ch_t *ach = &motor->m_audio.ch[channel];
	const int midx = audio_motor_idx(&motor->m_audio);
	const float dt = motor->p_dt;
	m_audio_freq[midx][channel] = freq;
	ach->voltage = voltage;
	if (dt > 0.0f) {
		ach->step = audio_calc_step(ach->len, ach->shift, freq, dt);
		if (motor->m_audio.last_dt != dt) {
			motor->m_audio.last_dt = 0.0f;
		}
	}

	if (voltage < 0.01f) {
		motor->m_audio.active_mask &= (uint8_t)~(1u << channel);
		if (!motor->m_audio.active_mask && motor->m_audio.mode == MC_AUDIO_TABLE) {
			motor->m_audio.mode = MC_AUDIO_OFF;
		}
		audio_update_fast_mode(&motor->m_audio);

		return true;
	}

	motor->m_audio.active_mask |= (uint8_t)(1u << channel);
	motor->m_audio.mode = MC_AUDIO_TABLE;
	audio_update_fast_mode(&motor->m_audio);

	mcpwm_foc_set_current_off_delay(1.0);

	if (motor->m_state != MC_STATE_RUNNING) {
		motor->m_control_mode = CONTROL_MODE_CURRENT;
		motor->m_iq_set = 0.0;
		motor->m_id_set = 0.0;
		motor->m_motor_released = false;
		motor->m_state = MC_STATE_RUNNING;
	}

	return true;
}

void mcpwm_foc_stop_audio(bool reset) {
	volatile mc_audio_state *audio = &get_motor_now()->m_audio;
	audio->mode = MC_AUDIO_OFF;
	audio->fast_mode = 0;

	if (reset) {
		init_audio_state(audio);
	}
}

bool mcpwm_foc_set_audio_sample_table(int channel, const float *samples, int len) {
	if (channel < 0 || channel >= MC_AUDIO_CHANNELS || len <= 0 || len > 65535) {
		return false;
	}

	volatile motor_all_state_t *motor = get_motor_now();
	volatile mc_audio_ch_t *ach = &motor->m_audio.ch[channel];
	const uint8_t bit = (uint8_t)(1u << channel);
	const uint8_t shift = (len >= 2 && ((uint32_t)len & ((uint32_t)len - 1u)) == 0u) ?
			(uint8_t)(__builtin_clz((uint32_t)len) + 1) : 0u;

	ach->table = samples;
	ach->len = (uint16_t)len;
	ach->shift = shift;
	ach->pos = 0;
	if (shift != 0) {
		motor->m_audio.fast_pow2_mask |= bit;
	} else {
		motor->m_audio.fast_pow2_mask &= (uint8_t)~bit;
	}
	audio_update_fast_mode(&motor->m_audio);
	if (motor->p_dt > 0.0f) {
		const int midx = audio_motor_idx(&motor->m_audio);
		ach->step = audio_calc_step((uint16_t)len, shift, m_audio_freq[midx][channel], motor->p_dt);
	} else {
		motor->m_audio.last_dt = 0.0f;
	}

	return true;
}

const float *mcpwm_foc_get_audio_sample_table(int channel) {
	if (channel < 0 || channel >= MC_AUDIO_CHANNELS) {
		return false;
	}

	volatile mc_audio_state *audio = &get_motor_now()->m_audio;

	return audio->ch[channel].table;
}

bool mcpwm_foc_play_audio_samples(const int8_t *samples, int num_samp, float f_samp, float voltage) {
	if (mc_interface_get_fault() != FAULT_CODE_NONE) {
		return false;
	}

	volatile motor_all_state_t *motor = get_motor_now();
	volatile mc_audio_state *audio = &motor->m_audio;

	audio->sample_freq = f_samp;
	audio->sample_voltage = voltage;
	motor->m_audio.mode = MC_AUDIO_SAMPLED;

	bool res = false;

	if (samples) {
		if (!audio->sample_table_filled[0]) {
			audio->sample_table[0] = samples;
			audio->sample_table_len[0] = num_samp;
			audio->sample_table_filled[0] = true;
			res = true;
		} else  if (!audio->sample_table_filled[1]) {
			audio->sample_table[1] = samples;
			audio->sample_table_len[1] = num_samp;
			audio->sample_table_filled[1] = true;
			res = true;
		}
	}

	mcpwm_foc_set_current_off_delay(1.0);

	if (motor->m_state != MC_STATE_RUNNING) {
		motor->m_control_mode = CONTROL_MODE_CURRENT;
		motor->m_iq_set = 0.0;
		motor->m_id_set = 0.0;
		motor->m_motor_released = false;
		motor->m_state = MC_STATE_RUNNING;
	}

	return res;
}

/**
 * Automatically measure the resistance and inductance of the motor with small steps.
 *
 * @param res
 * The measured resistance in ohm.
 *
 * @param ind
 * The measured inductance in microhenry.
 *
 * @param ld_lq_diff
 * The measured difference in D axis and Q axis inductance.
 *
 * @return
 * The fault code
 */
int mcpwm_foc_measure_res_ind(float *res, float *ind, float *ld_lq_diff) {
	volatile motor_all_state_t *motor = get_motor_now();
	int fault = FAULT_CODE_NONE;

	const float kp_old = motor->m_conf->foc_current_kp;
	const float ki_old = motor->m_conf->foc_current_ki;
	const float res_old = motor->m_conf->foc_motor_r;

	motor->m_conf->foc_current_kp = 0.001;
	motor->m_conf->foc_current_ki = 1.0;

	float i_last = 0.0;
	for (float i = 2.0;i < (motor->m_conf->l_current_max / 2.0);i *= 1.5) {
		float r_tmp = 0.0;
		fault = mcpwm_foc_measure_resistance(i, 20, false, &r_tmp);
		if (fault != FAULT_CODE_NONE || r_tmp == 0.0) {
			goto exit_measure_res_ind;
		}
		if (i > (1.0 / r_tmp)) {
			i_last = i;
			break;
		}
	}

	if (i_last < 0.01) {
		i_last = (motor->m_conf->l_current_max / 2.0);
	}

#ifdef HW_AXIOM_FORCE_HIGH_CURRENT_MEASUREMENTS
	i_last = (motor->m_conf->l_current_max / 2.0);
#endif

	fault = mcpwm_foc_measure_resistance(i_last, 200, true, res);
	if (fault == FAULT_CODE_NONE && *res != 0.0) {
		motor->m_conf->foc_motor_r = *res;
		mcpwm_foc_set_current(0.0);
		chThdSleepMilliseconds(10);
		fault = mcpwm_foc_measure_inductance_current(i_last, 200, 0, ld_lq_diff, ind);
	}

	exit_measure_res_ind:
	motor->m_conf->foc_current_kp = kp_old;
	motor->m_conf->foc_current_ki = ki_old;
	motor->m_conf->foc_motor_r = res_old;
	return fault;
}

/**
 * Run the motor in open loop and figure out at which angles the hall sensors are.
 *
 * @param current
 * Current to use.
 *
 * @param hall_table
 * Table to store the result to.
 *
 * @result
 * true: Success
 * false: Something went wrong
 *
 * @return
 * The fault code
 */
int mcpwm_foc_hall_detect(float current, uint8_t *hall_table, bool *result) {
	volatile motor_all_state_t *motor = get_motor_now();
	int fault = FAULT_CODE_NONE;
	mc_interface_lock();

	motor->m_phase_override = true;
	motor->m_id_set = 0.0;
	motor->m_iq_set = 0.0;
	motor->m_control_mode = CONTROL_MODE_CURRENT;
	motor->m_motor_released = false;
	motor->m_state = MC_STATE_RUNNING;

	// MTPA overrides id target
	MTPA_MODE mtpa_old = motor->m_conf->foc_mtpa_mode;
	motor->m_conf->foc_mtpa_mode = MTPA_MODE_OFF;

	// Disable timeout
	systime_t tout = timeout_get_timeout_msec();
	float tout_c = timeout_get_brake_current();
	KILL_SW_MODE tout_ksw = timeout_get_kill_sw_mode();
	timeout_reset();
	timeout_configure(60000, 0.0, KILL_SW_MODE_DISABLED);

	// Lock the motor
	motor->m_phase_now_override = 0;

	*result = false;

	for (int i = 0;i < 1000;i++) {
		motor->m_id_set = (float)i * current / 1000.0;
		fault = mc_interface_get_fault();
		if (fault != FAULT_CODE_NONE) {
			goto exit_hall_detect;
		}
		chThdSleepMilliseconds(1);
	}

	float sin_hall[8];
	float cos_hall[8];
	int hall_iterations[8];
	memset(sin_hall, 0, sizeof(sin_hall));
	memset(cos_hall, 0, sizeof(cos_hall));
	memset(hall_iterations, 0, sizeof(hall_iterations));

	// Forwards
	for (int i = 0;i < 3;i++) {
		for (int j = 0;j < 360;j++) {
			motor->m_phase_now_override = DEG2RAD_f(j);
			fault = mc_interface_get_fault();
			if (fault != FAULT_CODE_NONE) {
				goto exit_hall_detect;
			}
			chThdSleepMilliseconds(5);

			int hall = utils_read_hall(motor != &m_motor_1, motor->m_conf->m_hall_extra_samples);
			float s, c;
			sincosf(motor->m_phase_now_override, &s, &c);
			sin_hall[hall] += s;
			cos_hall[hall] += c;
			hall_iterations[hall]++;
		}
	}

	// Reverse
	for (int i = 0;i < 3;i++) {
		for (int j = 360;j >= 0;j--) {
			motor->m_phase_now_override = DEG2RAD_f(j);
			fault = mc_interface_get_fault();
			if (fault != FAULT_CODE_NONE) {
				goto exit_hall_detect;
			}
			chThdSleepMilliseconds(5);

			int hall = utils_read_hall(motor != &m_motor_1, motor->m_conf->m_hall_extra_samples);
			float s, c;
			sincosf(motor->m_phase_now_override, &s, &c);
			sin_hall[hall] += s;
			cos_hall[hall] += c;
			hall_iterations[hall]++;
		}
	}

	int fails = 0;
	for(int i = 0;i < 8;i++) {
		if (hall_iterations[i] > 30) {
			float ang = RAD2DEG_f(atan2f(sin_hall[i], cos_hall[i]));
			utils_norm_angle(&ang);
			hall_table[i] = (uint8_t)(ang * 200.0 / 360.0);
		} else {
			hall_table[i] = 255;
			fails++;
		}
	}
	*result = (fails == 2);

	exit_hall_detect:
	motor->m_id_set = 0.0;
	motor->m_iq_set = 0.0;
	motor->m_phase_override = false;
	motor->m_control_mode = CONTROL_MODE_NONE;
	motor->m_state = MC_STATE_OFF;
	stop_pwm_hw((motor_all_state_t*)motor);
	motor->m_conf->foc_mtpa_mode = mtpa_old;
	timeout_configure(tout, tout_c, tout_ksw);
	mc_interface_unlock();

	return fault;
}

/**
 * Calibrate voltage and current offsets. For the observer to work at low modulation it
 * is very important to get all current and voltage offsets right. Therefore we store
 * the offsets for when the motor is undriven and when it is driven separately. The
 * motor is driven at 50% modulation on all phases when measuring the driven offset, which
 * corresponds to space-vector modulation with 0 amplitude.
 *
 * cal_undriven:
 * Calibrate undriven voltages too. This requires the motor to stand still.
 *
 * return:
 * -1: Timed out while waiting for fault code to go away.
 * 1: Success
 *
 */
#ifndef HW_USE_ALTERNATIVE_DC_CAL
int mcpwm_foc_dc_cal(bool cal_undriven) {
	// Wait max 5 seconds for DRV-fault to go away
	int cnt = 0;
	while(IS_DRV_FAULT()){
		chThdSleepMilliseconds(1);
		cnt++;
		if (cnt > 5000) {
			return -1;
		}
	};

	chThdSleepMilliseconds(1000);

	// Disable timeout
	systime_t tout = timeout_get_timeout_msec();
	float tout_c = timeout_get_brake_current();
	KILL_SW_MODE tout_ksw = timeout_get_kill_sw_mode();
	timeout_reset();
	timeout_configure(60000, 0.0, KILL_SW_MODE_DISABLED);

	// Measure driven offsets
	// NOTE: One phase is measured at a time while the others are left
	// floating so that no torque is generated in case the motor is spinning
	// at boot.

	const float samples = 1000.0;
	float current_sum[3] = {0.0, 0.0, 0.0};
	float voltage_sum[3] = {0.0, 0.0, 0.0};

	TIMER_UPDATE_DUTY_M1(TIM1->ARR / 2, TIM1->ARR / 2, TIM1->ARR / 2);

	// Start PWM on phase 1
	stop_pwm_hw((motor_all_state_t*)&m_motor_1);
	PHASE_FILTER_ON();
	TIM_SelectOCxM(TIM1, TIM_Channel_1, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM1, TIM_Channel_1, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_1, TIM_CCxN_Enable);
	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

#ifdef HW_HAS_DUAL_MOTORS
	float current_sum_m2[3] = {0.0, 0.0, 0.0};
	float voltage_sum_m2[3] = {0.0, 0.0, 0.0};
	TIMER_UPDATE_DUTY_M2(TIM8->ARR / 2, TIM8->ARR / 2, TIM8->ARR / 2);

	stop_pwm_hw((motor_all_state_t*)&m_motor_2);
	PHASE_FILTER_ON_M2();
	TIM_SelectOCxM(TIM8, TIM_Channel_1, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM8, TIM_Channel_1, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM8, TIM_Channel_1, TIM_CCxN_Enable);
	TIM_GenerateEvent(TIM8, TIM_EventSource_COM);
#endif

	chThdSleep(1);

	for (float i = 0;i < samples;i++) {
		current_sum[0] += m_motor_1.m_currents_adc[0];
		voltage_sum[0] += ADC_V_L1_VOLTS;
#ifdef HW_HAS_DUAL_MOTORS
		current_sum_m2[0] += m_motor_2.m_currents_adc[0];
		voltage_sum_m2[0] += ADC_V_L4_VOLTS;
#endif
		chThdSleep(1);
	}

	// Start PWM on phase 2
	stop_pwm_hw((motor_all_state_t*)&m_motor_1);
	PHASE_FILTER_ON();
	TIM_SelectOCxM(TIM1, TIM_Channel_2, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM1, TIM_Channel_2, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_2, TIM_CCxN_Enable);
	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

#ifdef HW_HAS_DUAL_MOTORS
	stop_pwm_hw((motor_all_state_t*)&m_motor_2);
	PHASE_FILTER_ON_M2();
	TIM_SelectOCxM(TIM8, TIM_Channel_2, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM8, TIM_Channel_2, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM8, TIM_Channel_2, TIM_CCxN_Enable);
	TIM_GenerateEvent(TIM8, TIM_EventSource_COM);
#endif

	chThdSleep(1);

	for (float i = 0;i < samples;i++) {
		current_sum[1] += m_motor_1.m_currents_adc[1];
		voltage_sum[1] += ADC_V_L2_VOLTS;
#ifdef HW_HAS_DUAL_MOTORS
		current_sum_m2[1] += m_motor_2.m_currents_adc[1];
		voltage_sum_m2[1] += ADC_V_L5_VOLTS;
#endif
		chThdSleep(1);
	}

	// Start PWM on phase 3
	stop_pwm_hw((motor_all_state_t*)&m_motor_1);
	PHASE_FILTER_ON();
	TIM_SelectOCxM(TIM1, TIM_Channel_3, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM1, TIM_Channel_3, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_3, TIM_CCxN_Enable);
	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

#ifdef HW_HAS_DUAL_MOTORS
	stop_pwm_hw((motor_all_state_t*)&m_motor_2);
	PHASE_FILTER_ON_M2();
	TIM_SelectOCxM(TIM8, TIM_Channel_3, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM8, TIM_Channel_3, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM8, TIM_Channel_3, TIM_CCxN_Enable);
	TIM_GenerateEvent(TIM8, TIM_EventSource_COM);
#endif

	chThdSleep(1);

	for (float i = 0;i < samples;i++) {
		current_sum[2] += m_motor_1.m_currents_adc[2];
		voltage_sum[2] += ADC_V_L3_VOLTS;
#ifdef HW_HAS_DUAL_MOTORS
		current_sum_m2[2] += m_motor_2.m_currents_adc[2];
		voltage_sum_m2[2] += ADC_V_L6_VOLTS;
#endif
		chThdSleep(1);
	}

	stop_pwm_hw((motor_all_state_t*)&m_motor_1);

	m_motor_1.m_conf->foc_offsets_current[0] = current_sum[0] / samples;
	m_motor_1.m_conf->foc_offsets_current[1] = current_sum[1] / samples;
	m_motor_1.m_conf->foc_offsets_current[2] = current_sum[2] / samples;

	voltage_sum[0] /= samples;
	voltage_sum[1] /= samples;
	voltage_sum[2] /= samples;
	float v_avg = (voltage_sum[0] + voltage_sum[1] + voltage_sum[2]) / 3.0;

	m_motor_1.m_conf->foc_offsets_voltage[0] = voltage_sum[0] - v_avg;
	m_motor_1.m_conf->foc_offsets_voltage[1] = voltage_sum[1] - v_avg;
	m_motor_1.m_conf->foc_offsets_voltage[2] = voltage_sum[2] - v_avg;

#ifdef HW_HAS_DUAL_MOTORS
	stop_pwm_hw((motor_all_state_t*)&m_motor_2);

	m_motor_2.m_conf->foc_offsets_current[0] = current_sum_m2[0] / samples;
	m_motor_2.m_conf->foc_offsets_current[1] = current_sum_m2[1] / samples;
	m_motor_2.m_conf->foc_offsets_current[2] = current_sum_m2[2] / samples;

	voltage_sum_m2[0] /= samples;
	voltage_sum_m2[1] /= samples;
	voltage_sum_m2[2] /= samples;
	v_avg = (voltage_sum_m2[0] + voltage_sum_m2[1] + voltage_sum_m2[2]) / 3.0;

	m_motor_2.m_conf->foc_offsets_voltage[0] = voltage_sum_m2[0] - v_avg;
	m_motor_2.m_conf->foc_offsets_voltage[1] = voltage_sum_m2[1] - v_avg;
	m_motor_2.m_conf->foc_offsets_voltage[2] = voltage_sum_m2[2] - v_avg;
#endif

	// Measure undriven offsets

	if (cal_undriven) {
		chThdSleepMilliseconds(10);

		voltage_sum[0] = 0.0; voltage_sum[1] = 0.0; voltage_sum[2] = 0.0;
#ifdef HW_HAS_DUAL_MOTORS
		voltage_sum_m2[0] = 0.0; voltage_sum_m2[1] = 0.0; voltage_sum_m2[2] = 0.0;
#endif

		for (float i = 0;i < samples;i++) {
			v_avg = (ADC_V_L1_VOLTS + ADC_V_L2_VOLTS + ADC_V_L3_VOLTS) / 3.0;
			voltage_sum[0] += ADC_V_L1_VOLTS - v_avg;
			voltage_sum[1] += ADC_V_L2_VOLTS - v_avg;
			voltage_sum[2] += ADC_V_L3_VOLTS - v_avg;
#ifdef HW_HAS_DUAL_MOTORS
			v_avg = (ADC_V_L4_VOLTS + ADC_V_L5_VOLTS + ADC_V_L6_VOLTS) / 3.0;
			voltage_sum_m2[0] += ADC_V_L4_VOLTS - v_avg;
			voltage_sum_m2[1] += ADC_V_L5_VOLTS - v_avg;
			voltage_sum_m2[2] += ADC_V_L6_VOLTS - v_avg;
#endif
			chThdSleep(1);
		}

		stop_pwm_hw((motor_all_state_t*)&m_motor_1);

		voltage_sum[0] /= samples;
		voltage_sum[1] /= samples;
		voltage_sum[2] /= samples;

		m_motor_1.m_conf->foc_offsets_voltage_undriven[0] = voltage_sum[0];
		m_motor_1.m_conf->foc_offsets_voltage_undriven[1] = voltage_sum[1];
		m_motor_1.m_conf->foc_offsets_voltage_undriven[2] = voltage_sum[2];
#ifdef HW_HAS_DUAL_MOTORS
		stop_pwm_hw((motor_all_state_t*)&m_motor_2);

		voltage_sum_m2[0] /= samples;
		voltage_sum_m2[1] /= samples;
		voltage_sum_m2[2] /= samples;

		m_motor_2.m_conf->foc_offsets_voltage_undriven[0] = voltage_sum_m2[0];
		m_motor_2.m_conf->foc_offsets_voltage_undriven[1] = voltage_sum_m2[1];
		m_motor_2.m_conf->foc_offsets_voltage_undriven[2] = voltage_sum_m2[2];
#endif
	}

	// TODO: Make sure that offsets are no more than e.g. 5%, as larger values indicate hardware problems.

	// Enable timeout
	timeout_configure(tout, tout_c, tout_ksw);
	mc_interface_unlock();

	m_dccal_done = true;

	return 1;
}
#else
// WARNING: This calibration routine can only be run when the motor is not spinning.
// For low side shunt hardware with high capacitance mosfets this works a lot better
int mcpwm_foc_dc_cal(bool cal_undriven) {
	// Wait max 5 seconds for DRV-fault to go away
	int cnt = 0;
	while(IS_DRV_FAULT()){
		chThdSleepMilliseconds(1);
		cnt++;
		if (cnt > 5000) {
			return -1;
		}
	};

	chThdSleepMilliseconds(1000);

	// Disable timeout
	systime_t tout = timeout_get_timeout_msec();
	float tout_c = timeout_get_brake_current();
	KILL_SW_MODE tout_ksw = timeout_get_kill_sw_mode();
	timeout_reset();
	timeout_configure(60000, 0.0, KILL_SW_MODE_DISABLED);

	// Measure driven offsets
	const float samples = 1000.0;
	float current_sum[3] = {0.0, 0.0, 0.0};
	float voltage_sum[3] = {0.0, 0.0, 0.0};

	TIMER_UPDATE_DUTY_M1(TIM1->ARR / 2, TIM1->ARR / 2, TIM1->ARR / 2);

	stop_pwm_hw((motor_all_state_t*)&m_motor_1);
	PHASE_FILTER_ON();
	
	// Start PWM on all phases at 50% to get a V0 measurement
	TIM_SelectOCxM(TIM1, TIM_Channel_1, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM1, TIM_Channel_1, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_1, TIM_CCxN_Enable);

	TIM_SelectOCxM(TIM1, TIM_Channel_2, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM1, TIM_Channel_2, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_2, TIM_CCxN_Enable);

	TIM_SelectOCxM(TIM1, TIM_Channel_3, TIM_OCMode_PWM1);
	TIM_CCxCmd(TIM1, TIM_Channel_3, TIM_CCx_Enable);
	TIM_CCxNCmd(TIM1, TIM_Channel_3, TIM_CCxN_Enable);
		
	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

	chThdSleep(1);	

	for (float i = 0; i < samples; i++) {
		current_sum[0] += m_motor_1.m_currents_adc[0];
		voltage_sum[0] += ADC_V_L1_VOLTS;
		current_sum[1] += m_motor_1.m_currents_adc[1];
		voltage_sum[1] += ADC_V_L2_VOLTS;
		current_sum[2] += m_motor_1.m_currents_adc[2];
		voltage_sum[2] += ADC_V_L3_VOLTS;
		chThdSleep(1);
	}	

	stop_pwm_hw((motor_all_state_t*)&m_motor_1);

	m_motor_1.m_conf->foc_offsets_current[0] = current_sum[0] / samples;
	m_motor_1.m_conf->foc_offsets_current[1] = current_sum[1] / samples;
	m_motor_1.m_conf->foc_offsets_current[2] = current_sum[2] / samples;

	voltage_sum[0] /= samples;
	voltage_sum[1] /= samples;
	voltage_sum[2] /= samples;
	float v_avg = (voltage_sum[0] + voltage_sum[1] + voltage_sum[2]) / 3.0;

	m_motor_1.m_conf->foc_offsets_voltage[0] = voltage_sum[0] - v_avg;
	m_motor_1.m_conf->foc_offsets_voltage[1] = voltage_sum[1] - v_avg;
	m_motor_1.m_conf->foc_offsets_voltage[2] = voltage_sum[2] - v_avg;

	// Measure undriven offsets

	if (cal_undriven) {
		chThdSleepMilliseconds(10);

		voltage_sum[0] = 0.0; voltage_sum[1] = 0.0; voltage_sum[2] = 0.0;

		for (float i = 0;i < samples;i++) {
			v_avg = (ADC_V_L1_VOLTS + ADC_V_L2_VOLTS + ADC_V_L3_VOLTS) / 3.0;
			voltage_sum[0] += ADC_V_L1_VOLTS - v_avg;
			voltage_sum[1] += ADC_V_L2_VOLTS - v_avg;
			voltage_sum[2] += ADC_V_L3_VOLTS - v_avg;

			chThdSleep(1);
		}

		stop_pwm_hw((motor_all_state_t*)&m_motor_1);

		voltage_sum[0] /= samples;
		voltage_sum[1] /= samples;
		voltage_sum[2] /= samples;

		m_motor_1.m_conf->foc_offsets_voltage_undriven[0] = voltage_sum[0];
		m_motor_1.m_conf->foc_offsets_voltage_undriven[1] = voltage_sum[1];
		m_motor_1.m_conf->foc_offsets_voltage_undriven[2] = voltage_sum[2];
	}

	// TODO: Make sure that offsets are no more than e.g. 5%, as larger values indicate hardware problems.

	// Enable timeout
	timeout_configure(tout, tout_c, tout_ksw);
	mc_interface_unlock();

	m_dccal_done = true;

	return 1;
}
#endif

void mcpwm_foc_print_state(void) {
	commands_printf("Mod d:     %.2f", (double)get_motor_now()->m_motor_state.mod_d);
	commands_printf("Mod q:     %.2f", (double)get_motor_now()->m_motor_state.mod_q);
	commands_printf("Mod q flt: %.2f", (double)get_motor_now()->m_motor_state.mod_q_filter);
	commands_printf("Duty:      %.2f", (double)get_motor_now()->m_motor_state.duty_now);
	commands_printf("Vd:        %.2f", (double)get_motor_now()->m_motor_state.vd);
	commands_printf("Vq:        %.2f", (double)get_motor_now()->m_motor_state.vq);
	commands_printf("Phase:     %.2f", (double)get_motor_now()->m_motor_state.phase);
	commands_printf("V_alpha:   %.2f", (double)get_motor_now()->m_motor_state.v_alpha);
	commands_printf("V_beta:    %.2f", (double)get_motor_now()->m_motor_state.v_beta);
	commands_printf("id:        %.2f", (double)get_motor_now()->m_motor_state.id);
	commands_printf("iq:        %.2f", (double)get_motor_now()->m_motor_state.iq);
	commands_printf("id_filter: %.2f", (double)get_motor_now()->m_motor_state.id_filter);
	commands_printf("iq_filter: %.2f", (double)get_motor_now()->m_motor_state.iq_filter);
	commands_printf("id_target: %.2f", (double)get_motor_now()->m_motor_state.id_target);
	commands_printf("iq_target: %.2f", (double)get_motor_now()->m_motor_state.iq_target);
	commands_printf("i_abs:     %.2f", (double)get_motor_now()->m_motor_state.i_abs);
	commands_printf("i_abs_flt: %.2f", (double)get_motor_now()->m_motor_state.i_abs_filter);
	commands_printf("Obs_x1:    %.2f", (double)get_motor_now()->m_observer_state.x1);
	commands_printf("Obs_x2:    %.2f", (double)get_motor_now()->m_observer_state.x2);
	commands_printf("lambda_est:%.4f", (double)get_motor_now()->m_observer_state.lambda_est);
	commands_printf("vd_int:    %.2f", (double)get_motor_now()->m_motor_state.vd_int);
	commands_printf("vq_int:    %.2f", (double)get_motor_now()->m_motor_state.vq_int);
	commands_printf("off_delay: %.2f", (double)get_motor_now()->m_current_off_delay);
}

#pragma GCC pop_options

#pragma GCC push_options
//#pragma GCC optimize ("O3")

void mcpwm_foc_tim_sample_int_handler(void) {
	if (m_init_done) {
		// Generate COM event here for synchronization
		TIM_GenerateEvent(TIM1, TIM_EventSource_COM);
		TIM_GenerateEvent(TIM8, TIM_EventSource_COM);

		virtual_motor_int_handler(
				m_motor_1.m_motor_state.v_alpha,
				m_motor_1.m_motor_state.v_beta);
	}
}

static inline void read_phase_currents(motor_all_state_t *motor_now,
		const mc_configuration *conf_now, bool is_second_motor,
		float *c0, float *c1, float *c2) {
	volatile float *raw = &ADC_curr_raw[is_second_motor ? 3 : 0];
	float curr0, curr1, curr2;
	if (is_second_motor) {
		curr0 = GET_CURRENT1_M2(); curr1 = GET_CURRENT2_M2(); curr2 = GET_CURRENT3_M2();
	} else {
		curr0 = GET_CURRENT1(); curr1 = GET_CURRENT2(); curr2 = GET_CURRENT3();
	}
#ifdef HW_HAS_DUAL_PARALLEL
	curr0 += GET_CURRENT1_M2(); curr1 += GET_CURRENT2_M2(); curr2 += GET_CURRENT3_M2();
#endif
	motor_now->m_currents_adc[0] = curr0;
	motor_now->m_currents_adc[1] = curr1;
	motor_now->m_currents_adc[2] = curr2;
	curr0 -= conf_now->foc_offsets_current[0];
	curr1 -= conf_now->foc_offsets_current[1];
	curr2 -= conf_now->foc_offsets_current[2];
	raw[0] = curr0;
	raw[1] = curr1;
	raw[2] = curr2;
#ifdef HW_HAS_3_SHUNTS
	motor_now->m_curr_unbalance = curr0 + curr1 + curr2;
#endif
	if (is_second_motor) {
		curr0 *= FAC_CURRENT1_M2; curr1 *= FAC_CURRENT2_M2; curr2 *= FAC_CURRENT3_M2;
	} else {
		curr0 *= FAC_CURRENT1; curr1 *= FAC_CURRENT2; curr2 *= FAC_CURRENT3;
	}
#ifndef HW_HAS_3_SHUNTS
	curr2 = -(curr0 + curr1);
#endif
	*c0 = curr0; *c1 = curr1; *c2 = curr2;
}

#ifdef HFI_SAT_FOC
// A lost sample or an uncertain pole invalidates this measurement. Release
// the bridge so the next command starts with a new coast check and scan.
static __attribute__((cold)) void hfi_stop(bool second) {
	mcpwm_foc_stop_pwm(second);
}

static inline bool hfi_sat_running(const motor_all_state_t *m) {
	return m->m_state == MC_STATE_RUNNING &&
			m->m_conf->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI &&
			!m->m_phase_override && m->m_control_mode < CONTROL_MODE_HANDBRAKE;
}

// The carrier returns between V7 and the next V0. Phase shunts also
// sample its peak here.
FOC_ICODERAM static void hfi_sat_v7_write(hfi_foc_t *h, motor_all_state_t *m, bool second, float curr[3]) {
	(void)second;
	(void)curr;
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
	foc_svm_apply(h->next.x, h->next.y, m, second ? TIM8 : TIM1);
#else
	foc_svm_apply(h->next.x, h->next.y, m, TIM1);
#endif
#ifdef HW_HAS_PHASE_SHUNTS
	const mc_configuration *c = m->m_conf;
#ifdef HW_HAS_DUAL_MOTORS
	if (second) {
		curr[0] = (GET_CURRENT1_M2() - c->foc_offsets_current[0]) * FAC_CURRENT1_M2;
		curr[1] = (GET_CURRENT2_M2() - c->foc_offsets_current[1]) * FAC_CURRENT2_M2;
#ifdef HW_HAS_3_SHUNTS
		curr[2] = (GET_CURRENT3_M2() - c->foc_offsets_current[2]) * FAC_CURRENT3_M2;
#else
		curr[2] = -(curr[0] + curr[1]);
#endif
		return;
	}
#endif
	curr[0] = (GET_CURRENT1() - c->foc_offsets_current[0]) * FAC_CURRENT1;
	curr[1] = (GET_CURRENT2() - c->foc_offsets_current[1]) * FAC_CURRENT2;
#ifdef HW_HAS_3_SHUNTS
	curr[2] = (GET_CURRENT3() - c->foc_offsets_current[2]) * FAC_CURRENT3;
#else
	curr[2] = -(curr[0] + curr[1]);
#endif
#endif
}

// After the compare write. With the observer in charge V7 only decides
// when to return to injection.
static inline __attribute__((always_inline)) void hfi_sat_v7_finish(
		hfi_foc_t *h, motor_all_state_t *m, bool second, bool wrote, const float *curr) {
	if (wrote) {
#ifdef HW_HAS_PHASE_SHUNTS
		hfi_foc_seven(h, m, curr);
#else
		(void)curr;
		hfi_foc_seven(h, m, NULL);
#endif
	} else if (h->observer && !hfi_foc_reenter(h, m)) {
		hfi_stop(second);
	}
}

#ifndef HW_HAS_DUAL_MOTORS
FOC_ICODERAM static __attribute__((noinline)) void hfi_sat_v7_isr(motor_all_state_t *m) {
	if (UTILS_UNLIKELY(!hfi_sat_running(m))) {
		hfi_foc_reset(&m_sat);
		return;
	}
	float curr[3];
	bool wrote = m_sat.injecting;
	if (wrote) {
		hfi_sat_v7_write(&m_sat, m, false, curr);
	}
	hfi_sat_v7_finish(&m_sat, m, false, wrote, curr);
}
#endif
#endif

static inline __attribute__((always_inline)) void adc_int_interpol_finish(
		motor_all_state_t *motor_other, bool is_second_motor, float s, float c) {
	motor_state_t *state_m = &(motor_other->m_motor_state);
	state_m->phase_sin = s;
	state_m->phase_cos = c;
	const float mod_d = state_m->mod_d;
	const float mod_q = state_m->mod_q;
	const float ma = c * mod_d - s * mod_q;
	const float mb = c * mod_q + s * mod_d;
	// foc_svm clamps the duty cycles as this does. The flux observer integrates the stored vector, so it has
	// to be the one that is applied, see control_current.
	if (UTILS_UNLIKELY(motor_other->p_overmod_radius > 1.0f &&
			SQ(ma) + SQ(mb) > SQ(g_foc_k.sqrt3_by_2 * motor_other->m_conf->l_max_duty))) {
		const foc_vec2_t clipped = foc_svm_apply_and_limit(ma, mb, motor_other, NULL);
		state_m->mod_alpha_raw = clipped.a;
		state_m->mod_beta_raw = clipped.b;
	} else {
		state_m->mod_alpha_raw = ma;
		state_m->mod_beta_raw  = mb;
	}

	uint32_t duty1, duty2, duty3;
	foc_svm(ma, mb, motor_other, &duty1, &duty2, &duty3);

#ifdef HW_HAS_DUAL_MOTORS
#ifdef HW_HAS_DUAL_PARALLEL
	if (is_second_motor) {
		TIMER_UPDATE_DUTY_M1(duty1, duty2, duty3);
		TIMER_UPDATE_DUTY_M2(duty1, duty2, duty3);
	}
#else
	foc_svm_write_one(is_second_motor ? TIM1 : TIM8, duty1, duty2, duty3);
#endif
#else
	(void)is_second_motor;
	foc_svm_write_one(TIM1, duty1, duty2, duty3);
#ifdef HW_HAS_DUAL_PARALLEL
	foc_svm_write_one(TIM8, duty1, duty2, duty3);
#endif
#endif
}

static inline __attribute__((always_inline)) float adc_int_interpol_dphi(
		motor_all_state_t *motor_now, motor_all_state_t *motor_other) {
	motor_state_t *state_m = &(motor_other->m_motor_state);
#ifdef FOC_FLUX_OBSERVER
	motor_other->m_flux.first_alpha = state_m->mod_alpha_raw;
	motor_other->m_flux.first_beta = state_m->mod_beta_raw;
	return foc_flux_controls_angle_fast(motor_other) ?
			(1.25f * motor_other->m_flux.speed * motor_other->p_dt) :
			(motor_other->m_speed_est_fast * motor_now->p_dt * 0.5f +
			motor_other->m_phase_out_advance);
#else
	(void)state_m;
	return motor_other->m_speed_est_fast * motor_now->p_dt * 0.5f +
			motor_other->m_phase_out_advance;
#endif
}

static __attribute__((noinline)) void adc_int_interpol_step(
		motor_all_state_t *motor_now, motor_all_state_t *motor_other, bool is_second_motor) {
	const float dphi = adc_int_interpol_dphi(motor_now, motor_other);
	float s, c;
	foc_sincos_fast(motor_other->m_motor_state.phase + dphi, &s, &c);
	adc_int_interpol_finish(motor_other, is_second_motor, s, c);
}

#ifdef HW_HAS_DUAL_MOTORS
FOC_AUX static __attribute__((noinline, cold)) void mcpwm_foc_adc_int_interpol_slow(
		motor_all_state_t *motor_now, motor_all_state_t *motor_other, bool is_second_motor, float dphi) {
	float s, c;
	foc_sincos_fast(motor_other->m_motor_state.phase + dphi, &s, &c);
	adc_int_interpol_finish(motor_other, is_second_motor, s, c);
	control_loop(motor_now, is_second_motor, false);
}

FOC_ICODERAM static __attribute__((noinline)) void mcpwm_foc_adc_int_interpol(
		motor_all_state_t *motor_now, motor_all_state_t *motor_other, bool is_second_motor) {
	if (!motor_other->m_cc_was_hfi) {
		const float dphi = adc_int_interpol_dphi(motor_now, motor_other);
		if (UTILS_UNLIKELY(fabsf(dphi) > 0.50f)) {
			mcpwm_foc_adc_int_interpol_slow(motor_now, motor_other, is_second_motor, dphi);
			return;
		}
		const float u = dphi * dphi;
		const foc_consts_t *fk = &g_foc_k;
		const float sd = dphi * (1.0f - fk->inv_6 * u);
		const float cd = 1.0f + u * (u * fk->inv_24 - 0.5f);
		const motor_state_t *state_m = &(motor_other->m_motor_state);
		const float s0 = state_m->phase_sin;
		const float c0 = state_m->phase_cos;
		adc_int_interpol_finish(motor_other, is_second_motor,
				s0 * cd + c0 * sd, c0 * cd - s0 * sd);
	}
	control_loop(motor_now, is_second_motor, false);
}
#endif

FOC_AUX static __attribute__((noinline)) void adc_int_duty_next(
		motor_all_state_t *motor_other, const mc_configuration *conf_other, bool is_second_motor) {
	motor_other->m_duty_next_set = false;
#ifdef HW_HAS_DUAL_MOTORS
	TIMER_UPDATE_DUTY(is_second_motor ? TIM1 : TIM8,
			motor_other->m_duty1_next, motor_other->m_duty2_next, motor_other->m_duty3_next);
#else
	(void)is_second_motor;
	TIMER_UPDATE_DUTY_M1(motor_other->m_duty1_next, motor_other->m_duty2_next, motor_other->m_duty3_next);
#ifdef HW_HAS_DUAL_PARALLEL
	TIMER_UPDATE_DUTY_M2(motor_other->m_duty1_next, motor_other->m_duty2_next, motor_other->m_duty3_next);
#endif
#endif
#ifdef HW_HAS_PHASE_SHUNTS
#ifdef HW_HAS_DUAL_MOTORS
	float curr0, curr1;
	if (is_second_motor) {
		curr0 = (GET_CURRENT1() - conf_other->foc_offsets_current[0]) * FAC_CURRENT1;
		curr1 = (GET_CURRENT2() - conf_other->foc_offsets_current[1]) * FAC_CURRENT2;
	} else {
		curr0 = (GET_CURRENT1_M2() - conf_other->foc_offsets_current[0]) * FAC_CURRENT1_M2;
		curr1 = (GET_CURRENT2_M2() - conf_other->foc_offsets_current[1]) * FAC_CURRENT2_M2;
	}
#else
	float curr0 = (GET_CURRENT1() - conf_other->foc_offsets_current[0]) * FAC_CURRENT1;
	float curr1 = (GET_CURRENT2() - conf_other->foc_offsets_current[1]) * FAC_CURRENT2;
#endif
	motor_other->m_i_alpha_sample_next = curr0;
	motor_other->m_i_beta_sample_next = ONE_BY_SQRT3 * curr0 + TWO_BY_SQRT3 * curr1;
#else
	(void)conf_other;
#endif
}

// A queued duty takes priority over interpolation, including during handover.
static inline void adc_int_modulation(motor_all_state_t *motor_now, motor_all_state_t *motor_other,
		bool is_second_motor, bool skip_interpolation) {
	FOC_PROFILE_LINE_FINE();
	if (UTILS_UNLIKELY(motor_other->m_duty_next_set)) {
		adc_int_duty_next(motor_other, motor_other->m_conf, is_second_motor);
		skip_interpolation = true;
	}
	FOC_PROFILE_LINE_FINE();
	if (!skip_interpolation && !motor_other->m_cc_was_hfi &&
			motor_other->m_conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL) {
		adc_int_interpol_step(motor_now, motor_other, is_second_motor);
	}
}

#if defined(HW_HAS_DUAL_MOTORS) && defined(HFI_SAT_FOC)
// Finish the peer's V7 after the V0 control or hold, including a V0 fault.
FOC_ICODERAM FOC_AUX static __attribute__((noinline)) void mcpwm_foc_adc_int_dual(
		motor_all_state_t *motor_now, motor_all_state_t *motor_other,
		bool is_second_motor, hfi_foc_t *sat_other) {
	if (UTILS_UNLIKELY(foc_raw_motor == motor_other)) {
		foc_raw_adc(true, NULL);
	}
	// Write the peer's compares before this motor's control, which can
	// run past the peer's timer update.
#ifdef HW_HAS_PHASE_SHUNTS
	float curr[3];
#else
	float *const curr = NULL;
#endif
	const bool injecting = sat_other->injecting;
	bool pending = injecting || sat_other->observer;
	if (pending && UTILS_UNLIKELY(!hfi_sat_running(motor_other))) {
		hfi_foc_reset(sat_other);
		pending = false;
	} else if (injecting) {
		hfi_sat_v7_write(sat_other, motor_other, !is_second_motor, curr);
	}

	adc_int_modulation(motor_now, motor_other, is_second_motor, injecting);
#ifdef HW_HAS_DUAL_PARALLEL
	m_isr_motor = 1;
#endif
	control_loop(motor_now, is_second_motor, false);

	if (pending) {
		hfi_sat_v7_finish(sat_other, motor_other, !is_second_motor, injecting, curr);
	}
}
#else
FOC_ICODERAM static __attribute__((noinline)) void mcpwm_foc_adc_int_slow(
		motor_all_state_t *motor_now, motor_all_state_t *motor_other,
		bool is_second_motor, bool is_v7) {
	adc_int_modulation(motor_now, motor_other, is_second_motor, false);
#ifdef HW_HAS_PHASE_SHUNTS
	if (is_v7 && motor_now->m_conf->foc_control_sample_mode != FOC_CONTROL_SAMPLE_MODE_V0_V7) {
#else
	if (is_v7) {
#endif
		return;
	}
#ifdef HW_HAS_DUAL_PARALLEL
	m_isr_motor = 1;
#endif
	control_loop(motor_now, is_second_motor, is_v7);
}
#endif

FOC_ICODERAM void mcpwm_foc_adc_int_handler(void *p, uint32_t flags) {
	(void)p;
	(void)flags;

	bool is_v7 = !(TIM1->CR1 & TIM_CR1_DIR);

	FOC_PROFILE_BEGIN();

#ifdef HW_HAS_DUAL_MOTORS
	bool is_second_motor = is_v7;
	motor_all_state_t *motor_now = is_second_motor ? (motor_all_state_t*)&m_motor_2 : (motor_all_state_t*)&m_motor_1;
	motor_all_state_t *motor_other = is_second_motor ? (motor_all_state_t*)&m_motor_1 : (motor_all_state_t*)&m_motor_2;
	m_isr_motor = is_second_motor ? 2 : 1;
#ifdef HFI_SAT_FOC
	hfi_foc_t *sat_other = is_second_motor ? &m_sat[0] : &m_sat[1];
#endif
	if (UTILS_LIKELY(
#ifdef HFI_SAT_FOC
			!sat_other->injecting && !sat_other->observer &&
			foc_raw_motor != motor_other &&
#endif
			!motor_other->m_duty_next_set)) {
#ifdef HW_HAS_DUAL_PARALLEL
		m_isr_motor = 1;
#endif
		if (UTILS_UNLIKELY(motor_other->m_conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL)) {
			mcpwm_foc_adc_int_interpol(motor_now, motor_other, is_second_motor);
			return;
		}
		control_loop(motor_now, is_second_motor, false);
		return;
	}
#ifdef HFI_SAT_FOC
	mcpwm_foc_adc_int_dual(motor_now, motor_other, is_second_motor, sat_other);
#else
	mcpwm_foc_adc_int_slow(motor_now, motor_other, is_second_motor, false);
#endif
#else
	motor_all_state_t *motor_other = (motor_all_state_t*)&m_motor_1;
	motor_all_state_t *motor_now = (motor_all_state_t*)&m_motor_1;

	if (UTILS_LIKELY(!is_v7 && !motor_other->m_duty_next_set)) {
#ifdef HW_HAS_DUAL_PARALLEL
		m_isr_motor = 1;
#endif
		control_loop(motor_now, false, false);
		return;
	}
#ifdef HFI_SAT_FOC
	if (is_v7 && (m_sat.injecting || m_sat.observer)) {
		hfi_sat_v7_isr(motor_now);
		return;
	}
	if (UTILS_UNLIKELY(foc_raw_motor && is_v7)) {
		foc_raw_adc(true, NULL);
		return;
	}
#endif
	mcpwm_foc_adc_int_slow(motor_now, motor_other, false, is_v7);
#endif
}

FOC_AUX static __attribute__((noinline)) void apply_phase_modes(
		motor_all_state_t *motor_now, motor_state_t *state_now,
		mc_control_mode control_mode, float dt) {
	if (control_mode == CONTROL_MODE_HANDBRAKE) {
		// Force the phase to 0 in handbrake mode so that the current simply locks the rotor.
		state_now->phase = 0.0;
	} else if (control_mode == CONTROL_MODE_OPENLOOP ||
			control_mode == CONTROL_MODE_OPENLOOP_DUTY) {
		motor_now->m_openloop_angle += dt * motor_now->m_openloop_speed;
		utils_norm_angle_rad((float*)&motor_now->m_openloop_angle);
		state_now->phase = motor_now->m_openloop_angle;
	} else if (control_mode == CONTROL_MODE_OPENLOOP_PHASE ||
			control_mode == CONTROL_MODE_OPENLOOP_DUTY_PHASE) {
		state_now->phase = motor_now->m_openloop_phase;
	}

	if (motor_now->m_phase_override) {
		state_now->phase = motor_now->m_phase_now_override;
	}
}

static __attribute__((noinline)) void control_was_duty_reset(
		motor_all_state_t *motor_now, motor_state_t *state_now, const mc_configuration *conf_now) {
	state_now->vq_int = state_now->vq;
	if (conf_now->foc_cc_decoupling == FOC_CC_DECOUPLING_BEMF ||
			conf_now->foc_cc_decoupling == FOC_CC_DECOUPLING_CROSS_BEMF) {
		state_now->vq_int -= foc_bemf(conf_now, motor_now->m_pll_speed);
	}
	motor_now->m_was_control_duty = false;
}

#ifdef HFI_SAT_FOC
static __attribute__((noinline)) void control_legacy_hfi_phase(
#else
static inline __attribute__((always_inline)) void control_legacy_hfi_phase(
#endif
		motor_all_state_t *motor_now, motor_state_t *state_now,
		const mc_configuration *conf_now, float dt) {
	if (fabsf(RADPS2RPM_f(motor_now->m_speed_est_fast)) > conf_now->foc_sl_erpm_hfi) {
		motor_now->m_hfi.observer_zero_time = 0;
	} else {
		motor_now->m_hfi.observer_zero_time += dt;
	}

	if (motor_now->m_hfi.observer_zero_time < conf_now->foc_hfi_obs_ovr_sec) {
		motor_now->m_hfi.angle = motor_now->m_phase_now_observer;
		motor_now->m_hfi.double_integrator = -motor_now->m_speed_est_fast;
	}

	state_now->phase = foc_correct_encoder(
			motor_now->m_phase_now_observer,
			motor_now->m_hfi.angle,
			motor_now->m_speed_est_fast,
			conf_now->foc_sl_erpm_hfi,
			motor_now);
}

static inline __attribute__((always_inline)) void control_loop_tacho_step(motor_all_state_t *motor_now, int step, int diff) {
	motor_now->m_tacho_step_last = step;
	if (diff > 3) diff -= 6; else if (diff < -2) diff += 6;
	motor_now->m_tachometer += diff;
	motor_now->m_tachometer_abs += abs(diff);
}

#ifdef HFI_SAT_FOC
static __attribute__((noinline)) void control_loop_raw(
		motor_all_state_t *motor_now, bool is_second_motor, float dt,
		float curr0, float curr1, float curr2, int norm_curr_ofs) {
	const float currents[] = {curr0, curr1, curr2};
	ADC_curr_norm_value[0 + norm_curr_ofs] = curr0;
	ADC_curr_norm_value[1 + norm_curr_ofs] = curr1;
	ADC_curr_norm_value[2 + norm_curr_ofs] = curr2;
	ema_step(&motor_now->m_motor_state.v_bus, GET_INPUT_VOLTAGE(), motor_now->p_alpha_v_bus);
	foc_raw_adc(false, currents);
	mc_interface_mc_timer_isr_foc(is_second_motor, dt, GET_INPUT_VOLTAGE());
#if defined HW_HAS_DUAL_MOTORS || defined HW_HAS_DUAL_PARALLEL
	m_isr_motor = 0;
#endif
}
#endif

// Outlined coasting BEMF field-weakening ramp when 1-DOF is configured but inactive.
FOC_AUX static __attribute__((noinline)) void control_loop_fw_bemf_track(
		motor_all_state_t *motor_now, const mc_configuration *conf_now,
		float speed_abs, float bemf, float v_max, float dt) {
	const float i_fw_need = bemf > v_max ? (bemf - v_max) / (motor_now->p_ld * speed_abs) : 0.0f;
	const float i_fw_target = MIN(i_fw_need, conf_now->foc_fw_current_max);
	utils_step_towards((float*)&motor_now->m_i_fw_set, i_fw_target, dt * 20.0f);
	motor_now->m_i_fw_set = MIN(motor_now->m_i_fw_set, i_fw_need);
}

FOC_AUX static __attribute__((noinline, cold)) float control_loop_encoder_angle_slow(
		const motor_all_state_t *motor_now, const mc_configuration *conf_now) {
	float angle_now = conf_now->m_sensor_port_mode == SENSOR_PORT_MODE_TS5700N8501_MULTITURN ?
			encoder_read_deg_multiturn() : motor_now->m_enc_ang_deg;
	utils_norm_angle(&angle_now);
	return angle_now;
}

static inline __attribute__((always_inline)) float control_loop_encoder_angle(
		const motor_all_state_t *motor_now, const mc_configuration *conf_now) {
	const foc_consts_t *fk = &g_foc_k;
	float angle_now = motor_now->m_enc_ang_deg;
	if (UTILS_UNLIKELY(conf_now->m_sensor_port_mode == SENSOR_PORT_MODE_TS5700N8501_MULTITURN ||
			angle_now < 0.0f || angle_now >= fk->enc_360)) {
		angle_now = control_loop_encoder_angle_slow(motor_now, conf_now);
	}
	return angle_now;
}

// The first duty PI step uses the previous preload, including the limit
// in effect when that sample was taken. Only divide when entering PI.
static inline void duty_pi_track(motor_all_state_t *motor, float limit) {
	motor->duty_pi_iq = motor->m_motor_state.iq;
	motor->duty_pi_limit = limit;
	motor->duty_was_pi = false;
}

// Outlined input-current quadratic limiter so set_current_targets doesn't duplicate
// it via jump-threading inside control_loop. Runs from flash at -O2 (ART-cached).
static __attribute__((noinline)) float foc_limit_in_current(
		motor_all_state_t *motor_now, const mc_configuration *conf_now,
		float iq_set_tmp, float p_d, float p_a, float p_b,
		float p_lim, bool over_max, float dt) {
	const float c = p_d - p_lim;
	const float disc = SQ(p_b) - 4.0f * p_a * c;
	float k = 0.0f;
	if (disc > 0.0f && !(over_max && c >= 0.0f)) {
		k = 2.0f * fabsf(c) / (sqrtf(disc) + (over_max ? p_b : -p_b));
	}
	utils_truncate_number(&k, 0.0f, 1.0f);
	iq_set_tmp *= k;

	const float trim_rate = (float)(2.0 * M_PI * 2.0) * dt;
	const float i_bus = motor_now->m_motor_state.i_bus;
	if (over_max) {
		motor_now->m_i_in_trim_max += (conf_now->lo_in_current_max - i_bus) * trim_rate;
		utils_truncate_number_abs(&motor_now->m_i_in_trim_max, 0.25f * fabsf(conf_now->lo_in_current_max));
	} else {
		motor_now->m_i_in_trim_min += (conf_now->lo_in_current_min - i_bus) * trim_rate;
		utils_truncate_number_abs(&motor_now->m_i_in_trim_min, 0.25f * fabsf(conf_now->lo_in_current_min));
	}
	return iq_set_tmp;
}

/**
 * Set the targets of the current controllers from the current setpoints, with field weakening
 * and the current limits. It is not used in 1-DOF control, which has its own limits.
 *
 * @param i_fw
 * The field weakening current.
 */
static inline __attribute__((always_inline)) void set_current_targets(motor_all_state_t *motor_now, float dt,
		float id_set_tmp, float iq_set_tmp, float i_fw) {
	const mc_configuration *conf_now = motor_now->m_conf;
	motor_state_t *state_now = &motor_now->m_motor_state;
	const foc_consts_t *fk = &g_foc_k;
	const float mod_q = state_now->mod_q_filter;

	// The currents are only changed when field weakening is active
	if (i_fw != 0.0) {
//			id_set_tmp -= i_fw;
		// Positive MTPA d current raises the flux, so field weakening reduces it from the start instead of
		// replacing it once larger, which jumped from +id to -id
		id_set_tmp = id_set_tmp > 0.0f ? id_set_tmp - i_fw : utils_max_abs(id_set_tmp, -i_fw);
		iq_set_tmp -= SIGN(mod_q) * i_fw * conf_now->foc_fw_q_current_factor;
	}

	// Apply current limits
#ifdef HFI_SAT_FOC
	hfi_foc_t *sat_now = M_SAT(motor_now);
	if (sat_now->injecting) {
		hfi_foc_limits(sat_now, motor_now, &id_set_tmp, &iq_set_tmp);
	}
#endif

	// Input current from the power balance of the targets:
	// v_bus * i_in = 1.5 * (r * (id^2 + iq^2) + speed * iq * (lambda + (ld - lq) * id))
	// Unlike iq * mod_q it includes the d axis, which is large with MTPA and field weakening. Using
	// id * mod_d instead would close a loop through the modulation that oscillates when braking near
	// the voltage limit. The trims correct the motor parameters from the measured input current.
	const float r = conf_now->foc_motor_r;
	const float p_d = r * SQ(id_set_tmp);
	const float p_a = r * SQ(iq_set_tmp);
	const float p_b = motor_now->m_speed_est_fast * iq_set_tmp *
			(conf_now->foc_motor_flux_linkage + (motor_now->p_ld - motor_now->p_lq) * id_set_tmp);
	const float p_in = p_d + p_a + p_b;
	const float in_to_p = state_now->v_bus * fk->two_by_3;
	const float p_max = (conf_now->lo_in_current_max + motor_now->m_i_in_trim_max) * in_to_p;
	const float p_min = (conf_now->lo_in_current_min + motor_now->m_i_in_trim_min) * in_to_p;

	if (UTILS_UNLIKELY(p_in > p_max || p_in < p_min)) {
		const bool over_max = p_in > p_max;
		iq_set_tmp = foc_limit_in_current(motor_now, conf_now, iq_set_tmp, p_d, p_a, p_b,
				over_max ? p_max : p_min, over_max, dt);
	}

	if (mod_q > 0.0) {
		utils_truncate_number(&iq_set_tmp, conf_now->lo_current_min, conf_now->lo_current_max);
	} else {
		utils_truncate_number(&iq_set_tmp, -conf_now->lo_current_max, -conf_now->lo_current_min);
	}

	const float current_max_abs = motor_now->p_current_max_abs;
	utils_truncate_number_abs(&id_set_tmp, current_max_abs);

	// Limit the length of the current vector. Comparing the squared lengths
	// means that the square root is only calculated when limiting.
	const float iq_max_sq = SQ(current_max_abs) - SQ(id_set_tmp);
	if (SQ(iq_set_tmp) > iq_max_sq) {
		const float iq_max = sqrtf(iq_max_sq);
		iq_set_tmp = iq_set_tmp > 0.0 ? iq_max : -iq_max;
	}

	if (!state_now->id_override_hfi) {
		state_now->id_target = id_set_tmp;
	}
	state_now->iq_target = iq_set_tmp;
}

// The targets for the current controllers when they take over from 1-DOF control, as it does
// not set them. In flash, as it only runs then.
static __attribute__((noinline)) void set_current_targets_after_1dof(motor_all_state_t *motor_now, float dt) {
	// Only the override gives a field weakening current in 1-DOF control, see control_loop
	const float i_fw = motor_now->m_i_fw_override > 0.01 ? motor_now->m_i_fw_override : 0.0;
	set_current_targets(motor_now, dt, motor_now->m_1dof.id_set, motor_now->m_1dof.iq_set, i_fw);
}

#ifdef HFI_SAT_FOC
FOC_AUX static __attribute__((noinline, cold)) void control_loop_no_sat_cold(
		motor_all_state_t *motor_now, const mc_configuration *conf_now,
		hfi_foc_t *sat_now, mc_control_mode control_mode) {
	if (sat_now->injecting || sat_now->observer) {
		hfi_foc_reset(sat_now);
	} else if (conf_now->foc_sensor_mode == FOC_SENSOR_MODE_SENSORLESS &&
			conf_now->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX &&
			!motor_now->m_phase_override && !motor_now->m_phase_observer_override &&
			control_mode < CONTROL_MODE_HANDBRAKE && sat_now->coast_time >= HFI_COAST_TIME) {
		hfi_foc_catch_rotor(sat_now, motor_now);
	}
}

FOC_AUX static __attribute__((noinline, cold)) void control_loop_hfi_abort(
		bool is_second_motor, float dt, float v_in) {
#ifdef HW_HAS_DUAL_MOTORS
	bool over = m_sat[is_second_motor].over;
#else
	bool over = m_sat.over;
#endif
	hfi_stop(is_second_motor);
	if (over) {
		mc_interface_fault_stop(FAULT_CODE_ABS_OVER_CURRENT, is_second_motor, true);
	}
	mc_interface_mc_timer_isr_foc(is_second_motor, dt, v_in);
#if defined HW_HAS_DUAL_MOTORS || defined HW_HAS_DUAL_PARALLEL
	m_isr_motor = 0;
#endif
}
#endif

FOC_ICODERAM static void control_loop(motor_all_state_t *motor_now,
		bool is_second_motor, bool is_v7) {
	mc_configuration *conf_now = motor_now->m_conf;
	motor_state_t *state_now = &motor_now->m_motor_state;
	const foc_consts_t *fk = &g_foc_k;
	(void)is_v7;

	const int norm_curr_ofs = is_second_motor ? 3 : 0;

#ifdef HW_HAS_3_SHUNTS
	volatile TIM_TypeDef *tim = is_second_motor ? TIM8 : TIM1;
#endif

	float fs = motor_now->p_fs;
	float dt = motor_now->p_dt;
#ifdef HFI_SAT_FOC
	hfi_foc_t *sat_now = M_SAT(motor_now);
#endif

	FOC_PROFILE_LINE_FINE();

#if FOC_CONTROL_LOOP_FREQ_DIVIDER > 1
	static int skip = 0;
	if (++skip == FOC_CONTROL_LOOP_FREQ_DIVIDER) {
		skip = 0;
	} else {
		return;
	}

	// This has to be done for the skip function to have any chance at working with the
	// observer and control loops.
	// TODO: Test this.
	dt *= (float)FOC_CONTROL_LOOP_FREQ_DIVIDER;
#endif

	// Reset the watchdog
	timeout_feed_WDT(THREAD_MCPWM);

	// Read the encoder first, so that the ABI counter is read as close to the current samples
	// as possible. SinCos is sampled together with the currents by the ADC.
	const encoder_type_t encoder_type = encoder_is_configured();
	const bool virt_conn = virtual_motor_is_connected();
	if (UTILS_LIKELY(!virt_conn && encoder_type == ENCODER_TYPE_SINCOS)) {
		enc_sincos_read_phase_fast(&encoder_cfg_sincos, motor_now);
	} else if (virt_conn || encoder_type != ENCODER_TYPE_NONE) {
		read_encoder_phase_other(motor_now, conf_now, encoder_type);
	} else {
		motor_now->m_phase_out_advance = 0.0;
	}

#ifdef AD2S1205_SAMPLE_GPIO
	// force a position sample in the AD2S1205 resolver IC (falling edge)
	palClearPad(AD2S1205_SAMPLE_GPIO, AD2S1205_SAMPLE_PIN);
#endif

	float curr0, curr1, curr2;
	read_phase_currents(motor_now, conf_now, is_second_motor, &curr0, &curr1, &curr2);


#ifdef HFI_SAT_FOC
	if (UTILS_UNLIKELY(foc_raw_motor == motor_now)) {
		control_loop_raw(motor_now, is_second_motor, dt, curr0, curr1, curr2, norm_curr_ofs);
		return;
	}

	// All three shunts as they were read, before a current is replaced below
	hfi_vec_t hfi_i;
	if (conf_now->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI) {
		hfi_i = hfi_sat_clarke(curr0, curr1, curr2);
	}
#endif

#ifdef HW_HAS_3_SHUNTS
	bool full_clarke = true;
#else
	bool full_clarke = false;
#endif

	FOC_PROFILE_LINE_FINE();

	// Use the best current samples depending on the modulation state.
#define SHUNT_PICK_THR 900
#ifdef HW_HAS_3_SHUNTS
	if (conf_now->foc_current_sample_mode == FOC_CURRENT_SAMPLE_MODE_HIGH_CURRENT) {
		full_clarke = false;

		// High current sampling mode. Choose the lower currents to derive the highest one
		// in order to be able to measure higher currents (2-3 comparisons instead of up to 6).
		const float i0_abs = fabsf(curr0);
		const float i1_abs = fabsf(curr1);
		const float i2_abs = fabsf(curr2);

		if (i0_abs > i1_abs) {
			if (i0_abs > i2_abs) {
				curr0 = -(curr1 + curr2);
			} else if (i2_abs > i0_abs) {
				curr2 = -(curr0 + curr1);
			}
		} else {
			if (i1_abs > i2_abs) {
				if (i1_abs > i0_abs) {
					curr1 = -(curr0 + curr2);
				}
			} else if (i2_abs > i1_abs) {
				curr2 = -(curr0 + curr1);
			}
		}
	} else if (conf_now->foc_current_sample_mode == FOC_CURRENT_SAMPLE_MODE_LONGEST_ZERO) {
		// Read the timer registers once. They are volatile, so every access is a load.
		const uint32_t ccr1 = tim->CCR1;
		const uint32_t ccr2 = tim->CCR2;
		const uint32_t ccr3 = tim->CCR3;
		const uint32_t ccr_max = motor_now->p_svm_top - SHUNT_PICK_THR;
#ifdef HW_HAS_PHASE_SHUNTS
		if (is_v7) {
			if (ccr1 < SHUNT_PICK_THR || ccr2 < SHUNT_PICK_THR || ccr3 < SHUNT_PICK_THR) {
				full_clarke = false;

				if (ccr1 < ccr2 && ccr1 < ccr3) {
					curr0 = -(curr1 + curr2);
				} else if (ccr2 < ccr1 && ccr2 < ccr3) {
					curr1 = -(curr0 + curr2);
				} else if (ccr3 < ccr1 && ccr3 < ccr2) {
					curr2 = -(curr0 + curr1);
				}
			}
		} else {
			if (ccr1 > ccr_max || ccr2 > ccr_max || ccr3 > ccr_max) {
				full_clarke = false;

				if (ccr1 > ccr2 && ccr1 > ccr3) {
					curr0 = -(curr1 + curr2);
				} else if (ccr2 > ccr1 && ccr2 > ccr3) {
					curr1 = -(curr0 + curr2);
				} else if (ccr3 > ccr1 && ccr3 > ccr2) {
					curr2 = -(curr0 + curr1);
				}
			}
		}
#else
		if (ccr1 > ccr_max || ccr2 > ccr_max || ccr3 > ccr_max) {
			full_clarke = false;

			if (ccr1 > ccr2 && ccr1 > ccr3) {
				curr0 = -(curr1 + curr2);
			} else if (ccr2 > ccr1 && ccr2 > ccr3) {
				curr1 = -(curr0 + curr2);
			} else if (ccr3 > ccr1 && ccr3 > ccr2) {
				curr2 = -(curr0 + curr1);
			}
		}
#endif
	} else if (conf_now->foc_current_sample_mode == FOC_CURRENT_SAMPLE_MODE_BEST_SENSOR) {
#if 0
#ifdef HW_HAS_PHASE_SHUNTS
		if (is_v7) {
			if (tim->CCR1 < SHUNT_PICK_THR ||
				tim->CCR2 < SHUNT_PICK_THR ||
				tim->CCR3 < SHUNT_PICK_THR) {

				full_clarke = false;
				float phase_next = state_now->phase + motor_now->m_speed_est_fast * dt;

				if (tim->CCR1 >= tim->CCR2 && tim->CCR1 >= tim->CCR3) {
					// Curr 0 is best
					curr1 = curr0 * utils_fast_cos(phase_next + DEG2RAD_f(120.0)) / utils_fast_cos(phase_next);
					curr2 = -(curr0 + curr1);
				} else if (tim->CCR2 >= tim->CCR1 && tim->CCR2 >= tim->CCR3) {
					// Curr 1 is best
					curr0 = curr1 * utils_fast_cos(phase_next) / utils_fast_cos(phase_next - DEG2RAD_f(120.0));
					curr2 = -(curr0 + curr1);
				} else if (tim->CCR3 >= tim->CCR1 && tim->CCR3 >= tim->CCR2) {
					// Curr 2 is best
					curr0 = curr2 * utils_fast_cos(phase_next) / utils_fast_cos(phase_next + DEG2RAD_f(120.0));
					curr1 = -(curr0 + curr2);
				}
			}
		} else {
			if (tim->CCR1 > (tim->ARR - SHUNT_PICK_THR) ||
				tim->CCR2 > (tim->ARR - SHUNT_PICK_THR) ||
				tim->CCR3 > (tim->ARR - SHUNT_PICK_THR)) {

				full_clarke = false;
				float phase_next = state_now->phase + motor_now->m_speed_est_fast * dt;

				if (tim->CCR1 <= tim->CCR2 && tim->CCR1 <= tim->CCR3) {
					// Curr 0 is best
					curr1 = curr0 * utils_fast_cos(phase_next - DEG2RAD_f(120.0)) / utils_fast_cos(phase_next);
//					curr1 = state_now->i_abs * utils_fast_sin(-phase_next - DEG2RAD_f(120.0));
					curr2 = -(curr0 + curr1);
				} else if (tim->CCR2 <= tim->CCR1 && tim->CCR2 <= tim->CCR3) {
					// Curr 1 is best
					curr0 = curr1 * utils_fast_cos(phase_next) / utils_fast_cos(phase_next - DEG2RAD_f(120.0));
//					curr0 = state_now->i_abs * utils_fast_sin(-phase_next);
					curr2 = -(curr0 + curr1);
				} else if (tim->CCR3 <= tim->CCR1 && tim->CCR3 <= tim->CCR2) {
					// Curr 2 is best
					curr0 = curr2 * utils_fast_cos(phase_next) / utils_fast_cos(phase_next + DEG2RAD_f(120.0));
//					curr0 = state_now->i_abs * utils_fast_sin(-phase_next);
					curr1 = -(curr0 + curr2);
				}
			}
		}
#else
		if (tim->CCR1 > (tim->ARR - SHUNT_PICK_THR) ||
			tim->CCR2 > (tim->ARR - SHUNT_PICK_THR) ||
			tim->CCR3 > (tim->ARR - SHUNT_PICK_THR)) {

			full_clarke = false;

			float s = state_now->phase_sin;
			float c = state_now->phase_cos;

			float predict_ia = c * state_now->id - s * state_now->iq;
			float predict_ib  = c * state_now->iq + s * state_now->id;

			if (tim->CCR1 <= tim->CCR2 && tim->CCR1 <= tim->CCR3) {
				// Curr 0 is best
				curr1 = -0.5 * predict_ia + SQRT3_BY_2 * predict_ib;
				curr2 = -(curr0 + curr1);
			} else if (tim->CCR2 <= tim->CCR1 && tim->CCR2 <= tim->CCR3) {
				// Curr 1 is best
				curr0 = predict_ia;
				curr2 = -(curr0 + curr1);
			} else if (tim->CCR3 <= tim->CCR1 && tim->CCR3 <= tim->CCR2) {
				// Curr 2 is best
				curr1 = -0.5 * predict_ia + SQRT3_BY_2 * predict_ib;
				curr0 = -(curr1 + curr2);
			}
		}
#endif
#endif
	}
#endif
	
	FOC_PROFILE_LINE_FINE();

	// Store the currents for sampling
	volatile float *norm = &ADC_curr_norm_value[norm_curr_ofs];
	norm[0] = curr0;
	norm[1] = curr1;
	norm[2] = curr2;

	float ia = curr0;
	float ib = curr1;
	float ic = curr2;

	const float v_in = GET_INPUT_VOLTAGE();
	ema_step(&state_now->v_bus, v_in, motor_now->p_alpha_v_bus);
	foc_vbus_inv_update(motor_now, state_now->v_bus);

	const bool encoder_configured = encoder_type != ENCODER_TYPE_NONE;

	FOC_PROFILE_LINE_FINE();

	float phase_wrapped;
	bool running = motor_now->m_state == MC_STATE_RUNNING;
#ifdef HFI_SAT_FOC
	bool use_sat = conf_now->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI &&
			!motor_now->m_phase_override && motor_now->m_control_mode < CONTROL_MODE_HANDBRAKE;
	// Finish measuring the direction of rotation before re-enabling PWM.
	if (use_sat && motor_now->m_pwm_mode == FOC_PWM_DISABLED && sat_now->coast_time < HFI_COAST_TIME) {
		running = false;
	}
#endif
	if (running) {
		if (full_clarke) {
			// Full Clarke Transform
			state_now->i_alpha = fk->inv_3 * (2.0f * ia - ib - ic);
			state_now->i_beta = fk->one_by_sqrt3 * (ib - ic);
		} else {
			// Clarke transform assuming balanced currents
			state_now->i_alpha = ia;
			state_now->i_beta = fk->one_by_sqrt3 * (ia + 2.0f * ib);
		}
#ifdef HFI_SAT_FOC
		const float raw_i_alpha = state_now->i_alpha;
		const float raw_i_beta = state_now->i_beta;
#endif

#ifdef HW_HAS_PHASE_SHUNTS
		// The HFI can sample in V7 too, see hfi_inject
		motor_now->m_i_alpha_sample_with_offset = state_now->i_alpha;
		motor_now->m_i_beta_sample_with_offset = state_now->i_beta;

		if (motor_now->m_i_alpha_beta_has_offset) {
			state_now->i_alpha = 0.5 * (state_now->i_alpha + motor_now->m_i_alpha_sample_next);
			state_now->i_beta = 0.5 * (state_now->i_beta + motor_now->m_i_beta_sample_next);
			motor_now->m_i_alpha_beta_has_offset = false;
		}
#endif

		FOC_PROFILE_LINE_FINE();

		const float duty_now = state_now->duty_now;
		const float duty_abs = fabsf(duty_now);
		const float vq_now = state_now->vq;
		const float speed_fast_now = motor_now->m_pll_speed;
		const mc_control_mode control_mode = motor_now->m_control_mode;

		float id_set_tmp = motor_now->m_id_set;
		float iq_set_tmp = motor_now->m_iq_set;
		state_now->max_duty = conf_now->l_max_duty;

		float duty_abs_filt = ema_next(motor_now->m_duty_abs_filtered, duty_abs, motor_now->p_alpha_duty);
		if (duty_abs_filt > 1.0f) {
			duty_abs_filt = 1.0f;
		}
		motor_now->m_duty_abs_filtered = duty_abs_filt;

		ema_step(&motor_now->m_duty_filtered, duty_now, motor_now->p_alpha_duty);
		utils_truncate_number_abs((float*)&motor_now->m_duty_filtered, 1.0);

		FOC_PROFILE_LINE_FINE();

		// Fast paths for current, speed (above min ERPM), pos, and duty control without PI downramping.
		// Keep the brake history and PI preload in sync with control_mode_other.
		if (UTILS_LIKELY(control_mode == CONTROL_MODE_CURRENT ||
				control_mode == CONTROL_MODE_POS ||
				(control_mode == CONTROL_MODE_SPEED &&
				fabsf(motor_now->m_speed_pid_set_rpm) >= conf_now->s_pid_min_erpm)) ||
				(control_mode == CONTROL_MODE_DUTY &&
				!(fabsf(motor_now->m_duty_cycle_set) < (duty_abs - fk->hall_p01)))) {
			motor_now->m_br_no_duty_samples = 100;
			motor_now->m_br_speed_before = speed_fast_now;
			motor_now->m_br_vq_before = vq_now;
			duty_pi_track(motor_now, conf_now->lo_current_max);
			if (control_mode == CONTROL_MODE_DUTY) {
				motor_now->m_was_control_duty = true;
				state_now->max_duty = motor_now->m_duty_cycle_set;
				iq_set_tmp = motor_now->m_duty_cycle_set > 0.0f ?
						conf_now->lo_current_max : -conf_now->lo_current_max;
			} else if (UTILS_UNLIKELY(motor_now->m_was_control_duty)) {
				control_was_duty_reset(motor_now, state_now, conf_now);
			}
		} else {
			iq_set_tmp = control_mode_other(motor_now, conf_now, control_mode, dt, iq_set_tmp);
		}

		FOC_PROFILE_LINE_FINE();

		// The inductances and the flux at the present currents
		foc_sat_update(motor_now, state_now->id_filter, state_now->iq_filter);

		// Set motor phase
		{
#ifdef HFI_SAT_FOC
			if (use_sat) {
				if (UTILS_UNLIKELY(!hfi_foc_sample_xy(sat_now, motor_now, hfi_i.x, hfi_i.y))) {
					control_loop_hfi_abort(is_second_motor, dt, v_in);
					return;
				}
			} else if (UTILS_UNLIKELY(sat_now->injecting || sat_now->observer ||
					motor_now->m_pwm_mode == FOC_PWM_DISABLED)) {
				control_loop_no_sat_cold(motor_now, conf_now, sat_now, control_mode);
			}
			bool use_observer = !sat_now->injecting && !motor_now->m_phase_override;
#else
			bool use_observer = !motor_now->m_phase_override;
#endif
			if (use_observer) {
				foc_observer_update(state_now->v_alpha, state_now->v_beta,
						state_now->i_alpha, state_now->i_beta,
						dt, &(motor_now->m_observer_state), &motor_now->m_phase_now_observer, motor_now);

				// Compensate from the phase lag caused by the switching frequency. This is important for motors
				// that run on high ERPM compared to the switching frequency.
				motor_now->m_phase_now_observer += motor_now->m_pll_speed * motor_now->p_obs_ofs_dt;
				foc_norm_rad_fast((float*)&motor_now->m_phase_now_observer);
#ifdef FOC_FLUX_OBSERVER
			} else {
				// Reconstruct stator flux from the new angle after an HFI or forced-angle interval.
				motor_now->m_flux.tracking = false;
#endif
			}

			FOC_PROFILE_LINE_FINE();

			switch (conf_now->foc_sensor_mode) {
#ifdef HFI_SAT_FOC
			case FOC_SENSOR_MODE_LC_HFI:
				state_now->phase = motor_now->m_phase_now_observer;
				break;
#endif
			case FOC_SENSOR_MODE_SENSORLESS:
				if (motor_now->m_phase_observer_override) {
					iq_set_tmp = sensor_openloop_assist(motor_now, conf_now, iq_set_tmp);
				} else {
					state_now->phase = motor_now->m_phase_now_observer;
				}
				break;

			case FOC_SENSOR_MODE_HFI:
			case FOC_SENSOR_MODE_HFI_V2:
			case FOC_SENSOR_MODE_HFI_V3:
			case FOC_SENSOR_MODE_HFI_V4:
			case FOC_SENSOR_MODE_HFI_V5:
				control_legacy_hfi_phase(motor_now, state_now, conf_now, dt);
				break;

			case FOC_SENSOR_MODE_ENCODER:
				// The same as in sensor_mode_other, which rotates the motor until the index is found
				if (UTILS_LIKELY(encoder_index_found_fast() || virtual_motor_is_connected())) {
					state_now->phase = foc_correct_encoder_sl(
							motor_now->m_phase_now_observer,
							motor_now->m_phase_now_encoder,
							motor_now->m_speed_est_fast,
							motor_now);
				} else {
					iq_set_tmp = sensor_mode_other(motor_now, conf_now, dt, iq_set_tmp);
				}
				break;

			case FOC_SENSOR_MODE_HALL: {
				const int hall = UTILS_LIKELY(utils_read_hall_fun == utils_read_hall_hw) ?
						utils_read_hall_hw(is_second_motor, conf_now->m_hall_extra_samples) :
						utils_read_hall(is_second_motor, conf_now->m_hall_extra_samples);
				state_now->phase = foc_correct_hall(motor_now->m_phase_now_observer, dt, motor_now, hall);
			} break;

			default:
				// Encoder without index and HFI start
				iq_set_tmp = sensor_mode_other(motor_now, conf_now, dt, iq_set_tmp);
				break;
			}

			// The d axis current can only be set together with the phase.
			// Reload m_control_mode from CCM rather than spilling control_mode across observer/sensor calls.
			const mc_control_mode cm_post = motor_now->m_control_mode;
			if (!motor_now->m_phase_override && cm_post != CONTROL_MODE_OPENLOOP_PHASE) {
				id_set_tmp = 0.0;
			}

			if (UTILS_UNLIKELY(cm_post >= CONTROL_MODE_HANDBRAKE || motor_now->m_phase_override)) {
				apply_phase_modes(motor_now, state_now, cm_post, dt);
			}
#ifdef FOC_FLUX_OBSERVER
			motor_now->m_flux_controls_angle = foc_flux_controls_angle(motor_now);
#endif

			// Reuse the wrapped Park angle for position and tachometer below.
			phase_wrapped = foc_sincos_fast(state_now->phase,
					(float*)&state_now->phase_sin,
					(float*)&state_now->phase_cos);
		}

		FOC_PROFILE_LINE_FINE();

		// Apply MTPA. See: https://github.com/vedderb/bldc/pull/179
		const bool sat_mtpa = conf_now->foc_sat_comp_mode & SAT_COMP_MTPA;
		if (UTILS_UNLIKELY(motor_now->m_id_override_en)) {
			id_set_tmp = motor_now->m_id_override;
		} else if (UTILS_UNLIKELY(conf_now->foc_mtpa_mode != MTPA_MODE_OFF &&
				(conf_now->foc_motor_ld_lq_diff != 0.0 || sat_mtpa) &&
#ifdef HFI_SAT_FOC
				// LC-HFI sets the d current while it injects. MTPA would only take q current away.
				!sat_now->injecting &&
#endif
				motor_now->m_control_mode != CONTROL_MODE_OPENLOOP_PHASE)) {
			// Compute tachometer step before VSQRT #1 so its integer clamp/compare hides behind it.
			int tacho_step = (int)((phase_wrapped + fk->pi) *
					fk->three_by_pi);
			// The maximum torque along the current circle is where
			// (Lq - Ldd) * iq^2 + (Ld - Lqq) * id^2 + 2 * Ldq * id * iq + (lambda - psi_x) * id = 0,
			// with the apparent and incremental inductances of the saturation model at the measured
			// currents with SAT_COMP_MTPA, see foc_sat_update, and else with Lq - Ld = ld_lq_diff and
			// no saturation. It is solved for id at the total current with iq^2 = i^2 - id^2, so that
			// the measured currents only set the inductances. Solved at the measured iq it settles
			// through the currents, and that only converges below 45 degrees, where strongly saturated
			// motors have their MTPA above 50 degrees at peak current. The total current is at most the
			// measured one, and zero until the measured iq has the sign of the target, so that a torque
			// reversal passes through zero current. Holding the d axis current through it raises the
			// current peak.
			const float ld_lq_diff = conf_now->foc_motor_ld_lq_diff;
			const float i_meas_sq = SQ(state_now->id_filter) + SQ(state_now->iq_filter);
			const float i_sq = iq_set_tmp * state_now->iq_filter > 0.0 ? MIN(SQ(iq_set_tmp), i_meas_sq) : 0.0;
			float a = ld_lq_diff;
			float b = ld_lq_diff;
			float lambda = conf_now->foc_motor_flux_linkage;
			if (sat_mtpa) {
				a = motor_now->m_sat.lq - motor_now->m_sat.ldd;
				b = motor_now->m_sat.lqq - motor_now->m_sat.ld;
				lambda += 2.0 * motor_now->m_sat.ldq * state_now->iq_filter - motor_now->m_sat.psi_x;
			}

			// (lambda - sqrt(lambda^2 + 4 * a * (a + b) * i^2)) / (2 * (a + b)), rearranged without the
			// cancellation and the division by a + b, so that id goes to zero with a, and becomes positive
			// when Lq has saturated below Ld. The term under the root is negative only far beyond the
			// measured currents.
			const float root_sq = SQ(lambda) + 4.0 * a * (a + b) * i_sq;
			const float root_sum = lambda + sqrtf(root_sq > 0.0 ? root_sq : 0.0);
			utils_truncate_number_int(&tacho_step, 0, 5);
			const int tacho_diff = tacho_step - motor_now->m_tacho_step_last;
			if (UTILS_UNLIKELY(tacho_diff != 0)) {
				control_loop_tacho_step(motor_now, tacho_step, tacho_diff);
			}

			id_set_tmp = root_sum > 1e-9 ? -2.0 * a * i_sq / root_sum : 0.0;
			// Beyond the measured currents the model can ask for nearly all of the current on the d axis,
			// which leaves little torque. 0.9 of the current is 64 degrees from the q axis, above the MTPA
			// angle of strongly saturated motors at their peak current.
			if (SQ(id_set_tmp) > 0.81 * i_sq) {
				id_set_tmp = SIGN(id_set_tmp) * 0.9 * sqrtf(i_sq);
			}
			uint32_t iq_bits;
			memcpy(&iq_bits, &iq_set_tmp, sizeof(iq_bits));
			float iq_sq = SQ(iq_set_tmp);
			float id_sq = SQ(id_set_tmp);
			float s2 = sqrtf(iq_sq - id_sq);
			const bool dof_act_m = motor_now->m_1dof.active;
			uint32_t fw_ovr_bits;
			memcpy(&fw_ovr_bits, &motor_now->m_i_fw_override, sizeof(fw_ovr_bits));
			const bool skip_fw = dof_act_m && (int32_t)fw_ovr_bits <= 0x3c23d70a;
			if (skip_fw) {
				uint32_t z0 = 0u;
				memcpy(&motor_now->m_i_fw_set, &z0, sizeof(z0));
			}
			const bool iq_neg = (int32_t)iq_bits < 0;
			if (iq_neg) {
				s2 = -s2;
			}
			iq_set_tmp = s2;
			motor_now->m_1dof.id_set = id_set_tmp;
			motor_now->m_1dof.iq_set = iq_set_tmp;
			if (skip_fw) {
				state_now->iq_target = iq_set_tmp;
				goto mtpa_control_current;
			}
			goto mtpa_run_fw;
		}

		{
			// Update tachometer (resolution = 60 deg)
			int step = (int)((phase_wrapped + fk->pi) *
					fk->three_by_pi);
			utils_truncate_number_int(&step, 0, 5);
			const int diff = step - motor_now->m_tacho_step_last;
			if (UTILS_UNLIKELY(diff != 0)) {
				control_loop_tacho_step(motor_now, step, diff);
			}
		}

		motor_now->m_1dof.id_set = id_set_tmp;
		motor_now->m_1dof.iq_set = iq_set_tmp;

mtpa_run_fw:
		FOC_PROFILE_LINE_FINE();

		// Field Weakening
		if (motor_now->m_i_fw_override > fk->hall_p01) {
			motor_now->m_i_fw_set = motor_now->m_i_fw_override;
		} else if (motor_now->m_1dof.active || motor_now->m_id_override_en) {
			// Not used by 1-DOF control. Left over it would hold the currents away from MTPA after leaving 1-DOF.
			motor_now->m_i_fw_set = 0.0;
		} else if (motor_now->p_fw_enabled) {
			if (motor_now->m_duty_abs_filtered > motor_now->p_fw_duty_start ||
					motor_now->m_i_fw_set != 0.0f) {
				foc_run_fw(motor_now, dt);
			}
		} else if (conf_now->foc_fw_current_max > 0.0f || motor_now->m_i_fw_set > 0.0f) {
			const float speed_abs = fabsf(motor_now->m_speed_est_fast);
			const float bemf = conf_now->foc_motor_flux_linkage * speed_abs;
			const float v_max = fk->one_by_sqrt3 * conf_now->l_max_duty * state_now->v_bus;
			if (UTILS_UNLIKELY(bemf > v_max || motor_now->m_i_fw_set > 0.0f)) {
				control_loop_fw_bemf_track(motor_now, conf_now, speed_abs, bemf, v_max, dt);
			}
		}

		if (motor_now->m_1dof.active) {
			// 1-DOF control has its own limits, and the targets are set when it leaves, see control_current.
			// Until then this is for the HFI start check there.
			state_now->iq_target = iq_set_tmp;
		} else {
			set_current_targets(motor_now, dt, id_set_tmp, iq_set_tmp, motor_now->m_i_fw_set);
		}

mtpa_control_current:
		FOC_PROFILE_LINE_FINE();
		control_current(motor_now, dt);
#ifdef HFI_SAT_FOC
		// Give the overcurrent check the instantaneous sample, even when
		// the PI uses the carrier-rejected current.
		if (sat_now->injecting) {
			state_now->i_abs = NORM2_f(raw_i_alpha, raw_i_beta);
		}
#endif
		FOC_PROFILE_LINE_FINE();
	} else {
		// Motor is not running
		phase_wrapped = control_loop_off(motor_now, dt, is_second_motor);
	}

	// Calculate duty cycle. 1-DOF control always applies its maximum, and its request is larger than
	// that of the current controllers with overmodulation.
	if (motor_now->m_1dof.active) {
		state_now->duty_now = SIGN(state_now->vq) * conf_now->l_max_duty;
	} else {
		const float cap = conf_now->l_max_duty;
		float duty;
#ifdef HFI_SAT_FOC
		if (running && sat_now->injecting) {
			duty = MIN(sat_now->mod_mag * motor_now->p_duty_norm, cap);
		} else
#endif
		{
			const float mod_sq = SQ(state_now->mod_d) + SQ(state_now->mod_q);
			const float d_norm = motor_now->p_duty_norm;
			if (mod_sq * (d_norm * d_norm) >= cap * cap) {
				duty = cap;
			} else {
				duty = sqrtf(mod_sq) * d_norm;
			}
		}
		state_now->duty_now = state_now->vq < 0.0f ? -duty : duty;
	}

	float phase_for_speed_est = 0.0;
	switch (conf_now->foc_speed_soure) {
	case FOC_SPEED_SRC_CORRECTED:
		phase_for_speed_est = state_now->phase;
		break;
	case FOC_SPEED_SRC_OBSERVER:
		phase_for_speed_est = motor_now->m_phase_now_observer;
		break;
	};

	// Run PLL and low latency speed estimation together so m_pll_speed stays in a register
	// and both share a single NaN guard.
	{
		float pll_phase = motor_now->m_pll_phase;
		float pll_speed = motor_now->m_pll_speed;
		float diff = phase_for_speed_est - motor_now->m_phase_before_speed_est;
		// A step within 60 degrees is already wrapped and within the limit.
		const float max_diff = fk->hall_pi_3;
		if (UTILS_UNLIKELY(fabsf(diff) > max_diff)) {
			foc_norm_rad_fast(&diff);
			utils_truncate_number_abs(&diff, max_diff);
		}

		const float diff_fs = diff * fs;
		float spd_fast = ema_next(motor_now->m_speed_est_fast, diff_fs, motor_now->p_alpha_speed_fast);
		float spd_faster = ema_next(motor_now->m_speed_est_faster, diff_fs, motor_now->p_alpha_speed_faster);
		if (UTILS_UNLIKELY(UTILS_IS_NAN(pll_phase + pll_speed + spd_fast + spd_faster))) {
			const float z = fk->zero;
			if (UTILS_IS_NAN(pll_phase)) pll_phase = z;
			if (UTILS_IS_NAN(pll_speed)) pll_speed = z;
			if (UTILS_IS_NAN(spd_fast)) spd_fast = z;
			if (UTILS_IS_NAN(spd_faster)) spd_faster = z;
		}
		float delta_theta = phase_for_speed_est - pll_phase;
		foc_norm_rad_fast(&delta_theta);
		pll_phase += (pll_speed + conf_now->foc_pll_kp * delta_theta) * dt;
		foc_norm_rad_fast(&pll_phase);
		pll_speed += conf_now->foc_pll_ki * delta_theta * dt;

		// pll wind-up protection
		utils_truncate_number_abs(&pll_speed, fabsf(spd_fast) * 3.0f);

		motor_now->m_pll_phase = pll_phase;
		motor_now->m_pll_speed = pll_speed;
		motor_now->m_speed_est_fast = spd_fast;
		motor_now->m_speed_est_faster = spd_faster;
		motor_now->m_phase_before_speed_est = phase_for_speed_est;
	}

	FOC_PROFILE_LINE_FINE();

	// Track position control angle
	float angle_now;
	if (UTILS_UNLIKELY(encoder_configured)) {
		angle_now = control_loop_encoder_angle(motor_now, conf_now);
	} else {
		angle_now = phase_wrapped * fk->rad_to_deg;
		if (angle_now < 0.0f) {
			angle_now += fk->enc_360;
		}
	}

	FOC_PROFILE_LINE_FINE();

	if (!motor_now->p_pid_ang_div_active) {
		motor_now->m_pos_pid_now = angle_now;
	} else {
		update_pos_pid_div(motor_now, angle_now);
	}

#ifdef AD2S1205_SAMPLE_GPIO
	// Release sample in the AD2S1205 resolver IC.
	palSetPad(AD2S1205_SAMPLE_GPIO, AD2S1205_SAMPLE_PIN);
#endif

	FOC_PROFILE_LINE();

	mc_interface_mc_timer_isr_foc(is_second_motor, dt, v_in);

	FOC_PROFILE_LINE();

#if defined HW_HAS_DUAL_MOTORS || defined HW_HAS_DUAL_PARALLEL
	m_isr_motor = 0;
#endif
}

#pragma GCC pop_options

// Private functions

// The functions from here to pid_thread run in threads, not in the
// interrupt. With LC-HFI they are compiled for size to make room for the estimator.
#ifdef HFI_SAT_FOC
#pragma GCC push_options
#pragma GCC optimize ("Os")
#endif
static void timer_update(motor_all_state_t *motor, float dt) {
	const mc_configuration *conf_now = motor->m_conf;

	// Follow parameters that were written directly to the configuration
	foc_precalc_live_values(motor);

	// Calculate temperature-compensated parameters here
	if (mc_interface_temp_motor_filtered() > -30.0) {
		float comp_fact = 1.0 + 0.00386 * (mc_interface_temp_motor_filtered() - conf_now->foc_temp_comp_base_temp);
		motor->m_res_temp_comp = conf_now->foc_motor_r * comp_fact;
		motor->m_current_ki_temp_comp = conf_now->foc_current_ki * comp_fact;
	} else {
		motor->m_res_temp_comp = conf_now->foc_motor_r;
		motor->m_current_ki_temp_comp = conf_now->foc_current_ki;
	}

	// Check if it is time to stop the modulation. Notice that modulation is kept on as long as there is
	// field weakening current or 1-DOF control, as the body diodes would brake the motor at that speed.
	utils_sys_lock_cnt();
	utils_step_towards((float*)&motor->m_current_off_delay, 0.0, dt);
	if (!motor->m_phase_override && motor->m_state == MC_STATE_RUNNING &&
			(motor->m_control_mode == CONTROL_MODE_CURRENT ||
					motor->m_control_mode == CONTROL_MODE_CURRENT_BRAKE ||
					motor->m_control_mode == CONTROL_MODE_HANDBRAKE ||
					motor->m_control_mode == CONTROL_MODE_OPENLOOP ||
					motor->m_control_mode == CONTROL_MODE_OPENLOOP_PHASE)) {

		// This is required to allow releasing the motor when cc_min_current is 0
		float min_current = conf_now->cc_min_current;
		if (min_current < 0.001 && get_motor_now()->m_motor_released) {
			min_current = 0.001;
		}

		if (fabsf(motor->m_iq_set) < min_current &&
				fabsf(motor->m_id_set) < min_current &&
				motor->m_i_fw_set < min_current &&
				!motor->m_1dof.active &&
				motor->m_current_off_delay < dt) {
			motor->m_control_mode = CONTROL_MODE_NONE;
			motor->m_state = MC_STATE_OFF;
			stop_pwm_hw(motor);
		}
	}
	utils_sys_unlock_cnt();

	// Use this to study the openloop timers under experiment plot
#if 0
	{
		static bool plot_started = false;
		static int plot_div = 0;
		static float plot_int = 0.0;
		static int get_fw_version_cnt = 0;

		if (commands_get_fw_version_sent_cnt() != get_fw_version_cnt) {
			get_fw_version_cnt = commands_get_fw_version_sent_cnt();
			plot_started = false;
		}

		plot_div++;
		if (plot_div >= 10) {
			plot_div = 0;
			if (!plot_started) {
				plot_started = true;
				commands_init_plot("Time", "Val");
				commands_plot_add_graph("m_min_rpm_timer");
				commands_plot_add_graph("m_min_rpm_hyst_timer");
			}

			commands_plot_set_graph(0);
			commands_send_plot_points(plot_int, motor->m_pid->m_min_rpm_timer);
			commands_plot_set_graph(1);
			commands_send_plot_points(plot_int, motor->m_pid->m_min_rpm_hyst_timer);
			plot_int++;
		}
	}
#endif

	// Use this to study the observer state in a XY-plot
#if 0
	{
		static bool plot_started = false;
		static int plot_div = 0;
		static int get_fw_version_cnt = 0;

		if (commands_get_fw_version_sent_cnt() != get_fw_version_cnt) {
			get_fw_version_cnt = commands_get_fw_version_sent_cnt();
			plot_started = false;
		}

		plot_div++;
		if (plot_div >= 10) {
			plot_div = 0;
			if (!plot_started) {
				plot_started = true;
				commands_init_plot("X1", "X2");
				commands_plot_add_graph("Observer");
				commands_plot_add_graph("Observer Mag");
			}

			commands_plot_set_graph(0);
			commands_send_plot_points(m_motor_1.m_observer_x1, m_motor_1.m_observer_x2);
			float mag = NORM2_f(m_motor_1.m_observer_x1, m_motor_1.m_observer_x2);
			commands_plot_set_graph(1);
			commands_send_plot_points(0.0, mag);
		}
	}
#endif

	float t_lock = conf_now->foc_sl_openloop_time_lock;
	float t_ramp = conf_now->foc_sl_openloop_time_ramp;
	float t_const = conf_now->foc_sl_openloop_time;

	float openloop_current = fabsf(motor->m_motor_state.iq_filter);
	openloop_current += conf_now->foc_sl_openloop_boost_q;
	if (conf_now->foc_sl_openloop_max_q > 0.0) {
		utils_truncate_number(&openloop_current, 0.0, conf_now->foc_sl_openloop_max_q);
	}

	float openloop_rpm_max = utils_map(openloop_current,
			0.0, conf_now->l_current_max,
			conf_now->foc_openloop_rpm_low * conf_now->foc_openloop_rpm,
			conf_now->foc_openloop_rpm);

	utils_truncate_number_abs(&openloop_rpm_max, conf_now->foc_openloop_rpm);

	motor_pid_state_t *pid_ol = motor->m_pid;
	float openloop_rpm = openloop_rpm_max;
	if (conf_now->foc_sensor_mode != FOC_SENSOR_MODE_ENCODER &&
			conf_now->foc_sensor_mode != FOC_SENSOR_MODE_ENCODER_AB) {
		float time_fwd = t_lock + t_ramp + t_const - (pid_ol ? pid_ol->m_min_rpm_timer : 0.0f);
		if (time_fwd < t_lock) {
			openloop_rpm = 0.0;
		} else if (time_fwd < (t_lock + t_ramp)) {
			openloop_rpm = utils_map(time_fwd, t_lock,
					t_lock + t_ramp, 0.0, openloop_rpm);
		}
	}

	utils_truncate_number_abs(&openloop_rpm, openloop_rpm_max);

	float add_min_speed = 0.0;
	if (motor->m_motor_state.duty_now > 0.0) {
		add_min_speed = RPM2RADPS_f(openloop_rpm) * dt;
	} else {
		add_min_speed = -RPM2RADPS_f(openloop_rpm) * dt;
	}

	// Open loop encoder angle for when the index is not found
	motor->m_phase_now_encoder_no_index += add_min_speed;
	utils_norm_angle_rad((float*)&motor->m_phase_now_encoder_no_index);

	if (pid_ol) {
		if (fabsf(motor->m_pll_speed) < RPM2RADPS_f(openloop_rpm_max) &&
				pid_ol->m_min_rpm_hyst_timer < conf_now->foc_sl_openloop_hyst) {
			pid_ol->m_min_rpm_hyst_timer += dt;
		} else if (pid_ol->m_min_rpm_hyst_timer > 0.0) {
			pid_ol->m_min_rpm_hyst_timer -= dt;
		}

		// Don't use this in brake mode.
		if (motor->m_control_mode == CONTROL_MODE_CURRENT_BRAKE ||
				(motor->m_state == MC_STATE_RUNNING && fabsf(motor->m_motor_state.duty_now) < 0.001)) {
			pid_ol->m_min_rpm_hyst_timer = 0.0;
			pid_ol->m_min_rpm_timer = 0.0;
			motor->m_phase_observer_override = false;
		}

		bool started_now = false;
		if (pid_ol->m_min_rpm_hyst_timer >= conf_now->foc_sl_openloop_hyst &&
				pid_ol->m_min_rpm_timer <= 0.0001) {
			pid_ol->m_min_rpm_timer = t_lock + t_ramp + t_const;
			started_now = true;
		}

		if (motor->m_state != MC_STATE_RUNNING) {
			pid_ol->m_min_rpm_timer = 0.0;
		}

		if (pid_ol->m_min_rpm_timer > 0.0) {
			motor->m_phase_now_observer_override += add_min_speed;

			// When the motor gets stuck it tends to be 90 degrees off, so start the open loop
			// sequence by correcting with 60 degrees.
			if (started_now) {
				if (motor->m_motor_state.duty_now > 0.0) {
					motor->m_phase_now_observer_override += M_PI / 3.0;
				} else {
					motor->m_phase_now_observer_override -= M_PI / 3.0;
				}
			}

			utils_norm_angle_rad((float*)&motor->m_phase_now_observer_override);
			motor->m_phase_observer_override = true;
			pid_ol->m_min_rpm_timer -= dt;
			pid_ol->m_min_rpm_hyst_timer = 0.0;

			// Set observer state to help it start tracking when leaving open loop.
			float s, c;
			utils_fast_sincos_better(motor->m_phase_now_observer_override + SIGN(motor->m_motor_state.duty_now) * M_PI / 4.0, &s, &c);
			motor->m_observer_x1_override = c * conf_now->foc_motor_flux_linkage;
			motor->m_observer_x2_override = s * conf_now->foc_motor_flux_linkage;
		} else {
			motor->m_phase_now_observer_override = motor->m_phase_now_observer;
			motor->m_phase_observer_override = false;
		}
	}

	// Samples
	if (motor->m_state == MC_STATE_RUNNING) {
		const volatile float vd_tmp = motor->m_motor_state.vd;
		const volatile float vq_tmp = motor->m_motor_state.vq;
		const volatile float id_tmp = motor->m_motor_state.id;
		const volatile float iq_tmp = motor->m_motor_state.iq;

		motor->m_samples.avg_current_tot += NORM2_f(id_tmp, iq_tmp);
		motor->m_samples.avg_voltage_tot += NORM2_f(vd_tmp, vq_tmp);
		motor->m_samples.sample_num++;
	}

	// Observer gain scaling, based on bus voltage and duty cycle
	float gamma_tmp = utils_map(fabsf(motor->m_motor_state.duty_now),
								0.0, 40.0 / motor->m_motor_state.v_bus,
								0, conf_now->foc_observer_gain);
	if (gamma_tmp < (conf_now->foc_observer_gain_slow * conf_now->foc_observer_gain)) {
		gamma_tmp = conf_now->foc_observer_gain_slow * conf_now->foc_observer_gain;
	}

	// 4.0 scaling is kind of arbitrary, but it should make configs from old VESC Tools more likely to work.
	motor->m_gamma_now = gamma_tmp * 4.0;

	// Run resistance observer
	// See "An adaptive flux observer for the permanent magnet synchronous motor"
	// https://doi.org/10.1002/acs.2587
	if (motor->m_pid) {
		motor_pid_state_t *pid = motor->m_pid;
		float res_est_gain = 0.00002;
		float i_abs_sq = SQ(motor->m_motor_state.i_abs);
		pid->m_res_est = pid->m_r_est_state - 0.5 * res_est_gain * conf_now->foc_motor_l * i_abs_sq;
		float res_dot = -res_est_gain * (pid->m_res_est * i_abs_sq + motor->m_speed_est_fast *
				(motor->m_motor_state.i_beta * motor->m_observer_state.x1 - motor->m_motor_state.i_alpha * motor->m_observer_state.x2) -
				(motor->m_motor_state.i_alpha * motor->m_motor_state.v_alpha + motor->m_motor_state.i_beta * motor->m_motor_state.v_beta));
		pid->m_r_est_state += res_dot * dt;

		utils_truncate_number(&pid->m_r_est_state, conf_now->foc_motor_r * 0.25, conf_now->foc_motor_r * 3.0);
	}

	// Current offset calibration if motor is undriven
	if (motor->m_state == MC_STATE_OFF && (motor->m_conf->foc_offsets_cal_mode & (1 << 2))) {
		ema_step(&motor->m_conf->foc_offsets_current[0], motor->m_currents_adc[0], 0.0001);
		ema_step(&motor->m_conf->foc_offsets_current[1], motor->m_currents_adc[1], 0.0001);
		ema_step(&motor->m_conf->foc_offsets_current[2], motor->m_currents_adc[2], 0.0001);
	}
}

static THD_FUNCTION(timer_thread, arg) {
	(void)arg;

	chRegSetThreadName("foc timer");

	while (!chThdShouldTerminateX()) {
		const float dt = 0.001;

		mc_interface_select_motor_thread(1);
		timer_update((motor_all_state_t*)&m_motor_1, dt);
#ifdef HW_HAS_DUAL_MOTORS
		mc_interface_select_motor_thread(2);
		timer_update((motor_all_state_t*)&m_motor_2, dt);
#endif

#ifdef HW_HAS_INPUT_CURRENT_SENSOR
		static uint16_t delay_current_offset_measurement = 0;

		if (delay_current_offset_measurement < 1000) {
			delay_current_offset_measurement++;
		} else {
			if (delay_current_offset_measurement == 1000) {
				delay_current_offset_measurement++;
				MEASURE_INPUT_CURRENT_OFFSET();
			}
		}
#endif

		chThdSleepMilliseconds(1);
	}
}

static void hfi_update(volatile motor_all_state_t *motor, float dt) {
	(void)dt;
	float rpm_abs = fabsf(RADPS2RPM_f(motor->m_speed_est_fast));

	if (rpm_abs > motor->m_conf->foc_sl_erpm_hfi) {
		motor->m_hfi.angle = motor->m_phase_now_observer;
		motor->m_hfi.double_integrator = -motor->m_speed_est_fast;
	}

	if (motor->m_hfi.ready) {
		bool est_done = motor->m_hfi.est_done_cnt >= motor->m_conf->foc_hfi_start_samples;

		if ((motor->m_conf->foc_sensor_mode == FOC_SENSOR_MODE_HFI_V4 ||
				motor->m_conf->foc_sensor_mode == FOC_SENSOR_MODE_HFI_V5) &&
				est_done) {
			// Nothing done here, the update is done in the interrupt.
		} else if ((motor->m_conf->foc_sensor_mode == FOC_SENSOR_MODE_HFI_V2 ||
				motor->m_conf->foc_sensor_mode == FOC_SENSOR_MODE_HFI_V3) &&
				est_done) {
			// Nothing done here, the update is done in the interrupt.

			// Enable to set the observer position to the HFI angle for plotting the error in the position plot RT page in VESC Tool. Just
			// remember that enabling this will make the transition to using the observer bad.
#if 0
			float s, c;
			utils_fast_sincos_better(motor->m_hfi.angle, &s, &c);
			motor->m_observer_x1 = c * motor->m_conf->foc_motor_flux_linkage;
			motor->m_observer_x2 = s * motor->m_conf->foc_motor_flux_linkage;
#endif

			// Enable to plot the sample together with encoder position
#if 0

			commands_plot_set_graph(0);
			commands_send_plot_points(motor->m_hfi_plot_sample, ind_a);
			commands_plot_set_graph(1);
			commands_send_plot_points(motor->m_hfi_plot_sample, RAD2DEG_f(motor->m_phase_now_encoder) / 4e6);
			motor->m_hfi_plot_sample++;
#endif
		} else {
			if (motor->m_conf->foc_hfi_amb_mode == FOC_AMB_MODE_SIX_VECTOR || est_done) {
				float real_bin1, imag_bin1, real_bin2, imag_bin2;
				motor->m_hfi.fft_bin1_func((float*)motor->m_hfi.buffer, &real_bin1, &imag_bin1);
				motor->m_hfi.fft_bin2_func((float*)motor->m_hfi.buffer, &real_bin2, &imag_bin2);

				float mag_bin_1 = NORM2_f(imag_bin1, real_bin1);
				float angle_bin_1 = -utils_fast_atan2(imag_bin1, real_bin1);

				//float mag_bin_2 = NORM2_f(imag_bin2, real_bin2);
				float angle_bin_2 = -utils_fast_atan2(imag_bin2, real_bin2) / 2.0;

				// Assuming this thread is much faster than it takes to fill the HFI buffer completely,
				// we should lag 1/2 HFI buffer behind in phase. Compensate for that here.
				float dt_sw;
				if (motor->m_conf->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
					dt_sw = 1.0 / motor->m_conf->foc_f_zv;
				} else {
					dt_sw = 1.0 / (motor->m_conf->foc_f_zv / 2.0);
				}
				angle_bin_2 += motor->m_pll_speed * ((float)motor->m_hfi.samples / 2.0) * dt_sw;

				if (fabsf(utils_angle_difference_rad(angle_bin_2 + M_PI, motor->m_hfi.angle)) <
						fabsf(utils_angle_difference_rad(angle_bin_2, motor->m_hfi.angle))) {
					angle_bin_2 += M_PI;
				}

				if (motor->m_hfi.est_done_cnt < motor->m_conf->foc_hfi_start_samples) {
					motor->m_hfi.est_done_cnt++;

					if (fabsf(utils_angle_difference_rad(angle_bin_2, angle_bin_1)) > (M_PI / 2.0)) {
						motor->m_hfi.flip_cnt++;
					}
				}

				if (motor->m_hfi.est_done_cnt >= motor->m_conf->foc_hfi_start_samples) {
					if (motor->m_hfi.flip_cnt >= (motor->m_conf->foc_hfi_start_samples / 2)) {
						angle_bin_2 += M_PI;
					}
					motor->m_hfi.flip_cnt = 0;

					if (motor->m_conf->foc_sensor_mode == FOC_SENSOR_MODE_HFI_START) {
						float s, c;
						utils_fast_sincos_better(angle_bin_2, &s, &c);
						motor->m_observer_state.x1 = c * motor->m_conf->foc_motor_flux_linkage;
						motor->m_observer_state.x2 = s * motor->m_conf->foc_motor_flux_linkage;
					}
				}

				motor->m_hfi.angle = angle_bin_2;
				utils_norm_angle_rad((float*)&motor->m_hfi.angle);

				// As angle_bin_1 is based on saturation, it is only accurate when the motor current is low. It
				// might be possible to compensate for that, which would allow HFI on non-salient motors.
				//			m_hfi.angle = angle_bin_1;

				if (motor->m_hfi_plot_en == 1) {
					static float hfi_plot_div = 0;
					hfi_plot_div++;

					if (hfi_plot_div >= 8) {
						hfi_plot_div = 0;

						float real_bin0, imag_bin0;
						motor->m_hfi.fft_bin0_func((float*)motor->m_hfi.buffer, &real_bin0, &imag_bin0);
						float offset = real_bin0;
						float amplitude = NORM2_f(real_bin2, imag_bin2) * 2.0;
						float Ld_est = 1.0 / (offset + amplitude);
						float Lq_est = 1.0 / (offset - amplitude);

						float L_est = (Ld_est + Lq_est) / 2.0;
						float ld_lq_diff = (Lq_est - Ld_est);

						commands_plot_set_graph(0);
						commands_send_plot_points(motor->m_hfi_plot_sample, motor->m_hfi.angle);

						commands_plot_set_graph(1);
						commands_send_plot_points(motor->m_hfi_plot_sample, angle_bin_1);

						commands_plot_set_graph(2);
						commands_send_plot_points(motor->m_hfi_plot_sample, ld_lq_diff * 1e6);

						commands_plot_set_graph(3);
						commands_send_plot_points(motor->m_hfi_plot_sample, (0.5 / mag_bin_1) * 1e6);

						commands_plot_set_graph(4);
						commands_send_plot_points(motor->m_hfi_plot_sample, L_est * 1e6);

						motor->m_hfi_plot_sample++;
					}
				} else if (motor->m_hfi_plot_en == 2) {
					static float hfi_plot_div = 0;
					hfi_plot_div++;

					if (hfi_plot_div >= 8) {
						hfi_plot_div = 0;

						if (motor->m_hfi_plot_sample >= motor->m_hfi.samples) {
							motor->m_hfi_plot_sample = 0;
						}

						commands_plot_set_graph(0);
						commands_send_plot_points(motor->m_hfi_plot_sample, motor->m_hfi.buffer_current[(int)motor->m_hfi_plot_sample]);

						commands_plot_set_graph(1);
						commands_send_plot_points(motor->m_hfi_plot_sample, motor->m_hfi.buffer[(int)motor->m_hfi_plot_sample] * 1e6);

						motor->m_hfi_plot_sample++;
					}
				}
			} else {
				// In m_hfi.buffer[10] Temporary sample storage
				// In m_hfi.buffer[1] The sample sum for the positive current are integrated
				// In m_hfi.buffer[2] Sample counter
				// In m_hfi.buffer[3] The sample sum for the negative (or 0) current are integrated
				// In m_hfi.buffer[4] Sample counter
				// In m_hfi.buffer[5] Last sum positive
				// In m_hfi.buffer[6] Last sum negative
				// In m_hfi.buffer[7] Last difference

				// This version uses positive and negative D-current. For some reason the HFI is not as stable when
				// running negative D-current.
				if (motor->m_conf->foc_hfi_amb_mode == FOC_AMB_MODE_D_DOUBLE_PULSE) {
					if (motor->m_hfi.est_done_cnt < (motor->m_conf->foc_hfi_start_samples * 0.2)) {
						motor->m_hfi.buffer[1] = 0.0;
						motor->m_hfi.buffer[2] = 0.0;
						motor->m_hfi.buffer[3] = 0.0;
						motor->m_hfi.buffer[4] = 0.0;
						motor->m_hfi.ind = 10;
						motor->m_motor_state.id_override_hfi = true;
						motor->m_motor_state.id_target = 0.0;
					} else if (motor->m_hfi.est_done_cnt < (motor->m_conf->foc_hfi_start_samples * 0.5)) {
						motor->m_motor_state.id_override_hfi = true;
						motor->m_motor_state.id_target = motor->m_conf->foc_hfi_amb_current;
						motor->m_hfi.ind = 1;
					} else if (motor->m_hfi.est_done_cnt < (motor->m_conf->foc_hfi_start_samples * 0.7)) {
						motor->m_motor_state.id_override_hfi = true;
						motor->m_motor_state.id_target = 0.0;
						motor->m_hfi.ind = 10;
					} else {
//						if (motor->m_hfi.ind == 10) {
//							// Flip the angle when doing the negative part as the HFI
//							// is less stable with negative D-axis current in the axis
//							// that we treat as the D-axis.
//							float angle_new = motor->m_hfi.angle + M_PI;
//							utils_norm_angle_rad(&angle_new);
//							motor->m_hfi.angle = angle_new;
//						}
						motor->m_motor_state.id_override_hfi = true;
						motor->m_motor_state.id_target = -motor->m_conf->foc_hfi_amb_current;
						motor->m_hfi.ind = 3;
					}
				} else {
					// This version uses positive and zero D-current
					if (motor->m_hfi.est_done_cnt < (motor->m_conf->foc_hfi_start_samples * 0.2)) {
						motor->m_hfi.buffer[1] = 0.0;
						motor->m_hfi.buffer[2] = 0.0;
						motor->m_hfi.buffer[3] = 0.0;
						motor->m_hfi.buffer[4] = 0.0;
						motor->m_hfi.ind = 10;
						motor->m_motor_state.id_override_hfi = true;
						motor->m_motor_state.id_target = 0.0;
					} else if (motor->m_hfi.est_done_cnt < (motor->m_conf->foc_hfi_start_samples * 0.6)) {
						motor->m_motor_state.id_override_hfi = true;
						motor->m_motor_state.id_target = motor->m_conf->foc_hfi_amb_current;
						motor->m_hfi.ind = 1;
					} else {
						motor->m_motor_state.id_override_hfi = true;
						motor->m_motor_state.id_target = 0.0;
						motor->m_hfi.ind = 3;
					}
				}

				// When the phase sampled into buffer[3] starts in this pass it has no samples yet, so
				// finishing now would divide by zero and skip the flip check.
				const bool waiting_for_samples = motor->m_hfi.ind == 3 && motor->m_hfi.buffer[4] < 0.5;

				if (motor->m_hfi.est_done_cnt < motor->m_conf->foc_hfi_start_samples && !waiting_for_samples) {
					motor->m_hfi.est_done_cnt++;
				}

				if (motor->m_hfi.est_done_cnt >= motor->m_conf->foc_hfi_start_samples) {
					motor->m_motor_state.id_override_hfi = false;
					motor->m_hfi.ind = 0;

					motor->m_hfi.buffer[5] = motor->m_hfi.buffer[1] / motor->m_hfi.buffer[2];
					motor->m_hfi.buffer[6] = motor->m_hfi.buffer[3] / motor->m_hfi.buffer[4];
					float diff = (motor->m_hfi.buffer[6] - motor->m_hfi.buffer[5]) / motor->m_hfi.buffer[6];
					motor->m_hfi.buffer[7] = diff;

					motor->m_hfi.buffer[1] = 0.0;
					motor->m_hfi.buffer[2] = 0.0;
					motor->m_hfi.buffer[3] = 0.0;
					motor->m_hfi.buffer[4] = 0.0;

					// The single pulse version will only saturate if we are aligned. Therefore we offset
					// the signal with 15% (could be a configurable number...) as a reasonable threshold.
					if (motor->m_conf->foc_hfi_amb_mode == FOC_AMB_MODE_D_SINGLE_PULSE) {
						diff += (float)motor->m_conf->foc_hfi_amb_tres / 100.0;
					}

					// A flip has already been done in double pulse mode
//					if (motor->m_conf->foc_hfi_amb_mode == FOC_AMB_MODE_D_DOUBLE_PULSE) {
//						diff = -diff;
//					}

					// Flip if needed
					if (diff > 0.0) {
						float angle_new = motor->m_hfi.angle + M_PI;
						utils_norm_angle_rad(&angle_new);
						motor->m_hfi.angle = angle_new;
					}
				}
			}
		}
	} else {
		motor->m_hfi.angle = motor->m_phase_now_observer;
		motor->m_hfi.double_integrator = -motor->m_speed_est_fast;
		motor->m_motor_state.id_override_hfi = false;
	}
}

static THD_FUNCTION(hfi_thread, arg) {
	(void)arg;

	chRegSetThreadName("foc hfi");

	uint32_t t_last = timer_time_now();

	while (!chThdShouldTerminateX()) {
		float dt = timer_seconds_elapsed_since(t_last);
		t_last = timer_time_now();

		hfi_update(&m_motor_1, dt);
#ifdef HW_HAS_DUAL_MOTORS
		hfi_update(&m_motor_2, dt);
#endif

		chThdSleepMicroseconds(500);
	}
}

static THD_FUNCTION(pid_thread, arg) {
	(void)arg;

	chRegSetThreadName("foc pid");

	uint32_t last_time = timer_time_now();

	while (!chThdShouldTerminateX()) {
		switch (m_motor_1.m_conf->sp_pid_loop_rate) {
		case PID_RATE_25_HZ: chThdSleepMicroseconds(1000000 / 25); break;
		case PID_RATE_50_HZ: chThdSleepMicroseconds(1000000 / 50); break;
		case PID_RATE_100_HZ: chThdSleepMicroseconds(1000000 / 100); break;
		case PID_RATE_250_HZ: chThdSleepMicroseconds(1000000 / 250); break;
		case PID_RATE_500_HZ: chThdSleepMicroseconds(1000000 / 500); break;
		case PID_RATE_1000_HZ: chThdSleepMicroseconds(1000000 / 1000); break;
		case PID_RATE_2500_HZ: chThdSleepMicroseconds(1000000 / 2500); break;
		case PID_RATE_5000_HZ: chThdSleepMicroseconds(1000000 / 5000); break;
		case PID_RATE_10000_HZ: chThdSleepMicroseconds(1000000 / 10000); break;
		}

		float dt = timer_seconds_elapsed_since(last_time);
		last_time = timer_time_now();

		bool index_found = encoder_index_found();
		foc_run_pid_control_pos(index_found, dt, (motor_all_state_t*)&m_motor_1);
		foc_run_pid_control_speed(index_found, dt, (motor_all_state_t*)&m_motor_1);
#ifdef HW_HAS_DUAL_MOTORS
		foc_run_pid_control_pos(index_found, dt, (motor_all_state_t*)&m_motor_2);
		foc_run_pid_control_speed(index_found, dt, (motor_all_state_t*)&m_motor_2);
#endif
	}
}

#ifdef HFI_SAT_FOC
#pragma GCC pop_options
#endif

static __attribute__((noinline)) bool control_current_legacy_hfi(
		motor_all_state_t *motor, motor_state_t *state_m, const mc_configuration *conf_now) {
	float abs_rpm = fabsf(RADPS2RPM_f(motor->m_speed_est_fast));
	bool do_hfi = (conf_now->foc_sensor_mode != FOC_SENSOR_MODE_HFI_START ||
			(motor->m_control_mode != CONTROL_MODE_CURRENT_BRAKE &&
			fabsf(state_m->iq_target) > conf_now->cc_min_current)) &&
			!motor->m_phase_override &&
			abs_rpm < (conf_now->foc_sl_erpm_hfi * (motor->m_cc_was_hfi ? 1.8f : 1.5f));
	bool hfi_est_done = motor->m_hfi.est_done_cnt >= conf_now->foc_hfi_start_samples;
	if (do_hfi && !hfi_est_done) {
		state_m->iq_target = 0.0f;
	} else if (conf_now->foc_sensor_mode == FOC_SENSOR_MODE_HFI_START) {
		do_hfi = false;
	}
	return do_hfi;
}

#ifdef HW_HAS_PHASE_FILTERS
static __attribute__((noinline)) void control_current_pf_fault(
		const motor_all_state_t *motor, float v_mag_mod, float v_mag_filter) {
	mc_interface_set_fault_info("v_mag_mod: %.2f, v_mag_filter: %.2f", 2, v_mag_mod, v_mag_filter);
	mc_interface_fault_stop(FAULT_CODE_PHASE_FILTER, &m_motor_1 != motor, true);
}
static __attribute__((noinline, cold)) void control_current_pf_fault_sq(
		const motor_all_state_t *motor, float mod_mag_sq, float v_23, float v_scale) {
	const float mod_mag = sqrtf(mod_mag_sq);
	control_current_pf_fault(motor, mod_mag * v_23, mod_mag * v_scale);
}
#endif

static __attribute__((noinline)) void control_current_pwm_mode(
		motor_all_state_t *motor, const mc_configuration *conf_now, bool do_hfi) {
	if (virtual_motor_is_connected()) return;
	const motor_state_t *state_m = &motor->m_motor_state;
	if (conf_now->foc_short_ls_on_zero_duty && !do_hfi &&
			foc_svm_is_zero(state_m->mod_alpha_raw, state_m->mod_beta_raw, motor)) {
		if (motor->m_pwm_mode != FOC_PWM_FULL_BRAKE) full_brake_hw(motor);
	} else if (motor->m_pwm_mode != FOC_PWM_ENABLED) {
		start_pwm_hw(motor);
	}
}

#ifdef FOC_FLUX_OBSERVER
static __attribute__((noinline, cold)) float control_2dof_dt_taper(
		const motor_all_state_t *motor, float kp, float loss, float prop, float half) {
	// Taper the correction away below a resolvable q current step.
	float lsb = fabsf(FAC_CURRENT) * motor->p_lq * motor->p_fs;
	const float tapered = 2.f * loss - lsb;
	if (half < tapered) {
		loss = MIN(loss, tapered);
		// Fade above the q-axis current loop bandwidth, keeping
		// the total q voltage monotone in requested current.
		float rotation = fabsf(motor->m_pll_speed) * motor->p_lq;
		if (rotation > kp) {
			loss *= kp / rotation;
		}
		float q = 4.f * prop;
		utils_truncate_number_abs(&q, MAX(0.f, loss - half));
		return q;
	}
	return 0.0f;
}
#endif

/**
 * The d and q axis current controllers. Not used in 1-DOF mode, see foc_1dof_update.
 */
FOC_ICODERAM static void control_2dof(motor_all_state_t *motor, float dt, float max_v_mag,
		float Ierr_d, float Ierr_q, bool use_flux) {
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf_now = motor->m_conf;
	const foc_consts_t *fk = &g_foc_k;
	(void)use_flux;
	(void)fk;

	float ki = conf_now->foc_current_ki;
	if (conf_now->foc_temp_comp) {
		ki = motor->m_current_ki_temp_comp;
	}

	float ki_dt = ki * dt;
	state_m->vd_int += Ierr_d * ki_dt;

	// Feedback (PI controller). No D action needed because the plant is a first order system (tf = 1/(Ls+R))
	float kp = conf_now->foc_current_kp;
#ifdef FOC_FLUX_OBSERVER
#if FOC_CONTROL_LOOP_FREQ_DIVIDER <= 1
	if (use_flux) {
		// At high electrical speed voltage model errors turn faster than
		// the PI loop can reject them. Raise its bandwidth with speed,
		// bounded by the d-axis sample delay and the configured gain.
		float speed = fabsf(motor->m_flux.speed);
		float speed_kp = .75f * speed * conf_now->foc_motor_l;

		// Taper the pickup correction as d current is commanded for
		// field weakening. The winding already supplies R of damping.
		float d = fabsf(state_m->id_target) * motor->p_flux_current_inv;
		float pickup_kp = speed * motor->p_flux_kp_per_rad * (1.f - d) - conf_now->foc_motor_r;
		speed_kp = MAX(speed_kp, pickup_kp);
		float rate_limit = -fk->dof_trim_lo * motor->p_fs;

		// Below kp the speed term has no effect, even before limiting it.
		// Keep the min/max comparisons for unordered inputs.
		if (!(speed_kp < kp)) {
			float limit = MIN(rate_limit * motor->p_ld, 4.f * kp);
			kp = MAX(kp, MIN(speed_kp, limit));
		}

		// Under load the incremental Lq can fall below Ld. Apply the
		// same delay bound to the current loop once a slope is available.
		if (motor->m_flux.lqq > 0.f) {
			float limit = rate_limit * motor->m_flux.lqq;
			kp = MIN(kp, limit);
		}
	}
#endif
#endif
	state_m->vq_int += Ierr_q * ki_dt;

	// With SAT_COMP_CC_KP Kp of each axis follows its incremental inductance, see foc_sat_update,
	// over the motor inductance that Kp is tuned for, and Ki stays, so that Ki / Kp follows R / L and
	// the bandwidth stays. At most Kp at zero current, so that the saturation model beyond the
	// measured currents cannot raise it, and at least a quarter of that. In the order of
	// fminf(fmaxf(l, l_min), l_max), so that a NaN gives the lower limit.
	float kp_d = kp;
	float kp_q = kp;
	if (UTILS_UNLIKELY(motor->p_cc_l_inv > 0.0f)) {
		const float kp_per_l = kp * motor->p_cc_l_inv;
		const float ld_min = 0.25f * motor->p_ld;
		const float lq_min = 0.25f * motor->p_lq;
		float ldd = motor->m_sat.ldd;
		float lqq = motor->m_sat.lqq;
		ldd = ldd > ld_min ? ldd : ld_min;
		lqq = lqq > lq_min ? lqq : lq_min;
		ldd = ldd < motor->p_ld ? ldd : motor->p_ld;
		lqq = lqq < motor->p_lq ? lqq : motor->p_lq;
		kp_d = ldd * kp_per_l;
		kp_q = lqq * kp_per_l;
	}
	float vd = state_m->vd_int + Ierr_d * kp_d;
	float vq = state_m->vq_int + Ierr_q * kp_q;

	// Decoupling. Using feedforward this compensates for the fact that the equations of a PMSM
	// are not really decoupled (the d axis current has impact on q axis voltage and visa-versa):
	//      Resistance  Inductance   Cross terms   Back-EMF   (see www.mathworks.com/help/physmod/sps/ref/pmsm.html)
	// vd = Rs*id   +   Ld*did/dt −  ωe*iq*Lq
	// vq = Rs*iq   +   Lq*diq/dt +  ωe*id*Ld     + ωe*ψm
	FOC_PROFILE_LINE_FINE();

	const mc_foc_cc_decoupling_mode dec = conf_now->foc_cc_decoupling;
	if (motor->m_control_mode < CONTROL_MODE_HANDBRAKE && dec != FOC_CC_DECOUPLING_DISABLED) {
		float w = motor->m_speed_est_fast; // Electrical speed in rad/s
		float dec_vq = 0.0f;
		bool add_bemf;
#ifdef FOC_FLUX_OBSERVER
		if (use_flux) {
			// Use the observer's flux surface at saturated torque.
			w = motor->m_flux.speed;

			// A stale dead-time voltage can hold current near zero at
			// torque reversal. Cover the calibrated first harmonic up to
			// the point where the PI step spans both dead-time drops.
			if (motor->m_flux.lq_set && dec == FOC_CC_DECOUPLING_CROSS_BEMF) {
				float loss = foc_deadtime_fundamental(motor->m_flux.dead) * state_m->v_bus;
				float prop = kp_q * state_m->iq_target;
				float half = .5f * fabsf(prop);
				// Test the full drop first. Tapering can only reduce it.
				if (UTILS_UNLIKELY(half < loss)) {
					vq += control_2dof_dt_taper(motor, kp, loss, prop, half);
				}
			}
			if (dec != FOC_CC_DECOUPLING_BEMF) {
				vd -= w * motor->m_flux.psi_q;
				dec_vq = w * (motor->m_flux.psi_d - conf_now->foc_motor_flux_linkage);
			}
			add_bemf = dec != FOC_CC_DECOUPLING_CROSS;
		} else
#endif
		{
			if (dec == FOC_CC_DECOUPLING_CROSS || dec == FOC_CC_DECOUPLING_CROSS_BEMF) {
				// With SAT_COMP_DECOUPLING Lq and Ld are the apparent inductances of the saturation
				// model at the present currents, and the cross term of vq has the drop of psi_d with
				// iq, see foc_sat_update.
				if (conf_now->foc_sat_comp_mode & SAT_COMP_DECOUPLING) {
					vd -= state_m->iq * w * motor->m_sat.lq;
					dec_vq = (state_m->id * motor->m_sat.ld - motor->m_sat.psi_x) * w;
				} else {
					vd -= state_m->iq * w * motor->p_lq;
					dec_vq = state_m->id * w * motor->p_ld;
				}
			}
			add_bemf = dec == FOC_CC_DECOUPLING_BEMF || dec == FOC_CC_DECOUPLING_CROSS_BEMF;
		}
		if (add_bemf) {
			dec_vq += foc_bemf(conf_now, w);
		}
		vq += dec_vq;
	}

	// Saturation and anti-windup. Notice that the d-axis has priority as it controls field
	// weakening and the efficiency.
	const float max_vd = max_v_mag * conf_now->foc_mag_vd_max;
	utils_truncate_number_abs(&vd, max_vd);
	utils_truncate_number_abs((float*)&state_m->vd_int, max_vd);

	// Triangle inequality: sqrt(a^2 - b^2) >= a - |b| for 0 <= |b| <= a.
	// Skip the 14-cycle VSQRT when neither vq nor vq_int can reach max_vq.
	const float vq_safe = max_v_mag - fabsf(vd);
	motor->m_1dof.cc_clipped = false;
	if (UTILS_UNLIKELY(fabsf(vq) > vq_safe || fabsf(state_m->vq_int) > vq_safe)) {
		float max_vq = sqrtf(SQ(max_v_mag) - SQ(vd));
		UTILS_NAN_ZERO(max_vq);
#ifdef FOC_FLUX_OBSERVER
		// At the voltage limit, more braking current increases |vd|
		// through cross coupling. Clipping vq first then drives even
		// more braking current. Reserve q voltage only while both
		// commanded and measured current are braking.
		if (use_flux && fabsf(vq) > max_vq && vq * state_m->iq < 0.0f &&
				state_m->iq * state_m->iq_target > 0.0f) {
			max_vq = MIN(fabsf(vq), max_v_mag);
			vd = copysignf(sqrtf(SQ(max_v_mag) - SQ(max_vq)), vd);
		}
		if (use_flux && fabsf(vq) > max_vq && vq * Ierr_q > 0.0f) {
			state_m->vq_int -= Ierr_q * ki_dt;
		}
#endif
		motor->m_1dof.cc_clipped = fabsf(vq) > max_vq;
		utils_truncate_number_abs(&vq, max_vq);
		utils_truncate_number_abs((float*)&state_m->vq_int, max_vq);
	}

#ifdef HFI_SAT_FOC
	if (UTILS_UNLIKELY(motor->m_control_mode == CONTROL_MODE_CURRENT_BRAKE &&
			motor->m_was_control_duty && !motor->duty_was_pi && M_SAT(motor)->injecting)) {
		// Preserve the zero-duty short on q while HFI drives the d axis.
		state_m->vq_int = 0.0f;
		vq = 0.0f;
	}
#endif
	state_m->vd = vd;
	state_m->vq = vq;
}

/**
 * Run the current control loop.
 *
 * @param state_m
 * The motor state.
 *
 * Parameters that shall be set before calling this function:
 * id_target
 * iq_target
 * max_duty
 * phase
 * i_alpha
 * i_beta
 * v_bus
 *
 * Parameters that will be updated in this function:
 * i_bus
 * i_abs
 * i_abs_filter
 * v_alpha
 * v_beta
 * mod_d
 * mod_q
 * id
 * iq
 * id_filter
 * iq_filter
 * vd
 * vq
 * vd_int
 * vq_int
 *
 * @param dt
 * The time step in seconds.
 */
#ifdef HFI_SAT_FOC
FOC_ICODERAM static __attribute__((noinline)) bool control_current_hfi_sat_out(
		motor_all_state_t *motor, hfi_foc_t *sat, float voltage_normalize) {
	hfi_vec_t mod;
	if (!hfi_foc_voltage_v0_mod(sat, motor, voltage_normalize, &mod)) {
#ifdef HW_HAS_DUAL_MOTORS
		hfi_stop(motor != &m_motor_1);
#else
		hfi_stop(false);
#endif
		return false;
	}
#ifdef HW_HAS_DUAL_MOTORS
	if (motor == &m_motor_1) {
		CURRENT_FILTER_OFF();
	} else {
		CURRENT_FILTER_OFF_M2();
	}
#else
	CURRENT_FILTER_OFF();
#endif
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
	foc_svm_apply(mod.x, mod.y, motor, motor == &m_motor_1 ? TIM1 : TIM8);
#else
	foc_svm_apply(mod.x, mod.y, motor, TIM1);
#endif
	motor->m_cc_was_hfi = true;
	if (motor->m_pwm_mode != FOC_PWM_ENABLED && !virtual_motor_is_connected()) {
		start_pwm_hw(motor);
	}
	return true;
}
#endif

static __attribute__((noinline, cold)) void control_current_clear_hfi(motor_all_state_t *motor) {
	motor->m_hfi.ind = 0;
	motor->m_hfi.ready = false;
	motor->m_hfi.is_samp_n = false;
	motor->m_hfi.prev_sample = 0.0f;
	motor->m_hfi.prev_sample_d = 0.0f;
	motor->m_hfi.double_integrator = 0.0f;
}

FOC_AUX static __attribute__((noinline, cold)) void control_current_do_hfi_cold(
		motor_all_state_t *motor, float dt, float voltage_normalize, float s, float c) {
	if (motor->m_audio.mode != MC_AUDIO_OFF) {
		audio_inject_cold(motor, dt, voltage_normalize, s, c, false);
	}
	hfi_inject(motor, dt, voltage_normalize);
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
	foc_svm_apply(motor->m_motor_state.mod_alpha_raw, motor->m_motor_state.mod_beta_raw, motor,
			motor == &m_motor_1 ? TIM1 : TIM8);
#else
	foc_svm_apply(motor->m_motor_state.mod_alpha_raw, motor->m_motor_state.mod_beta_raw, motor, TIM1);
#endif
}

FOC_ICODERAM static void control_current(motor_all_state_t *motor, float dt) {
	motor_state_t *state_m = &motor->m_motor_state;
	mc_configuration *conf_now = motor->m_conf;
	const foc_consts_t *fk = &g_foc_k;

	float s = state_m->phase_sin;
	float c = state_m->phase_cos;

	FOC_PROFILE_LINE_FINE();

	// Park transform and filtered currents first so integer mode/flag checks overlap
	// behind the 14-cycle VSQRT.F32 instructions on Cortex-M4F.
	const float id_now = c * state_m->i_alpha + s * state_m->i_beta;
	const float iq_now = c * state_m->i_beta  - s * state_m->i_alpha;
	state_m->id = id_now;
	state_m->iq = iq_now;

	const float fc = conf_now->foc_current_filter_const;
	const float id_f = ema_next(state_m->id_filter, id_now, fc);
	const float iq_f = ema_next(state_m->iq_filter, iq_now, fc);
	state_m->id_filter = id_f;
	state_m->iq_filter = iq_f;

#ifdef HFI_SAT_FOC
	hfi_foc_t *sat = M_SAT(motor);
	const bool sat_inj = sat->injecting;
	// control_loop sets i_abs from the raw sample while injecting.
	float i_abs_val = 0.0f;
	if (!sat_inj) {
		i_abs_val = NORM2_f(id_now, iq_now);
	}
#else
	float i_abs_val = NORM2_f(id_now, iq_now);
#endif

	// Overlap integer sensor-mode, HFI, flux, and 1-DOF checks behind VSQRT #1.
	_Static_assert(FOC_SENSOR_MODE_HFI_V5 - FOC_SENSOR_MODE_HFI == 5, "Legacy HFI modes must be contiguous");
	bool do_hfi = false;
	if (UTILS_UNLIKELY((unsigned)(conf_now->foc_sensor_mode - FOC_SENSOR_MODE_HFI) <=
			(unsigned)(FOC_SENSOR_MODE_HFI_V5 - FOC_SENSOR_MODE_HFI))) {
		do_hfi = control_current_legacy_hfi(motor, state_m, conf_now);
	}
	const bool prev_hfi = motor->m_cc_was_hfi;
#ifdef HFI_SAT_FOC
	// This also keeps 1-DOF control off while the carrier is injected.
	motor->m_cc_was_hfi = do_hfi || sat_inj;
	if (!sat_inj) {
		state_m->i_abs = i_abs_val;
	}
#else
	motor->m_cc_was_hfi = do_hfi;
	state_m->i_abs = i_abs_val;
#endif

	float i_abs_f_val = NORM2_f(id_f, iq_f);
	bool use_flux = false;
#ifdef FOC_FLUX_OBSERVER
	use_flux = foc_flux_controls_angle_fast(motor) && !do_hfi;
#ifdef HFI_SAT_FOC
	use_flux = use_flux && !sat_inj;
#endif
#endif
	const bool was_1dof = motor->m_1dof.active;
	state_m->i_abs_filter = i_abs_f_val;

	float max_duty = fabsf(state_m->max_duty);
	if (max_duty > conf_now->l_max_duty) {
		max_duty = conf_now->l_max_duty;
	}

	// Calculate the max length of the voltage space vector without overmodulation.
	// Is simply 1/sqrt(3) * v_bus. See https://microchipdeveloper.com/mct5001:start. Adds margin with max_duty.
	const float v_lin = fk->one_by_sqrt3 * max_duty * state_m->v_bus;

	// mod_d and mod_q are normalized such that 1 corresponds to the max possible voltage:
	//    voltage_normalize = 1/(2/3*V_bus)
	// This includes overmodulation and therefore cannot be made in any direction.
	// Note that this scaling is different from max_v_mag, which is without over modulation.
	const float voltage_normalize = 1.5f * motor->m_vbus_inv;

	if (!foc_1dof_update(motor, dt, v_lin)) {
		if (UTILS_UNLIKELY(was_1dof)) {
			set_current_targets_after_1dof(motor, dt);
		}

		const float Ierr_d = state_m->id_target - state_m->id;
		const float Ierr_q = state_m->iq_target - state_m->iq;
		// The radius is for the hexagon at l_max_duty. Below that nothing is clipped, so the factor itself is the radius.
		const float max_v_mag = v_lin * (max_duty < conf_now->l_max_duty ?
				MIN(conf_now->foc_overmod_factor, (float)FOC_OVERMOD_MAX_CURRENT_CTRL) : motor->p_overmod_radius);
		control_2dof(motor, dt, max_v_mag, Ierr_d, Ierr_q, use_flux);
	}

	FOC_PROFILE_LINE_FINE();

	state_m->mod_d = state_m->vd * voltage_normalize;
	state_m->mod_q = state_m->vq * voltage_normalize;
	UTILS_NAN_ZERO(state_m->mod_q_filter);
	ema_step(&state_m->mod_q_filter, state_m->mod_q, motor->p_alpha_mod_q);

	// TODO: Have a look at this?
#ifdef HW_HAS_INPUT_CURRENT_SENSOR
	state_m->i_bus = GET_INPUT_CURRENT();
#else
	state_m->i_bus = state_m->mod_alpha_measured * state_m->i_alpha + state_m->mod_beta_measured * state_m->i_beta;
	// TODO: Also calculate motor power based on v_alpha, v_beta, i_alpha and i_beta. This is much more accurate
	// with phase filters than using the modulation and bus current.
#endif

	// Inverse Park transform: transforms the (normalized) voltages from the rotor reference frame to the stator frame
	float mod_alpha = c * state_m->mod_d - s * state_m->mod_q;
	float mod_beta = c * state_m->mod_q + s * state_m->mod_d;

	// Ahead by what the rotor turns until the voltage is applied. An encoder that gives the angle
	// has its lead from where it is read, and the flux observer has its own when it gives the angle.
	float lead = motor->m_phase_out_advance;
#ifdef FOC_FLUX_OBSERVER
	if (use_flux) {
		lead = foc_flux_lead(motor);
	}
#endif
	if (lead != 0.0f) {
		foc_rotate_lead(lead, &mod_alpha, &mod_beta);
	}
	state_m->mod_alpha_raw = mod_alpha;
	state_m->mod_beta_raw = mod_beta;

	FOC_PROFILE_LINE_FINE();

#ifdef HFI_SAT_FOC
	if (sat->injecting) {
		if (!control_current_hfi_sat_out(motor, sat, voltage_normalize)) {
			return;
		}
	}
#endif
	float mod_alpha_out = state_m->mod_alpha_raw;
	float mod_beta_out = state_m->mod_beta_raw;
	if (UTILS_LIKELY(
#ifdef HFI_SAT_FOC
			!sat->injecting &&
#endif
			motor->m_audio.mode == MC_AUDIO_OFF && !do_hfi)) {
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
		const foc_vec2_t clipped = foc_svm_apply_and_limit(mod_alpha_out, mod_beta_out, motor,
				motor == &m_motor_1 ? TIM1 : TIM8);
#else
		const foc_vec2_t clipped = foc_svm_apply_and_limit(mod_alpha_out, mod_beta_out, motor, TIM1);
#endif
		mod_alpha_out = clipped.a;
		mod_beta_out = clipped.b;
	} else if (UTILS_UNLIKELY(motor->p_overmod_radius > 1.0f &&
			(motor->m_1dof.active ||
			SQ(mod_alpha_out) + SQ(mod_beta_out) > SQ(fk->sqrt3_by_2 * conf_now->l_max_duty)))) {
		const foc_vec2_t clipped = foc_svm_apply_and_limit(mod_alpha_out, mod_beta_out, motor, NULL);
		mod_alpha_out = clipped.a;
		mod_beta_out = clipped.b;
	}
	// The flux observer integrates this as the voltage of the period. Unclipped it is far too large in
	// 1-DOF control, which requests beyond the hexagon.
	state_m->mod_alpha_raw = mod_alpha_out;
	state_m->mod_beta_raw = mod_beta_out;
	update_valpha_vbeta(motor, mod_alpha_out, mod_beta_out, voltage_normalize, true);

	FOC_PROFILE_LINE_FINE();

	// Dead time compensated values for vd and vq. Note that these are not used to control the switching times.
	state_m->vd = c * motor->m_motor_state.v_alpha + s * motor->m_motor_state.v_beta;
	state_m->vq = c * motor->m_motor_state.v_beta  - s * motor->m_motor_state.v_alpha;
#ifdef HFI_SAT_FOC
	if (sat->injecting) {
		return;
	}
#endif

	if (UTILS_UNLIKELY(motor->m_audio.mode != MC_AUDIO_OFF || do_hfi)) {
		if (UTILS_LIKELY(!do_hfi)) {
			audio_inject(motor, dt, voltage_normalize, s, c);
		} else {
			control_current_do_hfi_cold(motor, dt, voltage_normalize, s, c);
		}
	}
	if (UTILS_LIKELY(!do_hfi)) {
#ifdef HW_HAS_DUAL_MOTORS
		if (motor == &m_motor_2) {
			CURRENT_FILTER_ON_M2();
		} else {
			CURRENT_FILTER_ON();
		}
#else
		CURRENT_FILTER_ON();
#endif
		if (UTILS_UNLIKELY(prev_hfi)) {
			control_current_clear_hfi(motor);
		}
	}

	FOC_PROFILE_LINE_FINE();

	if (UTILS_UNLIKELY(motor->m_pwm_mode != FOC_PWM_ENABLED || conf_now->foc_short_ls_on_zero_duty)) {
		control_current_pwm_mode(motor, conf_now, do_hfi);
	}
}

/**
 * Add the HFI voltage pulse of this sample to the modulation and evaluate the current response
 * to the previous one. Called from control_current while HFI is active.
 */
static void hfi_inject(motor_all_state_t *motor, float dt, float voltage_normalize) {
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf_now = motor->m_conf;
	hfi_state_t *hfi = &motor->m_hfi;

	const float s = state_m->phase_sin;
	const float c = state_m->phase_cos;

	mc_foc_sensor_mode hfi_to_use;
	float hfi_voltage;
	const bool est_done = hfi->est_done_cnt >= conf_now->foc_hfi_start_samples;
	if (UTILS_LIKELY(est_done)) {
		hfi_to_use = conf_now->foc_sensor_mode;
		hfi_voltage = conf_now->foc_hfi_voltage_run + (fabsf(state_m->iq) + 0.01) * motor->p_hfi_voltage_slope;
	} else {
		hfi_to_use = (conf_now->foc_hfi_amb_mode == FOC_AMB_MODE_SIX_VECTOR) ?
				FOC_SENSOR_MODE_HFI : FOC_SENSOR_MODE_HFI_V5;
		hfi_voltage = conf_now->foc_hfi_voltage_start;
	}

#ifdef HW_HAS_DUAL_MOTORS
	if (motor == &m_motor_2) {
		CURRENT_FILTER_OFF_M2();
	} else {
		CURRENT_FILTER_OFF();
	}
#else
	CURRENT_FILTER_OFF();
#endif

	utils_truncate_number_abs(&hfi_voltage, state_m->v_bus * (1.0 - fabsf(state_m->duty_now)) *
			(SQRT3_BY_2 * (2.0 / 3.0) * 0.95));

	// The pulse as modulation
	const float hfi_mod = hfi_voltage * voltage_normalize;

	// V0 is this PWM period and V7 the next one, or the second half of this one when
	// sampling in both zero vectors.
	float mod_alpha_v7 = state_m->mod_alpha_raw;
	float mod_beta_v7 = state_m->mod_beta_raw;

#ifdef HW_HAS_PHASE_SHUNTS
	// The currents of this sample, without the one from V7
	const float i_alpha_sample = motor->m_i_alpha_sample_with_offset;
	const float i_beta_sample = motor->m_i_beta_sample_with_offset;

	float mod_alpha_v0 = state_m->mod_alpha_raw;
	float mod_beta_v0 = state_m->mod_beta_raw;

	// With phase shunts HFI V2 and V4 sample both pulses in one PWM period
	const bool both_pulses = conf_now->foc_control_sample_mode != FOC_CONTROL_SAMPLE_MODE_V0_V7 &&
			(hfi_to_use == FOC_SENSOR_MODE_HFI_V2 || hfi_to_use == FOC_SENSOR_MODE_HFI_V4);
	const float hfi_dt = both_pulses ? dt : dt * 2.0;
#else
	const float i_alpha_sample = state_m->i_alpha;
	const float i_beta_sample = state_m->i_beta;
	const float hfi_dt = dt * 2.0;
#endif

	if (hfi_to_use == FOC_SENSOR_MODE_HFI_V4 || hfi_to_use == FOC_SENSOR_MODE_HFI_V5) {
		const float hfi_mod_alpha = hfi_mod * c;
		const float hfi_mod_beta = hfi_mod * s;

		// Every second call takes this branch. It is the long one, so it gets the straight path.
		if (UTILS_LIKELY(hfi->is_samp_n)) {
			const float sample_now = c * i_beta_sample - s * i_alpha_sample;
			const float di = (hfi->prev_sample - sample_now);
			hfi->ready = true;

			// The D axis response is only used to resolve the ambiguity, see hfi_update
			if (UTILS_UNLIKELY(!est_done)) {
				const float sample_d = s * i_beta_sample + c * i_alpha_sample;
				hfi->buffer[hfi->ind] += hfi->prev_sample_d - sample_d;
				hfi->buffer[hfi->ind + 1] += 1.0;
			}

			if (UTILS_UNLIKELY(!motor->m_using_encoder)) {
				hfi->double_integrator = -motor->m_speed_est_fast;
				hfi->angle = motor->m_phase_now_observer;
			} else {
				foc_hfi_adjust_angle(
						(di * conf_now->foc_f_zv) / (hfi_voltage * motor->p_inv_ld_lq),
						motor, hfi_dt
				);
			}

#ifdef HW_HAS_PHASE_SHUNTS
			if (both_pulses) {
				hfi->prev_sample = c * motor->m_i_beta_sample_next - s * motor->m_i_alpha_sample_next;
				hfi->prev_sample_d = s * motor->m_i_beta_sample_next + c * motor->m_i_alpha_sample_next;

				mod_alpha_v0 -= hfi_mod_alpha;
				mod_beta_v0 -= hfi_mod_beta;

				mod_alpha_v7 += hfi_mod_alpha;
				mod_beta_v7 += hfi_mod_beta;

				hfi->is_samp_n = !hfi->is_samp_n;
				motor->m_i_alpha_beta_has_offset = true;
			} else {
				mod_alpha_v7 -= hfi_mod_alpha;
				mod_beta_v7 -= hfi_mod_beta;
			}
#else
			mod_alpha_v7 -= hfi_mod_alpha;
			mod_beta_v7 -= hfi_mod_beta;
#endif
		} else {
			hfi->prev_sample = c * state_m->i_beta - s * state_m->i_alpha;
			hfi->prev_sample_d = s * state_m->i_beta + c * state_m->i_alpha;
			mod_alpha_v7 += hfi_mod_alpha;
			mod_beta_v7 += hfi_mod_beta;
		}
	} else if (hfi_to_use == FOC_SENSOR_MODE_HFI_V2 || hfi_to_use == FOC_SENSOR_MODE_HFI_V3) {
		// As above, the long branch gets the straight path
		if (UTILS_LIKELY(hfi->is_samp_n)) {
			if (fabsf(state_m->iq_target) > conf_now->foc_hfi_hyst) {
				hfi->sign_last_sample = SIGN(state_m->iq_target);
			}

			const float sample_now = hfi->cos_last * i_alpha_sample + hfi->sin_last * i_beta_sample;
			const float di = (sample_now - hfi->prev_sample);
			hfi->ready = true;

			if (UTILS_UNLIKELY(!motor->m_using_encoder)) {
				hfi->double_integrator = -motor->m_speed_est_fast;
				hfi->angle = motor->m_phase_now_observer;
			} else {
				foc_hfi_adjust_angle(
						hfi->sign_last_sample * ((conf_now->foc_f_zv * di) /
								hfi_voltage - motor->p_v2_v3_inv_avg_half) * motor->p_inv_ld_lq_inv,
						motor, hfi_dt
				);
			}

			// Use precomputed rotation matrix
			if (hfi->sign_last_sample > 0) {
				// +45 Degrees
				hfi->sin_last = ONE_BY_SQRT2 * (c + s);
				hfi->cos_last = ONE_BY_SQRT2 * (c - s);
			} else {
				// -45 Degrees
				hfi->sin_last = ONE_BY_SQRT2 * (-c + s);
				hfi->cos_last = ONE_BY_SQRT2 * (c + s);
			}

			const float hfi_mod_alpha = hfi_mod * hfi->cos_last;
			const float hfi_mod_beta = hfi_mod * hfi->sin_last;

#ifdef HW_HAS_PHASE_SHUNTS
			if (both_pulses) {
				hfi->prev_sample = hfi->cos_last * motor->m_i_alpha_sample_next +
						hfi->sin_last * motor->m_i_beta_sample_next;

				mod_alpha_v0 += hfi_mod_alpha;
				mod_beta_v0 += hfi_mod_beta;

				mod_alpha_v7 -= hfi_mod_alpha;
				mod_beta_v7 -= hfi_mod_beta;

				hfi->is_samp_n = !hfi->is_samp_n;
				motor->m_i_alpha_beta_has_offset = true;
			} else {
				mod_alpha_v7 += hfi_mod_alpha;
				mod_beta_v7 += hfi_mod_beta;
			}
#else
			mod_alpha_v7 += hfi_mod_alpha;
			mod_beta_v7 += hfi_mod_beta;
#endif
		} else {
			hfi->prev_sample = hfi->cos_last * state_m->i_alpha + hfi->sin_last * state_m->i_beta;
			mod_alpha_v7 -= hfi_mod * hfi->cos_last;
			mod_beta_v7 -= hfi_mod * hfi->sin_last;
		}
	} else {
		hfi_inject_v1(motor, hfi_voltage, hfi_mod, &mod_alpha_v7, &mod_beta_v7);
	}

	utils_saturate_vector_2d(&mod_alpha_v7, &mod_beta_v7, SQRT3_BY_2 * 0.95);
	hfi->is_samp_n = !hfi->is_samp_n;

	if (conf_now->foc_control_sample_mode == FOC_CONTROL_SAMPLE_MODE_V0_V7) {
		state_m->mod_alpha_raw = mod_alpha_v7;
		state_m->mod_beta_raw = mod_beta_v7;
	} else {
#ifdef HW_HAS_PHASE_SHUNTS
		if (hfi_to_use == FOC_SENSOR_MODE_HFI_V2 || hfi_to_use == FOC_SENSOR_MODE_HFI_V4) {
			utils_saturate_vector_2d(&mod_alpha_v0, &mod_beta_v0, SQRT3_BY_2 * 0.95);
			state_m->mod_alpha_raw = mod_alpha_v0;
			state_m->mod_beta_raw = mod_beta_v0;
		}
#endif

		// Delay adding the HFI voltage when not sampling in both 0 vectors, as it will cancel
		// itself with the opposite pulse from the previous HFI sample. This makes more sense
		// when drawing the SVM waveform.
		foc_svm(mod_alpha_v7, mod_beta_v7, motor,
				(uint32_t*)&motor->m_duty1_next,
				(uint32_t*)&motor->m_duty2_next,
				(uint32_t*)&motor->m_duty3_next);
		motor->m_duty_next_set = true;
	}
}

#ifdef HW_HAS_PHASE_FILTERS
// Low-speed / warm-up / small-mod phase-filter path in flash (never taken at >= 10k ERPM worst cases).
static __attribute__((noinline)) void update_valpha_vbeta_pf_slow(
		motor_all_state_t *motor, float mod_alpha, float mod_beta,
		float v_alpha, float v_beta, float v_mag_sq, float mod_mag_sq,
		float filter_const, float abs_speed, float v_23) {
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf_now = motor->m_conf;
	const float mod_min_sq = 0.04f * 0.04f;
	float v_mag_filt = sqrtf(v_mag_sq) * (1.0f + 0.1f * filter_const);
	if (filter_const < 1.0f) {
		v_mag_filt = ema_next(state_m->v_mag_filter, v_mag_filt, filter_const);
	}
	UTILS_NAN_ZERO(v_mag_filt);
	state_m->v_mag_filter = v_mag_filt;

	if (abs_speed < motor->p_pf_max_rad) {
		float mod_mag = 0.0f;

		if (UTILS_LIKELY(mod_mag_sq > mod_min_sq)) {
			const float inv_mod_mag = foc_fast_rsqrt(&g_foc_k, mod_mag_sq);
			const float v_scale = v_mag_filt * inv_mod_mag;
			state_m->v_alpha = mod_alpha * v_scale;
			state_m->v_beta = mod_beta * v_scale;
			if (UTILS_UNLIKELY(!conf_now->foc_phase_filter_disable_fault)) {
				mod_mag = mod_mag_sq * inv_mod_mag;
			}
		} else {
			state_m->v_alpha = v_alpha;
			state_m->v_beta = v_beta;
			if (UTILS_UNLIKELY(!conf_now->foc_phase_filter_disable_fault)) {
				mod_mag = sqrtf(mod_mag_sq);
			}
		}

		state_m->is_using_phase_filters = true;

		if (UTILS_UNLIKELY(!conf_now->foc_phase_filter_disable_fault)) {
			float v_mag_mod = mod_mag * v_23;
			if (UTILS_UNLIKELY(fabsf(v_mag_mod - v_mag_filt) > (conf_now->l_max_vin * 0.05f))) {
				control_current_pf_fault(motor, v_mag_mod, v_mag_filt);
			}
		}
	} else {
		state_m->v_alpha = mod_alpha * v_23;
		state_m->v_beta = mod_beta * v_23;
		state_m->is_using_phase_filters = false;
	}
}
#endif

// Both callers know if the motor is running. With is_running as a constant, each of them
// gets a copy of this function with only its own case.
static inline __attribute__((always_inline)) void update_valpha_vbeta(motor_all_state_t *motor,
		float mod_alpha, float mod_beta, float voltage_normalize, bool is_running) {
	motor_state_t *state_m = &motor->m_motor_state;
	mc_configuration *conf_now = motor->m_conf;

	if (is_running) {
		const foc_consts_t *fk = &g_foc_k;
		// Deadtime compensation.
		const float s = state_m->phase_sin;
		const float c = state_m->phase_cos;
		const float i_alpha_filter = c * state_m->id_filter - s * state_m->iq_filter;
		const float i_beta_filter = c * state_m->iq_filter + s * state_m->id_filter;
		// Twice the B and C currents are -i_alpha +/- sqrt(3) * i_beta.
		// Compare directly to get the three negative signs for p_dt_comp.
		const float beta_sqrt3 = fk->sqrt3 * i_beta_filter;
		int dt_comp_ind = i_alpha_filter < 0.0f;
		if (beta_sqrt3 < i_alpha_filter) {
			dt_comp_ind |= 2;
		}
		if (-i_alpha_filter < beta_sqrt3) {
			dt_comp_ind |= 4;
		}
		const foc_dt_comp_t *dt_comp = &motor->p_dt_comp[dt_comp_ind];

		mod_alpha -= dt_comp->alpha;
		mod_beta -= dt_comp->beta;
		state_m->mod_alpha_measured = mod_alpha;
		state_m->mod_beta_measured = mod_beta;

		const float abs_speed = fabsf(motor->m_speed_est_fast);
		float filter_const = 1.0f;
#ifdef HW_HAS_PHASE_FILTERS
		if (abs_speed < fk->pf_10k_rad) {
			// Same as utils_map(abs_rpm, 0.0, 10000.0, 0.01, 1.0) without the division
			filter_const = fk->hall_p01 + abs_speed * fk->pf_slope;
			mod_alpha = ema_next(state_m->mod_alpha_filter, mod_alpha, filter_const);
			mod_beta = ema_next(state_m->mod_beta_filter, mod_beta, filter_const);
		}
#else
		if (abs_speed < (float)(10000.0 * (2.0 * M_PI / 60.0))) {
			// Same as utils_map(abs_rpm, 0.0, 10000.0, 0.01, 1.0) without the division
			filter_const = 0.01f + abs_speed * (float)(0.99 / (10000.0 * (2.0 * M_PI / 60.0)));
			mod_alpha = ema_next(state_m->mod_alpha_filter, mod_alpha, filter_const);
			mod_beta = ema_next(state_m->mod_beta_filter, mod_beta, filter_const);
		}
#endif
		if (UTILS_UNLIKELY(UTILS_IS_NAN(mod_alpha + mod_beta))) {
			const float z = fk->zero;
			if (UTILS_IS_NAN(mod_alpha)) mod_alpha = z;
			if (UTILS_IS_NAN(mod_beta)) mod_beta = z;
		}
		state_m->mod_alpha_filter = mod_alpha;
		state_m->mod_beta_filter = mod_beta;

		const float v_23 = fk->two_by_3 * state_m->v_bus;
#ifdef HW_HAS_PHASE_FILTERS
#ifdef HFI_SAT_FOC
		if (M_SAT(motor)->injecting) {
			float v_mag = M_SAT(motor)->mod_mag * v_23;
			ema_step(&state_m->v_mag_filter, v_mag, filter_const);
			UTILS_NAN_ZERO(state_m->v_mag_filter);
			state_m->v_alpha = mod_alpha * v_23;
			state_m->v_beta = mod_beta * v_23;
			state_m->is_using_phase_filters = false;
		} else
#endif
		{
			// v_mag_filter is only read while phase filters are active. Keep a
			// deceleration warm-up band above foc_phase_filter_max_erpm and skip
			// the ADC reads + Clarke + VSQRT above that speed or when disabled.
			if (abs_speed < motor->p_pf_warmup_rad) {
				float v_alpha, v_beta;
				phase_volts(motor, &v_alpha, &v_beta);

				const float v_mag_sq = SQ(v_alpha) + SQ(v_beta);
				const float mod_mag_sq = SQ(mod_alpha) + SQ(mod_beta);
				if (UTILS_LIKELY(abs_speed < motor->p_pf_max_rad &&
						mod_mag_sq > fk->pf_min_mod_sq && v_mag_sq > fk->pf_min_v_sq)) {
					float v_scale;
					if (UTILS_LIKELY(filter_const >= 1.0f)) {
						// Single rsqrt(v_sq * mod_sq) computes v_scale = 1.1 * sqrt(v_sq / mod_sq) directly,
						// eliminating the separate VSQRT(v_mag_sq).
						const float p = foc_fast_rsqrt(fk, v_mag_sq * mod_mag_sq);
						v_scale = (fk->pf_1p1 * v_mag_sq) * p;
					} else {
						float v_mag_filt = sqrtf(v_mag_sq) * (1.0f + fk->flux_d_rev * filter_const);
						v_mag_filt = ema_next(state_m->v_mag_filter, v_mag_filt, filter_const);
						UTILS_NAN_ZERO(v_mag_filt);
						state_m->v_mag_filter = v_mag_filt;
						v_scale = v_mag_filt * foc_fast_rsqrt(fk, mod_mag_sq);
					}
					state_m->v_alpha = mod_alpha * v_scale;
					state_m->v_beta = mod_beta * v_scale;
					state_m->is_using_phase_filters = true;
					if (UTILS_UNLIKELY(!conf_now->foc_phase_filter_disable_fault)) {
						const float diff_s = v_23 - v_scale;
						if (UTILS_UNLIKELY(mod_mag_sq * (diff_s * diff_s) > motor->p_pf_tol_sq)) {
							control_current_pf_fault_sq(motor, mod_mag_sq, v_23, v_scale);
						}
					}
				} else {
					update_valpha_vbeta_pf_slow(motor, mod_alpha, mod_beta, v_alpha, v_beta,
							v_mag_sq, mod_mag_sq, filter_const, abs_speed, v_23);
				}
			} else {
				state_m->v_alpha = mod_alpha * v_23;
				state_m->v_beta = mod_beta * v_23;
				state_m->is_using_phase_filters = false;
			}
		}
#else
		state_m->v_alpha = mod_alpha * v_23;
		state_m->v_beta = mod_beta * v_23;
		state_m->is_using_phase_filters = false;
#endif
		return;
	}

	// Undriven motor: measure back-EMF from phase voltages and keep filters warm.
	float Va, Vb, Vc;
	const float *ofs_volt = conf_now->foc_offsets_voltage_undriven;

#ifdef HW_HAS_DUAL_MOTORS
#ifdef HW_HAS_3_SHUNTS
	if (&m_motor_1 != motor) {
		Va = ADC_V_L4_VOLTS - ofs_volt[0];
		Vb = ADC_V_L5_VOLTS - ofs_volt[1];
		Vc = ADC_V_L6_VOLTS - ofs_volt[2];
	} else {
		Va = ADC_V_L1_VOLTS - ofs_volt[0];
		Vb = ADC_V_L2_VOLTS - ofs_volt[1];
		Vc = ADC_V_L3_VOLTS - ofs_volt[2];
	}
#else
	if (&m_motor_1 != motor) {
		Va = ADC_V_L4_VOLTS - ofs_volt[0];
		Vb = ADC_V_L6_VOLTS - ofs_volt[2];
		Vc = ADC_V_L5_VOLTS - ofs_volt[1];
	} else {
		Va = ADC_V_L1_VOLTS - ofs_volt[0];
		Vb = ADC_V_L3_VOLTS - ofs_volt[2];
		Vc = ADC_V_L2_VOLTS - ofs_volt[1];
	}
#endif
#else
#ifdef HW_HAS_3_SHUNTS
	Va = ADC_V_L1_VOLTS - ofs_volt[0];
	Vb = ADC_V_L2_VOLTS - ofs_volt[1];
	Vc = ADC_V_L3_VOLTS - ofs_volt[2];
#else
	Va = ADC_V_L1_VOLTS - ofs_volt[0];
	Vb = ADC_V_L3_VOLTS - ofs_volt[2];
	Vc = ADC_V_L2_VOLTS - ofs_volt[1];
#endif
#endif

	// v_alpha = 2/3*Va - 1/3*Vb - 1/3*Vc
	// v_beta  = 1/sqrt(3)*Vb - 1/sqrt(3)*Vc
	const float ph_scale = ((float)(VIN_R1 + VIN_R2) / (float)VIN_R2) * (float)ADC_VOLTS_PH_FACTOR;
	const float v_alpha = (ph_scale * (1.0f / 3.0f)) * (2.0f * Va - Vb - Vc);
	const float v_beta = (ph_scale * (float)ONE_BY_SQRT3) * (Vb - Vc);

	state_m->mod_alpha_measured = mod_alpha;
	state_m->mod_beta_measured = mod_beta;

	// Keep the modulation updated so that the filter stays updated
	// even when the motor is undriven.
	mod_alpha = v_alpha * voltage_normalize;
	mod_beta = v_beta * voltage_normalize;

	float abs_rpm = fabsf(RADPS2RPM_f(motor->m_speed_est_fast));
	float filter_const = 1.0f;
	if (abs_rpm < 10000.0f) {
		filter_const = 0.01f + abs_rpm * (0.99f / 10000.0f);
	}

#ifdef HW_HAS_PHASE_FILTERS
	float v_mag = NORM2_f(v_alpha, v_beta);
	ema_step(&state_m->v_mag_filter, v_mag * (1.0f + 0.1f * filter_const), filter_const);
	UTILS_NAN_ZERO(state_m->v_mag_filter);
#endif
	ema_step(&state_m->mod_alpha_filter, mod_alpha, filter_const);
	ema_step(&state_m->mod_beta_filter, mod_beta, filter_const);
	UTILS_NAN_ZERO(state_m->mod_alpha_filter);
	UTILS_NAN_ZERO(state_m->mod_beta_filter);

	state_m->v_alpha = v_alpha;
	state_m->v_beta = v_beta;
	state_m->is_using_phase_filters = false;

#ifdef HW_USE_LINE_TO_LINE
	// rotate alpha-beta 30 degrees to compensate for line-to-line phase voltage sensing
	float x_tmp = state_m->v_alpha;
	float y_tmp = state_m->v_beta;

	state_m->v_alpha = x_tmp * COS_MINUS_30_DEG - y_tmp * SIN_MINUS_30_DEG;
	state_m->v_beta = x_tmp * SIN_MINUS_30_DEG + y_tmp * COS_MINUS_30_DEG;

	// compensate voltage amplitude
	state_m->v_alpha *= ONE_BY_SQRT3;
	state_m->v_beta *= ONE_BY_SQRT3;
#endif
}

// The correction table of the encoder, with one value for each degree
static __attribute__((noinline, cold)) float encoder_correction(float enc_ang) {
	utils_norm_angle(&enc_ang); // Probably not needed
	int corr_ind = (int)enc_ang;
	utils_truncate_number_int(&corr_ind, 0, 359);
	return (float)g_backup.enc_corr[corr_ind];
}

/**
 * Read the encoder and calculate the electrical angle from it. In RAM with the read of the
 * sin/cos encoder, which is the encoder with the most work in this interrupt.
 *
 * @param type
 * The encoder that is configured, or ENCODER_TYPE_NONE if only the virtual motor is connected.
 */
FOC_AUX static __attribute__((noinline, cold)) void read_encoder_phase_virtual(
		motor_all_state_t *motor_now, const mc_configuration *conf_now, bool encoder_mode) {
	(void)conf_now;
	motor_now->m_phase_out_advance = 0.0f;
	float enc_ang = 0.0f;
	if (encoder_mode) {
		enc_ang = virtual_motor_get_angle_deg();
		float turns = enc_ang * motor_now->p_enc_scale + motor_now->p_enc_ofs;
		if (UTILS_UNLIKELY(g_backup.enc_corr_en == 1)) {
			turns -= encoder_correction(enc_ang) * (float)(1.0 / 360.0);
		}
		turns -= (float)(int)(turns + 0.5f);
		if (UTILS_UNLIKELY(turns > 0.5f)) {
			turns -= 1.0f;
		}
		motor_now->m_phase_now_encoder = turns * (float)(2.0 * M_PI);
	}
	motor_now->m_enc_ang_deg = enc_ang;
}

static void read_encoder_phase_other(motor_all_state_t *motor_now, const mc_configuration *conf_now,
		encoder_type_t type) {
	const bool encoder_mode = conf_now->foc_sensor_mode == FOC_SENSOR_MODE_ENCODER ||
			conf_now->foc_sensor_mode == FOC_SENSOR_MODE_ENCODER_AB;

	if (UTILS_UNLIKELY(virtual_motor_is_connected())) {
		read_encoder_phase_virtual(motor_now, conf_now, encoder_mode);
		return;
	}

	// SinCos is read by enc_sincos_read_phase_fast
	const float enc_ang = encoder_read_deg();

	// ABI gives the angle at the current sample, but the voltage is applied p_out_delay later. The
	// observer has its own offset and the other encoders are read asynchronously.
	float phase_out_advance = 0.0f;
	if (encoder_mode && motor_now->m_using_encoder &&
			(type == ENCODER_TYPE_ABI || type == ENCODER_TYPE_PWM_ABI)) {
		phase_out_advance = motor_now->m_speed_est_fast * motor_now->p_out_delay;
	}
	motor_now->m_phase_out_advance = phase_out_advance;

	FOC_PROFILE_LINE_FINE();

	// The angle is up to as many turns as the encoder ratio. p_enc_ofs includes +2 turns so
	// turns >= 0 in normal operation, letting one nearest-integer truncation center into [-0.5, 0.5).
	float turns = enc_ang * motor_now->p_enc_scale + motor_now->p_enc_ofs;
	if (UTILS_UNLIKELY(g_backup.enc_corr_en == 1)) {
		turns -= encoder_correction(enc_ang) * (float)(1.0 / 360.0);
	}
	turns -= (float)(int)(turns + 0.5f);
	if (UTILS_UNLIKELY(turns > 0.5f)) {
		turns -= 1.0f;
	}

	motor_now->m_phase_now_encoder = turns * (float)(2.0 * M_PI);
	motor_now->m_enc_ang_deg = enc_ang;
}

/**
 * Use the open loop phase and add the open loop current boost.
 *
 * @return
 * The Q axis current to use.
 */
static float sensor_openloop_assist(motor_all_state_t *motor_now, const mc_configuration *conf_now,
		float iq_set_tmp) {
	motor_now->m_motor_state.phase = motor_now->m_phase_now_observer_override;
	motor_now->m_observer_state.x1 = motor_now->m_observer_x1_override;
	motor_now->m_observer_state.x2 = motor_now->m_observer_x2_override;
	iq_set_tmp += conf_now->foc_sl_openloop_boost_q * SIGN(iq_set_tmp);
	if (conf_now->foc_sl_openloop_max_q > conf_now->cc_min_current) {
		utils_truncate_number_abs(&iq_set_tmp, conf_now->foc_sl_openloop_max_q);
	}
	return iq_set_tmp;
}

/**
 * The control loop while the motor is not running: track the motor with the measured
 * phase voltages, so that it can be started while it is spinning.
 */
static float control_loop_off(motor_all_state_t *motor_now, float dt, bool is_second_motor) {
	mc_configuration *conf_now = motor_now->m_conf;
	motor_state_t *state_now = &motor_now->m_motor_state;
	(void)is_second_motor;

	// The current is 0 when the motor is undriven. When the phases are shorted after a fault the
	// measured current is kept, as with it the observer tracks at zero voltage and the overcurrent
	// fault still works.
	const bool shorted = motor_now->m_pwm_mode == FOC_PWM_FULL_BRAKE;
	if (!shorted) {
		state_now->i_alpha = 0.0;
		state_now->i_beta = 0.0;
		state_now->id = 0.0;
		state_now->iq = 0.0;
		state_now->id_filter = 0.0;
		state_now->iq_filter = 0.0;
		state_now->i_abs = 0.0;
		state_now->i_abs_filter = 0.0;
	} else {
		// Clarke transform assuming balanced currents, of the samples that control_loop stored
		const volatile float *curr = &ADC_curr_norm_value[is_second_motor ? 3 : 0];
		const float ia = curr[0];
		state_now->i_alpha = ia;
		state_now->i_beta = ONE_BY_SQRT3 * ia + TWO_BY_SQRT3 * curr[1];
	}
	motor_now->m_duty_i_term = 0.0;
	motor_now->duty_pi_limit = 0.0f;
	motor_now->m_1dof.active = false;
#ifdef HW_HAS_INPUT_CURRENT_SENSOR
	GET_INPUT_CURRENT_OFFSET(); // TODO: should this be done here?
#endif
	state_now->i_bus = 0.0;

	// Track back emf
	update_valpha_vbeta(motor_now, 0.0, 0.0, 1.5 / state_now->v_bus, false);
#ifdef HFI_SAT_FOC
	if (conf_now->foc_sensor_mode == FOC_SENSOR_MODE_LC_HFI ||
			(conf_now->foc_sensor_mode == FOC_SENSOR_MODE_SENSORLESS &&
			conf_now->foc_observer_type == FOC_OBSERVER_SATURATED_FLUX)) {
#ifdef HW_HAS_DUAL_MOTORS
		hfi_foc_coast(is_second_motor ? &m_sat[1] : &m_sat[0], motor_now);
#else
		hfi_foc_coast(&m_sat, motor_now);
#endif
		state_now->iq_target = 0.f;
	}
#endif

	// Run observer
	foc_sat_update(motor_now, state_now->id_filter, state_now->iq_filter);
	float phase_shorted = 0.0;
	foc_observer_update(state_now->v_alpha, state_now->v_beta,
					state_now->i_alpha, state_now->i_beta,
					dt, &(motor_now->m_observer_state), shorted ? &phase_shorted : 0, motor_now);

	// The observer phase offset has to be added here as well, with 0.5 switching cycles offset
	// compared to when running. Otherwise going from undriven to driven causes a current
	// spike.
	float phase_offset = conf_now->foc_observer_offset;
	if (shorted) {
		// The state of Ortega is the stator flux, which only has the angle of the rotor without
		// current. Its phase output subtracts the current, as when running. Without that the angle stopped
		// during the short and the short was released at speed.
		motor_now->m_phase_now_observer = phase_shorted;
		phase_offset += 0.5;
	} else {
		motor_now->m_phase_now_observer = utils_fast_atan2(motor_now->m_x2_prev + motor_now->m_observer_state.x2,
														   motor_now->m_x1_prev + motor_now->m_observer_state.x1);
	}
	motor_now->m_phase_now_observer += motor_now->m_pll_speed * dt * phase_offset;
	utils_norm_angle_rad((float*)&motor_now->m_phase_now_observer);

	motor_now->m_x1_prev = motor_now->m_observer_state.x1;
	motor_now->m_x2_prev = motor_now->m_observer_state.x2;

	// Set motor phase
	{
		switch (conf_now->foc_sensor_mode) {
		case FOC_SENSOR_MODE_ENCODER:
		case FOC_SENSOR_MODE_ENCODER_AB:
			state_now->phase = foc_correct_encoder(
					motor_now->m_phase_now_observer,
					motor_now->m_phase_now_encoder,
					motor_now->m_speed_est_fast,
					conf_now->foc_sl_erpm,
					motor_now);
			break;
		case FOC_SENSOR_MODE_HALL:
			state_now->phase = foc_correct_hall(motor_now->m_phase_now_observer, dt, motor_now,
					utils_read_hall(motor_now != &m_motor_1, conf_now->m_hall_extra_samples));
			break;
		case FOC_SENSOR_MODE_SENSORLESS:
		case FOC_SENSOR_MODE_LC_HFI:
			state_now->phase = motor_now->m_phase_now_observer;
			break;
		case FOC_SENSOR_MODE_HFI:
		case FOC_SENSOR_MODE_HFI_V2:
		case FOC_SENSOR_MODE_HFI_V3:
		case FOC_SENSOR_MODE_HFI_V4:
		case FOC_SENSOR_MODE_HFI_V5:
		case FOC_SENSOR_MODE_HFI_START:{
			state_now->phase = motor_now->m_phase_now_observer;
			if (fabsf(RADPS2RPM_f(motor_now->m_pll_speed)) < conf_now->foc_hfi_reset_erpm) {
				motor_now->m_hfi.est_done_cnt = 0;
				motor_now->m_hfi.flip_cnt = 0;
			}
		} break;

		}

		utils_fast_sincos_better(state_now->phase,
				(float*)&state_now->phase_sin,
				(float*)&state_now->phase_cos);
	}

	// HFI Restore
#ifdef HW_HAS_DUAL_MOTORS
	if (is_second_motor) {
		CURRENT_FILTER_ON_M2();
	} else {
		CURRENT_FILTER_ON();
	}
#else
	CURRENT_FILTER_ON();
#endif

	motor_now->m_hfi.ind = 0;
	motor_now->m_hfi.ready = false;
	motor_now->m_hfi.double_integrator = 0.0;
	motor_now->m_hfi.is_samp_n = false;
	motor_now->m_hfi.prev_sample = 0.0;
	motor_now->m_hfi.prev_sample_d = 0.0;
	state_now->id_target = 0.0;
	state_now->id_override_hfi = false;
	motor_now->m_hfi.angle = state_now->phase;
	motor_now->m_hfi.double_integrator = -motor_now->m_speed_est_fast;

	float s = state_now->phase_sin;
	float c = state_now->phase_cos;

	if (shorted) {
		state_now->id = c * state_now->i_alpha + s * state_now->i_beta;
		state_now->iq = c * state_now->i_beta  - s * state_now->i_alpha;
		state_now->id_filter = ema_next(state_now->id_filter, state_now->id, conf_now->foc_current_filter_const);
		state_now->iq_filter = ema_next(state_now->iq_filter, state_now->iq, conf_now->foc_current_filter_const);
		state_now->i_abs = NORM2_f(state_now->id, state_now->iq);
		state_now->i_abs_filter = NORM2_f(state_now->id_filter, state_now->iq_filter);

		// Field weakening starts from the d axis current of the short when the motor is driven again, as
		// otherwise the current controllers would remove it at the voltage limit and charge the input.
		// Compared directly, as fmaxf and fminf are function calls, in their order so that a NaN gives 0.
		float i_fw = -state_now->id_filter;
		i_fw = i_fw > 0.0 ? i_fw : 0.0;
		motor_now->m_i_fw_set = i_fw < conf_now->foc_fw_current_max ? i_fw : conf_now->foc_fw_current_max;

		// Switched off once the line back-EMF is below the input voltage, where the body diodes no
		// longer rectify. Below that the short only brakes.
		if ((1.0 / ONE_BY_SQRT3) * conf_now->foc_motor_flux_linkage * fabsf(motor_now->m_speed_est_fast) <
				0.9 * state_now->v_bus) {
			stop_pwm_hw(motor_now);
			motor_now->m_i_fw_set = 0.0;
		}
	}

	// Park transform
	float vd_tmp = c * state_now->v_alpha + s * state_now->v_beta;
	float vq_tmp = c * state_now->v_beta  - s * state_now->v_alpha;

	UTILS_NAN_ZERO(state_now->vd);
	UTILS_NAN_ZERO(state_now->vq);

	ema_step(&state_now->vd, vd_tmp, motor_now->p_alpha_vdq);
	ema_step(&state_now->vq, vq_tmp, motor_now->p_alpha_vdq);

	// Set the current controller integrator to the BEMF voltage to avoid
	// a current spike when the motor is driven again. Notice that we have
	// to take decoupling into account.
	state_now->vd_int = state_now->vd;
	state_now->vq_int = state_now->vq;

	if (conf_now->foc_cc_decoupling == FOC_CC_DECOUPLING_BEMF ||
			conf_now->foc_cc_decoupling == FOC_CC_DECOUPLING_CROSS_BEMF) {
		state_now->vq_int -= foc_bemf(conf_now, motor_now->m_pll_speed);
	}

	// Update corresponding modulation
	/* voltage_normalize = 1/(2/3*V_bus) */
	const float voltage_normalize = 1.5 / state_now->v_bus;

	state_now->mod_d = state_now->vd * voltage_normalize;
	state_now->mod_q = state_now->vq * voltage_normalize;
	UTILS_NAN_ZERO(state_now->mod_q_filter);
	ema_step(&state_now->mod_q_filter, state_now->mod_q, motor_now->p_alpha_mod_q);
	utils_truncate_number_abs((float*)&state_now->mod_q_filter, 1.0);

	float phase_wrapped = state_now->phase;
	foc_norm_rad_fast(&phase_wrapped);
	int step = (int)((phase_wrapped + (float)M_PI) * (float)(6.0 / (2.0 * M_PI)));
	utils_truncate_number_int(&step, 0, 5);
	const int diff = step - motor_now->m_tacho_step_last;
	if (UTILS_UNLIKELY(diff != 0)) {
		control_loop_tacho_step(motor_now, step, diff);
	}
	return phase_wrapped;
}

FOC_AUX static __attribute__((noinline)) void audio_inject_cold(
		motor_all_state_t *motor, float dt, float voltage_normalize, float s, float c, bool apply_svm) {
	mc_audio_state *audio = &motor->m_audio;
	motor_state_t *state_m = &motor->m_motor_state;
	if (audio->mode == MC_AUDIO_TABLE) {
		if (dt != audio->last_dt) {
			const int midx = audio_motor_idx(audio);
			audio->last_dt = dt;
			for (int i = 0; i < MC_AUDIO_CHANNELS; i++) {
				audio->ch[i].step = audio_calc_step(audio->ch[i].len, audio->ch[i].shift, m_audio_freq[midx][i], dt);
			}
		}
		audio_update_fast_mode(audio);
		if (audio->fast_mode == 3u
				&& apply_svm
		) {
			audio_inject(motor, dt, voltage_normalize, s, c);
			return;
		}
		const uint32_t mask = audio->active_mask;
		float output = 0.0f;
		for (int i = 0; i < MC_AUDIO_CHANNELS; i++) {
			if (mask & (1u << i)) {
				mc_audio_ch_t *ach = &audio->ch[i];
				uint32_t pos = ach->pos + ach->step;
				if (ach->shift != 0) {
					ach->pos = pos;
					output = fmaf(ach->table[pos >> ach->shift], ach->voltage, output);
				} else {
					const uint32_t len_q16 = (uint32_t)ach->len << 16;
					if (pos >= len_q16) {
						pos -= len_q16;
					}
					ach->pos = pos;
					output = fmaf(ach->table[pos >> 16], ach->voltage, output);
				}
			}
		}
		const float mod_q_add = output * voltage_normalize;
		float ma = state_m->mod_alpha_raw - s * mod_q_add;
		float mb = state_m->mod_beta_raw + c * mod_q_add;
		const float lim = (float)(SQRT3_BY_2 * 0.95);
		const float mag_sq = ma * ma + mb * mb;
		if (mag_sq > lim * lim) {
			const float scale = lim * foc_fast_rsqrt(&g_foc_k, mag_sq);
			ma *= scale;
			mb *= scale;
		}
		state_m->mod_alpha_raw = ma;
		state_m->mod_beta_raw  = mb;
		if (apply_svm) {
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
			foc_svm_apply(ma, mb, motor, motor == &m_motor_1 ? TIM1 : TIM8);
#else
			foc_svm_apply(ma, mb, motor, TIM1);
#endif
		}
		return;
	}
	if (audio->mode != MC_AUDIO_SAMPLED) {
		if (apply_svm) {
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
			foc_svm_apply(state_m->mod_alpha_raw, state_m->mod_beta_raw, motor, motor == &m_motor_1 ? TIM1 : TIM8);
#else
			foc_svm_apply(state_m->mod_alpha_raw, state_m->mod_beta_raw, motor, TIM1);
#endif
		}
		return;
	}
	const int idx = audio->sample_table_now;
	const int8_t *table = audio->sample_table[idx];

	if (!table || !audio->sample_table_filled[idx]) {
		if (apply_svm) {
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
			foc_svm_apply(state_m->mod_alpha_raw, state_m->mod_beta_raw, motor, motor == &m_motor_1 ? TIM1 : TIM8);
#else
			foc_svm_apply(state_m->mod_alpha_raw, state_m->mod_beta_raw, motor, TIM1);
#endif
		}
		return;
	}

	const float mod_q_add = (float)table[(int)audio->sample_pos] * (1.0f / 128.0f) * audio->sample_voltage;

	float pos = audio->sample_pos + dt * audio->sample_freq;
	const float len_f = (float)audio->sample_table_len[idx];
	if (pos >= len_f) {
		pos -= len_f;
		audio->sample_table_filled[idx] = false;
		audio->sample_table_now = idx ^ 1;
	}
	audio->sample_pos = pos;

	float ma = state_m->mod_alpha_raw - s * mod_q_add;
	float mb = state_m->mod_beta_raw + c * mod_q_add;
	const float lim = (float)(SQRT3_BY_2 * 0.95);
	const float mag_sq = ma * ma + mb * mb;
	if (mag_sq > lim * lim) {
		const float scale = lim * foc_fast_rsqrt(&g_foc_k, mag_sq);
		ma *= scale;
		mb *= scale;
	}
	state_m->mod_alpha_raw = ma;
	state_m->mod_beta_raw  = mb;
	if (apply_svm) {
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
		foc_svm_apply(ma, mb, motor, motor == &m_motor_1 ? TIM1 : TIM8);
#else
		foc_svm_apply(ma, mb, motor, TIM1);
#endif
	}
}

static void audio_inject(motor_all_state_t *motor, float dt, float voltage_normalize, float s, float c) {
	mc_audio_state *audio = &motor->m_audio;

	if (UTILS_UNLIKELY(audio->fast_mode != 3u || dt != audio->last_dt)) {
		audio_inject_cold(motor, dt, voltage_normalize, s, c, true);
		return;
	}

	mc_audio_ch_t *ach = audio->ch;
	const float *tab = ach[0].table;
	const uint32_t sh = ach[0].shift;
	uint32_t p0 = ach[0].pos + ach[0].step;
	ach[0].pos = p0;
	float output = tab[p0 >> sh] * ach[0].voltage;

	uint32_t p1 = ach[1].pos + ach[1].step;
	ach[1].pos = p1;
	output += tab[p1 >> sh] * ach[1].voltage;

	uint32_t p2 = ach[2].pos + ach[2].step;
	ach[2].pos = p2;
	output += tab[p2 >> sh] * ach[2].voltage;

	uint32_t p3 = ach[3].pos + ach[3].step;
	ach[3].pos = p3;
	output += tab[p3 >> sh] * ach[3].voltage;

	// Inject voltage along q-axis as that gives the most volume
	const float mod_q_add = output * voltage_normalize;
	motor_state_t *state_m = &motor->m_motor_state;
	float ma = state_m->mod_alpha_raw - s * mod_q_add;
	float mb = state_m->mod_beta_raw + c * mod_q_add;
	const foc_consts_t *fk = &g_foc_k;
	const float mag_sq = ma * ma + mb * mb;
	if (mag_sq > fk->audio_lim_sq) {
		const float scale = fk->audio_lim * foc_fast_rsqrt(fk, mag_sq);
		ma *= scale;
		mb *= scale;
	}
	state_m->mod_alpha_raw = ma;
	state_m->mod_beta_raw  = mb;
#if defined(HW_HAS_DUAL_MOTORS) && !defined(HW_HAS_DUAL_PARALLEL)
	foc_svm_apply(ma, mb, motor, motor == &m_motor_1 ? TIM1 : TIM8);
#else
	foc_svm_apply(ma, mb, motor, TIM1);
#endif
}

/**
 * The first HFI version, which is also used for the six vector ambiguity resolution.
 *
 * @param hfi_voltage
 * The HFI voltage in V
 *
 * @param hfi_mod
 * The HFI voltage as modulation
 *
 * @param mod_alpha
 * @param mod_beta
 * The modulation that the pulse is added to
 */
static void hfi_inject_v1(motor_all_state_t *motor, float hfi_voltage, float hfi_mod,
		float *mod_alpha, float *mod_beta) {
	motor_state_t *state_m = &motor->m_motor_state;
	const mc_configuration *conf_now = motor->m_conf;
	hfi_state_t *hfi = &motor->m_hfi;

	const int tab_idx = hfi->ind * hfi->table_fact;

	if (hfi->is_samp_n) {
		const float sample_now = (utils_tab_cos_32_1[tab_idx] * state_m->i_alpha +
				utils_tab_sin_32_1[tab_idx] * state_m->i_beta);
		const float di = (sample_now - hfi->prev_sample);

		hfi->buffer_current[hfi->ind] = di;

		if (di > 0.01) {
			// Inverse of the inductance. This is what is needed for the FFT, not the inductance itself:
			// the measurement has a dc offset, which leaks into other bins when the inverse is taken first.
			hfi->buffer[hfi->ind] = (conf_now->foc_f_zv * di) / hfi_voltage;
		}

		int next_ind = hfi->ind + 1;
		if (next_ind >= hfi->samples) {
			next_ind = 0;
			hfi->ready = true;
		}
		hfi->ind = next_ind;

		const int next_tab = next_ind * hfi->table_fact;
		*mod_alpha += hfi_mod * utils_tab_cos_32_1[next_tab];
		*mod_beta += hfi_mod * utils_tab_sin_32_1[next_tab];
	} else {
		hfi->prev_sample = utils_tab_cos_32_1[tab_idx] * state_m->i_alpha +
				utils_tab_sin_32_1[tab_idx] * state_m->i_beta;

		*mod_alpha -= hfi_mod * utils_tab_cos_32_1[tab_idx];
		*mod_beta -= hfi_mod * utils_tab_sin_32_1[tab_idx];
	}
}

// The angle went through 0. Update the accumulator and finish m_pos_pid_now via tail call
// so update_pos_pid_div stays a pure leaf with zero lr/FP pushes.
static __attribute__((noinline, cold, noipa)) void update_pos_pid_div_wrap_finish(
		motor_all_state_t *motor_now, float angle_now) {
	const float ang_div_inv = motor_now->p_pid_ang_div_inv;

	if (angle_now < 90.0f && motor_now->m_pid_div_angle_last > 270.0f) {
		motor_now->m_pid_div_angle_accumulator += 360.0f * ang_div_inv;
		utils_norm_angle((float*)&motor_now->m_pid_div_angle_accumulator);
	} else if (angle_now > 270.0f && motor_now->m_pid_div_angle_last < 90.0f) {
		motor_now->m_pid_div_angle_accumulator -= 360.0f * ang_div_inv;
		utils_norm_angle((float*)&motor_now->m_pid_div_angle_accumulator);
	}

	motor_now->m_pid_div_angle_last = angle_now;
	float pos = motor_now->m_pid_div_angle_accumulator + angle_now * ang_div_inv;
	utils_norm_angle(&pos);
	motor_now->m_pos_pid_now = pos;
}

FOC_ICODERAM static void update_pos_pid_div(motor_all_state_t *motor_now, float angle_now) {
	const foc_consts_t *fk = &g_foc_k;
	const float d360 = fk->enc_360;
	// Both of the cases above are more than half a turn from the last angle
	if (UTILS_UNLIKELY(fabsf(angle_now - motor_now->m_pid_div_angle_last) > 0.5f * d360)) {
		update_pos_pid_div_wrap_finish(motor_now, angle_now);
		return;
	}

	motor_now->m_pid_div_angle_last = angle_now;

	float pos = motor_now->m_pid_div_angle_accumulator + angle_now * motor_now->p_pid_ang_div_inv;
	if (pos >= d360) {
		pos -= d360;
	}
	if (UTILS_UNLIKELY(pos < 0.0f || pos >= d360)) {
		update_pos_pid_div_wrap_finish(motor_now, angle_now);
		return;
	}
	motor_now->m_pos_pid_now = pos;
}

/**
 * Duty cycle control and braking. control_loop handles current control and duty cycle
 * control that is not ramping down without calling this. For those and for the control
 * modes that need neither, this does the same as the matching branch in control_loop.
 * Keep them in sync.
 *
 * @return
 * The Q axis current to use.
 */

// Cold fallback for rare control modes / transitions (open-loop duty, speed below min ERPM,
// duty-PI entry, brake zero-short transitions). Runs from flash so RAM holds only the hot steady path.
FOC_AUX static __attribute__((noinline)) FOC_NOIPA float control_mode_cold(motor_all_state_t *motor_now,
		const mc_configuration *conf_now, mc_control_mode control_mode, float dt, float iq_set_tmp) {
	motor_state_t *state_now = &motor_now->m_motor_state;

	const float duty_now = state_now->duty_now;
	const float duty_abs = fabsf(duty_now);
	const float vq_now = state_now->vq;
	const float speed_fast_now = motor_now->m_pll_speed;

	if (control_mode == CONTROL_MODE_CURRENT_BRAKE) {
		utils_truncate_number_abs(&iq_set_tmp, -conf_now->lo_current_min);
	}

	float duty_set = motor_now->m_duty_cycle_set;
	bool control_duty = control_mode == CONTROL_MODE_DUTY ||
			control_mode == CONTROL_MODE_OPENLOOP_DUTY ||
			control_mode == CONTROL_MODE_OPENLOOP_DUTY_PHASE;

	if (control_mode == CONTROL_MODE_CURRENT_BRAKE) {
		float brake_current = MAX(state_now->i_abs_filter, state_now->i_abs);
		if ((SIGN(speed_fast_now) != SIGN(motor_now->m_br_speed_before) ||
				SIGN(vq_now) != SIGN(motor_now->m_br_vq_before) ||
				fabsf(motor_now->m_duty_filtered) < 0.001f || motor_now->m_br_no_duty_samples < 10) &&
				brake_current < fabsf(iq_set_tmp)) {
			control_duty = true;
			duty_set = 0.0f;
			int n = motor_now->m_br_no_duty_samples;
			motor_now->m_br_no_duty_samples = n < 9 ? n + 1 : n == 9 ? 9 : 0;
		} else if (motor_now->m_br_no_duty_samples < 10) {
			control_duty = true;
			duty_set = 0.0f;
			motor_now->m_br_no_duty_samples++;
		}
	} else {
		motor_now->m_br_no_duty_samples = 100;
	}

	motor_now->m_br_speed_before = speed_fast_now;
	motor_now->m_br_vq_before = vq_now;

	if (control_mode == CONTROL_MODE_SPEED &&
			fabsf(motor_now->m_speed_pid_set_rpm) < conf_now->s_pid_min_erpm) {
		control_duty = true;
		duty_set = 0.0f;
	}

	if (!control_duty && motor_now->m_was_control_duty) {
		control_was_duty_reset(motor_now, state_now, conf_now);
	}
	motor_now->m_was_control_duty = control_duty;

	float current_max_for_duty = conf_now->lo_current_max;
	if (control_mode == CONTROL_MODE_CURRENT_BRAKE) {
		current_max_for_duty = fabsf(conf_now->lo_current_min);
	}

	if (!control_duty) {
		duty_pi_track(motor_now, current_max_for_duty);
		if (control_mode == CONTROL_MODE_CURRENT_BRAKE) {
			iq_set_tmp = -SIGN(speed_fast_now) * fabsf(iq_set_tmp);
		}
	} else if (fabsf(duty_set) < (duty_abs - 0.01f) &&
			(!motor_now->duty_was_pi || SIGN(motor_now->duty_pi_duty_last) == SIGN(duty_now))) {
		if (!motor_now->duty_was_pi) {
			motor_now->m_duty_i_term = motor_now->duty_pi_limit != 0.0f ?
					motor_now->duty_pi_iq / motor_now->duty_pi_limit : 0.0f;
		}
		motor_now->duty_pi_duty_last = duty_now;
		motor_now->duty_was_pi = true;

		bool reset_drive = control_mode == CONTROL_MODE_DUTY;
#ifdef HFI_SAT_FOC
		if (control_mode == CONTROL_MODE_CURRENT_BRAKE && M_SAT(motor_now)->injecting) {
			reset_drive = true;
		}
#endif
		if (reset_drive) {
			if (duty_now > 0.0f) {
				if (motor_now->m_duty_i_term > 0.0f) {
					motor_now->m_duty_i_term = 0.0f;
				}
			} else {
				if (motor_now->m_duty_i_term < 0.0f) {
					motor_now->m_duty_i_term = 0.0f;
				}
			}
		}

		const float error = duty_set - duty_now;
		const float scale = motor_now->m_vbus_inv;
		const float p_term = error * conf_now->foc_duty_dowmramp_kp * scale;
		float i_term = motor_now->m_duty_i_term + error * (conf_now->foc_duty_dowmramp_ki * dt) * scale;
		utils_truncate_number(&i_term, -1.0f, 1.0f);
		motor_now->m_duty_i_term = i_term;
		float output = p_term + i_term;
		utils_truncate_number(&output, -1.0f, 1.0f);
		iq_set_tmp = output * current_max_for_duty;
	} else {
		state_now->max_duty = duty_set;
		iq_set_tmp = duty_set > 0.0f ? current_max_for_duty : -current_max_for_duty;
		duty_pi_track(motor_now, current_max_for_duty);
	}

	return iq_set_tmp;
}

/**
 * Duty cycle down-ramping PI and steady current braking in zero-wait-state RAM.
 * Cold mode transitions and open-loop duty modes fall through to control_mode_cold in flash.
 */
static float control_mode_other(motor_all_state_t *motor_now, const mc_configuration *conf_now,
		mc_control_mode control_mode, float dt, float iq_set_tmp) {
	motor_state_t *state_now = &motor_now->m_motor_state;
	const float duty_now = state_now->duty_now;
	const float speed_fast_now = motor_now->m_pll_speed;
	const foc_consts_t *fk = &g_foc_k;

	if (UTILS_LIKELY(control_mode == CONTROL_MODE_DUTY && motor_now->duty_was_pi &&
			SIGN(motor_now->duty_pi_duty_last) == SIGN(duty_now))) {
		const float duty_set = motor_now->m_duty_cycle_set;
		motor_now->m_br_no_duty_samples = 100;
		motor_now->m_br_speed_before = speed_fast_now;
		motor_now->m_br_vq_before = state_now->vq;
		motor_now->m_was_control_duty = true;
		motor_now->duty_pi_duty_last = duty_now;

		float i_term = motor_now->m_duty_i_term;
		const float zero = fk->zero;
		if (duty_now > zero) {
			if (i_term > zero) {
				i_term = zero;
			}
		} else {
			if (i_term < zero) {
				i_term = zero;
			}
		}

		const float error = duty_set - duty_now;
		const float scale = motor_now->m_vbus_inv;
		const float p_term = error * conf_now->foc_duty_dowmramp_kp * scale;
		i_term += error * (conf_now->foc_duty_dowmramp_ki * dt) * scale;
		if (i_term < -1.0f) {
			i_term = -1.0f;
		} else if (i_term > 1.0f) {
			i_term = 1.0f;
		}
		motor_now->m_duty_i_term = i_term;

		float output = p_term + i_term;
		if (output < -1.0f) {
			output = -1.0f;
		} else if (output > 1.0f) {
			output = 1.0f;
		}
		return output * conf_now->lo_current_max;
	}

	if (control_mode == CONTROL_MODE_CURRENT_BRAKE && motor_now->m_br_no_duty_samples >= 10 &&
			!motor_now->m_was_control_duty &&
			SIGN(speed_fast_now) == SIGN(motor_now->m_br_speed_before) &&
			SIGN(state_now->vq) == SIGN(motor_now->m_br_vq_before) &&
			fabsf(motor_now->m_duty_filtered) >= fk->flux_rb_min) {
		const float lo_abs = -conf_now->lo_current_min;
		float iq_abs = fabsf(iq_set_tmp);
		if (iq_abs > lo_abs) {
			iq_abs = lo_abs;
		}
		motor_now->m_br_speed_before = speed_fast_now;
		motor_now->m_br_vq_before = state_now->vq;
		duty_pi_track(motor_now, fabsf(lo_abs));
		return -SIGN(speed_fast_now) * iq_abs;
	}

	return control_mode_cold(motor_now, conf_now, control_mode, dt, iq_set_tmp);
}

/**
 * Set the motor phase in the sensor modes that are not handled in control_loop.
 *
 * @return
 * The Q axis current to use, which is changed by the open loop startup assist.
 */
static float sensor_mode_other(motor_all_state_t *motor_now, const mc_configuration *conf_now,
		float dt, float iq_set_tmp) {
	motor_state_t *state_now = &motor_now->m_motor_state;

	switch (conf_now->foc_sensor_mode) {
	case FOC_SENSOR_MODE_ENCODER:
		if (encoder_index_found() || virtual_motor_is_connected()) {
			state_now->phase = foc_correct_encoder(
					motor_now->m_phase_now_observer,
					motor_now->m_phase_now_encoder,
					motor_now->m_speed_est_fast,
					conf_now->foc_sl_erpm,
					motor_now);
		} else {
			// Rotate the motor in open loop if the index isn't found.
			state_now->phase = motor_now->m_phase_now_encoder_no_index;
		}
		break;

	case FOC_SENSOR_MODE_ENCODER_AB:
		// AB encoder without index pin. Sync encoder to observer at sensorless ERPM
		// to establish and continuously correct the absolute position.
		if (fabsf(RADPS2RPM_f(motor_now->m_speed_est_fast)) >= conf_now->foc_sl_erpm) {
			float obs_deg = RAD2DEG_f(motor_now->m_phase_now_observer);
			float enc_deg = (obs_deg + conf_now->foc_encoder_offset) / conf_now->foc_encoder_ratio;
			if (conf_now->foc_encoder_inverted) {
				enc_deg = 360.0 - enc_deg;
			}
			encoder_set_deg(enc_deg);
		}

		if (encoder_index_found() || virtual_motor_is_connected()) {
			state_now->phase = foc_correct_encoder(
					motor_now->m_phase_now_observer,
					motor_now->m_phase_now_encoder,
					motor_now->m_speed_est_fast,
					conf_now->foc_sl_erpm,
					motor_now);
		} else if (motor_now->m_phase_observer_override) {
			// Open-loop startup assist before first sync (same as sensorless)
			iq_set_tmp = sensor_openloop_assist(motor_now, conf_now, iq_set_tmp);
		} else {
			// Use observer until first sync at sensorless ERPM
			state_now->phase = motor_now->m_phase_now_observer;
		}
		break;

	case FOC_SENSOR_MODE_HALL:
		state_now->phase = foc_correct_hall(motor_now->m_phase_now_observer, dt, motor_now,
				utils_read_hall(motor_now != &m_motor_1, conf_now->m_hall_extra_samples));
		break;

	case FOC_SENSOR_MODE_HFI_START:
		state_now->phase = motor_now->m_phase_now_observer;

		if (motor_now->m_phase_observer_override) {
			motor_now->m_hfi.est_done_cnt = 0;
			motor_now->m_hfi.flip_cnt = 0;

			if (motor_now->m_pid) {
				motor_now->m_pid->m_min_rpm_hyst_timer = 0.0;
				motor_now->m_pid->m_min_rpm_timer = 0.0;
			}
			motor_now->m_phase_observer_override = false;

			state_now->id_override_hfi = false;
		}
		break;

	default:
		break;
	}

	return iq_set_tmp;
}

// TIM1 and TIM8 preload the channel modes and output enables (CCPC), so all
// three phases change together on the next COM event. Channel 4, polarity
// and the compare preload bits are left alone.
FOC_AUX static __attribute__((noinline)) void set_bridge(TIM_TypeDef *tim, uint32_t mode, bool low_side) {
	const uint32_t high = TIM_CCER_CC1E | TIM_CCER_CC2E | TIM_CCER_CC3E;
	const uint32_t low = TIM_CCER_CC1NE | TIM_CCER_CC2NE | TIM_CCER_CC3NE;
	uint32_t enable = tim->CCER & ~high;
	tim->CCER = enable;
	tim->CCMR1 = (tim->CCMR1 & ~(TIM_CCMR1_OC1M | TIM_CCMR1_OC2M)) | mode | (mode << 8);
	tim->CCMR2 = (tim->CCMR2 & ~TIM_CCMR2_OC3M) | mode;
	tim->CCER = (enable & ~low) | high | (low_side ? low : 0);
}

static void stop_pwm_hw(motor_all_state_t *motor) {
#ifdef HFI_SAT_FOC
	hfi_foc_stop(M_SAT(motor), motor);
#endif
	motor->m_id_set = 0.0;
	motor->m_iq_set = 0.0;

	if (motor == &m_motor_1) {
		set_bridge(TIM1, TIM_ForcedAction_InActive, false);

		TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

#ifdef HW_HAS_DUAL_PARALLEL
		set_bridge(TIM8, TIM_ForcedAction_InActive, false);

		TIM_GenerateEvent(TIM8, TIM_EventSource_COM);
#endif

#ifdef HW_HAS_DRV8313
		DISABLE_BR();
#endif
		PHASE_FILTER_OFF();
	} else {
		set_bridge(TIM8, TIM_ForcedAction_InActive, false);

		TIM_GenerateEvent(TIM8, TIM_EventSource_COM);

#ifdef HW_HAS_DRV8313_2
		DISABLE_BR_2();
#endif

		PHASE_FILTER_OFF_M2();
	}

	motor->m_pwm_mode = FOC_PWM_DISABLED;
}

static void start_pwm_hw(motor_all_state_t *motor) {
	if (motor == &m_motor_1) {
		set_bridge(TIM1, TIM_OCMode_PWM1, true);

#ifdef HW_HAS_DUAL_PARALLEL
		set_bridge(TIM8, TIM_OCMode_PWM1, true);

		PHASE_FILTER_ON_M2();

#ifdef HW_HAS_DRV8313_2
		ENABLE_BR_2();
#endif
#endif

		// Generate COM event in ADC interrupt to get better synchronization
		//	TIM_GenerateEvent(TIM1, TIM_EventSource_COM);

#ifdef HW_HAS_DRV8313
		ENABLE_BR();
#endif
		PHASE_FILTER_ON();
	} else {
		set_bridge(TIM8, TIM_OCMode_PWM1, true);

#ifdef HW_HAS_DRV8313_2
		ENABLE_BR_2();
#endif
		PHASE_FILTER_ON_M2();
	}

	motor->m_pwm_mode = FOC_PWM_ENABLED;
}

static void full_brake_hw(motor_all_state_t *motor) {
	if (motor == &m_motor_1) {
		set_bridge(TIM1, TIM_ForcedAction_InActive, true);

#ifndef HW_HAS_DUAL_PARALLEL
		TIM_GenerateEvent(TIM1, TIM_EventSource_COM);
#endif
		PHASE_FILTER_ON();

#ifdef HW_HAS_DRV8313
		ENABLE_BR();
#endif

#ifdef HW_HAS_DUAL_PARALLEL
		set_bridge(TIM8, TIM_ForcedAction_InActive, true);

		// Both bridges drive the same phases and the dead time only acts within one timer, so the outputs
		// of both change together. Otherwise a low side of one bridge could be on together with the high
		// side of the same phase of the other.
		TIM_GenerateEvent(TIM1, TIM_EventSource_COM);
		TIM_GenerateEvent(TIM8, TIM_EventSource_COM);
		PHASE_FILTER_ON_M2();

#ifdef HW_HAS_DRV8313_2
		ENABLE_BR_2();
#endif
#endif
	} else {
		set_bridge(TIM8, TIM_ForcedAction_InActive, true);

		TIM_GenerateEvent(TIM8, TIM_EventSource_COM);
		PHASE_FILTER_ON_M2();

#ifdef HW_HAS_DRV8313_2
		ENABLE_BR_2();
#endif
	}

	motor->m_pwm_mode = FOC_PWM_FULL_BRAKE;
}

static void terminal_plot_hfi(int argc, const char **argv) {
	if (argc == 2) {
		int d = -1;
		sscanf(argv[1], "%d", &d);

		if (d == 0 || d == 1 || d == 2 || d == 3) {
			get_motor_now()->m_hfi_plot_en = d;
			if (get_motor_now()->m_hfi_plot_en == 1) {
				get_motor_now()->m_hfi_plot_sample = 0.0;
				commands_init_plot("Sample", "Value");
				commands_plot_add_graph("Phase");
				commands_plot_add_graph("Phase bin1");
				commands_plot_add_graph("Ld - Lq (uH");
				commands_plot_add_graph("L Diff Sat (uH)");
				commands_plot_add_graph("L Avg (uH)");
			} else if (get_motor_now()->m_hfi_plot_en == 2) {
				get_motor_now()->m_hfi_plot_sample = 0.0;
				commands_init_plot("Sample Index", "Value");
				commands_plot_add_graph("Current (A)");
				commands_plot_add_graph("Inductance (uH)");
			} else if (get_motor_now()->m_hfi_plot_en == 3) {
				get_motor_now()->m_hfi_plot_sample = 0.0;
				commands_init_plot("Sample Index", "Value");
				commands_plot_add_graph("Inductance");;
			}

			commands_printf(get_motor_now()->m_hfi_plot_en ?
					"HFI plot enabled" :
					"HFI plot disabled");
		} else {
			commands_printf("Invalid Argument. en has to be 0, 1, 2 or 3.\n");
		}
	} else {
		commands_printf("This command requires one argument.\n");
	}
}
