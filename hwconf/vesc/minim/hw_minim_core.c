/*
	Copyright 2023 Benjamin Vedder	benjamin@vedder.se

	This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
    */

#include "hw.h"

#include "ch.h"
#include "hal.h"
#include "stm32f4xx_conf.h"
#include "ema.h"
#include "utils_math.h"
#include <math.h>
#include "mc_interface.h"
#include "lispif.h"
#include "lispbm.h"
#include "terminal.h"
#include "commands.h"
#include "utils.h"
#include "ledpwm.h"
#include "main.h"
#include "app.h"
#include "comm_can.h"
#include "shutdown.h"

typedef enum {
	SWITCH_BOOTED = 0,
	SWITCH_TURN_ON_DELAY_ACTIVE,
	SWITCH_HELD_AFTER_TURN_ON,
	SWITCH_TURNED_ON,
	SWITCH_SHUTTING_DOWN,
} switch_states;

// Switch
static THD_WORKING_AREA(smart_switch_thread_wa, 256);
static THD_WORKING_AREA(switch_color_thread_wa, 256);
static THD_FUNCTION(switch_color_thread, arg);
static volatile switch_states switch_state = SWITCH_BOOTED;

static volatile float switch_bright = 0.75;
static bool switch_color_thd_running = false;
static volatile float bt_diff = 0.0;
static volatile bool shutdown_hold_en = true;
static volatile bool shutdown_sample_dis = false;
static mutex_t shutdown_mutex;
static volatile bool shutdown_mutex_init_done = false;

static volatile bool i2c_running = false;

// Sense thread
static THD_WORKING_AREA(sense_thread_wa, 256);
static THD_FUNCTION(sense_thread, arg);
static volatile bool sense_thd_running = false;
static volatile float speed_time = 0.0;
static volatile systime_t speed_update = 0;

// I2C configuration
static const I2CConfig i2cfg = {
		OPMODE_I2C,
		100000,
		STD_DUTY_CYCLE
};

static void terminal_button_test(int argc, const char **argv);

static lbm_value ext_basic_set_out(lbm_value *args, lbm_uint argn) {
	LBM_CHECK_ARGN_NUMBER(2);

	int pin = lbm_dec_as_i32(args[0]);
	int state = lbm_dec_as_i32(args[1]);

	lbm_value res = ENC_SYM_TRUE;

	switch (pin) {
	case 1:
		if (state) {
			OUT_1_ON();
		} else {
			OUT_1_OFF();
		}
		break;

	case 2:
		if (state) {
			OUT_2_ON();
		} else {
			OUT_2_OFF();
		}
		break;

	case 3:
		if (state) {
			OUT_3_ON();
		} else {
			OUT_3_OFF();
		}
		break;

	default:
		res = ENC_SYM_TERROR;
		break;
	}

	return res;
}

static lbm_value ext_speed_last_time(lbm_value *args, lbm_uint argn) {
	(void)args; (void)argn;
	return lbm_enc_float(speed_time);
}

static lbm_value ext_speed_age(lbm_value *args, lbm_uint argn) {
	(void)args; (void)argn;
	return lbm_enc_float(UTILS_AGE_S(speed_update));
}

static void load_extensions(bool main_found) {
	if (!main_found) {
		lbm_add_extension("hw-set-out", ext_basic_set_out);
		lbm_add_extension("speed-last-time", ext_speed_last_time);
		lbm_add_extension("speed-age", ext_speed_age);
	}
}

void hw_init_gpio(void) {
	if (!shutdown_mutex_init_done) {
		chMtxObjectInit(&shutdown_mutex);
		shutdown_mutex_init_done = true;
	}

	// GPIO clock enable
	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_GPIOA, ENABLE);
	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_GPIOB, ENABLE);
	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_GPIOC, ENABLE);
	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_GPIOD, ENABLE);

	// LEDs
	palSetPadMode(LED_GREEN_GPIO, LED_GREEN_PIN,
			PAL_MODE_OUTPUT_PUSHPULL |
			PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(LED_RED_GPIO, LED_RED_PIN,
			PAL_MODE_OUTPUT_PUSHPULL |
			PAL_STM32_OSPEED_HIGHEST);

	// GPIOA Configuration: Channel 1 to 3 as alternate function push-pull
	palSetPadMode(GPIOA, 8, PAL_MODE_ALTERNATE(GPIO_AF_TIM1) |
			PAL_STM32_OSPEED_HIGHEST |
			PAL_STM32_PUDR_FLOATING);
	palSetPadMode(GPIOA, 9, PAL_MODE_ALTERNATE(GPIO_AF_TIM1) |
			PAL_STM32_OSPEED_HIGHEST |
			PAL_STM32_PUDR_FLOATING);
	palSetPadMode(GPIOA, 10, PAL_MODE_ALTERNATE(GPIO_AF_TIM1) |
			PAL_STM32_OSPEED_HIGHEST |
			PAL_STM32_PUDR_FLOATING);

	palSetPadMode(GPIOB, 13, PAL_MODE_ALTERNATE(GPIO_AF_TIM1) |
			PAL_STM32_OSPEED_HIGHEST |
			PAL_STM32_PUDR_FLOATING);
	palSetPadMode(GPIOB, 14, PAL_MODE_ALTERNATE(GPIO_AF_TIM1) |
			PAL_STM32_OSPEED_HIGHEST |
			PAL_STM32_PUDR_FLOATING);
	palSetPadMode(GPIOB, 15, PAL_MODE_ALTERNATE(GPIO_AF_TIM1) |
			PAL_STM32_OSPEED_HIGHEST |
			PAL_STM32_PUDR_FLOATING);

	// Hall sensors
	palSetPadMode(HW_HALL_ENC_GPIO1, HW_HALL_ENC_PIN1, PAL_MODE_INPUT_PULLUP);
	palSetPadMode(HW_HALL_ENC_GPIO2, HW_HALL_ENC_PIN2, PAL_MODE_INPUT_PULLUP);
	palSetPadMode(HW_HALL_ENC_GPIO3, HW_HALL_ENC_PIN3, PAL_MODE_INPUT_PULLUP);
	
	// Phase filters
	palSetPadMode(GPIOC, 13, PAL_MODE_OUTPUT_OPENDRAIN | PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(GPIOC, 14, PAL_MODE_OUTPUT_OPENDRAIN | PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(GPIOC, 15, PAL_MODE_OUTPUT_OPENDRAIN | PAL_STM32_OSPEED_HIGHEST);
	PHASE_FILTER_OFF();

	// ADC Pins
	palSetPadMode(GPIOA, 0, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOA, 1, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOA, 2, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOA, 3, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOA, 6, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOA, 7, PAL_MODE_INPUT_ANALOG);

	palSetPadMode(GPIOB, 0, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOB, 1, PAL_MODE_INPUT_ANALOG);

	palSetPadMode(GPIOC, 0, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOC, 1, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOC, 2, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOC, 3, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOC, 4, PAL_MODE_INPUT_ANALOG);
	palSetPadMode(GPIOC, 5, PAL_MODE_INPUT_ANALOG);

	// DAC as voltage reference for shunt amps
	palSetPadMode(GPIOA, 4, PAL_MODE_INPUT_ANALOG);
	RCC_APB1PeriphClockCmd(RCC_APB1Periph_DAC, ENABLE);
	DAC->CR |= DAC_CR_EN1;
	DAC->DHR12R1 = 2047;

	palSetPadMode(OUT_1_GPIO, OUT_1_PIN, PAL_MODE_OUTPUT_PUSHPULL | PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(OUT_2_GPIO, OUT_2_PIN, PAL_MODE_OUTPUT_PUSHPULL | PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(OUT_3_GPIO, OUT_3_PIN, PAL_MODE_OUTPUT_PUSHPULL | PAL_STM32_OSPEED_HIGHEST);

	OUT_1_OFF();
	OUT_2_OFF();
	OUT_3_OFF();

	lispif_add_ext_load_callback(load_extensions);

	terminal_register_command_callback(
			"test_button",
			"Try sampling the shutdown button",
			0,
			terminal_button_test);
}

void hw_setup_adc_channels(void) {
	// ADC1 regular channels
	ADC_RegularChannelConfig(ADC1, ADC_Channel_10, 1, ADC_SampleTime_15Cycles); //0
	ADC_RegularChannelConfig(ADC1, ADC_Channel_0, 2, ADC_SampleTime_15Cycles);  //3
	ADC_RegularChannelConfig(ADC1, ADC_Channel_5, 3, ADC_SampleTime_15Cycles);  //6
	ADC_RegularChannelConfig(ADC1, ADC_Channel_14, 4, ADC_SampleTime_15Cycles); //9
	ADC_RegularChannelConfig(ADC1, ADC_Channel_Vrefint, 5, ADC_SampleTime_15Cycles);    //12
	ADC_RegularChannelConfig(ADC1, ADC_Channel_8, 6, ADC_SampleTime_15Cycles);  //15

	// ADC2 regular channels
	ADC_RegularChannelConfig(ADC2, ADC_Channel_11, 1, ADC_SampleTime_15Cycles); //1
	ADC_RegularChannelConfig(ADC2, ADC_Channel_1, 2, ADC_SampleTime_15Cycles);  //4
	ADC_RegularChannelConfig(ADC2, ADC_Channel_6, 3, ADC_SampleTime_15Cycles);  //7
	ADC_RegularChannelConfig(ADC2, ADC_Channel_15, 4, ADC_SampleTime_15Cycles); //10
	ADC_RegularChannelConfig(ADC2, ADC_Channel_7, 5, ADC_SampleTime_15Cycles);  //13
	ADC_RegularChannelConfig(ADC2, ADC_Channel_9, 6, ADC_SampleTime_15Cycles);  //16

	// ADC3 regular channels
	ADC_RegularChannelConfig(ADC3, ADC_Channel_12, 1, ADC_SampleTime_15Cycles); //2
	ADC_RegularChannelConfig(ADC3, ADC_Channel_2, 2, ADC_SampleTime_15Cycles);  //5
	ADC_RegularChannelConfig(ADC3, ADC_Channel_3, 3, ADC_SampleTime_15Cycles);  //8
	ADC_RegularChannelConfig(ADC3, ADC_Channel_13, 4, ADC_SampleTime_15Cycles); //11
	ADC_RegularChannelConfig(ADC3, ADC_Channel_1, 5, ADC_SampleTime_15Cycles);  //14
	ADC_RegularChannelConfig(ADC3, ADC_Channel_2, 6, ADC_SampleTime_15Cycles);  //17

	// Injected channels
	ADC_InjectedChannelConfig(ADC1, ADC_Channel_10, 1, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC2, ADC_Channel_11, 1, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC3, ADC_Channel_12, 1, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC1, ADC_Channel_10, 2, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC2, ADC_Channel_11, 2, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC3, ADC_Channel_12, 2, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC1, ADC_Channel_10, 3, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC2, ADC_Channel_11, 3, ADC_SampleTime_15Cycles);
	ADC_InjectedChannelConfig(ADC3, ADC_Channel_12, 3, ADC_SampleTime_15Cycles);

	if (!sense_thd_running) {
		chThdCreateStatic(sense_thread_wa, sizeof(sense_thread_wa), NORMALPRIO, sense_thread, NULL);
		sense_thd_running = true;
	}

	if (!switch_color_thd_running) {
		chThdCreateStatic(switch_color_thread_wa, sizeof(switch_color_thread_wa), LOWPRIO, switch_color_thread, NULL);
		switch_color_thd_running = true;
	}
}

// ADC-version with filtering and hysteresis
static THD_FUNCTION(sense_thread, arg) {
	(void)arg;

	chRegSetThreadName("hw-wheel");

	float volts = ADC_VOLTS(ADC_IND_EXT3);
	bool speed_last = volts < 1.5;

	for (;;) {
		bool speed = false;

		ema_step(&volts, ADC_VOLTS(ADC_IND_EXT3), 0.5);

		if (speed_last) {
			speed = volts < 1.3;
		} else {
			speed = volts < 0.6;
		}

		if (speed && speed != speed_last) {
			float time = UTILS_AGE_S(speed_update);
			if (time > 0.05) { // Max 900 RPM
				speed_time = time;
				speed_update = chVTGetSystemTimeX();
			}
		}

		speed_last = speed;
		chThdSleep(1);
	}
}

// Digital version
//static THD_FUNCTION(sense_thread, arg) {
//	(void)arg;
//
//	chRegSetThreadName("hw-wheel");
//
//	int speed_last = palReadPad(HW_ADC_EXT3_GPIO, HW_ADC_EXT3_PIN);
//
//	for (;;) {
//		bool speed = palReadPad(HW_ADC_EXT3_GPIO, HW_ADC_EXT3_PIN);
//
//		if (speed && speed != speed_last) {
//			float time = UTILS_AGE_S(speed_update);
//			if (time > 0.05) { // Max 900 RPM
//				speed_time = time;
//				speed_update = chVTGetSystemTimeX();
//			}
//		}
//
//		speed_last = speed;
//		chThdSleep(1);
//	}
//}

void hw_start_i2c(void) {
	i2cAcquireBus(&HW_I2C_DEV);

	if (!i2c_running) {
		palSetPadMode(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN,
				PAL_MODE_ALTERNATE(HW_I2C_GPIO_AF) |
				PAL_STM32_OTYPE_OPENDRAIN |
				PAL_STM32_OSPEED_MID1 |
				PAL_STM32_PUDR_PULLUP);
		palSetPadMode(HW_I2C_SDA_PORT, HW_I2C_SDA_PIN,
				PAL_MODE_ALTERNATE(HW_I2C_GPIO_AF) |
				PAL_STM32_OTYPE_OPENDRAIN |
				PAL_STM32_OSPEED_MID1 |
				PAL_STM32_PUDR_PULLUP);

		i2cStart(&HW_I2C_DEV, &i2cfg);
		i2c_running = true;
	}

	i2cReleaseBus(&HW_I2C_DEV);
}

void hw_stop_i2c(void) {
	i2cAcquireBus(&HW_I2C_DEV);

	if (i2c_running) {
		palSetPadMode(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN, PAL_MODE_INPUT);
		palSetPadMode(HW_I2C_SDA_PORT, HW_I2C_SDA_PIN, PAL_MODE_INPUT);

		i2cStop(&HW_I2C_DEV);
		i2c_running = false;

	}

	i2cReleaseBus(&HW_I2C_DEV);
}

/**
 * Try to restore the i2c bus
 */
void hw_try_restore_i2c(void) {
	if (i2c_running) {
		i2cAcquireBus(&HW_I2C_DEV);

		palSetPadMode(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN,
				PAL_STM32_OTYPE_OPENDRAIN |
				PAL_STM32_OSPEED_MID1 |
				PAL_STM32_PUDR_PULLUP);

		palSetPadMode(HW_I2C_SDA_PORT, HW_I2C_SDA_PIN,
				PAL_STM32_OTYPE_OPENDRAIN |
				PAL_STM32_OSPEED_MID1 |
				PAL_STM32_PUDR_PULLUP);

		palSetPad(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN);
		palSetPad(HW_I2C_SDA_PORT, HW_I2C_SDA_PIN);

		chThdSleep(1);

		for(int i = 0;i < 16;i++) {
			palClearPad(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN);
			chThdSleep(1);
			palSetPad(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN);
			chThdSleep(1);
		}

		// Generate start then stop condition
		palClearPad(HW_I2C_SDA_PORT, HW_I2C_SDA_PIN);
		chThdSleep(1);
		palClearPad(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN);
		chThdSleep(1);
		palSetPad(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN);
		chThdSleep(1);
		palSetPad(HW_I2C_SDA_PORT, HW_I2C_SDA_PIN);

		palSetPadMode(HW_I2C_SCL_PORT, HW_I2C_SCL_PIN,
				PAL_MODE_ALTERNATE(HW_I2C_GPIO_AF) |
				PAL_STM32_OTYPE_OPENDRAIN |
				PAL_STM32_OSPEED_MID1 |
				PAL_STM32_PUDR_PULLUP);

		palSetPadMode(HW_I2C_SDA_PORT, HW_I2C_SDA_PIN,
				PAL_MODE_ALTERNATE(HW_I2C_GPIO_AF) |
				PAL_STM32_OTYPE_OPENDRAIN |
				PAL_STM32_OSPEED_MID1 |
				PAL_STM32_PUDR_PULLUP);

		HW_I2C_DEV.state = I2C_STOP;
		i2cStart(&HW_I2C_DEV, &i2cfg);

		i2cReleaseBus(&HW_I2C_DEV);
	}
}

bool smart_switch_is_pressed(void) {
	if (!shutdown_mutex_init_done || shutdown_sample_dis || utils_sys_is_locked()) {
		return false;
	}

	chMtxLock(&shutdown_mutex);

	if (shutdown_sample_dis) {
		chMtxUnlock(&shutdown_mutex);
		return false;
	}

	bt_diff = 0.0;
	int samples = 10;

	for (int i = 0;i < samples;i++) {
		palSetPadMode(SWITCH_OUT_GPIO, SWITCH_OUT_PIN, PAL_MODE_INPUT_ANALOG);
		chThdSleep(5);
		float val1 = ADC_VOLTS(ADC_IND_SHUTDOWN);
		chThdSleepMilliseconds(5);
		float val2 = ADC_VOLTS(ADC_IND_SHUTDOWN);

		if (shutdown_hold_en) {
			palSetPadMode(SWITCH_OUT_GPIO, SWITCH_OUT_PIN, PAL_MODE_OUTPUT_PUSHPULL);
		}

		chThdSleepMilliseconds(1);

		bt_diff += (val1 - val2);
	}

	bt_diff /= (float)samples;

	chMtxUnlock(&shutdown_mutex);

	return (bt_diff < 0.34);
}

void hw_shutdown_set_hold(bool hold) {
	shutdown_hold_en = hold;

	if (hold) {
		palSetPadMode(SWITCH_OUT_GPIO, SWITCH_OUT_PIN, PAL_MODE_OUTPUT_PUSHPULL);
		palSetPad(SWITCH_OUT_GPIO, SWITCH_OUT_PIN);
	} else {
		palSetPadMode(SWITCH_OUT_GPIO, SWITCH_OUT_PIN, PAL_MODE_INPUT_ANALOG);
	}
}

void smart_switch_shut_down(void) {
	switch_state = SWITCH_SHUTTING_DOWN;
}

static THD_FUNCTION(switch_color_thread, arg) {
	(void)arg;
	chRegSetThreadName("switch_color");
	float switch_red = 0.0;
	float switch_green = 0.0;
	float switch_blue = 0.0;

	for(int i = 0; i < 400; i++) {
		float angle = i*3.14/400.0;
		float s,c;
		utils_fast_sincos_better(angle, &s, &c);
		switch_blue = 0.75* c*c;
		ledpwm_set_intensity(LED_HW1,switch_bright*switch_blue);
		utils_fast_sincos_better(angle + 3.14/3.0, &s, &c);
		switch_green = 0.75* c*c;
		ledpwm_set_intensity(LED_HW2,switch_bright*switch_green);
		utils_fast_sincos_better(angle + 6.28/3.0, &s, &c);
		switch_red = 0.75* c*c;
		ledpwm_set_intensity(LED_HW3,switch_bright*switch_red);
		chThdSleepMilliseconds(4);
	}
	float switch_red_old = switch_red_old;
	float switch_green_old = switch_green;
	float switch_blue_old = switch_blue;
	float wh_left;
	float left = mc_interface_get_battery_level(&wh_left);

	if (left < 0.5) {
		float intense = utils_map(left,0.0, 0.5, 0.0, 1.0);
		utils_truncate_number(&intense,0,1);
		switch_blue = intense;
		switch_red  = 1.0-intense;
	} else {
		float intense = utils_map(left , 0.5, 1.0, 0.0, 1.0);
		utils_truncate_number(&intense,0,1);
		switch_green = intense;
		switch_blue  = 1.0-intense;
	}

	for (int i = 0; i < 100; i++) {
		float red_now = utils_map((float) i,0.0, 100.0, switch_red_old, switch_red);
		float blue_now = utils_map((float) i,0.0, 100.0, switch_blue_old, switch_blue);
		float green_now = utils_map((float) i,0.0, 100.0, switch_green_old, switch_green);
		ledpwm_set_intensity(LED_HW1, switch_bright*blue_now);
		ledpwm_set_intensity(LED_HW2, switch_bright*green_now);
		ledpwm_set_intensity(LED_HW3, switch_bright*red_now);
		chThdSleepMilliseconds(2);
	}

	for (;;) {
		mc_fault_code fault = mc_interface_get_fault();

		if (fault != FAULT_CODE_NONE) {
			ledpwm_set_intensity(LED_HW2, 0);
			ledpwm_set_intensity(LED_HW1, 0);
			for (int i = 0;i < (int)fault;i++) {
				ledpwm_set_intensity(LED_HW3, 1.0);
				chThdSleepMilliseconds(250);
				ledpwm_set_intensity(LED_HW3, 0.0);
				chThdSleepMilliseconds(250);
			}

			chThdSleepMilliseconds(500);
		} else {
			left = mc_interface_get_battery_level(&wh_left);
			if (left < 0.5){
				float intense = utils_map(left,0.0, 0.5, 0.0, 1.0);
				utils_truncate_number(&intense,0,1);
				switch_blue = intense;
				switch_red  = 1.0-intense;
				switch_green = 0;
			} else {
				float intense = utils_map(left , 0.5, 1.0, 0.0, 1.0);
				utils_truncate_number(&intense,0,1);
				switch_green = intense;
				switch_blue  = 1.0-intense;
				switch_red = 0;
			}
			ledpwm_set_intensity(LED_HW1, switch_bright*switch_blue);
			ledpwm_set_intensity(LED_HW2, switch_bright*switch_green);
			ledpwm_set_intensity(LED_HW3, switch_bright*switch_red);
		}

		chThdSleepMilliseconds(20);
	}
}

static THD_FUNCTION(smart_switch_thread, arg) {
	(void)arg;
	chRegSetThreadName("smart_switch");
	systime_t switch_pressed_ts = chVTGetSystemTimeX();

	for (;;) {
		const app_configuration *conf = app_get_configuration();

		switch (switch_state) {
		case SWITCH_BOOTED:
			switch_state = SWITCH_TURN_ON_DELAY_ACTIVE;
			break;

		case SWITCH_TURN_ON_DELAY_ACTIVE:
			switch_state = SWITCH_HELD_AFTER_TURN_ON;

			// Wait for other systems to boot up before proceeding
			while (!main_init_done()) {
				chThdSleepMilliseconds(200);
			}
			break;

		case SWITCH_HELD_AFTER_TURN_ON:
			if (smart_switch_is_pressed() && conf->shutdown_mode != SHUTDOWN_MODE_ALWAYS_OFF) {
				switch_state = SWITCH_HELD_AFTER_TURN_ON;
			} else {
				switch_state = SWITCH_TURNED_ON;
			}
			break;

		case SWITCH_TURNED_ON:
			if (conf->shutdown_mode == SHUTDOWN_MODE_ALWAYS_OFF) {
				switch_bright = 1.0;

				if (mc_interface_get_input_voltage_filtered() < 35.0) {
					hw_shutdown_set_hold(false);
				} else {
					hw_shutdown_set_hold(true);
					if (smart_switch_is_pressed()) {
						switch_pressed_ts = chVTGetSystemTimeX();
					}

					if (UTILS_AGE_S(switch_pressed_ts) > ((float)(SMART_SWITCH_MSECS_PRESSED_OFF) / 1000.0)) {
						switch_state = SWITCH_SHUTTING_DOWN;
					}
				}
			} else {
				if (smart_switch_is_pressed() && conf->shutdown_mode != SHUTDOWN_MODE_ALWAYS_ON) {
					switch_bright = 0.5;
				} else {
					switch_bright = 1.0;
					switch_pressed_ts = chVTGetSystemTimeX();
				}

				if (UTILS_AGE_S(switch_pressed_ts) > ((float)(SMART_SWITCH_MSECS_PRESSED_OFF) / 1000.0)) {
					switch_state = SWITCH_SHUTTING_DOWN;
				}
			}
			break;

		case SWITCH_SHUTTING_DOWN:
			switch_bright = 0;
			systime_t tStart = chVTGetSystemTimeX();
			while (smart_switch_is_pressed()) {
				chThdSleepMilliseconds(10);
				if (UTILS_AGE_S(tStart) > 10.0) {
					switch_pressed_ts = chVTGetSystemTimeX();
					switch_state = SWITCH_TURNED_ON;
					break;
				}
			}

			if (switch_state == SWITCH_TURNED_ON) {
				break;
			}

			shutdown_save_and_hold();
			comm_can_shutdown(255);

			mc_interface_ignore_input_both(20000);
			mc_interface_release_motor_override_both();

			if (mc_interface_wait_for_motor_release_both(9.0)) {
				hw_shutdown_set_hold(false);
				chThdSleepMilliseconds(10000);
			}

			// Shutdown never happened
			hw_shutdown_set_hold(true);
			switch_state = SWITCH_TURN_ON_DELAY_ACTIVE;
			break;

		default:
			break;
		}

		chThdSleepMilliseconds(1);
	}
}

void smart_switch_thread_start(void) {
	chThdCreateStatic(smart_switch_thread_wa, sizeof(smart_switch_thread_wa),
					  NORMALPRIO, smart_switch_thread, NULL);
}

void smart_switch_pin_init(void) {
	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_GPIOB, ENABLE);
	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_GPIOD, ENABLE);
	RCC_AHB1PeriphClockCmd(RCC_AHB1Periph_GPIOE, ENABLE);

	palSetPadMode(SWITCH_OUT_GPIO,SWITCH_OUT_PIN, PAL_MODE_OUTPUT_PUSHPULL | PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(SWITCH_LED_1_GPIO,SWITCH_LED_1_PIN, PAL_MODE_OUTPUT_OPENDRAIN | PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(SWITCH_LED_2_GPIO,SWITCH_LED_2_PIN, PAL_MODE_OUTPUT_OPENDRAIN | PAL_STM32_OSPEED_HIGHEST);
	palSetPadMode(SWITCH_LED_3_GPIO,SWITCH_LED_3_PIN, PAL_MODE_OUTPUT_OPENDRAIN | PAL_STM32_OSPEED_HIGHEST);
	palSetPad(SWITCH_OUT_GPIO, SWITCH_OUT_PIN);
	LED_SWITCH_B_ON();
	LED_SWITCH_R_OFF();
	LED_SWITCH_G_OFF();
	return;
}

void smart_switch_set_sampling_disabled(bool dis) {
	if (!shutdown_mutex_init_done || utils_sys_is_locked()) {
		shutdown_sample_dis = dis;
		return;
	}

	chMtxLock(&shutdown_mutex);
	shutdown_sample_dis = dis;
	chMtxUnlock(&shutdown_mutex);
}

static void terminal_button_test(int argc, const char **argv) {
	(void)argc;
	(void)argv;

	for (int i = 0;i < 40;i++) {
		commands_printf("BT: %d %.2f", smart_switch_is_pressed(), (double)bt_diff);
		chThdSleepMilliseconds(100);
	}
}
