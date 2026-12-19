// SPDX-License-Identifier: GPL-3.0-or-later
// Builds the BLDC and DC drive only for controllers that can select it.
// On FOC-only hardware the callers still need the stopped-drive entry
// points. A board that can switch to a single BLDC motor needs both drives.
#include "mcpwm.h"

#if !defined(HW_HAS_DUAL_PARALLEL) && (!defined(HW_HAS_DUAL_MOTORS) || defined(HW_SET_SINGLE_MOTOR))
#include "mcpwm.c"
#else

volatile float mcpwm_detect_currents[6];
volatile float mcpwm_detect_voltages[6];
volatile float mcpwm_detect_currents_diff[6];
volatile int mcpwm_vzero;

void mcpwm_init(volatile mc_configuration *configuration) {
	(void)configuration;
}

void mcpwm_deinit(void) {
}

bool mcpwm_init_done(void) {
	return false;
}

void mcpwm_set_configuration(volatile mc_configuration *configuration) {
	(void)configuration;
}

void mcpwm_set_duty(float dutyCycle) {
	(void)dutyCycle;
}

void mcpwm_set_duty_noramp(float dutyCycle) {
	(void)dutyCycle;
}

void mcpwm_set_pid_speed(float rpm) {
	(void)rpm;
}

void mcpwm_set_pid_pos(float pos) {
	(void)pos;
}

void mcpwm_set_current(float current) {
	(void)current;
}

void mcpwm_set_brake_current(float current) {
	(void)current;
}

void mcpwm_release_motor(void) {
}

void mcpwm_stop_pwm(void) {
}

void mcpwm_set_detect(void) {
}

void mcpwm_switch_comm_mode(mc_comm_mode next) {
	(void)next;
}

void mcpwm_reset_hall_detect_table(void) {
}

void mcpwm_adc_inj_int_handler(void) {
}

mc_state mcpwm_get_state(void) {
	return MC_STATE_OFF;
}

// The sample log indexes the detection arrays with this step minus one.
int mcpwm_get_comm_step(void) {
	return 1;
}

int mcpwm_get_hall_detect_result(int8_t *table) {
	(void)table;
	return -1;
}

int mcpwm_read_hall_phase(void) {
	return 0;
}

int mcpwm_set_tachometer_value(int steps) {
	(void)steps;
	return 0;
}

int mcpwm_get_tachometer_value(bool reset) {
	(void)reset;
	return 0;
}

int mcpwm_get_tachometer_abs_value(bool reset) {
	(void)reset;
	return 0;
}

bool mcpwm_is_dccal_done(void) {
	return true;
}

mc_rpm_dep_struct mcpwm_get_rpm_dep(void) {
	return (mc_rpm_dep_struct){0};
}

float mcpwm_get_duty_cycle_set(void) {
	return 0.f;
}

float mcpwm_get_duty_cycle_now(void) {
	return 0.f;
}

float mcpwm_get_switching_frequency_now(void) {
	return 0.f;
}

float mcpwm_get_rpm(void) {
	return 0.f;
}

float mcpwm_get_tot_current(void) {
	return 0.f;
}

float mcpwm_get_tot_current_filtered(void) {
	return 0.f;
}

float mcpwm_get_tot_current_directional(void) {
	return 0.f;
}

float mcpwm_get_tot_current_directional_filtered(void) {
	return 0.f;
}

float mcpwm_get_tot_current_in(void) {
	return 0.f;
}

float mcpwm_get_tot_current_in_filtered(void) {
	return 0.f;
}

float mcpwm_get_detect_pos(void) {
	return 0.f;
}

float mcpwm_read_reset_avg_cycle_integrator(void) {
	return 0.f;
}

float mcpwm_get_last_inj_adc_isr_duration(void) {
	return 0.f;
}

#endif
