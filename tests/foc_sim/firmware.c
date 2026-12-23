// What the motor control code needs from the rest of the firmware and from the board.
#include "sim.h"
#include "ch.h"
#include "hal.h"
#include "hw.h"
#include "conf_general.h"
#include "comm_can.h"
#include "commands.h"
#include "eeprom.h"
#include "encoder/encoder.h"
#include "mc_interface.h"
#include "mempools.h"
#include "timer.h"
#include "timeout.h"
#include <math.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// Board
void hw_setup_adc_channels(void) {}
void hw_init_gpio(void) {}
uint8_t hw_id_from_uuid(void) { return 0; }
void ledpwm_set_intensity(unsigned int led, float intensity) { (void)led; (void)intensity; }
void ledpwm_update_pwm(void) {}
// MOSFETs of the boards with several sensors for them
float hw_get_temp_mos(void) { return 25.f; }
float hw100_400_get_temp(void) { return 25.f; }
float hw_classicp_get_temp(void) { return 25.f; }

// The TIM5 count is set before each interrupt
void timer_init(void) {}
float timer_calc_diff(uint32_t start, uint32_t time) { return (float)(time - start) / (float)TIMER_HZ; }
float timer_seconds_elapsed_since(uint32_t time) { return timer_calc_diff(time, TIM5->CNT); }
void timer_sleep(float seconds) { chThdSleep((systime_t)ceilf(seconds * CH_CFG_ST_FREQUENCY)); }

// Main program
#ifdef FOC_PROFILE_EN
foc_profile g_foc_profile;
#endif

// Configuration, in RAM instead of flash
static uint16_t m_eeprom[0x10000];
static bool m_eeprom_used[0x10000];
uint16_t EE_Init(void) { return FLASH_COMPLETE; }
uint16_t EE_ReadVariable(uint16_t address, uint16_t *data) {
	*data = m_eeprom[address];
	return m_eeprom_used[address] ? 0 : 1;
}
uint16_t EE_WriteVariable(uint16_t address, uint16_t data) {
	m_eeprom[address] = data;
	m_eeprom_used[address] = true;
	return FLASH_COMPLETE;
}

static app_configuration m_appconf;
const app_configuration *app_get_configuration(void) { return &m_appconf; }
mc_configuration *mempools_alloc_mcconf(void) { return calloc(1, sizeof(mc_configuration)); }
void mempools_free_mcconf(mc_configuration *conf) { free(conf); }

// The app timeout
volatile systime_t timeout_feed_timestamp[MAX_THREADS_MONITOR];
static systime_t m_timeout = 1000;
static float m_timeout_current;
static KILL_SW_MODE m_kill_sw;
void timeout_reset(void) {}
void timeout_configure(systime_t timeout, float brake_current, KILL_SW_MODE kill_sw) {
	m_timeout = timeout;
	m_timeout_current = brake_current;
	m_kill_sw = kill_sw;
}
systime_t timeout_get_timeout_msec(void) { return m_timeout; }
float timeout_get_brake_current(void) { return m_timeout_current; }
KILL_SW_MODE timeout_get_kill_sw_mode(void) { return m_kill_sw; }
bool timeout_has_timeout(void) { return false; }
bool timeout_kill_sw_active(void) { return false; }
bool timeout_had_IWDG_reset(void) { return false; }
void timeout_configure_IWDT_slowest(void) {}
void timeout_configure_IWDT(void) {}
bool timeout_flash_lock(void) { return true; }
void timeout_flash_unlock(int ignore_ms) { (void)ignore_ms; }

// An encoder without errors on the first motor, for FOC_SENSOR_MODE_ENCODER
bool encoder_init(volatile mc_configuration *conf) { (void)conf; return true; }
void encoder_update_config(volatile mc_configuration *conf) { (void)conf; }
bool encoder_index_found(void) { return true; }
float encoder_read_deg(void) {
	const shaft_t *s = &sim_drive[0].shaft;
	float angle = remainder(s->angle / s->m.pairs, 2. * M_PI) * (180. / M_PI);
	return angle < 0.f ? angle + 360.f : angle;
}
float encoder_read_deg_multiturn(void) { return encoder_read_deg(); }
void encoder_set_deg(float deg) { (void)deg; }
void encoder_deinit(void) {}
encoder_type_t m_encoder_type_now = ENCODER_TYPE_ABI;
ENCSINCOS_config_t encoder_cfg_sincos;
void enc_sincos_read_phase_fast(ENCSINCOS_config_t *cfg, struct motor_all_state_s *motor) { (void)cfg; (void)motor; }
void encoder_check_faults(volatile mc_configuration *conf, bool is_second_motor) { (void)conf; (void)is_second_motor; }

// Communication
bool sim_verbose;
int commands_printf(const char *format, ...) {
	if (sim_verbose) {
		va_list args;
		va_start(args, format);
		vfprintf(stderr, format, args);
		va_end(args);
		fputc('\n', stderr);
	}
	return 0;
}
void commands_init_plot(const char *namex, const char *namey) { (void)namex; (void)namey; }
void commands_plot_add_graph(const char *name) { (void)name; }
void commands_plot_set_graph(int graph) { (void)graph; }
void commands_send_plot_points(float x, float y) { (void)x; (void)y; }
void commands_send_mcconf(COMM_PACKET_ID id, mc_configuration *conf, void (*reply)(unsigned char *data, unsigned int len)) {
	(void)id; (void)conf; (void)reply;
}
void commands_send_samples(uint8_t *data, int len) { (void)data; (void)len; }
can_status_msg *comm_can_get_status_msg_index(int index) { static can_status_msg none = {.id = -1}; (void)index; return &none; }
can_status_msg_2 *comm_can_get_status_msg_2_index(int index) { static can_status_msg_2 none = {.id = -1}; (void)index; return &none; }
can_status_msg_3 *comm_can_get_status_msg_3_index(int index) { static can_status_msg_3 none = {.id = -1}; (void)index; return &none; }
can_status_msg_4 *comm_can_get_status_msg_4_index(int index) { static can_status_msg_4 none = {.id = -1}; (void)index; return &none; }
void events_add(const char *name, float param) { (void)name; (void)param; }
void shutdown_reset_timer(void) {}
void terminal_add_fault_data(fault_data *data) {
	commands_printf("%s", mc_interface_fault_to_string(data->fault));
}
void terminal_register_command_callback(const char *command, const char *help, const char *arg_names,
		void (*f)(int argc, const char **argv)) {
	(void)command; (void)help; (void)arg_names; (void)f;
}
void bms_init(bms_config *conf) { (void)conf; }
void bms_update_limits(float *i_in_min, float *i_in_max, float i_in_min_conf, float i_in_max_conf) {
	(void)i_in_min; (void)i_in_max; (void)i_in_min_conf; (void)i_in_max_conf;
}
