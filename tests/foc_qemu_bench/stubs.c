/*
 * Minimal RTOS / peripheral / driver stubs so the real production FOC firmware
 * files (mcpwm_foc.c, foc_math.c, mc_interface.c, encoder.c, enc_abi.c,
 * enc_sincos.c, utils_math.c, utils_sys.c, ledpwm.c, timeout.c, timer.c,
 * virtual_motor.c, confgenerator.c) link and execute bare-metal in QEMU.
 */
#include "ch.h"
#include "hal.h"
#include "stm32f4xx_conf.h"
#include "hw.h"
#include "conf_general.h"
#include "confgenerator.h"
#include "encoder/encoder_cfg.h"
#include "datatypes.h"
#include "main.h"
#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>
#include <string.h>

/* ChibiOS scheduler state */
ch_system_t ch;
static thread_t fake_thread;

void bench_stubs_init(void) {
    memset(&ch, 0, sizeof(ch));
    memset(&fake_thread, 0, sizeof(fake_thread));
    fake_thread.motor_selected = 1;
    ch.rlist.r_current = &fake_thread;
}

/* Global VESC state */
volatile backup_data g_backup;
#ifdef FOC_PROFILE_EN
foc_profile g_foc_profile;
#endif
CrashInfo crash_info;
bool conf_general_permanent_nrf_found = false;

/* Encoder configs (minimal, matching encoder_cfg.c for ABI and SINCOS) */
ABI_config_t encoder_cfg_ABI = {
    10000,
    HW_HALL_ENC_GPIO1, HW_HALL_ENC_PIN1,
    HW_HALL_ENC_GPIO2, HW_HALL_ENC_PIN2,
    HW_HALL_ENC_GPIO3, HW_HALL_ENC_PIN3,
    HW_ENC_TIM,
    HW_ENC_TIM_AF,
    HW_ENC_EXTI_PORTSRC,
    HW_ENC_EXTI_PINSRC,
    HW_ENC_EXTI_LINE,
    {0, 0, 0, 0},
};
ENCSINCOS_config_t encoder_cfg_sincos = {0};
AS504x_config_t encoder_cfg_as504x = {0};
AD2S1205_config_t encoder_cfg_ad2s1205 = {0};
MT6816_config_t encoder_cfg_mt6816 = {0};
MT6835_config_t encoder_cfg_mt6835 = {0};
TLE5012_config_t encoder_cfg_tle5012 = {0};
TS5700N8501_config_t encoder_cfg_TS5700N8501 = {0};
AS5x47U_config_t encoder_cfg_as5x47u = {0};
BISSC_config_t encoder_cfg_bissc = {0};
ma782_config_t encoder_cfg_ma782 = {0};
AMT22_config_t encoder_cfg_amt22 = {0};

/* ChibiOS RT stubs */
thread_t *chThdCreateStatic(void *wsp, size_t size, tprio_t prio, tfunc_t pf, void *arg) {
    (void)wsp; (void)size; (void)prio; (void)pf; (void)arg;
    return &fake_thread;
}
void chThdSleep(systime_t time) { (void)time; }
void chThdSleepUntil(systime_t time) { (void)time; }
void chEvtSignal(thread_t *tp, eventmask_t mask) { (void)tp; (void)mask; }
void chEvtSignalI(thread_t *tp, eventmask_t mask) { (void)tp; (void)mask; }
eventmask_t chEvtWaitAny(eventmask_t mask) { (void)mask; return 0; }
/* chRegSetThreadName is static inline in chregistry.h */
void chMtxObjectInit(mutex_t *mp) { (void)mp; }
void chMtxLock(mutex_t *mp) { (void)mp; }
void chMtxUnlock(mutex_t *mp) { (void)mp; }
void chSchRescheduleS(void) {}
void chSchDoReschedule(void) {}
void _pal_lld_setgroupmode(ioportid_t port, ioportmask_t mask, iomode_t mode) {
    (void)port; (void)mask; (void)mode;
}
bool dmaStreamAllocate(const stm32_dma_stream_t *dmastp, uint32_t priority,
                       stm32_dmaisr_t func, void *param) {
    (void)dmastp; (void)priority; (void)func; (void)param;
    return false;
}
void dmaStreamRelease(const stm32_dma_stream_t *dmastp) { (void)dmastp; }
const stm32_dma_stream_t _stm32_dma_streams[16] = {0};
void nvicEnableVector(uint32_t n, uint32_t prio) { (void)n; (void)prio; }
void nvicDisableVector(uint32_t n) { (void)n; }

/* STM32 StdPeriph stubs */
void RCC_AHB1PeriphClockCmd(uint32_t p, FunctionalState s) { (void)p; (void)s; }
void RCC_APB1PeriphClockCmd(uint32_t p, FunctionalState s) { (void)p; (void)s; }
void RCC_APB2PeriphClockCmd(uint32_t p, FunctionalState s) { (void)p; (void)s; }
void TIM_DeInit(TIM_TypeDef *TIMx) { (void)TIMx; }
void TIM_TimeBaseInit(TIM_TypeDef *TIMx, TIM_TimeBaseInitTypeDef *s) {
    if (TIMx && s) {
        TIMx->ARR = s->TIM_Period;
        TIMx->PSC = s->TIM_Prescaler;
    }
}
void TIM_OC1Init(TIM_TypeDef *TIMx, TIM_OCInitTypeDef *s) { if (TIMx && s) TIMx->CCR1 = s->TIM_Pulse; }
void TIM_OC2Init(TIM_TypeDef *TIMx, TIM_OCInitTypeDef *s) { if (TIMx && s) TIMx->CCR2 = s->TIM_Pulse; }
void TIM_OC3Init(TIM_TypeDef *TIMx, TIM_OCInitTypeDef *s) { if (TIMx && s) TIMx->CCR3 = s->TIM_Pulse; }
void TIM_OC4Init(TIM_TypeDef *TIMx, TIM_OCInitTypeDef *s) { if (TIMx && s) TIMx->CCR4 = s->TIM_Pulse; }
void TIM_OC1PreloadConfig(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_OC2PreloadConfig(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_OC3PreloadConfig(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_OC4PreloadConfig(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_BDTRConfig(TIM_TypeDef *TIMx, TIM_BDTRInitTypeDef *s) { (void)TIMx; (void)s; }
void TIM_CCPreloadControl(TIM_TypeDef *TIMx, FunctionalState s) { (void)TIMx; (void)s; }
void TIM_ARRPreloadConfig(TIM_TypeDef *TIMx, FunctionalState s) { (void)TIMx; (void)s; }
void TIM_SelectOutputTrigger(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_SelectMasterSlaveMode(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_SelectSlaveMode(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_SelectInputTrigger(TIM_TypeDef *TIMx, uint16_t s) { (void)TIMx; (void)s; }
void TIM_Cmd(TIM_TypeDef *TIMx, FunctionalState s) { (void)TIMx; (void)s; }
void TIM_CtrlPWMOutputs(TIM_TypeDef *TIMx, FunctionalState s) { (void)TIMx; (void)s; }
void TIM_ITConfig(TIM_TypeDef *TIMx, uint16_t it, FunctionalState s) { (void)TIMx; (void)it; (void)s; }
void TIM_SelectOCxM(TIM_TypeDef *TIMx, uint16_t chn, uint16_t mode) { (void)TIMx; (void)chn; (void)mode; }
void TIM_CCxCmd(TIM_TypeDef *TIMx, uint16_t chn, uint16_t state) { (void)TIMx; (void)chn; (void)state; }
void TIM_CCxNCmd(TIM_TypeDef *TIMx, uint16_t chn, uint16_t state) { (void)TIMx; (void)chn; (void)state; }
void TIM_GenerateEvent(TIM_TypeDef *TIMx, uint16_t src) { (void)TIMx; (void)src; }
void TIM_SetAutoreload(TIM_TypeDef *TIMx, uint32_t arr) { if (TIMx) TIMx->ARR = arr; }
void TIM_EncoderInterfaceConfig(TIM_TypeDef *TIMx, uint16_t m, uint16_t p1, uint16_t p2) {
    (void)TIMx; (void)m; (void)p1; (void)p2;
}
FlagStatus TIM_GetFlagStatus(TIM_TypeDef *TIMx, uint16_t flag) { (void)TIMx; (void)flag; return RESET; }
void ADC_CommonInit(ADC_CommonInitTypeDef *s) { (void)s; }
void ADC_Init(ADC_TypeDef *ADCx, ADC_InitTypeDef *s) { (void)ADCx; (void)s; }
void ADC_TempSensorVrefintCmd(FunctionalState s) { (void)s; }
void ADC_MultiModeDMARequestAfterLastTransferCmd(FunctionalState s) { (void)s; }
void ADC_Cmd(ADC_TypeDef *ADCx, FunctionalState s) { (void)ADCx; (void)s; }
void ADC_DeInit(void) {}
void DMA_Init(DMA_Stream_TypeDef *d, DMA_InitTypeDef *s) { (void)d; (void)s; }
void DMA_Cmd(DMA_Stream_TypeDef *d, FunctionalState s) { (void)d; (void)s; }
void DMA_ITConfig(DMA_Stream_TypeDef *d, uint32_t it, FunctionalState s) { (void)d; (void)it; (void)s; }
void SYSCFG_EXTILineConfig(uint8_t p, uint8_t pin) { (void)p; (void)pin; }
void EXTI_Init(EXTI_InitTypeDef *s) { (void)s; }
void IWDG_WriteAccessCmd(uint16_t a) { (void)a; }
void IWDG_SetPrescaler(uint8_t p) { (void)p; }
void IWDG_SetReload(uint16_t r) { (void)r; }
void IWDG_ReloadCounter(void) {}
void IWDG_Enable(void) {}

/* HW / Board / App / Comm / BMS / Other Encoder stubs */
void hw_setup_adc_channels(void) {}
void hw_init_gpio(void) {}
bool hw_sample_shutdown_button(void) { return false; }
void drv8301_set_oc_mode(drv8301_oc_mode m) { (void)m; }
void drv8301_set_oc_adj(int a) { (void)a; }
void drv8323s_set_oc_mode(drv8301_oc_mode m) { (void)m; }
void drv8323s_set_oc_adj(int a) { (void)a; }
void drv8323s_set_current_amp_gain(int g) { (void)g; }
void drv8323s_write_reg(int reg, int val) { (void)reg; (void)val; }
int drv8301_read_faults(void) { return 0; }
unsigned long drv8323s_read_faults(void) { return 0; }
void drv8301_reset_faults(void) {}
void drv8323s_reset_faults(void) {}

void conf_general_read_mc_configuration(mc_configuration *conf, bool is_motor_2) {
    (void)is_motor_2;
    confgenerator_set_defaults_mcconf(conf);
    conf->motor_type = MOTOR_TYPE_FOC;
    conf->foc_offsets_cal_mode = 0; /* skip blocking DC cal loop in init */
    conf->foc_offsets_current[0] = 2048.0f;
    conf->foc_offsets_current[1] = 2048.0f;
    conf->foc_offsets_current[2] = 2048.0f;
    conf->lo_current_max = conf->l_current_max;
    conf->lo_current_min = conf->l_current_min;
    conf->lo_in_current_max = conf->l_in_current_max;
    conf->lo_in_current_min = conf->l_in_current_min;
}
bool conf_general_store_mc_configuration(mc_configuration *conf, bool is_motor_2) {
    (void)conf; (void)is_motor_2; return true;
}
void conf_general_read_app_configuration(app_configuration *conf) {
    memset(conf, 0, sizeof(*conf));
}
bool conf_general_store_app_configuration(app_configuration *conf) { (void)conf; return true; }
bool conf_general_store_backup_data(void) { return true; }

static app_configuration dummy_appconf;
const app_configuration *app_get_configuration(void) { return &dummy_appconf; }
void app_set_configuration(app_configuration *conf) { (void)conf; }
app_configuration *mempools_alloc_appconf(void) { return &dummy_appconf; }
void mempools_free_appconf(app_configuration *c) { (void)c; }

void bms_init(bms_config *c) { (void)c; }
void bms_update_limits(float *imin, float *imax, float *cmin, float *cmax) {
    (void)imin; (void)imax; (void)cmin; (void)cmax;
}
void commands_printf(const char *fmt, ...) { (void)fmt; }
void commands_send_samples(uint8_t *data, int len) { (void)data; (void)len; }
void commands_send_rotor_pos(float pos) { (void)pos; }
void commands_send_experiment_samples(float *s, int len) { (void)s; (void)len; }
void terminal_register_command_callback(const char *cmd, const char *help,
                                        const char *arg_names, void (*cbf)(int, const char **)) {
    (void)cmd; (void)help; (void)arg_names; (void)cbf;
}
void events_add(const char *name, float param) { (void)name; (void)param; }
void shutdown_reset_timer(void) {}
void comm_can_transmit_eid(uint32_t id, const uint8_t *data, uint8_t len) { (void)id; (void)data; (void)len; }
void comm_can_set_current_off_delay(uint8_t id, float c, float d) { (void)id; (void)c; (void)d; }
void comm_can_set_current(uint8_t id, float c) { (void)id; (void)c; }
void comm_can_set_current_brake(uint8_t id, float c) { (void)id; (void)c; }
void comm_can_set_rpm(uint8_t id, float r) { (void)id; (void)r; }
void comm_can_set_pos(uint8_t id, float p) { (void)id; (void)p; }
void comm_can_set_duty(uint8_t id, float d) { (void)id; (void)d; }

/* BLDC mcpwm stubs (unused in FOC mode) */
volatile float mcpwm_detect_currents[6];
volatile float mcpwm_detect_currents_diff[6];
volatile float mcpwm_detect_voltages[6];
volatile int mcpwm_vzero;
void mcpwm_init(volatile mc_configuration *c) { (void)c; }
void mcpwm_deinit(void) {}
bool mcpwm_init_done(void) { return false; }
void mcpwm_set_configuration(volatile mc_configuration *c) { (void)c; }
void mcpwm_set_duty(float d) { (void)d; }
void mcpwm_set_duty_noramp(float d) { (void)d; }
void mcpwm_set_pid_speed(float r) { (void)r; }
void mcpwm_set_pid_pos(float p) { (void)p; }
void mcpwm_set_current(float c) { (void)c; }
void mcpwm_set_brake_current(float c) { (void)c; }
void mcpwm_brake_now(void) {}
void mcpwm_release_motor(void) {}
void mcpwm_lock(void) {}
void mcpwm_unlock(void) {}
void mcpwm_lock_override_once(void) {}
int mcpwm_get_comm_step(void) { return 1; }
float mcpwm_get_duty_cycle_set(void) { return 0; }
float mcpwm_get_duty_cycle_now(void) { return 0; }
float mcpwm_get_switching_frequency_now(void) { return 25000.0f; }
float mcpwm_get_rpm(void) { return 0; }
mc_state mcpwm_get_state(void) { return MC_STATE_OFF; }
float mcpwm_get_kv(void) { return 0; }
float mcpwm_get_kv_filtered(void) { return 0; }
int mcpwm_get_tachometer_value(bool r) { (void)r; return 0; }
int mcpwm_get_tachometer_abs_value(bool r) { (void)r; return 0; }
float mcpwm_get_tot_current(void) { return 0; }
float mcpwm_get_tot_current_filtered(void) { return 0; }
float mcpwm_get_tot_current_directional(void) { return 0; }
float mcpwm_get_tot_current_directional_filtered(void) { return 0; }
float mcpwm_get_tot_current_in(void) { return 0; }
float mcpwm_get_tot_current_in_filtered(void) { return 0; }
void mcpwm_set_detect(void) {}
float mcpwm_get_detect_pos(void) { return 0; }
void mcpwm_reset_hall_detect_table(void) {}
int mcpwm_get_hall_detect_result(int8_t *t) { (void)t; return 0; }
int mcpwm_read_hall_phase(void) { return 0; }
float mcpwm_read_reset_avg_cycle_integrator(void) { return 0; }
void mcpwm_set_comm_mode(mc_comm_mode m) { (void)m; }
mc_comm_mode mcpwm_get_comm_mode(void) { return COMM_MODE_INTEGRATE; }
float mcpwm_get_last_adc_isr_duration(void) { return 0; }
float mcpwm_get_last_inj_adc_isr_duration(void) { return 0; }
void mcpwm_adc_inj_int_handler(void) {}

/* Non-benchmarked encoder driver stubs */
bool enc_as504x_init(AS504x_config_t *c) { (void)c; return true; }
void enc_as504x_deinit(AS504x_config_t *c) { (void)c; }
void enc_as504x_routine(AS504x_config_t *c) { (void)c; }
bool enc_mt6816_init(MT6816_config_t *c) { (void)c; return true; }
void enc_mt6816_deinit(MT6816_config_t *c) { (void)c; }
void enc_mt6816_routine(MT6816_config_t *c) { (void)c; }
bool enc_mt6835_init(MT6835_config_t *c) { (void)c; return true; }
void enc_mt6835_deinit(MT6835_config_t *c) { (void)c; }
void enc_mt6835_routine(MT6835_config_t *c) { (void)c; }
bool enc_tle5012_init_sw_ssc(TLE5012_config_t *c) { (void)c; return true; }
void enc_tle5012_deinit(TLE5012_config_t *c) { (void)c; }
void enc_tle5012_routine(TLE5012_config_t *c) { (void)c; }
bool enc_ad2s1205_init(AD2S1205_config_t *c) { (void)c; return true; }
void enc_ad2s1205_deinit(AD2S1205_config_t *c) { (void)c; }
void enc_ad2s1205_routine(AD2S1205_config_t *c) { (void)c; }
void enc_ad2s1205_reset_errors(AD2S1205_config_t *c) { (void)c; }
bool enc_ts5700n8501_init(TS5700N8501_config_t *c) { (void)c; return true; }
void enc_ts5700n8501_deinit(TS5700N8501_config_t *c) { (void)c; }
float enc_ts5700n8501_read_deg(TS5700N8501_config_t *c) { (void)c; return 0.0f; }
int16_t enc_ts5700n8501_get_abm(TS5700N8501_config_t *c) { (void)c; return 0; }
void enc_ts5700n8501_reset_multiturn(TS5700N8501_config_t *c) { (void)c; }
void enc_ts5700n8501_reset_errors(TS5700N8501_config_t *c) { (void)c; }
uint8_t *enc_ts5700n8501_get_raw_status(TS5700N8501_config_t *c) { (void)c; return NULL; }
bool enc_as5x47u_init(AS5x47U_config_t *c) { (void)c; return true; }
void enc_as5x47u_deinit(AS5x47U_config_t *c) { (void)c; }
void enc_as5x47u_routine(AS5x47U_config_t *c) { (void)c; }
bool enc_bissc_init(BISSC_config_t *c) { (void)c; return true; }
void enc_bissc_deinit(BISSC_config_t *c) { (void)c; }
void enc_bissc_routine(BISSC_config_t *c) { (void)c; }
bool enc_ma782_init(ma782_config_t *c) { (void)c; return true; }
void enc_ma782_deinit(ma782_config_t *c) { (void)c; }
void enc_ma782_routine(ma782_config_t *c) { (void)c; }
bool enc_amt22_init(AMT22_config_t *c) { (void)c; return true; }
void enc_amt22_deinit(AMT22_config_t *c) { (void)c; }
void enc_amt22_routine(AMT22_config_t *c) { (void)c; }
bool enc_pwm_init(bool abi) { (void)abi; return true; }
void enc_pwm_deinit(void) {}
float enc_pwm_read_deg(void) { return 0.0f; }
uint32_t enc_pwm_update_cnt(void) { return 0; }
void enc_pwm_set_inverted(bool inv) { (void)inv; }
void spi_bb_init(spi_bb_state *s) { (void)s; }
void buffer_append_int16(uint8_t *b, int16_t n, int32_t *i) { (void)b; (void)n; (*i)+=2; }
void buffer_append_int32(uint8_t *b, int32_t n, int32_t *i) { (void)b; (void)n; (*i)+=4; }
void buffer_append_float32(uint8_t *b, float n, float s, int32_t *i) { (void)b; (void)n; (void)s; (*i)+=4; }
void buffer_append_float32_auto(uint8_t *b, float n, int32_t *i) { (void)b; (void)n; (*i)+=4; }
uint16_t crc16(unsigned char *buf, unsigned int len) { (void)buf; (void)len; return 0; }
void DMA_DeInit(DMA_Stream_TypeDef *d) { (void)d; }
void *comm_can_get_status_msg_index(int i) { (void)i; return NULL; }
void *comm_can_get_status_msg_2_index(int i) { (void)i; return NULL; }
void *comm_can_get_status_msg_3_index(int i) { (void)i; return NULL; }
void *comm_can_get_status_msg_4_index(int i) { (void)i; return NULL; }
void commands_init_plot(char *x, char *y) { (void)x; (void)y; }
void commands_plot_add_graph(char *n) { (void)n; }
void commands_plot_set_graph(int g) { (void)g; }
void commands_send_plot_points(float x, float y) { (void)x; (void)y; }
uint8_t conf_general_calculate_deadtime(float d, float f) { (void)d; (void)f; return 0; }
void enc_ma782_print_status(ma782_config_t *c) { (void)c; }
float enc_tle5012_get_magnet_magnitude(TLE5012_config_t *c) { (void)c; return 0.0f; }
float enc_tle5012_get_temperature(TLE5012_config_t *c) { (void)c; return 0.0f; }
bool mcpwm_is_dccal_done(void) { return true; }
void mcpwm_stop_pwm(void) {}
void terminal_add_fault_data(fault_data *d) { (void)d; }

