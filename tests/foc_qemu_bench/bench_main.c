/*
 * Comprehensive QEMU Cortex-M4F FOC Interrupt Benchmark & Numerical Verification Suite.
 *
 * Drives the real production `mcpwm_foc_adc_int_handler(NULL, 0)` across 17 realistic
 * and worst-case motor configurations (both single-motor VESC Pronto and dual-motor
 * VESC Duet XS60 builds), printing per-configuration numerical fingerprints so every
 * optimization is verified for correctness while prof_plugin.dylib collects exact
 * instruction counts, Cortex-M4F TRM cycle counts, STM32F405 ART Flash cache timings,
 * and per-function / per-category breakdowns.
 */
#include "ch.h"
#include "hal.h"
#include "stm32f4xx_conf.h"
#include "hw.h"
#include "conf_general.h"
#include "confgenerator.h"
#include "mc_interface.h"
#include "mcpwm_foc.h"
#include "foc_math.h"
#include "foc_raw.h"
#include "utils_math.h"
#include "ledpwm.h"
#include "encoder/encoder.h"
#include "encoder/encoder_cfg.h"
#include <stdio.h>
#include "hfi_foc.h"
#include <stdint.h>
#include <stdbool.h>
#include <string.h>
#include <math.h>

extern void bench_stubs_init(void);

/* Profiling markers intercepted by prof_plugin.dylib */
__attribute__((noinline, used))
void bench_mark_start(uint32_t cfg_id) {
    __asm__ volatile("" : : "r"(cfg_id) : "memory");
}

__attribute__((noinline, used))
void bench_mark_end(uint32_t cfg_id) {
    __asm__ volatile("" : : "r"(cfg_id) : "memory");
}

#define WARMUP_ITERS 32
#define BENCH_ITERS  64

static const float audio_sine_tbl[32] = {
    0.000000f, 0.195090f, 0.382683f, 0.555570f, 0.707107f, 0.831470f, 0.923880f, 0.980785f,
    1.000000f, 0.980785f, 0.923880f, 0.831470f, 0.707107f, 0.555570f, 0.382683f, 0.195090f,
    0.000000f,-0.195090f,-0.382683f,-0.555570f,-0.707107f,-0.831470f,-0.923880f,-0.980785f,
   -1.000000f,-0.980785f,-0.923880f,-0.831470f,-0.707107f,-0.555570f,-0.382683f,-0.195090f
};

/* Valid 6-step hall sequence (H1=bit0, H2=bit1, H3=bit2) */
static const uint8_t hall_seq[6] = { 1, 3, 2, 6, 4, 5 };

static void set_hall_gpio(uint8_t state) {
    /* Hall sensor inputs of motor 1, and of motor 2 on dual motor hardware */
    uint32_t idr = 0;
#ifdef HW_HALL_ENC_PIN1
    if (state & 1) idr |= (1U << HW_HALL_ENC_PIN1);
    if (state & 2) idr |= (1U << HW_HALL_ENC_PIN2);
    if (state & 4) idr |= (1U << HW_HALL_ENC_PIN3);
    HW_HALL_ENC_GPIO1->IDR = idr;
#endif
#ifdef HW_HALL_ENC_GPIO4
    uint32_t idr2 = 0;
    if (state & 1) idr2 |= (1U << HW_HALL_ENC_PIN4);
    if (state & 2) idr2 |= (1U << HW_HALL_ENC_PIN5);
    if (state & 4) idr2 |= (1U << HW_HALL_ENC_PIN6);
    HW_HALL_ENC_GPIO4->IDR = idr2;
#endif
}

static hfi_sat_t *g_sat[2];
static int g_sats;
static bool g_lc;
void __wrap_hfi_sat_init(hfi_sat_t *s, const hfi_settings_t *c, hfi_cal_t cal) {
    if (g_sats < 2) g_sat[g_sats++] = s;
    hfi_sat_seed(s, c, cal, 0.5f, 100.0f);
}

/* Synthesize realistic 3-phase ADC currents, phase voltages, Vbus, and encoder signals */
static void feed_stimulus(int iter, float elec_speed_rad_s, float dt,
                          float i_mag_a, float v_bus_v, bool high_duty_ccr,
                          bool v7_cycle, bool sincos_active) {
    float theta = -3.0f + (float)iter * (elec_speed_rad_s * dt);
    while (theta >= (float)M_PI) theta -= 2.0f * (float)M_PI;
    while (theta < -(float)M_PI) theta += 2.0f * (float)M_PI;

    float s = sinf(theta);
    float c = cosf(theta);

    /* Balanced 3-phase currents around 2048 midpoint */
    float ia = i_mag_a * (-s);
    float ib = i_mag_a * (0.5f * s + 0.8660254f * c);
    float ic = -(ia + ib);

    if (g_lc && g_sats) {
        const hfi_sat_t *h = g_sat[0];
        float k = h->level * (v7_cycle ? -1.0f : 1.0f);
        float al = -i_mag_a * sinf(h->angle) + k * h->wave.x, be = i_mag_a * cosf(h->angle) + k * h->wave.y;
        ia = al; ib = -.5f * al + .8660254f * be; ic = -(ia + ib);
    }

    /* Scale amps -> ADC counts (FAC_CURRENT is in A/count) */
    float inv_fac = 1.0f / (float)FAC_CURRENT1;
    int c1 = 2048 + (int)(ia * inv_fac);
    int c2 = 2048 + (int)(ib * inv_fac);
    int c3 = 2048 + (int)(ic * inv_fac);
    if (c1 < 10) c1 = 10;
    if (c1 > 4085) c1 = 4085;
    if (c2 < 10) c2 = 10;
    if (c2 > 4085) c2 = 4085;
    if (c3 < 10) c3 = 10;
    if (c3 > 4085) c3 = 4085;

    ADC_Value[ADC_IND_CURR1] = (uint16_t)c1;
    ADC_Value[ADC_IND_CURR2] = (uint16_t)c2;
#ifdef HW_HAS_3_SHUNTS
    ADC_Value[ADC_IND_CURR3] = (uint16_t)c3;
#endif
#ifdef HW_HAS_DUAL_MOTORS
    ADC_Value[ADC_IND_CURR4] = (uint16_t)c1;
    ADC_Value[ADC_IND_CURR5] = (uint16_t)c2;
    ADC_Value[ADC_IND_CURR6] = (uint16_t)c3;
#endif

#ifdef HW_HAS_DUAL_MOTORS
    for (int n = 0; g_lc && n < g_sats; n++) {
        const hfi_sat_t *h = g_sat[n];
        float k = h->level;
        float al = -i_mag_a * sinf(h->angle) + k * h->wave.x, be = i_mag_a * cosf(h->angle) + k * h->wave.y;
        float p[3] = {al, -.5f * al + .8660254f * be, -.5f * al - .8660254f * be};
        for (int j = 0; j < 3; j++) ADC_Value[n ? (j == 0 ? ADC_IND_CURR4 : j == 1 ? ADC_IND_CURR5 : ADC_IND_CURR6) :
                (j == 0 ? ADC_IND_CURR1 : j == 1 ? ADC_IND_CURR2 : ADC_IND_CURR3)] = (uint16_t)(2048 + (int)(-p[j] * inv_fac));
    }
#endif

    /* Bus voltage ADC value */
    float vin_scale = ((float)V_REG / 4095.0f) * (((float)VIN_R1 + (float)VIN_R2) / (float)VIN_R2);
    uint16_t vin_adc = (uint16_t)(v_bus_v / vin_scale);
    ADC_Value[ADC_IND_VIN_SENS] = vin_adc;

    /* 3-phase voltage sense (BEMF + modulation around Vbus/2) */
    float v_amp = g_lc ? 0.f : v_bus_v * 0.35f;
    float va = v_bus_v * 0.5f + v_amp * c;
    float vb = v_bus_v * 0.5f + v_amp * (-0.5f * c + 0.8660254f * s);
    float vc = v_bus_v * 0.5f + v_amp * (-0.5f * c - 0.8660254f * s);
    float vph_scale = ((float)V_REG / 4096.0f) * (((float)VIN_R1 + (float)VIN_R2) / (float)VIN_R2);
    ADC_Value[ADC_IND_SENS1] = (uint16_t)(va / vph_scale);
    ADC_Value[ADC_IND_SENS2] = (uint16_t)(vb / vph_scale);
    ADC_Value[ADC_IND_SENS3] = (uint16_t)(vc / vph_scale);
#ifdef HW_HAS_DUAL_MOTORS
    ADC_Value[ADC_IND_SENS4] = (uint16_t)(va / vph_scale);
    ADC_Value[ADC_IND_SENS5] = (uint16_t)(vb / vph_scale);
    ADC_Value[ADC_IND_SENS6] = (uint16_t)(vc / vph_scale);
#endif

    /* Sin/Cos encoder ADC inputs on EXT / EXT2 (1.65V +/- 1.0V) */
    if (sincos_active) {
        float v_sin = 1.65f + 1.0f * s;
        float v_cos = 1.65f + 1.0f * c;
        ADC_Value[ADC_IND_EXT]  = (uint16_t)(v_sin * 4096.0f / (float)V_REG);
        ADC_Value[ADC_IND_EXT2] = (uint16_t)(v_cos * 4096.0f / (float)V_REG);
    }

    /* ABI encoder hardware timer count (~6300 ERPM with ratio=7 at 30kHz) */
    HW_ENC_TIM->CNT = (uint32_t)((iter * 5) % 10000);

    /* Hall sensors transitioning every 20 iterations (~15000 ERPM at 30kHz -> triggers transitions + interp + blend) */
    set_hall_gpio(hall_seq[(iter / 20) % 6]);

    /* TIM5 monotonic microsecond-ish clock (14 MHz -> ~467 ticks per 33.3us ISR) */
    TIM5->CNT += 467U;

    /* TIM1 direction bit: DIR=1 -> V0 (or M1 on dual); DIR=0 -> V7 (or M2 on dual) */
    if (v7_cycle) {
        TIM1->CR1 &= ~TIM_CR1_DIR;
    } else {
        TIM1->CR1 |= TIM_CR1_DIR;
    }

    /* Optionally force one CCR near ARR to exercise longest-zero shunt reconstruction */
    if (high_duty_ccr && (iter & 1)) {
        uint32_t arr = TIM1->ARR ? TIM1->ARR : 5600U;
        if (v7_cycle) {
            TIM1->CCR1 = 200U;
            TIM1->CCR2 = arr / 2;
            TIM1->CCR3 = arr / 2;
        } else {
            TIM1->CCR1 = arr - 200U;
            TIM1->CCR2 = arr / 2;
            TIM1->CCR3 = arr / 2;
        }
    }
}

static void init_base_conf(mc_configuration *c) {
    confgenerator_set_defaults_mcconf(c);
    c->motor_type = MOTOR_TYPE_FOC;
    c->foc_offsets_cal_mode = 0;
    c->foc_f_zv = 30000.0f;
    c->foc_motor_r = 0.025f;
    c->foc_motor_l = 0.000030f;
    c->foc_motor_ld_lq_diff = 0.0f;
    c->foc_motor_flux_linkage = 0.0050f;
    c->foc_observer_gain = 2.0e6f;
    c->foc_current_kp = 0.03f;
    c->foc_current_ki = 50.0f;
    c->foc_offsets_current[0] = 2048.0f;
    c->foc_offsets_current[1] = 2048.0f;
    c->foc_offsets_current[2] = 2048.0f;
    c->l_current_max = 80.0f;
    c->l_current_min = -80.0f;
    c->l_in_current_max = 60.0f;
    c->l_in_current_min = -40.0f;
    c->l_abs_current_max = 150.0f;
    c->l_max_vin = 60.0f;
    c->l_min_vin = 8.0f;
    c->lo_current_max = 80.0f;
    c->lo_current_min = -80.0f;
    c->lo_in_current_max = 60.0f;
    c->lo_in_current_min = -40.0f;
    c->foc_control_sample_mode = FOC_CONTROL_SAMPLE_MODE_V0;
    c->foc_current_sample_mode = FOC_CURRENT_SAMPLE_MODE_LONGEST_ZERO;
    c->foc_sensor_mode = FOC_SENSOR_MODE_SENSORLESS;
    c->foc_observer_type = FOC_OBSERVER_MXLEMMING_LAMBDA_COMP;
    c->foc_sat_comp_mode = 0;
    c->foc_sat_lq0 = 0.0f;
    c->foc_sat_ld0 = 0.0f;
    c->foc_sat_lq_floor = 0.0f;
    c->foc_sat_iq = 0.0f;
    c->foc_sat_iqx = 0.0f;
    c->foc_sat_ix = 0.0f;
    c->foc_sat_ixx = 0.0f;
    c->foc_sat_id = 0.0f;
    c->foc_sat_idd = 0.0f;
    c->foc_temp_comp = false;
    c->foc_cc_decoupling = FOC_CC_DECOUPLING_DISABLED;
    c->foc_mtpa_mode = MTPA_MODE_OFF;
    c->foc_fw_current_max = 0.0f;
    c->foc_phase_filter_enable = true;
    c->foc_phase_filter_disable_fault = true;
    c->foc_phase_filter_max_erpm = 20000.0f;
    c->m_sensor_port_mode = SENSOR_PORT_MODE_HALL;
    c->p_pid_ang_div = 1.0f;
    c->foc_hall_table[0] = 255;
    c->foc_hall_table[1] = 10;
    c->foc_hall_table[2] = 77;
    c->foc_hall_table[3] = 43;
    c->foc_hall_table[4] = 143;
    c->foc_hall_table[5] = 177;
    c->foc_hall_table[6] = 110;
    c->foc_hall_table[7] = 255;
    c->foc_sl_erpm_start = 500.0f;
    c->foc_sl_erpm = 5000.0f;
    c->foc_hall_interp_erpm = 200.0f;
    c->m_hall_extra_samples = 1;
    c->m_encoder_counts = 10000;
    c->m_encoder_sin_offset = 1.65f;
    c->m_encoder_sin_amp = 1.0f;
    c->m_encoder_cos_offset = 1.65f;
    c->m_encoder_cos_amp = 1.0f;
    c->m_encoder_sincos_filter_constant = 0.5f;
    c->m_encoder_sincos_phase_correction = 3.0f;
    c->foc_encoder_ratio = 7.0f;
    c->foc_encoder_offset = 45.0f;
    c->foc_encoder_inverted = false;
}

typedef struct {
    int id;
    const char *name;
    bool alt_v7;
    bool v7_only;
    bool high_duty_ccr;
    bool sincos_active;
    float elec_speed;
    float i_mag;
    float v_bus;
} bench_cfg_meta_t;

static void run_bench_case(const bench_cfg_meta_t *m, float dt) {
    /* Warmup so filters, observer, PLL, and speed estimates reach steady state */
    for (int i = 0; i < WARMUP_ITERS; i++) {
        bool v7 = m->v7_only ? true : (m->alt_v7 ? ((i & 1) != 0) : false);
        feed_stimulus(i, m->elec_speed, dt, m->i_mag, m->v_bus, m->high_duty_ccr, v7, m->sincos_active);
        mcpwm_foc_adc_int_handler(NULL, 0);
    }

    uint32_t ccr_hash = 0;
    double sum_id = 0.0, sum_iq = 0.0, sum_vd = 0.0, sum_vq = 0.0, sum_phase = 0.0, sum_duty = 0.0;

    for (int i = 0; i < BENCH_ITERS; i++) {
        int step = WARMUP_ITERS + i;
        bool v7 = m->v7_only ? true : (m->alt_v7 ? ((step & 1) != 0) : false);
        feed_stimulus(step, m->elec_speed, dt, m->i_mag, m->v_bus, m->high_duty_ccr, v7, m->sincos_active);

        bench_mark_start((uint32_t)m->id);
        mcpwm_foc_adc_int_handler(NULL, 0);
        bench_mark_end((uint32_t)m->id);

        ccr_hash ^= ((TIM1->CCR1 * 2654435761U) ^ (TIM1->CCR2 * 40503U) ^ TIM1->CCR3);
        sum_id    += (double)mcpwm_foc_get_id();
        sum_iq    += (double)mcpwm_foc_get_iq();
        sum_vd    += (double)mcpwm_foc_get_vd();
        sum_vq    += (double)mcpwm_foc_get_vq();
        sum_phase += (double)mcpwm_foc_get_phase();
        sum_duty  += (double)mcpwm_foc_get_duty_cycle_now();
    }

    float x1 = 0, x2 = 0;
    mcpwm_foc_get_observer_state(&x1, &x2);
    printf("VERIFY id=%02d name=%-24s ccr=%08lx id=%.4f iq=%.4f vd=%.4f vq=%.4f ph=%.4f du=%.4f x1=%.5f x2=%.5f rpm=%.2f tacho=%d\n",
           m->id, m->name, (unsigned long)ccr_hash,
           sum_id / BENCH_ITERS, sum_iq / BENCH_ITERS,
           sum_vd / BENCH_ITERS, sum_vq / BENCH_ITERS,
           sum_phase / BENCH_ITERS, sum_duty / BENCH_ITERS,
           (double)x1, (double)x2, (double)mcpwm_foc_get_rpm_fast(),
           mcpwm_foc_get_tachometer_value(false));
}

/*
 * The FOC timer thread sets these every millisecond, and the bench runs no threads. Without them
 * temperature compensation runs the current controller with Ki = 0 and the observer with R = 0.
 */
static void set_temp_comp(const mc_configuration *c) {
    motor_all_state_t *m = mcpwm_foc_raw_thread_motor();
    m->m_res_temp_comp = c->foc_motor_r;
    m->m_current_ki_temp_comp = c->foc_current_ki;
}

static void apply_conf_and_reset(mc_configuration *c) {
    /* Re-initialize fresh motor/observer/PLL/filter state for every config */
    feed_stimulus(0, 500.0f, 1.0f / 30000.0f, 0.0f, 48.0f, false, false, false);
    mc_interface_init(false);
    mc_interface_select_motor_thread(1);
    mc_interface_set_configuration(c);
    set_temp_comp(c);
#ifdef HW_HAS_DUAL_MOTORS
    mc_interface_select_motor_thread(2);
    mc_interface_set_configuration(c);
    set_temp_comp(c);
    mc_interface_select_motor_thread(1);
#endif
    /* Ensure TIM1/TIM8 ARR is realistic (168MHz / 30kHz = 5600) */
    TIM1->ARR = 5600U;
    TIM8->ARR = 5600U;
    TIM1->CCR1 = 2800U; TIM1->CCR2 = 2800U; TIM1->CCR3 = 2800U;
    TIM8->CCR1 = 2800U; TIM8->CCR2 = 2800U; TIM8->CCR3 = 2800U;
    g_backup.enc_corr_en = 0;
    mcpwm_foc_stop_audio(true);
    mcpwm_foc_set_fw_override(0.0f);
    mc_interface_set_pwm_callback(NULL);
}

/* What the sampled data package calls in the PWM callback */
static void sample_cb(void) {
    static float s[9];
    mc_interface_get_phase_currents(&s[0], false);
    mc_interface_get_phase_voltages(&s[3]);
    s[6] = mc_interface_get_tot_current();
    s[7] = mcpwm_foc_get_phase();
    s[8] = mc_interface_get_state();
}

static void set_current_all(float curr) {
    mc_interface_select_motor_thread(1);
    mcpwm_foc_set_current(curr);
#ifdef HW_HAS_DUAL_MOTORS
    mc_interface_select_motor_thread(2);
    mcpwm_foc_set_current(curr);
    mc_interface_select_motor_thread(1);
#endif
}

int main(void) {
    bench_stubs_init();
    /* The constant table is in CCM, which has no initialized data, see foc_memory_init in main.c */
    foc_consts_init();
    ledpwm_init();
    /* LED state with a running motor and no fault, see led_thread in main.c */
    ledpwm_set_intensity(LED_GREEN, 1.0f);
    ledpwm_set_intensity(LED_RED, 0.0f);

    /* Prime ADC with sane bus voltage before mc_interface_init */
    feed_stimulus(0, 500.0f, 1.0f / 30000.0f, 20.0f, 48.0f, false, false, false);
    mc_interface_init(false);

    mc_configuration conf;
    const float dt = 1.0f / 30000.0f;

    /* 0: Default Sensorless (Mxlemming Lambda Comp, Current Mode, Longest-Zero, Phase Filters ON) */
    init_base_conf(&conf);
    apply_conf_and_reset(&conf);
    set_current_all(30.0f);
    {
        bench_cfg_meta_t m = {0, "default_sl_mxlem_lc", false, false, true, false, 600.0f, 28.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 1: Sensorless Ortega Lambda Comp + Saliency + SatComp + TempComp + Cross+BEMF Decoupling */
    init_base_conf(&conf);
    conf.foc_observer_type = FOC_OBSERVER_ORTEGA_LAMBDA_COMP;
    conf.foc_motor_ld_lq_diff = 0.000010f;
    conf.foc_sat_comp_mode = SAT_COMP_OBSERVER | SAT_COMP_MTPA | SAT_COMP_DECOUPLING | SAT_COMP_CC_KP;
    conf.foc_sat_lq_floor = 0.1f;
    conf.foc_sat_iq = 150.0f;
    conf.foc_sat_iqx = -400.0f;
    conf.foc_sat_ix = 200.0f;
    conf.foc_sat_ixx = 300.0f;
    conf.foc_sat_id = 250.0f;
    conf.foc_sat_idd = 500.0f;
    conf.foc_temp_comp = true;
    conf.foc_cc_decoupling = FOC_CC_DECOUPLING_CROSS_BEMF;
    apply_conf_and_reset(&conf);
    set_current_all(40.0f);
    {
        bench_cfg_meta_t m = {1, "sl_ortega_lc_decouple", false, false, true, false, 800.0f, 38.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 2: Sensorless saturated flux observer */
    init_base_conf(&conf);
    conf.foc_observer_type = FOC_OBSERVER_SATURATED_FLUX;
    conf.foc_cc_decoupling = FOC_CC_DECOUPLING_CROSS_BEMF;
    apply_conf_and_reset(&conf);
    set_current_all(35.0f);
    {
        bench_cfg_meta_t m = {2, "sl_sat_flux", false, false, true, false, 700.0f, 33.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 3: Heavy Sensorless: MTPA (IQ_MEASURED) + Active Field Weakening + Ortega LC + Saliency + SatComp + Decoupling + ang_div */
    init_base_conf(&conf);
    conf.foc_observer_type = FOC_OBSERVER_ORTEGA_LAMBDA_COMP;
    conf.foc_motor_ld_lq_diff = 0.000012f;
    conf.foc_sat_comp_mode = SAT_COMP_OBSERVER | SAT_COMP_MTPA | SAT_COMP_DECOUPLING | SAT_COMP_CC_KP;
    conf.foc_sat_lq_floor = 0.1f;
    conf.foc_sat_iq = 150.0f;
    conf.foc_sat_iqx = -400.0f;
    conf.foc_sat_ix = 200.0f;
    conf.foc_sat_ixx = 300.0f;
    conf.foc_sat_id = 250.0f;
    conf.foc_sat_idd = 500.0f;
    conf.foc_temp_comp = true;
    conf.foc_cc_decoupling = FOC_CC_DECOUPLING_CROSS_BEMF;
    conf.foc_mtpa_mode = MTPA_MODE_IQ_MEASURED;
    conf.foc_fw_current_max = 25.0f;
    conf.foc_fw_duty_start = 0.02f; /* low threshold so FW is actively running */
    conf.foc_fw_ramp_time = 0.1f;
    conf.foc_fw_backoff = 2.0f;
    conf.foc_current_sample_mode = FOC_CURRENT_SAMPLE_MODE_HIGH_CURRENT;
    conf.p_pid_ang_div = 7.0f;
    apply_conf_and_reset(&conf);
    set_current_all(50.0f);
    {
        bench_cfg_meta_t m = {3, "sl_mtpa_fw_heavy", false, false, false, false, 1500.0f, 45.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 4: Duty Cycle PI Downramp Controller */
    init_base_conf(&conf);
    apply_conf_and_reset(&conf);
    mcpwm_foc_set_duty_noramp(0.6f);
    for (int i = 0; i < 40; i++) {
        feed_stimulus(i, 900.0f, dt, 30.0f, 48.0f, false, false, false);
        mcpwm_foc_adc_int_handler(NULL, 0);
    }
    mcpwm_foc_set_duty_noramp(0.01f); /* triggers downramp PI controller */
    {
        bench_cfg_meta_t m = {4, "duty_pi_downramp", false, false, true, false, 900.0f, 30.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 5: Braking Current Mode */
    init_base_conf(&conf);
    apply_conf_and_reset(&conf);
    mcpwm_foc_set_brake_current(30.0f);
    {
        bench_cfg_meta_t m = {5, "brake_current_mode", false, false, true, false, 500.0f, 25.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 6: Sensored Hall with Interpolation + Transition Blending */
    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_HALL;
    conf.m_sensor_port_mode = SENSOR_PORT_MODE_HALL;
    conf.m_hall_extra_samples = 2;
    conf.foc_sl_erpm_start = 1000.0f;
    conf.foc_sl_erpm = 25000.0f; /* stay inside hall+blending transition region */
    conf.foc_hall_interp_erpm = 500.0f;
    apply_conf_and_reset(&conf);
    set_current_all(25.0f);
    {
        bench_cfg_meta_t m = {6, "hall_interp_blend", false, false, true, false, 260.0f, 22.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 7: Sensored ABI Encoder + Error Correction Table */
    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_ENCODER;
    conf.m_sensor_port_mode = SENSOR_PORT_MODE_ABI;
    conf.foc_sl_erpm = 50000.0f;
    apply_conf_and_reset(&conf);
    encoder_cfg_ABI.state.index_found = true;
    g_backup.enc_corr_en = 1;
    for (int i = 0; i < 360; i++) g_backup.enc_corr[i] = (int8_t)((i % 7) - 3);
    set_current_all(30.0f);
    {
        bench_cfg_meta_t m = {7, "enc_abi_running", false, false, true, false, 300.0f, 28.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 8: Sensored Sin/Cos Encoder */
    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_ENCODER;
    conf.m_sensor_port_mode = SENSOR_PORT_MODE_SINCOS;
    conf.foc_sl_erpm = 50000.0f;
    apply_conf_and_reset(&conf);
    set_current_all(30.0f);
    {
        bench_cfg_meta_t m = {8, "enc_sincos_running", false, false, true, true, 300.0f, 28.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 9: HFI V4 (V0-only with double foc_svm + foc_hfi_adjust_angle + V7 sample next) */
    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_HFI_V4;
    conf.foc_motor_ld_lq_diff = 0.000010f;
    conf.foc_hfi_start_samples = 0; /* already resolved ambiguity -> run HFI V4 tracking */
    conf.foc_sl_erpm_hfi = 50000.0f;
    conf.foc_hfi_obs_ovr_sec = 0.0f;
    apply_conf_and_reset(&conf);
    set_current_all(20.0f);
    {
        bench_cfg_meta_t m = {9, "hfi_v4_running", true, false, false, false, 100.0f, 18.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_LC_HFI;
    conf.foc_observer_type = FOC_OBSERVER_SATURATED_FLUX;
    conf.foc_motor_ld_lq_diff = 0.000010f;
    conf.foc_lc_hfi_current = 80.0f; conf.foc_lc_hfi_load = 80.0f; conf.foc_lc_hfi_bias = 0.0f;
    conf.foc_lc_hfi_cross[0] = 5.0f;
    conf.l_abs_current_max = 200.0f;
    g_lc = true;
    apply_conf_and_reset(&conf);
    set_current_all(20.0f);
    {
        bench_cfg_meta_t m = {40, "lc_hfi_running", true, false, false, false, 100.0f, 20.0f, 48.0f};
        for (int i = 0; i < 4000; i++) { feed_stimulus(i, 100.f, dt, 20.f, 48.f, false, i & 1, false); mcpwm_foc_adc_int_handler(NULL, 0); }
        run_bench_case(&m, dt);
        printf("LC status %d boost %.3f trust? speed %.1f miss %d\n", g_sats ? g_sat[0]->status : -1, (double)g_sat[0]->boost, (double)g_sat[0]->speed, g_sat[0]->miss);
    }
    g_lc = false;

    /* 10: HFI V2 (V0-only with double foc_svm + rotation matrix + foc_hfi_adjust_angle) */
    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_HFI_V2;
    conf.foc_motor_ld_lq_diff = 0.000010f;
    conf.foc_hfi_start_samples = 0;
    conf.foc_sl_erpm_hfi = 50000.0f;
    conf.foc_hfi_obs_ovr_sec = 0.0f;
    apply_conf_and_reset(&conf);
    set_current_all(20.0f);
    {
        bench_cfg_meta_t m = {10, "hfi_v2_running", true, false, false, false, 100.0f, 18.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 11: HFI Classic 6-vector */
    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_HFI;
    conf.foc_motor_ld_lq_diff = 0.000010f;
    conf.foc_hfi_start_samples = 0;
    conf.foc_sl_erpm_hfi = 50000.0f;
    conf.foc_hfi_obs_ovr_sec = 0.0f;
    apply_conf_and_reset(&conf);
    set_current_all(20.0f);
    {
        bench_cfg_meta_t m = {11, "hfi_classic_running", false, false, false, false, 100.0f, 18.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 12: V0_V7_INTERPOL (V7 interpolation fast path on single-motor; M2 + interp on dual) */
    init_base_conf(&conf);
    conf.foc_control_sample_mode = FOC_CONTROL_SAMPLE_MODE_V0_V7_INTERPOL;
    apply_conf_and_reset(&conf);
    set_current_all(30.0f);
    for (int i = 0; i < 8; i++) {
        feed_stimulus(i, 800.0f, dt, 28.0f, 48.0f, false, false, false);
        mcpwm_foc_adc_int_handler(NULL, 0);
    }
    {
        bench_cfg_meta_t m = {12, "v0_v7_interpol_v7", false, true, false, false, 800.0f, 28.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 13: Undriven / Motor OFF (BEMF tracking) */
    init_base_conf(&conf);
    apply_conf_and_reset(&conf);
    mcpwm_foc_stop_pwm(false);
    {
        bench_cfg_meta_t m = {13, "motor_off_bemf", false, false, false, false, 600.0f, 0.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 14: 4-Channel Audio Table Modulation Active */
    init_base_conf(&conf);
    apply_conf_and_reset(&conf);
    set_current_all(15.0f);
    for (int ch = 0; ch < 4; ch++) {
        mcpwm_foc_set_audio_sample_table(ch, audio_sine_tbl, 32);
        mcpwm_foc_play_tone(ch, 440.0f * (float)(ch + 1), 1.5f);
    }
    {
        bench_cfg_meta_t m = {14, "audio_table_4ch", false, false, false, false, 400.0f, 15.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 15: Sampled data package taking samples in the PWM callback */
    init_base_conf(&conf);
    apply_conf_and_reset(&conf);
    set_current_all(30.0f);
    mc_interface_set_pwm_callback(sample_cb);
    {
        bench_cfg_meta_t m = {15, "debug_sampling_on", false, false, true, false, 600.0f, 28.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /* 16: Absolute Worst-Case Kitchen Sink (Sin/Cos + Ortega LC + Saliency + SatComp + Decoupling + MTPA + FW + PhaseFilters + 4ch Audio + ang_div + enc_corr + voltage saturation) */
    init_base_conf(&conf);
    conf.foc_sensor_mode = FOC_SENSOR_MODE_ENCODER;
    conf.m_sensor_port_mode = SENSOR_PORT_MODE_SINCOS;
    conf.foc_sl_erpm = 50000.0f;
    conf.foc_observer_type = FOC_OBSERVER_ORTEGA_LAMBDA_COMP;
    conf.foc_motor_ld_lq_diff = 0.000012f;
    conf.foc_sat_comp_mode = SAT_COMP_OBSERVER | SAT_COMP_MTPA | SAT_COMP_DECOUPLING | SAT_COMP_CC_KP;
    conf.foc_sat_lq_floor = 0.1f;
    conf.foc_sat_iq = 150.0f;
    conf.foc_sat_iqx = -400.0f;
    conf.foc_sat_ix = 200.0f;
    conf.foc_sat_ixx = 300.0f;
    conf.foc_sat_id = 250.0f;
    conf.foc_sat_idd = 500.0f;
    conf.foc_temp_comp = true;
    conf.foc_cc_decoupling = FOC_CC_DECOUPLING_CROSS_BEMF;
    conf.foc_mtpa_mode = MTPA_MODE_IQ_MEASURED;
    conf.foc_fw_current_max = 25.0f;
    conf.foc_fw_duty_start = 0.02f;
    conf.foc_fw_ramp_time = 0.1f;
    conf.foc_fw_backoff = 2.0f;
    conf.foc_current_sample_mode = FOC_CURRENT_SAMPLE_MODE_LONGEST_ZERO;
    conf.p_pid_ang_div = 7.0f;
    apply_conf_and_reset(&conf);
    g_backup.enc_corr_en = 1;
    for (int i = 0; i < 360; i++) g_backup.enc_corr[i] = (int8_t)((i % 7) - 3);
    for (int ch = 0; ch < 4; ch++) {
        mcpwm_foc_set_audio_sample_table(ch, audio_sine_tbl, 32);
        mcpwm_foc_play_tone(ch, 440.0f * (float)(ch + 1), 1.5f);
    }
    set_current_all(70.0f);
    {
        bench_cfg_meta_t m = {16, "worst_case_kitchen_sink", false, false, true, true, 1800.0f, 65.0f, 48.0f};
        run_bench_case(&m, dt);
    }

    /*
     * 1-DOF closed-loop constant-speed PMSM dyno benchmarks (IDs 17..26).
     * Drives real phase currents from a salient PMSM electrical model so the
     * observer tracks high electrical speed and 1-DOF enters/regulates/limits
     * naturally across every 1-DOF mode and operating region.
     */
    {
        typedef struct {
            int id;
            const char *name;
            FOC_1DOF_MODE mode;
            float omega_e;
            float iq_cmd;
            float ld_lq_diff;
            float overmod;
            float fw_max;
            float in_curr_max;
            bool heavy_obs;
            int warmup;
        } dof1_case_t;

        static const dof1_case_t cases[] = {
            {17, "1dof_off_hi_spd",     FOC_1DOF_MODE_OFF,        6500.0f,  50.0f, 0.000015f, 1.15f, 60.0f, 80.0f, false, 450},
            {18, "1dof_low_spd_bail",   FOC_1DOF_MODE_MTPV_MODEL,  600.0f,  30.0f, 0.000015f, 1.15f, 60.0f, 80.0f, false, 200},
            {19, "1dof_mon_unsat",      FOC_1DOF_MODE_MTPV_MODEL, 2800.0f,  10.0f, 0.000015f, 1.15f, 60.0f, 80.0f, false, 350},
            {20, "1dof_mon_brake",      FOC_1DOF_MODE_MTPV_MODEL, 6500.0f, -20.0f, 0.000015f, 1.15f, 60.0f, 80.0f, false, 450},
            {21, "1dof_act_model_iso",  FOC_1DOF_MODE_MTPV_MODEL, 6500.0f,  50.0f, 0.0f,      1.15f, 60.0f, 80.0f, false, 500},
            {22, "1dof_act_model_sal",  FOC_1DOF_MODE_MTPV_MODEL, 6500.0f,  50.0f, 0.000015f, 1.15f, 60.0f, 80.0f, false, 500},
            {23, "1dof_act_flux_lim",   FOC_1DOF_MODE_MTPV_FLUX,  6500.0f,  75.0f, 0.000015f, 1.15f, 80.0f, 80.0f, false, 500},
            {24, "1dof_act_esc_lim",    FOC_1DOF_MODE_MTPV_ESC,   6500.0f,  75.0f, 0.000015f, 1.15f, 80.0f, 80.0f, false, 500},
            {25, "1dof_act_batt_lim",   FOC_1DOF_MODE_MTPV_MODEL, 6500.0f,  75.0f, 0.000015f, 1.15f, 80.0f, 35.0f, false, 500},
            {26, "1dof_act_esc_heavy",  FOC_1DOF_MODE_MTPV_ESC,   6500.0f,  75.0f, 0.000015f, 1.15f, 80.0f, 80.0f, true,  500},
        };

        const float v_bus_v = 48.0f;
        const float inv_fac = 1.0f / (float)FAC_CURRENT1;
        const float vin_scale = ((float)V_REG / 4095.0f) * (((float)VIN_R1 + (float)VIN_R2) / (float)VIN_R2);
        const uint16_t vin_adc = (uint16_t)(v_bus_v / vin_scale);
        const float vph_scale = ((float)V_REG / 4096.0f) * (((float)VIN_R1 + (float)VIN_R2) / (float)VIN_R2);

        for (size_t ci = 0; ci < sizeof(cases) / sizeof(cases[0]); ci++) {
            const dof1_case_t *tc = &cases[ci];
            init_base_conf(&conf);
            conf.foc_motor_r = 0.030f;
            conf.foc_motor_l = 0.000060f;
            conf.foc_motor_flux_linkage = 0.0080f;
            conf.foc_observer_gain = 1.0e6f;
            conf.foc_current_kp = 0.06f;
            conf.foc_current_ki = 30.0f;
            conf.l_abs_current_max = 300.0f;
            conf.foc_1dof_mode = tc->mode;
            conf.foc_1dof_angle_margin = 5.0f;
            conf.foc_1dof_damping = 0.5f;
            conf.foc_motor_ld_lq_diff = tc->ld_lq_diff;
            conf.foc_overmod_factor = tc->overmod;
            conf.foc_fw_current_max = tc->fw_max;
            conf.foc_fw_duty_start = 0.85f;
            conf.foc_fw_ramp_time = 0.02f;
            conf.l_in_current_max = tc->in_curr_max;
            conf.lo_in_current_max = tc->in_curr_max;
            conf.foc_mtpa_mode = (tc->ld_lq_diff > 0.0f) ? MTPA_MODE_IQ_MEASURED : MTPA_MODE_OFF;
            if (tc->heavy_obs) {
                conf.foc_observer_type = FOC_OBSERVER_MXLEMMING_LAMBDA_COMP;
                conf.foc_sat_comp_mode = SAT_COMP_OBSERVER | SAT_COMP_MTPA | SAT_COMP_DECOUPLING | SAT_COMP_CC_KP;
                conf.foc_sat_lq_floor = 0.1f;
                conf.foc_sat_iq = 150.0f;
                conf.foc_sat_iqx = -400.0f;
                conf.foc_sat_ix = 200.0f;
                conf.foc_sat_ixx = 300.0f;
                conf.foc_sat_id = 250.0f;
                conf.foc_sat_idd = 500.0f;
                conf.foc_temp_comp = true;
            }
            apply_conf_and_reset(&conf);
            set_current_all(tc->iq_cmd);

            float p_theta = 0.0f;
            float p_id = 0.0f;
            float p_iq = 0.0f;
            const float p_r = conf.foc_motor_r;
            const float p_ld = conf.foc_motor_l - 0.5f * conf.foc_motor_ld_lq_diff;
            const float p_lq = conf.foc_motor_l + 0.5f * conf.foc_motor_ld_lq_diff;
            const float p_lam = conf.foc_motor_flux_linkage;
            /* FOC_CONTROL_SAMPLE_MODE_V0 runs at foc_f_zv / 2 (15 kHz) on both single and dual */
            const float plant_dt = dt * 2.0f;
            const float sub_dt = plant_dt * 0.25f;
            const int ramp_steps = tc->warmup / 2;

            uint32_t ccr_hash = 0;
            double sum_id = 0.0, sum_iq = 0.0, sum_vd = 0.0, sum_vq = 0.0, sum_phase = 0.0, sum_duty = 0.0;
            int active_cnt = 0;

            for (int i = 0; i < tc->warmup + BENCH_ITERS; i++) {
                float omega_now = tc->omega_e;
                if (i < ramp_steps) {
                    omega_now = 400.0f + (tc->omega_e - 400.0f) * ((float)i / (float)ramp_steps);
                }
                /*
                 * The bridge applies the clipped modulation, less the dead time. v_alpha and v_beta
                 * are no use here: below the phase filter speed they come from the phase voltages
                 * that are fed back below.
                 */
                float va_cmd = mcpwm_foc_get_mod_alpha_measured() * (2.0f / 3.0f) * v_bus_v;
                float vb_cmd = mcpwm_foc_get_mod_beta_measured() * (2.0f / 3.0f) * v_bus_v;
                for (int sub = 0; sub < 4; sub++) {
                    float s = sinf(p_theta);
                    float c = cosf(p_theta);
                    float vd = c * va_cmd + s * vb_cmd;
                    float vq = c * vb_cmd - s * va_cmd;
                    float did = (vd + omega_now * p_lq * p_iq - p_r * p_id) / p_ld;
                    float diq = (vq - omega_now * (p_ld * p_id + p_lam) - p_r * p_iq) / p_lq;
                    p_id += did * sub_dt;
                    p_iq += diq * sub_dt;
                    if (p_id > 150.0f) { p_id = 150.0f; }
                    if (p_id < -150.0f) { p_id = -150.0f; }
                    if (p_iq > 150.0f) { p_iq = 150.0f; }
                    if (p_iq < -150.0f) { p_iq = -150.0f; }
                    p_theta += omega_now * sub_dt;
                    if (p_theta >= (float)M_PI) { p_theta -= 2.0f * (float)M_PI; }
                    if (p_theta < -(float)M_PI) { p_theta += 2.0f * (float)M_PI; }
                }

                float s = sinf(p_theta);
                float c = cosf(p_theta);
                float ialpha = c * p_id - s * p_iq;
                float ibeta  = s * p_id + c * p_iq;
                float ia = ialpha;
                float ib = -0.5f * ialpha + 0.8660254f * ibeta;
                float ic = -(ia + ib);

#ifdef INVERTED_SHUNT_POLARITY
                int c1 = 2047 - (int)(ia * inv_fac);
                int c2 = 2047 - (int)(ib * inv_fac);
                int c3 = 2047 - (int)(ic * inv_fac);
#else
                int c1 = 2048 + (int)(ia * inv_fac);
                int c2 = 2048 + (int)(ib * inv_fac);
                int c3 = 2048 + (int)(ic * inv_fac);
#endif
                if (c1 < 10) { c1 = 10; }
                if (c1 > 4085) { c1 = 4085; }
                if (c2 < 10) { c2 = 10; }
                if (c2 > 4085) { c2 = 4085; }
                if (c3 < 10) { c3 = 10; }
                if (c3 > 4085) { c3 = 4085; }

                ADC_Value[ADC_IND_CURR1] = (uint16_t)c1;
                ADC_Value[ADC_IND_CURR2] = (uint16_t)c2;
#ifdef HW_HAS_3_SHUNTS
                ADC_Value[ADC_IND_CURR3] = (uint16_t)c3;
#endif
#ifdef HW_HAS_DUAL_MOTORS
                ADC_Value[ADC_IND_CURR4] = (uint16_t)c1;
                ADC_Value[ADC_IND_CURR5] = (uint16_t)c2;
                ADC_Value[ADC_IND_CURR6] = (uint16_t)c3;
#endif
                ADC_Value[ADC_IND_VIN_SENS] = vin_adc;
                float va_s = v_bus_v * 0.5f + va_cmd;
                float vb_s = v_bus_v * 0.5f + (-0.5f * va_cmd + 0.8660254f * vb_cmd);
                float vc_s = v_bus_v * 0.5f + (-0.5f * va_cmd - 0.8660254f * vb_cmd);
                if (va_s < 0.0f) { va_s = 0.0f; }
                if (vb_s < 0.0f) { vb_s = 0.0f; }
                if (vc_s < 0.0f) { vc_s = 0.0f; }
                ADC_Value[ADC_IND_SENS1] = (uint16_t)(va_s / vph_scale);
                ADC_Value[ADC_IND_SENS2] = (uint16_t)(vb_s / vph_scale);
                ADC_Value[ADC_IND_SENS3] = (uint16_t)(vc_s / vph_scale);
#ifdef HW_HAS_DUAL_MOTORS
                ADC_Value[ADC_IND_SENS4] = (uint16_t)(va_s / vph_scale);
                ADC_Value[ADC_IND_SENS5] = (uint16_t)(vb_s / vph_scale);
                ADC_Value[ADC_IND_SENS6] = (uint16_t)(vc_s / vph_scale);
#endif
                TIM5->CNT += 467U;
                TIM1->CR1 |= TIM_CR1_DIR; /* V0 / M1 */

                if (i >= tc->warmup) {
                    bench_mark_start((uint32_t)tc->id);
                    mcpwm_foc_adc_int_handler(NULL, 0);
                    bench_mark_end((uint32_t)tc->id);

                    ccr_hash ^= ((TIM1->CCR1 * 2654435761U) ^ (TIM1->CCR2 * 40503U) ^ TIM1->CCR3);
                    sum_id    += (double)mcpwm_foc_get_id();
                    sum_iq    += (double)mcpwm_foc_get_iq();
                    sum_vd    += (double)mcpwm_foc_get_vd();
                    sum_vq    += (double)mcpwm_foc_get_vq();
                    sum_phase += (double)mcpwm_foc_get_phase();
                    sum_duty  += (double)mcpwm_foc_get_duty_cycle_now();
                    if (mcpwm_foc_get_1dof_active()) active_cnt++;
                } else {
                    mcpwm_foc_adc_int_handler(NULL, 0);
                }
            }

            float x1 = 0, x2 = 0;
            mcpwm_foc_get_observer_state(&x1, &x2);
            printf("VERIFY id=%02d name=%-24s ccr=%08lx id=%.4f iq=%.4f vd=%.4f vq=%.4f ph=%.4f du=%.4f x1=%.5f x2=%.5f rpm=%.2f tacho=%d 1dof=%d/%d flt=%d\n",
                   tc->id, tc->name, (unsigned long)ccr_hash,
                   sum_id / BENCH_ITERS, sum_iq / BENCH_ITERS,
                   sum_vd / BENCH_ITERS, sum_vq / BENCH_ITERS,
                   sum_phase / BENCH_ITERS, sum_duty / BENCH_ITERS,
                   (double)x1, (double)x2, (double)mcpwm_foc_get_rpm_fast(),
                   mcpwm_foc_get_tachometer_value(false), active_cnt, BENCH_ITERS,
                   (int)mc_interface_get_fault());
        }
    }

    printf("BENCH_DONE\n");
    return 0;
}
