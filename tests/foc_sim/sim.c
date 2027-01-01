#include "sim.h"
#include "config.h"
#include "ch.h"
#include "hal.h"
#include "hw.h"
#include "conf_general.h"
#include "mc_interface.h"
#include "mcpwm_foc.h"
#include "timer.h"
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

// Timer events to ADC samples: the trigger offset, 15 cycles of sampling, and 12 more of
// conversion for each rank before. The currents of the second motor are in the second rank.
#define ADC_CLOCK		42e6
#define ADC_DELAY		(2. / 168e6 + 15. / ADC_CLOCK)
#define ADC_CYCLES		27.
#define INTERRUPT_DELAY	2e-6
#define SUPPLY_STEP		4e-6 // The voltage in the capacitors is constant for this time

uint32_t sim_peripherals[0x30000 / 4] __attribute__((aligned(8)));
DWT_Type sim_dwt;
CoreDebug_Type sim_core_debug;
double sim_shunt[2] = {.0005, .0005};
double sim_vin_r1 = 39000.;
const board_t *sim_board;

drive_t sim_drive[SIM_MOTORS];
mc_configuration sim_config[SIM_MOTORS];
void (*sim_monitor)(int motor, bool v0);

// Battery and cables, and the capacitors of the board. The motors share it.
static struct {
	double source, r, l, c, esr;
	double i, cap; // State, the current of the cables and the voltage in the capacitors
	double v; // At the bridges
	double gain; // Error of the divider
} m_supply;

sim_effects_t sim_effects = {
		.sag = .05, .cable = 1.5, .capacitors = .5, .esr = .03,
		.volt_error = .01, .volt_noise = 1., .current_error = .01, .current_noise = .42,
		.winding = .3, .magnets = .04, // 75 K, and 35 K for neodymium
};

static const struct {
	const char *name;
	double *value, least;
	const char *help;
} m_effects[] = {
		{"sag", &sim_effects.sag, 0., "Part of the supply voltage lost at full load, 0 for a constant voltage"},
		{"cable", &sim_effects.cable, 0., "Inductance of the cables in uH, for a load of 50 V and 50 A"},
		{"capacitors", &sim_effects.capacitors, .01, "Time in ms that full load would take to empty them"},
		{"esr", &sim_effects.esr, 0., "Part of the supply voltage that full load loses in them, by their resistance"},
		{"volt_error", &sim_effects.volt_error, 0., "Largest gain error of the voltage dividers"},
		{"volt_noise", &sim_effects.volt_noise, 0., "Noise of the voltages, ADC counts RMS"},
		{"current_error", &sim_effects.current_error, 0., "Largest gain error of the current sensors"},
		{"current_noise", &sim_effects.current_noise, 0., "Noise of the currents, ADC counts RMS"},
		{"winding", &sim_effects.winding, 0., "Part that the resistance of a hot winding is higher"},
		{"magnets", &sim_effects.magnets, 0., "Part of their strength that hot magnets lose"},
		{"work", &sim_effects.work, 0., "Time in ms that a thread works before it sleeps again"},
};
#define EFFECTS			(sizeof(m_effects) / sizeof(m_effects[0]))

static FILE *m_trace;
static double m_time;
static bool m_up; // Timer 1 counts up
static uint32_t m_compare[SIM_MOTORS][3];

static TIM_TypeDef *timer(int motor) {
	return motor ? TIM8 : TIM1;
}

double sim_time(void) {
	return m_time;
}

bool sim_set(const char *name, double value) {
	for (size_t i = 0; i < EFFECTS; i++) {
		if (!strcmp(m_effects[i].name, name) && value >= m_effects[i].least) {
			*m_effects[i].value = value;
			return true;
		}
	}
	return false;
}

void sim_print_effects(void) {
	for (size_t i = 0; i < EFFECTS; i++) {
		printf("  %-14s %-5g %s\n", m_effects[i].name, *m_effects[i].value, m_effects[i].help);
	}
}

double sim_supply_voltage(double current) {
	return m_supply.source - SIM_MOTORS * m_supply.r * current;
}

static void supply_init(const motor_t *m) {
	// Full load is an input current as large as the current limit of the motors. All of it scales with
	// that load, so 50 V and 50 A have the 500 uF and 30 mOhm of a capacitor with a low ESR.
	const double z = m->bus / (SIM_MOTORS * m->current);
	m_supply.source = m_supply.cap = m_supply.v = m->bus;
	m_supply.i = 0.;
	m_supply.r = sim_effects.sag * z;
	m_supply.l = sim_effects.cable * 1e-6 * z;
	m_supply.c = sim_effects.capacitors * 1e-3 / z;
	m_supply.esr = sim_effects.esr * z;
	if (sim_board) {
		m_supply.c = sim_board->c;
		m_supply.esr = sim_board->esr;
	}
	if (m_supply.r <= 0.) {
		m_supply.esr = 0.; // Constant voltage
	}
}

// The switches and the wires
static double fitting_resistance(const motor_t *m) {
	return fmin(.0018, .04 * m->bus / m->current);
}

double sim_resistance(const motor_t *m) {
	return sim_board ? sim_board->r - fitting_resistance(m) : 0.;
}

static void supply_run(double out, double dt) {
	if (m_supply.r <= 0.) {
		return;
	}
	// Trapezoidal, which is stable without any inductance too. i is the average of the step.
	const double k = 2. * m_supply.l / dt, h = m_supply.esr + .5 * dt / m_supply.c;
	const double i = (k * m_supply.i + m_supply.source - m_supply.cap + h * out) / (k + m_supply.r + h);
	m_supply.i = 2. * i - m_supply.i;
	m_supply.cap += dt * (i - out) / m_supply.c;
	m_supply.v = m_supply.cap + m_supply.esr * (i - out);
}

void sim_attach(int motor, const motor_t *m, double angle, uint32_t seed) {
	drive_t *d = &sim_drive[motor];
	bridge_t *b = &d->bridge;
	const bool high_voltage = m->bus > 150.;
	const board_t *real = sim_board;
	const double amps_per_count = real ? V_REG / 4095. / (real->shunt * CURRENT_AMP_GAIN) : 1.7 * m->current / 2048.;
	*b = (bridge_t){
			.bus = m->bus,
			.dead = HW_DEAD_TIME_NSEC * 1e-9,
			.diode = high_voltage ? 1.2 : .75,
			// The charge of MOSFETs grows with about the square root of the voltage
			.charge = real ? real->charge * sqrt(m->bus / real->at) : (high_voltage ? 1.5e-9 : 4e-9) * m->bus,
#ifndef HW_HAS_PHASE_SHUNTS
			.low_side = true,
#endif
			.filter = real ? real->filter : 1.2e-6,
			.amps_per_count = amps_per_count,
			.noise = sim_effects.current_noise * amps_per_count,
			.random = 2654435761u * (2 * seed + motor + 1),
	};
	for (int i = 0; i < 3; i++) {
		b->gain[i] = sim_effects.current_error * random_uniform(&b->random);
		b->offset[i] = .5 * b->amps_per_count * random_uniform(&b->random);
		d->volt_gain[i] = 1. + sim_effects.volt_error * random_uniform(&b->random);
	}
	m_supply.gain = 1. + sim_effects.volt_error * random_uniform(&b->random);
	supply_init(m);

	motor_init(&d->shaft, m, angle);
	d->shaft.r += fitting_resistance(m) + sim_resistance(m);

	sim_shunt[motor] = V_REG / 4095. / (b->amps_per_count * CURRENT_AMP_GAIN);
	sim_vin_r1 = real ? real->vin_r1 : VIN_R2 * (1.6 * m->bus / V_REG - 1.);
}

// The one of the standard library keeps the address of the register in 32 bits
void TIM_SelectOCxM(TIM_TypeDef *t, uint16_t channel, uint16_t mode) {
	volatile uint32_t *reg = channel == TIM_Channel_3 ? (volatile uint32_t *)&t->CCMR2 : (volatile uint32_t *)&t->CCMR1;
	int shift = channel == TIM_Channel_2 ? 8 : 0;
	t->CCER &= ~(TIM_CCER_CC1E << channel);
	*reg = (*reg & ~(TIM_CCMR1_OC1M << shift)) | (uint32_t)mode << shift;
}

// The output modes and enables are preloaded until a COM event. The offset calibration switches
// one phase at a time with half the duty cycle, which gives no current.
static void update_outputs(int motor) {
	TIM_TypeDef *t = timer(motor);
	if (!(t->EGR & TIM_EGR_COMG)) {
		return;
	}
	t->EGR = 0;
	const uint32_t low_sides = TIM_CCER_CC1NE | TIM_CCER_CC2NE | TIM_CCER_CC3NE;
	bridge_t *b = &sim_drive[motor].bridge;
	b->enabled = (t->CCER & low_sides) == low_sides;
	b->common = !b->enabled && (t->CCER & low_sides) ? .5 : 0.;
	b->brake = b->enabled && (t->CCMR1 & TIM_CCMR1_OC1M) != TIM_OCMode_PWM1;
}

static void update_compares(int motor) {
	TIM_TypeDef *t = timer(motor);
#ifdef HW_HAS_3_SHUNTS
	const uint32_t compare[] = {t->CCR1, t->CCR2, t->CCR3};
#else
	const uint32_t compare[] = {t->CCR1, t->CCR3, t->CCR2};
#endif
	memcpy(m_compare[motor], compare, sizeof(compare));
}

static uint16_t adc_code(double x) {
	return x < 0. ? 0 : x > 4095. ? 4095 : (uint16_t)lrint(x);
}

static uint16_t adc_volts(double volts) {
	double noise = sim_effects.volt_noise * random_normal(&sim_drive[0].bridge.random);
	return adc_code(volts / (V_REG / 4095. * (VIN_R1 + VIN_R2) / VIN_R2) + noise);
}

static void sample(int motor, double period) {
	static const uint8_t current[][3] = {
			{ADC_IND_CURR1, ADC_IND_CURR2, ADC_IND_CURR3},
#ifdef HW_HAS_DUAL_MOTORS
			{ADC_IND_CURR4, ADC_IND_CURR5, ADC_IND_CURR6},
#endif
	};
	static const uint8_t voltage[][3] = {
			{ADC_IND_SENS1, ADC_IND_SENS2, ADC_IND_SENS3},
#ifdef HW_HAS_DUAL_MOTORS
			{ADC_IND_SENS4, ADC_IND_SENS5, ADC_IND_SENS6},
#endif
	};
	bridge_t *b = &sim_drive[motor].bridge;
	double counts[3];
	bridge_sample(b, counts);
	for (int i = 0; i < 3; i++) {
#ifdef INVERTED_SHUNT_POLARITY
		ADC_Value[current[motor][i]] = adc_code(4095. - (2048. + counts[i]));
#else
		ADC_Value[current[motor][i]] = adc_code(2048. + counts[i]);
#endif
		ADC_Value[voltage[motor][i]] = adc_volts(sim_drive[motor].volt_gain[i] * b->terminal[i] / period);
		b->terminal[i] = 0.;
	}
	ADC_Value[ADC_IND_VIN_SENS] = adc_volts(m_supply.gain * m_supply.v);
}

// The timers when the interrupt runs. It takes no time for them.
static void set_timers(double now) {
	const uint32_t passed = INTERRUPT_DELAY * 168e6;
	for (int i = 0; i < SIM_MOTORS; i++) {
		TIM_TypeDef *t = timer(i);
		bool up = m_up != (i == 1); // Timer 8 runs half a period after timer 1
		t->CNT = up ? passed : t->ARR - passed;
		t->CR1 = up ? t->CR1 & ~TIM_CR1_DIR : t->CR1 | TIM_CR1_DIR;
	}
	TIM5->CNT = (uint32_t)(uint64_t)(now * TIMER_HZ);
	sim_dwt.CYCCNT = (uint32_t)(uint64_t)(now * 168e6);
}

void sim_trace(const char *path) {
	m_trace = fopen(path, "w");
	if (!m_trace) {
		fprintf(stderr, "Cannot write %s\n", path);
		exit(2);
	}
	fprintf(m_trace, "time,running,angle_error,erpm,erpm_est,id,iq,id_target,iq_target,vd,vq,torque,bus\n");
}

static void trace(void) {
	const motor_all_state_t *m = mcpwm_foc_get_motor_state(false);
	const motor_state_t *st = &m->m_motor_state;
	const shaft_t *s = &sim_drive[0].shaft;
	const double rpm = 30. / M_PI;
	fprintf(m_trace, "%.6f,%d,%.2f,%.1f,%.1f,%.4g,%.4g,%.4g,%.4g,%.4g,%.4g,%.4g,%.5g\n", m_time,
			m->m_state == MC_STATE_RUNNING, remainder(st->phase - s->angle, 2. * M_PI) * (180. / M_PI),
			s->speed * rpm, m->m_speed_est_fast * rpm, s->i_dq.x, s->i_dq.y, st->id_target, st->iq_target,
			st->vd, st->vq, s->torque, m_supply.v);
}

// Runs the bridges and their supply from t0 to t1 of a half period
static void power(uint32_t top, double period, double t0, double t1) {
	while (t0 < t1) {
		double next = fmin(t1, t0 + SUPPLY_STEP), out = 0.;
		for (int i = 0; i < SIM_MOTORS; i++) {
			bridge_t *b = &sim_drive[i].bridge;
			b->bus = m_supply.v + m_supply.esr * b->out;
			b->esr = m_supply.esr;
			b->drawn = 0.;
			bridge_run(b, &sim_drive[i].shaft, m_compare[i], top, m_up != (i == 1), period, t0, next);
			b->out = b->drawn / (next - t0);
			out += b->out;
		}
		supply_run(out, next - t0);
		t0 = next;
	}
}

static void half_period(void) {
	m_up = !m_up;
	const uint32_t top = TIM1->ARR;
	const double period = top / 168e6;
	for (int i = 0; i < SIM_MOTORS; i++) {
		update_compares(i);
	}
	double now = 0.;
	for (int i = 0; i < SIM_MOTORS; i++) {
		double at = ADC_DELAY + i * ADC_CYCLES / ADC_CLOCK;
		power(top, period, now, at);
		sample(i, period);
		now = at;
	}

	set_timers(m_time + INTERRUPT_DELAY);
	mcpwm_foc_tim_sample_int_handler();
	for (int i = 0; i < SIM_MOTORS; i++) {
		update_outputs(i);
	}
	mcpwm_foc_adc_int_handler(NULL, 0);
	for (int i = 0; i < SIM_MOTORS; i++) {
		update_outputs(i);
		if (sim_monitor) {
			sim_monitor(i, m_up == (i == 1));
		}
	}
	if (m_trace && !m_up) {
		trace();
	}

	power(top, period, now, period);
	m_time += period;
	rtos_poll();
}

void sim_run(double seconds) {
	double end = m_time + seconds;
	while (m_time < end - 1e-9) {
		if (mcpwm_foc_init_done()) {
			half_period();
		} else {
			// The interrupts are not enabled yet
			m_time += 1e-4;
			rtos_poll();
		}
	}
}

// The result of the offset calibration of the firmware, which would take 3 s for each run
static void calibrate_offsets(int motor) {
	const double *gain = sim_drive[motor].volt_gain, mean = (gain[0] + gain[1] + gain[2]) / 3.;
	for (int i = 0; i < 3; i++) {
		sim_config[motor].foc_offsets_voltage[i] = (gain[i] - mean) * .5 * m_supply.source * VIN_R2 / (VIN_R1 + VIN_R2);
	}
}

void sim_boot(void) {
	foc_consts_init();
	ADC_Value[ADC_IND_VIN_SENS] = adc_volts(m_supply.gain * m_supply.v);
	ADC_Value[ADC_IND_TEMP_MOS] = 2048; // 25 degrees
#ifdef ADC_IND_TEMP_MOS_M2
	ADC_Value[ADC_IND_TEMP_MOS_M2] = 2048;
#endif
	conf_general_init();
	for (int i = 0; i < SIM_MOTORS; i++) {
		calibrate_offsets(i);
		config_transfer(&sim_config[i]);
		conf_general_store_mc_configuration(&sim_config[i], i == 1);
	}
	mc_interface_init(false);
	mc_interface_select_motor_thread(1);
}
