// Tests when encoders stop the motor with a fault
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "encoder.h"
#include "encoder_cfg.h"
#include "mc_interface.h"
#include "timer.h"

// The configurations of all encoders, without their pins. See encoder_cfg.c
AS504x_config_t encoder_cfg_as504x;
AD2S1205_config_t encoder_cfg_ad2s1205;
MT6816_config_t encoder_cfg_mt6816;
MT6835_config_t encoder_cfg_mt6835;
TLE5012_config_t encoder_cfg_tle5012;
ABI_config_t encoder_cfg_ABI;
ENCSINCOS_config_t encoder_cfg_sincos;
TS5700N8501_config_t encoder_cfg_TS5700N8501;
AS5x47U_config_t encoder_cfg_as5x47u;
BISSC_config_t encoder_cfg_bissc;
ma782_config_t encoder_cfg_ma782;
AMT22_config_t encoder_cfg_amt22;

uint32_t sim_peripherals[0x30000 / 4]; // See stm32f4xx.h of the simulator
static double now; // Seconds since startup
static uint16_t reply; // What the encoder sends
static bool using_encoder;
static int faults[100];
static bool ok = true;

static void set_time(double time) {
	now = time;
	TIM5->CNT = (uint32_t)(uint64_t)(time * TIMER_HZ);
}

float timer_seconds_elapsed_since(uint32_t time) {
	return (float)(uint32_t)(TIM5->CNT - time) / TIMER_HZ;
}

bool mcpwm_foc_is_using_encoder(void) {
	return using_encoder;
}

void mc_interface_fault_stop(mc_fault_code fault, bool is_second_motor, bool is_isr) {
	faults[fault]++;
}

// These drivers do not build here. All of them check this first
bool enc_as5x47u_init(AS5x47U_config_t *cfg) { return cfg->spi_dev != NULL; }
bool enc_bissc_init(BISSC_config_t *cfg) { return cfg->spi_dev != NULL; }
bool enc_ma782_init(ma782_config_t *cfg) { return cfg->spi_dev != NULL; }

void TIM_DeInit(TIM_TypeDef *tim) {}
void terminal_register_command_callback(const char *command, const char *help, const char *arg_names,
		void(*cbf)(int argc, const char **argv)) {}

void spi_bb_init(spi_bb_state *s) {}
void spi_bb_begin(spi_bb_state *s) {}
void spi_bb_end(spi_bb_state *s) {}
void spi_bb_delay(void) {}

void spi_bb_transfer_16(spi_bb_state *s, uint16_t *in_buf, const uint16_t *out_buf, int length) {
	if (in_buf) {
		*in_buf = reply;
	}
}

void spiStart(SPIDriver *spip, const SPIConfig *config) {}

// The MT6816 sends the high byte from register 3 and the low byte from register 4
uint16_t spiPolledExchange(SPIDriver *spip, uint16_t frame) {
	return frame == 0x8300 ? reply >> 8 : reply & 0xFF;
}

bool spi_bb_check_parity(uint16_t x) {
	return !__builtin_parity(x);
}

// A word with even parity in the highest bit
static uint16_t with_parity(uint16_t x) {
	return x | (__builtin_parity(x) << 15);
}

static int any_fault(void) {
	int sum = 0;
	for (int i = 0;i < 100;i++) {
		sum += faults[i];
	}
	return sum;
}

static void check(const char *name, bool good) {
	printf(HW_NAME " %-70s %s\n", name, good ? "ok" : "FAILED");
	ok = ok && good;
}

// Read the encoder at 10 kHz and check the faults at 1 kHz, as the firmware does.
// Returns the time until the first fault, or a negative number without a fault.
static double run(mc_configuration *conf, void (*routine)(void), uint16_t (*encoder)(int), double seconds) {
	double start = now;
	double fault_time = -1.0;
	memset(faults, 0, sizeof(faults));
	for (int i = 0;i < seconds * 10000;i++) {
		set_time(now + 1e-4);
		reply = encoder(i);
		routine();
		if (i % 10 == 0) {
			encoder_check_faults(conf, false);
			if (fault_time < 0.0 && any_fault()) {
				fault_time = now - start;
			}
		}
	}
	return fault_time;
}

// AS5047 without MOSI
static void as504x_routine(void) { enc_as504x_routine(&encoder_cfg_as504x); }
static uint16_t as504x_turning(int i) { return with_parity((i * 3) & 0x3FFF); }
static uint16_t as504x_one_bad(int i) { return i == 5000 ? 0x0001 : as504x_turning(i); }
static uint16_t as504x_first_ones(int i) { return i < 10 ? 0xFFFF : as504x_turning(i); }
static uint16_t as504x_at_zero(int i) { return i % 1000 == 999 ? with_parity(1) : 0x0000; }
static uint16_t as504x_at_zero_error_flag(int i) { return with_parity(0x4000 | (i % 1000 == 999 ? 0x3FFE : 0x3FFF)); }
static uint16_t all_ones(int i) { return 0xFFFF; }
static uint16_t all_zeros(int i) { return 0x0000; }

static void test_as504x(mc_configuration *conf) {
	conf->m_sensor_port_mode = SENSOR_PORT_MODE_AS5047_SPI;
	enc_as504x_init(&encoder_cfg_as504x);
	using_encoder = true;

	check("AS5047: no fault when a few reads after startup are all ones",
			run(conf, as504x_routine, as504x_first_ones, 1.0) < 0.0);
	check("AS5047: no fault from one bad read", run(conf, as504x_routine, as504x_one_bad, 1.0) < 0.0);
	check("AS5047: no fault when standing still at the angle 0", run(conf, as504x_routine, as504x_at_zero, 10.0) < 0.0);
	check("AS5047: the same at the highest angle with the error flag set",
			run(conf, as504x_routine, as504x_at_zero_error_flag, 10.0) < 0.0);

	double time = run(conf, as504x_routine, all_ones, 3.0);
	check("AS5047: SPI fault about 2 s after the reads became all ones",
			time > 2.0 && time < 2.2 && faults[FAULT_CODE_ENCODER_SPI] == any_fault());
	run(conf, as504x_routine, as504x_turning, 5.0);
	check("AS5047: no fault after it is back", run(conf, as504x_routine, as504x_turning, 1.0) < 0.0);
	time = run(conf, as504x_routine, all_zeros, 3.0);
	check("AS5047: SPI fault about 2 s after the reads became all zeros",
			time > 2.0 && time < 2.2 && faults[FAULT_CODE_ENCODER_SPI] == any_fault());

	using_encoder = false;
	check("AS5047: no fault above the sensorless ERPM", run(conf, as504x_routine, all_zeros, 3.0) < 0.0);
	using_encoder = true;
	conf->foc_sensor_mode = FOC_SENSOR_MODE_SENSORLESS;
	check("AS5047: no fault in sensorless mode", run(conf, as504x_routine, all_zeros, 3.0) < 0.0);
	conf->foc_sensor_mode = FOC_SENSOR_MODE_ENCODER;
}

// MT6816. The angle is in the highest 14 bits, then a bit for no magnet and the parity
static void mt6816_routine(void) { enc_mt6816_routine(&encoder_cfg_mt6816); }
static uint16_t mt6816_word(int angle, int no_magnet) {
	uint16_t x = (angle & 0x3FFF) << 2 | no_magnet << 1;
	return x | __builtin_parity(x);
}
static uint16_t mt6816_turning(int i) { return mt6816_word(i * 3, 0); }
static uint16_t mt6816_first_bad(int i) { return mt6816_turning(i) ^ (i == 0); }
static uint16_t mt6816_some_bad(int i) { return mt6816_turning(i) ^ (i % 50 == 0); }
static uint16_t mt6816_all_bad(int i) { return mt6816_turning(i) ^ 1; }
static uint16_t mt6816_no_magnet(int i) { return mt6816_word(i * 3, 1); }

static void test_mt6816(mc_configuration *conf) {
	static SPIDriver spi;
	static GPIO_TypeDef gpio;
	encoder_cfg_mt6816.spi_dev = &spi;
	encoder_cfg_mt6816.nss_gpio = &gpio;

	conf->m_sensor_port_mode = SENSOR_PORT_MODE_MT6816_SPI_HW;
	enc_mt6816_init(&encoder_cfg_mt6816);
	using_encoder = true;

	check("MT6816: no fault when the first read is bad", run(conf, mt6816_routine, mt6816_first_bad, 1.0) < 0.0);
	check("MT6816: no fault when 2 % of the reads are bad", run(conf, mt6816_routine, mt6816_some_bad, 10.0) < 0.0);

	double time = run(conf, mt6816_routine, mt6816_all_bad, 1.0);
	check("MT6816: SPI fault within 0.1 s when all reads are bad",
			time > 0.01 && time < 0.1 && faults[FAULT_CODE_ENCODER_SPI] == any_fault());
	run(conf, mt6816_routine, mt6816_turning, 5.0);
	check("MT6816: no fault after it is back", run(conf, mt6816_routine, mt6816_turning, 1.0) < 0.0);
	time = run(conf, mt6816_routine, mt6816_no_magnet, 1.0);
	check("MT6816: only the magnet fault without a magnet",
			time > 0.01 && time < 0.1 && faults[FAULT_CODE_ENCODER_NO_MAGNET] == any_fault());

	using_encoder = false;
	check("MT6816: no fault above the sensorless ERPM", run(conf, mt6816_routine, mt6816_all_bad, 1.0) < 0.0);
	using_encoder = true;
	conf->foc_sensor_mode = FOC_SENSOR_MODE_SENSORLESS;
	check("MT6816: no fault in sensorless mode", run(conf, mt6816_routine, mt6816_all_bad, 1.0) < 0.0);
	conf->foc_sensor_mode = FOC_SENSOR_MODE_ENCODER;
}

// Encoders that need SPI on the COMM port, on hardware that does not have it
static void no_routine(void) {}

static void test_no_spi(mc_configuration *conf) {
	const struct { const char *name; sensor_port_mode mode; } encoders[] = {
			{"MT6816", SENSOR_PORT_MODE_MT6816_SPI_HW}, {"MT6835", SENSOR_PORT_MODE_MT6835_SPI_HW},
			{"TLE5012", SENSOR_PORT_MODE_TLE5012_SSC_HW}, {"AS5x47U", SENSOR_PORT_MODE_AS5x47U_SPI},
			{"BiSS C", SENSOR_PORT_MODE_BISSC}, {"MA782", SENSOR_PORT_MODE_MA782},
	};

	for (int i = 0;i < sizeof(encoders) / sizeof(encoders[0]);i++) {
		char name[100];
		conf->m_sensor_port_mode = encoders[i].mode;
		snprintf(name, sizeof(name), "%s without SPI: not started", encoders[i].name);
		check(name, !encoder_init(conf) && encoder_is_configured() == ENCODER_TYPE_NONE);

		using_encoder = true;
		snprintf(name, sizeof(name), "%s without SPI: SPI fault", encoders[i].name);
		check(name, run(conf, no_routine, all_zeros, 0.1) >= 0.0 && faults[FAULT_CODE_ENCODER_SPI] == any_fault());

		using_encoder = false;
		snprintf(name, sizeof(name), "%s without SPI: no fault above the sensorless ERPM", encoders[i].name);
		check(name, run(conf, no_routine, all_zeros, 0.1) < 0.0);

		using_encoder = true;
		conf->foc_sensor_mode = FOC_SENSOR_MODE_HALL;
		snprintf(name, sizeof(name), "%s without SPI: no fault in Hall mode", encoders[i].name);
		check(name, run(conf, no_routine, all_zeros, 0.1) < 0.0);
		conf->foc_sensor_mode = FOC_SENSOR_MODE_ENCODER;
	}
}

int main(void) {
	static mc_configuration conf;
	conf.motor_type = MOTOR_TYPE_FOC;
	conf.foc_sensor_mode = FOC_SENSOR_MODE_ENCODER;
	set_time(5.0);

	test_as504x(&conf);
#ifdef HW_SPI_DEV
	test_mt6816(&conf);
#else
	test_no_spi(&conf);
#endif

	return ok ? 0 : 1;
}
