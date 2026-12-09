// Host test for the virtual motor (motor/virtual_motor.c).
//
// Drives the model with a voltage vector that follows its own rotor angle
// (vd = 0, vq = V), with no load. At steady state the torque is zero, so iq is
// zero and the back-EMF equals the applied voltage: V = omega_e * flux_linkage,
// where omega_e is the rate at which the model advances its electrical angle (the
// angle behind the simulated currents, and the one encoder mode reads). This checks that
// relation for one and for several pole pairs.

#include <stdio.h>
#include <string.h>
#include <math.h>

#include "ch.h"
#include "datatypes.h"
#include "utils_math.h"

// Skip the firmware headers included by virtual_motor.c, the parts it needs are
// stubbed below.
#define TERMINAL_H_
#define MC_INTERFACE_H_
#define MCPWM_FOC_H_
#define COMMANDS_H_
#define ENCODER_ENCODER_H_

// ADC stand-ins, enough for connect_virtual_motor() and the simulated samples.
#define ENABLE								1
#define DISABLE								0
#define ADC_Resolution_12b					0
#define ADC_ExternalTrigConvEdge_None		0
#define ADC_ExternalTrigConvEdge_Falling	1
#define ADC_ExternalTrigConv_T8_CC1			0
#define ADC_DataAlign_Right					0
#define HW_ADC_NBR_CONV						1
#define ADC1								0

typedef struct {
	int ADC_Resolution;
	int ADC_ScanConvMode;
	int ADC_ContinuousConvMode;
	int ADC_ExternalTrigConvEdge;
	int ADC_ExternalTrigConv;
	int ADC_DataAlign;
	int ADC_NbrOfConversion;
} ADC_InitTypeDef;

enum {
	ADC_IND_SENS1 = 0,
	ADC_IND_SENS2,
	ADC_IND_SENS3,
	ADC_IND_CURR1,
	ADC_IND_CURR2,
	ADC_IND_VIN_SENS,
	ADC_IND_TEMP_MOS,
	ADC_IND_TEMP_MOTOR,
	ADC_IND_NUM
};

#define FAC_CURRENT					0.1
#define VOLTAGE_TO_ADC_FACTOR		1.0
#define GET_INPUT_VOLTAGE()			((float)ADC_Value[ADC_IND_VIN_SENS])

static volatile uint16_t ADC_Value[ADC_IND_NUM];

static void ADC_Init(int adc, ADC_InitTypeDef *init) { (void)adc; (void)init; }
void mcpwm_foc_set_current(float current) { (void)current; }
float mcpwm_foc_get_phase(void) { return 0.0; }
void mcpwm_foc_adc_int_handler(void *p, uint32_t flags) { (void)p; (void)flags; }

void mcpwm_foc_get_current_offsets(volatile float *curr0_offset,
		volatile float *curr1_offset, volatile float *curr2_offset,
		bool is_second_motor) {
	(void)is_second_motor;
	*curr0_offset = 2048;
	*curr1_offset = 2048;
	*curr2_offset = 2048;
}

void mcpwm_foc_set_current_offsets(volatile float curr0_offset,
		volatile float curr1_offset, volatile float curr2_offset) {
	(void)curr0_offset; (void)curr1_offset; (void)curr2_offset;
}

bool encoder_init(volatile mc_configuration *conf) { (void)conf; return true; }
void encoder_deinit(void) {}
int commands_printf(const char* format, ...) { (void)format; return 0; }

void terminal_register_command_callback(const char* command, const char *help,
		const char *arg_names, void(*cbf)(int argc, const char **argv)) {
	(void)command; (void)help; (void)arg_names; (void)cbf;
}

#include "virtual_motor.c"

static int failures = 0;

#define CHECK(cond) do { \
	if (!(cond)) { \
		printf("FAIL %s:%d: %s\n", __FILE__, __LINE__, #cond); \
		failures++; \
	} \
} while (0)

static mc_configuration mcconf;

// Runs the model for 0.5 s with a voltage vq that follows its own angle and
// returns the rate, in rad/s, at which its electrical angle advanced over the
// last 0.1 s.
static float run_synchronous(int motor_poles, float vq) {
	memset(&mcconf, 0, sizeof(mcconf));
	mcconf.si_motor_poles = motor_poles;
	mcconf.foc_f_zv = 50000.0;
	mcconf.foc_motor_r = 0.0326;
	mcconf.foc_motor_l = 123.7e-6;
	mcconf.foc_motor_ld_lq_diff = 0.0;
	mcconf.foc_motor_flux_linkage = 0.0208;
	mcconf.foc_sensor_mode = FOC_SENSOR_MODE_HALL;

	memset((void*)&virtual_motor, 0, sizeof(virtual_motor));
	virtual_motor_init(&mcconf);
	connect_virtual_motor(0.0, 4e-4, 48.0);
	CHECK(virtual_motor_is_connected());

	// Start from rest with no current flowing.
	virtual_motor.id_int = mcconf.foc_motor_flux_linkage / virtual_motor.ld;

	const int steps = 25000;
	const int measure_from = 20000;
	float angle = 0.0;
	for (int i = 0;i < steps;i++) {
		float v_alpha = -virtual_motor.sin_phi * vq;
		float v_beta = virtual_motor.cos_phi * vq;
		float phi_before = virtual_motor.phi;
		virtual_motor_int_handler(v_alpha, v_beta);
		if (i >= measure_from) {
			float d = virtual_motor.phi - phi_before;
			utils_norm_angle_rad(&d);
			angle += d;
		}
	}

	return angle / ((float)(steps - measure_from) * virtual_motor.Ts);
}

static void test_back_emf_matches_angle_rate(int motor_poles) {
	const float vq = 10.0;
	float we_angle = run_synchronous(motor_poles, vq);
	float back_emf = we_angle * mcconf.foc_motor_flux_linkage;

	printf("%d pole pairs: electrical angle rate %.1f rad/s, "
			"back-EMF at that rate %.3f V, applied %.3f V\n",
			motor_poles / 2, (double)we_angle, (double)back_emf, (double)vq);

	CHECK(fabsf(virtual_motor.iq) < 0.5);
	CHECK(fabsf(back_emf - vq) < 0.01 * vq);
}

int main(void) {
	test_back_emf_matches_angle_rate(2);
	test_back_emf_matches_angle_rate(8);
	test_back_emf_matches_angle_rate(14);

	if (failures) {
		printf("%d check(s) failed\n", failures);
		return 1;
	}

	printf("All tests passed\n");
	return 0;
}
