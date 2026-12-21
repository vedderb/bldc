// The drive tests. Each one runs the firmware from its boot on.
#ifndef TESTS_H_
#define TESTS_H_

#include "motor.h"
#include "datatypes.h"
#include <stdint.h>
#include <stdio.h>

typedef struct {
	const char *xml; // Motor configuration on top of the one for the motor
	const char **set; // Then name=value for single parameters
	int set_num;
	double voltage; // Part of the input voltage that the fastest speed of the tests needs
	uint32_t seed; // Rotor angle, sensor errors and noise
	const char *package; // Shared library for calibrate
} options_t;

typedef struct {
	const char *stop; // What was wrong, or NULL
	double rms, worst; // Error of the rotor angle in electrical degrees
	double peak; // Largest current over the current limit, without ripple
	double torque; // Over that of the command at the right angle
} result_t;

typedef struct test test_t;
const test_t *test_get(int num); // NULL past the last one
const char *test_name(const test_t *t);
const char *test_help(const test_t *t);
// Runs the test on all motors of the board, with a result for each. A process can only do this once.
void test_run(const test_t *t, const motor_t *m, const options_t *o, result_t *result);
// Changes the configuration as the options say. Exits when they are not valid.
void test_configure(mc_configuration *c, const options_t *o);

#endif /* TESTS_H_ */
