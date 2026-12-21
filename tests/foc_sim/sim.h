// The firmware on a simulated board with simulated motors.
#ifndef SIM_H_
#define SIM_H_

#include "bridge.h"
#include "motor.h"
#include "datatypes.h"
#include "hw.h"

#ifdef HW_HAS_DUAL_MOTORS
#define SIM_MOTORS		2
#else
#define SIM_MOTORS		1
#endif

typedef struct {
	bridge_t bridge;
	shaft_t shaft;
} drive_t;

extern drive_t sim_drive[SIM_MOTORS];
// The configurations that the firmware loads when it boots
extern mc_configuration sim_config[SIM_MOTORS];
// Runs after each interrupt, with the state of the motor at its current samples. v0 is set when
// they were in the zero vector V0.
extern void (*sim_monitor)(int motor, bool v0);

extern bool sim_verbose; // Print the messages of the firmware

// Sets the motor, and the shunts and voltage dividers of the board to a range that fits it.
// The noise and the errors of the current sensors follow from the seed. Call before sim_boot.
void sim_attach(int motor, const motor_t *m, double angle, uint32_t seed);
void sim_boot(void);
// Writes the signals of the first motor to a CSV file, one row for each V0 sample
void sim_trace(const char *path);
void sim_run(double seconds);
double sim_time(void);

void rtos_poll(void);

#endif /* SIM_H_ */
