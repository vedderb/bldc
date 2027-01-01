// The firmware on a simulated board with simulated motors.
#ifndef SIM_H_
#define SIM_H_

#include "board.h"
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
	double volt_gain[3]; // Errors of the dividers at the phases
} drive_t;

// What is different from an ideal board and a cold motor, see m_effects in sim.c
typedef struct {
	double sag, cable, capacitors, esr;
	double volt_error, volt_noise, current_error, current_noise;
	double winding, magnets;
	double work;
} sim_effects_t;

extern drive_t sim_drive[SIM_MOTORS];
// The configurations that the firmware loads when it boots
extern mc_configuration sim_config[SIM_MOTORS];
// Runs after each interrupt, with the state of the motor at its current samples. v0 is set when
// they were in the zero vector V0.
extern void (*sim_monitor)(int motor, bool v0);

extern sim_effects_t sim_effects;
bool sim_set(const char *name, double value); // False when it is not valid
void sim_print_effects(void);
// Supply voltage while each motor draws this current from it
double sim_supply_voltage(double current);

// The board as it is built, or NULL for one that fits the motor
extern const board_t *sim_board;
// Resistance of a phase of it, over that of a board that fits the motor
double sim_resistance(const motor_t *m);

extern bool sim_verbose; // Print the messages of the firmware

// Sets the motor, and the shunts and voltage dividers of the board to a range that fits it.
// The noise and the errors of the sensors follow from the seed. Call before sim_boot.
void sim_attach(int motor, const motor_t *m, double angle, uint32_t seed);
void sim_boot(void);
// Writes the signals of the first motor to a CSV file, one row for each V0 sample
void sim_trace(const char *path);
void sim_run(double seconds);
double sim_time(void);

void rtos_poll(void);

#endif /* SIM_H_ */
