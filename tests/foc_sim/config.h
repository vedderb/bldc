// Motor configurations for the simulated boards.
#ifndef CONFIG_H_
#define CONFIG_H_

#include "motor.h"
#include "datatypes.h"

// The defaults of the board, with voltage limits that fit the supply of the motor
void config_board(mc_configuration *c, const motor_t *m);
// The same with the values of the motor and limits that fit it
void config_motor(mc_configuration *c, const motor_t *m);
// What was measured on the motor, from the calibration file of the board. Returns false when
// LC-HFI has not been calibrated for the motor.
bool config_calibration(mc_configuration *c, const motor_t *m);
// Names and values as in the XML files of VESC Tool, so arrays have one name per element, like
// foc_hall_table__0.
bool config_set(mc_configuration *c, const char *name, const char *value);
bool config_get(const mc_configuration *c, const char *name, double *value);
// A motor configuration that VESC Tool has saved. The current offsets are not taken from it.
bool config_load_xml(mc_configuration *c, const char *path);
// Rounds it as the protocol between VESC Tool and the firmware does
void config_transfer(mc_configuration *c);
// Writes it as VESC Tool does, to the motor of this thread
void config_write(mc_configuration *c);

// Columns of the calibration file
extern const char *const config_calibrated[];

#endif /* CONFIG_H_ */
