// Included before every firmware file. Sets the board, and drops the attributes that
// place code and data in the memory of the microcontroller.
#ifndef TARGET_H_
#define TARGET_H_

#define SYSTEM_CORE_CLOCK	168000000

#define section(name)
#define optimize(...)
#define noipa				noinline

#ifdef __APPLE__
#include <math.h>
#define sincosf				__sincosf
#endif

// The shunts and the voltage dividers fit the motor, see sim_attach
#ifndef BOARD_VALUES
extern double sim_shunt[2], sim_vin_r1;
#define CURRENT_SHUNT_RES	sim_shunt[0]
#define VIN_R1				sim_vin_r1
#endif

#endif /* TARGET_H_ */
