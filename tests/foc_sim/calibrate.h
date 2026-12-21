// Motor detection and calibration as with VESC Tool, on a motor that turns freely.
#ifndef CALIBRATE_H_
#define CALIBRATE_H_

#include "tests.h"

// What was detected on the motor, next to its real values
void detect_header(void);
void detect_run(const motor_t *m, const options_t *o, char *text, size_t size);
// The same and the calibrations of the Saturation Detection package, as a row of the calibration
// file. The package is a shared library, see the Makefile.
void calibrate_header(void);
void calibrate_run(const motor_t *m, const options_t *o, char *text, size_t size);

#endif /* CALIBRATE_H_ */
