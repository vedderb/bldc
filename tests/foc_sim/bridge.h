// Three half bridges with dead time, output capacitance and diodes, and their current sensing.
#ifndef BRIDGE_H_
#define BRIDGE_H_

#include "motor.h"
#include <stdint.h>

typedef struct {
	// Power stage
	double bus; // Supply voltage without the current of this bridge
	double esr; // Resistance of the capacitors, which takes it down with the current
	double dead; // Dead time, s
	double diode; // Forward voltage
	double charge; // Coulomb that a phase node takes to move over the bus voltage

	// Current sensing
	bool low_side; // The shunts are below the low side MOSFETs, otherwise in the phases
	double filter; // Time constant of the amplifiers
	double amps_per_count;
	double noise; // RMS, in A
	double gain[3], offset[3]; // Errors, relative and in A

	// State
	bool enabled; // PWM, or all low sides on when brake is set. Otherwise all switches are off.
	bool brake;
	double common; // Voltage of all phases over the bus voltage while only one switches
	bool high[3];
	double blank[3]; // Rest of the dead time
	double node[3]; // Voltage of the nodes over the bus voltage
	double sensed[3]; // Amplifier outputs, in A
	bool open; // No current flows
	double terminal[3]; // Terminal voltages, averaged over the last period
	double drawn, out; // Coulomb from the supply in this part of the period, and amps in the last one
	uint32_t random;
} bridge_t;

// The low side is on from the compare on when the timer counts up, and until the compare from
// the top when it counts down. Runs the part from t0 to t1 of a half period of period seconds.
void bridge_run(bridge_t *b, shaft_t *s, const uint32_t compare[3], uint32_t top, bool up,
		double period, double t0, double t1);
// One ADC sample of the phase currents, in counts from the middle
void bridge_sample(bridge_t *b, double counts[3]);
double random_uniform(uint32_t *state); // -1 to 1
double random_normal(uint32_t *state);

#endif /* BRIDGE_H_ */
