// Permanent magnet motor with saturation, slotting and eddy currents.
// SI units, electrical angles, phase peak values and phase (not line) impedances.
#ifndef MOTOR_H_
#define MOTOR_H_

#include <stdbool.h>

#define MOTOR_POLES		8 // Largest number of eddy current time constants

typedef struct {
	double x, y;
} vec_t;

// Part of the inductance that only acts slowly: the reluctance is higher by d / ld and
// q / lq until the flux has settled with time constant tau.
typedef struct {
	double tau, d, q;
} eddy_t;

typedef struct {
	const char *name;
	double r, ld, lq, flux; // Inductances without current
	int pairs;
	double inertia;
	double current; // Limit in the tests. The motor wizard gives about this for its size.
	double bus, f_zv; // Supply and foc_f_zv in the tests

	// Magnetics from a map file of a field solution. A rewind of it has turns times the
	// turns of the map.
	const char *map;
	double turns;

	// Without a map: energy polynomial in x = (psi_d - flux) / (ld * norm) and
	// y = psi_q / (lq * norm). It is 0.5 x^2 + rho 0.5 y^2 for a linear motor, with
	// rho = lq / ld. See motor.c
	double norm, x3, xy2, x4, x2y2, y4;
	double flux_cos, flux_sin, slot; // Sixth harmonics of the magnet and the slots

	eddy_t eddy[2]; // Of motors whose map does not have it
} motor_t;

typedef struct motor_map motor_map_t;

typedef struct {
	motor_t m;
	const motor_map_t *map;
	double r; // Resistance now, with that of the bridge
	double demag; // The d current that the magnets have lost

	// State
	vec_t flux; // Stator flux linkage in the stator frame
	double angle, speed;
	vec_t lag[MOTOR_POLES]; // Flux that the eddy currents have not let through yet, dq
	double loop, i_loop; // Flux linkage and current around a delta winding

	// Shaft. A driven shaft has the acceleration accel (electrical), a free one its load.
	bool driven;
	double accel;
	double load, drag, friction; // Nm, Nm per mechanical rad/s, Nm of dry friction

	// From the state
	vec_t dq, i_dq, i; // Flux and current
	double torque;
	bool outside; // The flux left the map
} shaft_t;

// The motors of motors/motors.csv, in its order
int motor_count(void);
motor_t motor_get(int num);
int motor_find(const char *name); // -1 when it is not there

void motor_init(shaft_t *s, const motor_t *m, double angle); // At rest
// Raises the resistance by the part winding, and weakens the magnets by the part magnets. At rest.
void motor_heat(shaft_t *s, double winding, double magnets);
vec_t motor_flux(const shaft_t *s, vec_t i_dq); // At a constant current
// Apply a voltage in the stator frame
void motor_step(shaft_t *s, vec_t v, double dt);
// No current for dt. Returns the voltage at the terminals.
vec_t motor_step_open(shaft_t *s, double dt);

static inline vec_t rotate(vec_t v, double c, double s) {
	return (vec_t){c * v.x - s * v.y, s * v.x + c * v.y};
}

#endif /* MOTOR_H_ */
