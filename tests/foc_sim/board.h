// The power stage and the sensors of a board as it is built, for --real.
#ifndef BOARD_H_
#define BOARD_H_

typedef struct {
	double shunt, vin_r1; // Ohm
	double voltage, current; // Limits of the board
	double r; // Of a phase, ohm
	double charge, at; // Coulomb that a phase node takes to move over this voltage
	double c, esr; // Capacitors
	double filter; // Time constant of the current amplifiers, s
} board_t;

// The board that the firmware is built for, with the values of its header and of boards.csv
board_t board_get(void);

#endif /* BOARD_H_ */
