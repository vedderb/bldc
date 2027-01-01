// Built with BOARD_VALUES, so that target.h leaves the shunts and the voltage dividers of the header alone.
#include "board.h"
#include "table.h"
#include "hw.h"
#include <stdio.h>
#include <stdlib.h>

board_t board_get(void) {
	static const double current[] = {HW_LIM_CURRENT};
	table_t t = table_read("boards.csv", false);
	int row = table_row(&t, BOARD);
	if (!row) {
		fprintf(stderr, "boards.csv does not have the %s\n", BOARD);
		exit(2);
	}
	board_t b = {
			.shunt = CURRENT_SHUNT_RES,
			.vin_r1 = VIN_R1,
			.voltage = MCCONF_L_MAX_VOLTAGE,
			.current = current[1],
			.r = 1e-3 * table_number(&t, row, "mosfet"),
			.charge = 2e-9 * table_number(&t, row, "charge"), // Of both switches
			.at = table_number(&t, row, "at"),
			.c = 1e-6 * table_number(&t, row, "capacitors"),
			.esr = 1e-3 * table_number(&t, row, "esr"),
			.filter = 1e-6 * table_number(&t, row, "filter"),
	};
#ifdef HW_HAS_PHASE_SHUNTS
	b.r += b.shunt;
#else
	b.r += .5 * b.shunt; // While the low side is on
#endif
	return b;
}
