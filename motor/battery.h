// SPDX-License-Identifier: GPL-3.0-or-later
#ifndef BATTERY_H_
#define BATTERY_H_

#include "datatypes.h"

#define BATTERY_STATES		(BATTERY_BANDS + 3)

typedef struct {
	// The settings that this belongs to
	BATTERY_TYPE type;
	int cells;
	float ah;
	// The filter, see battery.c
	float x[BATTERY_STATES];
	float p[BATTERY_STATES];
	float slow; // Current behind the slow part of the voltage drop
	float full; // Voltage at rest that is shown as full
	float loss; // Average voltage drop over the resistance while charge is taken
	float start; // Voltage at rest from which the charge is counted
	float taken; // and the charge that was taken since
	float rest; // Time at rest, s
	bool learned; // Something is known of the battery that is worth keeping
	// The result
	float level; // 0 to 1
	float wh_left;
} battery_t;

void battery_init(battery_t *b, BATTERY_TYPE type, int cells, float ah, float v, const backup_battery_t *kept);
void battery_update(battery_t *b, float v, float current, float v_empty, float dt);
void battery_keep(const battery_t *b, backup_battery_t *kept);

#endif /* BATTERY_H_ */
