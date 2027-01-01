/*
	Copyright 2026 Lukas Hrazky

	This file is part of the VESC firmware.

	The VESC firmware is free software: you can redistribute it and/or modify
	it under the terms of the GNU General Public License as published by
	the Free Software Foundation, either version 3 of the License, or
	(at your option) any later version.

	The VESC firmware is distributed in the hope that it will be useful,
	but WITHOUT ANY WARRANTY; without even the implied warranty of
	MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
	GNU General Public License for more details.

	You should have received a copy of the GNU General Public License
	along with this program.  If not, see <http://www.gnu.org/licenses/>.
	*/

#ifndef IRQ_HANDLERS_H_
#define IRQ_HANDLERS_H_

#include "stm32f4xx_conf.h"

// Enables the shared GPIO EXTI vectors (lines 5-15) at a kernel-safe priority.
// The vectors are never disabled. EXTI sources arm/disarm only their own line,
// so several sources can share a vector without racing over its enable state.
void irq_handlers_init(void);

// The bridge keeps the last duty cycle when the motor control interrupt gets stuck, e.g. in the
// callback of a package, and the watchdog takes too long to save the MOSFETs. TIM7 stops the motor
// and resets the MCU when the interrupt runs for longer than this. Timers start and stop freely,
// unlike the WWDG, which would reset the MCU during flash writes.
#define IRQ_DEADLINE_US		200

static inline void irq_deadline_start(void) {
	TIM7->CNT = 0;
	TIM7->CR1 = TIM_CR1_URS | TIM_CR1_CEN;
}

static inline void irq_deadline_stop(void) {
	TIM7->CR1 = TIM_CR1_URS;
}

#endif /* IRQ_HANDLERS_H_ */
