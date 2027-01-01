// The device header of the firmware, with the peripherals in host memory.
#include_next "stm32f4xx.h"

#ifndef SIM_PERIPHERALS_
#define SIM_PERIPHERALS_

// APB1, APB2 and AHB1
extern uint32_t sim_peripherals[0x30000 / 4];

#undef PERIPH_BASE
#define PERIPH_BASE		((uintptr_t)sim_peripherals)

#endif /* SIM_PERIPHERALS_ */
