// Host stand-in for the CMSIS core header.
#ifndef CORE_CM4_H_
#define CORE_CM4_H_

#include <stdint.h>

#define __I		volatile const
#define __O		volatile
#define __IO	volatile

#define __NOP()	((void)0)
#define __DSB()	((void)0)
#define __ISB()	((void)0)
#define __DMB()	((void)0)

typedef struct {
	__IO uint32_t CTRL, CYCCNT;
} DWT_Type;

typedef struct {
	__IO uint32_t DEMCR;
} CoreDebug_Type;

extern DWT_Type sim_dwt;
extern CoreDebug_Type sim_core_debug;

#define DWT							(&sim_dwt)
#define DWT_CTRL_CYCCNTENA_Msk		1u
#define CoreDebug					(&sim_core_debug)
#define CoreDebug_DEMCR_TRCENA_Msk	(1u << 24)

static inline uintptr_t __get_PSP(void) {
	return 0;
}

#endif /* CORE_CM4_H_ */
