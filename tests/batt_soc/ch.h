#ifndef CH_H
#define CH_H

#include <stdint.h>

typedef uint32_t systime_t;

typedef struct {
	uint32_t *p_stklimit;
} thread_t;

#endif /* CH_H */
