// The part of the ChibiOS API that the motor control code uses. See rtos.c
#ifndef CH_H_
#define CH_H_

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#define CH_CFG_ST_FREQUENCY		10000
#define NORMALPRIO				64
#define HIGHPRIO				127
#define FALSE					0
#define TRUE					1

typedef uint32_t systime_t;
typedef uint32_t eventmask_t;
typedef int32_t msg_t;
typedef uint32_t tprio_t;
typedef uint32_t rtcnt_t;
typedef uint32_t syssts_t;
typedef uint8_t stkalign_t;
typedef void (*tfunc_t)(void *);
typedef struct sim_thread thread_t;
typedef struct { int unused; } mutex_t;
typedef struct { int unused; } semaphore_t;
typedef struct { int unused; } virtual_timer_t;
typedef struct { int unused; } event_source_t;
typedef struct { int unused; } memory_pool_t;

struct sim_thread {
	int motor_selected;
	const char *name;
	stkalign_t *p_stklimit;
};

struct port_intctx {
	uint32_t unused;
};

#define THD_WORKING_AREA(name, size)	stkalign_t name[size]
#define THD_FUNCTION(name, arg)			void name(void *arg)
#define THD_FUNCTION_DECL
#define MUTEX_DECL(name)				mutex_t name
#define MS2ST(ms)						((systime_t)((ms) * (CH_CFG_ST_FREQUENCY / 1000)))
#define US2ST(us)						((systime_t)(((us) + 99) / 100))
#define S2ST(s)							((systime_t)((s) * CH_CFG_ST_FREQUENCY))
#define ST2MS(n)						((n) / (CH_CFG_ST_FREQUENCY / 1000))
#define TIME_INFINITE					((systime_t)-1)
#define EVENT_MASK(n)					((eventmask_t)1 << (n))
#define ALL_EVENTS						((eventmask_t)-1)

#define chSysLock()						((void)0)
#define chSysUnlock()					((void)0)
#define chSysLockFromISR()				((void)0)
#define chSysUnlockFromISR()			((void)0)
#define port_get_irq_status()			((syssts_t)0)
#define port_irq_enabled(sts)			(((void)(sts)), true)
#define chMtxObjectInit(m)				((void)(m))
#define chMtxLock(m)					((void)(m))
#define chMtxUnlock(m)					((void)(m))
#define chRegSetThreadName(n)			(chThdGetSelfX()->name = (n))
#define chThdSleepMilliseconds(ms)		chThdSleep(MS2ST(ms))
#define chThdSleepMicroseconds(us)		chThdSleep(US2ST(us))
#define chThdSleepSeconds(s)			chThdSleep(S2ST(s))
#define chVTTimeElapsedSinceX(start)	((systime_t)(chVTGetSystemTimeX() - (start)))

thread_t *chThdCreateStatic(void *wsp, size_t size, tprio_t prio, tfunc_t f, void *arg);
thread_t *chThdGetSelfX(void);
bool chThdShouldTerminateX(void);
void chThdTerminate(thread_t *tp);
msg_t chThdWait(thread_t *tp);
void chThdSleep(systime_t ticks);
void chEvtSignal(thread_t *tp, eventmask_t events);
void chEvtSignalI(thread_t *tp, eventmask_t events);
eventmask_t chEvtWaitAny(eventmask_t events);
systime_t chVTGetSystemTimeX(void);

#endif /* CH_H_ */
