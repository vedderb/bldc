// Threads in simulated time. Each firmware thread is a coroutine that runs until it
// sleeps. The test itself is the main thread, and the time passes while it sleeps, so
// the blocking functions of the firmware can be called from a test as they are.
#define _XOPEN_SOURCE 700
#ifdef __APPLE__
#define _DARWIN_C_SOURCE
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
#endif
#include "ch.h"
#include "sim.h"
#include <stdio.h>
#include <stdlib.h>
#include <ucontext.h>

#define MAX_TASKS	24
#define STACK_SIZE	(256 * 1024)

typedef struct {
	thread_t thread; // First, as a thread_t is cast to its task
	ucontext_t context;
	tfunc_t f;
	void *arg;
	double wake; // In ticks
	eventmask_t pending, wait;
	bool terminate, done;
} task_t;

static task_t m_tasks[MAX_TASKS] = {{.thread = {.motor_selected = 1}}};
static int m_task_num = 1;
static task_t *m_now = m_tasks;

static bool ready(const task_t *t) {
	if (t->done) {
		return false;
	}
	return t->wait ? (t->pending & t->wait) != 0 : sim_time() * CH_CFG_ST_FREQUENCY >= t->wake;
}

void rtos_poll(void) {
	if (m_now != m_tasks) {
		return;
	}

	for (int i = 1; i < m_task_num; i++) {
		if (ready(&m_tasks[i])) {
			m_now = &m_tasks[i];
			swapcontext(&m_tasks[0].context, &m_now->context);
			m_now = m_tasks;
		}
	}
}

static void yield(void) {
	swapcontext(&m_now->context, &m_tasks[0].context);
}

static void entry(void) {
	m_now->f(m_now->arg);
	m_now->done = true;
	yield();
}

thread_t *chThdCreateStatic(void *wsp, size_t size, tprio_t prio, tfunc_t f, void *arg) {
	(void)wsp; (void)size; (void)prio;

	if (m_task_num == MAX_TASKS) {
		fprintf(stderr, "Too many threads\n");
		exit(1);
	}

	task_t *t = &m_tasks[m_task_num++];
	*t = (task_t){.thread = {.motor_selected = 1}, .f = f, .arg = arg, .wake = chVTGetSystemTimeX()};
	getcontext(&t->context);
	t->context.uc_stack.ss_sp = malloc(STACK_SIZE);
	t->context.uc_stack.ss_size = STACK_SIZE;
	makecontext(&t->context, entry, 0);
	return &t->thread;
}

thread_t *chThdGetSelfX(void) {
	return &m_now->thread;
}

systime_t chVTGetSystemTimeX(void) {
	return (systime_t)(sim_time() * CH_CFG_ST_FREQUENCY);
}

void chThdSleep(systime_t ticks) {
	if (m_now == m_tasks) {
		sim_run((double)ticks / CH_CFG_ST_FREQUENCY);
	} else {
		// The work of the thread takes no time in the simulator. With --sim work it sleeps longer instead.
		const double work = sim_effects.work * 1e-3 * CH_CFG_ST_FREQUENCY;
		m_now->wake = (work > 0. ? sim_time() * CH_CFG_ST_FREQUENCY : chVTGetSystemTimeX()) + work + ticks;
		yield();
	}
}

void chThdTerminate(thread_t *tp) {
	((task_t *)tp)->terminate = true;
}

bool chThdShouldTerminateX(void) {
	return m_now->terminate;
}

msg_t chThdWait(thread_t *tp) {
	while (!((task_t *)tp)->done) {
		chThdSleep(1);
	}
	return 0;
}

void chEvtSignal(thread_t *tp, eventmask_t events) {
	((task_t *)tp)->pending |= events;
}

void chEvtSignalI(thread_t *tp, eventmask_t events) {
	chEvtSignal(tp, events);
}

eventmask_t chEvtWaitAny(eventmask_t events) {
	m_now->wait = events;
	if (!(m_now->pending & events)) {
		yield();
	}
	eventmask_t res = m_now->pending & events;
	m_now->pending &= ~events;
	m_now->wait = 0;
	return res;
}
