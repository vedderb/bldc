// Breaks the motor control interrupt on purpose from the PWM callback. See main.lisp.
#include "vesc_c_if.h"

HEADER

#define TICKS_PER_US	14 // Of timer_time_now

typedef enum {
	ACTION_NONE = 0,
	ACTION_BUSY,
	ACTION_CRASH,
	ACTION_OVERFLOW
} action_t;

typedef struct {
	volatile action_t action;
	volatile uint32_t us;
} data;

// The depth must not be read back from the stack, as the chip does not fault right below the RAM
static int __attribute__((noinline)) overflow(int depth) {
	volatile int fill[16];
	fill[0] = depth;
	return depth < 0 ? 0 : overflow(depth + 1) + fill[0];
}

static void pwm_cb(void) {
	data *d = (data*)ARG;
	const action_t action = d->action;
	if (action == ACTION_NONE) {
		return;
	}

	d->action = ACTION_NONE;
	VESC_IF->io_write(VESC_PIN_PPM, 1);

	if (action == ACTION_BUSY) {
		const uint32_t start = VESC_IF->timer_time_now();
		while (VESC_IF->timer_time_now() - start < d->us * TICKS_PER_US);
	} else if (action == ACTION_CRASH) {
		*(volatile uint32_t*)0xD0000000;
	} else {
		overflow(0);
	}

	VESC_IF->io_write(VESC_PIN_PPM, 0);
}

static lbm_value start(action_t action, uint32_t us) {
	data *d = (data*)ARG;
	d->us = us;
	d->action = action;
	return VESC_IF->lbm_enc_sym_true;
}

static lbm_value ext_busy(lbm_value *args, lbm_uint argn) {
	if (argn != 1 || !VESC_IF->lbm_is_number(args[0])) {
		return VESC_IF->lbm_enc_sym_terror;
	}
	return start(ACTION_BUSY, VESC_IF->lbm_dec_as_u32(args[0]));
}

static lbm_value ext_crash(lbm_value *args, lbm_uint argn) {
	(void)args; (void)argn;
	return start(ACTION_CRASH, 0);
}

static lbm_value ext_overflow(lbm_value *args, lbm_uint argn) {
	(void)args; (void)argn;
	return start(ACTION_OVERFLOW, 0);
}

static void stop(void *arg) {
	VESC_IF->mc_set_pwm_callback(0);
	VESC_IF->free(arg);
}

INIT_FUN(lib_info *info) {
	INIT_START

	data *d = VESC_IF->malloc(sizeof(data));
	if (!d) {
		return false;
	}
	*d = (data){0};

	info->stop_fun = stop;
	info->arg = d;

	VESC_IF->io_set_mode(VESC_PIN_PPM, VESC_PIN_MODE_OUTPUT);
	VESC_IF->io_write(VESC_PIN_PPM, 0);

	VESC_IF->lbm_add_extension("ext-busy", ext_busy);
	VESC_IF->lbm_add_extension("ext-crash", ext_crash);
	VESC_IF->lbm_add_extension("ext-overflow", ext_overflow);
	VESC_IF->mc_set_pwm_callback(pwm_cb);

	return true;
}
