// Built with the sources of the package, which are included here to replace its interface to the
// firmware by a table of functions of this machine.
#define IS_VESC_LIB
#include "vesc_c_if.h"
#include "package.h"
#include <stdlib.h>
#include <string.h>

static vesc_c_if m_if;
static void *m_arg;
#undef VESC_IF
#undef HEADER
#undef INIT_FUN
#undef INIT_START
#undef ARG
#define VESC_IF			(&m_if)
#define HEADER
#define INIT_FUN		static bool library_init
#define INIT_START
#define ARG				m_arg
#include "code.c"
#include "raw_drive.c"

// LispBM values are indices of cells, after the symbols
enum { NIL, TRUE, TYPE_ERROR, EVAL_ERROR, FIRST };
#define CELLS			64

static struct {
	bool pair;
	float number;
	lbm_value car, cdr;
} m_cell[CELLS];
static unsigned m_used = FIRST;

static struct {
	const char *name;
	extension_fptr f;
} m_extension[8];
static int m_extensions;

static lbm_value enc_float(float x) {
	m_cell[m_used].pair = false;
	m_cell[m_used].number = x;
	return m_used++;
}

static lbm_value enc_cons(lbm_value car, lbm_value cdr) {
	m_cell[m_used].pair = true;
	m_cell[m_used].car = car;
	m_cell[m_used].cdr = cdr;
	return m_used++;
}

static bool is_number(lbm_value v) {
	return v >= FIRST && v < CELLS && !m_cell[v].pair;
}

static float dec_float(lbm_value v) {
	return is_number(v) ? m_cell[v].number : 0.f;
}

static int32_t dec_i32(lbm_value v) {
	return (int32_t)dec_float(v);
}

static bool add_extension(char *name, extension_fptr f) {
	m_extension[m_extensions].name = name;
	m_extension[m_extensions++].f = f;
	return true;
}

static int error_reason(char *text) {
	(void)text;
	return 1;
}

static const package_host_t *m_host;

static lib_thread spawn(void (*f)(void *arg), size_t stack, const char *name, void *arg) {
	(void)stack;
	(void)name;
	m_host->spawn(f, arg);
	return (lib_thread)&m_host;
}

static void request_terminate(lib_thread thread) {
	(void)thread;
}

static bool should_terminate(void) {
	return false;
}

#define EXPORT			__attribute__((visibility("default")))

EXPORT bool package_open(const package_host_t *host) {
	m_host = host;
	m_if = (vesc_c_if){
			.lbm_add_extension = add_extension,
			.lbm_set_error_reason = error_reason,
			.lbm_cons = enc_cons,
			.lbm_enc_float = enc_float,
			.lbm_dec_as_float = dec_float,
			.lbm_dec_as_i32 = dec_i32,
			.lbm_is_number = is_number,
			.lbm_enc_sym_nil = NIL,
			.lbm_enc_sym_true = TRUE,
			.lbm_enc_sym_terror = TYPE_ERROR,
			.lbm_enc_sym_eerror = EVAL_ERROR,
			.malloc = malloc,
			.free = free,
			.spawn = spawn,
			.request_terminate = request_terminate,
			.should_terminate = should_terminate,
			.sleep_ms = host->sleep_ms,
			.system_time = host->time,
			.mc_get_fault = (void *)host->fault,
			.mc_get_rpm = host->rpm,
			.mc_get_input_voltage_filtered = host->voltage,
			.timeout_reset = host->timeout_reset,
			.timeout_has_timeout = host->has_timeout,
			.foc_raw_info = (void *)host->raw_info,
			.foc_raw_start = (void *)host->raw_start,
			.foc_raw_set = host->raw_set,
			.foc_raw_state = host->raw_state,
			.foc_raw_stop = host->raw_stop,
	};
	lib_info info = {0};
	bool ok = library_init(&info);
	m_arg = info.arg;
	return ok;
}

EXPORT int package_call(const char *name, const float *args, int num, float *res, int max) {
	m_used = FIRST;
	lbm_value v[CELLS];
	for (int i = 0; i < num; i++) {
		v[i] = enc_float(args[i]);
	}
	for (int i = 0; i < m_extensions; i++) {
		if (strcmp(m_extension[i].name, name)) {
			continue;
		}
		lbm_value list = m_extension[i].f(v, num);
		if (list == TRUE) {
			return 0;
		}
		int n = 0;
		while (list >= FIRST && m_cell[list].pair && n < max) {
			res[n++] = dec_float(m_cell[list].car);
			list = m_cell[list].cdr;
		}
		return n ? n : -1;
	}
	return -1;
}
