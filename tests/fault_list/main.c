// Tests the fault list with more faults than it has room for
#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef int mc_fault_code;
#define FAULT_CODE_NONE 0

typedef struct {
	int motor;
	mc_fault_code fault;
	float current, current_filtered, voltage, duty, rpm, temperature;
	int tacho, cycles_running;
	const char *info_str;
	int info_argn;
	float info_args[2];
} fault_data;

#include "list.inc"

static char output[100000];

static void commands_printf(const char *format, ...) {
	size_t len = strlen(output);
	va_list args;
	va_start(args, format);
	vsnprintf(output + len, sizeof(output) - len, format, args);
	va_end(args);
	strcat(output, "\n");
}

static mc_fault_code mc_interface_get_fault(void) {
	return FAULT_CODE_NONE;
}

static const char *mc_interface_fault_to_string(mc_fault_code fault) {
	static char str[20];
	snprintf(str, sizeof(str), "CODE_%d", fault);
	return str;
}

static void faults_command(void) {
	output[0] = 0;
#include "command.inc"
}

int main(void) {
	bool ok = terminal_get_first_fault() == FAULT_CODE_NONE;
	faults_command();
	ok = ok && strstr(output, "No faults registered");

	for (int cnt = 1;cnt <= 3 * FAULT_VEC_LEN + 1;cnt++) {
		// Each fault has its number as the code and the tachometer
		fault_data data = {.fault = cnt, .tacho = cnt};
		terminal_add_fault_data(&data);
		faults_command();

		// The last FAULT_VEC_LEN faults, oldest first
		int next = cnt > FAULT_VEC_LEN ? cnt - FAULT_VEC_LEN + 1 : 1;
		bool good = terminal_get_first_fault() == 1;
		for (char *pos = output;(pos = strstr(pos, "Fault            : "));pos++) {
			int fault = 0, tacho = 0;
			sscanf(pos, "Fault            : CODE_%d", &fault);
			sscanf(strstr(pos, "Tacho"), "Tacho            : %d", &tacho);
			good = good && fault == next && tacho == next;
			next++;
		}
		good = good && next == cnt + 1;

		if (!good) {
			printf("Wrong list after %d faults\n", cnt);
			ok = false;
		}
	}

	printf(ok ? "Fault list ok\n" : "Fault list failed\n");
	return ok ? 0 : 1;
}
