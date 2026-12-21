// The native library of the Saturation Detection package, as a shared library of this machine.
#ifndef PACKAGE_H_
#define PACKAGE_H_

#include <stdbool.h>
#include <stdint.h>

// What the library uses of the firmware. The types of the raw drive are in motor/foc_raw.h.
typedef struct {
	bool (*raw_info)(void *info);
	int (*raw_start)(void *callback, void *arg, float current);
	bool (*raw_set)(float alpha, float beta, int flags);
	int (*raw_state)(void);
	void (*raw_stop)(void);
	void (*spawn)(void (*f)(void *arg), void *arg);
	void (*sleep_ms)(uint32_t ms);
	float (*time)(void);
	int (*fault)(void);
	float (*rpm)(void);
	float (*voltage)(void);
	void (*timeout_reset)(void);
	bool (*has_timeout)(void);
} package_host_t;

// Symbols of the shared library
typedef bool (*package_open_t)(const package_host_t *host);
// Calls a LispBM extension with numbers. Returns the length of the list of numbers that it
// returns, and -1 for anything else but true.
typedef int (*package_call_t)(const char *name, const float *args, int num, float *res, int max);

#endif /* PACKAGE_H_ */
