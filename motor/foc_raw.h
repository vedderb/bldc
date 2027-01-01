// SPDX-License-Identifier: GPL-3.0-or-later
// Raw drive of the bridge, for measurements on a motor at rest that a
// package makes, such as the calibrations of LC-HFI and the saturated flux
// observer. A callback in the ADC interrupt of the motor sets the voltage of
// each half period. The firmware ends the drive on a fault, the kill switch,
// the app timeout, a late interrupt, a current or voltage out of its limits,
// or when the thread that started it stops asking for its state.
#ifndef FOC_RAW_H_
#define FOC_RAW_H_

#include <stdbool.h>
#include <stdint.h>

// The same definitions are in lispBM/c_libs/vesc_c_if.h.
typedef struct {
	float dt; // Seconds between two V0 samples
	float ld, lq; // Inductances that the firmware uses
	float amps_per_count; // Resolution of the current samples
	float span; // Largest voltage vector that foc_raw_set takes, over the bus voltage
	uint32_t top; // Timer counts of the PWM period
	uint32_t settle; // Counts that the shunt amplifiers need at each end of a period
	bool phase_shunts; // The currents are also sampled at V7
	bool phase_volts; // The samples have the voltages at the phases
} foc_raw_info_t;

typedef struct {
	const float *currents; // Phase currents in A, NULL at V7 on low-side shunts
	float bus; // Input voltage of this sample
	float v_bus; // Filtered input voltage, which foc_raw_set uses
	float applied[2]; // Alpha and beta volts of the compares in force at this sample
	uint32_t tick; // Samples since the start, even at V0
	bool v7;
	// Alpha and beta volts at the phases, after the bridge, from the phase filters
	float measured[2];
} foc_raw_sample_t;

// The state of the drive, and the codes that end it. The callback returns
// FOC_RAW_RUNNING to go on, or any other code to end the drive with it.
enum {
	FOC_RAW_DONE, // Ended by the callback, or never started
	FOC_RAW_RUNNING,
	FOC_RAW_STOPPED, // foc_raw_stop
	FOC_RAW_NOT_IDLE, // The motor runs or moves, or the bridge is in use
	FOC_RAW_TIMING, // An interrupt came late, or had too little time left
	FOC_RAW_LIMIT, // A current or voltage out of its limits
	FOC_RAW_FAULT, // A fault, the kill switch, the app timeout or a changed motor state
	FOC_RAW_TIMEOUT, // foc_raw_state was not called for FOC_RAW_ALIVE_MS
	FOC_RAW_CONFIG, // The configuration does not allow the drive
	FOC_RAW_USER = 16 // First code of the callback
};

// Flags of foc_raw_set
#define FOC_RAW_EARLY 1 // Shift the edges early, for the settling of low-side shunts
#define FOC_RAW_ZERO 2 // All phases low

#define FOC_RAW_ALIVE_MS 100

typedef int (*foc_raw_cb_t)(void *arg, const foc_raw_sample_t *s);

// The motor of the calling thread. False when it cannot have the drive.
bool foc_raw_info(foc_raw_info_t *info);
// From a thread: take the bridge of the motor of that thread when it is at
// rest and the other motor is off, with current as the largest current of
// the drive. Returns FOC_RAW_RUNNING, or the code of what stopped it. From
// the next V0 sample on cb runs at each V0 and V7 until the drive ends.
// Commands to the motor are locked out until the state that ends it is read.
// Call foc_raw_start, foc_raw_state and foc_raw_stop from the same thread.
int foc_raw_start(foc_raw_cb_t cb, void *arg, float current);
// From the callback: the alpha and beta volts for the next half period. On
// false the drive has ended, and the callback must return at once.
bool foc_raw_set(float alpha, float beta, int flags);
// From the thread, at least every FOC_RAW_ALIVE_MS while the drive runs.
int foc_raw_state(void);
// End the drive. It has left the bridge on return.
void foc_raw_stop(void);

#include "foc_math.h"
// The motor whose bridge the drive owns, otherwise NULL. The ADC interrupt
// passes its V0 and V7 instants to foc_raw_adc. On low-side shunts there is
// no V7 sample.
extern motor_all_state_t *volatile foc_raw_motor;
void foc_raw_adc(bool v7, const float *sample);

// Entry points into mcpwm_foc. The first returns the motor of the calling
// thread, provided that every bridge on the board is idle.
motor_all_state_t *mcpwm_foc_raw_idle(void);
motor_all_state_t *mcpwm_foc_raw_thread_motor(void);
bool mcpwm_foc_raw_release_brake(float current);
// With two motors, the one that shares the interrupt with m.
const motor_all_state_t *mcpwm_foc_raw_peer(const motor_all_state_t *m);
void mcpwm_foc_raw_switch(motor_all_state_t *m, bool run);
void mcpwm_foc_raw_duty(const motor_all_state_t *m, uint32_t a, uint32_t b, uint32_t c);
#ifdef HW_HAS_PHASE_FILTERS
void mcpwm_foc_raw_phase_volts(const motor_all_state_t *m, float *alpha, float *beta);
#endif

#endif
