// SPDX-License-Identifier: GPL-3.0-or-later
// Bridge between the injection estimator and normal FOC in V0 mode.
#ifndef HFI_FOC_H_
#define HFI_FOC_H_

#include "foc_math.h"
#include "hfi_saturation.h"

// Only an immediate PWM restart can need extra undriven samples.
#define HFI_COAST_TIME .005f

// Undriven time after which the filtered terminal voltage also tells how a slow rotor turns.
// Until then a restart goes on from the last angle and speed.
#define HFI_COAST_SLOW .02f

// Electrical rad/s above which HFI always hands over to the observer.
#define HFI_FOC_HANDOVER_LIMIT 400.f

// Maximum PWM frequency supported for LC-HFI (40 kHz on both single and dual controllers).
#define HFI_FOC_MAX_KHZ 40

typedef struct {
	bool injecting, observer, locked, scanned, transfer;
	uint16_t rising; // Periods left for it to rise before the estimate goes on
	bool still; // Started with a scan, at rest
	bool over; // A scan sample above the absolute current limit
	hfi_settings_t cfg;
	hfi_vec_t next; // V7 preload while injecting
	hfi_vec_t lag, terminal[3]; // Terminal voltages while coasting
	float coast_time, coast_turn;
	float duty_max; // Duty cycle that leaves room for the carrier
	float ceiling_s3, crossover, r_inv_pm, mod_mag;
	float least; // d current that stays without q current
	float slot; // From the configuration, where that in sat has a limit
	float span; // Part of the current limit that the q current can have beside its d current
	float step; // Amps in one step of the current measurement
	hfi_sat_t sat;
} hfi_foc_t;

// Bidirectional calibration needs room under both signed phase limits.
float hfi_foc_current_limit(const volatile mc_configuration *c);
// Motor type, sampling, switching frequency and detected motor
// parameters that the estimator and its current loop are qualified for.
bool hfi_foc_supported(const volatile mc_configuration *c, float rate);
// A stored profile whose reference current resolves on the shunts
// (amps per ADC count) and fits within the absolute phase limit.
bool hfi_foc_has_profile(const volatile mc_configuration *c, float amps_per_count);
// Checked when the sensor mode is written, not when the motor fails to start.
// Other motor types keep the HFI settings unused.
bool hfi_foc_config_ok(const volatile mc_configuration *c, float amps_per_count);

// After foc_precalc_values. False means the running carrier must stop.
bool hfi_foc_reconfigure(hfi_foc_t *h, const motor_all_state_t *m);
void hfi_foc_reset(hfi_foc_t *h);
void hfi_foc_slow(hfi_foc_t *h, const motor_all_state_t *m, float dt);
void hfi_foc_stop(hfi_foc_t *h, motor_all_state_t *m);
bool hfi_foc_catch_rotor(const hfi_foc_t *h, motor_all_state_t *m);
void hfi_foc_coast(hfi_foc_t *h, const motor_all_state_t *m);
// At V7 while the observer has the angle. Returns to injection at low speed.
bool hfi_foc_reenter(hfi_foc_t *h, motor_all_state_t *m);
// At V0, before the observer and the Park transform.
// i is the Clarke transform of the shunt currents, see hfi_sat_clarke.
bool hfi_foc_sample_xy(hfi_foc_t *h, motor_all_state_t *m, float ix, float iy);
static inline bool hfi_foc_sample(hfi_foc_t *h, motor_all_state_t *m, hfi_vec_t i) {
	return hfi_foc_sample_xy(h, m, i.x, i.y);
}
void hfi_foc_limits(hfi_foc_t *h, motor_all_state_t *m, float *id, float *iq);
bool hfi_foc_voltage_v0(hfi_foc_t *h, motor_all_state_t *m, float norm, uint32_t duty[3]);
void hfi_foc_voltage_v7(hfi_foc_t *h, motor_all_state_t *m, uint32_t duty[3]);
bool hfi_foc_voltage_v0_mod(hfi_foc_t *h, motor_all_state_t *m, float norm, hfi_vec_t *mod);
// After the V7 compare write. abc is NULL on low-side shunts.
void hfi_foc_seven(hfi_foc_t *h, motor_all_state_t *m, const float abc[3]);

#endif
