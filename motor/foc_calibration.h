// SPDX-License-Identifier: GPL-3.0-or-later
// On-board calibration drive. The standalone estimator has no board state.
#ifndef FOC_CALIBRATION_H_
#define FOC_CALIBRATION_H_

#include "hfi_foc.h"

// Limit of the sum of the three phase currents. 4.5 A is about 56 ADC
// counts on the MK3. Shunts with more amps per count get 48 counts for
// gain mismatch, common-mode pickup and quantization.
static inline float foc_calibration_sum_limit(float amps_per_count) {
	float allowance = 48.f * amps_per_count;
	return allowance > 4.5f ? allowance : 4.5f;
}

typedef void (*hfi_reply_t)(unsigned char *data, unsigned int len);

// Only a true return reserves a job on the blocking thread.
bool foc_calibration_request(const uint8_t *data, unsigned len, hfi_reply_t reply, bool busy);
void foc_calibration_alive(hfi_reply_t reply);
bool foc_calibration_allow(uint8_t id);
void foc_calibration_execute(hfi_reply_t reply);

// The motor whose bridge the calibration drive owns, otherwise NULL. The ADC
// interrupt passes that motor's V0 and V7 instants to foc_calibration_adc. On
// low-side shunts there is no V7 sample.
extern motor_all_state_t *volatile foc_calibration_motor;
void foc_calibration_adc(bool v7, const float *sample);

// Private entry points into mcpwm_foc. The first returns the motor selected
// for the calling thread, provided that every bridge on the board is idle.
motor_all_state_t *mcpwm_foc_hfi_idle(void);
void mcpwm_foc_hfi_release_brake(float current);
// With two motors, the one that shares the interrupt with m.
const motor_all_state_t *mcpwm_foc_hfi_peer(const motor_all_state_t *m);
// A stopped motor does not use its run-time estimator. The calibration
// drive borrows that memory and must reset it before the motor runs again.
hfi_foc_t *mcpwm_foc_hfi_state(const motor_all_state_t *m);
void mcpwm_foc_hfi_switch(motor_all_state_t *m, bool run);
void mcpwm_foc_hfi_pi(motor_all_state_t *m);
void mcpwm_foc_hfi_duty(const motor_all_state_t *m, uint32_t a, uint32_t b, uint32_t c);


#endif
