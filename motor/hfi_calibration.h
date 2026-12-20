// SPDX-License-Identifier: GPL-3.0-or-later
// Free-shaft commissioning. The caller owns the bridge and all protection.
// Only the drive callback may advance the estimator. It must have stopped
// updating the state when it returns, including on an abort.
#ifndef HFI_CALIBRATION_H_
#define HFI_CALIBRATION_H_

#include "hfi_saturation.h"

// FORCE is the idle drive of the flux measurement. PROBE runs the
// estimator and, once it follows the rotor, holds id and iq along its
// angle. OPEN holds the angle that the estimator has and follows id and
// iq within a few periods, up to the calibration current.
typedef enum {
	HFI_FORCE,
	HFI_PROBE,
	HFI_OPEN,
	HFI_END
} hfi_drive_mode_t;

typedef struct {
	hfi_drive_mode_t mode;
	float angle, id, iq;
	float volts; // Most that HFI_OPEN uses for these currents
} hfi_drive_t;

typedef struct hfi_fixture hfi_fixture_t;
// At k=0 supply the first command. After each V7 return the next
// command, or HFI_END to end the sequence.
typedef hfi_drive_t (*hfi_step_t)(hfi_fixture_t *drive, void *pattern, int k);

struct hfi_fixture {
	hfi_sat_t *state;
	const hfi_settings_t *cfg;
	float bus;
	float load; // Largest current for the measurement under load
	float volts; // Voltage that drives that current, without the carrier
	float carrier; // Voltage that this leaves the carrier
	void *context;
	int8_t prefer; // How the scans of this calibration find the rotor
	// Execute one complete sequence. The caller owns the pattern until
	// return. Stop advancing the step on HFI_END or on abort, and
	// quiesce the ADC before returning.
	bool (*execute)(hfi_fixture_t *drive, hfi_step_t step, void *pattern);
};

typedef enum {
	HFI_CAL_OK,
	HFI_CAL_ABORTED,
	HFI_CAL_WEAK,
	HFI_CAL_MOTION,
	HFI_CAL_AMBIGUOUS,
	HFI_CAL_FIT,
	HFI_CAL_UNSUPPORTED
} hfi_cal_result_t;

hfi_cal_result_t hfi_calibrate(hfi_fixture_t *drive, hfi_cal_t *result);

// CCM for the flux and the HFI load calibrations, which never run together
extern uint32_t foc_cal_scratch[85];

#endif
