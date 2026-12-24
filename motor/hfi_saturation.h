// SPDX-License-Identifier: GPL-3.0-or-later
// High-frequency injection. A scan of sixteen stator directions finds the
// saliency line and, from the saturation of the iron, which end of it is
// the pole. A square carrier on the estimated pole then tracks it by the
// current that the carrier draws across itself. Load turns the axis of
// largest response away from the pole, so that current is not zero on the
// pole. The calibration measured what it is. All angles are electrical
// radians, currents are phase peaks.
#ifndef HFI_SATURATION_H_
#define HFI_SATURATION_H_

#include <math.h>
#include <stdbool.h>
#include <stdint.h>

#include "hw.h"
#ifdef HW_HAS_PHASE_SHUNTS
#define HFI_SAT_LOW_SIDE 0
#else
#define HFI_SAT_LOW_SIDE 1
#endif

// Tracking gain, and the part of it that is left while the angle error does not stand out of its noise.
#define HFI_SAT_GAIN .30f
#define HFI_SAT_QUIET .08f

// Timer counts at 168 MHz that the shunt amplifiers need to settle.
#define HFI_SAT_SETTLE_TICKS 960U

// Electrical rad/s.
#define HFI_SAT_MAX_SPEED 900.f
#define HFI_SAT_SPEED_TAU .0015f

// Standard deviations by which a scan must know its pole.
#define HFI_SAT_POLE_CONFIDENCE 3.5f

typedef struct {
	float x, y;
} hfi_vec_t;

// Currents that the calibration measures the profile at, at equal steps
// of q current up to its largest, and the terms that it fits to them.
#define HFI_SAT_POINTS 4
#define HFI_SAT_TERMS 2
// Largest d current as a fraction of the q current.
#define HFI_SAT_BIAS_MAX 1.5f
// Negative d current is for rotors with much reluctance torque. Their saliency turns with the load, and a
// carrier that turns with it by this angle at the largest q current of the profile keeps the response strong.
#define HFI_SAT_TILT .5f

// Turn of the rotor in a period for the modulation, and for the q current at the start and at the end of it.
typedef struct {
	float mod, start, end;
} hfi_turn_t;

// Result of the free-shaft test. Keep the current with the profile.
typedef struct {
	bool invert; // A d pulse toward the pole draws less current than one away from it
	float bias; // d current per unit of q current that keeps the saliency under load
	float load; // Largest current under load that was measured
	// What a carrier on the pole draws across itself, per unit of what it
	// draws along itself, is x (cross[0] + cross[1] x) with the q current
	// at x parts of that current. It is odd in the q current.
	float cross[HFI_SAT_TERMS];
	// What the slots of the stator add to it without load, as the sine of
	// six times the angle of the rotor
	float slot;
	float floor; // Least d current, as a part of load
} hfi_cal_t;

typedef struct {
	// Current-loop interval, calibration current and motor measurements.
	float dt, current, ld, lq, flux, resistance;
	// Scan volts, carrier amps and tracking gain. See hfi_sat_defaults.
	float startup, run, gain;
	// Dead time as a part of the period, and one over the phase current
	// that moves the charge of its node in that time.
	float dead, hold_inv;
	float trust; // How far the back-EMF tells the motion of the rotor, from 0 to 1
	hfi_turn_t turns; // At the present currents, see hfi_foc_slow
	float idle, peak; // Size of the carrier without load, and with the full gain
	uint8_t width; // PWM periods in half a scan pulse
	bool low_side;
} hfi_settings_t;

static inline bool hfi_sat_low_side(const hfi_settings_t *c) {
#ifdef HFI_SAT_LOW_SIDE
	(void)c;
	return HFI_SAT_LOW_SIDE;
#else
	return c->low_side;
#endif
}

// Keep the live states together for hfi_sat_active().
typedef enum {
	HFI_ACQUIRING,
	HFI_TRACKING,
	HFI_INCONCLUSIVE,
	HFI_NO_ROOM,
	HFI_NO_RESPONSE,
	HFI_BAD_CONFIG
} hfi_status_t;

typedef struct {
	uint8_t status;
	int8_t sign, prev; // Carrier polarity of this V0 and the one before it
	uint8_t skip; // Estimates until the history holds real currents
	bool armed;
	uint8_t sweeps, sweep;
	uint16_t pos, miss;
	uint16_t hold; // Estimates that only settle the carrier level
	bool polar; // The angle of the scan is that of the pole vector
	uint32_t noise;
	hfi_cal_t cal;
	float angle, speed;
	hfi_vec_t current; // Carrier removed, for the current controller
	hfi_vec_t axis;
	// Tracking history and scan accumulators are used in disjoint states (HFI_TRACKING vs HFI_ACQUIRING).
	union {
		struct {
			// The last sample, its change from the one before, and the carrier
			// flux between them. Flux steps of the half period in progress (b) and of the next
			// two (a, next), in units of the carrier flux, for the sample at V7.
			hfi_vec_t last, di, inc, a, b, next;
		};
		struct {
			hfi_vec_t zero, first, part;
			hfi_vec_t polev; // Sum of the pole vectors of the sweeps, and of their squares
			float polev_sq;
		};
	};
	float ripple; // Carrier current along axis
	float dead; // A twelfth of the carrier flux that a phase loses in the dead time
	float volts; // Carrier volts
	float level, amps_inv, kp, ki, gain;
	float err, err_abs, boost; // Means of the angle error and of its size, and the gain from quiet (0) to full (1)
	float err_step, slow_step, boost_rate; // Steps of their filters
	// The motion that the back-EMF shows. A turn is the angle in one period.
	hfi_vec_t past; // Modulation of the period before the last
	bool known; // current had no carrier at the last V0
	float turn; // In the last period
	float w_emf, w_off; // Speed from the back-EMF, and what the carrier corrects it by
	float need; // Size of the carrier that the noise asks for
	float size, kp_now, ki_now; // Size of the carrier, and the gains that go with it
	float scale; // One over the saliency and the carrier current
	float most; // Largest angle error of one estimate
	float sum_err, sum_abs, sum_weight; // Of the estimates since hfi_sat_errors
	float emf_step; // Of w_emf, for the turn
	float env, goal; // Slow random change of it without a random polarity
	float bias; // d current per unit of q current
	float q_inv; // One over the largest q current of the profile
	float cross; // The profile at the present current
	hfi_vec_t wave, old; // Carrier of the last period and of the one before
	// Scan results. The pole terms are relative to axis.
	float saliency, snr, response, pole, pole_sq;
	float share; // Share of the scan voltage in use
	hfi_vec_t sum[3];
} hfi_sat_t;

// The current limit applies to both currents. The largest q current of
// the profile over cal.load, with the d current that goes with it.
static inline float hfi_sat_span(float bias, float floor) {
	float sloped = 1.f / sqrtf(1.f + bias * bias), flat = sqrtf(1.f - floor * floor);
	return sloped < flat ? sloped : flat;
}

// A terminal status latches until the next start.
static inline __attribute__((always_inline)) bool hfi_sat_active(const hfi_sat_t *s) {
	return s->status <= HFI_TRACKING;
}

bool hfi_sat_valid(const hfi_settings_t *cfg, hfi_cal_t cal);

// Commission with the available phase current and pulse voltage.
float hfi_sat_reference(const hfi_settings_t *c, float limit, float volts);

// Independent measurements of a round rotor can disagree in the last
// percent. Let the scan decide the axis in that case.
static inline void hfi_sat_normalize_axes(float *ld, float *lq) {
	if (*ld > *lq && *ld <= 1.01f * *lq) {
		*ld = *lq = .5f * (*ld + *lq);
	}
}

// Pulse levels for the motor measurements.
void hfi_sat_defaults(hfi_settings_t *c, float bus);

// The size of the carrier and the gains of the tracking, for the q current, the noise of the current and the
// errors of the angle. At 1 kHz, in this order.
void hfi_sat_level(hfi_sat_t *s, const hfi_settings_t *c, float bus);
void hfi_sat_errors(hfi_sat_t *s, const hfi_settings_t *c, float dt);
void hfi_sat_gains(hfi_sat_t *s, const hfi_settings_t *c, float q);

// Start with a scan of the stationary rotor, or from a known angle and speed.
void hfi_sat_init(hfi_sat_t *s, const hfi_settings_t *c, hfi_cal_t cal);
void hfi_sat_seed(hfi_sat_t *s, const hfi_settings_t *c, hfi_cal_t cal, float angle, float speed);

// The Clarke transform of three phase currents
static inline hfi_vec_t hfi_sat_clarke(float a, float b, float c) {
	return (hfi_vec_t){(2.f * a - b - c) * (1.f / 3.f), (b - c) * .57735027f};
}

// At V0 pass the shunt currents as hfi_sat_clarke gives them, and the modulation of the last period without
// the carrier and the dead time. Then run the current controller on s->current and s->angle and ask for the
// voltages of the next two half periods. Phase shunts also pass the V7 sample. On false the status is terminal.
bool hfi_sat_v0(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t i, hfi_vec_t mod);
void hfi_sat_v7(hfi_sat_t *s, const hfi_settings_t *c, const float abc[3]);

// Add the carrier to the fundamental modulation (bx, by). room is the
// voltage left for it, norm converts volts to modulation and (cs, sn) is the
// unit vector of s->angle.
bool hfi_sat_pulse_mod(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t *up, hfi_vec_t *down,
		float room, float norm, float bx, float by, float cs, float sn);

#endif
