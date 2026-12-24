// SPDX-License-Identifier: GPL-3.0-or-later
#include "conf_general.h"
#include "foc_math.h"
#include "hfi_saturation.h"
#include "hfi_math.h"
#include "utils_math.h"
#include <string.h>

// Stator directions in a scan, over a full turn. Opposite directions
// cancel what is odd in the direction of a pulse: the resistive drop, dead
// time and eddy currents would otherwise look like saturation.
#define DIRECTIONS 16
// A start-up scan begins with this share of the scan voltage. The pole
// goes as its square, and most motors resolve it there. The others go on
// with the voltage that should give this margin over the confidence.
#define SCAN_QUIET .35f
#define SCAN_MARGIN 2.f
// The pole must stand this many standard errors clear of zero.
#define POLE_CONFIDENCE HFI_SAT_POLE_CONFIDENCE
// With less saliency than this the pole can be the better angle.
#define POLE_ONLY .06f
#define MIN_SWEEPS 4
#define MAX_SWEEPS 16

// Carrier current over the calibration current, times the saliency, and
// its limits. The carrier is larger where less of it turns with the rotor.
#define RUN .012f
#define RUN_MIN .03f
#define RUN_MAX .08f
// Natural frequency of the angle loop in rad/s at a gain setting of one.
#define LOOP 1500.f
// Largest angle error of one estimate, in radians.
#define ERR_MAX .3f
// Filters of the mean angle error and of its size, in seconds.
#define ERR_TAU .005f
#define SLOW_TAU .1f
// The gain rises where the mean error exceeds this part of its size, and
// is full a thirtieth of a radian above that.
#define ERR_NOISE .25f
#define BOOST 30.f
// Flux steps this many times the carrier's are a change of load.
#define OPEN_STEP 64.f
// How much the slots add to the cross response at the largest q current
// of the profile, a quarter of their turn ahead, for each part at rest.
#define SLOT_LOAD .7f
// The slot term turns six times as fast as the angle. Too much of it
// against the saliency gives the angle loop places of its own to rest
// at, so its size times the gain of the angle error stays below this.
#define SLOT_MAX .123f

static inline hfi_vec_t mul(hfi_vec_t a, hfi_vec_t b) {
	return (hfi_vec_t){a.x * b.x - a.y * b.y, a.x * b.y + a.y * b.x};
}

static inline hfi_vec_t conj_v(hfi_vec_t a) {
	return (hfi_vec_t){a.x, -a.y};
}

static inline float dot(hfi_vec_t a, hfi_vec_t b) {
	return a.x * b.x + a.y * b.y;
}

static inline void accumulate(hfi_vec_t *sum, hfi_vec_t v) {
	sum->x += v.x;
	sum->y += v.y;
}

HFI_COLD_OS static hfi_vec_t unit(float angle) {
	float sn, cs;
	utils_fast_sincos_call(angle, &sn, &cs);
	return (hfi_vec_t){cs, sn};
}

// hfi_sat_init divides by the span of the profile, which is zero at a floor of 1.
HFI_COLD_OS bool hfi_sat_valid(const hfi_settings_t *c, hfi_cal_t cal) {
	return c->dt > 1e-6f && c->dt < .01f && c->current > .01f && c->ld > 1e-9f && c->ld <= c->lq &&
			c->flux > 0.f && c->resistance >= 0.f && c->startup > 0.f && c->run > 0.f && c->gain > 0.f &&
			c->width >= 1 && cal.bias >= 0.f && cal.bias <= HFI_SAT_BIAS_MAX && cal.load >= 0.f &&
			fabsf(cal.floor) < 1.f;
}

// The scan pulses reach half of this current, so keep Ld * I below the
// PM linkage and leave room for the resistive drop.
HFI_COLD_OS float hfi_sat_reference(const hfi_settings_t *c, float limit, float volts) {
	if (!(limit > 0.f && volts > 0.f && c->ld > 0.f && c->dt > 0.f && c->flux > 0.f && c->resistance >= 0.f)) {
		return 0.f;
	}
	float current = min_f(limit, c->flux / c->ld);
	return min_f(current, volts / (c->resistance + .1f * c->ld / c->dt));
}

HFI_COLD_OS void hfi_sat_defaults(hfi_settings_t *c, float bus) {
	hfi_sat_normalize_axes(&c->ld, &c->lq);
	// Scan with half the calibration current. Lengthen the pulses when
	// one PWM period at a third of the bus cannot reach it.
	float full = .5f * c->current * c->ld / c->dt;
	float width = clip_f(full / (.33f * bus), 1.f, 8.f);
	c->width = (uint8_t)(width + .99f);
	c->startup = min_f(full / c->width, .33f * bus);
	// The angle error per amp of noise falls with saliency times carrier.
	c->run = c->current * clip_f(RUN / max_f(1.f - c->ld / c->lq, .02f), RUN_MIN, RUN_MAX);
	c->gain = HFI_SAT_GAIN;
}

HFI_COLD_OS void hfi_sat_init(hfi_sat_t *s, const hfi_settings_t *c, hfi_cal_t cal) {
	memset(s, 0, sizeof(*s));
	s->cal = cal;
	s->noise = 0x9e3779b9u;
	s->sweeps = MIN_SWEEPS;
	s->share = SCAN_QUIET;
	// Begin in the idle interval that precedes a sweep.
	s->pos = DIRECTIONS * 2u * c->width;
	// The carrier flux is F at V0 and -F at the V7 after it, one tone at
	// the PWM frequency. Where that is within hearing, or V7 has no sample
	// to tell the carrier from the load current, choose the polarity of
	// each period at random. That leaves noise around the PWM frequency.
	s->random = hfi_sat_low_side(c) || c->dt > 1.f / 18000.f;
	// Mean weight of a sample in hfi_sat_v0.
	float weight = s->random ? .5f : 1.f;
	s->amps_inv = 4.f * c->ld / c->dt;
	s->level = c->run;
	s->ripple = c->run;
	hfi_sat_set_volts(s, c->run * s->amps_inv);
	s->gain = 1.f / max_f(1.f - c->ld / c->lq, .04f);
	// The current limit applies to both currents, so the largest q
	// current is smaller with a bias. The points span what is left.
	s->bias = cal.bias;
	s->q_inv = cal.load > 0.f ? 1.f / (cal.load * hfi_sat_span(cal.bias, cal.floor)) : 0.f;
	s->cal.slot = clamp_abs_f(cal.slot, SLOT_MAX / s->gain);
	float wn = LOOP * c->gain;
	s->kp = 2.f * wn * c->dt / weight;
	s->ki = wn * wn * c->dt / weight;
	s->boost = 1.f;
	s->err_step = c->dt * (1.f / ERR_TAU);
	s->slow_step = c->dt * (1.f / SLOW_TAU);
}

HFI_COLD_OS void hfi_sat_seed(hfi_sat_t *s, const hfi_settings_t *c, hfi_cal_t cal, float angle, float speed) {
	hfi_sat_init(s, c, cal);
	// A turning motor distorts the carrier. Start above the level and
	// let the regulator come down.
	hfi_sat_set_volts(s, 1.5f * s->volts);
	s->angle = angle;
	s->speed = speed;
	s->axis = unit(angle);
	s->skip = 2;
	s->status = HFI_TRACKING;
}

static inline __attribute__((always_inline)) uint32_t shuffle(uint32_t n) {
	n ^= n << 13;
	n ^= n >> 17;
	return n ^ n << 5;
}

// The two ends of a diameter follow each other, which leaves the rotor at
// rest. A sweep takes the eight diameters in an order, and each with the
// end first, that the noise picks anew. A fixed pattern would be a tone.
HFI_COLD_OS static hfi_vec_t scan_unit(uint32_t order, unsigned m) {
	unsigned k = m >> 1;
	unsigned line = (order + k * (2u * (order >> 3 & 3u) + 1u)) & 7u;
	unsigned n = line + 8u * ((m ^ order >> (8u + k)) & 1u);
	// The tables hold 32 points of a turn.
	n *= 32u / DIRECTIONS;
	return (hfi_vec_t){utils_tab_cos_32_1[n], utils_tab_sin_32_1[n]};
}

// One direction is width PWM periods of voltage and as many of the
// opposite voltage, so the flux visits F and returns to zero. A sweep ends
// with one idle interval, which leaves time to decide on another sweep.
HFI_COLD_OS static hfi_vec_t scan_volts(const hfi_settings_t *c, uint32_t order, unsigned pos, float volts) {
	unsigned span = 2u * c->width;
	unsigned m = pos / span;
	if (m >= DIRECTIONS) {
		return (hfi_vec_t){0};
	}
	if (pos % span >= c->width) {
		volts = -volts;
	}
	hfi_vec_t u = scan_unit(order, m);
	return (hfi_vec_t){volts * u.x, volts * u.y};
}

// The current at F, less the mean of the currents before and after, is
// G0 u + G2 conj(u) from the inductances, with G2 = |G2| exp(2j theta) for
// the line, and P + P/2 conj(d)^2 u^2 + H3 conj(u)^2 from saturation,
// with the pole P = |P| d. Each term is one harmonic of the direction.
HFI_COLD_OS static void scan_direction(hfi_sat_t *s, unsigned m, hfi_vec_t end) {
	hfi_vec_t r = {s->first.x - .5f * (s->zero.x + end.x), s->first.y - .5f * (s->zero.y + end.y)};
	hfi_vec_t u = scan_unit(s->noise, m);
	accumulate(&s->sum[0], mul(r, conj_v(u)));
	accumulate(&s->sum[1], mul(r, u));
	accumulate(&s->part, r);
}

// The unit vector at half the angle of v, within a quarter turn of the x
// axis. The larger of its components comes from the root, the other from
// sin 2a = 2 sin a cos a.
HFI_COLD_OS static hfi_vec_t half(hfi_vec_t v) {
	float r = sqrtf(dot(v, v));
	if (!(r > 0.f)) {
		return (hfi_vec_t){1.f, 0.f};
	}
	float large = sqrtf(.5f + .5f * fabsf(v.x) / r);
	float small = .5f * v.y / (r * large);
	return v.x >= 0.f ? (hfi_vec_t){large, small} : (hfi_vec_t){fabsf(small), v.y < 0.f ? -large : large};
}

// Start the scan over with another share of its voltage.
HFI_COLD_OS static bool rescan(hfi_sat_t *s, float share) {
	s->share = share;
	s->sum[0] = s->sum[1] = (hfi_vec_t){0};
	s->pole = s->pole_sq = 0.f;
	s->polev = (hfi_vec_t){0};
	s->polev_sq = 0.f;
	s->sweep = 0;
	s->sweeps = MIN_SWEEPS;
	return true;
}

// After each sweep project its pole onto the line found so far. The
// spread between sweeps is the noise of that projection.
HFI_COLD_OS static bool scan_sweep(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t now) {
	hfi_vec_t d = half(s->sum[1]);
	if (s->sweep && dot(d, s->axis) < 0.f) {
		d = (hfi_vec_t){-d.x, -d.y};
	}
	s->axis = d;
	// The pole is the mean over the directions. The term that turns with
	// u^2 holds it as well, but varies more from sweep to sweep on a
	// rotor with much saliency.
	hfi_vec_t p = s->part;
	float along = dot(p, d) * (1.f / DIRECTIONS);
	s->pole += along;
	s->pole_sq += along * along;
	accumulate(&s->polev, p);
	s->polev_sq += dot(p, p);
	s->part = (hfi_vec_t){0};
	unsigned n = ++s->sweep;
	if (n < s->sweeps) {
		return true;
	}
	float inv = 1.f / n;
	float pole = s->pole * inv;
	float variance = (s->pole_sq * inv - pole * pole) / (n - 1);
	s->snr = fabsf(pole) / sqrtf(variance + 1e-12f * c->current * c->current);
	// The line of a rotor with little saliency is uncertain, and the pole
	// along it as well. It can even lie across the pole. Saturation gives
	// the pole as a vector. Where that is the more certain of the two, it
	// is the angle of the rotor. A calibration that began with it stays
	// with it.
	s->polar = false;
	float line2 = dot(s->sum[1], s->sum[1]), mean0 = s->sum[0].x;
	if (n > 1 && (s->prefer > 0 || 4.f * line2 < POLE_ONLY * POLE_ONLY * mean0 * mean0)) {
		float k = inv * (1.f / DIRECTIONS);
		hfi_vec_t mean = {k * s->polev.x, k * s->polev.y};
		float len2 = dot(mean, mean);
		float var = (s->polev_sq * k * (1.f / DIRECTIONS) - len2) / (2.f * (n - 1));
		float snr = sqrtf(len2 / (var + 1e-12f * c->current * c->current));
		if (s->prefer ? s->prefer > 0 : snr > s->snr) {
			float len = sqrtf(len2);
			d = (hfi_vec_t){mean.x / len, mean.y / len};
			pole = len;
			s->snr = snr;
			s->polar = true;
		}
	}
	if (!s->raw && s->polar && s->share < 1.f) {
		// The pole vector grows with the square of the voltage. What a
		// turning rotor adds to it does not grow at all.
		return rescan(s, 1.f);
	}
	if (!s->raw && s->snr < POLE_CONFIDENCE) {
		if (s->share < 1.f) {
			// Start over with the voltage that should resolve it.
			return rescan(s, min_f(s->share * max_f(sqrtf(SCAN_MARGIN * POLE_CONFIDENCE / (s->snr + .01f)), 1.4f), 1.f));
		}
		if (n < MAX_SWEEPS) {
			s->sweeps = n + 1;
			return true;
		}
		s->status = HFI_INCONCLUSIVE;
		return false;
	}
	inv *= 1.f / DIRECTIONS;
	float g0 = s->sum[0].x * inv;
	float g2 = sqrtf(dot(s->sum[1], s->sum[1])) * inv;
	float gd = g0 + g2, gq = g0 - g2;
	// The saliency is 2 g2 / g0.
	// A rotor found by its pole vector needs no line.
	if (!(gq > .02f * s->share * c->current && (s->polar || g2 > .0016f * g0))) {
		// Saturation makes the saliency of a round rotor, and the quiet
		// scan has less of it. Start over with all of the voltage.
		if (!s->raw && s->share < 1.f && gq > .02f * s->share * c->current) {
			return rescan(s, 1.f);
		}
		s->status = HFI_NO_RESPONSE;
		return false;
	}
	s->response = gd;
	s->saliency = 1.f - gq / gd;
	s->pole = pole;
	if (!s->raw && (pole < 0.f) != s->cal.invert) {
		d = (hfi_vec_t){-d.x, -d.y};
	}
	s->angle = utils_fast_atan2_call(d.y, d.x);
	if (!s->raw) {
		s->axis = d;
	}
	s->last = now;
	s->di = s->inc = s->a = s->b = s->next = (hfi_vec_t){0};
	s->skip = 2;
	s->status = HFI_TRACKING;
	return true;
}


HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool scan_sample(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t i) {
	unsigned span = 2u * c->width;
	unsigned m = s->pos / span, r = s->pos % span;
	// The current controller holds zero volts through the scan.
	s->current = (hfi_vec_t){0};
	if (r == c->width) {
		s->first = i;
	} else if (!r) {
		bool complete = s->armed && m == DIRECTIONS;
		if (s->armed) {
			scan_direction(s, m - 1, i);
		}
		s->zero = i;
		s->armed = m < DIRECTIONS;
		if (complete) {
			return scan_sweep(s, c, i);
		}
	}
	return true;
}

HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool scan_pulse(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t *up, hfi_vec_t *down,
		float room, float norm, float bx, float by) {
	hfi_vec_t base = {bx, by};
	// The second half of an interval is written one V0 ahead of it.
	float volts = norm * min_f(s->share * c->startup, room);
	unsigned next = s->pos + 1;
	*up = scan_volts(c, s->noise, s->pos, volts);
	if (next > DIRECTIONS * 2u * c->width) {
		next = 0;
		s->noise = shuffle(s->noise);
	}
	*down = scan_volts(c, s->noise, next, volts);
	accumulate(up, base);
	accumulate(down, base);
	s->pos = next;
	return true;
}

// With flux steps r in all directions the current steps are
// d = G0 r + G2 conj(r). Twice the angle of the axis of largest response
// is the angle of G2. Collect the sums that give both.
HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool gather(hfi_sat_t *s, hfi_vec_t d, hfi_vec_t r) {
	float n = dot(r, r);
	if (s->skip) {
		s->skip--;
	} else if (n > 1.f && n < OPEN_STEP) {
		accumulate(&s->sum[0], mul(d, r));
		accumulate(&s->sum[1], mul(d, conj_v(r)));
		accumulate(&s->sum[2], mul(r, r));
		s->pole_sq += n;
	}
	return true;
}

// An estimate that only settles the carrier level, or that has too little of it for an angle.
// False when there has been none for too long.
HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool track_idle(hfi_sat_t *s, float volts, float angle) {
	if (s->hold) {
		s->hold--;
	} else if (++s->miss > 1000) {
		s->status = HFI_NO_RESPONSE;
		return false;
	}
	hfi_sat_set_volts(s, volts);
	if (UTILS_UNLIKELY(fabsf(angle) > (float)M_PI)) {
		angle += angle > 0.f ? -2.f * (float)M_PI : 2.f * (float)M_PI;
	}
	s->angle = angle;
	return true;
}

// One sample of the carrier. inc is the carrier flux commanded since
// the sample before, in units of the carrier flux. The second differences
// of flux and current over three samples reject a current ramp, and
// their directions differ by the angle error times the saliency.
static inline __attribute__((always_inline)) bool track(hfi_sat_t *s, const hfi_settings_t *c,
		float ix, float iy, float incx, float incy, bool update) {
	const foc_consts_t *fk = &g_foc_k;
	float dix = ix - s->last.x, diy = iy - s->last.y;
	float dx = dix - s->di.x, dy = diy - s->di.y;
	float rx = incx - s->inc.x, ry = incy - s->inc.y;
	if (update && !hfi_sat_low_side(c)) {
		if (rx * rx + ry * ry < 8.f) {
			// A carrier that changed polarity has the fluxes +F, +F, -F
			// at the three samples, which leave a part of the current
			// ramp. Saturation turns it into an offset that hides the
			// angle while the rotor turns. The two samples a period
			// earlier make it -F, +F, +F, -F, which rejects the ramp.
			dx = dix - s->di2.x;
			dy = diy - s->di2.y;
			rx = incx - s->inc2.x;
			ry = incy - s->inc2.y;
		}
		s->di2 = (hfi_vec_t){dix, diy};
		s->inc2 = (hfi_vec_t){incx, incy};
	}
	s->last.x = ix;
	s->last.y = iy;
	s->di.x = dix;
	s->di.y = diy;
	s->inc.x = incx;
	s->inc.y = incy;
	if (!update) {
		return true;
	}
	if (UTILS_UNLIKELY(s->open)) {
		return gather(s, (hfi_vec_t){dx, dy}, (hfi_vec_t){rx, ry});
	}
	float angle = s->angle + s->speed * c->dt;
	// Four carrier fluxes with alternating polarity, two or none otherwise.
	float n = rx * rx + ry * ry;
	if (UTILS_UNLIKELY(s->skip)) {
		s->skip--;
	} else if (n > 1.f) {
		// The noise of the carrier current goes as 1 / n, so weight
		// each estimate by n / 16.
		float weight = n * (1.f / 16.f);
		float ed = (dx * rx + dy * ry) * (1.f / 16.f);
		float eq = (rx * dy - ry * dx) * (1.f / 16.f);
		s->ripple += .25f * (ed - weight * s->ripple);
		float level = s->ripple;
		// Hold the carrier current against inductance and dead-time error.
		float nominal = s->level * s->amps_inv;
		float volts = s->volts + .02f * (weight * s->level - ed) * s->amps_inv;
		float v_lo = .3f * nominal;
		float v_hi = 3.f * nominal;
		if (UTILS_UNLIKELY(volts < v_lo)) {
			volts = v_lo;
		} else if (UTILS_UNLIKELY(volts > v_hi)) {
			volts = v_hi;
		}
		if (UTILS_UNLIKELY(s->hold || !(level > .25f * s->level))) {
			return track_idle(s, volts, angle);
		} else {
			// One division for 1 / level and 1 / volts
			float denom = level * volts;
			const float inv = 1.f / denom;
			s->miss = 0;
			s->volts = volts;
			float cross_w = weight * s->cross;
			s->volts_inv = inv * level;
			// What the carrier draws across itself, less what it draws
			// there with the estimate on the pole.
			float seen = eq * (inv * volts);
			float err = (seen - cross_w) * s->gain;
			if (UTILS_UNLIKELY(fabsf(err) > ERR_MAX)) {
				err = err > 0.f ? ERR_MAX : -ERR_MAX;
			}
			// The current turns with the angle, so that what the loop follows of the noise is torque that can
			// be heard. The full gain is for a rotor that changes its speed, which leaves a mean error.
			s->err += s->err_step * (err - weight * s->err);
			s->err_abs += s->slow_step * (fabsf(err) - weight * s->err_abs);
			float boost = BOOST * (fabsf(s->err) - ERR_NOISE * s->err_abs);
			if (boost > 1.f) {
				boost = 1.f;
			}
			// Up at once and down slowly, as the speed goes on changing
			s->boost -= s->slow_step * s->boost;
			if (boost > s->boost) {
				s->boost = boost;
			}
			float part = HFI_SAT_QUIET + (1.f - HFI_SAT_QUIET) * s->boost;
			float step = part * err;
			angle += s->kp * step;
			// With comparisons, as the sums of clamp_fabs_f would round the steps of the integrator away
			s->speed = clamp_abs_f(s->speed + s->ki * part * step, HFI_SAT_MAX_SPEED);
		}
	}
	if (UTILS_UNLIKELY(fabsf(angle) > fk->pi)) {
		angle += angle > 0.f ? fk->neg_two_pi : fk->two_pi;
	}
	s->angle = angle;
	return true;
}

// How far each phase current is below where a half period began, or above
// where it ends, at its own edge. Scale k15 = 1.5 * half_scale = 0.25 * k * ripple
// and kh = (sqrt(3)/2) * half_scale = k15 / sqrt(3) are pre-folded so the
// output multiplies disappear (half_scale >= 0 preserves |.|).
static inline __attribute__((always_inline)) void edge_turn_scaled(float vx, float vy, float k15, float kh,
		float *d0, float *d1, float *d2) {
	float x = k15 * vx, h = kh * vy;
	float m = fabsf(x - h), p = fabsf(x + h), h2 = 2.f * fabsf(h), h3 = 3.f * h;
	*d0 = m + p - 2.f * x;
	*d1 = m + h2 + x - h3;
	*d2 = p + h2 + x + h3;
}

static inline __attribute__((always_inline)) float dead_rise(float u) {
	return fabsf(u + 1.5f) - fabsf(u - .5f);
}

static inline __attribute__((always_inline)) float dead_fall(float v) {
	return fabsf(v + .5f) - fabsf(v - 1.5f);
}

// The carrier flux that the dead time took since the last V0. Rising and falling
// edges are evaluated sequentially so r[3] and f[3] never coexist on the stack.
static inline __attribute__((always_inline)) void dead_flux(const hfi_sat_t *s, const hfi_settings_t *c,
		float ix_raw, float iy_raw, float *lx_out, float *ly_out) {
	const foc_consts_t *fk = &g_foc_k;
	float k = c->hold_inv;
	float k15 = .25f * (k * s->ripple);
	float kh = k15 * fk->one_by_sqrt3;
	float sq3_2 = fk->sqrt3_by_2;
	float r0, r1, r2;
	edge_turn_scaled(s->b.x, s->b.y, k15, kh, &r0, &r1, &r2);
	float lx = k * s->last.x, lh = sq3_2 * (k * s->last.y);
	float pa = dead_rise(lx - r0);
	float pb = dead_rise(lh - .5f * lx - r1);
	float pc = dead_rise(-lh - .5f * lx - r2);
	float f0, f1, f2;
	edge_turn_scaled(s->a.x, s->a.y, k15, kh, &f0, &f1, &f2);
	float ix = k * ix_raw, ih = sq3_2 * (k * iy_raw);
	pa += dead_fall(ix + f0);
	pb += dead_fall(ih - .5f * ix + f1);
	pc += dead_fall(-ih - .5f * ix + f2);

	float half = .5f * s->dead;
	*lx_out = half * (2.f * pa - pb - pc);
	*ly_out = (fk->sqrt3 * half) * (pb - pc);
}

HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool hfi_sat_v0_open(
		hfi_sat_t *s, const hfi_settings_t *c, float ix, float iy, float incx, float incy, bool low) {
	// No earlier sample has the opposite carrier while it turns (calibration only).
	float amps = (float)s->sign * s->level;
	s->current.x = ix - amps * s->wave.x;
	s->current.y = iy - amps * s->wave.y;
	return track(s, c, ix, iy, incx, incy, low);
}

HFI_ICODE_SINGLE bool hfi_sat_v0(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t i) {
	if (UTILS_UNLIKELY(s->status != HFI_TRACKING)) {
		return s->status == HFI_ACQUIRING && scan_sample(s, c, i);
	}
	bool low = hfi_sat_low_side(c);
	// Compute carrier-rejected current first so pair dies before dead_flux (saves FP callee regs).
	float px = s->last.x, py = s->last.y;
	if (low && s->sign == s->prev) {
		px -= s->di.x;
		py -= s->di.y;
	}
	if (UTILS_LIKELY(!s->skip)) {
		s->current.x = .5f * (i.x + px);
		s->current.y = .5f * (i.y + py);
	} else {
		s->current.x = i.x;
		s->current.y = i.y;
	}

	float incx = s->a.x, incy = s->a.y;
	if (low) {
		float lostx, losty;
		dead_flux(s, c, i.x, i.y, &lostx, &losty);
		incx += s->b.x - lostx;
		incy += s->b.y - losty;
	}
	if (UTILS_UNLIKELY(s->open)) {
		return hfi_sat_v0_open(s, c, i.x, i.y, incx, incy, low);
	}
	// With a sample at V7, the three samples around V0 see one step of
	// the current controller's voltage less than those around V7.
	return track(s, c, i.x, i.y, incx, incy, low);
}

#if !defined(HFI_SAT_LOW_SIDE) || !HFI_SAT_LOW_SIDE
HFI_ICODE
#else
HFI_COLD_OS
#endif
void hfi_sat_v7(hfi_sat_t *s, const hfi_settings_t *c, const float abc[3]) {
	if (!hfi_sat_low_side(c) && s->status == HFI_TRACKING) {
		hfi_vec_t cl = hfi_sat_clarke(abc[0], abc[1], abc[2]);
		track(s, c, cl.x, cl.y, s->b.x, s->b.y, true);
	}
}

HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool pulse_open_cold(
		hfi_sat_t *s, hfi_vec_t *up, hfi_vec_t *down, int last,
		float v, float bx, float by) {
	// Turn the carrier a sixth of a turn each period (calibration only).
	const int x = s->sign;
	hfi_vec_t w = mul(s->wave, (hfi_vec_t){.5f, .8660254f});
	float inv_v = 1.f / v;
	float base_x = bx * inv_v, base_y = by * inv_v;
	float wx = x < 0 ? -w.x : w.x, wy = x < 0 ? -w.y : w.y;
	float px = last < 0 ? -s->wave.x : s->wave.x, py = last < 0 ? -s->wave.y : s->wave.y;
	float fx = wx + px, fy = wy + py;
	float backx = -2.f * wx, backy = -2.f * wy;
	s->b = s->next;
	s->a.x = fx + base_x;
	s->a.y = fy + base_y;
	s->next.x = backx + base_x;
	s->next.y = backy + base_y;
	s->wave = w;
	up->x = bx + v * fx;
	up->y = by + v * fy;
	down->x = bx + v * backx;
	down->y = by + v * backy;
	return true;
}

HFI_ICODE bool hfi_sat_pulse_mod(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t *up, hfi_vec_t *down,
		float room, float norm, float inv_norm, float bx, float by, float cs, float sn) {
	if (UTILS_UNLIKELY(!(room > 0.f))) {
		s->status = HFI_NO_ROOM;
		return false;
	}
	if (UTILS_UNLIKELY(s->status != HFI_TRACKING)) {
		return scan_pulse(s, c, up, down, room, norm, bx, by);
	}
	const foc_consts_t *fk = &g_foc_k;
	// The next sample finds the rotor one period further on.
	float turn = s->speed * c->dt;
	float ux = cs - sn * turn;
	float uy = sn + cs * turn;
	int last = s->sign, x = 1;
	if (s->random) {
		uint32_t n = shuffle(s->noise);
		s->noise = n;
		if ((int32_t)n < 0) {
			x = -1;
		}
		// No more than two periods alike, so that a V0 sample of the
		// opposite polarity is never far away.
		if (x == last && x == s->prev) {
			x = -x;
		}
		s->prev = last;
	}
	s->sign = x;
	s->axis.x = ux;
	s->axis.y = uy;
	// Half the carrier volts for each unit of carrier flux.
	// Only dead_flux uses the dead time, for low side shunts. It is half of c->dead over v.
	float v;
	if (UTILS_LIKELY(s->volts <= room)) {
		v = .5f * norm * s->volts;
		if (hfi_sat_low_side(c)) {
			s->dead = c->dead * (inv_norm * s->volts_inv);
		}
	} else {
		v = .5f * norm * room;
		if (hfi_sat_low_side(c)) {
			s->dead = .5f * c->dead / v;
		}
	}
	if (UTILS_UNLIKELY(s->open)) {
		return pulse_open_cold(s, up, down, last, v, bx, by);
	}
	// Load turns the axis of largest response away from the pole, and
	// the more the iron saturates the more that axis follows the
	// current instead of the rotor. The carrier stays on the pole,
	// where an angle error also shows in how strong the saliency is,
	// and expects the current across itself that the calibration found.
	float q = (ux * s->current.y - uy * s->current.x) * s->q_inv;
	// A current somewhat above the calibrated one continues the
	// profile.
	float mag = min_f(fabsf(q), 1.25f);
	q = q < 0.f ? -mag : mag;
	// The slots of the stator add a part that goes around six times
	// in a turn of the rotor: the sine and cosine of three times
	// twice the angle.
	float c2 = ux * ux - uy * uy, s2 = 2.f * ux * uy, c4 = 4.f * c2 * c2;
	s->cross = q * (s->cal.cross[0] + mag * s->cal.cross[1]) -
			s->cal.slot * (s2 * (c4 - 1.f) + fk->flux_cop_k * q * c2 * (c4 - 3.f));

	// From the opposite flux at V7 to this one at V0, and back. The
	// carrier flux of the half period in progress and the next two.
	// x and last are always +1 or -1; negate directly instead of vcvt + vmul.
	float wx = x < 0 ? -ux : ux, wy = x < 0 ? -uy : uy;
	float px = last < 0 ? -s->wave.x : s->wave.x, py = last < 0 ? -s->wave.y : s->wave.y;
	float fx = wx + px, fy = wy + py;
	float backx = -2.f * wx, backy = -2.f * wy;
	s->b = s->next;
	s->a.x = fx;
	s->a.y = fy;
	s->next.x = backx;
	s->next.y = backy;
	s->wave.x = ux;
	s->wave.y = uy;
	up->x = bx + v * fx;
	up->y = by + v * fy;
	down->x = bx + v * backx;
	down->y = by + v * backy;
	return true;
}

