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
// Largest angle error of one estimate, in radians, and the largest that counts for the noise.
#define ERR_MAX .45f
#define ERR_SEEN 2.f
// Above this mean size of the angle error the carrier grows, for current sensors with more noise than their
// steps. By how much each second, for each part above it.
#define ERR_QUIET .22f
#define NEED_RATE 12.f
// Filters of the mean angle error and of its size, in seconds.
#define ERR_TAU .005f
#define SLOW_TAU .1f
// With the back-EMF the carrier has only slow errors left, and the gain comes down sooner.
#define ERR_TAU_EMF .03f
#define BOOST_TAU_EMF .02f
// The speed from the back-EMF, as a part of each period.
#define EMF_STEP .05f
// Largest angle that the back-EMF turns the estimate by in one period.
#define TURN_MAX .2f
// The carrier has its full size from one over this part of the largest q current.
#define IDLE_LOAD 10.f
// Without a random polarity the carrier changes its size between plus and minus one, which spreads
// its tone. Chance of a new goal in each period out of 2^32, and the largest change.
#define SPREAD_CHANCE 858993459u
#define SPREAD_STEP .25f
// The gain rises where the mean error exceeds this part of its size, and
// is full a thirtieth of a radian above that.
#define ERR_NOISE .25f
#define BOOST 30.f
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
			c->width >= 1 && fabsf(cal.bias) <= HFI_SAT_BIAS_MAX && cal.load >= 0.f &&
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

HFI_COLD_OS void hfi_sat_level(hfi_sat_t *s, const hfi_settings_t *c, float bus) {
	// Hold the carrier current against inductance and dead-time error.
	float nominal = s->level * s->amps_inv;
	float volts = s->volts + min_f(.02f * s->sum_weight, .5f) * (s->level - s->ripple) * s->amps_inv;
	s->volts = clip_f(volts, .3f * nominal, 3.f * nominal);
	s->scale = s->gain / max_f(s->ripple, .25f * s->level);
	s->dead = (1.f / 3.f) * c->dead * bus / s->volts;
}

HFI_COLD_OS void hfi_sat_errors(hfi_sat_t *s, const hfi_settings_t *c, float dt) {
	float weight = s->sum_weight;
	if (weight > 0.f) {
		float inv = 1.f / weight;
		// The current turns with the angle, so that what the loop follows of the noise is torque that can
		// be heard. The full gain is for a rotor that changes its speed, which leaves a mean error.
		s->err += min_f(s->err_step * weight, 1.f) * (s->sum_err * inv - s->err);
		s->err_abs += min_f(s->slow_step * weight, 1.f) * (s->sum_abs * inv - s->err_abs);
		s->sum_weight = s->sum_err = s->sum_abs = 0.f;
		// Up at once and down slowly, as the speed goes on changing
		s->boost = clip_f(BOOST * (fabsf(s->err) - ERR_NOISE * s->err_abs), s->boost * (1.f - dt * s->boost_rate), 1.f);
	}
	s->need = clip_f(s->need + NEED_RATE * dt * (s->err_abs * (1.f / ERR_QUIET) - 1.f), 1.f, c->peak);
}

HFI_COLD_OS void hfi_sat_gains(hfi_sat_t *s, const hfi_settings_t *c, float q) {
	s->most = ERR_MAX * s->need * s->need;
	// Less carrier without load, where the iron does not saturate, and more with the gain
	float rest = s->need * (c->idle + (1.f - c->idle) * min_f(IDLE_LOAD * s->q_inv * fabsf(q), 1.f));
	s->size = rest + (c->peak - rest) * s->boost;
	float part = HFI_SAT_QUIET + (1.f - HFI_SAT_QUIET) * s->boost;
	// The weight of an estimate goes with the square of the carrier. Less of it than one does not raise the gain.
	float per_weight = part / max_f(s->size * s->size, 1.f);
	s->kp_now = s->kp * per_weight;
	s->ki_now = s->ki * part * per_weight;
}

HFI_COLD_OS void hfi_sat_init(hfi_sat_t *s, const hfi_settings_t *c, hfi_cal_t cal) {
	memset(s, 0, sizeof(*s));
	s->cal = cal;
	s->noise = 0x9e3779b9u;
	s->sweeps = MIN_SWEEPS;
	s->share = SCAN_QUIET;
	// Begin in the idle interval that precedes a sweep.
	s->pos = DIRECTIONS * 2u * c->width;
	s->need = s->env = s->goal = 1.f;
	// Mean weight of a sample in hfi_sat_v0.
	float weight = .5f;
	s->amps_inv = 4.f * c->ld / c->dt;
	s->level = c->run;
	s->ripple = c->run;
	s->volts = c->run * s->amps_inv;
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
	s->err_step = c->dt / (ERR_TAU + c->trust * (ERR_TAU_EMF - ERR_TAU));
	s->slow_step = c->dt * (1.f / SLOW_TAU);
	s->emf_step = EMF_STEP / c->dt;
	// Half of the periods have an estimate with low side shunts
	s->boost_rate = (hfi_sat_low_side(c) ? .5f : 1.f) * ((1.f / SLOW_TAU) + c->trust * (1.f / BOOST_TAU_EMF));
}

HFI_COLD_OS void hfi_sat_seed(hfi_sat_t *s, const hfi_settings_t *c, hfi_cal_t cal, float angle, float speed) {
	hfi_sat_init(s, c, cal);
	// A turning motor distorts the carrier. Start above the level and
	// let the regulator come down.
	s->volts *= 1.5f;
	s->angle = angle;
	s->speed = speed;
	s->w_emf = c->trust * speed;
	s->w_off = speed - s->w_emf;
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
	if (n > 1 && 4.f * line2 < POLE_ONLY * POLE_ONLY * mean0 * mean0) {
		float k = inv * (1.f / DIRECTIONS);
		hfi_vec_t mean = {k * s->polev.x, k * s->polev.y};
		float len2 = dot(mean, mean);
		float var = (s->polev_sq * k * (1.f / DIRECTIONS) - len2) / (2.f * (n - 1));
		float snr = sqrtf(len2 / (var + 1e-12f * c->current * c->current));
		if (snr > s->snr) {
			float len = sqrtf(len2);
			d = (hfi_vec_t){mean.x / len, mean.y / len};
			pole = len;
			s->snr = snr;
			s->polar = true;
		}
	}
	if (s->polar && s->share < 1.f) {
		// The pole vector grows with the square of the voltage. What a
		// turning rotor adds to it does not grow at all.
		return rescan(s, 1.f);
	}
	if (s->snr < POLE_CONFIDENCE) {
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
		if (s->share < 1.f && gq > .02f * s->share * c->current) {
			return rescan(s, 1.f);
		}
		s->status = HFI_NO_RESPONSE;
		return false;
	}
	s->response = gd;
	s->saliency = 1.f - gq / gd;
	s->pole = pole;
	if ((pole < 0.f) != s->cal.invert) {
		d = (hfi_vec_t){-d.x, -d.y};
	}
	s->angle = utils_fast_atan2_call(d.y, d.x);
	s->axis = d;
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

// An estimate that only settles the carrier level, or that has too little of it for an angle.
// False when there has been none for too long.
HFI_COLD_OS static __attribute__((noinline)) FOC_NOIPA bool track_idle(hfi_sat_t *s, float angle) {
	if (s->hold) {
		s->hold--;
	} else if (++s->miss > 1000) {
		s->status = HFI_NO_RESPONSE;
		return false;
	}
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
		float ix, float iy, float incx, float incy, float turn, bool update) {
	const foc_consts_t *fk = &g_foc_k;
	float dix = ix - s->last.x, diy = iy - s->last.y;
	float dx = dix - s->di.x, dy = diy - s->di.y;
	float rx = incx - s->inc.x, ry = incy - s->inc.y;
	s->last.x = ix;
	s->last.y = iy;
	s->di.x = dix;
	s->di.y = diy;
	s->inc.x = incx;
	s->inc.y = incy;
	if (!update) {
		return true;
	}
	float angle = s->angle + turn + s->w_off * c->dt;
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
		s->sum_weight += weight;
		if (UTILS_UNLIKELY(s->hold || !(s->ripple > .25f * s->level))) {
			return track_idle(s, angle);
		}
		s->miss = 0;
		// What the carrier draws across itself, less what it draws there with the estimate on the pole
		float err = eq * s->scale - weight * s->cross * s->gain;
		s->sum_abs += min_f(fabsf(err), ERR_SEEN);
		if (UTILS_UNLIKELY(fabsf(err) > s->most)) {
			err = err > 0.f ? s->most : -s->most;
		}
		s->sum_err += err;
		angle += s->kp_now * err;
		// With comparisons, as the sums of clamp_fabs_f would round the steps of the integrator away
		s->w_off = clamp_abs_f(s->w_off + s->ki_now * err, HFI_SAT_MAX_SPEED);
	}
	if (UTILS_UNLIKELY(fabsf(angle) > fk->pi)) {
		angle += angle > 0.f ? fk->neg_two_pi : fk->two_pi;
	}
	s->angle = angle;
	return true;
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
	// How far each phase current is below where a half period began, or above where it ends, at its own edge.
	// Before the last V0 the carrier went to its opposite. After it the carrier did the same the other way, or
	// next to nothing where the polarity changed.
	float k2 = .5f * (k * s->ripple);
	float x = k2 * s->old.x, h = (k2 * fk->one_by_sqrt3) * s->old.y;
	float m = fabsf(x - h), p = fabsf(x + h), h2 = 2.f * fabsf(h), h3 = 3.f * h;
	float e0 = m + p, x2 = 2.f * x, e1 = m + h2, e2 = p + h2, u = x - h3, v = x + h3;
	float sq3_2 = fk->sqrt3_by_2;
	float lx = k * s->last.x, lh = sq3_2 * (k * s->last.y);
	float pa = dead_rise(lx - (e0 + x2));
	float pb = dead_rise(lh - .5f * lx - (e1 - u));
	float pc = dead_rise(-lh - .5f * lx - (e2 - v));
	float ix = k * ix_raw, ih = sq3_2 * (k * iy_raw);
	float ia = ix, ib = ih - .5f * ix, ic = -ih - .5f * ix;
	if (s->sign == s->prev) {
		ia += e0 - x2;
		ib += e1 + u;
		ic += e2 + v;
	}
	pa += dead_fall(ia);
	pb += dead_fall(ib);
	pc += dead_fall(ic);

	*lx_out = s->dead * (2.f * pa - pb - pc);
	*ly_out = (fk->sqrt3 * s->dead) * (pb - pc);
}

HFI_ICODE_SINGLE bool hfi_sat_v0(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t i, hfi_vec_t mod) {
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
	float turn = 0.f;
	if (UTILS_LIKELY(!s->skip)) {
		// The turn is the stator flux across the rotor since the last V0, less that of the resistive drop and
		// of the change of the current, over the flux that turns with the rotor.
		const hfi_turn_t *t = &c->turns;
		float ax = s->axis.x, ay = s->axis.y;
		float mx = mod.x + s->past.x, my = mod.y + s->past.y;
		float q0 = ax * s->current.y - ay * s->current.x;
		s->current.x = .5f * (i.x + px);
		s->current.y = .5f * (i.y + py);
		if (UTILS_LIKELY(s->known)) {
			turn = t->mod * (ax * my - ay * mx) + t->start * q0 - t->end * (ax * s->current.y - ay * s->current.x);
			turn = clamp_abs_f(turn, TURN_MAX);
		}
		s->known = true;
	} else {
		s->current.x = i.x;
		s->current.y = i.y;
		s->known = false;
	}
	s->turn = turn;
	s->past = mod;
	s->w_emf += s->emf_step * turn - EMF_STEP * s->w_emf;
	s->speed = s->w_emf + s->w_off;

	float incx, incy;
	if (low) {
		float lostx, losty;
		dead_flux(s, c, i.x, i.y, &lostx, &losty);
		incx = s->wave.x - s->old.x - lostx;
		incy = s->wave.y - s->old.y - losty;
	} else {
		incx = s->a.x;
		incy = s->a.y;
	}
	// With a sample at V7, the three samples around V0 see one step of
	// the current controller's voltage less than those around V7.
	return track(s, c, i.x, i.y, incx, incy, turn, low);
}

#if !defined(HFI_SAT_LOW_SIDE) || !HFI_SAT_LOW_SIDE
HFI_ICODE
#else
HFI_COLD_OS
#endif
void hfi_sat_v7(hfi_sat_t *s, const hfi_settings_t *c, const float abc[3]) {
	if (!hfi_sat_low_side(c) && s->status == HFI_TRACKING) {
		hfi_vec_t cl = hfi_sat_clarke(abc[0], abc[1], abc[2]);
		track(s, c, cl.x, cl.y, s->b.x, s->b.y, s->turn, true);
	}
}

HFI_ICODE bool hfi_sat_pulse_mod(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t *up, hfi_vec_t *down,
		float room, float norm, float bx, float by, float cs, float sn) {
	float volts = s->volts;
	if (UTILS_UNLIKELY(!(volts <= room))) {
		if (!(room > 0.f)) {
			s->status = HFI_NO_ROOM;
			return false;
		}
		volts = room;
	}
	if (UTILS_UNLIKELY(s->status != HFI_TRACKING)) {
		return scan_pulse(s, c, up, down, room, norm, bx, by);
	}
	const foc_consts_t *fk = &g_foc_k;
	// The next sample finds the rotor one period further on.
	float turn = s->speed * c->dt;
	float ux = cs - sn * turn;
	float uy = sn + cs * turn;
	uint32_t n = shuffle(s->noise);
	s->noise = n;
	s->axis.x = ux;
	s->axis.y = uy;
	// Half the carrier volts for each unit of carrier flux.
	float v = .5f * norm * volts;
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

	if (s->cal.bias < 0.f) {
		float st = HFI_SAT_TILT * q, ct = 1.f - .5f * st * st;
		float tx = ux * ct - uy * st;
		uy = uy * ct + ux * st;
		ux = tx;
	}
	float size = s->size;
	// The carrier goes to one flux at V0 and to the opposite one at V7, one tone at the PWM frequency. Its flux
	// steps in the next two half periods:
	float fx, fy, backx, backy;
	if (hfi_sat_low_side(c)) {
		// Without a sample at V7 to tell the carrier from the load current, its polarity is random. That leaves
		// noise around the PWM frequency. No more than two periods alike, so that a V0
		// sample of the opposite polarity is never far away.
		int last = s->sign, x = (int32_t)n < 0 ? -1 : 1;
		if (x == last && x == s->prev) {
			x = -x;
		}
		s->prev = last;
		s->sign = x;
		if (x < 0) {
			size = -size;
		}
		ux *= size;
		uy *= size;
		fx = ux + s->wave.x;
		fy = uy + s->wave.y;
		s->old = s->wave;
		s->wave.x = ux;
		s->wave.y = uy;
		backx = -2.f * ux;
		backy = -2.f * uy;
	} else {
		// The size changes between plus and minus one. V0 has that of the V7 before it, as the mean of the two
		// samples is the current without the carrier.
		float now = size * s->env;
		if (n < SPREAD_CHANCE) {
			s->goal = -s->goal;
		}
		s->env += clamp_abs_f(s->goal - s->env, SPREAD_STEP);
		float next = size * s->env;
		fx = now * ux + s->wave.x;
		fy = now * uy + s->wave.y;
		s->wave.x = next * ux;
		s->wave.y = next * uy;
		backx = -now * ux - s->wave.x;
		backy = -now * uy - s->wave.y;
		s->b = s->next;
		s->a.x = fx;
		s->a.y = fy;
		s->next.x = backx;
		s->next.y = backy;
	}
	up->x = bx + v * fx;
	up->y = by + v * fy;
	down->x = bx + v * backx;
	down->y = by + v * backy;
	return true;
}

