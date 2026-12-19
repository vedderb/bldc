// SPDX-License-Identifier: GPL-3.0-or-later
#include "conf_general.h"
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
// Flux steps this many times the carrier's are a change of load.
#define OPEN_STEP 64.f
// How much the slots add to the cross response at the largest q current
// of the profile, a quarter of their turn ahead, for each part at rest.
#define SLOT_LOAD .7f
// The slot term turns six times as fast as the angle. Too much of it
// against the saliency gives the angle loop places of its own to rest
// at, so its size times the gain of the angle error stays below this.
#define SLOT_MAX .123f

static inline hfi_vec_t clarke(const float abc[3]) {
	return (hfi_vec_t){(2.f * abc[0] - abc[1] - abc[2]) * (1.f / 3.f), (abc[1] - abc[2]) * ONE_BY_SQRT3};
}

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
	s->skip = 2;
	s->status = HFI_TRACKING;
	return true;
}

HFI_COLD_OS static bool scan_sample(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t i) {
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

HFI_COLD_OS static bool scan_pulse(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t *up, hfi_vec_t *down,
		float room, float norm, hfi_vec_t base) {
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
HFI_COLD_OS static void gather(hfi_sat_t *s, hfi_vec_t d, hfi_vec_t r) {
	float n = dot(r, r);
	if (s->skip) {
		s->skip--;
	} else if (n > 1.f && n < OPEN_STEP) {
		accumulate(&s->sum[0], mul(d, r));
		accumulate(&s->sum[1], mul(d, conj_v(r)));
		accumulate(&s->sum[2], mul(r, r));
		s->pole_sq += n;
	}
}

// An estimate that only settles the carrier level, or that has too little of it for an angle.
// False when there has been none for too long.
HFI_COLD_OS static __attribute__((noinline)) bool track_idle(hfi_sat_t *s, float volts) {
	if (s->hold) {
		s->hold--;
	} else if (++s->miss > 1000) {
		s->status = HFI_NO_RESPONSE;
		return false;
	}
	hfi_sat_set_volts(s, volts);
	return true;
}

// One sample of the carrier. inc is the carrier flux commanded since
// the sample before, in units of the carrier flux. The second differences
// of flux and current over three samples reject a current ramp, and
// their directions differ by the angle error times the saliency.
static inline __attribute__((always_inline)) bool track(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t i,
		hfi_vec_t inc, bool update) {
	hfi_vec_t di = {i.x - s->last.x, i.y - s->last.y};
	hfi_vec_t d = {di.x - s->di.x, di.y - s->di.y};
	hfi_vec_t r = {inc.x - s->inc.x, inc.y - s->inc.y};
	s->last = i;
	s->di = di;
	s->inc = inc;
	if (!update) {
		return true;
	}
	if (UTILS_UNLIKELY(s->open)) {
		gather(s, d, r);
		return true;
	}
	float angle = s->angle + s->speed * c->dt;
	// Four carrier fluxes with alternating polarity, two or none otherwise.
	float n = dot(r, r);
	if (UTILS_UNLIKELY(s->skip)) {
		s->skip--;
	} else if (n > 1.f) {
		// The noise of the carrier current goes as 1 / n, so weight
		// each estimate by n / 16.
		float weight = n * (1.f / 16.f);
		float ed = dot(d, r) * (1.f / 16.f);
		float eq = (r.x * d.y - r.y * d.x) * (1.f / 16.f);
		s->ripple += .25f * (ed - weight * s->ripple);
		float level = s->ripple;
		// Hold the carrier current against inductance and dead-time error.
		float nominal = s->level * s->amps_inv;
		float volts = clip_fabs_f(s->volts + .02f * (weight * s->level - ed) * s->amps_inv,
				.3f * nominal, 3.f * nominal);
		if (UTILS_UNLIKELY(s->hold || !(level > .25f * s->level))) {
			if (!track_idle(s, volts)) {
				return false;
			}
		} else {
			// One division for 1 / level and 1 / volts
			float inv = 1.f / (level * volts);
			s->volts = volts;
			s->volts_inv = inv * level;
			// What the carrier draws across itself, less what it draws
			// there with the estimate on the pole.
			float seen = eq * (inv * volts);
			float err = clamp_fabs_f((seen - weight * s->cross) * s->gain, .2f);
			angle += s->kp * err;
			// With comparisons, as the sums of clamp_fabs_f would round the steps of the integrator away
			s->speed = clamp_abs_f(s->speed + s->ki * err, HFI_SAT_MAX_SPEED);
			s->miss = 0;
		}
	}
	if (UTILS_UNLIKELY(fabsf(angle) > (float)M_PI)) {
		angle += angle > 0.f ? -2.f * (float)M_PI : 2.f * (float)M_PI;
	}
	s->angle = angle;
	return true;
}

// How far each phase current is below where a half period began, or above
// where it ends, at its own edge. A phase current falls for as long as
// another phase is high and it is not.
//
// With the line voltages ab = x - h, bc = 2 h and ca = -x - h that is, for the three phases,
// scale * (max(-ab, 0) + max(ca, 0)), scale * (max(ab, 0) + max(-bc, 0)) and
// scale * (max(bc, 0) + max(-ca, 0)). Written with max(t, 0) = (t + |t|) / 2, which takes
// no comparisons. half_scale is half of that scale.
static inline __attribute__((always_inline)) void edge_turn(hfi_vec_t v, float half_scale, float *d) {
	float x = 1.5f * v.x, h = .8660254f * v.y;
	float m = fabsf(x - h), p = fabsf(x + h), h2 = 2.f * fabsf(h), h3 = 3.f * h;
	d[0] = half_scale * (m + p - 2.f * x);
	d[1] = half_scale * (m + h2 + x - h3);
	d[2] = half_scale * (p + h2 + x + h3);
}

// Twice clamp_abs_f(u + 0.5, 1) + clamp_abs_f(v - 0.5, 1), as in clamp_fabs_f
static inline __attribute__((always_inline)) float dead_phase(float u, float v) {
	return (fabsf(u + 1.5f) - fabsf(u - .5f)) + (fabsf(v + .5f) - fabsf(v - 1.5f));
}

// The carrier flux that the dead time took since the last V0. A phase
// holds its voltage through the dead time unless its current moves the
// charge of its node to the other rail in that time: it rises late unless
// that much current flows in, and falls late unless it flows out. The
// phases rise during the first half period and fall during the second,
// each at the lowest and at the highest current that the half has for it.
// So where the carrier turns a phase current around, neither edge waits,
// and with the current of the middle of each half instead the estimate
// sticks to the phase whose current crosses zero.
static inline hfi_vec_t dead_flux(const hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t i) {
	float k = c->hold_inv, sixth = k * s->ripple * (1.f / 6.f), r[3], f[3];
	edge_turn(s->b, sixth, r);
	edge_turn(s->a, sixth, f);
	float lx = k * s->last.x, lh = .8660254f * k * s->last.y, ix = k * i.x, ih = .8660254f * k * i.y;
	// Each phase at its two edges, as twice the parts of the dead time that it loses there
	float pa = dead_phase(lx - r[0], ix + f[0]);
	float pb = dead_phase(lh - .5f * lx - r[1], ih - .5f * ix + f[1]);
	float pc = dead_phase(-lh - .5f * lx - r[2], -ih - .5f * ix + f[2]);
	float half = .5f * s->dead;
	return (hfi_vec_t){half * (2.f * pa - pb - pc), 1.7320508f * half * (pb - pc)};
}

HFI_ICODE bool hfi_sat_v0(hfi_sat_t *s, const hfi_settings_t *c, const float abc[3]) {
	hfi_vec_t i = clarke(abc);
	if (UTILS_UNLIKELY(s->status != HFI_TRACKING)) {
		return s->status == HFI_ACQUIRING && scan_sample(s, c, i);
	}
	bool low = hfi_sat_low_side(c);
	// The mean with an earlier sample of the opposite polarity has no
	// carrier: the V7 sample, or one of the last two V0 samples.
	hfi_vec_t pair = s->last;
	hfi_vec_t inc = s->a;
	if (low) {
		if (s->sign == s->prev) {
			pair = (hfi_vec_t){pair.x - s->di.x, pair.y - s->di.y};
		}
		accumulate(&inc, s->b);
		hfi_vec_t lost = dead_flux(s, c, i);
		inc = (hfi_vec_t){inc.x - lost.x, inc.y - lost.y};
	}
	s->current = s->skip ? i : (hfi_vec_t){.5f * (i.x + pair.x), .5f * (i.y + pair.y)};
	if (UTILS_UNLIKELY(s->open)) {
		// No earlier sample has the opposite carrier while it turns.
		float amps = (float)s->sign * s->level;
		s->current = (hfi_vec_t){i.x - amps * s->wave.x, i.y - amps * s->wave.y};
	}
	// With a sample at V7, the three samples around V0 see one step of
	// the current controller's voltage less than those around V7.
	return track(s, c, i, inc, low);
}

HFI_ICODE void hfi_sat_v7(hfi_sat_t *s, const hfi_settings_t *c, const float abc[3]) {
	if (!hfi_sat_low_side(c) && s->status == HFI_TRACKING) {
		track(s, c, clarke(abc), s->b, true);
	}
}

HFI_ICODE bool hfi_sat_pulse_mod(hfi_sat_t *s, const hfi_settings_t *c, hfi_vec_t *up, hfi_vec_t *down,
		float room, float norm, float inv_norm, float bx, float by, float cs, float sn) {
	if (UTILS_UNLIKELY(!(room > 0.f))) {
		s->status = HFI_NO_ROOM;
		return false;
	}
	if (UTILS_UNLIKELY(s->status != HFI_TRACKING)) {
		return scan_pulse(s, c, up, down, room, norm, (hfi_vec_t){bx, by});
	}
	// The next sample finds the rotor one period further on.
	float turn = s->speed * c->dt;
	hfi_vec_t u = {cs - sn * turn, sn + cs * turn};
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
	s->axis = u;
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
	hfi_vec_t w, base = {0};
	if (UTILS_UNLIKELY(s->open)) {
		// Turn the carrier a sixth of a turn each period. The steps of
		// the current controller's voltage are flux steps as well.
		w = mul(s->wave, (hfi_vec_t){.5f, .8660254f});
		base = (hfi_vec_t){bx / v, by / v};
	} else {
		// Load turns the axis of largest response away from the pole, and
		// the more the iron saturates the more that axis follows the
		// current instead of the rotor. The carrier stays on the pole,
		// where an angle error also shows in how strong the saliency is,
		// and expects the current across itself that the calibration found.
		float q = (u.x * s->current.y - u.y * s->current.x) * s->q_inv;
		// A current somewhat above the calibrated one continues the
		// profile.
		float mag = min_f(fabsf(q), 1.25f);
		q = q < 0.f ? -mag : mag;
		// The slots of the stator add a part that goes around six times
		// in a turn of the rotor: the sine and cosine of three times
		// twice the angle.
		float c2 = u.x * u.x - u.y * u.y, s2 = 2.f * u.x * u.y, c4 = 4.f * c2 * c2;
		s->cross = q * (s->cal.cross[0] + mag * s->cal.cross[1]) -
				s->cal.slot * (s2 * (c4 - 1.f) + SLOT_LOAD * q * c2 * (c4 - 3.f));
		w = u;
	}
	// From the opposite flux at V7 to this one at V0, and back. The
	// carrier flux of the half period in progress and the next two.
	hfi_vec_t first = {(float)x * w.x + (float)last * s->wave.x, (float)x * w.y + (float)last * s->wave.y};
	hfi_vec_t back = {-2.f * (float)x * w.x, -2.f * (float)x * w.y};
	s->b = s->next;
	s->a = (hfi_vec_t){first.x + base.x, first.y + base.y};
	s->next = (hfi_vec_t){back.x + base.x, back.y + base.y};
	s->wave = w;
	*up = (hfi_vec_t){bx + v * first.x, by + v * first.y};
	*down = (hfi_vec_t){bx + v * back.x, by + v * back.y};
	return true;
}

