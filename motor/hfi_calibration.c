// SPDX-License-Identifier: GPL-3.0-or-later
#include "conf_general.h"
#include "foc_calibration.h"
#include "hfi_calibration.h"
#include <stddef.h>
#include "utils_math.h"
#include "hfi_math.h"

FOC_CCMRAM uint32_t foc_cal_scratch[85];

// Sweeps averaged in each scan of the commissioning.
#define CAL_SWEEPS 24
// The rotor is pulled to this angle from the line of the first scan,
// far from the dead point on either pole.
#define CAL_TURN 1.05f
// The current that pulls it rises and falls in CAL_RAMP seconds, and
// stays until the estimator has seen the rotor within CAL_QUIET for
// CAL_WAIT seconds, CAL_HOLD seconds at the most. Without the current a
// detent can take the rotor elsewhere. The estimator of a motor with
// CAL_STRONG saliency follows it there until it is as quiet again,
// CAL_SETTLE seconds at the most. With less saliency the estimator
// follows the current more than the rotor, and would see a rotor that is
// stuck come and go.
#define CAL_ALIGN_CURRENT .30f
#define CAL_RAMP .12f
#define CAL_HOLD 1.f
#define CAL_SETTLE .5f
#define CAL_QUIET .05f
#define CAL_WAIT .1f
// A free rotor swings about the current. The current turns against
// that by CAL_LEAD times what the rotor is ahead of its angle
// CAL_AGO seconds ago, CAL_BAND at the most.
#define CAL_AGO .005f
#define CAL_LEAD 6.f
#define CAL_BAND .5f
// The second scan must find the rotor this near to where it was pulled,
// after this many tries at the most.
#define CAL_ALIGNED .40f
#define CAL_TRIES 3
// Friction or reluctance holds a rotor no further than this behind the
// current. A line of largest response further away is not at the pole.
#define CAL_BEHIND 1.2f
// The q current reverses between either sign of each point of the
// profile while the response is measured. A period counts where the
// current moved by less than this part of a step.
#define CAL_NEAR .4f
// Periods at a point that give the rotor the momentum of a half wave,
// the half waves after which the rotor comes to rest, and the periods
// without q current at the start.
#define CAL_STAY 6
#define CAL_WAVES 3
#define CAL_IDLE (4 * CAL_STAY)
// Steps that a wave adds to its point when the current gets there.
#define CAL_GROWN 8.f
// The most periods that it may take.
#define CAL_PERIODS_MAX 12000
// Periods for the current to fall at the end.
#define CAL_REST 12
// The response under load varies with the slots that the rotor faces.
// Measure with the rotor at up to this many angles, CAL_PLACE apart. Three
// angles a third of a sixth of a turn apart cancel the sixth and twelfth
// harmonic. A whole sixth more makes a rotor that did not follow show,
// and the angles so far then have to do.
#define CAL_PLACES 3
#define CAL_PLACE 1.3963f
// The carrier volts of a hold are averaged over this many seconds.
#define CAL_STIFF .03f
// The angles of the holds fit the slots with a cosine part below this share
// of the sine part.
#define CAL_SLOT_SINE .3f
// A later scan may be this far from where the rotor was pulled to.
#define CAL_PLACE_NEAR .87f
// Sum of squared flux steps that a point needs.
#define CAL_MIN_STEPS 400.f
// Saliency under load that needs no more d current, and the least
// saliency at rest that can be calibrated.
#define CAL_STRONG .3f
// With less saliency at rest the d current has to make it.
#define CAL_WEAKEST .004f
// A motor that keeps less saliency than this along its profile is tried
// with a least d current as well, which is there without load.
#define CAL_ENOUGH .08f

typedef struct {
	hfi_vec_t p, q, r; // Sums of d r, d conj(r) and r^2 over the flux steps r
	float w; // Sum of |r|^2
	float at; // The same sum times the current, in steps of the profile
} cal_bin_t;

// What the measurements give for each point of the profile: G2 / G0 as
// seen from the pole, with the response across it taken as odd in the q
// current, and the current that was reached.
typedef struct {
	hfi_vec_t turn[HFI_SAT_POINTS];
	float at[HFI_SAT_POINTS];
	int count;
} cal_turn_t;

// The response at each point of the profile, for either sign of q current.
typedef struct {
	float step, bias;
	float least; // d current that stays without q current
	cal_bin_t idle; // The response without q current
	float volts;
	float moved, top; // Momentum that the rotor has from this point, and gets each way
	float had; // Steps that the point had when it began
	float was; // The q current a period ago
	int level, way, waves, rest;
	bool closing, done;
	cal_bin_t bin[2][HFI_SAT_POINTS];
} cal_load_t;

static hfi_drive_t scan_step(hfi_fixture_t *d, void *pattern, int k) {
	(void)pattern;
	(void)k;
	return (hfi_drive_t){.mode = d->state->status == HFI_ACQUIRING ? HFI_PROBE : HFI_END};
}

static bool scan(hfi_fixture_t *d) {
	hfi_sat_t *s = d->state;
	// Every scan finds the rotor the way the first one did.
	int8_t prefer = d->prefer;
	hfi_sat_init(s, d->cfg, (hfi_cal_t){0});
	s->prefer = prefer;
	s->raw = true;
	s->share = 1.f;
	s->sweeps = CAL_SWEEPS;
	return d->execute(d, scan_step, NULL) && s->status == HFI_TRACKING;
}

// Hold the angle of the estimator and turn the carrier through all
// directions instead.
static void turn_carrier(hfi_sat_t *s) {
	s->open = true;
	s->level = s->volts / s->amps_inv;
	s->wave = (hfi_vec_t){1.f, 0.f};
	s->skip = 3;
}

// How far a line is from an angle, and whether by its other end.
static float fold(float off, bool *flip) {
	utils_norm_angle_rad_call(&off);
	*flip = fabsf(off) > .5f * (float)M_PI;
	if (*flip) {
		off += off > 0.f ? -(float)M_PI : (float)M_PI;
	}
	return off;
}

// What the end of a hold tells of the slots of the stator.
typedef struct {
	float lag; // The estimator's rotor past the current, times the saliency
	float stiff; // Carrier volts for the ripple that they give
} cal_hold_t;

// A pull of the rotor to an angle.
typedef struct {
	float to, slow, mark;
	float held; // Where the estimator had the rotor under the current
	float slid; // How far the rotor went on without it
	cal_hold_t hold;
	bool blind; // The estimator does not see this rotor swing
	int periods, still, fall;
} cal_pull_t;

// Whether the rotor has stayed within CAL_QUIET for CAL_WAIT seconds.
static bool quiet(cal_pull_t *o, float dt) {
	float moved = o->slow - o->mark;
	utils_norm_angle_rad_call(&moved);
	if (fabsf(moved) > CAL_QUIET) {
		o->mark = o->slow;
		o->still = 0;
	}
	return ++o->still * dt > CAL_WAIT;
}

// Scan, then hold a current at the angle while the estimator follows the
// rotor. The current stays where it is whatever the estimator finds: its
// angle only turns the current against the swing of the rotor.
static hfi_drive_t pull_step(hfi_fixture_t *d, void *pattern, int k) {
	(void)k;
	cal_pull_t *o = pattern;
	hfi_sat_t *s = d->state;
	if (s->status != HFI_TRACKING) {
		return (hfi_drive_t){.mode = s->status == HFI_ACQUIRING ? HFI_PROBE : HFI_END};
	}
	float t = o->periods++ * d->cfg->dt;
	if (t == 0.f) {
		o->slow = o->mark = s->angle;
		if (o->blind) {
			// An angle that wanders would take the current with it
			// and throw the rotor about.
			turn_carrier(s);
		}
	}
	float ahead = s->angle - o->slow;
	utils_norm_angle_rad_call(&ahead);
	o->slow += d->cfg->dt * (1.f / CAL_AGO) * ahead;
	utils_norm_angle_rad_call(&o->slow);
	if (!o->fall) {
		float stiff = s->volts / s->ripple;
		o->hold.stiff = t == 0.f ? stiff : o->hold.stiff + d->cfg->dt * (1.f / CAL_STIFF) * (stiff - o->hold.stiff);
	}
	float level = t * (1.f / CAL_RAMP);
	if (o->fall) {
		level = 1.f - (o->periods - o->fall) * d->cfg->dt * (1.f / CAL_RAMP);
		if (level <= 0.f) {
			if (s->saliency < CAL_STRONG) {
				return (hfi_drive_t){.mode = HFI_END};
			}
			if (quiet(o, d->cfg->dt) || level < -CAL_SETTLE * (1.f / CAL_RAMP)) {
				o->slid = o->slow - o->held;
				utils_norm_angle_rad_call(&o->slid);
				return (hfi_drive_t){.mode = HFI_END};
			}
			level = 0.f;
		}
	} else if (level >= 1.f) {
		level = 1.f;
		if ((!o->blind && quiet(o, d->cfg->dt)) || t > CAL_RAMP + CAL_HOLD) {
			o->fall = o->periods;
			o->held = o->slow;
			if (!o->blind) {
				bool flip;
				o->hold.lag = fold(o->held - o->to, &flip) * s->saliency;
			}
			o->still = 0;
		}
	}
	ahead *= CAL_LEAD;
	float at = o->to - s->angle - (ahead > CAL_BAND ? CAL_BAND : ahead < -CAL_BAND ? -CAL_BAND : ahead);
	level *= CAL_ALIGN_CURRENT * d->cfg->current;
	return (hfi_drive_t){.mode = HFI_PROBE, .id = level * cosf(at), .iq = level * sinf(at)};
}

// slid is how far the rotor went on once the current was gone.
static bool pull(hfi_fixture_t *d, float to, float *slid, cal_hold_t *hold) {
	hfi_sat_t *s = d->state;
	cal_pull_t o = {.to = to};
	// The scan before this pull found the rotor by its pole vector. The
	// estimator would follow a line that is not the rotor.
	o.blind = s->polar;
	hfi_sat_init(s, d->cfg, (hfi_cal_t){0});
	s->raw = true;
	s->share = 1.f;
	s->sweeps = CAL_SWEEPS;
	bool done = d->execute(d, pull_step, &o);
	s->open = false;
	*slid = o.slid;
	*hold = o.hold;
	return done;
}

static inline hfi_vec_t mul(hfi_vec_t a, hfi_vec_t b) {
	return (hfi_vec_t){a.x * b.x - a.y * b.y, a.x * b.y + a.y * b.x};
}

static inline hfi_vec_t conj_v(hfi_vec_t a) {
	return (hfi_vec_t){a.x, -a.y};
}

// Whether a point of the profile has its steps for either sign.
static bool load_full(const cal_load_t *o, int level) {
	return o->bin[0][level - 1].w > CAL_MIN_STEPS && o->bin[1][level - 1].w > CAL_MIN_STEPS;
}

// The steps that a point has for both signs together.
static float load_steps(const cal_load_t *o, int level) {
	return o->bin[0][level - 1].w + o->bin[1][level - 1].w;
}

// Reverse the q current between either sign of each point of the profile,
// from the top down, with the carrier turning through all directions.
// Each period is counted at the point nearest to its current. The
// current reverses as fast as the voltage moves it, too fast for a free
// rotor to follow, and once it has given the rotor as much momentum as it
// took away: what CAL_STAY periods at the point give. A current that
// stops short of the point, or is late, then takes as much longer, and
// the rotor stays where it is. A slow current fills the points below on
// its way, and those are left out.
static hfi_drive_t load_step(hfi_fixture_t *d, void *pattern, int k) {
	cal_load_t *o = pattern;
	hfi_sat_t *s = d->state;
	float q = (s->axis.x * s->current.y - s->axis.y * s->current.x) / o->step;
	int n = (int)(fabsf(q) + .5f);
	// The steps since the last period belong to the present current,
	// unless it is on its way.
	if (n <= HFI_SAT_POINTS && fabsf(q - o->was) < CAL_NEAR && !o->rest) {
		cal_bin_t *b = n ? &o->bin[q < 0.f][n - 1] : &o->idle;
		b->p.x += s->sum[0].x;
		b->p.y += s->sum[0].y;
		b->q.x += s->sum[1].x;
		b->q.y += s->sum[1].y;
		b->r.x += s->sum[2].x;
		b->r.y += s->sum[2].y;
		b->w += s->pole_sq;
		b->at += s->pole_sq * fabsf(q);
	}
	o->was = q;
	s->sum[0] = s->sum[1] = s->sum[2] = (hfi_vec_t){0};
	s->pole_sq = 0.f;
	if (o->rest) {
		// Let the current fall before the bridge brakes.
		float left = s->current.x * s->current.x + s->current.y * s->current.y;
		if (o->rest > 1) {
			o->rest--;
		} else if (left < .0625f * d->cfg->current * d->cfg->current || k >= 2 * CAL_PERIODS_MAX) {
			return (hfi_drive_t){.mode = HFI_END};
		}
		return (hfi_drive_t){.mode = HFI_OPEN, .volts = o->volts};
	}
	// Momentum that the rotor has from this point of the profile, in
	// steps of the profile times periods.
	o->moved += q;
	float gone = o->way * o->moved;
	if (o->level ? gone >= (o->closing ? 0.f : o->top) : k >= CAL_IDLE) {
		if (!o->level || o->closing) {
			// The rotor is at rest. A current that did not get to its
			// point needs more momentum for that. The next point that
			// needs steps begins with the sign that this one ended with.
			int next = o->level ? o->level : HFI_SAT_POINTS;
			float top = .5f * CAL_STAY * next;
			if (o->level && !load_full(o, next)) {
				top = load_steps(o, next) - o->had < CAL_WAVES * CAL_GROWN ? 2.f * o->top : o->top;
			} else {
				while (next && (next == o->level || load_full(o, next))) {
					top = .5f * CAL_STAY * --next;
				}
			}
			o->done = !next;
			o->level = next;
			o->closing = false;
			o->waves = 0;
			o->moved = 0.f;
			o->top = top;
			o->had = next ? load_steps(o, next) : 0.f;
		} else {
			// Every few waves the rotor comes to rest.
			o->way = -o->way;
			o->closing = o->way > 0 && ++o->waves >= CAL_WAVES;
		}
	}
	if (o->done || k >= CAL_PERIODS_MAX) {
		o->rest = CAL_REST;
		return (hfi_drive_t){.mode = HFI_OPEN, .volts = o->volts};
	}
	// The d current follows the q current that flows, as it does in use.
	float along = fabsf(q) < HFI_SAT_POINTS ? fabsf(q) : HFI_SAT_POINTS;
	return (hfi_drive_t){.mode = HFI_OPEN, .id = max_f(o->bias * along * o->step, o->least),
			.iq = o->way * o->level * o->step, .volts = o->volts};
}

// From d = G0 r + G2 conj(r), the two sums are P = G0 R + G2 W and
// Q = G0 W + G2 conj(R). The angle of G2 is twice that of the axis of
// largest response. The axis turns one way for positive q current and as
// far the other way for negative, so seen from the pole the response
// across it is half the difference of the two.

static bool load_sum(const cal_load_t *o, cal_turn_t *sum, float *weakest, hfi_vec_t from) {
	*weakest = 1.f;
	for (int k = 0; k < HFI_SAT_POINTS; k++) {
		hfi_vec_t g[2];
		float g0 = 0.f, g2 = 0.f, at = 0.f;
		for (int i = 0; i < 2; i++) {
			const cal_bin_t *b = &o->bin[i][k];
			float det = b->w * b->w - (b->r.x * b->r.x + b->r.y * b->r.y);
			if (!(b->w > CAL_MIN_STEPS && det > .1f * b->w * b->w)) {
				return false;
			}
			hfi_vec_t qr = mul(b->q, b->r), pr = mul(b->p, conj_v(b->r));
			g[i] = mul((hfi_vec_t){(b->p.x * b->w - qr.x) / det, (b->p.y * b->w - qr.y) / det}, from);
			g0 += (b->q.x * b->w - pr.x) / det;
			g2 += sqrtf(g[i].x * g[i].x + g[i].y * g[i].y);
			at += .5f * b->at / b->w;
		}
		sum->turn[k].x += (g[0].x + g[1].x) / g0;
		sum->turn[k].y += (g[0].y - g[1].y) / g0;
		sum->at[k] += at;
		float saliency = 2.f * g2 / (g0 + g2);
		if (saliency < *weakest) {
			*weakest = saliency;
		}
	}
	sum->count++;
	return true;
}

// What a carrier on the pole draws across itself, of the G0 + G2 that it
// draws along itself, is x (cross[0] + cross[1] x) with the q current at x
// parts of the largest. Fit both terms to the currents that were reached.
static bool load_fit(const cal_turn_t *sum, float *cross, float *weakest) {
	*weakest = 1.f;
	float s11 = 0.f, s12 = 0.f, s22 = 0.f, t1 = 0.f, t2 = 0.f;
	for (int k = 0; k < HFI_SAT_POINTS; k++) {
		float along = 1.f + sum->turn[k].x / sum->count;
		// What is left of the saliency for an estimate on the pole.
		float left = 2.f - 2.f / along;
		if (left < *weakest) {
			*weakest = left;
		}
		float found = sum->turn[k].y / sum->count / along;
		float x = sum->at[k] / sum->count * (1.f / HFI_SAT_POINTS), xx = x * x;
		s11 += xx;
		s12 += xx * x;
		s22 += xx * xx;
		t1 += x * found;
		t2 += xx * found;
	}
	// Currents that are all alike do not tell the terms apart.
	float det = s11 * s22 - s12 * s12;
	if (!(det > .01f * s11 * s22)) {
		return false;
	}
	cross[0] = (t1 * s22 - t2 * s12) / det;
	cross[1] = (t2 * s11 - t1 * s12) / det;
	return true;
}

// Measure under load with the rotor at the angle that the estimator has,
// and add the result to the sum.
static hfi_cal_result_t load(hfi_fixture_t *d, float bias, float least, cal_turn_t *sum, float *weakest) {
	_Static_assert(sizeof(cal_load_t) <= sizeof(foc_cal_scratch), "The load test needs more scratch");
	cal_load_t *op = (cal_load_t *)foc_cal_scratch;
	hfi_sat_t *s = d->state;
	*op = (cal_load_t){.bias = bias, .way = 1, .volts = d->volts, .least = least * d->load,
			.step = d->load * hfi_sat_span(bias, least) * (1.f / HFI_SAT_POINTS)};
	// The carrier is the unit of the measurement. It has to fit beside
	// the voltage that drives the current.
	hfi_sat_set_volts(s, min_f(s->volts, d->carrier));
	turn_carrier(s);
	s->sum[0] = s->sum[1] = s->sum[2] = (hfi_vec_t){0};
	s->pole_sq = 0.f;
	bool done = d->execute(d, load_step, op);
	s->open = false;
	if (!done) {
		return HFI_CAL_ABORTED;
	}
	hfi_vec_t from = mul(s->axis, s->axis);
	from.y = -from.y;
	bool fit = op->done && load_sum(op, sum, weakest, from);
	if (fit) {
		// What an estimate on the pole has along the profile, and
		// without q current.
		float cross[HFI_SAT_TERMS], left;
		if (load_fit(sum, cross, &left)) {
			*weakest = left;
		}
		const cal_bin_t *b = &op->idle;
		float det = b->w * b->w - (b->r.x * b->r.x + b->r.y * b->r.y);
		if (b->w > .25f * CAL_MIN_STEPS && det > .1f * b->w * b->w) {
			hfi_vec_t qr = mul(b->q, b->r), pr = mul(b->p, conj_v(b->r));
			hfi_vec_t g = mul((hfi_vec_t){(b->p.x * b->w - qr.x) / det, (b->p.y * b->w - qr.y) / det}, from);
			float g0 = (b->q.x * b->w - pr.x) / det;
			left = 2.f * g.x / (g0 + g.x);
			if (left < *weakest) {
				*weakest = left;
			}
		}
	}
	return fit ? HFI_CAL_OK : HFI_CAL_FIT;
}

// How far the scan is from where the rotor should be. The rotor stayed
// where it was pulled to, or it went on as the estimator saw, whichever
// the scan is nearer to. The estimator can see a slide that was none.
static float place(float off, float *slid, bool *flip) {
	bool other;
	float stayed = fold(off, &other), went = fold(off - *slid, flip);
	if (fabsf(stayed) > fabsf(went)) {
		return went;
	}
	*slid = 0.f;
	*flip = other;
	return stayed;
}

// The slots of the stator make both responses of the carrier swing six
// times in a turn of the rotor: the one along the carrier as the cosine of
// six times the angle, and the one across it, which the estimator takes
// for an angle, as the sine. The holds are a third of that swing apart. A
// rotor that cogs or sticks lags the current as well, which only the
// angle shows. So the two must agree in sign, and the smaller one counts.
static float slots(const cal_hold_t *hold, float to) {
	float ls = 0.f, lc = 0.f, vc = 0.f, v = 0.f;
	for (int i = 0; i < CAL_PLACES; i++) {
		float at = 6.f * (to + i * CAL_PLACE), sn = sinf(at), cs = cosf(at);
		ls -= hold[i].lag * sn;
		lc += hold[i].lag * cs;
		vc -= hold[i].stiff * cs;
		v += hold[i].stiff;
	}
	float a = (2.f / CAL_PLACES) * ls, b = 2.f * vc / v;
	// The sine alone fits the angles that the slots give.
	if (fabsf(lc) > CAL_SLOT_SINE * fabsf(ls) || !(a * b > 0.f)) {
		return 0.f;
	}
	return fabsf(a) < fabsf(b) ? a : b;
}

// Scan, pull the rotor to a known angle and scan again. The second scan
// has a known pole. It gives the sign of the saturation and the saliency.
// Then measure how load turns the axis of largest response, and whether d
// current keeps more of the saliency.
hfi_cal_result_t hfi_calibrate(hfi_fixture_t *d, hfi_cal_t *result) {
	hfi_sat_t *s = d->state;
	d->prefer = 0;
	if (!scan(d)) {
		return s->status == HFI_NO_RESPONSE ? HFI_CAL_WEAK : HFI_CAL_ABORTED;
	}
	// A rotor found by its pole vector stays found that way.
	d->prefer = s->polar;
	float angle = s->angle + CAL_TURN, to, off, slid;
	utils_norm_angle_rad_call(&angle);
	to = angle;
	bool flip;
	cal_hold_t hold[CAL_PLACES];
	for (int i = 0;; i++) {
		if (!pull(d, to, &slid, &hold[0])) {
			return HFI_CAL_ABORTED;
		}
		if (!scan(d)) {
			return s->status == HFI_NO_RESPONSE ? HFI_CAL_WEAK : HFI_CAL_ABORTED;
		}
		d->prefer = s->polar ? 1 : -1;
		off = place(s->angle - angle, &slid, &flip);
		if (fabsf(off) < CAL_ALIGNED) {
			break;
		}
		// The pole vector is the rotor, wherever the current left it.
		if (s->polar && fabsf(off) < CAL_BEHIND) {
			break;
		}
		if (i == CAL_TRIES - 1 || fabsf(off) > CAL_BEHIND) {
			return HFI_CAL_MOTION;
		}
		// A rotor at rest away from the current stays as far from it
		// wherever the current goes: friction holds it there, or the
		// reluctance of a rotor with much saliency. Lead the current by
		// as much.
		to -= off;
	}
	float lead = to - angle;
	// Dead time shows as a pole toward the nearest phase. It can outweigh
	// the pole of a rotor that saturates little, but not over the places
	// that the rotor goes to: they are spread over the phases.
	float north = flip ? -s->pole : s->pole, spread = s->pole * s->pole / (s->snr * s->snr + 1e-9f);
	if (!s->polar && s->saliency < CAL_WEAKEST) {
		return HFI_CAL_WEAK;
	}
	if (flip) {
		// Report the pole, not the line.
		s->angle += s->angle > 0.f ? -(float)M_PI : (float)M_PI;
	}
	hfi_cal_t cal = {.invert = (s->pole < 0.f) != flip, .load = d->load};
	// The rotor is where it was pulled to and went on to. The line of
	// largest response can lie some way off the pole, and a current across
	// that line would turn the rotor. Later scans tell how far the rotor
	// moved.
	float pole = angle + slid, first = s->angle - slid, line = s->angle, best = 0.f, weakest;
	bool polar = s->polar;
	if (polar) {
		pole = first = s->angle;
	}
	static const float bias[] = {0.f, .3f, .6f, .6f, .6f, 1.f, 1.f}, least[] = {0.f, 0.f, 0.f, .3f, .6f, .3f, .6f};
	utils_norm_angle_rad_call(&pole);
	cal_turn_t sum = {0};
	for (unsigned i = 0; i < sizeof(bias) / sizeof(bias[0]) && best < CAL_STRONG; i++) {
		// A rotor found by its pole vector has only the saliency that the
		// d current makes. What its slots add to the response turns the
		// estimate the more the less of it there is.
		if (i > 2 && !polar && best >= CAL_ENOUGH) {
			break;
		}
		if (i) {
			if (!scan(d)) {
				return HFI_CAL_ABORTED;
			}
			bool other;
			float turn = fold(s->angle - line, &other);
			pole += turn;
			line += turn;
			utils_norm_angle_rad_call(&pole);
		}
		s->angle = pole;
		cal_turn_t one = {0};
		hfi_cal_result_t code = load(d, bias[i], least[i], &one, &weakest);
		if (code == HFI_CAL_FIT && i > 2) {
			continue;
		}
		if (code) {
			return code;
		}
		// Only a strong motor runs without d current.
		if (i < 2 || weakest > best) {
			best = weakest;
			cal.bias = bias[i];
			cal.floor = least[i];
			sum = one;
		}
	}
	for (int i = 1; i < CAL_PLACES; i++) {
		float next = angle + i * CAL_PLACE;
		utils_norm_angle_rad_call(&next);
		if (!pull(d, next + lead, &slid, &hold[i]) || !scan(d)) {
			return HFI_CAL_ABORTED;
		}
		bool other;
		if (fabsf(place(s->angle - first - i * CAL_PLACE, &slid, &other)) > CAL_PLACE_NEAR) {
			break;
		}
		next += slid;
		if (polar) {
			next += fold(s->angle - next, &other);
		}
		north += other ? -s->pole : s->pole;
		spread += s->pole * s->pole / (s->snr * s->snr + 1e-9f);
		float floor = cal.floor;
		pole = s->angle = next;
		cal_turn_t one = {0};
		hfi_cal_result_t code = load(d, cal.bias, floor, &one, &weakest);
		if (code == HFI_CAL_FIT) {
			break;
		}
		if (code) {
			return code;
		}
		for (int k = 0; k < HFI_SAT_POINTS; k++) {
			sum.turn[k].x += one.turn[k].x;
			sum.turn[k].y += one.turn[k].y;
			sum.at[k] += one.at[k];
		}
		sum.count++;
	}
	if (!load_fit(&sum, cal.cross, &weakest)) {
		return HFI_CAL_FIT;
	}
	// A rotor that the estimator did not follow tells nothing of the slots.
	cal.slot = polar || sum.count < CAL_PLACES ? 0.f : slots(hold, to);
	if (north * north < HFI_SAT_POLE_CONFIDENCE * HFI_SAT_POLE_CONFIDENCE * spread) {
		return HFI_CAL_AMBIGUOUS;
	}
	cal.invert = north < 0.f;
	// Report the pole for the caller to compare with the rotor.
	s->angle = pole;
	*result = cal;
	return HFI_CAL_OK;
}
