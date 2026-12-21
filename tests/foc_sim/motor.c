#include "motor.h"
#include "table.h"
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define SQ(x)			((x) * (x))

/*
 * The magnetics are an energy H(psi_d, psi_q, angle) per phase pair, so that the current
 * is its gradient, the cogging and reluctance torque its angle derivative, and cross
 * saturation is reciprocal without extra conditions.
 *
 * A map has it as the coefficients of a cubic B-spline, relative to a linear motor:
 *
 *   H = scale * current * (0.5 * (x^2 + y^2) + spline(x, y, angle))
 *   x = (psi_d - flux) / scale, y = psi_q / scale
 *
 * The grid has 0.15 between its points. The angles are every 2.5 degrees up to 30 degrees,
 * as H(d, q, angle) = H(d, -q, -angle) and repeats every 60 degrees. A single angle is a
 * motor without slotting.
 *
 * A delta winding also has a current around its loop that the terminals do not show. It adds
 *
 *   (loop - flux(x, y, angle))^2 / (2 * l(x, y, angle))
 *
 * to H, with the flux linkage of the loop, the part of it without a loop current, and its inductance.
 */
#define MAP_STEP		.15
#define MAP_ANGLES		24 // In 60 degrees
#define MAP_EVEN		15
#define MAP_ODD			13

typedef struct {
	char magic[4];
	uint16_t angles, nd, nq, poles;
	float flux, scale, current;
	float limit; // Largest current of the field solution
	float eddy_scale; // Flux that normalizes the bias of the eddy current factors
} map_header_t;

// Square root of the additional reluctance as a function of bias and angle, see eddy_factor
typedef struct {
	float tau, d[MAP_EVEN], q[MAP_EVEN], cross[MAP_ODD];
} map_pole_t;

// Polynomials in x and y with harmonics of the angle, see loop_term
#define LOOP_DEGREE		5
#define LOOP_TERMS		21
#define LOOP_HARMONICS	4
typedef struct {
	float scale, limit; // Of the flux for x and y, and the largest current
	float flux[LOOP_TERMS][LOOP_HARMONICS], l[LOOP_TERMS][LOOP_HARMONICS];
} map_loop_t;

struct motor_map {
	map_header_t h;
	float *coef;
	map_pole_t pole[MOTOR_POLES];
	bool delta;
	map_loop_t loop; // Only in the file of a delta winding
};

static const table_t *motors(void) {
	static table_t t;
	if (!t.rows) {
		t = table_read("motors/motors.csv", false);
	}
	return &t;
}

int motor_count(void) {
	return motors()->rows - 1;
}

int motor_find(const char *name) {
	return table_row(motors(), name) - 1;
}

motor_t motor_get(int num) {
	const table_t *t = motors();
	int i = num + 1;
	motor_t m = {
			.name = table_cell(t, i, 0),
			.r = table_number(t, i, "r") * 1e-3,
			.ld = table_number(t, i, "ld") * 1e-6,
			.lq = table_number(t, i, "lq") * 1e-6,
			.flux = table_number(t, i, "flux") * 1e-3,
			.pairs = table_number(t, i, "pairs"),
			.inertia = table_number(t, i, "inertia") * 1e-4,
			.current = table_number(t, i, "current"),
			.bus = table_number(t, i, "bus"),
			.f_zv = table_number(t, i, "f_zv"),
			.map = table_text(t, i, "map"),
			.turns = table_number(t, i, "turns"),
	};
	if (!*m.map) {
		m.map = NULL;
	}

	static table_t magnetics;
	if (!magnetics.rows) {
		magnetics = table_read("motors/magnetics.csv", false);
	}
	t = &magnetics;
	i = table_row(t, m.name);
	m.norm = table_number(t, i, "norm");
	m.x3 = table_number(t, i, "x3");
	m.xy2 = table_number(t, i, "xy2");
	m.x4 = table_number(t, i, "x4");
	m.x2y2 = table_number(t, i, "x2y2");
	m.y4 = table_number(t, i, "y4");
	m.flux_cos = table_number(t, i, "flux_cos");
	m.flux_sin = table_number(t, i, "flux_sin");
	m.slot = table_number(t, i, "slot");
	m.eddy[0] = (eddy_t){table_number(t, i, "tau") * 1e-6, table_number(t, i, "d"), table_number(t, i, "q")};
	m.eddy[1] = (eddy_t){table_number(t, i, "tau2") * 1e-6, table_number(t, i, "d2"), table_number(t, i, "q2")};
	return m;
}

static const motor_map_t *map_load(const char *name) {
	char path[256];
	snprintf(path, sizeof(path), "%s/motors/%s.map", SIM_DIR, name);
	motor_map_t *m = calloc(1, sizeof(*m));
	FILE *f = fopen(path, "rb");
	bool ok = f && fread(&m->h, sizeof(m->h), 1, f) == 1 && !memcmp(m->h.magic, "FMAP", 4) &&
			m->h.poles <= MOTOR_POLES;
	if (ok) {
		size_t n = (size_t)m->h.angles * m->h.nd * m->h.nq;
		m->coef = malloc(n * sizeof(*m->coef));
		ok = fread(m->coef, sizeof(*m->coef), n, f) == n &&
				fread(m->pole, sizeof(*m->pole), m->h.poles, f) == m->h.poles;
		m->delta = ok && fread(&m->loop, sizeof(m->loop), 1, f) == 1;
	}
	if (!ok) {
		fprintf(stderr, "Cannot read the motor map %s\n", path);
		exit(1);
	}
	fclose(f);
	return m;
}

// Cubic B-spline weights and their derivatives. Returns the index of the first of four.
static int basis(double v, double *b, double *d) {
	int i = (int)floor(v);
	double t = v - i, u = 1. - t;
	b[0] = u * u * u / 6.;
	b[1] = (4. - t * t * (6. - 3. * t)) / 6.;
	b[2] = (4. - u * u * (6. - 3. * u)) / 6.;
	b[3] = t * t * t / 6.;
	d[0] = -.5 * u * u;
	d[1] = t * (1.5 * t - 2.);
	d[2] = u * (2. - 1.5 * u);
	d[3] = .5 * t * t;
	return i - 1;
}

static double clamp(double x, double lo, double hi) {
	return x > lo ? (x < hi ? x : hi) : lo;
}

// Current of the map and the derivative of H by the angle
static vec_t map_current(const motor_map_t *map, vec_t psi, double angle, double *dh, bool *outside) {
	const map_header_t *h = &map->h;
	double x = (psi.x - h->flux) / h->scale, y = psi.y / h->scale;
	double u = x / MAP_STEP + h->nd / 2 + 2, v = y / MAP_STEP + h->nq / 2;
	double bx[4], dx[4], by[4], dy[4], bt[4] = {1.}, dt[4] = {0.};
	int i = basis(clamp(u, 1., h->nd - 2.001), bx, dx);
	int j = basis(clamp(v, 1., h->nq - 2.001), by, dy);
	int k = 0, planes = 1;
	if (h->angles > 1) {
		k = basis(remainder(angle, M_PI / 3.) * (3. * MAP_ANGLES / M_PI), bt, dt) + MAP_ANGLES;
		planes = 4;
	}

	double hx = 0., hy = 0., ht = 0.;
	for (int t = 0; t < planes; t++) {
		// The second half of the angles is the mirror image of the first
		int plane = (k + t) % MAP_ANGLES;
		bool mirror = plane >= h->angles;
		if (mirror) {
			plane = MAP_ANGLES - plane;
		}
		double sx = 0., sy = 0., st = 0.;
		for (int r = 0; r < 4; r++) {
			const float *row = &map->coef[(plane * h->nd + i + r) * h->nq + (mirror ? h->nq - 1 - j : j)];
			double a = 0., b = 0.;
			for (int c = 0; c < 4; c++) {
				double z = mirror ? row[-c] : row[c];
				a += by[c] * z;
				b += dy[c] * z;
			}
			sx += dx[r] * a;
			sy += bx[r] * b;
			st += bx[r] * a;
		}
		hx += bt[t] * sx;
		hy += bt[t] * sy;
		ht += dt[t] * st;
	}

	vec_t res = {h->current * (x + hx / MAP_STEP), h->current * (y + hy / MAP_STEP)};
	*dh = h->scale * h->current * ht * (3. * MAP_ANGLES / M_PI);
	*outside = u < 1. || u >= h->nd - 2. || v < 1. || v >= h->nq - 2. ||
			fabs(res.x) > h->limit || fabs(res.y) > h->limit;
	return res;
}

// The same for the energy polynomial of a motor without a map
static vec_t polynomial_current(const motor_t *m, vec_t psi, double angle, double *dh) {
	double c = 0., s = 0.;
	if (m->flux_cos != 0. || m->flux_sin != 0. || m->slot != 0.) {
		c = cos(6. * angle);
		s = sin(6. * angle);
	}
	double x = (psi.x - m->flux * (1. + m->flux_cos * c)) / (m->ld * m->norm);
	double y = (psi.y - m->flux * m->flux_sin * s) / (m->lq * m->norm);
	double rho = m->lq / m->ld;
	double kd = 1. + m->slot * c, kq = 1. - m->slot * c;
	vec_t i = {
			m->norm * (x * (kd + x * (3. * m->x3 + 4. * m->x4 * x)) + y * y * (rho * m->xy2 + 2. * m->x2y2 * x)),
			m->norm * y * (kq + 2. * m->xy2 * x + 4. * m->y4 * y * y + 2. * m->x2y2 / rho * x * x)};
	*dh = -3. * SQ(m->norm) * m->ld * m->slot * s * (x * x - rho * y * y) +
			6. * m->flux * (i.x * m->flux_cos * s - i.y * m->flux_sin * c);
	return i;
}

// The factors of the eddy currents in a map are polynomials in the bias, and in the sixth and
// twelfth harmonic of the angle. That of the axes is even in the q flux, that between them odd.
typedef struct {
	double x, y, c, s, c2, s2;
} bias_t;

static double even(const float *a, const bias_t *b) {
	double x = b->x, y = b->y, yy = y * y;
	return a[0] + x * (a[1] + x * a[2]) + yy * (a[3] + x * a[4] + yy * a[5]) +
			b->c * (a[6] + a[7] * x + a[8] * yy) + b->s * y * (a[9] + a[10] * x) +
			b->c2 * (a[11] + a[12] * x + a[13] * yy) + b->s2 * y * a[14];
}

static double odd(const float *a, const bias_t *b) {
	double x = b->x, y = b->y, yy = y * y;
	return y * (a[0] + x * a[1] + yy * a[2] + b->c * (a[6] + a[7] * x) + b->c2 * (a[11] + a[12] * x)) +
			b->s * (a[3] + a[4] * x + a[5] * yy) + b->s2 * (a[8] + a[9] * x + a[10] * yy);
}

static int pole_num(const shaft_t *s) {
	return s->map && s->map->h.poles ? s->map->h.poles : s->m.eddy[1].tau > 0. ? 2 : s->m.eddy[0].tau > 0.;
}

static double pole_tau(const shaft_t *s, int i) {
	return s->map && s->map->h.poles ? s->map->pole[i].tau : s->m.eddy[i].tau;
}

// Currents that the eddy currents draw until the flux has settled
static vec_t eddy_current(const shaft_t *s) {
	vec_t i = {0., 0.};
	int n = pole_num(s);
	if (!(s->map && s->map->h.poles)) {
		for (int k = 0; k < n; k++) {
			i.x += s->m.eddy[k].d / s->m.ld * s->lag[k].x;
			i.y += s->m.eddy[k].q / s->m.lq * s->lag[k].y;
		}
		return i;
	}

	double turns = s->m.turns, scale = 1. / (turns * s->map->h.eddy_scale);
	double x = (s->dq.x - s->m.flux) * scale, y = s->dq.y * scale;
	double c = cos(6. * s->angle), v = sin(6. * s->angle);
	bias_t b = {x / sqrt(1. + .65 * x * x), y / sqrt(1. + .3 * y * y), c, v, c * c - v * v, 2. * c * v};
	for (int k = 0; k < n; k++) {
		const map_pole_t *p = &s->map->pole[k];
		double d = even(p->d, &b), q = even(p->q, &b), z = odd(p->cross, &b);
		vec_t r = s->lag[k];
		double u = d * r.x + z * r.y, w = z * r.x + q * r.y;
		i.x += d * u + z * w;
		i.y += z * u + q * w;
	}
	return (vec_t){i.x / SQ(turns), i.y / SQ(turns)};
}

// A polynomial of the loop and its derivatives
typedef struct {
	double value, x, y, angle;
} loop_term_t;

static loop_term_t loop_term(const float w[][LOOP_HARMONICS], int harmonic, double x, double y, double angle) {
	double c[LOOP_HARMONICS], s[LOOP_HARMONICS], xn[LOOP_DEGREE + 1] = {1.}, yn[LOOP_DEGREE + 1] = {1.};
	for (int k = 0; k < LOOP_HARMONICS; k++) {
		c[k] = cos((harmonic + 6 * k) * angle);
		s[k] = sin((harmonic + 6 * k) * angle);
	}
	for (int i = 1; i <= LOOP_DEGREE; i++) {
		xn[i] = xn[i - 1] * x;
		yn[i] = yn[i - 1] * y;
	}
	loop_term_t p = {0};
	for (int n = 0; n <= LOOP_DEGREE; n++) {
		for (int j = 0, i = n; j <= n; j++, i--, w++) {
			double a = 0., b = 0.;
			for (int k = 0; k < LOOP_HARMONICS; k++) {
				a += (*w)[k] * (j & 1 ? s[k] : c[k]);
				b += (*w)[k] * (j & 1 ? c[k] : -s[k]) * (harmonic + 6 * k);
			}
			p.value += a * xn[i] * yn[j];
			p.angle += b * xn[i] * yn[j];
			p.x += i ? a * i * xn[i - 1] * yn[j] : 0.;
			p.y += j ? a * j * xn[i] * yn[j - 1] : 0.;
		}
	}
	return p;
}

typedef struct {
	double flux; // Without a current around the loop
	double i;
	vec_t i_dq; // What it adds to the current at the terminals and to dh
	double dh;
	bool outside;
} loop_t;

static loop_t loop_current(const shaft_t *s, vec_t psi, double angle) {
	const map_loop_t *m = &s->map->loop;
	double x = (psi.x - s->m.flux) / m->scale, y = psi.y / m->scale;
	angle += M_PI / 6.; // Of the windings between the terminals
	loop_term_t flux = loop_term(m->flux, 3, x, y, angle), l = loop_term(m->l, 0, x, y, angle);
	double i = (s->loop - flux.value) / l.value;
	return (loop_t){
			.flux = flux.value,
			.i = i,
			.i_dq = {-i * (flux.x + .5 * i * l.x) / m->scale, -i * (flux.y + .5 * i * l.y) / m->scale},
			.dh = -i * (flux.angle + .5 * i * l.angle),
			.outside = fabs(i) > m->limit || hypot(x, y) > 1.3};
}

// With the magnets at their full flux
static vec_t cold_current(const shaft_t *s, vec_t psi, double angle, double *dh, bool *outside) {
	if (!s->map) {
		*outside = false;
		return polynomial_current(&s->m, psi, angle, dh);
	}
	// The same ampere turns give the same field
	double n = s->m.turns;
	vec_t i = map_current(s->map, (vec_t){psi.x / n, psi.y / n}, angle, dh, outside);
	if (s->map->delta) {
		loop_t l = loop_current(s, psi, angle);
		*dh += l.dh;
		*outside |= l.outside;
		return (vec_t){i.x + l.i_dq.x, i.y + l.i_dq.y};
	}
	return (vec_t){i.x / n, i.y / n};
}

static vec_t static_current(const shaft_t *s, vec_t psi, double angle, double *dh, bool *outside) {
	vec_t i = cold_current(s, psi, angle, dh, outside);
	return (vec_t){i.x + s->demag, i.y};
}

// Currents and torque of the state
static void evaluate(shaft_t *s) {
	double c = cos(s->angle), v = sin(s->angle), dh;
	bool outside;
	s->dq = rotate(s->flux, c, -v);
	s->i_dq = static_current(s, s->dq, s->angle, &dh, &outside);
	s->outside |= outside;
	if (s->map && s->map->delta) {
		s->i_loop = loop_current(s, s->dq, s->angle).i;
	}
	vec_t eddy = eddy_current(s);
	s->i_dq.x += eddy.x;
	s->i_dq.y += eddy.y;
	s->i = rotate(s->i_dq, c, v);
	s->torque = 1.5 * s->m.pairs * (s->dq.x * s->i_dq.y - s->dq.y * s->i_dq.x - dh);
}

static void turn(shaft_t *s, double torque, double dt) {
	if (s->driven) {
		s->angle += dt * (s->speed + .5 * dt * s->accel);
		s->speed += dt * s->accel;
		return;
	}

	// The dry friction cannot turn the shaft
	double k = dt * s->m.pairs / s->m.inertia;
	double speed = s->speed + k * (torque - s->load - s->drag * s->speed / s->m.pairs);
	double stop = k * s->friction;
	speed = fabs(speed) <= stop ? 0. : speed - copysign(stop, speed);
	s->angle += .5 * dt * (s->speed + speed);
	s->speed = speed;
}

// Advance the state with the currents and the torque of the state at
static void advance(shaft_t *s, const shaft_t *at, vec_t v, double dt) {
	vec_t before = s->dq;
	s->flux.x += dt * (v.x - s->r * at->i.x);
	s->flux.y += dt * (v.y - s->r * at->i.y);
	s->loop -= dt * s->m.r * at->i_loop;
	turn(s, at->torque, dt);

	s->dq = rotate(s->flux, cos(s->angle), -sin(s->angle));
	vec_t d = {s->dq.x - before.x, s->dq.y - before.y};
	int n = pole_num(s);
	for (int i = 0; i < n; i++) {
		double u = dt / pole_tau(s, i), decay = exp(-u);
		double k = u < 1e-5 ? 1. - .5 * u : (1. - decay) / u;
		s->lag[i].x = decay * s->lag[i].x + k * d.x;
		s->lag[i].y = decay * s->lag[i].y + k * d.y;
	}
	evaluate(s);
}

void motor_step(shaft_t *s, vec_t v, double dt) {
	shaft_t mid = *s;
	advance(&mid, s, v, .5 * dt);
	advance(s, &mid, v, dt);
}

// Newton iteration with a numeric derivative, from the flux in psi
static bool solve(const shaft_t *s, double angle, vec_t i_dq, vec_t *psi) {
	double dh, step = 1e-5 * s->m.flux;
	bool outside = false, a;
	for (int n = 0; n < 40; n++) {
		vec_t f = static_current(s, *psi, angle, &dh, &outside);
		vec_t e = {i_dq.x - f.x, i_dq.y - f.y};
		if (hypot(e.x, e.y) < 1e-7 * s->m.current) {
			return !outside;
		}
		vec_t d = static_current(s, (vec_t){psi->x + step, psi->y}, angle, &dh, &a);
		vec_t q = static_current(s, (vec_t){psi->x, psi->y + step}, angle, &dh, &a);
		double dd = (d.x - f.x) / step, dq = (q.x - f.x) / step;
		double qd = (d.y - f.y) / step, qq = (q.y - f.y) / step;
		double det = dd * qq - dq * qd;
		if (!(det > 0.)) {
			return false;
		}
		psi->x += (qq * e.x - dq * e.y) / det;
		psi->y += (dd * e.y - qd * e.x) / det;
	}
	return false;
}

vec_t motor_flux(const shaft_t *s, vec_t i_dq) {
	const int steps = 10;
	vec_t psi = {s->m.flux, 0.};
	for (int k = 1; k <= steps; k++) {
		solve(s, s->angle, (vec_t){i_dq.x * k / steps, i_dq.y * k / steps}, &psi);
	}
	return psi;
}

static void settle_open(shaft_t *s, vec_t start) {
	solve(s, s->angle, (vec_t){0., 0.}, &start);
	s->flux = rotate(start, cos(s->angle), sin(s->angle));
	memset(s->lag, 0, sizeof(s->lag));
	evaluate(s);
}

vec_t motor_step_open(shaft_t *s, double dt) {
	vec_t before = s->flux;
	double dh;
	bool outside;
	static_current(s, s->dq, s->angle, &dh, &outside);
	turn(s, -1.5 * s->m.pairs * dh, dt);
	s->loop -= dt * s->m.r * s->i_loop; // Goes on without the bridge
	settle_open(s, s->dq);
	return (vec_t){(s->flux.x - before.x) / dt, (s->flux.y - before.y) / dt};
}

static void settle_rest(shaft_t *s, double flux) {
	settle_open(s, (vec_t){flux, 0.});
	for (int i = 0; i < 10 && s->map && s->map->delta; i++) {
		// No current around the loop either
		s->loop = loop_current(s, s->dq, s->angle).flux;
		settle_open(s, s->dq);
	}
}

void motor_heat(shaft_t *s, double winding, double magnets) {
	const int angles = 12;
	const double flux = (1. - magnets) * s->m.flux;
	s->r *= 1. + winding;
	s->m.r *= 1. + winding;
	s->demag = 0.;
	if (magnets != 0.) {
		// The magnets are a constant current along d, and a weaker one leaves this flux. In field
		// solutions with weaker magnets the iron is as saturated as here. Their flux is the same
		// with little saturation, and falls less with much of it.
		double sum = 0., dh;
		bool outside;
		for (int i = 0; i < angles; i++) {
			sum += cold_current(s, (vec_t){flux, 0.}, i * M_PI / 3. / angles, &dh, &outside).x;
		}
		s->demag = -sum / angles;
	}
	settle_rest(s, flux);
}

void motor_init(shaft_t *s, const motor_t *m, double angle) {
	*s = (shaft_t){.m = *m, .r = m->r, .angle = angle};
	if (m->turns == 0.) {
		s->m.turns = 1.;
	}
	if (m->norm == 0.) {
		s->m.norm = m->current;
	}
	if (m->map) {
		s->map = map_load(m->map);
	}
	settle_rest(s, m->flux);
}
