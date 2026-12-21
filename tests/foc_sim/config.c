#include "config.h"
#include "sim.h"
#include "table.h"
#include "conf_general.h"
#include "confgenerator.h"
#include "hw.h"
#include "mc_interface.h"
#include <math.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
	const char *name;
	size_t offset, size;
	bool real;
} field_t;

#define CONF				((mc_configuration *)0)
#define FIELD(name, member)	{#name, offsetof(mc_configuration, member), sizeof(CONF->member), \
		_Generic(CONF->member, float: true, default: false)},

static const field_t m_fields[] = {
#include "fields.h"
};

const char *const config_calibrated[] = {
		"foc_motor_r", "foc_motor_l", "foc_motor_ld_lq_diff", "foc_motor_flux_linkage",
		"foc_dt_us", "foc_flux_lq", "foc_flux_drop",
		"foc_lc_hfi_current", "foc_lc_hfi_load", "foc_lc_hfi_cross__0", "foc_lc_hfi_cross__1",
		"foc_lc_hfi_slot", "foc_lc_hfi_bias", "foc_lc_hfi_floor", "foc_lc_hfi_invert", NULL
};

static const field_t *find(const char *name) {
	for (size_t i = 0; i < sizeof(m_fields) / sizeof(m_fields[0]); i++) {
		if (!strcmp(m_fields[i].name, name)) {
			return &m_fields[i];
		}
	}
	return NULL;
}

bool config_set(mc_configuration *c, const char *name, const char *value) {
	const field_t *f = find(name);
	char *end;
	double x = strtod(value, &end);
	if (!f || end == value || *end) {
		return false;
	}

	void *p = (char *)c + f->offset;
	if (f->real) {
		*(float *)p = (float)x;
	} else if (f->size == 1) {
		*(uint8_t *)p = (uint8_t)x;
	} else if (f->size == 2) {
		*(uint16_t *)p = (uint16_t)x;
	} else {
		*(int32_t *)p = (int32_t)x;
	}
	return true;
}

bool config_get(const mc_configuration *c, const char *name, double *value) {
	const field_t *f = find(name);
	if (!f) {
		return false;
	}
	const void *p = (const char *)c + f->offset;
	*value = f->real ? (double)*(const float *)p : f->size == 1 ? *(const uint8_t *)p :
			f->size == 2 ? *(const uint16_t *)p : *(const int32_t *)p;
	return true;
}

bool config_load_xml(mc_configuration *c, const char *path) {
	FILE *f = fopen(path, "r");
	if (!f) {
		return false;
	}

	// Each parameter is on a line of its own, as <name>value</name>
	char line[1024], name[64], value[64];
	int found = 0;
	while (fgets(line, sizeof(line), f)) {
		if (sscanf(line, " <%63[^>]>%63[^<]<", name, value) == 2 && strncmp(name, "foc_offsets_", 12)) {
			found += config_set(c, name, value);
		}
	}
	fclose(f);
	return found > 0;
}

void config_board(mc_configuration *c, const motor_t *m) {
	confgenerator_set_defaults_mcconf(c);
	c->motor_type = MOTOR_TYPE_FOC;
	c->l_min_vin = .4 * m->bus;
	c->l_max_vin = 1.5 * m->bus;
	c->l_battery_cut_start = .6 * m->bus;
	c->l_battery_cut_end = .5 * m->bus;

	// sim_boot sets the voltage offsets, and the current sensors have none
	c->foc_offsets_cal_mode = 0;
	for (int i = 0; i < 3; i++) {
		c->foc_offsets_current[i] = 2048;
	}
}

void config_motor(mc_configuration *c, const motor_t *m) {
	config_board(c, m);
	c->foc_f_zv = m->f_zv;
	c->foc_motor_r = m->r;
	c->foc_motor_l = .5 * (m->ld + m->lq);
	c->foc_motor_ld_lq_diff = m->lq - m->ld;
	c->foc_motor_flux_linkage = m->flux;
	c->foc_encoder_ratio = m->pairs;
	c->foc_encoder_offset = 0;
	c->si_motor_poles = 2 * m->pairs;

	// The same as apply_detection in conf_general.c
	c->l_current_max = m->current;
	c->l_current_min = -m->current;
	c->l_abs_current_max = 1.5 * m->current;
	c->l_max_duty = fminf(c->l_max_duty, 1.0f - 2.0f * c->foc_f_zv * (HW_DEAD_TIME_NSEC * 1.0e-9f));
	conf_general_calc_apply_foc_cc_kp_ki_gain(c, 1000.0f);
	c->foc_cc_decoupling = FOC_CC_DECOUPLING_CROSS_BEMF;

	// Only the motor and the current controller limit the current
	c->l_in_current_max = c->l_current_max;
	c->l_in_current_min = c->l_current_min;
	c->l_max_erpm = 1e6;
	c->l_min_erpm = -1e6;
	c->l_erpm_abs_overspeed = 1e6;
}

// The calibration is that of a test board with the same current sensing
#ifdef HW_HAS_PHASE_SHUNTS
#define CALIBRATED		"pronto"
#define CALIBRATED_DEAD	300.
#else
#define CALIBRATED		"duet_xs60"
#define CALIBRATED_DEAD	200.
#endif

bool config_calibration(mc_configuration *c, const motor_t *m) {
	table_t t = table_read("calibration/" CALIBRATED ".csv", true);
	int row = t.rows ? table_row(&t, m->name) : 0;
	if (!row) {
		return false;
	}
	for (int i = 0; config_calibrated[i]; i++) {
		config_set(c, config_calibrated[i], table_text(&t, row, config_calibrated[i]));
	}
	// The rest does not depend on the board
	c->foc_motor_r += sim_resistance(m);
	c->foc_dt_us *= HW_DEAD_TIME_NSEC / CALIBRATED_DEAD;
	conf_general_calc_apply_foc_cc_kp_ki_gain(c, 1000.0f);
	return c->foc_lc_hfi_current > 0.f;
}

void config_transfer(mc_configuration *c) {
	static uint8_t buffer[2 * sizeof(*c)];
	confgenerator_serialize_mcconf(buffer, c);
	confgenerator_deserialize_mcconf(buffer, c);
}

void config_write(mc_configuration *c) {
	const mc_configuration *now = (const mc_configuration *)mc_interface_get_configuration();
	memcpy(c->foc_offsets_voltage, now->foc_offsets_voltage, sizeof(c->foc_offsets_voltage)); // The firmware keeps them
	config_transfer(c);
	mc_interface_set_configuration(c);
}
