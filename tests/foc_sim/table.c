#include "table.h"
#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static char *trim(char *s) {
	while (isspace((unsigned char)*s)) {
		s++;
	}
	char *end = s + strlen(s);
	while (end > s && isspace((unsigned char)end[-1])) {
		*--end = 0;
	}
	return s;
}

table_t table_read(const char *path, bool optional) {
	table_t t = {0};
	char line[1024];
	snprintf(line, sizeof(line), "%s/%s", SIM_DIR, path);
	FILE *f = fopen(line, "r");
	if (!f) {
		if (!optional) {
			fprintf(stderr, "Cannot read %s\n", line);
			exit(2);
		}
		return t;
	}

	while (fgets(line, sizeof(line), f)) {
		char *p = trim(line);
		if (!*p || *p == '#') {
			continue;
		}
		if (!t.rows) {
			t.cols = 1;
			for (const char *c = p; *c; c++) {
				t.cols += *c == ',';
			}
		}
		t.cell = realloc(t.cell, (t.rows + 1) * t.cols * sizeof(*t.cell));
		for (int i = 0; i < t.cols; i++) {
			char *cell = strsep(&p, ",");
			t.cell[t.rows * t.cols + i] = strdup(cell ? trim(cell) : "");
		}
		t.rows++;
	}
	fclose(f);
	return t;
}

const char *table_cell(const table_t *t, int row, int col) {
	return t->cell[row * t->cols + col];
}

int table_row(const table_t *t, const char *name) {
	for (int i = 1; i < t->rows; i++) {
		if (!strcmp(table_cell(t, i, 0), name)) {
			return i;
		}
	}
	return 0;
}

const char *table_text(const table_t *t, int row, const char *column) {
	for (int i = 0; row && i < t->cols; i++) {
		if (!strcmp(table_cell(t, 0, i), column)) {
			return table_cell(t, row, i);
		}
	}
	return "";
}

double table_number(const table_t *t, int row, const char *column) {
	return atof(table_text(t, row, column));
}
