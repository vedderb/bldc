// CSV files with a header row, cells padded with spaces and comment lines that start with #.
#ifndef TABLE_H_
#define TABLE_H_

#include <stdbool.h>

typedef struct {
	int rows, cols;
	char **cell; // The header is row 0
} table_t;

// The path is relative to this directory. Exits when the file cannot be read, unless optional.
table_t table_read(const char *path, bool optional);
const char *table_cell(const table_t *t, int row, int col);
// The row with name in the first column, or 0
int table_row(const table_t *t, const char *name);
// Empty for a column that is not there
const char *table_text(const table_t *t, int row, const char *column);
double table_number(const table_t *t, int row, const char *column);

#endif /* TABLE_H_ */
