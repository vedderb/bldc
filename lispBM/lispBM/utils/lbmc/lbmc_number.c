/*
    Copyright 2026 Joel Svensson        svenssonjoel@yahoo.se

    This program is free software: you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation, either version 3 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program.  If not, see <http://www.gnu.org/licenses/>.
*/

/* Number literals following the rules of the LispBM tokenizer
   (src/tokpar.c): optional '-', decimal or 0x hex digits, optional
   fraction (makes it a float), optional type suffix.

   TODO: this is a sketch. It should be checked against tokpar.c in
   detail (exponents, overflow behaviour, accepted character set) and
   ideally tokpar.c should use this function so that there is a single
   source of truth. */

#include <string.h>
#include <stdlib.h>
#include <locale.h>
#include "lbmc.h"

typedef struct { const char *s; lbmc_num_type_t t; } suffix_t;

static const suffix_t suffixes[] = {
  {"f64", LBMC_NUM_F64}, {"f32", LBMC_NUM_F32},
  {"i64", LBMC_NUM_I64}, {"u64", LBMC_NUM_U64},
  {"i32", LBMC_NUM_I32}, {"u32", LBMC_NUM_U32},
  {"i",   LBMC_NUM_I},   {"u",   LBMC_NUM_U},
  {"b",   LBMC_NUM_BYTE},
};

static bool is_digit(char ch, bool hex) {
  if (ch >= '0' && ch <= '9') return true;
  return hex && ((ch >= 'a' && ch <= 'f') || (ch >= 'A' && ch <= 'F'));
}

static unsigned int digit_val(char ch) {
  if (ch >= '0' && ch <= '9') return (unsigned int)(ch - '0');
  if (ch >= 'a' && ch <= 'f') return (unsigned int)(ch - 'a' + 10);
  return (unsigned int)(ch - 'A' + 10);
}

bool lbmc_parse_number(const char *s, size_t len, lbmc_number_t *out) {
  size_t i = 0;
  bool neg = false;
  bool hex = false;
  bool is_float = false;

  if (i < len && s[i] == '-') { neg = true; i ++; }
  if (i + 1 < len && s[i] == '0' && (s[i + 1] == 'x' || s[i + 1] == 'X')) {
    hex = true;
    i += 2;
  }
  size_t digits_start = i;
  uint64_t acc = 0;
  bool overflow = false;
  while (i < len && is_digit(s[i], hex)) {
    if (acc > (UINT64_MAX - digit_val(s[i])) / (hex ? 16u : 10u)) overflow = true;
    acc = acc * (hex ? 16u : 10u) + digit_val(s[i]);
    i ++;
  }
  if (i == digits_start && !(!hex && neg && i < len && s[i] == '.')) return false;
  size_t num_end = i;
  if (!hex && i < len && s[i] == '.') {
    is_float = true;
    i ++;
    size_t frac_start = i;
    while (i < len && is_digit(s[i], false)) i ++;
    if (i == frac_start) return false;
    if (i < len && s[i] == 'e') {
      i ++;
      if (i < len && s[i] == '-') i ++;
      size_t exp_start = i;
      while (i < len && is_digit(s[i], false)) i ++;
      if (i == exp_start) return false;
    }
    num_end = i;
  }

  lbmc_num_type_t t = is_float ? LBMC_NUM_F32 : LBMC_NUM_I;
  if (i < len) {
    bool found = false;
    for (unsigned int k = 0; k < sizeof(suffixes) / sizeof(suffixes[0]); k ++) {
      size_t sl = strlen(suffixes[k].s);
      if (len - i == sl && memcmp(s + i, suffixes[k].s, sl) == 0) {
        t = suffixes[k].t;
        found = true;
        break;
      }
    }
    if (!found) return false;
  }
  if (is_float && t != LBMC_NUM_F32 && t != LBMC_NUM_F64) return false;
  /* As the reader, an integer literal beyond 64 bits is an error. */
  if (overflow && !is_float) return false;

  out->type = t;
  if (t == LBMC_NUM_F32 || t == LBMC_NUM_F64) {
    char buf[128];
    size_t n = num_end;
    if (n >= sizeof(buf)) return false;
    memcpy(buf, s, n);
    buf[n] = 0;
    /* strtod expects the decimal point of the C locale, which is a comma
       in many locales when the program has set one (as Qt does on Unix). */
    char *dot = memchr(buf, '.', n);
    if (dot) *dot = localeconv()->decimal_point[0];
    double d = strtod(buf, NULL);
    if (t == LBMC_NUM_F32) out->v.f = (float)d; else out->v.d = d;
  } else if (t == LBMC_NUM_U || t == LBMC_NUM_U32 || t == LBMC_NUM_U64 ||
             t == LBMC_NUM_BYTE) {
    out->v.u = neg ? 0 - acc : acc;
  } else if (t == LBMC_NUM_I && !neg && acc > INT64_MAX) {
    /* The reader reads an i that does not fit an i64 as a u64. Smaller
       ones it promotes itself from the constant's text. */
    out->type = LBMC_NUM_U64;
    out->v.u = acc;
  } else {
    if (t == LBMC_NUM_I && neg && acc > (uint64_t)INT64_MAX + 1) return false;
    out->v.i = (int64_t)(neg ? 0 - acc : acc);
  }
  return true;
}
