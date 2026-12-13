/*
    Copyright 2019, 2021, 2022, 2024 2026 Joel Svensson  svenssonjoel@yahoo.se
                          2022 Benjamin Vedder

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

#include <lbm_memory.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdbool.h>
#include <string.h>
#include <eval_cps.h>
#include <lbm_c_interop.h>

#include "extensions.h"
#include "lbm_utils.h"

static lbm_uint ext_max    = 0;
static lbm_uint next_extension_ix = 0;

lbm_extension_t *extension_table = NULL;
uint32_t lbm_ext_pure_bits[LBM_EXT_PURE_WORDS];

static inline void ext_set_pure_bit(lbm_uint ix, bool pure) {
  if (ix < LBM_EXT_PURE_MAX) {
    if (pure) lbm_ext_pure_bits[ix >> 5] |=  (1u << (ix & 31u));
    else      lbm_ext_pure_bits[ix >> 5] &= ~(1u << (ix & 31u));
  }
}

void lbm_extensions_set_next(lbm_uint i) {
  next_extension_ix = i;
}

lbm_value lbm_extensions_default(lbm_value *args, lbm_uint argn) {
  (void)args;
  (void)argn;
  return ENC_SYM_EERROR;
}

bool lbm_extensions_init(lbm_extension_t *extension_storage, lbm_uint extension_storage_size) {
  if (extension_storage == NULL || extension_storage_size == 0) return false;

  extension_table = extension_storage;
  memset(extension_table, 0, sizeof(lbm_extension_t) * extension_storage_size);
  memset(lbm_ext_pure_bits, 0, sizeof(lbm_ext_pure_bits));

  for (lbm_uint i = 0; i < extension_storage_size; i ++) {
    extension_storage[i].fptr = lbm_extensions_default;
  }

  next_extension_ix = 0;
  ext_max = (lbm_uint)extension_storage_size;

  return true;
}

lbm_uint lbm_get_max_extensions(void) {
  return ext_max;
}

lbm_uint lbm_get_num_extensions(void) {
  return next_extension_ix;
}

extension_fptr lbm_get_extension(lbm_uint sym) {
  lbm_uint ext_id = sym - EXTENSION_SYMBOLS_START;
  extension_fptr res = lbm_extensions_default;
  if (ext_id < ext_max) {
    res = extension_table[ext_id].fptr;
  }
  return res;
}

bool lbm_clr_extension(lbm_uint sym_id) {
  lbm_uint ext_id = SYMBOL_IX(sym_id);
  if (ext_id >= ext_max) {
    return false;
  }
  extension_table[ext_id].name = NULL;
  extension_table[ext_id].fptr = lbm_extensions_default;
  ext_set_pure_bit(ext_id, false);
  return true;
}

bool lbm_lookup_extension_id(char *sym_str, lbm_uint *ix) {
  for (lbm_uint i = 0; i < next_extension_ix; i ++) {
    if(extension_table[i].name) {
      if (str_eq(extension_table[i].name, sym_str)) {
        *ix = i + EXTENSION_SYMBOLS_START;
        return true;
      }
    }
  }
  return false;
}

// Dynamically loaded (lbm) libraries use position independent code:
// So a "ext-..." string could end up
static bool add_extension_impl(const char *sym_str, extension_fptr ext, bool pure) {
  lbm_value symbol;

  // symbol_by_name loops through all symbols. It may be enough
  // to search only the extension table, but unsure what the effect will
  // be if adding an extension with same str-name as a built-in or special
  // form. The extension may override built-in...
  //
  // Check if symbol already exists.
  if (lbm_get_symbol_by_name(sym_str, &symbol)) {
    if (lbm_is_extension(lbm_enc_sym(symbol))) {
      // update the extension entry.
      lbm_uint sym_ix = SYMBOL_IX(symbol);
      extension_table[sym_ix].fptr = ext;
      ext_set_pure_bit(sym_ix, pure);
      return true;
    }
    return false;
  }

  if (next_extension_ix < ext_max) {
    lbm_uint sym_ix = next_extension_ix ++;
    extension_table[sym_ix].name = sym_str;
    extension_table[sym_ix].fptr = ext;
    ext_set_pure_bit(sym_ix, pure);
    return true;
  }
  return false;
}

bool lbm_add_extension(const char *sym_str, extension_fptr ext) {
  return add_extension_impl(sym_str, ext, false);
}

bool lbm_add_pure_extension(const char *sym_str, extension_fptr ext) {
  return add_extension_impl(sym_str, ext, true);
}

// Helpers for extension developers:

static bool lbm_is_number_all(lbm_value *args, lbm_uint argn) {
  for (lbm_uint i = 0;i < argn;i++) {
    if (!lbm_is_number(args[i])) {
      return false;
    }
  }
  return true;
}

bool lbm_check_number_all(lbm_value *args, lbm_uint argn) {
  if (!lbm_is_number_all(args, argn)) {
    lbm_set_error_reason((char*)lbm_error_str_no_number);
    return false;
  }
  return true;
}

bool lbm_check_argn(lbm_uint argn, lbm_uint n) {
  if (argn != n) {
    lbm_set_error_reason((char*)lbm_error_str_num_args);
    return false;
  } else {
    return true;
  }
}

bool lbm_check_argn_number(lbm_value *args, lbm_uint argn, lbm_uint n) {
  if (!lbm_is_number_all(args, argn)) {
    lbm_set_error_reason((char*)lbm_error_str_no_number);
    return false;
  } else if (argn != n) {
    lbm_set_error_reason((char*)lbm_error_str_num_args);
    return false;
  } else {
    return true;
  }
}

lbm_value make_list(int num, ...) {
  va_list arguments;
  va_start (arguments, num);
  lbm_value res = ENC_SYM_NIL;
  for (int i = 0; i < num; i++) {
    res = lbm_cons(va_arg(arguments, lbm_value), res);
  }
  va_end (arguments);
  return lbm_list_destructive_reverse(res);
}

size_t strlen_max(const char *s, size_t maxlen) {
  size_t i;
  for (i = 0; i < maxlen; i ++) {
    if (s[i] == 0) break;
  }
  return i;
}

bool strmatch(const char *str1, const char *str2) {
  size_t len = strlen(str1);

  if (str2[len] != ' ') {
    return false;
  }

  bool same = true;
  for (unsigned int i = 0;i < len;i++) {
    if (str1[i] != str2[i]) {
      same = false;
      break;
    }
  }

  return same;
}


bool dec_opt_uint(lbm_value *args, lbm_uint argn, lbm_uint idx,
                   size_t default_val, size_t *out) {
  if (idx >= argn) { *out = default_val; return true; }
  if (!lbm_is_number(args[idx])) return false;
  int32_t v = lbm_dec_as_i32(args[idx]);
  *out = (v < 0) ? 0 : (size_t)v;
  return true;
}

/* create a lbm string from a substring from a c-string
   (and then also from other lbm strings)
*/
lbm_value span_to_lbm(const char *data, size_t len) {
  lbm_value res;
  if (!lbm_create_array(&res, len + 1)) return ENC_SYM_MERROR;
  lbm_array_header_t *arr = (lbm_array_header_t*)lbm_car(res);
  memcpy(arr->data, data, len);
  ((char*)(arr->data))[len] = '\0';
  return res;
}
