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

/*
  On-device bytecode compilation.

  Connects the lbmc compiler library (utils/lbmc) to the running LispBM
  system:

  - Heap AST adapter: the compiler reads the closure's parameter list
    and body directly as LispBM values (lists via car/cdr, symbol names
    from the symbol table). Symbols are classified using the live
    extension table and global environment.
  - Heap sink: builds (bytecode code consts 0) directly on the heap.
    Symbols in the constant array are the existing symbols, datums are
    the original values.

  bc-compile runs as an ordinary extension. No GC can run while it
  executes, so values it creates are safe until it returns. If heap or
  lbm_memory is exhausted it returns merror and the evaluator runs GC
  and calls it again; compilation is deterministic, so a retry is
  correct. All compiler working memory comes from lbm_malloc and is
  released before returning.
*/

#if defined(LBM_USE_BC_COMPILER) && defined(LBM_USE_BYTECODE)

#include <string.h>

#include "extensions.h"
#include "heap.h"
#include "env.h"
#include "symrepr.h"
#include "lbm_memory.h"
#include "eval_cps.h"
#include "lbm_bc_format.h"
#include "lbmc.h"
#include "extensions/bc_compile_extensions.h"

#define BC_COMPILE_MAX_DEPTH   64     /* expression nesting (C stack bound) */
#define BC_COMPILE_MAX_CONSTS  256

static inline lbm_value node_val(lbmc_node n) { return (lbm_value)(uintptr_t)n; }
static inline lbmc_node val_node(lbm_value v) { return (lbmc_node)(uintptr_t)v; }

/* ------------------------------------------------------------------ */
/* Heap AST adapter                                                   */

static const char *sym_str(lbm_value v) {
  return lbm_get_name_by_symbol(lbm_dec_sym(v));
}

static lbmc_kind_t h_kind(void *fe, lbmc_node n) {
  (void)fe;
  lbm_value v = node_val(n);
  if (lbm_is_symbol_nil(v) || lbm_is_cons(v)) return LBMC_NODE_LIST;
  if (lbm_is_symbol(v)) return sym_str(v) ? LBMC_NODE_SYMBOL : LBMC_NODE_OTHER;
  if (lbm_is_number(v)) return LBMC_NODE_NUMBER;
  return LBMC_NODE_OTHER;    /* strings, arrays: literal data */
}

static bool h_list_begin(void *fe, lbmc_node n, lbmc_iter_t *it) {
  (void)fe;
  lbm_value v = node_val(n);
  lbm_value curr = v;
  while (lbm_is_cons(curr)) curr = lbm_cdr(curr);
  if (!lbm_is_symbol_nil(curr)) return false;   /* improper list */
  it->s[0] = (uintptr_t)v;
  return true;
}

static bool h_list_next(void *fe, lbmc_iter_t *it, lbmc_node *out) {
  (void)fe;
  lbm_value curr = (lbm_value)it->s[0];
  if (!lbm_is_cons(curr)) return false;
  *out = val_node(lbm_car(curr));
  it->s[0] = (uintptr_t)lbm_cdr(curr);
  return true;
}

static const char *h_symbol_name(void *fe, lbmc_node n, size_t *len) {
  (void)fe;
  const char *s = sym_str(node_val(n));
  if (!s) s = "";
  *len = strlen(s);
  return s;
}

static bool h_number(void *fe, lbmc_node n, lbmc_number_t *out) {
  (void)fe;
  lbm_value v = node_val(n);
  switch (lbm_type_of_functional(v)) {
  case LBM_TYPE_CHAR:   out->type = LBMC_NUM_BYTE; out->v.u = lbm_dec_char(v); return true;
  case LBM_TYPE_I:      out->type = LBMC_NUM_I;    out->v.i = lbm_dec_i(v); return true;
  case LBM_TYPE_U:      out->type = LBMC_NUM_U;    out->v.u = lbm_dec_u(v); return true;
  case LBM_TYPE_I32:    out->type = LBMC_NUM_I32;  out->v.i = lbm_dec_i32(v); return true;
  case LBM_TYPE_U32:    out->type = LBMC_NUM_U32;  out->v.u = lbm_dec_u32(v); return true;
  case LBM_TYPE_I64:    out->type = LBMC_NUM_I64;  out->v.i = lbm_dec_i64(v); return true;
  case LBM_TYPE_U64:    out->type = LBMC_NUM_U64;  out->v.u = lbm_dec_u64(v); return true;
  case LBM_TYPE_FLOAT:  out->type = LBMC_NUM_F32;  out->v.f = lbm_dec_float(v); return true;
  case LBM_TYPE_DOUBLE: out->type = LBMC_NUM_F64;  out->v.d = lbm_dec_double(v); return true;
  default: return false;
  }
}

static bool lookup_symbol(const char *name, size_t len, lbm_uint *id) {
  char buf[257];
  if (len >= sizeof(buf)) return false;
  memcpy(buf, name, len);
  buf[len] = 0;
  return lbm_get_symbol_by_name(buf, id) != 0;
}

static lbmc_sym_class_t h_classify(void *fe, const char *name, size_t len) {
  (void)fe;
  lbm_uint id;
  if (!lookup_symbol(name, len, &id)) return LBMC_SYM_UNKNOWN;
  if (SYMBOL_KIND(id) == SYMBOL_KIND_EXTENSION) return LBMC_SYM_EXTENSION;
  if (id >= RUNTIME_SYMBOLS_START) {
    lbm_value val;
    if (lbm_global_env_lookup(&val, lbm_enc_sym(id)) &&
        lbm_is_cons(val) && lbm_car(val) == ENC_SYM_MACRO) {
      return LBMC_SYM_MACRO;
    }
  }
  return LBMC_SYM_UNKNOWN;
}

static const lbmc_ast_api_t heap_ast = {
  h_kind, h_list_begin, h_list_next, h_symbol_name, h_number,
  NULL, /* location */
  h_classify
};

/* ------------------------------------------------------------------ */
/* Heap sink                                                          */

typedef struct {
  lbm_value     *consts;      /* lbm_malloc'd, BC_COMPILE_MAX_CONSTS */
  unsigned int   nconsts;
  lbm_value      result;
  lbmc_reason_t  reason;
  bool           merror;
  lbm_value      open[4];     /* constant lists being built, reversed */
  unsigned int   nopen;
} heap_sink_t;

static bool add_const(heap_sink_t *s, lbm_value v) {
  if (lbm_is_symbol_merror(v)) { s->merror = true; return false; }
  if (s->nopen > 0) {
    lbm_value l = lbm_cons(v, s->open[s->nopen - 1]);
    if (lbm_is_symbol_merror(l)) { s->merror = true; return false; }
    s->open[s->nopen - 1] = l;
    return true;
  }
  if (s->nconsts >= BC_COMPILE_MAX_CONSTS) return false;
  s->consts[s->nconsts++] = v;
  return true;
}

static bool hs_begin(void *o, const char *name, size_t len) {
  (void)name; (void)len;
  heap_sink_t *s = (heap_sink_t*)o;
  s->nconsts = 0;
  return true;
}

static bool hs_number(void *o, const lbmc_number_t *n) {
  heap_sink_t *s = (heap_sink_t*)o;
  lbm_value v;
  switch (n->type) {
  case LBMC_NUM_BYTE: v = lbm_enc_char((uint8_t)n->v.u); break;
  case LBMC_NUM_I:    v = lbm_enc_i((lbm_int)n->v.i); break;
  case LBMC_NUM_U:    v = lbm_enc_u((lbm_uint)n->v.u); break;
  case LBMC_NUM_I32:  v = lbm_enc_i32((int32_t)n->v.i); break;
  case LBMC_NUM_U32:  v = lbm_enc_u32((uint32_t)n->v.u); break;
  case LBMC_NUM_I64:  v = lbm_enc_i64(n->v.i); break;
  case LBMC_NUM_U64:  v = lbm_enc_u64(n->v.u); break;
  case LBMC_NUM_F32:  v = lbm_enc_float(n->v.f); break;
  case LBMC_NUM_F64:  v = lbm_enc_double(n->v.d); break;
  default: return false;
  }
  return add_const(s, v);
}

static bool hs_symbol(void *o, const char *name, size_t len) {
  heap_sink_t *s = (heap_sink_t*)o;
  lbm_uint id;
  if (!lookup_symbol(name, len, &id)) return false; /* names come from existing symbols */
  return add_const(s, lbm_enc_sym(id));
}

static bool hs_datum(void *o, lbmc_node d) {
  return add_const((heap_sink_t*)o, node_val(d));   /* the original value */
}

static bool hs_list_begin(void *o) {
  heap_sink_t *s = (heap_sink_t*)o;
  if (s->nopen >= sizeof(s->open) / sizeof(s->open[0])) return false;
  s->open[s->nopen++] = ENC_SYM_NIL;
  return true;
}

static bool hs_list_end(void *o) {
  heap_sink_t *s = (heap_sink_t*)o;
  if (s->nopen == 0) return false;
  s->nopen --;
  return add_const(s, lbm_list_destructive_reverse(s->open[s->nopen]));
}

static bool hs_end(void *o, const uint8_t *code, size_t len) {
  heap_sink_t *s = (heap_sink_t*)o;
  lbm_value code_arr;
  if (!lbm_heap_allocate_array(&code_arr, (lbm_uint)len)) { s->merror = true; return false; }
  memcpy(((lbm_array_header_t*)lbm_car(code_arr))->data, code, len);

  lbm_value consts = ENC_SYM_NIL;
  if (s->nconsts > 0) {
    if (!lbm_heap_allocate_lisp_array(&consts, s->nconsts)) { s->merror = true; return false; }
    lbm_value *data = (lbm_value*)((lbm_array_header_t*)lbm_car(consts))->data;
    for (unsigned int i = 0; i < s->nconsts; i ++) data[i] = s->consts[i];
  }

  /* (bytecode code consts 0). No GC can run inside an extension, so the
     partially built list is safe. */
  lbm_value l = lbm_cons(lbm_enc_i(0), ENC_SYM_NIL);
  if (!lbm_is_symbol_merror(l)) l = lbm_cons(consts, l);
  if (!lbm_is_symbol_merror(l)) l = lbm_cons(code_arr, l);
  if (!lbm_is_symbol_merror(l)) l = lbm_cons(ENC_SYM_BYTECODE, l);
  if (lbm_is_symbol_merror(l)) { s->merror = true; return false; }
  s->result = l;
  return true;
}

static bool hs_passthrough(void *o, lbmc_node form, lbmc_reason_t why, lbmc_node at) {
  (void)form; (void)at;
  ((heap_sink_t*)o)->reason = why;
  return true;
}

static const lbmc_sink_t heap_sink = {
  hs_begin, hs_number, hs_symbol, hs_datum, hs_end, hs_passthrough,
  hs_list_begin, hs_list_end
};

/* ------------------------------------------------------------------ */
/* Extensions                                                         */

static void *c_alloc(void *ctx, size_t n) { (void)ctx; return lbm_malloc(n); }
static void  c_free(void *ctx, void *p)  { (void)ctx; lbm_free(p); }

typedef enum {
  COMPILE_OK,           /* *res is bytecode */
  COMPILE_NOT_COMPILED, /* *res is the input, reason in *why */
  COMPILE_MERROR
} compile_status_t;

static const char *why_not_closure      = "not a closure";
static const char *why_captures_env     = "closure captures local variables";
static const char *why_already_bytecode = "already bytecode";
static const char *why_no_memory        = "out of memory for the compiler (lbm_memory)";

static compile_status_t compile_closure(lbm_value f, lbm_value *res, const char **why) {
  *res = f;
  if (lbm_is_cons(f) && lbm_car(f) == ENC_SYM_BYTECODE) {
    *why = why_already_bytecode;
    return COMPILE_NOT_COMPILED;
  }
  if (!lbm_is_closure(f)) {
    *why = why_not_closure;
    return COMPILE_NOT_COMPILED;
  }
  /* (closure params body env) */
  lbm_value cl     = lbm_cdr(f);
  lbm_value params = lbm_car(cl);
  lbm_value body   = lbm_car(lbm_cdr(cl));
  lbm_value env    = lbm_car(lbm_cdr(lbm_cdr(cl)));
  if (!lbm_is_symbol_nil(env)) {
    *why = why_captures_env;
    return COMPILE_NOT_COMPILED;
  }

  heap_sink_t sink;
  memset(&sink, 0, sizeof(sink));
  sink.consts = (lbm_value*)lbm_malloc(BC_COMPILE_MAX_CONSTS * sizeof(lbm_value));
  if (!sink.consts) {
    *why = why_no_memory;
    return COMPILE_NOT_COMPILED;
  }
  sink.result = ENC_SYM_NIL;

  lbmc_env_t env_cfg = { c_alloc, c_free, NULL, BC_COMPILE_MAX_DEPTH };
  lbmc_reason_t r = lbmc_compile_function(&heap_ast, NULL, "", 0,
                                          val_node(params), val_node(body),
                                          &heap_sink, &sink, &env_cfg);
  lbm_free(sink.consts);

  if (r == LBMC_OK) {
    *res = sink.result;
    *why = lbmc_reason_str(LBMC_OK);
    return COMPILE_OK;
  }
  /* Heap exhausted while building the result: let the evaluator GC and
     retry. Compiler working memory (lbm_memory) exhausted: compilation
     is an optimization, so leave the function as it is. */
  if (sink.merror) return COMPILE_MERROR;
  if (r == LBMC_NO_MEMORY) {
    *why = why_no_memory;
    return COMPILE_NOT_COMPILED;
  }
  *why = lbmc_reason_str(r);
  return COMPILE_NOT_COMPILED;
}

/* (bc-compile f) */
static lbm_value ext_bc_compile(lbm_value *args, lbm_uint argn) {
  if (argn != 1) return ENC_SYM_TERROR;
  lbm_value res;
  const char *why;
  if (compile_closure(args[0], &res, &why) == COMPILE_MERROR) return ENC_SYM_MERROR;
  return res;
}

/* (bc-compile-reason f) */
static lbm_value ext_bc_compile_reason(lbm_value *args, lbm_uint argn) {
  if (argn != 1) return ENC_SYM_TERROR;
  lbm_value res;
  const char *why = "";
  if (compile_closure(args[0], &res, &why) == COMPILE_MERROR) return ENC_SYM_MERROR;
  size_t n = strlen(why);
  lbm_value str;
  if (!lbm_heap_allocate_array(&str, (lbm_uint)(n + 1))) return ENC_SYM_MERROR;
  memcpy(((lbm_array_header_t*)lbm_car(str))->data, why, n + 1);
  return str;
}

/* (bc-disasm f): print the disassembly of a bytecode object. */
static lbm_value ext_bc_disasm(lbm_value *args, lbm_uint argn) {
  if (argn != 1 || !lbm_is_cons(args[0]) || lbm_car(args[0]) != ENC_SYM_BYTECODE) {
    return ENC_SYM_TERROR;
  }
  lbm_value rest = lbm_cdr(args[0]);
  lbm_value code = lbm_car(rest);
  lbm_value offset = lbm_car(lbm_cdr(lbm_cdr(rest)));
  if (!lbm_is_array_r(code)) return ENC_SYM_TERROR;
  lbm_array_header_t *h = (lbm_array_header_t*)lbm_car(code);
  const uint8_t *bytes = (const uint8_t*)h->data;
  size_t len = h->size;
  if (lbm_type_of(offset) == LBM_TYPE_I) {
    lbm_int off = lbm_dec_i(offset);
    if (off < 0 || (size_t)off + LBM_BC_HDR_SIZE > len) return ENC_SYM_EERROR;
    bytes += off;
    size_t clen = (size_t)bytes[LBM_BC_HDR_CODE_LEN] | ((size_t)bytes[LBM_BC_HDR_CODE_LEN + 1] << 8);
    if ((size_t)off + LBM_BC_HDR_SIZE + clen > len) return ENC_SYM_EERROR;
    len = LBM_BC_HDR_SIZE + clen;
  }
  char line[128];   /* one line at a time: no lbm_memory needed */
  lbmc_disassemble_header(bytes, len, line, sizeof(line));
  lbm_printf_callback("%s\n", line);
  size_t pc = 0, next;
  while (lbmc_disassemble_instr(bytes, len, pc, line, sizeof(line), &next)) {
    lbm_printf_callback("%s\n", line);
    pc = next;
  }
  return ENC_SYM_TRUE;
}

void lbm_bc_compile_extensions_init(void) {
  lbm_add_extension("bc-compile", ext_bc_compile);
  lbm_add_extension("bc-compile-reason", ext_bc_compile_reason);
  lbm_add_extension("bc-disasm", ext_bc_disasm);
}

#else
// Avoid an empty translation unit when the feature is not enabled.
typedef int lbm_bc_compile_extensions_unused_t;
#endif
