/*
    Copyright 2026 Benjamin Vedder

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
  A small on-device bytecode compiler for a subset of LispBM.

  lbmc compiles everything it can, but needs tens of KB of memory for
  large functions. This one is meant for devices: one pass from the
  heap straight to bytes, all working memory in one fixed block from
  lbm_memory, and a low nesting limit for the C stack. A function that
  is outside the subset or does not fit stays as it is, so the
  interpreter runs it.

  The output is the same bytecode as lbmc's, so the VM is unchanged.
  The sequences are those of lbmc, and the fusions lbmc's peephole
  rules make are made while emitting, by looking back at the last
  instructions since the last jump target.
*/

#if defined(LBM_USE_BC_LITE) && defined(LBM_USE_BYTECODE)

#include <string.h>

#include "extensions.h"
#include "heap.h"
#include "env.h"
#include "symrepr.h"
#include "lbm_memory.h"
#include "eval_bc.h"
#include "lbm_bc_format.h"
#include "extensions/lbm_dyn_lib.h"
#include "extensions/bc_lite_extensions.h"

#define LITE_MAX_CODE    512
#define LITE_MAX_CONSTS  32
#define LITE_MAX_SCOPE   32
#define LITE_MAX_LOOPS   8
#define LITE_MAX_DEPTH   12
#define LITE_HIST        5
#define CALL_EXIT_EXTRA  5      /* exit record (4) + function slot, as in lbmc */
#define NO_JUMP          0xFFFF

typedef enum { B_LOCAL, B_POISON, B_BREAK } bind_kind_t;

typedef struct {
  lbm_uint sym;
  uint8_t  kind;
  uint8_t  slot;    /* local, or loop index of a break */
} bind_t;

typedef struct {
  int      base;    /* depth with the loop result pushed */
  uint16_t breaks;  /* chain of break jumps, see patch_chain */
} loop_t;

/* The names the compiler needs by name. Looked up once per compile.
   One string rather than an array of pointers, as a VESC native
   library runs where it is without having its pointers relocated. */
enum { N_LOOPWHILE, N_LOOPRANGE, N_LOOPFOR, N_BREAK, N_RES, N_LOOP,
       N_BUFGET_U8, N_BUFGET_I8, N_BUFGET_U16, N_BUFGET_I16, N_BUFSET_U8,
       N_BUFSET_I8, N_BUFSET_U16, N_BUFSET_I16, N_BUFGET_F32, N_BUFSET_F32, N_NUM };

static const char names[] =
  "loopwhile\0looprange\0loopfor\0break\0a01\0a02\0"   /* the expansion's res and loop */
  "bufget-u8\0bufget-i8\0bufget-u16\0bufget-i16\0bufset-u8\0"
  "bufset-i8\0bufset-u16\0bufset-i16\0bufget-f32\0bufset-f32";

typedef struct {
  uint8_t     code[LBM_BC_HDR_SIZE + LITE_MAX_CODE];
  lbm_value   consts[LITE_MAX_CONSTS];
  bind_t      scope[LITE_MAX_SCOPE];
  loop_t      loops[LITE_MAX_LOOPS];
  lbm_uint    ids[N_NUM];
  uint16_t    hist[LITE_HIST];   /* starts of the last instructions since a jump target */
  unsigned    pc, nconsts, nscope, nloops, nhist, nlocals, rec;
  int         depth, max_stack;
  const char *err;
} lite_t;

static void fail(lite_t *c, const char *why) {
  if (!c->err) c->err = why;
}

/* ------------------------------------------------------------------ */
/* Emission                                                           */

static void adjust(lite_t *c, int d) {
  c->depth += d;
  if (c->depth > c->max_stack) c->max_stack = c->depth;
}

static void transient(lite_t *c, int extra) {
  if (c->depth + extra > c->max_stack) c->max_stack = c->depth + extra;
}

static void emit(lite_t *c, uint8_t op, int a, int b, int d) {
  unsigned len = lbm_bc_instr_len(op);
  if (c->err) return;
  if (c->pc + len > sizeof(c->code)) { fail(c, "code too large"); return; }
  if (c->nhist == LITE_HIST) {
    memmove(c->hist, c->hist + 1, (LITE_HIST - 1) * sizeof(c->hist[0]));
    c->nhist --;
  }
  c->hist[c->nhist++] = (uint16_t)c->pc;
  uint8_t *p = c->code + c->pc;
  p[0] = op;
  if (len > 1) p[1] = (uint8_t)a;
  if (len > 2) p[2] = (uint8_t)b;
  if (len > 3) p[3] = (uint8_t)d;
  if (len > 4) p[4] = (uint8_t)(d >> 8);
  c->pc += len;
}

static void emit0(lite_t *c, uint8_t op) { emit(c, op, 0, 0, 0); }
static void emit1(lite_t *c, uint8_t op, int a) { emit(c, op, a, 0, 0); }

/* Opcode of the k-th last instruction since the last jump target, or 0. */
static uint8_t back(lite_t *c, unsigned k) {
  return k <= c->nhist ? c->code[c->hist[c->nhist - k]] : 0;
}

static uint8_t back_arg(lite_t *c, unsigned k, unsigned i) {
  return c->code[c->hist[c->nhist - k] + i];
}

static void drop_last(lite_t *c, unsigned k) {
  c->nhist -= k;
  c->pc = c->hist[c->nhist];
}

/* A jump target here: no fusion may reach back across it. */
static unsigned label(lite_t *c) {
  c->nhist = 0;
  return c->pc;
}

static void put16(uint8_t *p, int v) {
  p[0] = (uint8_t)v;
  p[1] = (uint8_t)(v >> 8);
}

/* An instruction whose last two bytes are a jump offset. */
static void emit_jmp_op(lite_t *c, uint8_t op, int a, int b, int d, int off) {
  emit(c, op, a, b, d);
  if (!c->err) put16(c->code + c->pc - 2, off);
}

static bool is_cmp(uint8_t op) {
  return op == LBM_BC_LT || op == LBM_BC_GT || op == LBM_BC_LE ||
         op == LBM_BC_GE || op == LBM_BC_NUM_EQ;
}

/* (op a b) with (op x y) = (op' y x): LT GT LE GE NUM_EQ as 0..4 */
static unsigned cmp_ix(uint8_t cmp, bool swap) {
  unsigned ix = cmp == LBM_BC_NUM_EQ ? 4 : (unsigned)(cmp - LBM_BC_LT);
  return swap && ix < 4 ? ix ^ 1 : ix;
}

static void emit_arith(lite_t *c, uint8_t op) {
  uint8_t o1 = back(c, 1), o2 = back(c, 2);
  bool ari = op == LBM_BC_ADD || op == LBM_BC_SUB || op == LBM_BC_MUL;
  bool shift = op == LBM_BC_SHL || op == LBM_BC_SHR;
  uint8_t push_op = op == LBM_BC_ADD ? LBM_BC_PUSH_ADDI : op == LBM_BC_SUB ? LBM_BC_PUSH_SUBI :
                    op == LBM_BC_MUL ? LBM_BC_PUSH_MULI : op == LBM_BC_SHL ? LBM_BC_PUSH_SHLI : LBM_BC_PUSH_SHRI;
  if (o1 == LBM_BC_PUSH_I8 && o2 == LBM_BC_GET_LOCAL && (ari || (shift && back_arg(c, 1, 1) < 28))) {
    uint8_t x = back_arg(c, 2, 1), k = back_arg(c, 1, 1);
    drop_last(c, 2);
    emit(c, push_op, x, k, 0);
  } else if ((op == LBM_BC_ADD || op == LBM_BC_MUL) && o1 == LBM_BC_GET_LOCAL && o2 == LBM_BC_PUSH_I8) {
    uint8_t x = back_arg(c, 1, 1), k = back_arg(c, 2, 1);
    drop_last(c, 2);
    emit(c, push_op, x, k, 0);
  } else if (ari && o1 == LBM_BC_PUSH_I8) {
    uint8_t k = back_arg(c, 1, 1);
    drop_last(c, 1);
    emit1(c, op == LBM_BC_ADD ? LBM_BC_ADD_I8 : op == LBM_BC_SUB ? LBM_BC_SUB_I8 : LBM_BC_MUL_I8, k);
  } else if (op == LBM_BC_BAND && o1 == LBM_BC_PUSH_CONST) {
    uint8_t k = back_arg(c, 1, 1);
    drop_last(c, 1);
    emit1(c, LBM_BC_BAND_C, k);
  } else {
    emit0(c, op);
  }
}

/* The value on the stack into slot, fused with what computed it. With
   keep, the value stays on the stack. */
static void emit_store(lite_t *c, unsigned slot, bool keep) {
  uint8_t o = back(c, 1);
  if (o == LBM_BC_PUSH_ADDI || o == LBM_BC_PUSH_SUBI) {
    uint8_t src = back_arg(c, 1, 1), k = back_arg(c, 1, 2);
    drop_last(c, 1);
    emit(c, o == LBM_BC_PUSH_ADDI ? LBM_BC_ADDI_LOCAL : LBM_BC_SUBI_LOCAL, (int)slot, src, k);
  } else if ((o == LBM_BC_ADD || o == LBM_BC_SUB) &&
             back(c, 2) == LBM_BC_GET_LOCAL && back(c, 3) == LBM_BC_GET_LOCAL) {
    uint8_t a = back_arg(c, 3, 1), b = back_arg(c, 2, 1);
    drop_last(c, 3);
    emit(c, o == LBM_BC_ADD ? LBM_BC_ADD_LLL : LBM_BC_SUB_LLL, (int)slot, a, b);
  } else if (keep) {
    emit1(c, LBM_BC_TEE_LOCAL, (int)slot);
    return;
  } else if (o == LBM_BC_GET_LOCAL) {
    uint8_t src = back_arg(c, 1, 1);
    drop_last(c, 1);
    if (src != slot) emit(c, LBM_BC_MOV_LOCAL, (int)slot, src, 0);
  } else if (o == LBM_BC_PUSH_CONST || o == LBM_BC_PUSH_I8) {
    uint8_t v = back_arg(c, 1, 1);
    drop_last(c, 1);
    emit(c, o == LBM_BC_PUSH_CONST ? LBM_BC_MOV_LC : LBM_BC_MOV_LI, (int)slot, v, 0);
  } else {
    emit1(c, LBM_BC_SET_LOCAL, (int)slot);
  }
  if (keep) emit1(c, LBM_BC_GET_LOCAL, (int)slot);
}

static void emit_set_local(lite_t *c, unsigned slot) {
  emit_store(c, slot, false);
}

static void emit_pop(lite_t *c) {
  uint8_t o = back(c, 1);
  if (o == LBM_BC_TEE_LOCAL) {
    uint8_t slot = back_arg(c, 1, 1);
    drop_last(c, 1);
    emit_set_local(c, slot);
  } else if (o == LBM_BC_PUSH_NIL || o == LBM_BC_PUSH_T || o == LBM_BC_PUSH_I8 ||
             o == LBM_BC_PUSH_CONST || o == LBM_BC_GET_LOCAL) {
    drop_last(c, 1);
  } else {
    emit0(c, LBM_BC_POP);
  }
}

/* The test before a JMP_NIL folded into it: sets *op and its operands
   and returns how many instructions it replaces. */
static unsigned fuse_jump_nil(lite_t *c, uint8_t *op, int *a, int *b) {
  uint8_t o1 = back(c, 1), o2 = back(c, 2), o3 = back(c, 3);
  if (is_cmp(o1)) {
    unsigned ix = cmp_ix(o1, false);
    if (o3 == LBM_BC_GET_LOCAL && (o2 == LBM_BC_PUSH_I8 || o2 == LBM_BC_GET_LOCAL)) {
      *op = (uint8_t)((o2 == LBM_BC_GET_LOCAL ? LBM_BC_JNLT_LL : LBM_BC_JNLT_LI) + ix);
    } else if (o3 == LBM_BC_PUSH_I8 && o2 == LBM_BC_GET_LOCAL) {
      *op = (uint8_t)(LBM_BC_JNLT_LI + cmp_ix(o1, true));
    } else if (ix < 4 && o3 == LBM_BC_GET_LOCAL && o2 == LBM_BC_PUSH_CONST) {
      *op = (uint8_t)(LBM_BC_JNLT_LC + ix);
    } else if (ix < 4 && o3 == LBM_BC_PUSH_CONST && o2 == LBM_BC_GET_LOCAL) {
      *op = (uint8_t)(LBM_BC_JNLT_LC + cmp_ix(o1, true));
    } else {
      *op = (uint8_t)(LBM_BC_JNLT + ix);
      return 1;
    }
    /* The local first */
    bool local3 = o3 == LBM_BC_GET_LOCAL;
    *a = back_arg(c, local3 ? 3 : 2, 1);
    *b = back_arg(c, local3 ? 2 : 3, 1);
    return 3;
  }
  if (o1 == LBM_BC_NOT && o2 == LBM_BC_GET_LOCAL) {
    *op = LBM_BC_JMP_LOCAL_NNIL;
    *a = back_arg(c, 2, 1);
    return 2;
  }
  if (o1 == LBM_BC_EQ && ((o2 == LBM_BC_PUSH_NIL && o3 == LBM_BC_GET_LOCAL) ||
                          (o2 == LBM_BC_GET_LOCAL && o3 == LBM_BC_PUSH_NIL))) {
    *op = LBM_BC_JMP_LOCAL_NNIL;
    *a = back_arg(c, o2 == LBM_BC_GET_LOCAL ? 2 : 3, 1);
    return 3;
  }
  if (o1 == LBM_BC_GET_LOCAL) {
    *op = LBM_BC_JMP_LOCAL_NIL;
    *a = back_arg(c, 1, 1);
    return 1;
  }
  return 0;
}

/* Forward jumps that are not yet placed form a chain through their
   offset fields, so they need no memory of their own. Returns the
   new head of the chain. */
static uint16_t emit_jump(lite_t *c, uint8_t op, uint16_t chain) {
  int a = 0, b = 0;
  unsigned n = op == LBM_BC_JMP_NIL ? fuse_jump_nil(c, &op, &a, &b) : 0;
  if (n) drop_last(c, n);
  emit_jmp_op(c, op, a, b, 0, chain);
  return c->err ? NO_JUMP : (uint16_t)(c->pc - 2);
}

static void patch_chain(lite_t *c, uint16_t chain) {
  unsigned target = label(c);
  while (chain != NO_JUMP && !c->err) {
    uint8_t *p = c->code + chain;
    uint16_t next = (uint16_t)(p[0] | (p[1] << 8));
    put16(p, (int)target - (chain + 2));
    chain = next;
  }
}

static void emit_jump_back(lite_t *c, unsigned target) {
  emit(c, LBM_BC_JMP, 0, 0, 0);
  if (!c->err) put16(c->code + c->pc - 2, (int)target - (int)c->pc);
}

static void push_value(lite_t *c, lbm_value v) {
  if (lbm_is_symbol_nil(v)) { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); return; }
  if (v == ENC_SYM_TRUE)    { emit0(c, LBM_BC_PUSH_T);   adjust(c, 1); return; }
  if (lbm_type_of(v) == LBM_TYPE_I && lbm_dec_i(v) >= -128 && lbm_dec_i(v) <= 127) {
    emit1(c, LBM_BC_PUSH_I8, (int)lbm_dec_i(v));
    adjust(c, 1);
    return;
  }
  unsigned i = 0;
  while (i < c->nconsts && c->consts[i] != v) i ++;
  if (i == c->nconsts) {
    if (i == LITE_MAX_CONSTS) { fail(c, "too many constants"); return; }
    c->consts[c->nconsts++] = v;
  }
  emit1(c, LBM_BC_PUSH_CONST, (int)i);
  adjust(c, 1);
}

static unsigned const_ix(lite_t *c, lbm_value v) {
  push_value(c, v);           /* the constant index without the push */
  if (c->err) return 0;
  unsigned i = c->code[c->pc - 1];
  drop_last(c, 1);
  adjust(c, -1);
  return i;
}

/* ------------------------------------------------------------------ */
/* Scope                                                              */

static bind_t *lookup(lite_t *c, lbm_uint s) {
  for (unsigned i = c->nscope; i > 0; i --) {
    if (c->scope[i - 1].sym == s) return &c->scope[i - 1];
  }
  return NULL;
}

static bind_t *push_bind(lite_t *c, lbm_uint s, bind_kind_t k, unsigned slot) {
  if (c->nscope == LITE_MAX_SCOPE) { fail(c, "too many bindings"); return NULL; }
  bind_t *b = &c->scope[c->nscope++];
  b->sym = s;
  b->kind = (uint8_t)k;
  b->slot = (uint8_t)slot;
  return b;
}

static int bind_local(lite_t *c, lbm_value v) {
  if (!lbm_is_symbol(v) || lbm_dec_sym(v) < RUNTIME_SYMBOLS_START) { fail(c, "bad binding"); return 0; }
  if (c->nlocals == 255) { fail(c, "too many locals"); return 0; }
  push_bind(c, lbm_dec_sym(v), B_LOCAL, c->nlocals);
  return (int)c->nlocals++;
}

/* ------------------------------------------------------------------ */
/* Expressions                                                        */

static void comp(lite_t *c, lbm_value e, bool tail);
static bool may_set(lbm_value e, lbm_value s, unsigned depth);

static void finish(lite_t *c, bool tail) {
  if (tail) {
    emit0(c, LBM_BC_RETURN);
    adjust(c, -1);
  }
}

static unsigned list_len(lite_t *c, lbm_value l) {
  unsigned n = 0;
  lbm_value slow = l;
  bool step = false;
  while (lbm_is_cons(l)) {
    l = lbm_cdr(l);
    n ++;
    if (step) {
      slow = lbm_cdr(slow);
      if (slow == l && lbm_is_cons(l)) { fail(c, "cyclic list"); return 0; }
    }
    step = !step;
  }
  if (!lbm_is_symbol_nil(l)) fail(c, "improper list");
  return n;
}

static lbm_value nth(lbm_value l, unsigned i) {
  while (i --) l = lbm_cdr(l);
  return lbm_car(l);
}

static void comp_symbol(lite_t *c, lbm_value v) {
  lbm_uint s = lbm_dec_sym(v);
  if (s == SYM_SETVAR || s == SYM_EVAL || s == SYM_EVAL_PROGRAM ||
      s == SYM_REST_ARGS || s == SYM_SETQ) {
    fail(c, "uses the environment");
    return;
  }
  if (s < RUNTIME_SYMBOLS_START) { push_value(c, v); return; }
  bind_t *b = lookup(c, s);
  if (b && b->kind == B_LOCAL) { emit1(c, LBM_BC_GET_LOCAL, b->slot); adjust(c, 1); return; }
  if (b) { fail(c, "name bound by a loop macro"); return; }
  emit1(c, LBM_BC_GET_GLOBAL, (int)const_ix(c, v));
  adjust(c, 1);
}

static unsigned comp_args(lite_t *c, lbm_value args) {
  unsigned n = 0;
  for (; lbm_is_cons(args); args = lbm_cdr(args), n ++) comp(c, lbm_car(args), false);
  if (n > 255) fail(c, "too many arguments");
  return n;
}

static void comp_named_call(lite_t *c, uint8_t op, lbm_value head, lbm_value args, bool tail) {
  unsigned ci = const_ix(c, head);
  unsigned n = comp_args(c, args);
  if (op == LBM_BC_CALL_GLOBAL && tail) op = LBM_BC_TAIL_CALL_GLOBAL;
  if (op != LBM_BC_CALL_FUND && op != LBM_BC_CALL_EXT) transient(c, CALL_EXIT_EXTRA);
  emit(c, op, (int)ci, (int)n, 0);
  adjust(c, 1 - (int)n);
  if (op == LBM_BC_TAIL_CALL_GLOBAL) adjust(c, -1);
  else finish(c, tail);
}

static void comp_generic_call(lite_t *c, lbm_value e, bool tail) {
  comp(c, lbm_car(e), false);
  unsigned n = comp_args(c, lbm_cdr(e));
  transient(c, CALL_EXIT_EXTRA);
  emit1(c, tail ? LBM_BC_TAIL_CALL : LBM_BC_CALL, (int)n);
  adjust(c, -(int)n);
  if (tail) adjust(c, -1);
}

/* Jumps when the truth of e is val. Tests are compiled to jumps, as lbmc
   does, so and, or and not need no values. */
static uint16_t jump_if(lite_t *c, lbm_value e, bool val, uint16_t chain) {
  if (c->err) return chain;
  if (++c->rec > LITE_MAX_DEPTH) {
    fail(c, "nested too deep");
    c->rec --;
    return chain;
  }
  lbm_value h = lbm_is_cons(e) ? lbm_car(e) : ENC_SYM_NIL;
  unsigned k = lbm_is_cons(e) ? list_len(c, e) : 0;
  if (c->err) {
    c->rec --;
    return chain;
  }
  /* Jumping when (or ...) is true or (and ...) is false: when any part is */
  lbm_value any = val ? ENC_SYM(SYM_OR) : ENC_SYM(SYM_AND);
  lbm_value all = val ? ENC_SYM(SYM_AND) : ENC_SYM(SYM_OR);
  if (h == ENC_SYM(SYM_NOT) && k == 2) {
    chain = jump_if(c, nth(e, 1), !val, chain);
  } else if (h == any) {
    for (lbm_value a = lbm_cdr(e); lbm_is_cons(a); a = lbm_cdr(a)) chain = jump_if(c, lbm_car(a), val, chain);
  } else if (h == all && k == 1) {
    chain = emit_jump(c, LBM_BC_JMP, chain);
  } else if (h == all) {
    uint16_t pass = NO_JUMP;
    lbm_value a = lbm_cdr(e);
    for (; lbm_is_cons(lbm_cdr(a)); a = lbm_cdr(a)) pass = jump_if(c, lbm_car(a), !val, pass);
    chain = jump_if(c, lbm_car(a), val, chain);
    patch_chain(c, pass);
  } else {
    comp(c, e, false);
    if (val) emit0(c, LBM_BC_NOT);
    chain = emit_jump(c, LBM_BC_JMP_NIL, chain);
    adjust(c, -1);
  }
  c->rec --;
  return chain;
}

static uint16_t jump_false(lite_t *c, lbm_value e, uint16_t chain) {
  return jump_if(c, e, false, chain);
}

static void comp_if(lite_t *c, lbm_value e, unsigned k, bool tail) {
  if (k != 3 && k != 4) { fail(c, "if"); return; }
  uint16_t jf = jump_false(c, nth(e, 1), NO_JUMP);
  int d0 = c->depth;
  comp(c, nth(e, 2), tail);
  uint16_t jend = tail ? NO_JUMP : emit_jump(c, LBM_BC_JMP, NO_JUMP);
  patch_chain(c, jf);
  c->depth = d0;
  if (k == 4) comp(c, nth(e, 3), tail);
  else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); finish(c, tail); }
  patch_chain(c, jend);
}

static void comp_cond(lite_t *c, lbm_value e, bool tail) {
  int d0 = c->depth;
  uint16_t ends = NO_JUMP;
  for (lbm_value cl = lbm_cdr(e); lbm_is_cons(cl); cl = lbm_cdr(cl)) {
    lbm_value x = lbm_car(cl);
    if (list_len(c, x) != 2) { fail(c, "cond"); return; }
    uint16_t jf = jump_false(c, lbm_car(x), NO_JUMP);
    comp(c, nth(x, 1), tail);
    if (!tail) ends = emit_jump(c, LBM_BC_JMP, ends);
    patch_chain(c, jf);
    c->depth = d0;
  }
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  patch_chain(c, ends);
  finish(c, tail);
}

static void comp_and_or(lite_t *c, lbm_value e, bool tail, bool is_and) {
  lbm_value a = lbm_cdr(e);
  if (lbm_is_symbol_nil(a)) {
    emit0(c, is_and ? LBM_BC_PUSH_T : LBM_BC_PUSH_NIL);
    adjust(c, 1);
    finish(c, tail);
    return;
  }
  uint16_t ends = NO_JUMP;
  for (; lbm_is_cons(a); a = lbm_cdr(a)) {
    comp(c, lbm_car(a), false);
    if (lbm_is_cons(lbm_cdr(a))) {
      ends = emit_jump(c, is_and ? LBM_BC_JMP_NIL_KEEP : LBM_BC_JMP_NNIL_KEEP, ends);
      adjust(c, -1);
    }
  }
  patch_chain(c, ends);
  finish(c, tail);
}

/* A sequence, where (var x e) binds x for the rest of it. */
static void comp_body(lite_t *c, lbm_value l, bool tail) {
  unsigned mark = c->nscope;
  if (lbm_is_symbol_nil(l)) {
    emit0(c, LBM_BC_PUSH_NIL);
    adjust(c, 1);
    finish(c, tail);
    return;
  }
  for (; lbm_is_cons(l); l = lbm_cdr(l)) {
    lbm_value x = lbm_car(l);
    bool last = !lbm_is_cons(lbm_cdr(l));
    if (lbm_is_cons(x) && lbm_car(x) == ENC_SYM(SYM_PROGN_VAR)) {
      if (last || list_len(c, x) != 3) { fail(c, "var"); return; }
      /* The interpreter binds the name before it evaluates the value. */
      if (may_set(nth(x, 2), nth(x, 1), 0)) { fail(c, "setq of pending binding"); return; }
      comp(c, nth(x, 2), false);
      int slot = bind_local(c, nth(x, 1));
      emit_set_local(c, (unsigned)slot);
      adjust(c, -1);
      continue;
    }
    comp(c, x, last && tail);
    if (!last) { emit_pop(c); adjust(c, -1); }
  }
  c->nscope = mark;
}

/* The values see the earlier bindings, as in lbmc. */
static void bind_let_list(lite_t *c, lbm_value bs) {
  (void)list_len(c, bs);
  if (c->err) return;
  for (; lbm_is_cons(bs); bs = lbm_cdr(bs)) {
    lbm_value b = lbm_car(bs);
    if (list_len(c, b) != 2) { fail(c, "let"); return; }
    /* The interpreter binds all the names before it evaluates the values. */
    for (lbm_value r = bs; lbm_is_cons(r); r = lbm_cdr(r)) {
      if (may_set(nth(b, 1), lbm_car(lbm_car(r)), 0)) { fail(c, "setq of pending binding"); return; }
    }
    comp(c, nth(b, 1), false);
    int slot = bind_local(c, lbm_car(b));
    emit_set_local(c, (unsigned)slot);
    adjust(c, -1);
  }
}

static void comp_let(lite_t *c, lbm_value e, unsigned k, bool tail) {
  if (k != 3) { fail(c, "let"); return; }
  unsigned mark = c->nscope;
  bind_let_list(c, nth(e, 1));
  comp(c, nth(e, 2), tail);
  c->nscope = mark;
}

static void comp_setq(lite_t *c, lbm_value e, unsigned k, bool tail) {
  lbm_value v = k == 3 ? nth(e, 1) : ENC_SYM_NIL;
  if (k != 3 || !lbm_is_symbol(v) || lbm_dec_sym(v) < RUNTIME_SYMBOLS_START) { fail(c, "setq"); return; }
  bind_t *b = lookup(c, lbm_dec_sym(v));
  if (b && b->kind != B_LOCAL) { fail(c, "name bound by a loop macro"); return; }
  comp(c, nth(e, 2), false);
  if (b) {
    emit_store(c, b->slot, true);
  } else {
    emit1(c, LBM_BC_SETQ_GLOBAL, (int)const_ix(c, v));
  }
  finish(c, tail);
}

static void comp_define(lite_t *c, lbm_value e, unsigned k, bool tail) {
  lbm_value v = k == 3 ? nth(e, 1) : ENC_SYM_NIL;
  if (k != 3 || !lbm_is_symbol(v) || lbm_dec_sym(v) < RUNTIME_SYMBOLS_START) { fail(c, "define"); return; }
  comp(c, nth(e, 2), false);
  emit1(c, LBM_BC_DEFINE_GLOBAL, (int)const_ix(c, v));
  finish(c, tail);
}

/* (loop ((x e) ...) cond body) */
static void comp_loop_form(lite_t *c, lbm_value e, unsigned k, bool tail) {
  if (k != 4) { fail(c, "loop"); return; }
  unsigned mark = c->nscope;
  bind_let_list(c, nth(e, 1));
  unsigned top = label(c);
  uint16_t jf = jump_false(c, nth(e, 2), NO_JUMP);
  comp(c, nth(e, 3), false);
  emit_pop(c);
  adjust(c, -1);
  emit_jump_back(c, top);
  patch_chain(c, jf);
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  c->nscope = mark;
  finish(c, tail);
}

/* The loop macros push the result (nil), and break is available in the
   body. The names their expansion binds cannot be compiled. */
static loop_t *loop_begin(lite_t *c) {
  if (c->nloops == LITE_MAX_LOOPS) { fail(c, "loops nested too deep"); return NULL; }
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  loop_t *l = &c->loops[c->nloops];
  l->base = c->depth;
  l->breaks = NO_JUMP;
  if (c->ids[N_RES])  push_bind(c, c->ids[N_RES], B_POISON, 0);
  if (c->ids[N_LOOP]) push_bind(c, c->ids[N_LOOP], B_POISON, 0);
  if (c->ids[N_BREAK]) push_bind(c, c->ids[N_BREAK], B_BREAK, c->nloops);
  c->nloops ++;
  return l;
}

static void loop_end(lite_t *c, uint16_t jexit, unsigned mark, bool tail) {
  loop_t *l = &c->loops[--c->nloops];
  patch_chain(c, jexit);
  patch_chain(c, l->breaks);
  c->depth = l->base;
  c->nscope = mark;
  finish(c, tail);
}

/* Leaves the loop when the test on the stack is nil, and drops the
   value of the last iteration otherwise. */
static uint16_t loop_test(lite_t *c, uint16_t jf) {
  emit_pop(c);
  adjust(c, -1);
  return jf;
}

static uint16_t loop_test_stack(lite_t *c) {
  uint16_t jf = emit_jump(c, LBM_BC_JMP_NIL, NO_JUMP);
  adjust(c, -1);
  return loop_test(c, jf);
}

static void comp_loopwhile(lite_t *c, lbm_value e, unsigned k, bool tail) {
  if (k != 3) { fail(c, "loopwhile"); return; }
  unsigned mark = c->nscope;
  if (!loop_begin(c)) return;
  unsigned top = label(c);
  uint16_t jf = loop_test(c, jump_false(c, nth(e, 1), NO_JUMP));
  comp(c, nth(e, 2), false);
  emit_jump_back(c, top);
  loop_end(c, jf, mark, tail);
}

/* True if e may contain (setq s ...). A body that cannot change the
   counter of a loop can have it stepped and tested at the bottom. */
static bool may_set(lbm_value e, lbm_value s, unsigned depth) {
  if (depth > LITE_MAX_DEPTH) return true;
  lbm_value slow = e;
  bool step = false;
  while (lbm_is_cons(e)) {
    lbm_value x = lbm_car(e);
    if (x == ENC_SYM(SYM_SETQ) && lbm_is_cons(lbm_cdr(e)) && lbm_car(lbm_cdr(e)) == s) return true;
    if (lbm_is_cons(x) && may_set(x, s, depth + 1)) return true;
    e = lbm_cdr(e);
    if (step) {
      slow = lbm_cdr(slow);
      if (slow == e && lbm_is_cons(e)) return true;
    }
    step = !step;
  }
  return false;
}

/* it < end (or <=, with a local end) as one instruction at the top and
   it += step with the same test at the bottom, as lbmc rotates counted
   loops. end is a local, an i8 or a number constant, so evaluating it
   every iteration has no effects. Returns false if end is none of those. */
static bool counted_loop(lite_t *c, unsigned it, int step, lbm_value end, bool le,
                         lbm_value body, uint16_t *jf) {
  bind_t *b = lbm_is_symbol(end) ? lookup(c, lbm_dec_sym(end)) : NULL;
  lbm_type t = lbm_type_of(end);
  uint8_t jn, step_op;
  int arg;
  if (b && b->kind == B_LOCAL) {
    jn = le ? LBM_BC_JNLE_LL : LBM_BC_JNLT_LL;
    step_op = le ? LBM_BC_ADDI_JLE_LL : LBM_BC_ADDI_JLT_LL;
    arg = b->slot;
  } else if (le || (t != LBM_TYPE_I && t != LBM_TYPE_FLOAT)) {
    return false;
  } else if (t == LBM_TYPE_I && lbm_dec_i(end) >= -128 && lbm_dec_i(end) <= 127) {
    jn = LBM_BC_JNLT_LI;
    step_op = LBM_BC_ADDI_JLT_LI;
    arg = (int)lbm_dec_i(end);
  } else {
    jn = LBM_BC_JNLT_LC;
    step_op = LBM_BC_ADDI_JLT_LC;
    arg = (int)const_ix(c, end);
  }
  transient(c, 4);
  emit_jmp_op(c, jn, (int)it, arg, 0, NO_JUMP);
  *jf = c->err ? NO_JUMP : (uint16_t)(c->pc - 2);
  unsigned top = label(c);
  emit0(c, LBM_BC_POP);
  adjust(c, -1);
  comp(c, body, false);
  emit_jmp_op(c, step_op, (int)it, step, arg, 0);
  if (!c->err) put16(c->code + c->pc - 2, (int)top - (int)c->pc);
  return true;
}

/* (loopfor it start cond update body): update before body, both with
   the old value of it. */
static void comp_loopfor(lite_t *c, lbm_value e, unsigned k, bool tail) {
  if (k != 6) { fail(c, "loopfor"); return; }
  unsigned mark = c->nscope;
  if (!loop_begin(c)) return;
  comp(c, nth(e, 2), false);
  lbm_value itv = nth(e, 1), cond = nth(e, 3), upd = nth(e, 4), body = nth(e, 5);
  int it = bind_local(c, itv);
  emit_set_local(c, (unsigned)it);
  adjust(c, -1);
  uint16_t jf;

  /* (< it end) or (<= it end), and (+ it k), (+ k it) or (- it k): the
     test has it a number, so the step cannot fail before body runs. */
  lbm_value ch = lbm_is_cons(cond) ? lbm_car(cond) : ENC_SYM_NIL;
  lbm_value uh = lbm_is_cons(upd) ? lbm_car(upd) : ENC_SYM_NIL;
  if ((ch == ENC_SYM(SYM_LT) || ch == ENC_SYM(SYM_LEQ)) && list_len(c, cond) == 3 && nth(cond, 1) == itv &&
      (uh == ENC_SYM(SYM_ADD) || uh == ENC_SYM(SYM_SUB)) && list_len(c, upd) == 3 &&
      !may_set(cond, itv, 0) && !may_set(body, itv, 0)) {
    lbm_value k1 = nth(upd, 1), k2 = nth(upd, 2);
    lbm_value kv = k1 == itv ? k2 : (uh == ENC_SYM(SYM_ADD) && k2 == itv ? k1 : ENC_SYM_NIL);
    /* lbm_dec_i is narrower than lbm_int, so the negation cannot overflow. */
    lbm_int step = lbm_type_of(kv) == LBM_TYPE_I ? lbm_dec_i(kv) : 1000;
    if (uh == ENC_SYM(SYM_SUB)) step = -step;
    if (step >= -128 && step <= 127 &&
        counted_loop(c, (unsigned)it, (int)step, nth(cond, 2), ch == ENC_SYM(SYM_LEQ), body, &jf)) {
      loop_end(c, jf, mark, tail);
      return;
    }
  }

  int tmp = c->nlocals < 255 ? (int)c->nlocals++ : (fail(c, "too many locals"), 0);
  unsigned top = label(c);
  jf = loop_test(c, jump_false(c, cond, NO_JUMP));
  comp(c, upd, false);
  emit_set_local(c, (unsigned)tmp);
  adjust(c, -1);
  comp(c, body, false);
  emit1(c, LBM_BC_GET_LOCAL, tmp);
  emit_set_local(c, (unsigned)it);
  transient(c, 1);
  emit_jump_back(c, top);
  loop_end(c, jf, mark, tail);
}

/* (looprange it start end body): end is evaluated every iteration. */
static void comp_looprange(lite_t *c, lbm_value e, unsigned k, bool tail) {
  if (k != 5) { fail(c, "looprange"); return; }
  unsigned mark = c->nscope;
  if (!loop_begin(c)) return;
  comp(c, nth(e, 2), false);
  lbm_value itv = nth(e, 1), end = nth(e, 3), body = nth(e, 4);
  int it = bind_local(c, itv);
  emit_set_local(c, (unsigned)it);
  adjust(c, -1);
  uint16_t jf;
  if (!may_set(body, itv, 0) && counted_loop(c, (unsigned)it, 1, end, false, body, &jf)) {
    loop_end(c, jf, mark, tail);
    return;
  }
  int tmp = c->nlocals < 255 ? (int)c->nlocals++ : (fail(c, "too many locals"), 0);
  unsigned top = label(c);
  emit1(c, LBM_BC_GET_LOCAL, it);
  adjust(c, 1);
  comp(c, end, false);
  emit0(c, LBM_BC_LT);
  adjust(c, -1);
  jf = loop_test_stack(c);
  emit1(c, LBM_BC_GET_LOCAL, it);
  emit1(c, LBM_BC_PUSH_I8, 1);
  emit_arith(c, LBM_BC_ADD);
  emit_set_local(c, (unsigned)tmp);
  transient(c, 2);
  comp(c, body, false);
  emit1(c, LBM_BC_GET_LOCAL, tmp);
  emit_set_local(c, (unsigned)it);
  emit_jump_back(c, top);
  loop_end(c, jf, mark, tail);
}

static void comp_break(lite_t *c, bind_t *b, lbm_value e, unsigned k, bool tail) {
  if (k > 2) { fail(c, "break"); return; }
  int d0 = c->depth;
  if (k == 2) comp(c, nth(e, 1), false);
  else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); }
  loop_t *l = &c->loops[b->slot];
  int n = c->depth - l->base;
  if (n < 0 || n > 255) { fail(c, "break"); return; }
  if (n > 0) emit1(c, LBM_BC_SLIDE, n);
  l->breaks = emit_jump(c, LBM_BC_JMP, l->breaks);
  c->depth = d0 + 1;   /* unreachable; keeps the enclosing accounting */
  finish(c, tail);
}

typedef struct { uint16_t sym; uint8_t op, arity; } inline_t;

static const inline_t inlines[] = {
  {SYM_ADD & 0xFFFF, LBM_BC_ADD, 2}, {SYM_SUB & 0xFFFF, LBM_BC_SUB, 2},
  {SYM_MUL & 0xFFFF, LBM_BC_MUL, 2}, {SYM_DIV & 0xFFFF, LBM_BC_DIV, 2},
  {SYM_MOD & 0xFFFF, LBM_BC_MOD, 2}, {SYM_NUMEQ & 0xFFFF, LBM_BC_NUM_EQ, 2},
  {SYM_LT & 0xFFFF, LBM_BC_LT, 2},   {SYM_GT & 0xFFFF, LBM_BC_GT, 2},
  {SYM_LEQ & 0xFFFF, LBM_BC_LE, 2},  {SYM_GEQ & 0xFFFF, LBM_BC_GE, 2},
  {SYM_EQ & 0xFFFF, LBM_BC_EQ, 2},   {SYM_NOT & 0xFFFF, LBM_BC_NOT, 1},
  {SYM_CAR & 0xFFFF, LBM_BC_CAR, 1}, {SYM_CDR & 0xFFFF, LBM_BC_CDR, 1},
  {SYM_CONS & 0xFFFF, LBM_BC_CONS, 2},
  {SYM_SHL & 0xFFFF, LBM_BC_SHL, 2}, {SYM_SHR & 0xFFFF, LBM_BC_SHR, 2},
  {SYM_BITWISE_AND & 0xFFFF, LBM_BC_BAND, 2}, {SYM_BITWISE_OR & 0xFFFF, LBM_BC_BOR, 2},
  {SYM_BITWISE_XOR & 0xFFFF, LBM_BC_BXOR, 2}, {SYM_BITWISE_NOT & 0xFFFF, LBM_BC_BNOT, 1},
};

static const uint8_t buf_ops[] = {
  LBM_BC_BUFGET_U8, LBM_BC_BUFGET_I8, LBM_BC_BUFGET_U16, LBM_BC_BUFGET_I16,
  LBM_BC_BUFSET_8, LBM_BC_BUFSET_8, LBM_BC_BUFSET_16, LBM_BC_BUFSET_16,
  LBM_BC_BUFGET_F32, LBM_BC_BUFSET_F32
};

static void comp_fundamental(lite_t *c, lbm_value e, unsigned k, bool tail) {
  lbm_uint ix = SYMBOL_IX(lbm_dec_sym(lbm_car(e)));
  for (unsigned i = 0; i < sizeof(inlines) / sizeof(inlines[0]); i ++) {
    if (inlines[i].sym == ix && inlines[i].arity == k - 1) {
      comp_args(c, lbm_cdr(e));
      emit_arith(c, inlines[i].op);
      adjust(c, 1 - (int)inlines[i].arity);
      finish(c, tail);
      return;
    }
  }
  comp_named_call(c, LBM_BC_CALL_FUND, lbm_car(e), lbm_cdr(e), tail);
}

static void comp_extension(lite_t *c, lbm_value e, unsigned k, bool tail) {
  lbm_uint s = lbm_dec_sym(lbm_car(e));
  for (unsigned i = 0; i < sizeof(buf_ops); i ++) {
    uint8_t op = buf_ops[i];
    unsigned arity = (op == LBM_BC_BUFSET_8 || op == LBM_BC_BUFSET_16 || op == LBM_BC_BUFSET_F32) ? 3 : 2;
    if (c->ids[N_BUFGET_U8 + i] == s && k - 1 == arity) {
      comp_named_call(c, op, lbm_car(e), lbm_cdr(e), tail);
      return;
    }
  }
  comp_named_call(c, LBM_BC_CALL_EXT, lbm_car(e), lbm_cdr(e), tail);
}

/* A macro, or a name the dynamic library defines as one, is not a call. */
static bool is_macro(lbm_value head) {
  lbm_value v;
  if (lbm_global_env_lookup(&v, head)) return lbm_is_cons(v) && lbm_car(v) == ENC_SYM_MACRO;
  const char *code;
  const char *name = lbm_get_name_by_symbol(lbm_dec_sym(head));
  return name && lbm_dyn_lib_find(name, &code) && strstr(code, "(macro ");
}

static void comp_form(lite_t *c, lbm_value e, bool tail) {
  unsigned k = list_len(c, e);
  lbm_value head = lbm_car(e);
  if (c->err) return;
  if (!lbm_is_symbol(head)) { comp_generic_call(c, e, tail); return; }
  lbm_uint s = lbm_dec_sym(head);

  if (s >= RUNTIME_SYMBOLS_START) {
    bind_t *b = lookup(c, s);
    if (b && b->kind == B_LOCAL) { comp_generic_call(c, e, tail); return; }
    if (b && b->kind == B_BREAK) { comp_break(c, b, e, k, tail); return; }
    if (b) { fail(c, "name bound by a loop macro"); return; }
    if (s == c->ids[N_LOOPWHILE]) { comp_loopwhile(c, e, k, tail); return; }
    if (s == c->ids[N_LOOPRANGE]) { comp_looprange(c, e, k, tail); return; }
    if (s == c->ids[N_LOOPFOR])   { comp_loopfor(c, e, k, tail); return; }
    if (is_macro(head)) { fail(c, "macro"); return; }
    comp_named_call(c, LBM_BC_CALL_GLOBAL, head, lbm_cdr(e), tail);
    return;
  }

  switch (SYMBOL_KIND(s)) {
  case SYMBOL_KIND_FUNDAMENTAL: comp_fundamental(c, e, k, tail); return;
  case SYMBOL_KIND_EXTENSION:   comp_extension(c, e, k, tail); return;
  case SYMBOL_KIND_APPFUN:
    // These read or change the local environment, which compiled code does not have
    if (s == SYM_SETVAR || s == SYM_EVAL || s == SYM_EVAL_PROGRAM || s == SYM_REST_ARGS) {
      fail(c, "uses the environment");
      return;
    }
    comp_named_call(c, LBM_BC_CALL_APPFUN, head, lbm_cdr(e), tail);
    return;
  default:
    break;
  }

  switch (s) {
  case SYM_QUOTE:
    if (k != 2) { fail(c, "quote"); return; }
    push_value(c, nth(e, 1));
    finish(c, tail);
    return;
  case SYM_IF:     comp_if(c, e, k, tail); return;
  case SYM_COND:   comp_cond(c, e, tail); return;
  case SYM_AND:    comp_and_or(c, e, tail, true); return;
  case SYM_OR:     comp_and_or(c, e, tail, false); return;
  case SYM_PROGN:  comp_body(c, lbm_cdr(e), tail); return;
  case SYM_LET:    comp_let(c, e, k, tail); return;
  case SYM_SETQ:   comp_setq(c, e, k, tail); return;
  case SYM_DEFINE: comp_define(c, e, k, tail); return;
  case SYM_LOOP:   comp_loop_form(c, e, k, tail); return;
  default:         fail(c, "unsupported form"); return;
  }
}

static void comp(lite_t *c, lbm_value e, bool tail) {
  if (c->err) return;
  if (++c->rec > LITE_MAX_DEPTH) {
    fail(c, "nested too deep");
  } else if (lbm_is_cons(e)) {
    comp_form(c, e, tail);
  } else {
    if (lbm_is_symbol(e)) comp_symbol(c, e);
    else push_value(c, e);
    finish(c, tail);
  }
  c->rec --;
}

/* ------------------------------------------------------------------ */
/* Extensions                                                         */

#define WHY_NOT_CLOSURE  "not a closure"
#define WHY_CAPTURES_ENV "closure captures local variables"
#define WHY_NO_MEMORY    "out of memory for the compiler (lbm_memory)"

/* Compiling is an optimization, so running out of memory for the
   compiler leaves f as it is. Returns false when the bytecode object could
   not be created, so that the evaluator can GC and call again: unreachable
   objects give their lbm_memory back. */
static bool compile_closure(lbm_value f, lbm_value *res, const char **why) {
  *res = f;
  if (!lbm_is_closure(f)) { *why = WHY_NOT_CLOSURE; return true; }
  lbm_value cl = lbm_cdr(f);
  lbm_value params = lbm_car(cl);
  lbm_value body = lbm_car(lbm_cdr(cl));
  if (!lbm_is_symbol_nil(lbm_car(lbm_cdr(lbm_cdr(cl))))) { *why = WHY_CAPTURES_ENV; return true; }

  lite_t *c = (lite_t*)lbm_malloc(sizeof(lite_t));
  if (!c) { *why = WHY_NO_MEMORY; return true; }
  memset(c, 0, sizeof(*c));
  const char *n = names;
  for (unsigned i = 0; i < N_NUM; i ++, n += strlen(n) + 1) {
    lbm_uint id;
    if (lbm_get_symbol_by_name((char*)n, &id)) c->ids[i] = id;
  }

  c->pc = LBM_BC_HDR_SIZE;
  unsigned np = list_len(c, params);
  for (lbm_value p = params; lbm_is_cons(p) && !c->err; p = lbm_cdr(p)) {
    if (lbm_is_symbol(lbm_car(p)) && lookup(c, lbm_dec_sym(lbm_car(p)))) fail(c, "repeated parameter");
    bind_local(c, lbm_car(p));
  }
  comp(c, body, true);

  *why = c->err ? c->err : "compiled";
  bool ok = true;
  if (!c->err) {
    uint8_t *h = c->code;
    h[LBM_BC_HDR_VERSION] = LBM_BC_FORMAT_VERSION;
    h[LBM_BC_HDR_NPARAMS] = (uint8_t)np;
    h[LBM_BC_HDR_NLOCALS] = (uint8_t)c->nlocals;
    h[LBM_BC_HDR_FLAGS] = 0;
    put16(h + LBM_BC_HDR_MAX_STACK, c->max_stack);
    put16(h + LBM_BC_HDR_CODE_LEN, (int)(c->pc - LBM_BC_HDR_SIZE));

    /* No GC can run inside an extension, so the constants are safe until
       they are copied into the object. */
    lbm_value bc = lbm_bc_create(c->code, c->pc, false, false, c->consts, c->nconsts);
    if (bc == ENC_SYM_MERROR) ok = false;
    else if (lbm_is_symbol(bc)) *why = "malformed bytecode";
    else *res = bc;
  }
  lbm_free(c);
  return ok;
}

/* (bc-lite-compile f) */
static lbm_value ext_bc_lite_compile(lbm_value *args, lbm_uint argn) {
  if (argn != 1) return ENC_SYM_TERROR;
  lbm_value res;
  const char *why;
  if (!compile_closure(args[0], &res, &why)) return ENC_SYM_MERROR;
  return res;
}

/* (bc-lite-compile-reason f) */
static lbm_value ext_bc_lite_compile_reason(lbm_value *args, lbm_uint argn) {
  if (argn != 1) return ENC_SYM_TERROR;
  lbm_value res, str;
  const char *why;
  if (!compile_closure(args[0], &res, &why)) return ENC_SYM_MERROR;
  size_t n = strlen(why);
  if (!lbm_heap_allocate_array(&str, (lbm_uint)(n + 1))) return ENC_SYM_MERROR;
  memcpy(((lbm_array_header_t*)lbm_car(str))->data, why, n + 1);
  return str;
}

void lbm_bc_lite_extensions_init(void) {
  lbm_add_extension("bc-lite-compile", ext_bc_lite_compile);
  lbm_add_extension("bc-lite-compile-reason", ext_bc_lite_compile_reason);
}

#else
// Avoid an empty translation unit when the feature is not enabled.
typedef int lbm_bc_lite_extensions_unused_t;
#endif
