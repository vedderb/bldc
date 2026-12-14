/*
    Copyright 2026 Joel Svensson        svenssonjoel@yahoo.se
    Copyright 2026 Jeff Friesen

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
  lbmc compiler core. See lbmc.h for the API and lbm_bc_format.h for
  the bytecode format and the instruction set.

  Error handling: any failure longjmps back to lbmc_compile_toplevel,
  which releases the arena and reports the reason. No memory is held
  outside the arena, so this is leak free. setjmp/longjmp never cross a
  front-end or sink callback boundary in a way that skips cleanup the
  callee needs: the callbacks themselves never call back into lbmc.

  Value stack accounting: c->depth tracks the operand stack height at
  every point of the generated code. The bound written into the chunk
  header is the one lbm_bc_verify_depths computes, which includes the
  exit records and function slots of calls that may hand control to
  the evaluator.
*/

#include <string.h>
#include <setjmp.h>

#include "lbmc_internal.h"
#include "lbm_bc_format.h"
#include "lbm_bc_verify.h"

#define MAX_LOCALS        255
#define MAX_CONSTS        256    /* u8 constant operands in v1 */
#define MAX_ARGS          255
#define MAX_CODE          65535
#define TRAP_RECORD       7      /* exit record (4) + the evaluator's trap record (3) */

/* ------------------------------------------------------------------ */
/* Compiler state                                                     */

/* Each arena block is in a list from the newest to the oldest, linked both
   ways so that a block can be freed before the arena is released. seq is
   the block's allocation number << 1, with bit 0 set for a temporary
   array (see list_elems). The union aligns what follows the header. */
typedef union arena_hdr_u {
  struct {
    union arena_hdr_u *older, *newer;
    unsigned int       seq;
  } h;
  double d; uint64_t u; void *p;
} arena_hdr_t;

typedef struct {
  unsigned int base_depth;  /* stack depth with the loop result on top */
  size_t      *patches;     /* break jumps to patch to the loop end    */
  unsigned int npatches;
  unsigned int cap;
  bool         void_loop;   /* true when loop result is discarded      */
} loop_t;

typedef enum {
  BIND_LOCAL,
  BIND_POISON,              /* name bound by a core macro expansion    */
  BIND_BREAK,
  BIND_RETURN
} bind_kind_t;

typedef struct {
  const char  *name;
  size_t       len;
  bind_kind_t  kind;
  unsigned int slot;
  loop_t      *loop;
  bool         is_num;
  bool         priv_f32;
} binding_t;

typedef enum { CONST_NUM, CONST_SYM, CONST_DATUM, CONST_RECV } const_kind_t;

typedef struct {
  const_kind_t  kind;
  lbmc_number_t num;
  const char   *name;
  size_t        len;
  lbmc_node     node;
  lbmc_node    *elems;      /* CONST_RECV: the recv form's elements */
  unsigned int  nelems, first;
} const_t;

typedef struct {
  const lbmc_ast_api_t *ast;
  void                 *fe;
  const lbmc_env_t     *env;
  jmp_buf               jb;
  lbmc_reason_t         err;
  lbmc_node             err_at;
  arena_hdr_t          *arena;     /* the newest block */
  unsigned int          seq;       /* blocks allocated so far */

  lbmc_ir_t   *ir;          /* instruction list (see lbmc_internal.h) */
  unsigned int nir;
  unsigned int ir_cap;
  unsigned int nlabels;

  uint8_t     *code;        /* assembled chunk: header + instructions */
  size_t       code_len;

  binding_t   *scope;
  unsigned int nscope;
  unsigned int scope_cap;

  const_t     *consts;
  unsigned int nconsts;
  unsigned int consts_cap;

  unsigned int nlocals;
  int          depth;
  unsigned int ntrap;
  unsigned int rec;
  int          rest_slot;   /* local of the rest-args list, -1 if unused */
  lbmc_node    fun_body;
  lbmc_node   *pending;     /* var/let patterns whose values are being compiled */
  unsigned int npending;
  unsigned int pending_cap;
  bool         const_lists; /* the sink takes list constants */
} comp_t;

/* ------------------------------------------------------------------ */
/* Errors and memory                                                  */

#if defined(__GNUC__)
#define LBMC_NORETURN __attribute__((noreturn))
#else
#define LBMC_NORETURN
#endif

static LBMC_NORETURN void fail(comp_t *c, lbmc_reason_t r, lbmc_node at);
static void fail(comp_t *c, lbmc_reason_t r, lbmc_node at) {
  c->err = r;
  c->err_at = at;
  longjmp(c->jb, 1);
}

static void *arena_alloc(comp_t *c, size_t n, bool temp) {
  arena_hdr_t *h = (arena_hdr_t*)c->env->alloc(c->env->ctx, sizeof(arena_hdr_t) + n);
  if (!h) fail(c, LBMC_NO_MEMORY, NULL);
  h->h.older = c->arena;
  h->h.newer = NULL;
  if (c->arena) c->arena->h.newer = h;
  h->h.seq = (++c->seq << 1) | (temp ? 1u : 0u);
  c->arena = h;
  return (void*)(h + 1);
}

static void *c_alloc(comp_t *c, size_t n) {
  return arena_alloc(c, n, false);
}

/* Free one block before the arena is released. */
static void arena_free(comp_t *c, void *p) {
  arena_hdr_t *h = (arena_hdr_t*)p - 1;
  if (h->h.newer) h->h.newer->h.older = h->h.older;
  else c->arena = h->h.older;
  if (h->h.older) h->h.older->h.newer = h->h.newer;
  c->env->free(c->env->ctx, h);
}

static void arena_release(comp_t *c) {
  arena_hdr_t *h = c->arena;
  while (h) {
    arena_hdr_t *older = h->h.older;
    c->env->free(c->env->ctx, h);
    h = older;
  }
  c->arena = NULL;
}

/* Free the temporary arrays allocated after mark (a value of c->seq). */
static void free_temps(comp_t *c, unsigned int mark) {
  arena_hdr_t *h = c->arena;
  while (h && (h->h.seq >> 1) > mark) {
    arena_hdr_t *older = h->h.older;
    if (h->h.seq & 1u) arena_free(c, h + 1);
    h = older;
  }
}

/* Keep an array from list_elems until the arena is released, for when
   it is needed after the comp() that made it has returned. */
static void keep_elems(lbmc_node *e) {
  if (e) ((arena_hdr_t*)e - 1)->h.seq &= ~1u;
}

/* Grow an arena allocated array to hold at least need elements. The old
   array is freed, so no pointer into it may be kept across a grow. */
static void *grow(comp_t *c, void *arr, size_t elem, unsigned int n,
                  unsigned int *cap, unsigned int need) {
  if (need <= *cap) return arr;
  unsigned int new_cap = *cap ? *cap * 2 : 8;
  while (new_cap < need) new_cap *= 2;
  void *na = c_alloc(c, (size_t)new_cap * elem);
  if (n) memcpy(na, arr, (size_t)n * elem);
  if (arr) arena_free(c, arr);
  *cap = new_cap;
  return na;
}

/* ------------------------------------------------------------------ */
/* AST helpers                                                        */

static lbmc_kind_t kind_of(comp_t *c, lbmc_node n) {
  return c->ast->kind(c->fe, n);
}

static const char *sym_name(comp_t *c, lbmc_node n, size_t *len) {
  const char *s = c->ast->symbol_name(c->fe, n, len);
  if (!s || *len == 0) fail(c, LBMC_UNSUPPORTED_FORM, n);
  return s;
}

static bool name_eq(const char *a, size_t alen, const char *b) {
  size_t blen = strlen(b);
  return alen == blen && memcmp(a, b, alen) == 0;
}

static bool is_sym(comp_t *c, lbmc_node n, const char *name) {
  if (kind_of(c, n) != LBMC_NODE_SYMBOL) return false;
  size_t len;
  const char *s = sym_name(c, n, &len);
  return name_eq(s, len, name);
}

/* Collect the elements of a list into a temporary arena array (NULL for
   the empty list). The array is freed when the comp() it was made in
   returns, so it must not be kept beyond that without keep_elems. */
static unsigned int list_elems(comp_t *c, lbmc_node n, lbmc_node **out) {
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, n, &it)) {
    fail(c, LBMC_SYNTAX, n);
  }
  unsigned int cnt = 0;
  lbmc_node e;
  while (c->ast->list_next(c->fe, &it, &e)) cnt ++;
  lbmc_node *arr = NULL;
  if (cnt > 0) {
    arr = (lbmc_node*)arena_alloc(c, (size_t)cnt * sizeof(lbmc_node), true);
    if (!c->ast->list_begin(c->fe, n, &it)) fail(c, LBMC_SYNTAX, n);
    for (unsigned int i = 0; i < cnt; i ++) {
      if (!c->ast->list_next(c->fe, &it, &arr[i])) fail(c, LBMC_SYNTAX, n);
    }
  }
  *out = arr;
  return cnt;
}

static const lbmc_builtin_t *builtin(const char *name, size_t len) {
  for (unsigned int i = 0; i < lbmc_num_builtins; i ++) {
    if (name_eq(name, len, lbmc_builtins[i].name)) return &lbmc_builtins[i];
  }
  return NULL;
}

static lbmc_sym_class_t classify(comp_t *c, const char *name, size_t len) {
  if (!c->ast->classify_symbol) return LBMC_SYM_UNKNOWN;
  return c->ast->classify_symbol(c->fe, name, len);
}

/* ------------------------------------------------------------------ */
/* Scope                                                              */

static binding_t *lookup(comp_t *c, const char *name, size_t len) {
  for (unsigned int i = c->nscope; i > 0; i --) {
    binding_t *b = &c->scope[i - 1];
    if (b->len == len && memcmp(b->name, name, len) == 0) return b;
  }
  return NULL;
}

static binding_t *push_binding(comp_t *c, const char *name, size_t len, bind_kind_t k) {
  c->scope = (binding_t*)grow(c, c->scope, sizeof(binding_t), c->nscope,
                              &c->scope_cap, c->nscope + 1);
  binding_t *b = &c->scope[c->nscope++];
  b->name = name;
  b->len = len;
  b->kind = k;
  b->slot = 0;
  b->loop = NULL;
  b->is_num = false;
  b->priv_f32 = false;
  return b;
}

static unsigned int new_slot(comp_t *c, lbmc_node at) {
  if (c->nlocals >= MAX_LOCALS) fail(c, LBMC_LIMIT, at);
  return c->nlocals++;
}

/* Bind a symbol node as a fresh local variable. */
static unsigned int bind_local(comp_t *c, lbmc_node sym) {
  if (kind_of(c, sym) != LBMC_NODE_SYMBOL) fail(c, LBMC_SYNTAX, sym);
  size_t len;
  const char *name = sym_name(c, sym, &len);
  if (builtin(name, len)) fail(c, LBMC_SYNTAX, sym); /* cannot rebind built-ins */
  binding_t *b = push_binding(c, name, len, BIND_LOCAL);
  b->slot = new_slot(c, sym);
  return b->slot;
}

/* ------------------------------------------------------------------ */
/* Code emission                                                      */

static void emit4(comp_t *c, unsigned int op, int32_t a, int32_t b, int32_t cc, int32_t dd) {
  c->ir = (lbmc_ir_t*)grow(c, c->ir, sizeof(lbmc_ir_t), c->nir, &c->ir_cap, c->nir + 1);
  lbmc_ir_t *x = &c->ir[c->nir++];
  x->op = (uint8_t)op;
  x->a = a;
  x->b = b;
  x->c = cc;
  x->d = dd;
}

static void emit(comp_t *c, unsigned int op, int32_t a, int32_t b, int32_t cc) {
  emit4(c, op, a, b, cc, 0);
}

#define emit0(c, op)       emit((c), (op), 0, 0, 0)
#define emit1(c, op, a)    emit((c), (op), (int32_t)(a), 0, 0)
#define emit2(c, op, a, b) emit((c), (op), (int32_t)(a), (int32_t)(b), 0)

static void adjust(comp_t *c, int delta) {
  c->depth += delta;
}

/* Labels are entries in the instruction list. Jumps refer to label
   numbers, which the assembler resolves to offsets. */

static void place_label(comp_t *c, size_t label) {
  emit1(c, LBMC_IR_LABEL, label);
}

/* A new label at the current position (a backward jump target). */
static size_t here(comp_t *c) {
  size_t l = c->nlabels++;
  place_label(c, l);
  return l;
}

/* A forward jump to a label that is placed later with patch_jump. */
static size_t emit_jump(comp_t *c, lbm_bc_op_t op) {
  size_t l = c->nlabels++;
  emit1(c, op, l);
  return l;
}

/* Place the label of a forward jump at the current position. target is
   a label at that same position (from here()). */
static void patch_jump(comp_t *c, size_t label, size_t target) {
  (void)target;
  place_label(c, label);
}

static void emit_jump_back(comp_t *c, lbm_bc_op_t op, size_t target) {
  emit1(c, op, target);
}

static void emit_slot_op(comp_t *c, lbm_bc_op_t op, unsigned int slot) {
  emit1(c, op, slot);
  adjust(c, op == LBM_BC_GET_LOCAL ? 1 : -1);
}

/* ------------------------------------------------------------------ */
/* Constants                                                          */

/* Same type and the same bits. Only the bytes of the type are compared:
   an f32 sets just v.f, and the rest of the union is whatever the front
   end left there. Bits rather than ==, so that -0.0 and 0.0 stay apart. */
static bool num_eq(const lbmc_number_t *x, const lbmc_number_t *y) {
  if (x->type != y->type) return false;
  if (x->type == LBMC_NUM_F32) return memcmp(&x->v.f, &y->v.f, sizeof(x->v.f)) == 0;
  return memcmp(&x->v, &y->v, sizeof(x->v)) == 0;
}

static unsigned int add_const(comp_t *c, const_t *k, lbmc_node at) {
  for (unsigned int i = 0; i < c->nconsts; i ++) {
    const_t *e = &c->consts[i];
    if (e->kind != k->kind) continue;
    if (k->kind == CONST_SYM && e->len == k->len &&
        memcmp(e->name, k->name, k->len) == 0) return i;
    if (k->kind == CONST_NUM && num_eq(&e->num, &k->num)) return i;
  }
  if (c->nconsts >= MAX_CONSTS) fail(c, LBMC_LIMIT, at);
  c->consts = (const_t*)grow(c, c->consts, sizeof(const_t), c->nconsts,
                             &c->consts_cap, c->nconsts + 1);
  c->consts[c->nconsts] = *k;
  return c->nconsts++;
}

static unsigned int const_sym(comp_t *c, const char *name, size_t len, lbmc_node at) {
  const_t k;
  memset(&k, 0, sizeof(k));
  k.kind = CONST_SYM;
  k.name = name;
  k.len = len;
  return add_const(c, &k, at);
}

static unsigned int const_num(comp_t *c, const lbmc_number_t *num, lbmc_node at) {
  const_t k;
  memset(&k, 0, sizeof(k));
  k.kind = CONST_NUM;
  k.num = *num;
  return add_const(c, &k, at);
}

static unsigned int const_datum(comp_t *c, lbmc_node n) {
  const_t k;
  memset(&k, 0, sizeof(k));
  k.kind = CONST_DATUM;
  k.node = n;
  return add_const(c, &k, n);
}

static void emit_push_const(comp_t *c, unsigned int ci) {
  emit1(c, LBM_BC_PUSH_CONST, ci);
  adjust(c, 1);
}

/* ------------------------------------------------------------------ */
/* Expressions                                                        */

static void comp(comp_t *c, lbmc_node n, bool tail);
static void comp_void(comp_t *c, lbmc_node n);
static bool env_dependent(const char *name, size_t len);

static void finish(comp_t *c, bool tail) {
  if (tail) {
    emit0(c, LBM_BC_RETURN);
    adjust(c, -1);
  }
}

static void comp_number(comp_t *c, lbmc_node n) {
  lbmc_number_t num;
  if (!c->ast->number(c->fe, n, &num)) fail(c, LBMC_SYNTAX, n);
  if (num.type == LBMC_NUM_I && num.v.i >= -128 && num.v.i <= 127) {
    emit1(c, LBM_BC_PUSH_I8, num.v.i);
    adjust(c, 1);
  } else {
    emit_push_const(c, const_num(c, &num, n));
  }
}

static void comp_symbol(comp_t *c, lbmc_node n) {
  size_t len;
  const char *name = sym_name(c, n, &len);
  binding_t *b = lookup(c, name, len);
  if (b) {
    switch (b->kind) {
    case BIND_LOCAL:  emit_slot_op(c, LBM_BC_GET_LOCAL, b->slot); return;
    case BIND_POISON: fail(c, LBMC_HYGIENE, n);
    default:          fail(c, LBMC_ESCAPING_BREAK, n);
    }
  }
  if (name_eq(name, len, "nil")) { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); return; }
  if (name_eq(name, len, "t"))   { emit0(c, LBM_BC_PUSH_T);   adjust(c, 1); return; }
  if (env_dependent(name, len) || name_eq(name, len, "setq")) fail(c, LBMC_ENV_DEPENDENT, n);
  if (builtin(name, len) || classify(c, name, len) == LBMC_SYM_EXTENSION) {
    /* built-in and extension symbols evaluate to themselves */
    emit_push_const(c, const_sym(c, name, len, n));
    return;
  }
  emit1(c, LBM_BC_GET_GLOBAL, const_sym(c, name, len, n));
  adjust(c, 1);
}

static void comp_args(comp_t *c, lbmc_node *e, unsigned int k) {
  if (k > MAX_ARGS) fail(c, LBMC_LIMIT, NULL);
  for (unsigned int i = 0; i < k; i ++) comp(c, e[i], false);
}

/* The VM puts the extra arguments in rest_slot. (rest-args n) indexes it
   when n is a number and returns the full list otherwise, as apply_rest_args
   does; other argument counts are left to the evaluator. */
static void comp_rest_args(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (c->rest_slot < 0 || k > 2) fail(c, LBMC_ENV_DEPENDENT, e[0]);
  emit_slot_op(c, LBM_BC_GET_LOCAL, (unsigned int)c->rest_slot);
  if (k == 2) {
    comp(c, e[1], false);
    if (kind_of(c, e[1]) == LBMC_NODE_NUMBER) {
      emit2(c, LBM_BC_CALL_FUND, const_sym(c, "ix", 2, e[0]), 2);
      adjust(c, -1);
    } else {
      emit0(c, LBM_BC_DUP);
      adjust(c, 1);
      emit2(c, LBM_BC_CALL_FUND, const_sym(c, "number?", 7, e[0]), 1);
      size_t not_num = emit_jump(c, LBM_BC_JMP_NIL);
      adjust(c, -1);
      int d_arg = c->depth;
      emit2(c, LBM_BC_CALL_FUND, const_sym(c, "ix", 2, e[0]), 2);
      adjust(c, -1);
      size_t done = emit_jump(c, LBM_BC_JMP);
      place_label(c, not_num);
      c->depth = d_arg;
      emit0(c, LBM_BC_POP);
      adjust(c, -1);
      place_label(c, done);
    }
  }
  finish(c, tail);
}

/* Call of a function known by name, with arguments e[1 .. k-1]. */
static void comp_named_call(comp_t *c, lbm_bc_op_t op, lbmc_node head,
                            lbmc_node *e, unsigned int k, bool tail) {
  size_t len;
  const char *name = sym_name(c, head, &len);
  unsigned int ci = const_sym(c, name, len, head);
  unsigned int argc = k - 1;
  comp_args(c, e + 1, argc);
  if (op == LBM_BC_CALL_GLOBAL && tail) op = LBM_BC_TAIL_CALL_GLOBAL;
  emit2(c, op, ci, argc);
  adjust(c, 1 - (int)argc);
  if (op == LBM_BC_TAIL_CALL_GLOBAL) {
    adjust(c, -1);  /* control does not continue here */
  } else {
    finish(c, tail);
  }
}

/* Call where the function is computed: (f-expr args ...). */
static void comp_generic_call(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  comp(c, e[0], false);
  unsigned int argc = k - 1;
  comp_args(c, e + 1, argc);
  emit1(c, tail ? LBM_BC_TAIL_CALL : LBM_BC_CALL, argc);
  adjust(c, -(int)argc);
  if (tail) adjust(c, -1); /* control does not continue here */
}

typedef struct { const char *name; lbm_bc_op_t op; unsigned int arity; } inline_t;

static const inline_t inlines[] = {
  {"+",   LBM_BC_ADD,    2}, {"-",   LBM_BC_SUB, 2}, {"*",  LBM_BC_MUL, 2},
  {"/",   LBM_BC_DIV,    2}, {"mod", LBM_BC_MOD, 2}, {"=",  LBM_BC_NUM_EQ, 2},
  {"<",   LBM_BC_LT,     2}, {">",   LBM_BC_GT,  2}, {"<=", LBM_BC_LE, 2},
  {">=",  LBM_BC_GE,     2}, {"eq",  LBM_BC_EQ,  2}, {"not", LBM_BC_NOT, 1},
  {"car", LBM_BC_CAR,    1}, {"cdr", LBM_BC_CDR, 1}, {"cons", LBM_BC_CONS, 2},
  {"shl", LBM_BC_SHL,    2}, {"shr", LBM_BC_SHR, 2}, {"bitwise-and", LBM_BC_BAND, 2},
  {"bitwise-or", LBM_BC_BOR, 2}, {"bitwise-xor", LBM_BC_BXOR, 2},
  {"bitwise-not", LBM_BC_BNOT, 1},
};

static bool is_i8_node(comp_t *c, lbmc_node n, int *out_v);

static bool try_inline(comp_t *c, const char *name, size_t len,
                       lbmc_node *e, unsigned int k, bool tail) {
  for (unsigned int i = 0; i < sizeof(inlines) / sizeof(inlines[0]); i ++) {
    if (name_eq(name, len, inlines[i].name) && k - 1 == inlines[i].arity) {
      int imm;
      if (inlines[i].arity == 2 &&
          (inlines[i].op == LBM_BC_ADD || inlines[i].op == LBM_BC_MUL) &&
          is_i8_node(c, e[1], &imm) && !is_i8_node(c, e[2], &imm)) {
        comp(c, e[2], false);
        comp_number(c, e[1]);
      } else {
        comp_args(c, e + 1, k - 1);
      }
      emit0(c, inlines[i].op);
      adjust(c, 1 - (int)inlines[i].arity);
      finish(c, tail);
      return true;
    }
  }
  return false;
}

/* Byte array extensions with an inline fast path in the VM. Only the
   forms without a byte order argument, which default to big endian. */
static const inline_t buf_inlines[] = {
  {"bufget-u8",  LBM_BC_BUFGET_U8,  2}, {"bufget-i8",  LBM_BC_BUFGET_I8,  2},
  {"bufget-u16", LBM_BC_BUFGET_U16, 2}, {"bufget-i16", LBM_BC_BUFGET_I16, 2},
  {"bufset-u8",  LBM_BC_BUFSET_8,   3}, {"bufset-i8",  LBM_BC_BUFSET_8,   3},
  {"bufset-u16", LBM_BC_BUFSET_16,  3}, {"bufset-i16", LBM_BC_BUFSET_16,  3},
  {"bufget-f32", LBM_BC_BUFGET_F32, 2}, {"bufset-f32", LBM_BC_BUFSET_F32, 3},
};

static bool try_inline_buf(comp_t *c, const char *name, size_t len,
                           lbmc_node *e, unsigned int k, bool tail) {
  for (unsigned int i = 0; i < sizeof(buf_inlines) / sizeof(buf_inlines[0]); i ++) {
    if (name_eq(name, len, buf_inlines[i].name) && k - 1 == buf_inlines[i].arity) {
      comp_named_call(c, buf_inlines[i].op, e[0], e, k, tail);
      return true;
    }
  }
  return false;
}

/* Apply-funs that read or modify the local environment. Bytecode frames
   do not have one, so their behaviour would differ. */
static bool env_dependent(const char *name, size_t len) {
  return name_eq(name, len, "eval") || name_eq(name, len, "eval-program") ||
         name_eq(name, len, "setvar") || name_eq(name, len, "set") ||
         name_eq(name, len, "rest-args");
}

/* Macros that the compiler does not handle inside a function body. */
static bool known_macro(const char *name, size_t len) {
  static const char *names[] = {
    "defun", "defunret", "defmacro", "defstruct", NULL
  };
  for (unsigned int i = 0; names[i]; i ++) if (name_eq(name, len, names[i])) return true;
  return false;
}

/* --- special forms --------------------------------------------------- */

static void push_datum(comp_t *c, lbmc_node d) {
  switch (kind_of(c, d)) {
  case LBMC_NODE_SYMBOL: {
    size_t len;
    const char *name = sym_name(c, d, &len);
    if (name_eq(name, len, "nil"))    { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); }
    else if (name_eq(name, len, "t")) { emit0(c, LBM_BC_PUSH_T);   adjust(c, 1); }
    else emit_push_const(c, const_sym(c, name, len, d));
  } break;
  case LBMC_NODE_NUMBER:
    comp_number(c, d);
    break;
  case LBMC_NODE_LIST: {
    lbmc_iter_t it;
    lbmc_node first;
    if (c->ast->list_begin(c->fe, d, &it) && !c->ast->list_next(c->fe, &it, &first)) {
      emit0(c, LBM_BC_PUSH_NIL); /* '() */
      adjust(c, 1);
    } else {
      emit_push_const(c, const_datum(c, d));
    }
  } break;
  default:
    emit_push_const(c, const_datum(c, d));
  }
}

static void comp_quote(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 2) fail(c, LBMC_SYNTAX, e[0]);
  push_datum(c, e[1]);
  finish(c, tail);
}

static bool sym_named(comp_t *c, lbmc_node n, const char *name, size_t len) {
  if (kind_of(c, n) != LBMC_NODE_SYMBOL) return false;
  size_t nlen;
  const char *s = sym_name(c, n, &nlen);
  return nlen == len && memcmp(s, name, len) == 0;
}

/* (setq name ..), (set 'name ..) or (setvar 'name ..) anywhere in n */
static bool sets_name(comp_t *c, lbmc_node n, const char *name, size_t len) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, n);
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST) {
    c->rec --;
    return false;
  }
  if (!c->ast->list_begin(c->fe, n, &it)) {
    c->rec --;
    return true;
  }
  lbmc_node e[2];
  unsigned int k = 0;
  lbmc_node x;
  while (c->ast->list_next(c->fe, &it, &x)) {
    if (k == 0 && is_sym(c, x, "quote")) { c->rec --; return false; }
    if (k < 2) e[k] = x;
    k ++;
    if (sets_name(c, x, name, len)) { c->rec --; return true; }
  }
  c->rec --;
  if (k < 2) return false;
  lbmc_node target = e[1];
  if (is_sym(c, e[0], "set") || is_sym(c, e[0], "setvar")) {
    lbmc_iter_t qit;
    lbmc_node q0, q1, q2;
    if (kind_of(c, target) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, target, &qit) ||
        !c->ast->list_next(c->fe, &qit, &q0) || !c->ast->list_next(c->fe, &qit, &q1) ||
        c->ast->list_next(c->fe, &qit, &q2) || !is_sym(c, q0, "quote")) return false;
    target = q1;
  } else if (!is_sym(c, e[0], "setq")) {
    return false;
  }
  return sym_named(c, target, name, len);
}

/* True if the pattern pat binds name. */
static bool pattern_binds(comp_t *c, lbmc_node pat, const char *name, size_t len) {
  if (kind_of(c, pat) == LBMC_NODE_SYMBOL) return sym_named(c, pat, name, len);
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, pat);
  lbmc_node *ps;
  unsigned int n = list_elems(c, pat, &ps);
  for (unsigned int i = 0; i < n; i ++) {
    if (is_sym(c, ps[i], ".")) continue;
    if (pattern_binds(c, ps[i], name, len)) { c->rec --; return true; }
  }
  c->rec --;
  return false;
}

/* While the value of a var or let binding is compiled, the evaluator has
   already bound the names of that binding, and of the later bindings of
   the same let, to placeholders. A closure made in the value captures the
   placeholders and later sees the values, which is how a lambda can call
   itself through the name it is bound to. A copy of a local cannot do
   that, so such a lambda is left to the interpreter. */
static void push_pending(comp_t *c, lbmc_node pat) {
  c->pending = (lbmc_node*)grow(c, c->pending, sizeof(lbmc_node), c->npending,
                                &c->pending_cap, c->npending + 1);
  c->pending[c->npending++] = pat;
}

static bool is_pending(comp_t *c, const char *name, size_t len) {
  for (unsigned int i = 0; i < c->npending; i ++) {
    if (pattern_binds(c, c->pending[i], name, len)) return true;
  }
  return false;
}

/* The locals that the lambda body n refers to, excluding its parameters
   (none if params is NULL).
   The interpreter's closure shares them with the function, so they are only
   copied when nothing sets them, and anything that can reach locals in other
   ways is left to the interpreter. */
static void find_captures(comp_t *c, lbmc_node n, lbmc_node params,
                          binding_t ***caps, unsigned int *ncaps, unsigned int *cap) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, n);
  lbmc_iter_t it;
  lbmc_node x;
  if (kind_of(c, n) == LBMC_NODE_LIST) {
    if (!c->ast->list_begin(c->fe, n, &it)) fail(c, LBMC_CLOSURE, n);
    while (c->ast->list_next(c->fe, &it, &x)) find_captures(c, x, params, caps, ncaps, cap);
    c->rec --;
    return;
  }
  c->rec --;
  if (kind_of(c, n) != LBMC_NODE_SYMBOL) return;
  size_t len;
  const char *name = sym_name(c, n, &len);
  if (env_dependent(name, len) || classify(c, name, len) == LBMC_SYM_MACRO) fail(c, LBMC_CLOSURE, n);
  if (params && !c->ast->list_begin(c->fe, params, &it)) fail(c, LBMC_SYNTAX, params);
  while (params && c->ast->list_next(c->fe, &it, &x)) {
    if (sym_named(c, x, name, len)) return;
  }
  if (is_pending(c, name, len)) fail(c, LBMC_CLOSURE, n);
  binding_t *b = lookup(c, name, len);
  if (!b) return;
  if (b->kind != BIND_LOCAL || sets_name(c, c->fun_body, name, len)) fail(c, LBMC_CLOSURE, n);
  for (unsigned int i = 0; i < *ncaps; i ++) {
    if ((*caps)[i] == b) return;
  }
  *caps = (binding_t**)grow(c, *caps, sizeof(binding_t*), *ncaps, cap, *ncaps + 1);
  (*caps)[(*ncaps)++] = b;
}

/* (fn params body) -> (closure params body env), built as the interpreter
   would, with env holding copies of the captured locals. */
/* With closure, params and body pushed: the env of copies of caps, and the
   closure list. */
static void close_lambda(comp_t *c, binding_t **caps, unsigned int ncaps, lbmc_node at) {
  for (unsigned int i = 0; i < ncaps; i ++) {
    emit_push_const(c, const_sym(c, caps[i]->name, caps[i]->len, at));
    emit_slot_op(c, LBM_BC_GET_LOCAL, caps[i]->slot);
    emit0(c, LBM_BC_CONS);
    adjust(c, -1);
  }
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  for (unsigned int i = 0; i < ncaps; i ++) {
    emit0(c, LBM_BC_CONS);
    adjust(c, -1);
  }
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  for (unsigned int i = 0; i < 4; i ++) {
    emit0(c, LBM_BC_CONS);
    adjust(c, -1);
  }
}

static void comp_lambda(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 3) fail(c, LBMC_SYNTAX, e[0]);
  binding_t **caps = NULL;
  unsigned int ncaps = 0, cap = 0;
  find_captures(c, e[2], e[1], &caps, &ncaps, &cap);
  emit_push_const(c, const_sym(c, "closure", 7, e[0]));
  push_datum(c, e[1]);
  push_datum(c, e[2]);
  close_lambda(c, caps, ncaps, e[0]);
  finish(c, tail);
}

/* (loopwhile-thd stk cnd body) -> (spawn stk ... (fn () (loopwhile cnd body))),
   as the macro expands it, with the elements of stk as arguments when it
   is a list. The thread runs the closure, so its loop is interpreted. */
static void comp_loopwhile_thd(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 4) fail(c, LBMC_SYNTAX, e[0]);
  lbmc_node *stk = &e[1];
  unsigned int argc = is_sym(c, e[1], "nil") ? 0 :
                      kind_of(c, e[1]) == LBMC_NODE_LIST ? list_elems(c, e[1], &stk) : 1;
  comp_args(c, stk, argc);
  /* After the arguments: caps points into c->scope, which comp() can grow */
  binding_t **caps = NULL;
  unsigned int ncaps = 0, cap = 0;
  find_captures(c, e[2], NULL, &caps, &ncaps, &cap);
  find_captures(c, e[3], NULL, &caps, &ncaps, &cap);
  emit_push_const(c, const_sym(c, "closure", 7, e[0]));
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  emit_push_const(c, const_sym(c, "loopwhile", 9, e[0]));
  push_datum(c, e[2]);
  push_datum(c, e[3]);
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  for (unsigned int i = 0; i < 3; i ++) {
    emit0(c, LBM_BC_CONS);
    adjust(c, -1);
  }
  close_lambda(c, caps, ncaps, e[0]);
  emit2(c, LBM_BC_CALL_APPFUN, const_sym(c, "spawn", 5, e[0]), argc + 1);
  adjust(c, -(int)argc);
  finish(c, tail);
}

static bool has_unsafe_var_mutation(comp_t *c, lbmc_node n, const char *name, size_t len) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, n);
  if (sets_name(c, n, name, len)) { c->rec --; return true; }
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST) {
    c->rec --;
    return false;
  }
  if (!c->ast->list_begin(c->fe, n, &it)) {
    c->rec --;
    return true;
  }
  lbmc_node x;
  bool first = true;
  while (c->ast->list_next(c->fe, &it, &x)) {
    if (first) {
      first = false;
      if (is_sym(c, x, "quote")) { c->rec --; return false; }
      if (is_sym(c, x, "set") || is_sym(c, x, "setvar") ||
          is_sym(c, x, "eval") || is_sym(c, x, "eval-program")) {
        c->rec --;
        return true;
      }
    }
    if (has_unsafe_var_mutation(c, x, name, len)) { c->rec --; return true; }
  }
  c->rec --;
  return false;
}

static bool is_i8_node(comp_t *c, lbmc_node n, int *out) {
  if (kind_of(c, n) != LBMC_NODE_NUMBER) return false;
  lbmc_number_t num;
  if (!c->ast->number(c->fe, n, &num)) return false;
  if (num.type == LBMC_NUM_I && num.v.i >= -128 && num.v.i <= 127) {
    *out = (int)num.v.i;
    return true;
  }
  return false;
}

static bool is_pure_void_expr(comp_t *c, lbmc_node n) {
  switch (kind_of(c, n)) {
  case LBMC_NODE_NUMBER: {
    lbmc_number_t num;
    return c->ast->number(c->fe, n, &num);
  }
  case LBMC_NODE_SYMBOL: {
    size_t len;
    const char *name = sym_name(c, n, &len);
    binding_t *b = lookup(c, name, len);
    if (b) return b->kind == BIND_LOCAL;
    return name_eq(name, len, "nil") || name_eq(name, len, "t");
  }
  case LBMC_NODE_LIST: {
    lbmc_node *e;
    unsigned int k = list_elems(c, n, &e);
    if (k == 0) return true;
    return k == 2 && is_sym(c, e[0], "quote") && !lookup(c, "quote", 5);
  }
  default:
    return false;
  }
}

static bool unwrap_not(comp_t *c, lbmc_node cond, lbmc_node *inner) {
  if (kind_of(c, cond) != LBMC_NODE_LIST || lookup(c, "not", 3)) return false;
  lbmc_node *ce;
  if (list_elems(c, cond, &ce) != 2 || !is_sym(c, ce[0], "not")) return false;
  *inner = ce[1];
  return true;
}

static void comp_jump_true(comp_t *c, lbmc_node expr, size_t true_lbl);

static void comp_jump_false(comp_t *c, lbmc_node expr, size_t false_lbl) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, expr);
  if (kind_of(c, expr) == LBMC_NODE_LIST) {
    lbmc_node *e;
    unsigned int k = list_elems(c, expr, &e);
    if (k > 0 && kind_of(c, e[0]) == LBMC_NODE_SYMBOL) {
      if (k == 2 && is_sym(c, e[0], "not") && !lookup(c, "not", 3)) {
        comp_jump_true(c, e[1], false_lbl);
        c->rec --;
        return;
      }
      if (is_sym(c, e[0], "and") && !lookup(c, "and", 3)) {
        for (unsigned int i = 1; i < k; i ++) {
          comp_jump_false(c, e[i], false_lbl);
        }
        c->rec --;
        return;
      }
      if (is_sym(c, e[0], "or") && !lookup(c, "or", 3)) {
        if (k == 1) {
          emit1(c, LBM_BC_JMP, false_lbl);
        } else {
          size_t pass = c->nlabels++;
          for (unsigned int i = 1; i < k - 1; i ++) {
            comp_jump_true(c, e[i], pass);
          }
          comp_jump_false(c, e[k - 1], false_lbl);
          place_label(c, pass);
        }
        c->rec --;
        return;
      }
    }
  }
  comp(c, expr, false);
  emit1(c, LBM_BC_JMP_NIL, false_lbl);
  adjust(c, -1);
  c->rec --;
}

static void comp_jump_true(comp_t *c, lbmc_node expr, size_t true_lbl) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, expr);
  if (kind_of(c, expr) == LBMC_NODE_LIST) {
    lbmc_node *e;
    unsigned int k = list_elems(c, expr, &e);
    if (k > 0 && kind_of(c, e[0]) == LBMC_NODE_SYMBOL) {
      if (k == 2 && is_sym(c, e[0], "not") && !lookup(c, "not", 3)) {
        comp_jump_false(c, e[1], true_lbl);
        c->rec --;
        return;
      }
      if (is_sym(c, e[0], "or") && !lookup(c, "or", 3)) {
        for (unsigned int i = 1; i < k; i ++) {
          comp_jump_true(c, e[i], true_lbl);
        }
        c->rec --;
        return;
      }
      if (is_sym(c, e[0], "and") && !lookup(c, "and", 3)) {
        if (k == 1) {
          emit1(c, LBM_BC_JMP, true_lbl);
        } else {
          size_t fail_lbl = c->nlabels++;
          for (unsigned int i = 1; i < k - 1; i ++) {
            comp_jump_false(c, e[i], fail_lbl);
          }
          comp_jump_true(c, e[k - 1], true_lbl);
          place_label(c, fail_lbl);
        }
        c->rec --;
        return;
      }
    }
  }
  comp(c, expr, false);
  emit0(c, LBM_BC_NOT);
  emit1(c, LBM_BC_JMP_NIL, true_lbl);
  adjust(c, -1);
  c->rec --;
}

static void comp_if(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 3 && k != 4) fail(c, LBMC_SYNTAX, e[0]);
  lbmc_node cond = e[1];
  lbmc_node thn = e[2];
  bool has_els = (k == 4);
  lbmc_node els = has_els ? e[3] : NULL;
  bool swapped = false;
  lbmc_node inner;
  while (unwrap_not(c, cond, &inner)) {
    cond = inner;
    swapped = !swapped;
  }
  size_t jf = c->nlabels++;
  comp_jump_false(c, cond, jf);
  int d0 = c->depth;
  if (!swapped) {
    if (tail) {
      comp(c, thn, true);
      patch_jump(c, jf, here(c));
      c->depth = d0;
      if (has_els) comp(c, els, true);
      else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); finish(c, true); }
      return;
    }
    comp(c, thn, false);
    size_t jend = emit_jump(c, LBM_BC_JMP);
    patch_jump(c, jf, here(c));
    c->depth = d0;
    if (has_els) comp(c, els, false);
    else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); }
    patch_jump(c, jend, here(c));
  } else {
    if (tail) {
      if (has_els) comp(c, els, true);
      else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); finish(c, true); }
      patch_jump(c, jf, here(c));
      c->depth = d0;
      comp(c, thn, true);
      return;
    }
    if (has_els) comp(c, els, false);
    else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); }
    size_t jend = emit_jump(c, LBM_BC_JMP);
    patch_jump(c, jf, here(c));
    c->depth = d0;
    comp(c, thn, false);
    patch_jump(c, jend, here(c));
  }
}

static void comp_if_void(comp_t *c, lbmc_node *e, unsigned int k) {
  if (k != 3 && k != 4) fail(c, LBMC_SYNTAX, e[0]);
  lbmc_node cond = e[1];
  lbmc_node thn = e[2];
  bool has_els = (k == 4);
  lbmc_node els = has_els ? e[3] : NULL;
  bool swapped = false;
  lbmc_node inner;
  while (unwrap_not(c, cond, &inner)) {
    cond = inner;
    swapped = !swapped;
  }
  bool thn_empty = swapped ? (!has_els || is_pure_void_expr(c, els)) : is_pure_void_expr(c, thn);
  bool els_empty = swapped ? is_pure_void_expr(c, thn) : (!has_els || is_pure_void_expr(c, els));
  if (thn_empty && els_empty) {
    comp_void(c, cond);
    return;
  }
  if (els_empty) {
    size_t jf = c->nlabels++;
    comp_jump_false(c, cond, jf);
    if (!swapped) comp_void(c, thn);
    else if (has_els) comp_void(c, els);
    patch_jump(c, jf, here(c));
    return;
  }
  if (thn_empty) {
    size_t jf = c->nlabels++;
    comp_jump_true(c, cond, jf);
    if (!swapped) comp_void(c, els);
    else comp_void(c, thn);
    patch_jump(c, jf, here(c));
    return;
  }
  size_t jf = c->nlabels++;
  comp_jump_false(c, cond, jf);
  int d0 = c->depth;
  if (!swapped) comp_void(c, thn);
  else comp_void(c, els);
  size_t jend = emit_jump(c, LBM_BC_JMP);
  patch_jump(c, jf, here(c));
  c->depth = d0;
  if (!swapped) comp_void(c, els);
  else comp_void(c, thn);
  patch_jump(c, jend, here(c));
}

static void comp_cond(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  int d0 = c->depth;
  size_t *ends = NULL;
  unsigned int nends = 0, cap = 0;
  for (unsigned int i = 1; i < k; i ++) {
    lbmc_node *cl;
    if (list_elems(c, e[i], &cl) != 2) fail(c, LBMC_SYNTAX, e[i]);
    size_t jf = c->nlabels++;
    comp_jump_false(c, cl[0], jf);
    comp(c, cl[1], tail);
    if (!tail) {
      ends = (size_t*)grow(c, ends, sizeof(size_t), nends, &cap, nends + 1);
      ends[nends++] = emit_jump(c, LBM_BC_JMP);
    }
    patch_jump(c, jf, here(c));
    c->depth = d0;
  }
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  for (unsigned int i = 0; i < nends; i ++) patch_jump(c, ends[i], here(c));
  finish(c, tail);
}

static void jump_if_nil(comp_t *c, size_t label) {
  emit1(c, LBM_BC_JMP_NIL, label);
  adjust(c, -1);
}

static void copy_local(comp_t *c, unsigned int from, unsigned int to) {
  emit_slot_op(c, LBM_BC_GET_LOCAL, from);
  emit_slot_op(c, LBM_BC_SET_LOCAL, to);
}

static void comp_pattern(comp_t *c, lbmc_node p, size_t miss);

/* A list pattern for the list in local v: as long as p, with each element
   matching. The tail may also be a binder, as in (a ? rest), or a pattern
   after a dot, as in (a . _). */
static void comp_list_pattern(comp_t *c, lbmc_node *ps, unsigned int n, unsigned int v, size_t miss) {
  for (unsigned int i = 0; i < n; i ++) {
    // The front ends have no dotted pairs and give the dot as a symbol
    if (is_sym(c, ps[i], ".")) {
      if (i == 0 || i != n - 2) fail(c, LBMC_SYNTAX, ps[i]);
      emit_slot_op(c, LBM_BC_GET_LOCAL, v);
      comp_pattern(c, ps[i + 1], miss);
      return;
    }
    if (n - i >= 2 && is_sym(c, ps[i], "?")) {
      copy_local(c, v, bind_local(c, ps[i + 1]));
      return;
    }
    emit_slot_op(c, LBM_BC_GET_LOCAL, v);
    emit2(c, LBM_BC_CALL_FUND, const_sym(c, "list?", 5, ps[i]), 1);
    jump_if_nil(c, miss);
    emit_slot_op(c, LBM_BC_GET_LOCAL, v);
    jump_if_nil(c, miss);
    if (!is_sym(c, ps[i], "_")) {
      emit_slot_op(c, LBM_BC_GET_LOCAL, v);
      emit0(c, LBM_BC_CAR);
      comp_pattern(c, ps[i], miss);
    }
    emit_slot_op(c, LBM_BC_GET_LOCAL, v);
    emit0(c, LBM_BC_CDR);
    emit_slot_op(c, LBM_BC_SET_LOCAL, v);
  }
  emit_slot_op(c, LBM_BC_GET_LOCAL, v);
  emit0(c, LBM_BC_NOT);
  jump_if_nil(c, miss);
}

/* Tests the value on top of the stack against pattern p as the evaluator's
   match does, and pops it. Jumps to miss on a mismatch. Binders become
   locals. */
static void comp_pattern(comp_t *c, lbmc_node p, size_t miss) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, p);
  lbmc_node *ps = NULL;
  unsigned int n = kind_of(c, p) == LBMC_NODE_LIST ? list_elems(c, p, &ps) : 0;
  if (n >= 2 && is_sym(c, ps[0], "?")) {
    emit_slot_op(c, LBM_BC_SET_LOCAL, bind_local(c, ps[1]));
  } else if (n > 0) {
    unsigned int v = new_slot(c, p);
    emit_slot_op(c, LBM_BC_SET_LOCAL, v);
    comp_list_pattern(c, ps, n, v, miss);
  } else if (is_sym(c, p, "_")) {
    emit0(c, LBM_BC_POP);
    adjust(c, -1);
  } else {
    push_datum(c, p);
    emit0(c, LBM_BC_EQ);
    adjust(c, -1);
    jump_if_nil(c, miss);
  }
  c->rec --;
}

/* Match local v directly against pattern p without copying into an
   extra slot when p is a binder, wildcard, or 2-element dotted pair. */
static void comp_pattern_local(comp_t *c, lbmc_node p, unsigned int v, size_t miss) {
  lbmc_node *ps = NULL;
  unsigned int n = kind_of(c, p) == LBMC_NODE_LIST ? list_elems(c, p, &ps) : 0;
  if (n >= 2 && is_sym(c, ps[0], "?")) {
    copy_local(c, v, bind_local(c, ps[1]));
    return;
  }
  if (n == 3 && is_sym(c, ps[1], ".")) {
    lbmc_node *p0 = NULL, *p2 = NULL;
    unsigned int n0 = kind_of(c, ps[0]) == LBMC_NODE_LIST ? list_elems(c, ps[0], &p0) : 0;
    unsigned int n2 = kind_of(c, ps[2]) == LBMC_NODE_LIST ? list_elems(c, ps[2], &p2) : 0;
    if (n0 >= 2 && is_sym(c, p0[0], "?") && n2 >= 2 && is_sym(c, p2[0], "?")) {
      unsigned int hs = bind_local(c, p0[1]);
      unsigned int ts = bind_local(c, p2[1]);
      emit4(c, LBM_BC_UNCONS_JMP, (int32_t)v, (int32_t)hs, (int32_t)ts, (int32_t)miss);
      return;
    }
    emit_slot_op(c, LBM_BC_GET_LOCAL, v);
    emit2(c, LBM_BC_CALL_FUND, const_sym(c, "list?", 5, ps[0]), 1);
    jump_if_nil(c, miss);
    emit_slot_op(c, LBM_BC_GET_LOCAL, v);
    jump_if_nil(c, miss);
    if (!is_sym(c, ps[0], "_")) {
      emit_slot_op(c, LBM_BC_GET_LOCAL, v);
      emit0(c, LBM_BC_CAR);
      comp_pattern(c, ps[0], miss);
    }
    if (!is_sym(c, ps[2], "_")) {
      emit_slot_op(c, LBM_BC_GET_LOCAL, v);
      emit0(c, LBM_BC_CDR);
      comp_pattern(c, ps[2], miss);
    }
    return;
  }
  if (n == 0 && is_sym(c, p, "_")) return;
  emit_slot_op(c, LBM_BC_GET_LOCAL, v);
  comp_pattern(c, p, miss);
}

/* (match e (pattern [guard] body) ...), no_match when no clause matches */
static void comp_match(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k < 2) fail(c, LBMC_SYNTAX, e[0]);
  unsigned int v;
  bool reuse = false;
  if (kind_of(c, e[1]) == LBMC_NODE_SYMBOL) {
    size_t len;
    const char *name = sym_name(c, e[1], &len);
    binding_t *b = lookup(c, name, len);
    if (b && b->kind == BIND_LOCAL) {
      reuse = true;
      for (unsigned int i = 2; i < k; i ++) {
        lbmc_node *cl;
        unsigned int n = list_elems(c, e[i], &cl);
        if (n == 3 && has_unsafe_var_mutation(c, cl[1], name, len)) {
          reuse = false;
          break;
        }
      }
      if (reuse) v = b->slot;
    }
  }
  if (!reuse) {
    comp(c, e[1], false);
    v = new_slot(c, e[1]);
    emit_slot_op(c, LBM_BC_SET_LOCAL, v);
  }
  int d0 = c->depth;
  size_t end = c->nlabels++;
  for (unsigned int i = 2; i < k; i ++) {
    lbmc_node *cl;
    unsigned int n = list_elems(c, e[i], &cl);
    if (n != 2 && n != 3) fail(c, LBMC_SYNTAX, e[i]);
    unsigned int mark = c->nscope;
    size_t next = c->nlabels++;
    comp_pattern_local(c, cl[0], v, next);
    if (n == 3) {
      comp_jump_false(c, cl[1], next);
    }
    comp(c, cl[n - 1], tail);
    if (!tail) emit1(c, LBM_BC_JMP, end);
    place_label(c, next);
    c->nscope = mark;
    c->depth = d0;
  }
  emit_push_const(c, const_sym(c, "no_match", 8, e[0]));
  place_label(c, end);
  finish(c, tail);
}

/* The binders of pattern p, as comp_pattern finds them. */
static void pattern_vars(comp_t *c, lbmc_node p, lbmc_node **vs, unsigned int *nvs, unsigned int *cap) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, p);
  lbmc_node *ps = NULL;
  unsigned int n = kind_of(c, p) == LBMC_NODE_LIST ? list_elems(c, p, &ps) : 0;
  for (unsigned int i = 0; i < n; i ++) {
    if (n - i >= 2 && is_sym(c, ps[i], "?")) {
      *vs = (lbmc_node*)grow(c, *vs, sizeof(lbmc_node), *nvs, cap, *nvs + 1);
      (*vs)[(*nvs)++] = ps[i + 1];
      c->rec --;
      return;
    }
    pattern_vars(c, ps[i], vs, nvs, cap);
  }
  c->rec --;
}


/* (recv (pattern expr) ...) and (recv-to timeout (pattern expr) ...). Only
   the evaluator can block and take messages from the mailbox, so it gets
   the same form with each body replaced by (list clause-number binders..).
   The bodies run here, with the binders from that list. */
static void comp_recv(comp_t *c, lbmc_node *e, unsigned int k, bool tail, bool to) {
  unsigned int first = to ? 2 : 1;
  if (k <= first || k - first > 127) fail(c, LBMC_SYNTAX, e[0]);
  if (!c->const_lists) fail(c, LBMC_UNSUPPORTED_FORM, e[0]);
  for (unsigned int i = first; i < k; i ++) {
    lbmc_node *cl;
    if (list_elems(c, e[i], &cl) != 2) fail(c, LBMC_SYNTAX, e[i]);
  }
  // The rewritten clauses are one constant, so only a timeout is consed at run time
  const_t q;
  memset(&q, 0, sizeof(q));
  q.kind = CONST_RECV;
  q.elems = e;
  keep_elems(e);   /* delivered with the constants, after compiling */
  q.nelems = k;
  q.first = first;
  emit0(c, LBM_BC_PUSH_NIL);
  adjust(c, 1);
  if (to) {
    push_datum(c, e[0]);
    /* Quote the evaluated timeout so eval does not evaluate it a second time. */
    emit_push_const(c, const_sym(c, "quote", 5, e[0]));
    comp(c, e[1], false);
    emit0(c, LBM_BC_PUSH_NIL);
    adjust(c, 1);
    emit0(c, LBM_BC_CONS);
    emit0(c, LBM_BC_CONS);
    adjust(c, -2);
  }
  emit_push_const(c, add_const(c, &q, e[0]));
  if (to) {
    emit0(c, LBM_BC_CONS);
    emit0(c, LBM_BC_CONS);
    adjust(c, -2);
  }
  emit2(c, LBM_BC_CALL_APPFUN, const_sym(c, "eval", 4, e[0]), 2);
  adjust(c, -1);

  unsigned int r = new_slot(c, e[0]);
  emit_slot_op(c, LBM_BC_SET_LOCAL, r);
  int d0 = c->depth;
  size_t end = c->nlabels++;
  size_t timed_out = c->nlabels++;
  if (to) { // A timeout gives the symbol timeout rather than a list
    emit_slot_op(c, LBM_BC_GET_LOCAL, r);
    emit2(c, LBM_BC_CALL_FUND, const_sym(c, "list?", 5, e[0]), 1);
    jump_if_nil(c, timed_out);
  }
  for (unsigned int i = first; i < k; i ++) {
    lbmc_node *cl, *vs = NULL;
    unsigned int nvs = 0, cap = 0;
    list_elems(c, e[i], &cl);
    pattern_vars(c, cl[0], &vs, &nvs, &cap);
    unsigned int mark = c->nscope;
    size_t next = c->nlabels++;
    emit_slot_op(c, LBM_BC_GET_LOCAL, r);
    emit0(c, LBM_BC_CAR);
    emit1(c, LBM_BC_PUSH_I8, i - first);
    adjust(c, 1);
    emit0(c, LBM_BC_EQ);
    adjust(c, -1);
    jump_if_nil(c, next);
    emit_slot_op(c, LBM_BC_GET_LOCAL, r);
    emit0(c, LBM_BC_CDR);
    for (unsigned int j = 0; j < nvs; j ++) {
      emit0(c, LBM_BC_DUP);
      adjust(c, 1);
      emit0(c, LBM_BC_CAR);
      emit_slot_op(c, LBM_BC_SET_LOCAL, bind_local(c, vs[j]));
      emit0(c, LBM_BC_CDR);
    }
    emit0(c, LBM_BC_POP);
    adjust(c, -1);
    comp(c, cl[1], tail);
    if (!tail) emit1(c, LBM_BC_JMP, end);
    place_label(c, next);
    c->nscope = mark;
    c->depth = d0;
  }
  place_label(c, timed_out);
  emit_slot_op(c, LBM_BC_GET_LOCAL, r);
  place_label(c, end);
  finish(c, tail);
}

static void comp_and_or(comp_t *c, lbmc_node *e, unsigned int k, bool tail, bool is_and) {
  if (k == 1) {
    emit0(c, is_and ? LBM_BC_PUSH_T : LBM_BC_PUSH_NIL);
    adjust(c, 1);
    finish(c, tail);
    return;
  }
  size_t *ends = NULL;
  unsigned int nends = 0, cap = 0;
  for (unsigned int i = 1; i < k; i ++) {
    comp(c, e[i], false);
    if (i < k - 1) {
      ends = (size_t*)grow(c, ends, sizeof(size_t), nends, &cap, nends + 1);
      ends[nends++] = emit_jump(c, is_and ? LBM_BC_JMP_NIL_KEEP : LBM_BC_JMP_NNIL_KEEP);
      adjust(c, -1); /* fall-through pops the tested value */
    }
  }
  for (unsigned int i = 0; i < nends; i ++) patch_jump(c, ends[i], here(c));
  finish(c, tail);
}

/* A var or let binding can take a list apart, as in (var (w h) e). The
   evaluator skips nil and _ in the pattern. */
static bool skip_in_pattern(comp_t *c, lbmc_node n) {
  return is_sym(c, n, "nil") || is_sym(c, n, "_");
}

static void bind_pattern(comp_t *c, lbmc_node pat) {
  if (kind_of(c, pat) == LBMC_NODE_SYMBOL) {
    if (is_sym(c, pat, ".")) fail(c, LBMC_SYNTAX, pat);
    if (!skip_in_pattern(c, pat)) bind_local(c, pat);
    return;
  }
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, pat);
  lbmc_node *ps;
  unsigned int n = list_elems(c, pat, &ps);
  for (unsigned int i = 0; i < n; i ++) {
    if (is_sym(c, ps[i], ".")) {
      if (i == 0 || i != n - 2) fail(c, LBMC_SYNTAX, ps[i]);
      bind_pattern(c, ps[i + 1]);
      break;
    }
    bind_pattern(c, ps[i]);
  }
  c->rec --;
}

/* Pops the value into the locals of bind_pattern. */
static void fill_pattern(comp_t *c, lbmc_node pat) {
  if (kind_of(c, pat) == LBMC_NODE_SYMBOL) {
    if (skip_in_pattern(c, pat)) {
      emit0(c, LBM_BC_POP);
      adjust(c, -1);
    } else {
      size_t len;
      const char *name = sym_name(c, pat, &len);
      emit_slot_op(c, LBM_BC_SET_LOCAL, lookup(c, name, len)->slot);
    }
    return;
  }
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, pat);
  lbmc_node *ps;
  unsigned int n = list_elems(c, pat, &ps);
  for (unsigned int i = 0; i < n; i ++) {
    if (is_sym(c, ps[i], ".")) {
      if (i == 0 || i != n - 2) fail(c, LBMC_SYNTAX, ps[i]);
      fill_pattern(c, ps[i + 1]);
      c->rec --;
      return;
    }
    /* Interpreter requires a cons cell at each pattern element; car/cdr
       raise type_error on non-lists, so reject nil explicitly. */
    size_t ok = emit_jump(c, LBM_BC_JMP_NNIL_KEEP);
    adjust(c, -1);
    emit1(c, LBM_BC_PUSH_I8, 0);
    adjust(c, 1);
    emit0(c, LBM_BC_CAR);
    patch_jump(c, ok, here(c));
    emit0(c, LBM_BC_DUP);
    adjust(c, 1);
    emit0(c, LBM_BC_CAR);
    fill_pattern(c, ps[i]);
    emit0(c, LBM_BC_CDR);
  }
  emit0(c, LBM_BC_POP);
  adjust(c, -1);
  c->rec --;
}

/* --- Private unaliased f32 accumulator analysis ------------------------- */

static bool is_f32_node(comp_t *c, lbmc_node n, lbmc_number_t *out) {
  return kind_of(c, n) == LBMC_NODE_NUMBER &&
         c->ast->number(c->fe, n, out) &&
         out->type == LBMC_NUM_F32;
}

static bool match_mul_sym_f32(comp_t *c, lbmc_node n, const char *x, size_t xlen,
                              lbmc_node *k_out) {
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, n, &it)) return false;
  lbmc_node *e;
  if (list_elems(c, n, &e) != 3 || !is_sym(c, e[0], "*") || lookup(c, "*", 1)) return false;
  lbmc_number_t num;
  if (sym_named(c, e[1], x, xlen) && is_f32_node(c, e[2], &num)) { *k_out = e[2]; return true; }
  if (sym_named(c, e[2], x, xlen) && is_f32_node(c, e[1], &num)) { *k_out = e[1]; return true; }
  return false;
}

static bool match_fma_lc(comp_t *c, lbmc_node n, const char *x, size_t xlen,
                         lbmc_node *k1_out, lbmc_node *k2_out) {
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, n, &it)) return false;
  lbmc_node *e;
  if (list_elems(c, n, &e) != 3 || !is_sym(c, e[0], "+") || lookup(c, "+", 1)) return false;
  lbmc_number_t num;
  if (match_mul_sym_f32(c, e[1], x, xlen, k1_out) && is_f32_node(c, e[2], &num)) {
    *k2_out = e[2];
    return true;
  }
  if (match_mul_sym_f32(c, e[2], x, xlen, k1_out) && is_f32_node(c, e[1], &num)) {
    *k2_out = e[1];
    return true;
  }
  return false;
}

static bool match_madd_local(comp_t *c, lbmc_node n, const char *x, size_t xlen,
                             lbmc_node *a_out, lbmc_node *b_out) {
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, n, &it)) return false;
  lbmc_node *e;
  if (list_elems(c, n, &e) != 3 || !is_sym(c, e[0], "+") || lookup(c, "+", 1)) return false;
  lbmc_node prod = NULL;
  if (sym_named(c, e[1], x, xlen)) prod = e[2];
  else if (sym_named(c, e[2], x, xlen)) prod = e[1];
  else return false;
  if (kind_of(c, prod) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, prod, &it)) return false;
  lbmc_node *pe;
  if (list_elems(c, prod, &pe) != 3 || !is_sym(c, pe[0], "*") || lookup(c, "*", 1)) return false;
  *a_out = pe[1];
  *b_out = pe[2];
  return true;
}

static bool priv_f32_mentions_or_env(comp_t *c, lbmc_node n, const char *x, size_t xlen,
                                     int depth) {
  if (c->rec + (unsigned int)depth >= c->env->max_depth) return true;
  if (kind_of(c, n) == LBMC_NODE_SYMBOL) return sym_named(c, n, x, xlen);
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, n, &it)) return false;
  lbmc_node el;
  bool first = true;
  while (c->ast->list_next(c->fe, &it, &el)) {
    if (first) {
      first = false;
      if (is_sym(c, el, "quote") && !lookup(c, "quote", 5)) return false;
      if (is_sym(c, el, "set") || is_sym(c, el, "setvar") ||
          is_sym(c, el, "eval") || is_sym(c, el, "eval-program")) {
        return true;
      }
    }
    if (priv_f32_mentions_or_env(c, el, x, xlen, depth + 1)) return true;
  }
  return false;
}

static bool priv_f32_pat_conflicts(comp_t *c, lbmc_node pat, const char *x, size_t xlen, int depth) {
  if (c->rec + (unsigned int)depth >= c->env->max_depth) return true;
  if (kind_of(c, pat) == LBMC_NODE_SYMBOL) {
    return sym_named(c, pat, x, xlen) ||
           is_sym(c, pat, "looprange") || is_sym(c, pat, "loopfor") ||
           is_sym(c, pat, "loopwhile") || is_sym(c, pat, "loopforeach");
  }
  lbmc_iter_t it;
  if (kind_of(c, pat) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, pat, &it)) return true;
  lbmc_node el;
  while (c->ast->list_next(c->fe, &it, &el)) {
    if (priv_f32_pat_conflicts(c, el, x, xlen, depth + 1)) return true;
  }
  return false;
}

static bool is_val_only_binop(comp_t *c, lbmc_node sym) {
  if (kind_of(c, sym) != LBMC_NODE_SYMBOL) return false;
  size_t len;
  const char *name = sym_name(c, sym, &len);
  if (lookup(c, name, len)) return false;
  return name_eq(name, len, "+") || name_eq(name, len, "-") ||
         name_eq(name, len, "*") || name_eq(name, len, "/") ||
         name_eq(name, len, "<") || name_eq(name, len, ">") ||
         name_eq(name, len, "<=") || name_eq(name, len, ">=") ||
         name_eq(name, len, "=");
}

/* True if expression n neither returns raw x, nor passes raw x to anything
   that can retain a pointer to x, nor mutates/shadows x, nor uses dynamic env. */
static bool priv_f32_expr_ok(comp_t *c, lbmc_node n, const char *x, size_t xlen, int depth) {
  if (c->rec + (unsigned int)depth >= c->env->max_depth) return false;
  if (kind_of(c, n) == LBMC_NODE_SYMBOL) return !sym_named(c, n, x, xlen);
  if (kind_of(c, n) != LBMC_NODE_LIST) return true;
  lbmc_iter_t it;
  if (!c->ast->list_begin(c->fe, n, &it)) return false;
  lbmc_node *e;
  unsigned int k = list_elems(c, n, &e);
  if (k == 0) return true;
  if (kind_of(c, e[0]) == LBMC_NODE_SYMBOL) {
    size_t len;
    const char *name = sym_name(c, e[0], &len);
    if (name_eq(name, len, "quote") && !lookup(c, "quote", 5)) return true;
    if (name_eq(name, len, "set") || name_eq(name, len, "setvar") ||
        name_eq(name, len, "eval") || name_eq(name, len, "eval-program")) {
      return false;
    }
    if (name_eq(name, len, "setq") && !lookup(c, "setq", 4)) {
      if (k != 3 || sym_named(c, e[1], x, xlen)) return false;
      return priv_f32_expr_ok(c, e[2], x, xlen, depth + 1);
    }
    if (name_eq(name, len, "lambda") || name_eq(name, len, "fn") ||
        name_eq(name, len, "loopwhile-thd") || name_eq(name, len, "recv") ||
        name_eq(name, len, "recv-to") || name_eq(name, len, "match") ||
        name_eq(name, len, "trap") || name_eq(name, len, "let") ||
        name_eq(name, len, "loop") || name_eq(name, len, "progn") ||
        name_eq(name, len, "var") || name_eq(name, len, "loopfor") ||
        name_eq(name, len, "looprange") || name_eq(name, len, "loopforeach") ||
        name_eq(name, len, "loopwhile")) {
      return !priv_f32_mentions_or_env(c, n, x, xlen, depth + 1);
    }
    if (k == 3 && is_val_only_binop(c, e[0])) {
      bool ok1 = sym_named(c, e[1], x, xlen) || priv_f32_expr_ok(c, e[1], x, xlen, depth + 1);
      bool ok2 = sym_named(c, e[2], x, xlen) || priv_f32_expr_ok(c, e[2], x, xlen, depth + 1);
      return ok1 && ok2;
    }
    if ((name_eq(name, len, "if") && !lookup(c, "if", 2)) ||
        (name_eq(name, len, "and") && !lookup(c, "and", 3)) ||
        (name_eq(name, len, "or") && !lookup(c, "or", 2)) ||
        (name_eq(name, len, "not") && !lookup(c, "not", 3))) {
      for (unsigned int i = 1; i < k; i ++) {
        if (!priv_f32_expr_ok(c, e[i], x, xlen, depth + 1)) return false;
      }
      return true;
    }
  }
  for (unsigned int i = 0; i < k; i ++) {
    if (!priv_f32_expr_ok(c, e[i], x, xlen, depth + 1)) return false;
  }
  return true;
}

/* True if void-context statement n never escapes raw x, never shadows x, and
   only mutates x via FMA_LC_LOCAL / MADD_LOCAL updates. */
static bool priv_f32_stmt_ok(comp_t *c, lbmc_node n, const char *x, size_t xlen,
                             bool *has_upd, int depth) {
  if (c->rec + (unsigned int)depth >= c->env->max_depth) return false;
  if (kind_of(c, n) != LBMC_NODE_LIST) return true;
  lbmc_iter_t it;
  if (!c->ast->list_begin(c->fe, n, &it)) return false;
  lbmc_node *e;
  unsigned int k = list_elems(c, n, &e);
  if (k == 0) return true;
  if (kind_of(c, e[0]) == LBMC_NODE_SYMBOL) {
    size_t len;
    const char *name = sym_name(c, e[0], &len);
    if (name_eq(name, len, "quote") && !lookup(c, "quote", 5)) return true;
    if (name_eq(name, len, "set") || name_eq(name, len, "setvar") ||
        name_eq(name, len, "eval") || name_eq(name, len, "eval-program")) {
      return false;
    }
    if (name_eq(name, len, "setq") && !lookup(c, "setq", 4)) {
      if (k != 3) return false;
      if (sym_named(c, e[1], x, xlen)) {
        lbmc_node a, b;
        if (match_fma_lc(c, e[2], x, xlen, &a, &b)) {
          *has_upd = true;
          return true;
        }
        if (match_madd_local(c, e[2], x, xlen, &a, &b) &&
            priv_f32_expr_ok(c, a, x, xlen, depth + 1) &&
            priv_f32_expr_ok(c, b, x, xlen, depth + 1)) {
          *has_upd = true;
          return true;
        }
        return false;
      }
      return priv_f32_expr_ok(c, e[2], x, xlen, depth + 1);
    }
    if (name_eq(name, len, "progn") && !lookup(c, "progn", 5)) {
      for (unsigned int i = 1; i < k; i ++) {
        lbmc_iter_t vit;
        lbmc_node vh;
        if (kind_of(c, e[i]) == LBMC_NODE_LIST && c->ast->list_begin(c->fe, e[i], &vit) &&
            c->ast->list_next(c->fe, &vit, &vh) && is_sym(c, vh, "var") &&
            !lookup(c, "var", 3)) {
          lbmc_node *ve;
          if (i == k - 1 || list_elems(c, e[i], &ve) != 3) return false;
          if (priv_f32_pat_conflicts(c, ve[1], x, xlen, depth + 1)) return false;
          if (!priv_f32_expr_ok(c, ve[2], x, xlen, depth + 1)) return false;
          continue;
        }
        if (!priv_f32_stmt_ok(c, e[i], x, xlen, has_upd, depth + 1)) return false;
      }
      return true;
    }
    if (name_eq(name, len, "if") && !lookup(c, "if", 2) && (k == 3 || k == 4)) {
      if (!priv_f32_expr_ok(c, e[1], x, xlen, depth + 1)) return false;
      if (!priv_f32_stmt_ok(c, e[2], x, xlen, has_upd, depth + 1)) return false;
      return k == 3 || priv_f32_stmt_ok(c, e[3], x, xlen, has_upd, depth + 1);
    }
    if (name_eq(name, len, "let") && !lookup(c, "let", 3) && k == 3) {
      lbmc_iter_t bit;
      if (kind_of(c, e[1]) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, e[1], &bit)) return false;
      lbmc_node *bs;
      unsigned int nb = list_elems(c, e[1], &bs);
      for (unsigned int i = 0; i < nb; i ++) {
        lbmc_iter_t bi;
        if (kind_of(c, bs[i]) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, bs[i], &bi)) return false;
        lbmc_node *pair;
        if (list_elems(c, bs[i], &pair) != 2) return false;
        if (priv_f32_pat_conflicts(c, pair[0], x, xlen, depth + 1)) return false;
        if (!priv_f32_expr_ok(c, pair[1], x, xlen, depth + 1)) return false;
      }
      return priv_f32_stmt_ok(c, e[2], x, xlen, has_upd, depth + 1);
    }
    if (name_eq(name, len, "looprange") && !lookup(c, "looprange", 9) && k == 5) {
      return !priv_f32_pat_conflicts(c, e[1], x, xlen, depth + 1) &&
             priv_f32_expr_ok(c, e[2], x, xlen, depth + 1) &&
             priv_f32_expr_ok(c, e[3], x, xlen, depth + 1) &&
             priv_f32_stmt_ok(c, e[4], x, xlen, has_upd, depth + 1);
    }
    if (name_eq(name, len, "loopfor") && !lookup(c, "loopfor", 7) && k == 6) {
      return !priv_f32_pat_conflicts(c, e[1], x, xlen, depth + 1) &&
             priv_f32_expr_ok(c, e[2], x, xlen, depth + 1) &&
             priv_f32_expr_ok(c, e[3], x, xlen, depth + 1) &&
             priv_f32_expr_ok(c, e[4], x, xlen, depth + 1) &&
             priv_f32_stmt_ok(c, e[5], x, xlen, has_upd, depth + 1);
    }
    if (name_eq(name, len, "loopwhile") && !lookup(c, "loopwhile", 9) && k == 3) {
      return priv_f32_expr_ok(c, e[1], x, xlen, depth + 1) &&
             priv_f32_stmt_ok(c, e[2], x, xlen, has_upd, depth + 1);
    }
    if (name_eq(name, len, "loopforeach") && !lookup(c, "loopforeach", 11) && k == 4) {
      return !priv_f32_pat_conflicts(c, e[1], x, xlen, depth + 1) &&
             priv_f32_expr_ok(c, e[2], x, xlen, depth + 1) &&
             priv_f32_stmt_ok(c, e[3], x, xlen, has_upd, depth + 1);
    }
  }
  return priv_f32_expr_ok(c, n, x, xlen, depth + 1);
}

/* True if local x (initialized to an f32 literal) is provably unaliased
   throughout all in-place updates in rem[0..nrem-1] and has at least one. */
static bool priv_f32_body_ok(comp_t *c, lbmc_node *rem, unsigned int nrem,
                             const char *x, size_t xlen, bool void_body) {
  if (nrem == 0) return false;
  bool has_upd = false;
  for (unsigned int i = 0; i + 1 < nrem; i ++) {
    lbmc_iter_t vit;
    lbmc_node vh;
    if (kind_of(c, rem[i]) == LBMC_NODE_LIST && c->ast->list_begin(c->fe, rem[i], &vit) &&
        c->ast->list_next(c->fe, &vit, &vh) && is_sym(c, vh, "var") &&
        !lookup(c, "var", 3)) {
      lbmc_node *ve;
      if (list_elems(c, rem[i], &ve) != 3) return false;
      if (priv_f32_pat_conflicts(c, ve[1], x, xlen, 0)) return false;
      if (!priv_f32_expr_ok(c, ve[2], x, xlen, 0)) return false;
      continue;
    }
    if (!priv_f32_stmt_ok(c, rem[i], x, xlen, &has_upd, 0)) return false;
  }
  lbmc_node last = rem[nrem - 1];
  if (has_upd && !has_unsafe_var_mutation(c, last, x, xlen)) {
    /* All mutations of x finished before last; last may freely read or return x. */
    return true;
  }
  if (void_body && priv_f32_stmt_ok(c, last, x, xlen, &has_upd, 0) && has_upd) {
    return true;
  }
  return false;
}

/* (var x <f32 literal>) followed by rem: if x is a provably private
   accumulator, bind it to a fresh box (FBOX_LOCAL) that FMA_LC_LOCAL and
   MADD_LOCAL then update in place. */
static bool try_bind_priv_f32(comp_t *c, lbmc_node *ve, lbmc_node *rem, unsigned int nrem,
                              bool void_body) {
  if (kind_of(c, ve[1]) != LBMC_NODE_SYMBOL || skip_in_pattern(c, ve[1])) return false;
  lbmc_number_t fnum;
  size_t vlen;
  const char *vname = sym_name(c, ve[1], &vlen);
  if (builtin(vname, vlen) || !is_f32_node(c, ve[2], &fnum) ||
      !priv_f32_body_ok(c, rem, nrem, vname, vlen, void_body)) {
    return false;
  }
  unsigned int ci = const_num(c, &fnum, ve[2]);
  unsigned int slot = bind_local(c, ve[1]);
  c->scope[c->nscope - 1].priv_f32 = true;
  c->scope[c->nscope - 1].is_num = true;
  emit2(c, LBM_BC_FBOX_LOCAL, (int32_t)slot, (int32_t)ci);
  return true;
}

/* (var x <number>) just bound: x stays a number if nothing in rem sets it. */
static void mark_num_var(comp_t *c, lbmc_node *ve, lbmc_node *rem, unsigned int nrem) {
  if (kind_of(c, ve[1]) != LBMC_NODE_SYMBOL || skip_in_pattern(c, ve[1]) ||
      kind_of(c, ve[2]) != LBMC_NODE_NUMBER) {
    return;
  }
  size_t vlen;
  const char *vname = sym_name(c, ve[1], &vlen);
  for (unsigned int j = 0; j < nrem; j ++) {
    if (has_unsafe_var_mutation(c, rem[j], vname, vlen)) return;
  }
  c->scope[c->nscope - 1].is_num = true;
}

/* Before the last expression of a body, give each private f32 local of
   that body that the expression may let escape a fresh box. A continuation
   captured before an in-place update holds the box in its copy of the
   locals, and re-entering it would update the box again after it escaped. */
static void priv_f32_unshare(comp_t *c, unsigned int mark, lbmc_node last) {
  for (unsigned int i = mark; i < c->nscope; i ++) {
    binding_t *b = &c->scope[i];
    if (b->kind == BIND_LOCAL && b->priv_f32 &&
        !has_unsafe_var_mutation(c, last, b->name, b->len) &&
        !priv_f32_expr_ok(c, last, b->name, b->len, 0)) {
      emit1(c, LBM_BC_FCOPY_LOCAL, b->slot);
    }
  }
}

/* Sequence of expressions, with (var x e) adding bindings for the rest
   of the sequence. */
static void comp_body(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  unsigned int mark = c->nscope;
  if (k == 0) {
    emit0(c, LBM_BC_PUSH_NIL);
    adjust(c, 1);
    finish(c, tail);
    return;
  }
  for (unsigned int i = 0; i < k; i ++) {
    bool last = (i == k - 1);
    lbmc_node *ve;
    if (kind_of(c, e[i]) == LBMC_NODE_LIST) {
      lbmc_iter_t it;
      lbmc_node head;
      if (c->ast->list_begin(c->fe, e[i], &it) &&
          c->ast->list_next(c->fe, &it, &head) && is_sym(c, head, "var") &&
          !lookup(c, "var", 3)) {
        if (last || list_elems(c, e[i], &ve) != 3) fail(c, LBMC_SYNTAX, e[i]);
        if (try_bind_priv_f32(c, ve, e + i + 1, k - i - 1, false)) continue;
        /* The evaluator binds a placeholder that lookups skip, so the value
           sees the outer binding. A lambda in the value that refers to the
           name is left to the interpreter (see push_pending). */
        unsigned int pmark = c->npending;
        push_pending(c, ve[1]);
        comp(c, ve[2], false);
        c->npending = pmark;
        bind_pattern(c, ve[1]);
        fill_pattern(c, ve[1]); /* value of var is discarded */
        mark_num_var(c, ve, e + i + 1, k - i - 1);
        continue;
      }
    }
    if (last) {
      priv_f32_unshare(c, mark, e[i]);
      comp(c, e[i], tail);
    } else {
      comp_void(c, e[i]);
    }
  }
  c->nscope = mark;
}

static void comp_body_void(comp_t *c, lbmc_node *e, unsigned int k) {
  unsigned int mark = c->nscope;
  for (unsigned int i = 0; i < k; i ++) {
    bool last = (i == k - 1);
    lbmc_node *ve;
    if (kind_of(c, e[i]) == LBMC_NODE_LIST) {
      lbmc_iter_t it;
      lbmc_node head;
      if (c->ast->list_begin(c->fe, e[i], &it) &&
          c->ast->list_next(c->fe, &it, &head) && is_sym(c, head, "var") &&
          !lookup(c, "var", 3)) {
        if (last || list_elems(c, e[i], &ve) != 3) fail(c, LBMC_SYNTAX, e[i]);
        if (try_bind_priv_f32(c, ve, e + i + 1, k - i - 1, true)) continue;
        unsigned int pmark = c->npending;
        push_pending(c, ve[1]);
        comp(c, ve[2], false);
        c->npending = pmark;
        bind_pattern(c, ve[1]);
        fill_pattern(c, ve[1]);
        mark_num_var(c, ve, e + i + 1, k - i - 1);
        continue;
      }
    }
    if (last) priv_f32_unshare(c, mark, e[i]);
    comp_void(c, e[i]);
  }
  c->nscope = mark;
}

/* Like var, a value sees the earlier bindings and the outer value of the
   rest, as the evaluator binds placeholders that lookups skip. A lambda in
   a value that refers to this or a later name is left to the interpreter. */
static void bind_let_list(comp_t *c, lbmc_node bindings) {
  lbmc_node *bs;
  unsigned int nb = list_elems(c, bindings, &bs);
  unsigned int pmark = c->npending;
  for (unsigned int i = 0; i < nb; i ++) {
    lbmc_node *b;
    if (list_elems(c, bs[i], &b) != 2) fail(c, LBMC_SYNTAX, bs[i]);
    /* This binding and the later ones are pending during the value. */
    for (unsigned int j = i; j < nb; j ++) {
      lbmc_node *bj;
      if (list_elems(c, bs[j], &bj) != 2) fail(c, LBMC_SYNTAX, bs[j]);
      push_pending(c, bj[0]);
    }
    comp(c, b[1], false);
    c->npending = pmark;
    bind_pattern(c, b[0]);
    fill_pattern(c, b[0]);
  }
}

static void comp_let(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 3) fail(c, LBMC_SYNTAX, e[0]);
  unsigned int mark = c->nscope;
  bind_let_list(c, e[1]);
  comp(c, e[2], tail);
  c->nscope = mark;
}

static void comp_assign(comp_t *c, lbmc_node op, lbmc_node var, lbmc_node val, bool tail) {
  if (kind_of(c, var) != LBMC_NODE_SYMBOL) fail(c, LBMC_SYNTAX, op);
  size_t len;
  const char *name = sym_name(c, var, &len);
  if (is_pending(c, name, len)) fail(c, LBMC_UNSUPPORTED_FORM, var);
  binding_t *b = lookup(c, name, len);
  if (b && b->kind != BIND_LOCAL) fail(c, LBMC_HYGIENE, var);
  if (!b && builtin(name, len)) fail(c, LBMC_SYNTAX, var);
  /* comp() can grow c->scope, which moves b */
  bool local = b != NULL;
  unsigned int slot = local ? b->slot : 0;
  comp(c, val, false);
  if (local) {
    emit0(c, LBM_BC_DUP);
    adjust(c, 1);
    emit_slot_op(c, LBM_BC_SET_LOCAL, slot);
  } else {
    emit1(c, LBM_BC_SETQ_GLOBAL, const_sym(c, name, len, var));
  }
  finish(c, tail);
}

static void comp_setq(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 3) fail(c, LBMC_SYNTAX, e[0]);
  comp_assign(c, e[0], e[1], e[2], tail);
}

/* (set 'x v) and its alias (setvar 'x v) are (setq x v). Without this
   it goes to the evaluator, which looks x up in an environment that has
   no compiled locals. */
static bool try_set_quoted(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 3 || kind_of(c, e[1]) != LBMC_NODE_LIST) return false;
  lbmc_node *q;
  if (list_elems(c, e[1], &q) != 2 || kind_of(c, q[0]) != LBMC_NODE_SYMBOL) return false;
  size_t len;
  const char *name = sym_name(c, q[0], &len);
  if (!name_eq(name, len, "quote") || kind_of(c, q[1]) != LBMC_NODE_SYMBOL) return false;
  comp_assign(c, e[0], q[1], e[2], tail);
  return true;
}

static bool quotes_name(comp_t *c, lbmc_node n, const char *name, size_t len, bool quoted) {
  if (quoted && sym_named(c, n, name, len)) return true;
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, n);
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST) {
    c->rec --;
    return false;
  }
  if (!c->ast->list_begin(c->fe, n, &it)) {
    c->rec --;
    return quoted;
  }
  lbmc_node x;
  bool first = true;
  while (c->ast->list_next(c->fe, &it, &x)) {
    if (first && is_sym(c, x, "quote")) quoted = true;
    first = false;
    if (quotes_name(c, x, name, len, quoted)) { c->rec --; return true; }
  }
  c->rec --;
  return false;
}

/* (set sym-expr v) sets a global in compiled code, where the evaluator's set
   cannot see the locals. It would set a local of the same name in the
   interpreter, so that is ruled out for the symbols the function quotes. */
static bool try_set_computed(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 3) return false;
  for (unsigned int i = 0; i < c->nscope; i ++) {
    binding_t *b = &c->scope[i];
    if (b->kind == BIND_LOCAL && quotes_name(c, c->fun_body, b->name, b->len, false)) return false;
  }
  comp_named_call(c, LBM_BC_CALL_APPFUN, e[0], e, k, tail);
  return true;
}

static void comp_define(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 3 || kind_of(c, e[1]) != LBMC_NODE_SYMBOL) fail(c, LBMC_SYNTAX, e[0]);
  size_t len;
  const char *name = sym_name(c, e[1], &len);
  if (builtin(name, len)) fail(c, LBMC_SYNTAX, e[1]);
  comp(c, e[2], false);
  emit1(c, LBM_BC_DEFINE_GLOBAL, const_sym(c, name, len, e[1]));
  finish(c, tail);
}

/* (loop ((x e) ...) cond body), evaluates to nil. */
static void comp_loop_form(comp_t *c, lbmc_node *e, unsigned int k, bool tail, bool void_ctx) {
  if (k != 4) fail(c, LBMC_SYNTAX, e[0]);
  unsigned int mark = c->nscope;
  bind_let_list(c, e[1]);
  size_t top = here(c);
  size_t jf = c->nlabels++;
  comp_jump_false(c, e[2], jf);
  comp_void(c, e[3]);
  emit_jump_back(c, LBM_BC_JMP, top);
  patch_jump(c, jf, here(c));
  if (!void_ctx) {
    emit0(c, LBM_BC_PUSH_NIL);
    adjust(c, 1);
    finish(c, tail);
  }
  c->nscope = mark;
}

/* --- core loop macros -------------------------------------------------- */

/* Common prologue: push the loop result (nil unless void_loop), make break
   available and poison the names the macro expansion binds. */
static loop_t *loop_begin(comp_t *c, bool foreach, bool void_loop) {
  if (!void_loop) {
    emit0(c, LBM_BC_PUSH_NIL);
    adjust(c, 1);
  }
  loop_t *l = (loop_t*)c_alloc(c, sizeof(loop_t));
  memset(l, 0, sizeof(*l));
  l->base_depth = (unsigned int)c->depth;
  l->void_loop = void_loop;
  push_binding(c, "a01", 3, BIND_POISON);
  push_binding(c, "a02", 3, BIND_POISON);
  if (foreach) push_binding(c, "a04", 3, BIND_POISON);
  push_binding(c, "break", 5, BIND_BREAK)->loop = l;
  return l;
}

static void loop_end(comp_t *c, loop_t *l, size_t jexit, unsigned int mark, bool tail) {
  patch_jump(c, jexit, here(c));
  for (unsigned int i = 0; i < l->npatches; i ++) patch_jump(c, l->patches[i], here(c));
  c->depth = (int)l->base_depth;
  c->nscope = mark;
  if (!l->void_loop) finish(c, tail);
}

/* L: cond; JMP_NIL end; [POP]; ... body ...; JMP L */
static size_t loop_test(comp_t *c, const loop_t *l) {
  size_t jf = emit_jump(c, LBM_BC_JMP_NIL);
  adjust(c, -1);
  if (!l->void_loop) {
    emit0(c, LBM_BC_POP); /* previous result */
    adjust(c, -1);
  }
  return jf;
}

static bool is_pure_loop_step(comp_t *c, lbmc_node upd, const char *it_name, size_t it_len,
                              int *out_delta, bool *out_sub) {
  if (kind_of(c, upd) != LBMC_NODE_LIST) return false;
  lbmc_node *ue;
  if (list_elems(c, upd, &ue) != 3) return false;
  if (is_sym(c, ue[0], "+") && !lookup(c, "+", 1)) {
    if (sym_named(c, ue[1], it_name, it_len) && is_i8_node(c, ue[2], out_delta)) {
      *out_sub = false;
      return true;
    }
    if (sym_named(c, ue[2], it_name, it_len) && is_i8_node(c, ue[1], out_delta)) {
      *out_sub = false;
      return true;
    }
  } else if (is_sym(c, ue[0], "-") && !lookup(c, "-", 1)) {
    if (sym_named(c, ue[1], it_name, it_len) && is_i8_node(c, ue[2], out_delta)) {
      *out_sub = true;
      return true;
    }
  }
  return false;
}

static bool loop_var_guaranteed_num(comp_t *c, lbmc_node start, lbmc_node cond,
                                    const char *it_name, size_t it_len) {
  if (kind_of(c, start) == LBMC_NODE_NUMBER) return true;
  if (kind_of(c, cond) != LBMC_NODE_LIST) return false;
  lbmc_node *ce;
  if (list_elems(c, cond, &ce) != 3 || kind_of(c, ce[0]) != LBMC_NODE_SYMBOL) return false;
  size_t clen;
  const char *cname = sym_name(c, ce[0], &clen);
  if (lookup(c, cname, clen)) return false;
  if (name_eq(cname, clen, "<") || name_eq(cname, clen, ">") ||
      name_eq(cname, clen, "<=") || name_eq(cname, clen, ">=") ||
      name_eq(cname, clen, "=")) {
    return sym_named(c, ce[1], it_name, it_len) || sym_named(c, ce[2], it_name, it_len);
  }
  return false;
}

static void comp_loopwhile(comp_t *c, lbmc_node *e, unsigned int k, bool tail, bool void_ctx) {
  if (k != 3) fail(c, LBMC_SYNTAX, e[0]);
  unsigned int mark = c->nscope;
  loop_t *l = loop_begin(c, false, void_ctx);
  size_t top = here(c);
  size_t jf = c->nlabels++;
  comp_jump_false(c, e[1], jf);
  if (!l->void_loop) {
    emit0(c, LBM_BC_POP);
    adjust(c, -1);
  }
  if (void_ctx) comp_void(c, e[2]);
  else          comp(c, e[2], false);
  emit_jump_back(c, LBM_BC_JMP, top);
  loop_end(c, l, jf, mark, tail);
}

static bool match_var_loop_step(comp_t *c, lbmc_node upd, const char *it_name, size_t it_len,
                                const char **step_name, size_t *step_len,
                                unsigned int *step_slot, bool *step_is_num) {
  if (kind_of(c, upd) != LBMC_NODE_LIST) return false;
  lbmc_node *ue;
  if (list_elems(c, upd, &ue) != 3 || !is_sym(c, ue[0], "+") || lookup(c, "+", 1)) return false;
  lbmc_node other = NULL;
  if (sym_named(c, ue[1], it_name, it_len)) other = ue[2];
  else if (sym_named(c, ue[2], it_name, it_len)) other = ue[1];
  else return false;
  if (kind_of(c, other) != LBMC_NODE_SYMBOL) return false;
  size_t slen;
  const char *sname = sym_name(c, other, &slen);
  binding_t *sb = lookup(c, sname, slen);
  if (!sb || sb->kind != BIND_LOCAL) return false;
  *step_name = sname;
  *step_len = slen;
  *step_slot = sb->slot;
  *step_is_num = sb->is_num;
  return true;
}

static bool match_counted_rhs(comp_t *c, lbmc_node rhs, bool is_le,
                              uint8_t *jn_op, uint8_t *step_op, int32_t *rhs_arg) {
  if (kind_of(c, rhs) == LBMC_NODE_SYMBOL) {
    size_t rlen;
    const char *rname = sym_name(c, rhs, &rlen);
    binding_t *rb = lookup(c, rname, rlen);
    if (rb && rb->kind == BIND_LOCAL) {
      *jn_op = is_le ? LBM_BC_JNLE_LL : LBM_BC_JNLT_LL;
      *step_op = is_le ? LBM_BC_ADDI_JLE_LL : LBM_BC_ADDI_JLT_LL;
      *rhs_arg = (int32_t)rb->slot;
      return true;
    }
  } else if (!is_le && kind_of(c, rhs) == LBMC_NODE_NUMBER) {
    lbmc_number_t num;
    if (c->ast->number(c->fe, rhs, &num)) {
      if (num.type == LBMC_NUM_I && num.v.i >= -128 && num.v.i <= 127) {
        *jn_op = LBM_BC_JNLT_LI;
        *step_op = LBM_BC_ADDI_JLT_LI;
        *rhs_arg = (int32_t)num.v.i;
        return true;
      }
      unsigned int ci = const_num(c, &num, rhs);
      if (ci <= 255) {
        *jn_op = LBM_BC_JNLT_LC;
        *step_op = LBM_BC_ADDI_JLT_LC;
        *rhs_arg = (int32_t)ci;
        return true;
      }
    }
  }
  return false;
}

/* (loopfor it start cond update body): update is evaluated before body,
   both with the old value of it. When update is a pure (+/- it k) step on
   a guaranteed number and body does not mutate it, emit it in place after
   body without a temporary local or MOV_LOCAL, and rotate simple counted
   loops into a single bottom-of-loop ADDI_J* instruction. A cond that
   sets it can leave anything in it, so the number is not guaranteed
   then: the step could fail, and has to fail before body runs. */
static void comp_loopfor(comp_t *c, lbmc_node *e, unsigned int k, bool tail, bool void_ctx) {
  if (k != 6) fail(c, LBMC_SYNTAX, e[0]);
  unsigned int mark = c->nscope;
  loop_t *l = loop_begin(c, false, void_ctx);
  comp(c, e[2], false);
  unsigned int it = bind_local(c, e[1]);
  unsigned int it_scope = c->nscope - 1;
  emit_slot_op(c, LBM_BC_SET_LOCAL, it);
  size_t it_len = 0;
  const char *it_name = sym_name(c, e[1], &it_len);
  int delta = 0;
  bool is_sub = false;
  bool no_it_mut = !has_unsafe_var_mutation(c, e[3], it_name, it_len) &&
                   !has_unsafe_var_mutation(c, e[5], it_name, it_len);
  bool it_num = loop_var_guaranteed_num(c, e[2], e[3], it_name, it_len);
  bool inplace = is_pure_loop_step(c, e[4], it_name, it_len, &delta, &is_sub) &&
                 it_num && no_it_mut;
  if (inplace) {
    c->scope[it_scope].is_num = true;
    if ((!is_sub || delta != -128) && kind_of(c, e[3]) == LBMC_NODE_LIST) {
      lbmc_node *ce;
      if (list_elems(c, e[3], &ce) == 3 && kind_of(c, ce[0]) == LBMC_NODE_SYMBOL &&
          sym_named(c, ce[1], it_name, it_len)) {
        size_t clen;
        const char *cname = sym_name(c, ce[0], &clen);
        bool is_lt = name_eq(cname, clen, "<") && !lookup(c, "<", 1);
        bool is_le = name_eq(cname, clen, "<=") && !lookup(c, "<=", 2);
        uint8_t jn_op = 0, step_op = 0;
        int32_t rhs_arg = 0;
        if ((is_lt || is_le) && match_counted_rhs(c, ce[2], is_le, &jn_op, &step_op, &rhs_arg)) {
          int step = is_sub ? -delta : delta;
          size_t jf = c->nlabels++;
          emit(c, jn_op, (int32_t)it, rhs_arg, (int32_t)jf);
          size_t body_lbl = here(c);
          if (!l->void_loop) {
            emit0(c, LBM_BC_POP);
            adjust(c, -1);
          }
          if (void_ctx) comp_void(c, e[5]);
          else          comp(c, e[5], false);
          emit4(c, step_op, (int32_t)it, (int32_t)step, rhs_arg, (int32_t)body_lbl);
          loop_end(c, l, jf, mark, tail);
          return;
        }
      }
    }
    size_t top = here(c);
    size_t jf = c->nlabels++;
    comp_jump_false(c, e[3], jf);
    if (!l->void_loop) {
      emit0(c, LBM_BC_POP);
      adjust(c, -1);
    }
    if (void_ctx) comp_void(c, e[5]);
    else          comp(c, e[5], false);
    emit(c, is_sub ? LBM_BC_SUBI_LOCAL : LBM_BC_ADDI_LOCAL, (int32_t)it, (int32_t)it, (int32_t)delta);
    emit_jump_back(c, LBM_BC_JMP, top);
    loop_end(c, l, jf, mark, tail);
    return;
  }
  if (no_it_mut && kind_of(c, e[3]) == LBMC_NODE_LIST) {
    lbmc_node *ce;
    const char *step_name = NULL;
    size_t step_len = 0;
    unsigned int step_slot = 0;
    bool step_is_num = false;
    if (list_elems(c, e[3], &ce) == 3 && is_sym(c, ce[0], "<") && !lookup(c, "<", 1) &&
        sym_named(c, ce[1], it_name, it_len) && kind_of(c, ce[2]) == LBMC_NODE_SYMBOL &&
        match_var_loop_step(c, e[4], it_name, it_len, &step_name, &step_len,
                            &step_slot, &step_is_num)) {
      size_t llen;
      const char *lname = sym_name(c, ce[2], &llen);
      binding_t *lb = lookup(c, lname, llen);
      unsigned int lslot = lb ? lb->slot : 0; /* comp() can move lb */
      if (lb && lb->kind == BIND_LOCAL &&
          (step_is_num || step_slot == it || step_slot == lslot) &&
          !has_unsafe_var_mutation(c, e[3], step_name, step_len) &&
          !has_unsafe_var_mutation(c, e[5], step_name, step_len)) {
        c->scope[it_scope].is_num = true;
        size_t jf = c->nlabels++;
        emit(c, LBM_BC_JNLT_LL, (int32_t)it, (int32_t)lslot, (int32_t)jf);
        size_t body_lbl = here(c);
        if (!l->void_loop) {
          emit0(c, LBM_BC_POP);
          adjust(c, -1);
        }
        if (void_ctx) comp_void(c, e[5]);
        else          comp(c, e[5], false);
        emit4(c, LBM_BC_ADD_JLT_LLL, (int32_t)it, (int32_t)step_slot,
              (int32_t)lslot, (int32_t)body_lbl);
        loop_end(c, l, jf, mark, tail);
        return;
      }
    }
  }
  unsigned int tmp = new_slot(c, e[0]);
  size_t top = here(c);
  size_t jf = c->nlabels++;
  comp_jump_false(c, e[3], jf);
  if (!l->void_loop) {
    emit0(c, LBM_BC_POP);
    adjust(c, -1);
  }
  comp(c, e[4], false);
  emit_slot_op(c, LBM_BC_SET_LOCAL, tmp);
  if (void_ctx) comp_void(c, e[5]);
  else          comp(c, e[5], false);
  emit_slot_op(c, LBM_BC_GET_LOCAL, tmp);
  emit_slot_op(c, LBM_BC_SET_LOCAL, it);
  emit_jump_back(c, LBM_BC_JMP, top);
  loop_end(c, l, jf, mark, tail);
}

/* (looprange it start end body): end is re-evaluated every iteration.
   (< it end) has it a number for the step that follows, unless end
   sets it: the step is then not moved after body, as in loopfor. */
static void comp_looprange(comp_t *c, lbmc_node *e, unsigned int k, bool tail, bool void_ctx) {
  if (k != 5) fail(c, LBMC_SYNTAX, e[0]);
  unsigned int mark = c->nscope;
  loop_t *l = loop_begin(c, false, void_ctx);
  comp(c, e[2], false);
  unsigned int it = bind_local(c, e[1]);
  unsigned int it_scope = c->nscope - 1;
  emit_slot_op(c, LBM_BC_SET_LOCAL, it);
  size_t it_len = 0;
  const char *it_name = sym_name(c, e[1], &it_len);
  bool inplace = !has_unsafe_var_mutation(c, e[3], it_name, it_len) &&
                 !has_unsafe_var_mutation(c, e[4], it_name, it_len);
  if (inplace) {
    c->scope[it_scope].is_num = true;
    uint8_t jn_op = 0, step_op = 0;
    int32_t rhs_arg = 0;
    if (match_counted_rhs(c, e[3], false, &jn_op, &step_op, &rhs_arg)) {
      size_t jf = c->nlabels++;
      emit(c, jn_op, (int32_t)it, rhs_arg, (int32_t)jf);
      size_t body_lbl = here(c);
      if (!l->void_loop) {
        emit0(c, LBM_BC_POP);
        adjust(c, -1);
      }
      if (void_ctx) comp_void(c, e[4]);
      else          comp(c, e[4], false);
      emit4(c, step_op, (int32_t)it, 1, rhs_arg, (int32_t)body_lbl);
      loop_end(c, l, jf, mark, tail);
      return;
    }
    size_t top = here(c);
    emit_slot_op(c, LBM_BC_GET_LOCAL, it);
    comp(c, e[3], false);
    emit0(c, LBM_BC_LT);
    adjust(c, -1);
    size_t jf = loop_test(c, l);
    if (void_ctx) comp_void(c, e[4]);
    else          comp(c, e[4], false);
    emit(c, LBM_BC_ADDI_LOCAL, (int32_t)it, (int32_t)it, 1);
    emit_jump_back(c, LBM_BC_JMP, top);
    loop_end(c, l, jf, mark, tail);
    return;
  }
  unsigned int tmp = new_slot(c, e[0]);
  size_t top = here(c);
  emit_slot_op(c, LBM_BC_GET_LOCAL, it);
  comp(c, e[3], false);
  emit0(c, LBM_BC_LT);
  adjust(c, -1);
  size_t jf = loop_test(c, l);
  emit_slot_op(c, LBM_BC_GET_LOCAL, it);
  emit1(c, LBM_BC_PUSH_I8, 1);
  adjust(c, 1);
  emit0(c, LBM_BC_ADD);
  adjust(c, -1);
  emit_slot_op(c, LBM_BC_SET_LOCAL, tmp);
  if (void_ctx) comp_void(c, e[4]);
  else          comp(c, e[4], false);
  emit_slot_op(c, LBM_BC_GET_LOCAL, tmp);
  emit_slot_op(c, LBM_BC_SET_LOCAL, it);
  emit_jump_back(c, LBM_BC_JMP, top);
  loop_end(c, l, jf, mark, tail);
}

/* (loopforeach it lst body): like the expansion, lst is evaluated twice
   ((car lst) and (cdr lst)) and the loop stops at the first nil element. */
static void comp_loopforeach(comp_t *c, lbmc_node *e, unsigned int k, bool tail, bool void_ctx) {
  if (k != 4) fail(c, LBMC_SYNTAX, e[0]);
  unsigned int mark = c->nscope;
  loop_t *l = loop_begin(c, true, void_ctx);
  unsigned int rst = new_slot(c, e[0]);
  unsigned int t1 = new_slot(c, e[0]);
  comp(c, e[2], false);
  emit0(c, LBM_BC_CAR);
  emit_slot_op(c, LBM_BC_SET_LOCAL, t1);
  comp(c, e[2], false);
  emit0(c, LBM_BC_CDR);
  emit_slot_op(c, LBM_BC_SET_LOCAL, rst);
  unsigned int it = bind_local(c, e[1]);
  emit_slot_op(c, LBM_BC_GET_LOCAL, t1);
  emit_slot_op(c, LBM_BC_SET_LOCAL, it);
  size_t jf = c->nlabels++;
  emit2(c, LBM_BC_JMP_LOCAL_NIL, (int32_t)it, (int32_t)jf);
  size_t top = here(c);
  if (!l->void_loop) {
    emit0(c, LBM_BC_POP);
    adjust(c, -1);
  }
  int d_body = c->depth;
  size_t tail_check = c->nlabels++;
  emit4(c, LBM_BC_UNCONS_JMP, (int32_t)rst, (int32_t)t1, (int32_t)rst, (int32_t)tail_check);
  size_t body_lbl = here(c);
  if (void_ctx) comp_void(c, e[3]);
  else          comp(c, e[3], false);
  emit_slot_op(c, LBM_BC_GET_LOCAL, t1);
  emit_slot_op(c, LBM_BC_SET_LOCAL, it);
  emit2(c, LBM_BC_JMP_LOCAL_NNIL, (int32_t)it, (int32_t)top);
  emit1(c, LBM_BC_JMP, jf);
  place_label(c, tail_check);
  c->depth = d_body;
  emit_slot_op(c, LBM_BC_GET_LOCAL, rst);
  emit0(c, LBM_BC_CAR);
  emit_slot_op(c, LBM_BC_SET_LOCAL, t1);
  emit_jump_back(c, LBM_BC_JMP, body_lbl);
  loop_end(c, l, jf, mark, tail);
}

/* (break) / (break v): leave the innermost core loop with v. */
static void comp_break(comp_t *c, binding_t *b, lbmc_node *e, unsigned int k) {
  if (k > 2) fail(c, LBMC_SYNTAX, e[0]);
  int d0 = c->depth;
  loop_t *l = b->loop;
  if (l->void_loop) {
    if (k == 2) comp_void(c, e[1]);
    int n = c->depth - (int)l->base_depth;
    if (n < 0 || n > 255) fail(c, LBMC_LIMIT, e[0]);
    for (int i = 0; i < n; i ++) emit0(c, LBM_BC_POP);
    l->patches = (size_t*)grow(c, l->patches, sizeof(size_t), l->npatches,
                               &l->cap, l->npatches + 1);
    l->patches[l->npatches++] = emit_jump(c, LBM_BC_JMP);
    c->depth = d0 + 1; /* unreachable; keep the enclosing accounting */
    return;
  }
  if (k == 2) comp(c, e[1], false);
  else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); }
  int n = c->depth - (int)l->base_depth;
  if (n < 0 || n > 255) fail(c, LBMC_LIMIT, e[0]);
  if (n > 0) {
    emit1(c, LBM_BC_SLIDE, (unsigned int)n);
  }
  l->patches = (size_t*)grow(c, l->patches, sizeof(size_t), l->npatches,
                             &l->cap, l->npatches + 1);
  l->patches[l->npatches++] = emit_jump(c, LBM_BC_JMP);
  c->depth = d0 + 1; /* unreachable; keep the enclosing accounting */
}

/* (return) / (return v) in a defunret body. */
static void comp_return(comp_t *c, lbmc_node *e, unsigned int k) {
  if (k > 2) fail(c, LBMC_SYNTAX, e[0]);
  int d0 = c->depth;
  if (k == 2) comp(c, e[1], false);
  else { emit0(c, LBM_BC_PUSH_NIL); adjust(c, 1); }
  emit0(c, LBM_BC_RETURN);
  c->depth = d0 + 1; /* unreachable */
}

/* A break or return out of the body of a trap or atomic would skip the
   instruction that ends it, so then the function is left to the
   interpreter. */
static void poison_jump_out(comp_t *c, const char *name, size_t len, bind_kind_t kind) {
  binding_t *b = lookup(c, name, len);
  if (b && b->kind == kind) push_binding(c, name, len, BIND_POISON);
}

/* (trap e): TRAP_BEGIN e TRAP_END, where an error in e continues after
   TRAP_END with (exit-error err). */
static void comp_trap(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  if (k != 2) fail(c, LBMC_SYNTAX, e[0]);
  if (c->ntrap > 0) fail(c, LBMC_UNSUPPORTED_FORM, e[0]);
  c->ntrap ++;
  size_t after = emit_jump(c, LBM_BC_TRAP_BEGIN);
  adjust(c, TRAP_RECORD);
  unsigned int mark = c->nscope;
  poison_jump_out(c, "break", 5, BIND_BREAK);
  poison_jump_out(c, "return", 6, BIND_RETURN);
  comp(c, e[1], false);
  c->nscope = mark;
  emit0(c, LBM_BC_TRAP_END);
  c->ntrap --;
  adjust(c, -TRAP_RECORD);
  patch_jump(c, after, here(c));
  finish(c, tail);
}

/* (atomic e ...): ATOMIC_BEGIN e ... ATOMIC_END */
static void comp_atomic(comp_t *c, lbmc_node *e, unsigned int k, bool tail) {
  emit0(c, LBM_BC_ATOMIC_BEGIN);
  unsigned int mark = c->nscope;
  poison_jump_out(c, "break", 5, BIND_BREAK);
  poison_jump_out(c, "return", 6, BIND_RETURN);
  comp_body(c, e + 1, k - 1, false);
  c->nscope = mark;
  emit0(c, LBM_BC_ATOMIC_END);
  finish(c, tail);
}

static void comp_list(comp_t *c, lbmc_node n, bool tail) {
  lbmc_node *e;
  unsigned int k = list_elems(c, n, &e);
  if (k == 0) {
    emit0(c, LBM_BC_PUSH_NIL);
    adjust(c, 1);
    finish(c, tail);
    return;
  }
  if (kind_of(c, e[0]) != LBMC_NODE_SYMBOL) {
    comp_generic_call(c, e, k, tail);
    return;
  }

  size_t len;
  const char *name = sym_name(c, e[0], &len);
  binding_t *b = lookup(c, name, len);
  if (b) {
    switch (b->kind) {
    case BIND_LOCAL:  comp_generic_call(c, e, k, tail); return;
    case BIND_BREAK:  comp_break(c, b, e, k); finish(c, tail); return;
    case BIND_RETURN: comp_return(c, e, k); return;
    case BIND_POISON: fail(c, LBMC_HYGIENE, e[0]);
    }
  }

  const lbmc_builtin_t *bi = builtin(name, len);
  if (bi) {
    switch (bi->kind) {
    case LBMC_BUILTIN_SPECIAL_FORM:
      if (name_eq(name, len, "quote"))  { comp_quote(c, e, k, tail); return; }
      if (name_eq(name, len, "if"))     { comp_if(c, e, k, tail); return; }
      if (name_eq(name, len, "cond"))   { comp_cond(c, e, k, tail); return; }
      if (name_eq(name, len, "match"))  { comp_match(c, e, k, tail); return; }
      if (name_eq(name, len, "and"))    { comp_and_or(c, e, k, tail, true); return; }
      if (name_eq(name, len, "or"))     { comp_and_or(c, e, k, tail, false); return; }
      if (name_eq(name, len, "progn"))  { comp_body(c, e + 1, k - 1, tail); return; }
      if (name_eq(name, len, "let"))    { comp_let(c, e, k, tail); return; }
      if (name_eq(name, len, "setq"))   { comp_setq(c, e, k, tail); return; }
      if (name_eq(name, len, "define") || name_eq(name, len, "def")) { comp_define(c, e, k, tail); return; }
      if (name_eq(name, len, "loop"))   { comp_loop_form(c, e, k, tail, false); return; }
      if (name_eq(name, len, "trap"))   { comp_trap(c, e, k, tail); return; }
      if (name_eq(name, len, "atomic")) { comp_atomic(c, e, k, tail); return; }
      if (name_eq(name, len, "recv"))   { comp_recv(c, e, k, tail, false); return; }
      if (name_eq(name, len, "recv-to")) { comp_recv(c, e, k, tail, true); return; }
      if (name_eq(name, len, "lambda") || name_eq(name, len, "fn")) { comp_lambda(c, e, k, tail); return; }
      if (name_eq(name, len, "var")) fail(c, LBMC_SYNTAX, n);  /* var outside progn */
      fail(c, LBMC_UNSUPPORTED_FORM, n);
    case LBMC_BUILTIN_FUNDAMENTAL:
      if (try_inline(c, name, len, e, k, tail)) return;
      comp_named_call(c, LBM_BC_CALL_FUND, e[0], e, k, tail);
      return;
    case LBMC_BUILTIN_APPFUN:
      if ((name_eq(name, len, "set") || name_eq(name, len, "setvar")) &&
          (try_set_quoted(c, e, k, tail) || try_set_computed(c, e, k, tail))) return;
      if (name_eq(name, len, "rest-args")) { comp_rest_args(c, e, k, tail); return; }
      // (eval env expr) gets its env as an argument
      if (env_dependent(name, len) && !(name_eq(name, len, "eval") && k == 3)) fail(c, LBMC_ENV_DEPENDENT, n);
      comp_named_call(c, LBM_BC_CALL_APPFUN, e[0], e, k, tail);
      return;
    case LBMC_BUILTIN_SYMBOL:
      fail(c, LBMC_UNSUPPORTED_FORM, n);
    }
  }

  if (name_eq(name, len, "loopwhile"))   { comp_loopwhile(c, e, k, tail, false); return; }
  if (name_eq(name, len, "loopfor"))     { comp_loopfor(c, e, k, tail, false); return; }
  if (name_eq(name, len, "looprange"))   { comp_looprange(c, e, k, tail, false); return; }
  if (name_eq(name, len, "loopforeach")) { comp_loopforeach(c, e, k, tail, false); return; }
  if (name_eq(name, len, "loopwhile-thd")) { comp_loopwhile_thd(c, e, k, tail); return; }
  if (known_macro(name, len)) fail(c, LBMC_MACRO, n);
  lbmc_sym_class_t sk = classify(c, name, len);
  if (sk == LBMC_SYM_MACRO) fail(c, LBMC_MACRO, n);
  if (try_inline_buf(c, name, len, e, k, tail)) return;

  switch (sk) {
  case LBMC_SYM_EXTENSION: comp_named_call(c, LBM_BC_CALL_EXT, e[0], e, k, tail); return;
  default:                 comp_named_call(c, LBM_BC_CALL_GLOBAL, e[0], e, k, tail); return;
  }
}

static void comp(comp_t *c, lbmc_node n, bool tail) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, n);
  unsigned int mark = c->seq;
  switch (kind_of(c, n)) {
  case LBMC_NODE_NUMBER: comp_number(c, n); finish(c, tail); break;
  case LBMC_NODE_SYMBOL: comp_symbol(c, n); finish(c, tail); break;
  case LBMC_NODE_LIST:   comp_list(c, n, tail); break;
  default:               emit_push_const(c, const_datum(c, n)); finish(c, tail); break;
  }
  free_temps(c, mark);   /* the list arrays made for n */
  c->rec --;
}

/* Compile an expression whose value is discarded (statement position). */
static void comp_void(comp_t *c, lbmc_node n) {
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, n);
  unsigned int mark = c->seq;
  if (is_pure_void_expr(c, n)) goto done;
  if (kind_of(c, n) == LBMC_NODE_LIST) {
    lbmc_node *e;
    unsigned int k = list_elems(c, n, &e);
    if (k > 0 && kind_of(c, e[0]) == LBMC_NODE_SYMBOL) {
      size_t len;
      const char *name = sym_name(c, e[0], &len);
      binding_t *b = lookup(c, name, len);
      if (b) {
        if (b->kind == BIND_BREAK) {
          int d0 = c->depth;
          comp_break(c, b, e, k);
          c->depth = d0;
          goto done;
        }
        if (b->kind == BIND_RETURN) {
          int d0 = c->depth;
          comp_return(c, e, k);
          c->depth = d0;
          goto done;
        }
      } else {
        if (name_eq(name, len, "progn")) { comp_body_void(c, e + 1, k - 1); goto done; }
        if (name_eq(name, len, "if"))    { comp_if_void(c, e, k); goto done; }
        if (name_eq(name, len, "let") && k == 3) {
          unsigned int smark = c->nscope;
          bind_let_list(c, e[1]);
          comp_void(c, e[2]);
          c->nscope = smark;
          goto done;
        }
        if (name_eq(name, len, "setq") && k == 3 && kind_of(c, e[1]) == LBMC_NODE_SYMBOL) {
          size_t vlen;
          const char *vname = sym_name(c, e[1], &vlen);
          if (is_pending(c, vname, vlen)) fail(c, LBMC_UNSUPPORTED_FORM, e[1]);
          binding_t *vb = lookup(c, vname, vlen);
          /* comp() can grow c->scope, which moves vb */
          unsigned int vslot = vb ? vb->slot : 0;
          if (vb && vb->kind == BIND_LOCAL) {
            if (vb->priv_f32) {
              lbmc_node k1, k2, ma, mb;
              if (match_fma_lc(c, e[2], vname, vlen, &k1, &k2)) {
                lbmc_number_t n1, n2;
                c->ast->number(c->fe, k1, &n1);
                c->ast->number(c->fe, k2, &n2);
                unsigned int c1 = const_num(c, &n1, k1);
                unsigned int c2 = const_num(c, &n2, k2);
                emit(c, LBM_BC_FMA_LC_LOCAL, (int32_t)vslot, (int32_t)c1, (int32_t)c2);
                goto done;
              }
              if (match_madd_local(c, e[2], vname, vlen, &ma, &mb)) {
                comp(c, ma, false);
                comp(c, mb, false);
                emit1(c, LBM_BC_MADD_LOCAL, (int32_t)vslot);
                adjust(c, -2);
                goto done;
              }
            }
            if (kind_of(c, e[2]) == LBMC_NODE_LIST) {
              lbmc_node *ae;
              if (list_elems(c, e[2], &ae) == 3 && is_sym(c, ae[0], "+") &&
                  !lookup(c, "+", 1) && sym_named(c, ae[1], vname, vlen) &&
                  kind_of(c, ae[2]) == LBMC_NODE_LIST &&
                  !has_unsafe_var_mutation(c, ae[2], vname, vlen)) {
                lbmc_node *re;
                unsigned int rk = list_elems(c, ae[2], &re);
                bool is_mul = (rk == 3 && is_sym(c, re[0], "*") && !lookup(c, "*", 1));
                if (!is_mul) {
                  comp(c, ae[2], false);
                  emit1(c, LBM_BC_ADD_TO_LOCAL, vslot);
                  adjust(c, -1);
                  goto done;
                }
              }
            }
            comp(c, e[2], false);
            emit_slot_op(c, LBM_BC_SET_LOCAL, vslot);
            goto done;
          }
        }
        if (name_eq(name, len, "loop"))        { comp_loop_form(c, e, k, false, true); goto done; }
        if (name_eq(name, len, "loopwhile"))   { comp_loopwhile(c, e, k, false, true); goto done; }
        if (name_eq(name, len, "loopfor"))     { comp_loopfor(c, e, k, false, true); goto done; }
        if (name_eq(name, len, "looprange"))   { comp_looprange(c, e, k, false, true); goto done; }
        if (name_eq(name, len, "loopforeach")) { comp_loopforeach(c, e, k, false, true); goto done; }
      }
    }
  }
  free_temps(c, mark);
  c->rec --;
  comp(c, n, false);
  emit0(c, LBM_BC_POP);
  adjust(c, -1);
  return;
done:
  free_temps(c, mark);
  c->rec --;
}

/* ------------------------------------------------------------------ */
/* Assembler: instruction list -> bytes                               */

typedef enum {
  FMT_NONE,         /* op                                     */
  FMT_U8,           /* op a                                   */
  FMT_U16,          /* op a(u16)                              */
  FMT_J16,          /* op label(i16 offset in a)              */
  FMT_U8_U8,        /* op a b                                 */
  FMT_U8_J16,       /* op a label(i16 offset in b)            */
  FMT_U8_U8_U8,     /* op a b c                               */
  FMT_U8_U8_J16,    /* op a b label(i16 offset in c)          */
  FMT_U8_U8_U8_J16  /* op a b c label(i16 offset in d)        */
} fmt_t;

static fmt_t op_format(uint8_t op) {
  switch (op) {
  case LBM_BC_PUSH_I8: case LBM_BC_PUSH_CONST: case LBM_BC_SLIDE:
  case LBM_BC_GET_LOCAL: case LBM_BC_SET_LOCAL: case LBM_BC_TEE_LOCAL:
  case LBM_BC_GET_GLOBAL:
  case LBM_BC_SETQ_GLOBAL: case LBM_BC_DEFINE_GLOBAL:
  case LBM_BC_ADD_I8: case LBM_BC_SUB_I8: case LBM_BC_MUL_I8:
  case LBM_BC_BAND_C: case LBM_BC_ADD_TO_LOCAL: case LBM_BC_MADD_LOCAL:
  case LBM_BC_FCOPY_LOCAL:
  case LBM_BC_CALL: case LBM_BC_TAIL_CALL:
    return FMT_U8;
  case LBM_BC_PUSH_CONST_W:
    return FMT_U16;
  case LBM_BC_JMP: case LBM_BC_JMP_NIL: case LBM_BC_JMP_NIL_KEEP: case LBM_BC_JMP_NNIL_KEEP:
  case LBM_BC_TRAP_BEGIN:
  case LBM_BC_JNLT: case LBM_BC_JNGT: case LBM_BC_JNLE:
  case LBM_BC_JNGE: case LBM_BC_JNEQ:
    return FMT_J16;
  case LBM_BC_JMP_LOCAL_NIL: case LBM_BC_JMP_LOCAL_NNIL:
    return FMT_U8_J16;
  case LBM_BC_CALL_FUND: case LBM_BC_CALL_EXT: case LBM_BC_CALL_APPFUN:
  case LBM_BC_CALL_GLOBAL: case LBM_BC_TAIL_CALL_GLOBAL:
  case LBM_BC_MOV_LOCAL: case LBM_BC_MOV_LC: case LBM_BC_MOV_LI: case LBM_BC_FBOX_LOCAL:
  case LBM_BC_PUSH_ADDI: case LBM_BC_PUSH_SUBI: case LBM_BC_PUSH_MULI:
  case LBM_BC_PUSH_SHLI: case LBM_BC_PUSH_SHRI:
  case LBM_BC_BUFGET_U8: case LBM_BC_BUFGET_I8: case LBM_BC_BUFGET_U16:
  case LBM_BC_BUFGET_I16: case LBM_BC_BUFSET_8: case LBM_BC_BUFSET_16:
  case LBM_BC_BUFGET_F32: case LBM_BC_BUFSET_F32:
    return FMT_U8_U8;
  case LBM_BC_ADDI_LOCAL: case LBM_BC_SUBI_LOCAL:
  case LBM_BC_ADD_LLL: case LBM_BC_SUB_LLL:
  case LBM_BC_PUSH_MADD_LLL: case LBM_BC_FMA_LC_LOCAL:
    return FMT_U8_U8_U8;
  case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
  case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI:
  case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
  case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL:
  case LBM_BC_JNLT_LC: case LBM_BC_JNGT_LC: case LBM_BC_JNLE_LC:
  case LBM_BC_JNGE_LC:
    return FMT_U8_U8_J16;
  case LBM_BC_UNCONS_JMP:
  case LBM_BC_ADDI_JLT_LL: case LBM_BC_ADDI_JLE_LL:
  case LBM_BC_ADDI_JLT_LI: case LBM_BC_ADDI_JLT_LC:
  case LBM_BC_ADD_JLT_LLL:
    return FMT_U8_U8_U8_J16;
  default:
    return FMT_NONE;
  }
}

static void put_jump(comp_t *c, uint8_t *p, size_t from, size_t to) {
  long off = (long)to - (long)from;  /* relative to the next instruction */
  if (off < -32768 || off > 32767) fail(c, LBMC_LIMIT, NULL);
  uint16_t u = (uint16_t)(int16_t)off;
  p[0] = (uint8_t)(u & 0xFF);
  p[1] = (uint8_t)(u >> 8);
}

/* Lay out the instruction list after the chunk header, resolving labels
   to jump offsets. */
static void assemble(comp_t *c) {
  size_t *label_pos = (size_t*)c_alloc(c, (c->nlabels + 1) * sizeof(size_t));
  size_t pos = 0;
  for (unsigned int i = 0; i < c->nir; i ++) {
    if (c->ir[i].op == LBMC_IR_LABEL) label_pos[c->ir[i].a] = pos;
    else pos += lbm_bc_instr_len(c->ir[i].op);
  }
  if (pos + LBM_BC_HDR_SIZE > MAX_CODE) fail(c, LBMC_LIMIT, NULL);
  c->code_len = LBM_BC_HDR_SIZE + pos;
  c->code = (uint8_t*)c_alloc(c, c->code_len);
  memset(c->code, 0, LBM_BC_HDR_SIZE);

  uint8_t *p = c->code + LBM_BC_HDR_SIZE;
  pos = 0;
  for (unsigned int i = 0; i < c->nir; i ++) {
    const lbmc_ir_t *x = &c->ir[i];
    if (x->op == LBMC_IR_LABEL) continue;
    unsigned int len = lbm_bc_instr_len(x->op);
    size_t next = pos + len;
    p[0] = x->op;
    switch (op_format(x->op)) {
    case FMT_NONE:      break;
    case FMT_U8:        p[1] = (uint8_t)x->a; break;
    case FMT_U16:       p[1] = (uint8_t)(x->a & 0xFF); p[2] = (uint8_t)((x->a >> 8) & 0xFF); break;
    case FMT_J16:       put_jump(c, p + 1, next, label_pos[x->a]); break;
    case FMT_U8_U8:        p[1] = (uint8_t)x->a; p[2] = (uint8_t)x->b; break;
    case FMT_U8_J16:       p[1] = (uint8_t)x->a;
                           put_jump(c, p + 2, next, label_pos[x->b]); break;
    case FMT_U8_U8_U8:     p[1] = (uint8_t)x->a; p[2] = (uint8_t)x->b; p[3] = (uint8_t)x->c; break;
    case FMT_U8_U8_J16:    p[1] = (uint8_t)x->a; p[2] = (uint8_t)x->b;
                           put_jump(c, p + 3, next, label_pos[x->c]); break;
    case FMT_U8_U8_U8_J16: p[1] = (uint8_t)x->a; p[2] = (uint8_t)x->b; p[3] = (uint8_t)x->c;
                           put_jump(c, p + 4, next, label_pos[x->d]); break;
    }
    p += len;
    pos = next;
  }
}

/* ------------------------------------------------------------------ */
/* Top level                                                          */

/* Recognise a function definition. Returns false if form is not one. */
static bool function_def(comp_t *c, lbmc_node form, lbmc_node *name,
                         lbmc_node *params, lbmc_node *body, bool *ret) {
  if (kind_of(c, form) != LBMC_NODE_LIST) return false;
  lbmc_node *e;
  unsigned int k = list_elems(c, form, &e);
  if (k == 0) return false;
  *ret = false;
  if ((is_sym(c, e[0], "defun") || is_sym(c, e[0], "defunret")) && k == 4) {
    *ret = is_sym(c, e[0], "defunret");
    *name = e[1]; *params = e[2]; *body = e[3];
  } else if (is_sym(c, e[0], "define") && k == 3 &&
             kind_of(c, e[2]) == LBMC_NODE_LIST) {
    lbmc_node *l;
    unsigned int lk = list_elems(c, e[2], &l);
    if (lk != 3 || !(is_sym(c, l[0], "lambda") || is_sym(c, l[0], "fn"))) return false;
    *name = e[1]; *params = l[1]; *body = l[2];
  } else {
    return false;
  }
  return kind_of(c, *name) == LBMC_NODE_SYMBOL &&
         kind_of(c, *params) == LBMC_NODE_LIST;
}

/* The clauses ((pat (list i binders...)) ...), headed by recv when
   there is no timeout to put in between. */
static bool deliver_recv(comp_t *c, const lbmc_sink_t *sink, void *out, const const_t *k) {
  bool ok = sink->list_begin(out);
  if (k->first == 1) ok = ok && sink->const_datum(out, k->elems[0]);
  for (unsigned int i = k->first; ok && i < k->nelems; i ++) {
    lbmc_node *cl, *vs = NULL;
    unsigned int nvs = 0, cap = 0;
    lbmc_number_t ix;
    ix.type = LBMC_NUM_I;
    ix.v.i = i - k->first;
    list_elems(c, k->elems[i], &cl);
    pattern_vars(c, cl[0], &vs, &nvs, &cap);
    ok = sink->list_begin(out) && sink->const_datum(out, cl[0]) && sink->list_begin(out) &&
         sink->const_symbol(out, "list", 4) && sink->const_number(out, &ix);
    for (unsigned int j = 0; ok && j < nvs; j ++) ok = sink->const_datum(out, vs[j]);
    ok = ok && sink->list_end(out) && sink->list_end(out);
  }
  return ok && sink->list_end(out);
}

static bool deliver(comp_t *c, const lbmc_sink_t *sink, void *out,
                    const char *name, size_t name_len) {
  if (!sink->begin_function(out, name, name_len)) return false;
  for (unsigned int i = 0; i < c->nconsts; i ++) {
    const_t *k = &c->consts[i];
    bool ok = false;
    switch (k->kind) {
    case CONST_NUM:   ok = sink->const_number(out, &k->num); break;
    case CONST_SYM:   ok = sink->const_symbol(out, k->name, k->len); break;
    case CONST_DATUM: ok = sink->const_datum(out, k->node); break;
    case CONST_RECV:  ok = deliver_recv(c, sink, out, k); break;
    }
    if (!ok) return false;
  }
  return sink->end_function(out, c->code, c->code_len);
}

static bool uses_rest_args(comp_t *c, lbmc_node n) {
  if (is_sym(c, n, "rest-args")) return true;
  if (++c->rec > c->env->max_depth) fail(c, LBMC_DEPTH, n);
  lbmc_iter_t it;
  if (kind_of(c, n) != LBMC_NODE_LIST || !c->ast->list_begin(c->fe, n, &it)) {
    c->rec --;
    return false;
  }
  lbmc_node e;
  bool first = true;
  while (c->ast->list_next(c->fe, &it, &e)) {
    if (first) {
      first = false;
      if (is_sym(c, e, "quote")) { c->rec --; return false; }
    }
    if (uses_rest_args(c, e)) { c->rec --; return true; }
  }
  c->rec --;
  return false;
}

static void end_function(comp_t *c, unsigned int np, lbmc_node at);

/* Compile a function with the given parameter list and body into
   c->code (header + instructions). Fails via longjmp. */
static void compile_function_body(comp_t *c, lbmc_node params, lbmc_node body,
                                  bool ret, lbmc_node at) {
  lbmc_node *ps;
  unsigned int np = list_elems(c, params, &ps);
  if (np > MAX_LOCALS) fail(c, LBMC_LIMIT, params);
  for (unsigned int i = 0; i < np; i ++) {
    size_t len;
    if (kind_of(c, ps[i]) != LBMC_NODE_SYMBOL) fail(c, LBMC_SYNTAX, ps[i]);
    const char *pn = sym_name(c, ps[i], &len);
    for (unsigned int j = 0; j < i; j ++) {
      binding_t *b = &c->scope[j];
      if (b->len == len && memcmp(b->name, pn, len) == 0) fail(c, LBMC_SYNTAX, ps[i]);
    }
    bind_local(c, ps[i]);
  }
  // The VM expects the list right after the parameters
  c->rest_slot = uses_rest_args(c, body) ? (int)new_slot(c, at) : -1;
  c->fun_body = body;
  if (ret) push_binding(c, "return", 6, BIND_RETURN);

  comp(c, body, true);
  end_function(c, np, at);
}

/* Thread jumps to jumps, convert JMP-to-RETURN into RETURN, and remove
   redundant fall-through JMPs to an immediately following label. */
static void opt_jumps(comp_t *c) {
  if (c->nlabels == 0 || c->nir == 0) return;
  unsigned int *lpos = (unsigned int*)c_alloc(c, (c->nlabels + 1) * sizeof(unsigned int));
  for (unsigned int i = 0; i < c->nlabels; i ++) lpos[i] = c->nir;
  for (unsigned int i = 0; i < c->nir; i ++) {
    if (c->ir[i].op == LBMC_IR_LABEL) lpos[c->ir[i].a] = i;
  }
  for (unsigned int i = 0; i < c->nir; i ++) {
    lbmc_ir_t *x = &c->ir[i];
    if (x->op == LBMC_IR_LABEL) continue;
    fmt_t f = op_format(x->op);
    if (f != FMT_J16 && f != FMT_U8_J16 && f != FMT_U8_U8_J16 && f != FMT_U8_U8_U8_J16) continue;
    if (x->op == LBM_BC_TRAP_BEGIN) continue;
    int32_t *tgt = (f == FMT_J16) ? &x->a :
                   (f == FMT_U8_J16) ? &x->b :
                   (f == FMT_U8_U8_J16) ? &x->c : &x->d;
    int32_t cur = *tgt;
    for (int hop = 0; hop < 8; hop ++) {
      unsigned int p = lpos[cur];
      while (p < c->nir && c->ir[p].op == LBMC_IR_LABEL) p ++;
      if (p < c->nir && c->ir[p].op == LBM_BC_JMP && c->ir[p].a != cur) {
        cur = c->ir[p].a;
      } else {
        break;
      }
    }
    *tgt = cur;
    if (x->op == LBM_BC_JMP) {
      unsigned int p = lpos[cur];
      while (p < c->nir && c->ir[p].op == LBMC_IR_LABEL) p ++;
      if (p < c->nir && c->ir[p].op == LBM_BC_RETURN) {
        x->op = LBM_BC_RETURN;
        x->a = 0;
      }
    }
  }
  /* Delete fall-through JMPs (JMP L immediately followed by LABEL L). */
  unsigned int w = 0;
  for (unsigned int i = 0; i < c->nir; i ++) {
    if (c->ir[i].op == LBM_BC_JMP) {
      bool fall = false;
      for (unsigned int j = i + 1; j < c->nir && c->ir[j].op == LBMC_IR_LABEL; j ++) {
        if (c->ir[j].a == c->ir[i].a) { fall = true; break; }
      }
      if (fall) continue;
    }
    c->ir[w++] = c->ir[i];
  }
  c->nir = w;
}

/* Assemble the function compiled into c->ir into c->code (header +
   instructions). */
static void end_function(comp_t *c, unsigned int np, lbmc_node at) {
  c->nir = lbmc_peephole(c->ir, c->nir);
  opt_jumps(c);
  assemble(c);

  size_t ilen = c->code_len - LBM_BC_HDR_SIZE;
  /* The VM refuses what its verifier cannot prove, so such a function
     is left to the interpreter here rather than failing to load. */
  uint32_t clen = (uint32_t)ilen;
  const uint8_t *code = c->code + LBM_BC_HDR_SIZE;
  if (clen == 0) fail(c, LBMC_UNVERIFIED, at);
  unsigned int vmark = c->seq;
  uint8_t *depth = (uint8_t*)arena_alloc(c, clen, true);
  uint16_t *wl   = (uint16_t*)arena_alloc(c, LBM_BC_VERIFY_WL_CAP(clen) * sizeof(uint16_t), true);
  bool has_trap, has_atomic;
  int max_d;
  if (!lbm_bc_verify_instrs(code, clen, c->nlocals, c->nconsts, depth, NULL, NULL,
                            &has_trap, &has_atomic)) {
    fail(c, LBMC_UNVERIFIED, at);
  }
  uint8_t *tfloor = has_trap   ? (uint8_t*)arena_alloc(c, clen, true) : NULL;
  uint8_t *adepth = has_atomic ? (uint8_t*)arena_alloc(c, clen, true) : NULL;
  if (!lbm_bc_verify_depths(code, clen, depth, tfloor, adepth, wl, &max_d)) {
    fail(c, LBMC_UNVERIFIED, at);
  }
  free_temps(c, vmark);

  c->code[LBM_BC_HDR_VERSION]       = LBM_BC_FORMAT_VERSION;
  c->code[LBM_BC_HDR_NPARAMS]       = (uint8_t)np;
  c->code[LBM_BC_HDR_NLOCALS]       = (uint8_t)c->nlocals;
  c->code[LBM_BC_HDR_FLAGS]         = c->rest_slot >= 0 ? LBM_BC_FLAG_REST_ARGS : 0;
  c->code[LBM_BC_HDR_MAX_STACK]     = (uint8_t)(max_d & 0xFF);
  c->code[LBM_BC_HDR_MAX_STACK + 1] = (uint8_t)(max_d >> 8);
  c->code[LBM_BC_HDR_CODE_LEN]      = (uint8_t)(ilen & 0xFF);
  c->code[LBM_BC_HDR_CODE_LEN + 1]  = (uint8_t)(ilen >> 8);
}

static void init_comp(comp_t *c, const lbmc_ast_api_t *ast, void *fe, const lbmc_env_t *env,
                      const lbmc_sink_t *sink) {
  memset(c, 0, sizeof(*c));
  // A sink written before list_begin existed leaves it NULL
  c->const_lists = sink->list_begin && sink->list_end;
  c->ast = ast;
  c->fe = fe;
  c->env = env;
  c->err = LBMC_OK;
}

/* After a failed compilation: hand the form back to the sink. */
static lbmc_reason_t report_failure(comp_t *c, const lbmc_sink_t *sink, void *out, lbmc_node form) {
  lbmc_reason_t result = c->err;
  if (result != LBMC_NO_MEMORY && result != LBMC_SINK_ERROR) {
    if (!sink->passthrough(out, form, result, c->err_at ? c->err_at : form)) {
      result = LBMC_SINK_ERROR;
    }
  }
  return result;
}

lbmc_reason_t lbmc_compile_toplevel(const lbmc_ast_api_t *ast, void *fe,
                                    lbmc_node form,
                                    const lbmc_sink_t *sink, void *out,
                                    const lbmc_env_t *env) {
  comp_t c;
  init_comp(&c, ast, fe, env, sink);
  lbmc_reason_t result;
  if (setjmp(c.jb) == 0) {
    lbmc_node name, params, body;
    bool ret;
    if (!function_def(&c, form, &name, &params, &body, &ret)) {
      fail(&c, LBMC_NOT_A_FUNCTION, form);
    }
    compile_function_body(&c, params, body, ret, form);
    size_t len;
    const char *nm = sym_name(&c, name, &len);
    result = deliver(&c, sink, out, nm, len) ? LBMC_OK : LBMC_SINK_ERROR;
  } else {
    result = report_failure(&c, sink, out, form);
  }
  arena_release(&c);
  return result;
}

lbmc_reason_t lbmc_compile_function(const lbmc_ast_api_t *ast, void *fe,
                                    const char *name, size_t name_len,
                                    lbmc_node params, lbmc_node body,
                                    const lbmc_sink_t *sink, void *out,
                                    const lbmc_env_t *env) {
  comp_t c;
  init_comp(&c, ast, fe, env, sink);
  lbmc_reason_t result;
  if (setjmp(c.jb) == 0) {
    if (kind_of(&c, params) != LBMC_NODE_LIST) fail(&c, LBMC_SYNTAX, params);
    compile_function_body(&c, params, body, false, body);
    result = deliver(&c, sink, out, name, name_len) ? LBMC_OK : LBMC_SINK_ERROR;
  } else {
    result = report_failure(&c, sink, out, body);
  }
  arena_release(&c);
  return result;
}

lbmc_reason_t lbmc_compile_thread(const lbmc_ast_api_t *ast, void *fe,
                                  const char *name, size_t name_len, lbmc_node form,
                                  const lbmc_sink_t *sink, void *out,
                                  const lbmc_env_t *env) {
  comp_t c;
  init_comp(&c, ast, fe, env, sink);
  lbmc_reason_t result;
  if (setjmp(c.jb) == 0) {
    lbmc_node *e;
    if (kind_of(&c, form) != LBMC_NODE_LIST || list_elems(&c, form, &e) != 4 ||
        !is_sym(&c, e[0], "loopwhile-thd")) {
      fail(&c, LBMC_NOT_A_FUNCTION, form);
    }
    c.rest_slot = -1;
    c.fun_body = form;
    // e[1], the stack size, stands in for the loopwhile head
    comp_loopwhile(&c, e + 1, 3, true, false);
    end_function(&c, 0, form);
    result = deliver(&c, sink, out, name, name_len) ? LBMC_OK : LBMC_SINK_ERROR;
  } else {
    result = report_failure(&c, sink, out, form);
  }
  arena_release(&c);
  return result;
}

const char *lbmc_reason_str(lbmc_reason_t r) {
  switch (r) {
  case LBMC_OK:               return "compiled";
  case LBMC_NOT_A_FUNCTION:   return "not a function definition";
  case LBMC_UNSUPPORTED_FORM: return "unsupported special form";
  case LBMC_CLOSURE:          return "lambda that sets or reaches locals";
  case LBMC_MACRO:            return "uses a macro";
  case LBMC_ENV_DEPENDENT:    return "uses eval/setvar/rest-args";
  case LBMC_ESCAPING_BREAK:   return "break/return used as a value";
  case LBMC_HYGIENE:          return "refers to a name bound by a loop macro";
  case LBMC_SYNTAX:           return "syntax error";
  case LBMC_LIMIT:            return "exceeds a size limit";
  case LBMC_DEPTH:            return "nesting too deep";
  case LBMC_UNVERIFIED:       return "refused by the bytecode verifier";
  case LBMC_NO_MEMORY:        return "out of memory";
  case LBMC_SINK_ERROR:       return "output error";
  }
  return "?";
}
