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
  Bytecode VM.

  The VM runs as part of the evaluator: it is entered from eval_cps.c
  when a (bytecode code consts) object is applied, and it is resumed
  through the continuations LBM_BC_CONTINUE / LBM_BC_RESUME. All VM
  state lives on the context stack ctx->K, so GC, context switching,
  blocking, call-cc and errors work through the evaluator's existing
  mechanisms.

  Safety and Verification:
  Bytecode objects can be constructed and mutated from Lisp (u2sym,
  setcar, bufset, ...), so the VM never blindly trusts bytecode.
  When a chunk is decoded into the direct-mapped chunk cache, a fast
  linear-time verifier proves all instruction boundaries, opcodes,
  local/constant/symbol bounds, jump targets, and operand stack depths
  (computing a proven max_stack bound including transient exit records).
  Verified chunks run in bc_run_fast() with stack overflow checked once
  per frame entry and zero per-instruction bounds checks. Any chunk
  that does not pass verification runs in the compact checked fallback
  bc_run_checked(), preserving exact error semantics in every case.

  Frame layout on ctx->K (fp = index of local 0):

    [ locals 0 .. nlocals-1 ][ chunk ][ ret_pc ][ caller_fp ][ caller_hdr ][ operands ... ]
                             ^ hdr = fp + nlocals

  Exit record, pushed when control is handed to the evaluator:

    [ enc_u(pc) ][ enc_u(fp) ][ enc_u(hdr) ][ LBM_BC_CONTINUE | LBM_BC_RESUME ]
*/

#ifdef LBM_USE_BYTECODE

#include <stddef.h>
#include <string.h>
#include <math.h>
#include <float.h>

#include "lbm_bc_format.h"
#include "eval_bc.h"
#include "eval_cps_internal.h"
#include "heap.h"
#include "env.h"
#include "symrepr.h"
#include "extensions.h"
#include "fundamental.h"
#include "lbm_constants.h"
#include "lbm_memory.h"

#ifndef LBM_BC_BURST
#define LBM_BC_BURST 256
#endif

#if defined(__GNUC__)
#define BC_LIKELY(x)       __builtin_expect(!!(x), 1)
#define BC_UNLIKELY(x)     __builtin_expect(!!(x), 0)
#define BC_NOINLINE        __attribute__((noinline))
#define BC_COLD            __attribute__((noinline, cold))
#define BC_ALWAYS_INLINE   static inline __attribute__((always_inline))
#else
#define BC_LIKELY(x)       (x)
#define BC_UNLIKELY(x)     (x)
#define BC_NOINLINE
#define BC_COLD
#define BC_ALWAYS_INLINE   static inline
#endif

#if defined(__GNUC__) && !defined(__clang__)
#define BC_OPT_SIZE        __attribute__((optimize("Os")))
#define BC_OPT_VM          __attribute__((optimize("O2", "no-crossjumping", "fp-contract=off")))
#define BC_OPT_NOFMA       __attribute__((optimize("fp-contract=off")))
#else
#define BC_OPT_SIZE
#define BC_OPT_VM
#define BC_OPT_NOFMA
#endif

#ifdef LBM_BC_USE_STM32_CCM
#define LBM_BC_FAST_BSS         __attribute__((section(".ram4_clear")))
#define LBM_BC_USE_CCM_DISPATCH 1
#endif

#ifndef LBM_BC_FAST_BSS
#define LBM_BC_FAST_BSS
#endif

#define FRAME_HDR_SIZE     4u
#define HDR_CHUNK          0
#define HDR_RET_PC         1
#define HDR_CALLER_FP      2
#define HDR_CALLER_HDR     3

#define EXIT_RECORD_SIZE   4u

#define BC_FLAG_REST_ARGS  LBM_BC_FLAG_REST_ARGS
#define BC_FLAG_VERIFIED   0x02u
#define BC_FLAG_IS_CONST   0x04u
#define BC_FLAG_IS_DEFRAG  0x08u

#define BC_IS_CONTINUATION(x) (((x) & LBM_CONTINUATION_INTERNAL) == LBM_CONTINUATION_INTERNAL)

/* Verifier limits: small stack buffer keeps C stack tiny (important for
   2 KB ChibiOS eval_thread stack); larger chunks up to BC_VERIFY_MAX_CODE
   temporarily use lbm_malloc. */
#define BC_VERIFY_STACK_BUF 256u
#define BC_VERIFY_MAX_CODE  4096u
#define BC_VERIFY_MAX_DEPTH 115
#define BC_VERIFY_WL_CAP    64u

/* Direct-mapped verified chunk cache (16 x 16 B, and 16 code array
   pointers = 320 B on 32-bit) and global binding cell cache (32 x 16 B
   = 512 B on 32-bit). Entries are invalidated eagerly on mutations, GC
   and VM entry so hot lookups need only a single key compare with zero
   epoch loads. */
#define BC_CCACHE_BITS     4u
#define BC_CCACHE_SIZE     (1u << BC_CCACHE_BITS)
#define BC_CCACHE_MASK     (BC_CCACHE_SIZE - 1u)

#define BC_GCACHE_BITS     5u
#define BC_GCACHE_SIZE     (1u << BC_GCACHE_BITS)
#define BC_GCACHE_MASK     (BC_GCACHE_SIZE - 1u)

/* Fast tagged-integer predicates. Live LBM_TYPE_I values always have
   GC mark bit == 0, so matching LBM_LOW_RESERVED_BITS guarantees exact
   tag bits for shiftless tagged arithmetic and comparisons. */
#define BC_IS_I(v)         (((v) & LBM_LOW_RESERVED_BITS) == LBM_TYPE_I)
#define BC_BOTH_I(a, b)    (((((a) ^ LBM_TYPE_I) | ((b) ^ LBM_TYPE_I)) & LBM_LOW_RESERVED_BITS) == 0)
#define BC_ALL3_I(a, b, c) (((((a) ^ LBM_TYPE_I) | ((b) ^ LBM_TYPE_I) | ((c) ^ LBM_TYPE_I)) & LBM_LOW_RESERVED_BITS) == 0)
#define BC_BOOL(e)         ((e) ? ENC_SYM_TRUE : ENC_SYM_NIL)

#ifndef LBM64
#define BC_F32_HI_MASK     (LBM_PTR_TYPE_MASK & LBM_PTR_TO_CONSTANT_MASK)
#define BC_IS_F32(v)       ((((v) ^ LBM_TYPE_FLOAT) & BC_F32_HI_MASK) == 0 && (((v) & LBM_PTR_BIT) != 0))
#define BC_BOTH_F32(a, b)  (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT)) & BC_F32_HI_MASK) == 0 && ((((a) & (b)) & LBM_PTR_BIT) != 0))
#define BC_ALL3_F32(a, b, c) (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT) | ((c) ^ LBM_TYPE_FLOAT)) & BC_F32_HI_MASK) == 0 && ((((a) & (b) & (c)) & LBM_PTR_BIT) != 0))
#define BC_ALL4_F32(a, b, c, d) (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT) | ((c) ^ LBM_TYPE_FLOAT) | ((d) ^ LBM_TYPE_FLOAT)) & BC_F32_HI_MASK) == 0 && ((((a) & (b) & (c) & (d)) & LBM_PTR_BIT) != 0))
#define BC_IS_RAM_CONS(v)  ((((v) - LBM_TYPE_CONS) < 0x04000000u) && (((v) & LBM_PTR_BIT) != 0u))
#define BC_IS_RAM_F32(v)   ((((v) ^ LBM_TYPE_FLOAT) & LBM_PTR_TYPE_MASK) == 0u && (((v) & LBM_PTR_BIT) != 0u))
#define BC_IS_CONS(v)      ((((v) - LBM_TYPE_CONS) < 0x08000000u) && (((v) & LBM_PTR_BIT) != 0u))
#else
#define BC_IS_F32(v)       (((v) & LBM_LOW_RESERVED_BITS) == LBM_TYPE_FLOAT)
#define BC_BOTH_F32(a, b)  (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT)) & LBM_LOW_RESERVED_BITS) == 0)
#define BC_ALL3_F32(a, b, c) (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT) | ((c) ^ LBM_TYPE_FLOAT)) & LBM_LOW_RESERVED_BITS) == 0)
#define BC_ALL4_F32(a, b, c, d) (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT) | ((c) ^ LBM_TYPE_FLOAT) | ((d) ^ LBM_TYPE_FLOAT)) & LBM_LOW_RESERVED_BITS) == 0)
#define BC_IS_CONS(v)      lbm_is_cons(v)
#endif
#define BC_ALL4_I(a, b, c, d) (((((a) ^ LBM_TYPE_I) | ((b) ^ LBM_TYPE_I) | ((c) ^ LBM_TYPE_I) | ((d) ^ LBM_TYPE_I)) & LBM_LOW_RESERVED_BITS) == 0)

/* Unmatchable cache-empty sentinel: live LispBM values never carry the GC mark bit. */
#define BC_EMPTY_KEY       ((lbm_value)LBM_GC_MARKED)

/* IEEE-754 f32 representation of 1.5e-38f (bufset-f32 threshold). */
#define BC_F32_BUFSET_MIN_BITS 0x00A355E6u

static const char *bc_error_str_malformed = "Malformed bytecode.";

extern const lbm_uint lbm_num_fundamentals;      // fundamental.c
extern const char *lbm_error_str_variable_not_bound;  // eval_cps.c
extern const char *lbm_error_str_built_in;            // eval_cps.c

typedef struct {
  lbm_value      self;      // bytecode object (ENC_SYM_NIL = not bytecode)
  const uint8_t *code;      // first instruction byte (after chunk header)
  const uint8_t *code_data; // hdr->data base (for RAM bufset invalidation)
  lbm_value     *consts;
  uint16_t       code_len;
  uint16_t       nconsts;
  uint16_t       max_stack; // verified worst-case operand + transient depth
  uint8_t        nparams;
  uint8_t        nlocals;
  uint8_t        flags;     // BC_FLAG_*
} bc_chunk_t;

/* Compact power-of-2 (16 B on 32-bit, 32 B on 64-bit) verified chunk entry
   stored in bc_ccache[]. Every entry with self != BC_EMPTY_KEY is guaranteed
   verified (max_stack <= BC_VERIFY_MAX_DEPTH <= 115), so hot CALL/RETURN
   paths need zero flag checks and index with a single shift. */
typedef struct {
  lbm_value      self;      // bytecode object key (BC_EMPTY_KEY = empty)
  const uint8_t *code;      // first instruction byte (after chunk header)
  lbm_value     *consts;
  uint8_t        nparams;
  uint8_t        nlocals;
  uint8_t        frame_need; // FRAME_HDR_SIZE + verified max_stack (<= 119)
  uint8_t        flags;      // BC_FLAG_* (always includes BC_FLAG_VERIFIED)
} bc_vchunk_t;

typedef struct {
  lbm_value          sym;   // BC_EMPTY_KEY = empty
  lbm_cons_t        *pair;  // (sym . value) cell in global env
  const bc_vchunk_t *vc;    // cached bc_ccache[] entry (validated by vc->self == fun)
  lbm_uint           _pad;  // power-of-2 stride (16 B on 32-bit, 32 B on 64-bit)
} bc_gcache_t;

/* Sentinel entry for uncached bc_gcache[].vc pointers (avoids NULL check on CALL_GLOBAL). */
static const bc_vchunk_t bc_empty_vchunk = { BC_EMPTY_KEY, NULL, NULL, 255u, 0, 0, 0 };

static bc_vchunk_t                    bc_ccache[BC_CCACHE_SIZE];
static const uint8_t                 *bc_ccache_code_data[BC_CCACHE_SIZE];
static bc_gcache_t                    bc_gcache[BC_GCACHE_SIZE];
/* Inline bufset must notice a write into the code of a cached RAM chunk.
   bc_safe_buf_data: the array data last written, known not to be such
   code. bc_ram_code_bloom: Bloom bits of the code arrays of the RAM
   chunks cached since the last flush, zero when there are none; the
   inline paths only test it for zero, bc_bufset_check_ram_code by bit. */
static LBM_BC_FAST_BSS const uint8_t *bc_safe_buf_data = NULL;
static LBM_BC_FAST_BSS uint32_t       bc_ram_code_bloom = 0;
/* Bumped on every invalidation: bc_run_checked decodes its chunk again. */
static lbm_uint       bc_checked_epoch  = 1;
/* Set when a mutable cache entry (gcache, RAM chunk) is added. */
static bool           bc_mut_dirty      = false;

static inline uint32_t bc_bloom_bit(const void *p) {
  uintptr_t u = (uintptr_t)p;
  return 1u << (((u >> 3) ^ (u >> 8)) & 31u);
}

static inline lbm_uint bc_ccache_ix(lbm_value fun) {
  return ((fun >> LBM_ADDRESS_SHIFT) ^ (fun >> (LBM_ADDRESS_SHIFT + BC_CCACHE_BITS))) & BC_CCACHE_MASK;
}

static inline lbm_uint bc_gcache_ix(lbm_value sym) {
  return (sym >> LBM_VAL_SHIFT) & BC_GCACHE_MASK;
}

/* Invalidate mutable caches (gcache + non-const ccache entries).
   Immutable const-heap chunks remain valid within a VM run. */
static BC_NOINLINE void bc_invalidate_mut(void) {
  bc_checked_epoch++;
  if (!bc_mut_dirty) return;
  bc_mut_dirty = false;
  bc_ram_code_bloom = 0;
  bc_safe_buf_data = NULL;
  for (lbm_uint i = 0; i < BC_GCACHE_SIZE; i ++) {
    bc_gcache[i].sym = BC_EMPTY_KEY;
    bc_gcache[i].vc  = &bc_empty_vchunk;
  }
  for (lbm_uint i = 0; i < BC_CCACHE_SIZE; i ++) {
    if (!(bc_ccache[i].flags & BC_FLAG_IS_CONST)) {
      bc_ccache[i].self = BC_EMPTY_KEY;
    }
  }
}

/* Full invalidation on VM entry from the evaluator (arbitrary code or
   heap/image reset may have run while outside the VM). */
static BC_NOINLINE void bc_invalidate_all(void) {
  bc_checked_epoch++;
  bc_mut_dirty = false;
  bc_ram_code_bloom = 0;
  bc_safe_buf_data = NULL;
  for (lbm_uint i = 0; i < BC_GCACHE_SIZE; i ++) {
    bc_gcache[i].sym = BC_EMPTY_KEY;
    bc_gcache[i].vc  = &bc_empty_vchunk;
  }
  for (lbm_uint i = 0; i < BC_CCACHE_SIZE; i ++) {
    bc_ccache[i].self = BC_EMPTY_KEY;
  }
}

/* Fundamentals that may mutate heap cells, arrays, global bindings,
   move array storage, or run arbitrary C callbacks. All other
   fundamentals are pure. */
static inline bool fundamental_is_pure(lbm_uint ix, lbm_uint argc) {
  switch (ix) {
  case SYMBOL_IX(SYM_UNDEFINE):
  case SYMBOL_IX(SYM_SET_CAR):
  case SYMBOL_IX(SYM_SET_CDR):
  case SYMBOL_IX(SYM_SET_IX):
  case SYMBOL_IX(SYM_SET_ASSOC):
  case SYMBOL_IX(SYM_CUSTOM_DESTRUCT):
  case SYMBOL_IX(SYM_DM_ALLOC):
    return false;
  case SYMBOL_IX(SYM_BYTEARRAY_CREATE):
    /* (bufcreate dm size) allocates from defrag memory like dm-alloc:
       compaction moves the data of live arrays, bytecode included.
       (bufcreate size) only allocates. */
    return argc != 2u;
  default:
    return true;
  }
}

bool lbm_bc_is_bytecode(lbm_value v) {
  return lbm_is_cons(v) && lbm_ref_cell(v)->car == ENC_SYM_BYTECODE;
}

/* A chunk in bc_ccache[] is found by the address of its head cell, so
   its entry must not outlive that cell: a bytecode object consed there
   later would be run as the old one, with the old code and constants.
   The sweep leaves ENC_SYM_RECOVERED in the car of a cell it frees.
   Entries of live chunks are kept, the running one among them (the
   stack roots it), as bc_bufset_check_ram_code relies on them. */
void lbm_bc_gc_done(void) {
  bc_checked_epoch++;
  bc_safe_buf_data = NULL;
  for (lbm_uint i = 0; i < BC_CCACHE_SIZE; i ++) {
    bc_vchunk_t *e = &bc_ccache[i];
    if (e->self != BC_EMPTY_KEY && !(e->flags & BC_FLAG_IS_CONST) &&
        !lbm_bc_is_bytecode(e->self)) {
      e->self = BC_EMPTY_KEY;
    }
  }
}

/****************************************************/
/* Errors & helpers                                  */

static BC_COLD noreturn void bc_malformed(eval_context_t *ctx, lbm_uint sp, lbm_value at) {
  ctx->K.sp = sp;
  lbm_set_error_reason((char*)bc_error_str_malformed);
  lbm_eval_error(ENC_SYM_EERROR, at);
}

static BC_COLD noreturn void bc_stack_error(eval_context_t *ctx, lbm_uint sp) {
  ctx->K.sp = sp;
  lbm_eval_error(ENC_SYM_STACK_ERROR, ENC_SYM_NIL);
}

static BC_COLD noreturn void bc_unbound_error(eval_context_t *ctx, lbm_value *sp, lbm_value sym) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  lbm_set_error_reason((char*)lbm_error_str_variable_not_bound);
  lbm_eval_error(ENC_SYM_NOT_FOUND, sym);
}

static BC_NOINLINE lbm_value call_with_gc(lbm_value (*f)(lbm_value *, lbm_uint),
                                          lbm_value *args, lbm_uint argc, lbm_value at) {
#ifdef LBM_ALWAYS_GC
  lbm_eval_gc();
#endif
  lbm_value res = f(args, argc);
  if (BC_UNLIKELY(lbm_is_error(res))) {
    if (lbm_is_symbol_merror(res)) {
      lbm_eval_gc();
      res = f(args, argc);
    }
    if (lbm_is_error(res)) {
      lbm_eval_error(res, at);
    }
  }
  return res;
}

static inline lbm_value call_fundamental_ix(lbm_uint ix, lbm_value *args, lbm_uint argc) {
  return call_with_gc(fundamental_table[ix], args, argc,
                      lbm_enc_sym(((lbm_uint)SYMBOL_KIND_FUNDAMENTAL << 16) | ix));
}

/****************************************************/
/* Inline heap allocation & leaf float helpers       */

/* Pop one cons cell from the freelist. Freelist cells already carry
   LBM_TYPE_CONS | LBM_PTR_BIT, so cons needs zero tag edits and float
   needs only a single XOR to switch the pointer type tag. */
static inline lbm_value bc_alloc_cons_fast(lbm_value car, lbm_value cdr) {
#ifndef LBM_ALWAYS_GC
  lbm_value cell = lbm_heap_state.freelist;
  if (BC_LIKELY(cell != ENC_SYM_NIL)) {
    lbm_cons_t *p = &lbm_heap_state.heap[lbm_dec_ptr(cell)];
    lbm_heap_state.freelist = p->cdr;
    lbm_heap_state.num_free--;
    p->car = car;
    p->cdr = cdr;
    return cell;
  }
#else
  (void)car; (void)cdr;
#endif
  return ENC_SYM_MERROR;
}

static BC_COLD lbm_value bc_cons_slow(eval_context_t *ctx, lbm_value *sp) {
  lbm_value a = sp[-2], b = sp[-1];
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
#ifdef LBM_ALWAYS_GC
  lbm_eval_gc();
#endif
  lbm_value r = lbm_cons(a, b);
  if (lbm_is_symbol_merror(r)) {
    lbm_eval_gc();
    r = lbm_cons(a, b);
    if (lbm_is_symbol_merror(r)) lbm_eval_error(ENC_SYM_MERROR, ENC_SYM_CONS);
  }
  return r;
}

static inline uint32_t bc_dec_f32_bits(lbm_value v) {
#ifndef LBM64
  return (uint32_t)lbm_ref_cell(v)->car;
#else
  return (uint32_t)(v >> LBM_VAL_SHIFT);
#endif
}

static inline float bc_dec_f32(lbm_value v) {
  float f;
  uint32_t bits = bc_dec_f32_bits(v);
  memcpy(&f, &bits, sizeof(float));
  return f;
}

#ifndef LBM64
static BC_COLD lbm_value bc_enc_f32_gc(eval_context_t *ctx, lbm_value *sp, float f) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
#ifdef LBM_ALWAYS_GC
  lbm_eval_gc();
#endif
  lbm_value r = lbm_enc_float(f);
  if (lbm_is_symbol_merror(r)) {
    lbm_eval_gc();
    r = lbm_enc_float(f);
    if (lbm_is_symbol_merror(r)) lbm_eval_error(ENC_SYM_MERROR, ENC_SYM_NIL);
  }
  return r;
}

/* Inline float boxing: returns ENC_SYM_MERROR if freelist empty (or LBM_ALWAYS_GC). */
static inline lbm_value bc_try_enc_f32(float f) {
#ifndef LBM_ALWAYS_GC
  lbm_value cell = lbm_heap_state.freelist;
  if (BC_LIKELY(cell != ENC_SYM_NIL)) {
    uint32_t bits;
    memcpy(&bits, &f, sizeof(bits));
    lbm_cons_t *p = &lbm_heap_state.heap[lbm_dec_ptr(cell)];
    lbm_heap_state.freelist = p->cdr;
    lbm_heap_state.num_free--;
    p->car = bits;
    p->cdr = ENC_SYM_RAW_F_TYPE;
    return cell ^ (LBM_TYPE_CONS ^ LBM_TYPE_FLOAT);
  }
#else
  (void)f;
#endif
  return ENC_SYM_MERROR;
}
#endif

static inline lbm_value bc_enc_f32_fast(eval_context_t *ctx, lbm_value *sp, float f) {
#ifndef LBM64
  lbm_value r = bc_try_enc_f32(f);
  if (BC_UNLIKELY(r == ENC_SYM_MERROR)) return bc_enc_f32_gc(ctx, sp, f);
  return r;
#else
  (void)ctx; (void)sp;
  uint32_t bits;
  memcpy(&bits, &f, sizeof(bits));
  return ((lbm_uint)bits << LBM_VAL_SHIFT) | LBM_TYPE_FLOAT;
#endif
}

static inline bool bc_f32_pair(lbm_value a, lbm_value b, float *x, float *y) {
  bool fa = BC_IS_F32(a);
  bool fb = BC_IS_F32(b);
  if (!fa && !fb) return false;
  if (fa) *x = bc_dec_f32(a);
  else if (BC_IS_I(a)) *x = (float)lbm_dec_i(a);
  else return false;
  if (fb) *y = bc_dec_f32(b);
  else if (BC_IS_I(b)) *y = (float)lbm_dec_i(b);
  else return false;
  return true;
}

#define BC_CMP3(x, y) (((x) > (y)) - ((x) < (y)))
#define BC_CMP_LT(c)  ((c) == -1)
#define BC_CMP_GT(c)  ((c) == 1)
#define BC_CMP_LE(c)  ((c) != 1)
#define BC_CMP_GE(c)  ((c) != -1)
#define BC_CMP_EQ(c)  ((c) == 0)

/* Leaf arithmetic slow paths: take (ctx, sp, a, b) in r0..r3 so callers
   never spill operands to ctx->K on the hot f32 fast path; only the cold
   fallback roots a, b at sp[0..1] (within verified transient headroom). */
static BC_COLD lbm_value bc_arith_fallback(eval_context_t *ctx, lbm_value *sp,
                                           lbm_value a, lbm_value b,
                                           unsigned int op_ix) {
  static const lbm_uint op_sym[4] = { SYM_ADD, SYM_SUB, SYM_MUL, SYM_DIV };
  sp[0] = a;
  sp[1] = b;
  float fx, fy;
  if (bc_f32_pair(a, b, &fx, &fy)) {
    if (op_ix == 3u && fy == 0.0f) goto do_fund;
    float res;
    switch (op_ix) {
    case 0:  res = fx + fy; break;
    case 1:  res = fx - fy; break;
    case 2:  res = fx * fy; break;
    default: res = fx / fy; break;
    }
    return bc_enc_f32_fast(ctx, sp + 2, res);
  }
do_fund:
  ctx->K.sp = (lbm_uint)((sp + 2) - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(op_sym[op_ix]), sp, 2);
}

#ifndef LBM64
static BC_COLD lbm_value bc_add_fallback(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 0u);
}
static BC_COLD lbm_value bc_sub_fallback(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 1u);
}
static BC_COLD lbm_value bc_mul_fallback(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 2u);
}
static BC_COLD lbm_value bc_div_fallback(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 3u);
}

static inline void bc_dec_f32_both_ram(lbm_cons_t *ram, lbm_value a, lbm_value b,
                                       float *fx, float *fy) {
  if (BC_LIKELY(((a | b) & LBM_PTR_TO_CONSTANT_BIT) == 0u)) {
    uint32_t ba = (uint32_t)ram[lbm_dec_ptr(a)].car;
    uint32_t bb = (uint32_t)ram[lbm_dec_ptr(b)].car;
    memcpy(fx, &ba, sizeof(float));
    memcpy(fy, &bb, sizeof(float));
  } else {
    *fx = bc_dec_f32(a);
    *fy = bc_dec_f32(b);
  }
}

#ifndef LBM_ALWAYS_GC
static inline lbm_value bc_leaf_box_f32_ram(lbm_cons_t *ram, lbm_value cell, float res) {
  uint32_t bits;
  memcpy(&bits, &res, sizeof(bits));
  lbm_cons_t *p = &ram[lbm_dec_ptr(cell)];
  lbm_heap_state.freelist = p->cdr;
  lbm_heap_state.num_free--;
  p->car = bits;
  p->cdr = ENC_SYM_RAW_F_TYPE;
  return cell ^ (LBM_TYPE_CONS ^ LBM_TYPE_FLOAT);
}
#endif

static BC_NOINLINE lbm_value bc_add_slow(eval_context_t *ctx, lbm_value *sp,
                                         lbm_value a, lbm_value b) {
#ifndef LBM_ALWAYS_GC
  if (BC_LIKELY(BC_BOTH_F32(a, b))) {
    lbm_value cell = lbm_heap_state.freelist;
    if (BC_LIKELY(cell != ENC_SYM_NIL)) {
      lbm_cons_t *ram = lbm_heap_state.heap;
      float fx, fy;
      bc_dec_f32_both_ram(ram, a, b, &fx, &fy);
      return bc_leaf_box_f32_ram(ram, cell, fx + fy);
    }
  }
#endif
  return bc_add_fallback(ctx, sp, a, b);
}

static BC_NOINLINE lbm_value bc_sub_slow(eval_context_t *ctx, lbm_value *sp,
                                         lbm_value a, lbm_value b) {
#ifndef LBM_ALWAYS_GC
  if (BC_LIKELY(BC_BOTH_F32(a, b))) {
    lbm_value cell = lbm_heap_state.freelist;
    if (BC_LIKELY(cell != ENC_SYM_NIL)) {
      lbm_cons_t *ram = lbm_heap_state.heap;
      float fx, fy;
      bc_dec_f32_both_ram(ram, a, b, &fx, &fy);
      return bc_leaf_box_f32_ram(ram, cell, fx - fy);
    }
  }
#endif
  return bc_sub_fallback(ctx, sp, a, b);
}

static BC_NOINLINE lbm_value bc_mul_slow(eval_context_t *ctx, lbm_value *sp,
                                         lbm_value a, lbm_value b) {
#ifndef LBM_ALWAYS_GC
  if (BC_LIKELY(BC_BOTH_F32(a, b))) {
    lbm_value cell = lbm_heap_state.freelist;
    if (BC_LIKELY(cell != ENC_SYM_NIL)) {
      lbm_cons_t *ram = lbm_heap_state.heap;
      float fx, fy;
      bc_dec_f32_both_ram(ram, a, b, &fx, &fy);
      return bc_leaf_box_f32_ram(ram, cell, fx * fy);
    }
  }
#endif
  return bc_mul_fallback(ctx, sp, a, b);
}

static BC_NOINLINE lbm_value bc_div_slow(eval_context_t *ctx, lbm_value *sp,
                                         lbm_value a, lbm_value b) {
#ifndef LBM_ALWAYS_GC
  if (BC_LIKELY(BC_BOTH_F32(a, b))) {
    lbm_value cell = lbm_heap_state.freelist;
    if (BC_LIKELY(cell != ENC_SYM_NIL)) {
      lbm_cons_t *ram = lbm_heap_state.heap;
      float fx, fy;
      bc_dec_f32_both_ram(ram, a, b, &fx, &fy);
      if (BC_LIKELY(fy != 0.0f)) {
        return bc_leaf_box_f32_ram(ram, cell, fx / fy);
      }
    }
  }
#endif
  return bc_div_fallback(ctx, sp, a, b);
}
#else
static BC_NOINLINE lbm_value bc_add_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 0u);
}
static BC_NOINLINE lbm_value bc_sub_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 1u);
}
static BC_NOINLINE lbm_value bc_mul_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 2u);
}
static BC_NOINLINE lbm_value bc_div_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) {
  return bc_arith_fallback(ctx, sp, a, b, 3u);
}
#endif

static BC_NOINLINE lbm_value bc_mod_slow(eval_context_t *ctx, lbm_value *sp) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(SYM_MOD), sp - 2, 2);
}

/* Fused multiply-add / multiply-sub slow paths (c +/- (a * b)) with
   exact non-fused IEEE-754 rounding and exact LispBM error/GC order:
   sp[-3] = c, sp[-2] = a, sp[-1] = b. */
static BC_COLD BC_OPT_NOFMA lbm_value bc_madd_fallback(eval_context_t *ctx, lbm_value *sp,
                                                       bool is_sub) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  lbm_value prod = call_fundamental_ix(SYMBOL_IX(SYM_MUL), sp - 2, 2);
  sp[-2] = prod;
  ctx->K.sp = (lbm_uint)((sp - 1) - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(is_sub ? SYM_SUB : SYM_ADD), sp - 3, 2);
}

static BC_COLD lbm_value bc_madd_fb(eval_context_t *ctx, lbm_value *sp) {
  return bc_madd_fallback(ctx, sp, false);
}
static BC_COLD lbm_value bc_msub_fb(eval_context_t *ctx, lbm_value *sp) {
  return bc_madd_fallback(ctx, sp, true);
}

#ifndef LBM64
static BC_NOINLINE BC_OPT_NOFMA lbm_value bc_madd_slow(eval_context_t *ctx, lbm_value *sp) {
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#endif
#ifndef LBM_ALWAYS_GC
  lbm_value c = sp[-3], a = sp[-2], b = sp[-1];
  if (BC_LIKELY(BC_ALL3_F32(c, a, b))) {
    lbm_value cell = lbm_heap_state.freelist;
    if (BC_LIKELY(cell != ENC_SYM_NIL)) {
      lbm_cons_t *ram = lbm_heap_state.heap;
      float fc, fa, fb;
      if (BC_LIKELY(((c | a | b) & LBM_PTR_TO_CONSTANT_BIT) == 0u)) {
        uint32_t bc_ = (uint32_t)ram[lbm_dec_ptr(c)].car;
        uint32_t ba_ = (uint32_t)ram[lbm_dec_ptr(a)].car;
        uint32_t bb_ = (uint32_t)ram[lbm_dec_ptr(b)].car;
        memcpy(&fc, &bc_, sizeof(float));
        memcpy(&fa, &ba_, sizeof(float));
        memcpy(&fb, &bb_, sizeof(float));
      } else {
        fc = bc_dec_f32(c);
        fa = bc_dec_f32(a);
        fb = bc_dec_f32(b);
      }
      float prod = fa * fb;
      return bc_leaf_box_f32_ram(ram, cell, fc + prod);
    }
  }
#endif
  return bc_madd_fb(ctx, sp);
}

static BC_NOINLINE BC_OPT_NOFMA lbm_value bc_msub_slow(eval_context_t *ctx, lbm_value *sp) {
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#endif
#ifndef LBM_ALWAYS_GC
  lbm_value c = sp[-3], a = sp[-2], b = sp[-1];
  if (BC_LIKELY(BC_ALL3_F32(c, a, b))) {
    lbm_value cell = lbm_heap_state.freelist;
    if (BC_LIKELY(cell != ENC_SYM_NIL)) {
      lbm_cons_t *ram = lbm_heap_state.heap;
      float fc, fa, fb;
      if (BC_LIKELY(((c | a | b) & LBM_PTR_TO_CONSTANT_BIT) == 0u)) {
        uint32_t bc_ = (uint32_t)ram[lbm_dec_ptr(c)].car;
        uint32_t ba_ = (uint32_t)ram[lbm_dec_ptr(a)].car;
        uint32_t bb_ = (uint32_t)ram[lbm_dec_ptr(b)].car;
        memcpy(&fc, &bc_, sizeof(float));
        memcpy(&fa, &ba_, sizeof(float));
        memcpy(&fb, &bb_, sizeof(float));
      } else {
        fc = bc_dec_f32(c);
        fa = bc_dec_f32(a);
        fb = bc_dec_f32(b);
      }
      float prod = fa * fb;
      return bc_leaf_box_f32_ram(ram, cell, fc - prod);
    }
  }
#endif
  return bc_msub_fb(ctx, sp);
}
#else
static BC_NOINLINE BC_OPT_NOFMA lbm_value bc_madd_slow(eval_context_t *ctx, lbm_value *sp) {
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#endif
  lbm_value c = sp[-3], a = sp[-2], b = sp[-1];
  if (BC_LIKELY(BC_ALL3_F32(c, a, b))) {
    float prod = bc_dec_f32(a) * bc_dec_f32(b);
    return bc_enc_f32_fast(ctx, sp, bc_dec_f32(c) + prod);
  }
  return bc_madd_fb(ctx, sp);
}

static BC_NOINLINE BC_OPT_NOFMA lbm_value bc_msub_slow(eval_context_t *ctx, lbm_value *sp) {
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#endif
  lbm_value c = sp[-3], a = sp[-2], b = sp[-1];
  if (BC_LIKELY(BC_ALL3_F32(c, a, b))) {
    float prod = bc_dec_f32(a) * bc_dec_f32(b);
    return bc_enc_f32_fast(ctx, sp, bc_dec_f32(c) - prod);
  }
  return bc_msub_fb(ctx, sp);
}
#endif

/* Linear combination slow path: (+ (* a k1) (* b k2)) with exact non-FMA
   rounding and exact left-to-right error/GC order; a, k1, b, k2 are already
   rooted in L[]/consts[], and sp[0..2] has verified transient headroom. */
static BC_COLD BC_OPT_NOFMA lbm_value bc_lincomb_fb(eval_context_t *ctx, lbm_value *sp,
                                                    lbm_value a, lbm_value k1,
                                                    lbm_value b, lbm_value k2) {
  sp[0] = a;
  sp[1] = k1;
  ctx->K.sp = (lbm_uint)((sp + 2) - ctx->K.data);
  lbm_value p1 = call_fundamental_ix(SYMBOL_IX(SYM_MUL), sp, 2);
  sp[0] = p1;
  sp[1] = b;
  sp[2] = k2;
  ctx->K.sp = (lbm_uint)((sp + 3) - ctx->K.data);
  lbm_value p2 = call_fundamental_ix(SYMBOL_IX(SYM_MUL), sp + 1, 2);
  sp[1] = p2;
  ctx->K.sp = (lbm_uint)((sp + 2) - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(SYM_ADD), sp, 2);
}

static BC_NOINLINE BC_OPT_NOFMA lbm_value bc_lincomb_slow(eval_context_t *ctx, lbm_value *sp,
                                                          lbm_value a, lbm_value k1,
                                                          lbm_value b, lbm_value k2) {
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#endif
#ifndef LBM64
#ifndef LBM_ALWAYS_GC
  if (BC_LIKELY(BC_ALL4_F32(a, k1, b, k2))) {
    lbm_value cell = lbm_heap_state.freelist;
    if (BC_LIKELY(cell != ENC_SYM_NIL)) {
      lbm_cons_t *ram = lbm_heap_state.heap;
      float fa, fk1, fb, fk2;
      if (BC_LIKELY(((a | k1 | b | k2) & LBM_PTR_TO_CONSTANT_BIT) == 0u)) {
        uint32_t ba = (uint32_t)ram[lbm_dec_ptr(a)].car;
        uint32_t b1 = (uint32_t)ram[lbm_dec_ptr(k1)].car;
        uint32_t bb = (uint32_t)ram[lbm_dec_ptr(b)].car;
        uint32_t b2 = (uint32_t)ram[lbm_dec_ptr(k2)].car;
        memcpy(&fa, &ba, sizeof(float));
        memcpy(&fk1, &b1, sizeof(float));
        memcpy(&fb, &bb, sizeof(float));
        memcpy(&fk2, &b2, sizeof(float));
      } else {
        fa  = bc_dec_f32(a);
        fk1 = bc_dec_f32(k1);
        fb  = bc_dec_f32(b);
        fk2 = bc_dec_f32(k2);
      }
      float p1 = fa * fk1;
      float p2 = fb * fk2;
      return bc_leaf_box_f32_ram(ram, cell, p1 + p2);
    }
  }
#endif
#else
  if (BC_LIKELY(BC_ALL4_F32(a, k1, b, k2))) {
    float p1 = bc_dec_f32(a) * bc_dec_f32(k1);
    float p2 = bc_dec_f32(b) * bc_dec_f32(k2);
    return bc_enc_f32_fast(ctx, sp, p1 + p2);
  }
#endif
  return bc_lincomb_fb(ctx, sp, a, k1, b, k2);
}

static BC_COLD lbm_value bc_cmp_fallback(eval_context_t *ctx, lbm_value *sp,
                                         unsigned int cmp) {
  static const lbm_uint cmp_sym[5] = { SYM_LT, SYM_GT, SYM_LEQ, SYM_GEQ, SYM_NUMEQ };
  float fx, fy;
  if (bc_f32_pair(sp[-2], sp[-1], &fx, &fy)) {
    int c3 = BC_CMP3(fx, fy);
    bool r;
    switch (cmp) {
    case 0:  r = BC_CMP_LT(c3); break;
    case 1:  r = BC_CMP_GT(c3); break;
    case 2:  r = BC_CMP_LE(c3); break;
    case 3:  r = BC_CMP_GE(c3); break;
    default: r = BC_CMP_EQ(c3); break;
    }
    return BC_BOOL(r);
  }
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(cmp_sym[cmp]), sp - 2, 2);
}

#ifndef LBM64
static BC_COLD lbm_value bc_lt_fallback(eval_context_t *ctx, lbm_value *sp) { return bc_cmp_fallback(ctx, sp, 0u); }
static BC_COLD lbm_value bc_gt_fallback(eval_context_t *ctx, lbm_value *sp) { return bc_cmp_fallback(ctx, sp, 1u); }
static BC_COLD lbm_value bc_le_fallback(eval_context_t *ctx, lbm_value *sp) { return bc_cmp_fallback(ctx, sp, 2u); }
static BC_COLD lbm_value bc_ge_fallback(eval_context_t *ctx, lbm_value *sp) { return bc_cmp_fallback(ctx, sp, 3u); }
static BC_COLD lbm_value bc_ne_fallback(eval_context_t *ctx, lbm_value *sp) { return bc_cmp_fallback(ctx, sp, 4u); }

#define DEFINE_CMP_SLOW(NAME, EXPR, FB)                                 \
static BC_NOINLINE lbm_value NAME(eval_context_t *ctx, lbm_value *sp) { \
  lbm_value a = sp[-2], b = sp[-1];                                     \
  if (BC_LIKELY(BC_BOTH_F32(a, b))) {                                   \
    float fx, fy;                                                       \
    bc_dec_f32_both_ram(lbm_heap_state.heap, a, b, &fx, &fy);           \
    return BC_BOOL(EXPR);                                               \
  }                                                                     \
  return FB(ctx, sp);                                                   \
}
DEFINE_CMP_SLOW(bc_lt_slow,     (fx < fy),                   bc_lt_fallback)
DEFINE_CMP_SLOW(bc_gt_slow,     (fx > fy),                   bc_gt_fallback)
DEFINE_CMP_SLOW(bc_le_slow,     (!(fx > fy)),                bc_le_fallback)
DEFINE_CMP_SLOW(bc_ge_slow,     (!(fx < fy)),                bc_ge_fallback)
DEFINE_CMP_SLOW(bc_num_eq_slow, (!(fx < fy) && !(fx > fy)),  bc_ne_fallback)
#undef DEFINE_CMP_SLOW
#else
static BC_NOINLINE lbm_value bc_lt_slow(eval_context_t *ctx, lbm_value *sp)     { return bc_cmp_fallback(ctx, sp, 0u); }
static BC_NOINLINE lbm_value bc_gt_slow(eval_context_t *ctx, lbm_value *sp)     { return bc_cmp_fallback(ctx, sp, 1u); }
static BC_NOINLINE lbm_value bc_le_slow(eval_context_t *ctx, lbm_value *sp)     { return bc_cmp_fallback(ctx, sp, 2u); }
static BC_NOINLINE lbm_value bc_ge_slow(eval_context_t *ctx, lbm_value *sp)     { return bc_cmp_fallback(ctx, sp, 3u); }
static BC_NOINLINE lbm_value bc_num_eq_slow(eval_context_t *ctx, lbm_value *sp) { return bc_cmp_fallback(ctx, sp, 4u); }
#endif

static BC_COLD bool bc_jn_fallback(eval_context_t *ctx, lbm_value *sp,
                                   lbm_value a, lbm_value b, unsigned int cmp) {
  static const lbm_uint cmp_sym[5] = { SYM_LT, SYM_GT, SYM_LEQ, SYM_GEQ, SYM_NUMEQ };
  float fx, fy;
  if (BC_LIKELY(bc_f32_pair(a, b, &fx, &fy))) {
    int c3 = BC_CMP3(fx, fy);
    switch (cmp) {
    case 0:  return BC_CMP_LT(c3);
    case 1:  return BC_CMP_GT(c3);
    case 2:  return BC_CMP_LE(c3);
    case 3:  return BC_CMP_GE(c3);
    default: return BC_CMP_EQ(c3);
    }
  }
  sp[0] = a;
  sp[1] = b;
  ctx->K.sp = (lbm_uint)((sp + 2) - ctx->K.data);
  lbm_value r = call_fundamental_ix(SYMBOL_IX(cmp_sym[cmp]), sp, 2);
  return !lbm_is_symbol_nil(r);
}

#ifndef LBM64
static BC_COLD bool bc_jn_lt_fb(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 0u); }
static BC_COLD bool bc_jn_gt_fb(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 1u); }
static BC_COLD bool bc_jn_le_fb(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 2u); }
static BC_COLD bool bc_jn_ge_fb(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 3u); }
static BC_COLD bool bc_jn_eq_fb(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 4u); }

#define DEFINE_JN_SLOW(NAME, EXPR, FB)                                          \
static BC_NOINLINE bool NAME(eval_context_t *ctx, lbm_value *sp,                \
                             lbm_value a, lbm_value b) {                        \
  if (BC_LIKELY(BC_BOTH_F32(a, b))) {                                           \
    float fx, fy;                                                               \
    bc_dec_f32_both_ram(lbm_heap_state.heap, a, b, &fx, &fy);                   \
    return (EXPR);                                                              \
  }                                                                             \
  return FB(ctx, sp, a, b);                                                     \
}
DEFINE_JN_SLOW(bc_jn_lt_slow, (fx < fy),                  bc_jn_lt_fb)
DEFINE_JN_SLOW(bc_jn_gt_slow, (fx > fy),                  bc_jn_gt_fb)
DEFINE_JN_SLOW(bc_jn_le_slow, (!(fx > fy)),               bc_jn_le_fb)
DEFINE_JN_SLOW(bc_jn_ge_slow, (!(fx < fy)),               bc_jn_ge_fb)
DEFINE_JN_SLOW(bc_jn_eq_slow, (!(fx < fy) && !(fx > fy)), bc_jn_eq_fb)
#undef DEFINE_JN_SLOW
#else
static BC_NOINLINE bool bc_jn_lt_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 0u); }
static BC_NOINLINE bool bc_jn_gt_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 1u); }
static BC_NOINLINE bool bc_jn_le_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 2u); }
static BC_NOINLINE bool bc_jn_ge_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 3u); }
static BC_NOINLINE bool bc_jn_eq_slow(eval_context_t *ctx, lbm_value *sp, lbm_value a, lbm_value b) { return bc_jn_fallback(ctx, sp, a, b, 4u); }
#endif

static BC_NOINLINE lbm_value bc_addi_slow(eval_context_t *ctx, lbm_value *sp,
                                          lbm_value v, lbm_int k, bool is_sub) {
  if (BC_LIKELY(BC_IS_F32(v))) {
    float fx = bc_dec_f32(v);
    float fk = (float)k;
    return bc_enc_f32_fast(ctx, sp, is_sub ? (fx - fk) : (fx + fk));
  }
  sp[0] = v;
  sp[1] = lbm_enc_i(k);
  ctx->K.sp = (lbm_uint)((sp + 2) - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(is_sub ? SYM_SUB : SYM_ADD), sp, 2);
}

static BC_NOINLINE lbm_value bc_binop_fund_slow(eval_context_t *ctx, lbm_value *sp,
                                                lbm_uint sym_ix) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  return call_fundamental_ix(sym_ix, sp - 2, 2);
}

static BC_NOINLINE lbm_value bc_unop_fund_slow(eval_context_t *ctx, lbm_value *sp,
                                               lbm_uint sym_ix) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  return call_fundamental_ix(sym_ix, sp - 1, 1);
}

/* Inline array header decoders matching heap.c's lbm_dec_array_r/rw,
   using single-immediate Thumb-2 masks and direct RAM heap access. */
#ifndef LBM64
static BC_COLD lbm_array_header_t *bc_dec_array_const_slow(lbm_value v) {
  if ((((v ^ (LBM_TYPE_ARRAY | LBM_PTR_TO_CONSTANT_BIT)) & LBM_PTR_TYPE_MASK) == 0u) &&
      ((v & LBM_PTR_BIT) != 0u)) {
    return (lbm_array_header_t *)lbm_ref_cell(v)->car;
  }
  return NULL;
}
#endif

static inline lbm_array_header_t *bc_dec_array_r_ram(lbm_cons_t *ram, lbm_value v) {
#ifndef LBM64
  if (BC_LIKELY((((v ^ LBM_TYPE_ARRAY) & LBM_PTR_TYPE_MASK) == 0u) &&
                ((v & LBM_PTR_BIT) != 0u))) {
    return (lbm_array_header_t *)ram[lbm_dec_ptr(v)].car;
  }
  return bc_dec_array_const_slow(v);
#else
  (void)ram;
  if ((v & LBM_PTR_BIT) &&
      ((v & (LBM_PTR_TYPE_MASK & LBM_PTR_TO_CONSTANT_MASK)) == LBM_TYPE_ARRAY)) {
    return (lbm_array_header_t *)lbm_ref_cell(v)->car;
  }
  return NULL;
#endif
}

static inline lbm_array_header_t *bc_dec_array_rw_ram(lbm_cons_t *ram, lbm_value v) {
#ifndef LBM64
  if ((((v ^ LBM_TYPE_ARRAY) & LBM_PTR_TYPE_MASK) == 0u) &&
      ((v & LBM_PTR_BIT) != 0u)) {
    return (lbm_array_header_t *)ram[lbm_dec_ptr(v)].car;
  }
#else
  (void)ram;
  if ((v & LBM_PTR_BIT) && ((v & LBM_PTR_TYPE_MASK) == LBM_TYPE_ARRAY)) {
    return (lbm_array_header_t *)lbm_ref_cell(v)->car;
  }
#endif
  return NULL;
}

static inline lbm_array_header_t *bc_dec_array_r(lbm_value v) {
  return bc_dec_array_r_ram(lbm_heap_state.heap, v);
}

static inline lbm_array_header_t *bc_dec_array_rw(lbm_value v) {
  return bc_dec_array_rw_ram(lbm_heap_state.heap, v);
}

/****************************************************/
/* Global binding cell cache                         */

static BC_NOINLINE lbm_cons_t *bc_gcache_fill(lbm_value sym) {
  lbm_value *genv = lbm_get_global_env();
  lbm_uint ix = lbm_dec_sym(sym) & GLOBAL_ENV_MASK;
  lbm_value curr = genv[ix];
  lbm_cons_t *ram_heap = lbm_heaps[LBM_RAM_HEAP];
  while (curr) {
    lbm_cons_t *curr_cell = &ram_heap[lbm_dec_ptr(curr)];
    lbm_cons_t *c_cell = &ram_heap[lbm_dec_ptr(curr_cell->car)];
    if (c_cell->car == sym) {
      bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
      ge->sym  = sym;
      ge->pair = c_cell;
      ge->vc   = &bc_empty_vchunk;
      bc_mut_dirty = true;
      return c_cell;
    }
    curr = curr_cell->cdr;
  }
  return NULL;
}

static inline lbm_cons_t *bc_gcache_get(lbm_value sym) {
  bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
  if (BC_LIKELY(ge->sym == sym)) return ge->pair;
  return bc_gcache_fill(sym);
}

static BC_NOINLINE void bc_define_global_slow(eval_context_t *ctx, lbm_value *sp,
                                              lbm_value sym, lbm_value val) {
  lbm_cons_t *pair = bc_gcache_get(sym);
  if (BC_LIKELY(pair != NULL)) {
    pair->cdr = val;
    return;
  }
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
#ifdef LBM_ALWAYS_GC
  lbm_eval_gc();
#endif
  lbm_value *genv = lbm_get_global_env();
  lbm_uint ix = lbm_dec_sym(sym) & GLOBAL_ENV_MASK;
  lbm_value new_env = lbm_env_set(genv[ix], sym, val);
  if (lbm_is_symbol_merror(new_env)) {
    lbm_eval_gc();
    new_env = lbm_env_set(genv[ix], sym, val);
    if (lbm_is_symbol_merror(new_env)) lbm_eval_error(ENC_SYM_MERROR, sym);
  }
  genv[ix] = new_env;
  bc_gcache_fill(sym);
}

/****************************************************/
/* Chunk decoding and linear-time verifier           */

static BC_NOINLINE bool decode_chunk(lbm_value v, bc_chunk_t *c) {
  if (!lbm_is_cons(v)) return false;
  bool is_const = lbm_ptr_is_constant(v);
  lbm_cons_t *cell = lbm_ref_cell(v);
  if (cell->car != ENC_SYM_BYTECODE) return false;
  lbm_value rest = cell->cdr;
  if (!lbm_is_cons(rest)) return false;
  is_const = is_const && lbm_ptr_is_constant(rest);
  lbm_cons_t *rcell = lbm_ref_cell(rest);
  lbm_value code = rcell->car;
  lbm_value consts = ENC_SYM_NIL;
  lbm_value offset = ENC_SYM_NIL;
  if (lbm_is_cons(rcell->cdr)) {
    is_const = is_const && lbm_ptr_is_constant(rcell->cdr);
    lbm_cons_t *kcell = lbm_ref_cell(rcell->cdr);
    consts = kcell->car;
    if (lbm_is_cons(kcell->cdr)) {
      is_const = is_const && lbm_ptr_is_constant(kcell->cdr);
      offset = lbm_ref_cell(kcell->cdr)->car;
    }
  }

  if ((lbm_type_of(code) & LBM_PTR_TO_CONSTANT_MASK) != LBM_TYPE_ARRAY) return false;
  is_const = is_const && lbm_ptr_is_constant(code);
  lbm_cons_t *code_cell = lbm_ref_cell(code);
  bool is_defrag = !lbm_ptr_is_constant(code) && (code_cell->cdr == ENC_SYM_DEFRAG_ARRAY_TYPE);
  lbm_array_header_t *hdr = (lbm_array_header_t*)code_cell->car;
  if (!hdr) return false;
  lbm_uint off = 0;
  if (!lbm_is_symbol_nil(offset)) {
    if (lbm_type_of(offset) != LBM_TYPE_I || lbm_dec_i(offset) < 0) return false;
    off = (lbm_uint)lbm_dec_i(offset);
  }
  if (off > hdr->size || hdr->size - off < LBM_BC_HDR_SIZE) return false;
  const uint8_t *bytes = (const uint8_t*)hdr->data + off;
  uint8_t ver = bytes[LBM_BC_HDR_VERSION];
  if (ver != LBM_BC_FORMAT_VERSION && ver != 7u) return false;
  uint8_t nparams = bytes[LBM_BC_HDR_NPARAMS];
  uint8_t nlocals = bytes[LBM_BC_HDR_NLOCALS];
  if (nlocals < nparams) return false;

  lbm_uint avail = hdr->size - off - LBM_BC_HDR_SIZE;
  lbm_uint code_len;
  if (lbm_is_symbol_nil(offset)) {
    code_len = avail;
  } else {
    code_len = (lbm_uint)bytes[LBM_BC_HDR_CODE_LEN] |
               ((lbm_uint)bytes[LBM_BC_HDR_CODE_LEN + 1] << 8);
    if (code_len > avail) return false;
  }
  if (code_len > 0xFFFFu) return false;

  lbm_value *kdata = NULL;
  lbm_uint nconsts = 0;
  if (!lbm_is_symbol_nil(consts)) {
    if (!lbm_is_lisp_array_r(consts)) return false;
    is_const = is_const && lbm_ptr_is_constant(consts);
    lbm_cons_t *consts_cell = lbm_ref_cell(consts);
    if (!lbm_ptr_is_constant(consts) && consts_cell->cdr == ENC_SYM_DEFRAG_LISPARRAY_TYPE) {
      is_defrag = true;
    }
    lbm_array_header_t *kh = (lbm_array_header_t*)consts_cell->car;
    if (!kh) return false;
    kdata = (lbm_value*)kh->data;
    nconsts = kh->size / sizeof(lbm_value);
    if (nconsts > 0xFFFFu) return false;
  }

  c->self      = v;
  c->code      = bytes + LBM_BC_HDR_SIZE;
  c->code_data = (const uint8_t *)hdr->data;
  c->code_len  = (uint16_t)code_len;
  c->consts    = kdata;
  c->nconsts   = (uint16_t)nconsts;
  c->max_stack = 0;
  c->nparams   = nparams;
  c->nlocals   = nlocals;
  c->flags     = (uint8_t)((bytes[LBM_BC_HDR_FLAGS] & BC_FLAG_REST_ARGS) |
                           (is_const ? BC_FLAG_IS_CONST : 0u) |
                           (is_defrag ? BC_FLAG_IS_DEFRAG : 0u));
  return true;
}

static inline int16_t bc_rd_i16_at(const uint8_t *p) {
  uint16_t u = (uint16_t)((uint16_t)p[0] | ((uint16_t)p[1] << 8));
  return (int16_t)u;
}

static inline uint16_t bc_rd_u16_at(const uint8_t *p) {
  return (uint16_t)((uint16_t)p[0] | ((uint16_t)p[1] << 8));
}

/* Where a chunk is going to run, for what the verifier has to check
   beyond the code itself. NULL: in a new frame the VM is entered with. */
typedef struct {
  const eval_context_t *ctx;
  lbm_uint fp;     // The frame that is resumed with the chunk,
  lbm_uint hdr;    //   or the frame that calls or tail calls it.
  lbm_uint pc;     // The frame is resumed at this instruction (BC_PC_NONE:
  lbm_uint depth;  //   it is not) with this many operands.
} bc_site_t;

#define BC_PC_NONE (~(lbm_uint)0)

/* Verify that a frame's live operand slice [ob .. ob + d) matches the
   trap floor tf expected by the verified code (at most one active trap
   record when tf > 0, and no internal continuations elsewhere). */
static bool verify_stack_traps(const lbm_value *ob, lbm_uint d,
                               lbm_uint fp, lbm_uint hdr,
                               const bc_chunk_t *c,
                               const int8_t *depth, const int8_t *tfloor,
                               int tf) {
  if (tf == 0) {
    for (lbm_uint i = 0; i < d; i ++) {
      if (BC_UNLIKELY(BC_IS_CONTINUATION(ob[i]))) return false;
    }
    return true;
  }
  lbm_uint trap_rec = EXIT_RECORD_SIZE + 3u;
  if (!tfloor || tf < (int)trap_rec || d < (lbm_uint)tf) return false;
  lbm_uint base = (lbm_uint)tf - trap_rec;
  if (lbm_type_of(ob[base]) != LBM_TYPE_U ||
      ob[base + 1u] != lbm_enc_u(fp) ||
      ob[base + 2u] != lbm_enc_u(hdr) ||
      ob[base + 3u] != LBM_BC_RESUME ||
      lbm_type_of(ob[base + 5u]) != LBM_TYPE_U ||
      ob[base + 6u] != LBM_EXCEPTION_HANDLER) {
    return false;
  }
  lbm_uint tgt = lbm_dec_u(ob[base]);
  if (tgt >= c->code_len || depth[tgt] != (int)(base + 1u) || tfloor[tgt] != 0) {
    return false;
  }
  for (lbm_uint i = 0; i < d; i ++) {
    if (i == base + 3u || i == base + 6u) continue;
    if (BC_UNLIKELY(BC_IS_CONTINUATION(ob[i]))) return false;
  }
  return true;
}

/* RETURN resumes a cached caller at its saved ret_pc with no checks, so
   the code of a mutable (RAM) chunk may only be accepted, and cached,
   while every return address already saved for it is still good: the
   chunk may have been modified and verified again since a frame called
   out of it. This follows the return links down from the frame of at
   and checks each frame of c against the code just verified (depth[],
   tfloor[], max_d): its locals, the room for its operand stack, that
   ret_pc is an instruction reached with the operand depth the frame has
   once the result is pushed, and that any live trap record matches.
   The frame of at itself is not checked here. When it is resumed,
   verify_chunk checks its pc. When it calls c it is a frame of another
   chunk (a chunk is not verified for a call to itself), and when it
   tail calls c it is replaced. */
static bool verify_return_links(const bc_chunk_t *c, const int8_t *depth,
                                const int8_t *tfloor, int max_d,
                                const bc_site_t *at) {
  const lbm_value *K = at->ctx->K.data;
  const lbm_value *link = K + at->hdr;
  lbm_uint child_fp = at->fp;
  while (!lbm_is_symbol_nil(link[HDR_CALLER_HDR])) {
    lbm_uint hdr = lbm_dec_u(link[HDR_CALLER_HDR]);
    lbm_uint fp  = lbm_dec_u(link[HDR_CALLER_FP]);
    if (K[hdr + HDR_CHUNK] == c->self) {
      lbm_uint pc = lbm_dec_u(link[HDR_RET_PC]);
      lbm_uint ob = hdr + FRAME_HDR_SIZE;
      /* The callee frame took the place of its arguments, so the result
         is pushed at child_fp. */
      if (hdr - fp != c->nlocals ||
          ob + (lbm_uint)max_d >= at->ctx->K.size ||
          pc >= c->code_len || child_fp < ob ||
          depth[pc] < 0 || (lbm_uint)depth[pc] != child_fp - ob + 1u ||
          !verify_stack_traps(K + ob, child_fp - ob, fp, hdr, c, depth,
                              tfloor, tfloor ? tfloor[pc] : 0)) {
        return false;
      }
    }
    child_fp = fp;
    link = K + hdr;
  }
  return true;
}

/* Verify c in linear time, for running it at at (see bc_site_t). */
static BC_NOINLINE bool verify_chunk(bc_chunk_t *c, const bc_site_t *at) {
  /* Defrag-backed code/consts can be moved or destroyed by GC when their
     defrag pool is collected; run them in bc_run_checked which reloads
     across every GC epoch. */
  if (c->flags & BC_FLAG_IS_DEFRAG) return false;
  uint32_t clen = c->code_len;
  if (clen == 0 || clen > BC_VERIFY_MAX_CODE) return false;

  int8_t stack_buf[BC_VERIFY_STACK_BUF];
  int8_t *depth = stack_buf;
  bool heap_buf = false;
  if (clen > BC_VERIFY_STACK_BUF) {
    depth = (int8_t *)lbm_malloc(clen);
    if (!depth) return false;
    heap_buf = true;
  }

  memset(depth, -2, clen);
  const uint8_t *code = c->code;
  const lbm_value *consts = c->consts;
  uint32_t nconsts = c->nconsts;
  uint32_t nlocals = c->nlocals;
  bool ok = true;
  bool has_trap = false;

  uint32_t pc = 0;
  while (pc < clen) {
    uint8_t op = code[pc];
    unsigned int len = lbm_bc_instr_len(op);
    if (len == 0 || pc + len > clen) { ok = false; break; }
    depth[pc] = -1;
    switch (op) {
    case LBM_BC_PUSH_CONST:
    case LBM_BC_BAND_C:
      if (code[pc + 1] >= nconsts) ok = false;
      break;
    case LBM_BC_PUSH_CONST_W:
      if (bc_rd_u16_at(code + pc + 1) >= nconsts) ok = false;
      break;
    case LBM_BC_GET_LOCAL:
    case LBM_BC_SET_LOCAL:
    case LBM_BC_TEE_LOCAL:
    case LBM_BC_ADD_TO_LOCAL:
    case LBM_BC_MOV_LI:
    case LBM_BC_PUSH_ADDI:
    case LBM_BC_PUSH_SUBI:
    case LBM_BC_PUSH_MULI:
    case LBM_BC_JMP_LOCAL_NIL:
    case LBM_BC_JMP_LOCAL_NNIL:
    case LBM_BC_ADDI_JLT_LI:
    case LBM_BC_MADD_LOCAL:
    case LBM_BC_FCOPY_LOCAL:
      if (code[pc + 1] >= nlocals) ok = false;
      break;
    case LBM_BC_PUSH_SHLI:
    case LBM_BC_PUSH_SHRI:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= 28u) ok = false;
      break;
    case LBM_BC_MOV_LC:
    case LBM_BC_FBOX_LOCAL:
    case LBM_BC_PUSH_MUL_LC:
    case LBM_BC_PUSH_SUB_LC:
    case LBM_BC_MADD_LC:
    case LBM_BC_JNLT_LC: case LBM_BC_JNGT_LC:
    case LBM_BC_JNLE_LC: case LBM_BC_JNGE_LC:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nconsts) ok = false;
      break;
    case LBM_BC_FMA_LC_LOCAL:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nconsts || code[pc + 3] >= nconsts) ok = false;
      break;
    case LBM_BC_MOV_LOCAL:
    case LBM_BC_PUSH_ADD_LL:
    case LBM_BC_PUSH_SUB_LL:
    case LBM_BC_ADDI_LOCAL:
    case LBM_BC_SUBI_LOCAL:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nlocals) ok = false;
      break;
    case LBM_BC_ADD_LLC:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nlocals || code[pc + 3] >= nconsts) ok = false;
      break;
    case LBM_BC_SUB_LCL:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nconsts || code[pc + 3] >= nlocals) ok = false;
      break;
    case LBM_BC_ADD_LLL:
    case LBM_BC_SUB_LLL:
    case LBM_BC_PUSH_MADD_LLL:
    case LBM_BC_ADD_JLT_LLL:
    case LBM_BC_UNCONS_JMP:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nlocals || code[pc + 3] >= nlocals) ok = false;
      break;
    case LBM_BC_MADD_LLL:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nlocals ||
          code[pc + 3] >= nlocals || code[pc + 4] >= nlocals) ok = false;
      break;
    case LBM_BC_LINCOMB_LCLC:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nlocals ||
          code[pc + 3] >= nconsts || code[pc + 4] >= nlocals ||
          code[pc + 5] >= nconsts) ok = false;
      break;
    case LBM_BC_ADDI_JLT_LL:
    case LBM_BC_ADDI_JLE_LL:
      if (code[pc + 1] >= nlocals || code[pc + 3] >= nlocals) ok = false;
      break;
    case LBM_BC_ADDI_JLT_LC:
      if (code[pc + 1] >= nlocals || code[pc + 3] >= nconsts) ok = false;
      break;
    case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
    case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI:
      if (code[pc + 1] >= nlocals) ok = false;
      break;
    case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
    case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL:
      if (code[pc + 1] >= nlocals || code[pc + 2] >= nlocals) ok = false;
      break;
    case LBM_BC_GET_GLOBAL:
    case LBM_BC_CALL_GLOBAL:
    case LBM_BC_TAIL_CALL_GLOBAL: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci])) ok = false;
      break;
    }
    case LBM_BC_BUFGET_U8: case LBM_BC_BUFGET_I8:
    case LBM_BC_BUFGET_U16: case LBM_BC_BUFGET_I16:
    case LBM_BC_BUFGET_F32: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci]) ||
          code[pc + 2] != 2u) { ok = false; break; }
      lbm_uint s = lbm_dec_sym(consts[ci]);
      if (SYMBOL_KIND(s) != SYMBOL_KIND_EXTENSION ||
          SYMBOL_IX(s) >= lbm_get_max_extensions() ||
          !extension_table[SYMBOL_IX(s)].fptr) ok = false;
      break;
    }
    case LBM_BC_BUFSET_8: case LBM_BC_BUFSET_16: case LBM_BC_BUFSET_F32: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci]) ||
          code[pc + 2] != 3u) { ok = false; break; }
      lbm_uint s = lbm_dec_sym(consts[ci]);
      if (SYMBOL_KIND(s) != SYMBOL_KIND_EXTENSION ||
          SYMBOL_IX(s) >= lbm_get_max_extensions() ||
          !extension_table[SYMBOL_IX(s)].fptr) ok = false;
      break;
    }
    case LBM_BC_BUFGET_U8_I: case LBM_BC_BUFGET_U16_I:
    case LBM_BC_BUFGET_I16_I: case LBM_BC_BUFGET_F32_I:
    case LBM_BC_BUFSET_8_I: case LBM_BC_BUFSET_16_I: case LBM_BC_BUFSET_F32_I: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci]) ||
          code[pc + 2] >= nlocals || code[pc + 3] >= 128u) { ok = false; break; }
      lbm_uint s = lbm_dec_sym(consts[ci]);
      if (SYMBOL_KIND(s) != SYMBOL_KIND_EXTENSION ||
          SYMBOL_IX(s) >= lbm_get_max_extensions() ||
          !extension_table[SYMBOL_IX(s)].fptr) ok = false;
      break;
    }
    case LBM_BC_SETQ_GLOBAL:
    case LBM_BC_SETQ_GLOBAL_POP:
    case LBM_BC_DEFINE_GLOBAL: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci]) ||
          lbm_dec_sym(consts[ci]) < RUNTIME_SYMBOLS_START) ok = false;
      break;
    }
    case LBM_BC_CALL_FUND: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci])) { ok = false; break; }
      lbm_uint s = lbm_dec_sym(consts[ci]);
      if (SYMBOL_KIND(s) != SYMBOL_KIND_FUNDAMENTAL ||
          SYMBOL_IX(s) >= lbm_num_fundamentals) ok = false;
      break;
    }
    case LBM_BC_CALL_EXT: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci])) { ok = false; break; }
      lbm_uint s = lbm_dec_sym(consts[ci]);
      if (SYMBOL_KIND(s) != SYMBOL_KIND_EXTENSION ||
          SYMBOL_IX(s) >= lbm_get_max_extensions() ||
          !extension_table[SYMBOL_IX(s)].fptr) ok = false;
      break;
    }
    case LBM_BC_CALL_APPFUN: {
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci])) { ok = false; break; }
      lbm_uint s = lbm_dec_sym(consts[ci]);
      if (SYMBOL_KIND(s) != SYMBOL_KIND_APPFUN ||
          SYMBOL_IX(s) >= lbm_eval_num_apply_funs()) ok = false;
      break;
    }
    case LBM_BC_TRAP_BEGIN:
      has_trap = true;
      if (bc_rd_i16_at(code + pc + 1) < 0) ok = false;
      break;
    case LBM_BC_TRAP_END:
      has_trap = true;
      break;
    default:
      break;
    }
    if (!ok) break;
    pc += len;
  }

  int8_t tfloor_buf[64];
  int8_t *tfloor = NULL;
  bool heap_tfloor = false;
  if (ok && has_trap) {
    if (clen <= sizeof(tfloor_buf)) {
      tfloor = tfloor_buf;
    } else {
      tfloor = (int8_t *)lbm_malloc(clen);
      if (!tfloor) ok = false;
      else heap_tfloor = true;
    }
    if (ok) {
      memset(tfloor, -1, clen);
      tfloor[0] = 0;
    }
  }

  uint16_t wl[BC_VERIFY_WL_CAP];
  uint32_t wl_top = 0;
  int max_d = 0;

  if (ok) {
    depth[0] = 0;
    wl[wl_top++] = 0;

    while (wl_top > 0 && ok) {
      pc = wl[--wl_top];
      int d = depth[pc];
      int tf = tfloor ? tfloor[pc] : 0;

      for (;;) {
        uint8_t op = code[pc];
        unsigned int len = lbm_bc_instr_len(op);
        uint32_t next = pc + len;
        int pops = 0;
        int pushes = 0;
        int transient = 0;
        int tf_next = tf;
        int tf_jmp = tf;
        bool term = false;
        bool has_jmp = false;
        int jmp_target = 0;
        int jmp_depth = 0;

        switch (op) {
        case LBM_BC_PUSH_NIL:
        case LBM_BC_PUSH_T:
        case LBM_BC_PUSH_I8:
        case LBM_BC_PUSH_CONST:
        case LBM_BC_PUSH_CONST_W:
        case LBM_BC_GET_LOCAL:
          pushes = 1;
          break;
        case LBM_BC_GET_GLOBAL:
          pushes = 1;
          transient = (int)EXIT_RECORD_SIZE;
          break;
        case LBM_BC_POP:
        case LBM_BC_SET_LOCAL:
        case LBM_BC_SETQ_GLOBAL_POP:
          pops = 1;
          break;
        case LBM_BC_DUP:
          pops = 1; pushes = 2;
          break;
        case LBM_BC_SLIDE:
          pops = (int)code[pc + 1] + 1; pushes = 1;
          break;
        case LBM_BC_TEE_LOCAL:
        case LBM_BC_SETQ_GLOBAL:
        case LBM_BC_DEFINE_GLOBAL:
        case LBM_BC_NOT:
        case LBM_BC_CAR:
        case LBM_BC_CDR:
        case LBM_BC_BNOT:
          pops = 1; pushes = 1;
          break;
        case LBM_BC_ADD_TO_LOCAL:
          pops = 1; transient = 1;
          break;
        case LBM_BC_MADD_LOCAL:
          pops = 2; transient = 2;
          break;
        case LBM_BC_ADD_I8:
        case LBM_BC_SUB_I8:
        case LBM_BC_MUL_I8:
        case LBM_BC_BAND_C:
          pops = 1; pushes = 1; transient = 1;
          break;
        case LBM_BC_MADD_LC:
          pops = 1; pushes = 1; transient = 2;
          break;
        case LBM_BC_PUSH_ADDI:
        case LBM_BC_PUSH_SUBI:
        case LBM_BC_PUSH_MULI:
        case LBM_BC_PUSH_MUL_LC:
        case LBM_BC_PUSH_SUB_LC:
        case LBM_BC_PUSH_ADD_LL:
        case LBM_BC_PUSH_SUB_LL:
        case LBM_BC_PUSH_SHLI:
        case LBM_BC_PUSH_SHRI:
          pushes = 1; transient = 2;
          break;
        case LBM_BC_PUSH_MADD_LLL:
          pushes = 1; transient = 3;
          break;
        case LBM_BC_MOV_LOCAL:
        case LBM_BC_MOV_LC:
        case LBM_BC_MOV_LI:
        case LBM_BC_FBOX_LOCAL:
        case LBM_BC_FCOPY_LOCAL:
        case LBM_BC_ATOMIC_BEGIN:
        case LBM_BC_ATOMIC_END:
          break;
        case LBM_BC_ADDI_LOCAL:
        case LBM_BC_SUBI_LOCAL:
        case LBM_BC_ADD_LLL:
        case LBM_BC_SUB_LLL:
        case LBM_BC_ADD_LLC:
        case LBM_BC_SUB_LCL:
          transient = 2;
          break;
        case LBM_BC_MADD_LLL:
        case LBM_BC_LINCOMB_LCLC:
        case LBM_BC_FMA_LC_LOCAL:
          transient = 3;
          break;
        case LBM_BC_MADD:
        case LBM_BC_MSUB:
          pops = 3; pushes = 1;
          break;
        case LBM_BC_ADD: case LBM_BC_SUB: case LBM_BC_MUL:
        case LBM_BC_DIV: case LBM_BC_MOD:
        case LBM_BC_NUM_EQ: case LBM_BC_LT: case LBM_BC_GT:
        case LBM_BC_LE: case LBM_BC_GE: case LBM_BC_EQ:
        case LBM_BC_CONS:
        case LBM_BC_SHL: case LBM_BC_SHR:
        case LBM_BC_BAND: case LBM_BC_BOR: case LBM_BC_BXOR:
          pops = 2; pushes = 1;
          break;
        case LBM_BC_JMP:
          transient = (int)EXIT_RECORD_SIZE;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 1);
          jmp_depth = d;
          term = true;
          break;
        case LBM_BC_JMP_NIL:
          pops = 1;
          transient = (int)EXIT_RECORD_SIZE;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 1);
          jmp_depth = d - 1;
          break;
        case LBM_BC_JNLT: case LBM_BC_JNGT: case LBM_BC_JNLE:
        case LBM_BC_JNGE: case LBM_BC_JNEQ:
          pops = 2;
          transient = (int)EXIT_RECORD_SIZE;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 1);
          jmp_depth = d - 2;
          break;
        case LBM_BC_JMP_LOCAL_NIL:
        case LBM_BC_JMP_LOCAL_NNIL:
          transient = (int)EXIT_RECORD_SIZE;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 2);
          jmp_depth = d;
          break;
        case LBM_BC_UNCONS_JMP:
        case LBM_BC_ADDI_JLT_LL:
        case LBM_BC_ADDI_JLE_LL:
        case LBM_BC_ADDI_JLT_LI:
        case LBM_BC_ADDI_JLT_LC:
        case LBM_BC_ADD_JLT_LLL:
          transient = (int)EXIT_RECORD_SIZE;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 4);
          jmp_depth = d;
          break;
        case LBM_BC_JMP_NIL_KEEP:
        case LBM_BC_JMP_NNIL_KEEP:
          pops = 1;
          transient = (int)EXIT_RECORD_SIZE;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 1);
          jmp_depth = d;
          break;
        case LBM_BC_TRAP_BEGIN:
          /* Reject nested traps to bc_run_checked so one scalar floor suffices. */
          if (tf != 0) { ok = false; break; }
          pushes = (int)EXIT_RECORD_SIZE + 3;
          transient = (int)EXIT_RECORD_SIZE + 3;
          tf_next = d + (int)EXIT_RECORD_SIZE + 3;
          tf_jmp = 0;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 1);
          jmp_depth = d + 1;
          break;
        case LBM_BC_TRAP_END:
          if (tf <= 0 || d != tf + 1) { ok = false; break; }
          pops = 4 + (int)EXIT_RECORD_SIZE; pushes = 1;
          tf_next = 0;
          break;
        case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
        case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI:
        case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
        case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL:
        case LBM_BC_JNLT_LC: case LBM_BC_JNGT_LC: case LBM_BC_JNLE_LC:
        case LBM_BC_JNGE_LC:
          transient = (int)EXIT_RECORD_SIZE;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 3);
          jmp_depth = d;
          break;
        case LBM_BC_CALL_FUND:
          pops = (int)code[pc + 2]; pushes = 1;
          break;
        case LBM_BC_CALL_EXT:
          pops = (int)code[pc + 2]; pushes = 1;
          transient = (int)EXIT_RECORD_SIZE;
          break;
        case LBM_BC_CALL_APPFUN:
        case LBM_BC_CALL_GLOBAL:
        case LBM_BC_BUFGET_U8: case LBM_BC_BUFGET_I8:
        case LBM_BC_BUFGET_U16: case LBM_BC_BUFGET_I16:
        case LBM_BC_BUFSET_8: case LBM_BC_BUFSET_16:
        case LBM_BC_BUFGET_F32: case LBM_BC_BUFSET_F32:
          pops = (int)code[pc + 2]; pushes = 1;
          transient = (int)EXIT_RECORD_SIZE + 1;
          break;
        case LBM_BC_BUFGET_U8_I: case LBM_BC_BUFGET_U16_I:
        case LBM_BC_BUFGET_I16_I: case LBM_BC_BUFGET_F32_I:
          pushes = 1;
          transient = (int)EXIT_RECORD_SIZE + 2;
          break;
        case LBM_BC_BUFSET_8_I: case LBM_BC_BUFSET_16_I: case LBM_BC_BUFSET_F32_I:
          pops = 1; pushes = 1;
          transient = (int)EXIT_RECORD_SIZE + 2;
          break;
        case LBM_BC_TAIL_CALL_GLOBAL:
          if (tf != 0) { ok = false; break; }
          pops = (int)code[pc + 2];
          transient = (int)EXIT_RECORD_SIZE + 1;
          term = true;
          break;
        case LBM_BC_CALL:
          pops = (int)code[pc + 1] + 1; pushes = 1;
          transient = (int)EXIT_RECORD_SIZE + 1;
          break;
        case LBM_BC_TAIL_CALL:
          if (tf != 0) { ok = false; break; }
          pops = (int)code[pc + 1] + 1;
          transient = (int)EXIT_RECORD_SIZE + 1;
          term = true;
          break;
        case LBM_BC_RETURN:
          if (tf != 0) { ok = false; break; }
          pops = 1;
          term = true;
          break;
        default:
          ok = false;
          break;
        }
        if (!ok || d < pops || (op != LBM_BC_TRAP_END && d - pops < tf)) { ok = false; break; }
        int peak = d + transient;
        int d_next = d - pops + pushes;
        if (d_next > peak) peak = d_next;
        if (peak > max_d) max_d = peak;
        if (max_d > BC_VERIFY_MAX_DEPTH) { ok = false; break; }

        if (has_jmp) {
          if (jmp_target < 0 || (uint32_t)jmp_target >= clen ||
              depth[jmp_target] == -2 || jmp_depth < 0 || jmp_depth > BC_VERIFY_MAX_DEPTH) {
            ok = false;
            break;
          }
          if (depth[jmp_target] == -1) {
            if (wl_top >= BC_VERIFY_WL_CAP) { ok = false; break; }
            depth[jmp_target] = (int8_t)jmp_depth;
            if (tfloor) tfloor[jmp_target] = (int8_t)tf_jmp;
            wl[wl_top++] = (uint16_t)jmp_target;
          } else if (depth[jmp_target] != jmp_depth ||
                     (tfloor && tfloor[jmp_target] != tf_jmp)) {
            ok = false;
            break;
          }
        }

        if (term) break;
        if (next >= clen) { ok = false; break; }
        if (depth[next] == -1) {
          depth[next] = (int8_t)d_next;
          if (tfloor) tfloor[next] = (int8_t)tf_next;
          pc = next;
          d = d_next;
          tf = tf_next;
        } else if (depth[next] != d_next ||
                   (tfloor && tfloor[next] != tf_next)) {
          ok = false;
          break;
        } else {
          break;
        }
      }
    }
  }

  /* Reserve room for a quota-yield exit record immediately on frame entry. */
  if (max_d < (int)EXIT_RECORD_SIZE) max_d = (int)EXIT_RECORD_SIZE;

  if (ok && at) {
    if (at->pc != BC_PC_NONE &&
        (at->pc >= clen || depth[at->pc] < 0 || (lbm_uint)depth[at->pc] != at->depth ||
         !verify_stack_traps(at->ctx->K.data + at->hdr + FRAME_HDR_SIZE, at->depth,
                             at->fp, at->hdr, c, depth, tfloor,
                             tfloor ? tfloor[at->pc] : 0))) {
      ok = false;
    } else if (!(c->flags & BC_FLAG_IS_CONST)) {
      /* Constant chunks cannot change: their return addresses stay good. */
      ok = verify_return_links(c, depth, tfloor, max_d, at);
    }
  }

  if (heap_tfloor) lbm_free(tfloor);
  if (heap_buf) lbm_free(depth);

  if (ok) {
    c->max_stack = (uint16_t)max_d;
    c->flags |= BC_FLAG_VERIFIED;
  }
  return ok;
}

static inline bc_vchunk_t *bc_ccache_lookup_hit(lbm_value fun) {
  bc_vchunk_t *e = &bc_ccache[bc_ccache_ix(fun)];
  return BC_LIKELY(e->self == fun) ? e : NULL;
}

/* Decode and verify fun for running it at at (see bc_site_t). On
   verified success, inserts into bc_ccache[] and returns the verified
   cache slot. If decoded OK but unverified, writes *out_raw (with
   !(out_raw->flags & BC_FLAG_VERIFIED)) and returns NULL without
   polluting bc_ccache[]. If not valid bytecode, sets
   out_raw->self = ENC_SYM_NIL and returns NULL. */
static BC_NOINLINE bc_vchunk_t *bc_resolve_chunk(lbm_value fun, const bc_site_t *at,
                                                 bc_chunk_t *out_raw) {
  if (!decode_chunk(fun, out_raw)) {
    out_raw->self = ENC_SYM_NIL;
    return NULL;
  }
  if (!verify_chunk(out_raw, at)) {
    return NULL;
  }
  lbm_uint ix = bc_ccache_ix(fun);
  bc_vchunk_t *slot = &bc_ccache[ix];
  slot->self      = out_raw->self;
  slot->code      = out_raw->code;
  slot->consts    = out_raw->consts;
  slot->nparams    = out_raw->nparams;
  slot->nlocals    = out_raw->nlocals;
  slot->frame_need = (uint8_t)(FRAME_HDR_SIZE + out_raw->max_stack);
  slot->flags      = out_raw->flags;
  bc_ccache_code_data[ix] = out_raw->code_data;
  if (!(slot->flags & BC_FLAG_IS_CONST)) {
    bc_mut_dirty = true;
    bc_safe_buf_data = NULL;
    bc_ram_code_bloom |= bc_bloom_bit(out_raw->code_data);
  }
  return slot;
}

/* True if data is the code array of a cached RAM chunk: the caches are
   then invalidated and the caller has to leave the fast interpreter. */
static BC_COLD bool bc_bufset_check_ram_code(const void *data) {
  if (!(bc_ram_code_bloom & bc_bloom_bit(data))) return false;
  for (lbm_uint i = 0; i < BC_CCACHE_SIZE; i ++) {
    bc_vchunk_t *e = &bc_ccache[i];
    if (e->self != BC_EMPTY_KEY && !(e->flags & BC_FLAG_IS_CONST) &&
        bc_ccache_code_data[i] == (const uint8_t *)data) {
      bc_invalidate_mut();
      return true;
    }
  }
  return false;
}

/****************************************************/
/* Frames & out-of-line call/trap/buf helpers        */

static BC_COLD lbm_uint bc_args_mismatch(eval_context_t *ctx, lbm_value fun,
                                         const bc_chunk_t *c,
                                         lbm_uint base, lbm_uint argc) {
  ctx->K.sp = base + argc;
  if (argc < c->nparams) {
    lbm_set_error_reason((char*)lbm_error_str_num_args);
    lbm_eval_error(ENC_SYM_EERROR, fun);
  }
  bool rest_args = (c->flags & BC_FLAG_REST_ARGS) != 0;
  if (!rest_args || c->nlocals <= c->nparams) return c->nparams;
  lbm_uint n = argc - c->nparams;
#ifdef LBM_ALWAYS_GC
  ctx->r = fun;
  lbm_eval_gc();
#endif
  lbm_value rest = lbm_heap_allocate_list(n);
  if (lbm_is_symbol_merror(rest)) {
    ctx->r = fun;
    lbm_eval_gc();
    rest = lbm_heap_allocate_list(n);
    if (lbm_is_symbol_merror(rest)) lbm_eval_error(rest, fun);
  }
  lbm_value *K = ctx->K.data;
  lbm_value curr = rest;
  for (lbm_uint i = base + c->nparams; i < base + argc; i ++) {
    lbm_set_car(curr, K[i]);
    curr = lbm_cdr(curr);
  }
  K[base + c->nparams] = rest;
  return (lbm_uint)c->nparams + 1u;
}

static BC_NOINLINE lbm_uint push_frame(eval_context_t *ctx, lbm_value fun, const bc_chunk_t *c,
                                       lbm_uint base, lbm_uint argc,
                                       lbm_value ret_pc, lbm_value caller_fp, lbm_value caller_hdr) {
  lbm_uint *K = ctx->K.data;
  lbm_uint first_nil = c->nparams;
  if (BC_UNLIKELY(argc != c->nparams)) first_nil = bc_args_mismatch(ctx, fun, c, base, argc);
  lbm_uint hdr = base + c->nlocals;
  lbm_uint need = hdr + FRAME_HDR_SIZE + ((c->flags & BC_FLAG_VERIFIED) ? c->max_stack : 0u);
  if (BC_UNLIKELY(need >= ctx->K.size)) bc_stack_error(ctx, base + argc);
  for (lbm_uint i = base + first_nil; i < hdr; i ++) K[i] = ENC_SYM_NIL;
  K[hdr + HDR_CHUNK]      = fun;
  K[hdr + HDR_RET_PC]     = ret_pc;
  K[hdr + HDR_CALLER_FP]  = caller_fp;
  K[hdr + HDR_CALLER_HDR] = caller_hdr;
  return hdr + FRAME_HDR_SIZE;
}

BC_ALWAYS_INLINE void zero_locals(lbm_value *p, lbm_value *end) {
  while (p < end) {
    *p++ = ENC_SYM_NIL;
#ifdef __GNUC__
    __asm__ volatile ("" ::: "memory");
#endif
  }
}

BC_ALWAYS_INLINE void move_down_tail(lbm_value *dst, const lbm_value *src, lbm_uint n) {
  if (BC_LIKELY(n == 2u)) {
    dst[0] = src[0];
    dst[1] = src[1];
  } else if (BC_LIKELY(n == 1u)) {
    dst[0] = src[0];
  } else if (BC_LIKELY(n == 3u)) {
    dst[0] = src[0];
    dst[1] = src[1];
    dst[2] = src[2];
  } else {
    for (lbm_uint i = 0; i < n; i ++) {
      dst[i] = src[i];
#ifdef __GNUC__
      __asm__ volatile ("" ::: "memory");
#endif
    }
  }
}

BC_ALWAYS_INLINE void move_down(lbm_value *dst, const lbm_value *src, lbm_uint n) {
  if (BC_LIKELY(n == 1u)) {
    dst[0] = src[0];
  } else if (BC_LIKELY(n == 2u)) {
    dst[0] = src[0];
    dst[1] = src[1];
  } else if (BC_LIKELY(n == 3u)) {
    dst[0] = src[0];
    dst[1] = src[1];
    dst[2] = src[2];
  } else {
    for (lbm_uint i = 0; i < n; i ++) {
      dst[i] = src[i];
#ifdef __GNUC__
      __asm__ volatile ("" ::: "memory");
#endif
    }
  }
}

static BC_NOINLINE lbm_uint push_exit_record(eval_context_t *ctx, lbm_uint sp,
                                             lbm_uint pc, lbm_uint fp, lbm_uint hdr,
                                             lbm_value cont) {
  if (sp + EXIT_RECORD_SIZE >= ctx->K.size) bc_stack_error(ctx, sp);
  lbm_uint *K = ctx->K.data;
  K[sp]     = lbm_enc_u(pc);
  K[sp + 1] = lbm_enc_u(fp);
  K[sp + 2] = lbm_enc_u(hdr);
  K[sp + 3] = cont;
  return sp + EXIT_RECORD_SIZE;
}

/* Reject forged built-in callable symbols (e.g. from u2sym) before
   handing them to eval_cps's unchecked table dispatch. */
static bool bc_callable_sym_valid(lbm_value fun) {
  if (!lbm_is_symbol(fun)) return true;
  lbm_uint s = lbm_dec_sym(fun);
  if (s >= RUNTIME_SYMBOLS_START) return true;
  switch (SYMBOL_KIND(s)) {
  case SYMBOL_KIND_EXTENSION:
    return SYMBOL_IX(s) < lbm_get_max_extensions() &&
           extension_table[SYMBOL_IX(s)].fptr != NULL;
  case SYMBOL_KIND_FUNDAMENTAL:
    return SYMBOL_IX(s) < lbm_num_fundamentals;
  case SYMBOL_KIND_APPFUN:
    return SYMBOL_IX(s) < lbm_eval_num_apply_funs();
  default:
    return true;
  }
}

static BC_COLD void exit_apply(eval_context_t *ctx, lbm_uint base, lbm_uint argc,
                               lbm_value fun, bool resume,
                               lbm_uint pc, lbm_uint fp, lbm_uint hdr) {
  if (BC_UNLIKELY(!bc_callable_sym_valid(fun))) {
    ctx->K.sp = base + argc;
    lbm_eval_error(ENC_SYM_EERROR, fun);
  }
  lbm_uint *K = ctx->K.data;
  lbm_uint shift = 1u + (resume ? EXIT_RECORD_SIZE : 0u);
  if (base + shift + argc >= ctx->K.size) bc_stack_error(ctx, base + argc);
  memmove(&K[base + shift], &K[base], argc * sizeof(lbm_uint));
  lbm_uint at = base;
  if (resume) at = push_exit_record(ctx, base, pc, fp, hdr, LBM_BC_RESUME);
  K[at] = fun;
  ctx->K.sp = at + 1u + argc;
  lbm_eval_apply_stacked(ctx, argc);
}

/* Resolve the chunk of the frame (fp, hdr) for resuming it at pc with
   the operands below sp: after a mutation, on return into the frame and
   when the VM is entered again. NULL: the frame has to run in the
   checked interpreter. */
static BC_NOINLINE const bc_vchunk_t *bc_resolve_frame(eval_context_t *ctx, lbm_value *sp,
                                                       lbm_uint fp, lbm_uint hdr, lbm_uint pc) {
  lbm_uint sp_ix = (lbm_uint)(sp - ctx->K.data);
  if (BC_UNLIKELY(fp > hdr || hdr > sp_ix || sp_ix - hdr < FRAME_HDR_SIZE)) {
    bc_malformed(ctx, sp_ix, ENC_SYM_NIL);
  }
  lbm_value chunk_v = ctx->K.data[hdr + HDR_CHUNK];
  bc_site_t at = { ctx, fp, hdr, pc, sp_ix - (hdr + FRAME_HDR_SIZE) };
  bc_chunk_t raw;
  const bc_vchunk_t *nc = bc_resolve_chunk(chunk_v, &at, &raw);
  if (BC_UNLIKELY(raw.self == ENC_SYM_NIL || raw.nlocals != hdr - fp)) {
    bc_malformed(ctx, sp_ix, chunk_v);
  }
  if (BC_UNLIKELY(!nc || hdr + nc->frame_need >= ctx->K.size)) {
    return NULL;
  }
  return nc;
}

/* Out-of-line helpers for cold opcodes so bc_run_fast stays compact
   and spill-free on Cortex-M4. */
static BC_COLD void bc_exit_unbound_sym(eval_context_t *ctx, lbm_value *sp,
                                        lbm_uint pc, lbm_uint fp, lbm_uint hdr,
                                        lbm_value sym, lbm_value cont) {
  ctx->K.sp = push_exit_record(ctx, (lbm_uint)(sp - ctx->K.data), pc, fp, hdr, cont);
  ctx->curr_exp = sym;
  ctx->curr_env = ENC_SYM_NIL;
  ctx->app_cont = false;
}

static BC_COLD lbm_value *bc_trap_begin_op(eval_context_t *ctx, lbm_value *sp,
                                           lbm_uint target, lbm_uint fp, lbm_uint hdr) {
  ctx->K.sp = push_exit_record(ctx, (lbm_uint)(sp - ctx->K.data), target, fp, hdr, LBM_BC_RESUME);
  lbm_eval_push_trap(ctx);
  return ctx->K.data + ctx->K.sp;
}

static BC_COLD lbm_value *bc_trap_end_op(eval_context_t *ctx, lbm_value *sp, lbm_value chunk_v) {
  if (BC_UNLIKELY(sp[-2] != LBM_EXCEPTION_HANDLER || sp[-5] != LBM_BC_RESUME)) {
    bc_malformed(ctx, (lbm_uint)(sp - ctx->K.data), chunk_v);
  }
  lbm_value r = lbm_eval_end_trap(ctx, sp - 4, sp[-1]);
  if (BC_UNLIKELY(lbm_is_symbol_nil(r))) {
    bc_malformed(ctx, (lbm_uint)(sp - ctx->K.data), chunk_v);
  }
  sp -= 4 + EXIT_RECORD_SIZE;
  *sp++ = r;
  return sp;
}

static BC_COLD void bc_call_appfun_op(eval_context_t *ctx, lbm_value *sp,
                                      lbm_value sym, lbm_uint argc,
                                      lbm_uint ret_pc, lbm_uint fp, lbm_uint hdr) {
  lbm_value *base = sp - argc;
  lbm_uint shift = EXIT_RECORD_SIZE + 1u;
  memmove(base + shift, base, argc * sizeof(lbm_uint));
  push_exit_record(ctx, (lbm_uint)(base - ctx->K.data), ret_pc, fp, hdr, LBM_BC_RESUME);
  base[EXIT_RECORD_SIZE] = sym;
  sp += shift;
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  ctx->curr_env = ENC_SYM_NIL;
  lbm_eval_apply_fun(SYMBOL_IX(lbm_dec_sym(sym)), sp - argc, argc, ctx);
}

/* Fast big-endian unaligned buffer helpers (compile to REV16/REV on Cortex-M4). */
static inline uint16_t bc_rd_u16_be(const uint8_t *d) {
#if defined(__GNUC__) && defined(__BYTE_ORDER__) && (__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__)
  uint16_t u;
  memcpy(&u, d, sizeof(u));
  return __builtin_bswap16(u);
#else
  return (uint16_t)(((uint16_t)d[0] << 8) | d[1]);
#endif
}

static inline uint32_t bc_rd_u32_be(const uint8_t *d) {
#if defined(__GNUC__) && defined(__BYTE_ORDER__) && (__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__)
  uint32_t u;
  memcpy(&u, d, sizeof(u));
  return __builtin_bswap32(u);
#else
  return ((uint32_t)d[0] << 24) | ((uint32_t)d[1] << 16) |
         ((uint32_t)d[2] << 8)  | (uint32_t)d[3];
#endif
}

static inline void bc_wr_u16_be(uint8_t *d, uint16_t v) {
#if defined(__GNUC__) && defined(__BYTE_ORDER__) && (__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__)
  uint16_t u = __builtin_bswap16(v);
  memcpy(d, &u, sizeof(u));
#else
  d[0] = (uint8_t)(v >> 8);
  d[1] = (uint8_t)v;
#endif
}

static inline void bc_wr_u32_be(uint8_t *d, uint32_t v) {
#if defined(__GNUC__) && defined(__BYTE_ORDER__) && (__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__)
  uint32_t u = __builtin_bswap32(v);
  memcpy(d, &u, sizeof(u));
#else
  d[0] = (uint8_t)(v >> 24);
  d[1] = (uint8_t)(v >> 16);
  d[2] = (uint8_t)(v >> 8);
  d[3] = (uint8_t)v;
#endif
}

/* Out-of-line f32 buffer ops: return true on fast-path completion, false to fall back. */
#ifndef LBM64
static BC_COLD void bc_bufget_f32_gc(eval_context_t *ctx, lbm_value *sp, uint32_t bits) {
  float x;
  memcpy(&x, &bits, sizeof(x));
  sp[-2] = bc_enc_f32_gc(ctx, sp, x);
}

/* FCOPY_LOCAL: replace the RAM f32 box in *dp (rooted there) by a fresh
   box with the same bits, so that a value that may escape is never the box
   that FMA_LC_LOCAL/MADD_LOCAL update in place. */
static BC_COLD void bc_fcopy_f32(eval_context_t *ctx, lbm_value *sp, lbm_value *dp) {
  float x = bc_dec_f32(*dp);
  *dp = bc_enc_f32_fast(ctx, sp, x);
}
#endif

/* Returns: 0 = fallback to call_global, 1 = done, 2 = done & invalidated RAM code. */
static BC_NOINLINE int bc_bufset_f32_try(lbm_value *sp) {
  lbm_value *a = sp - 3;
  lbm_array_header_t *arr = bc_dec_array_rw(a[0]);
  if (BC_LIKELY(arr && BC_IS_I(a[1]))) {
    lbm_int idx = lbm_dec_i(a[1]);
    if (BC_LIKELY(idx >= 0 && (lbm_uint)idx + 4u <= arr->size)) {
      uint32_t bits;
      lbm_value fv = a[2];
      if (BC_LIKELY(BC_IS_F32(fv))) {
#ifndef LBM64
        if (BC_LIKELY((fv & LBM_PTR_TO_CONSTANT_BIT) == 0u)) {
          bits = (uint32_t)lbm_heap_state.heap[lbm_dec_ptr(fv)].car;
        } else {
          bits = bc_dec_f32_bits(fv);
        }
#else
        bits = bc_dec_f32_bits(fv);
#endif
      } else if (BC_IS_I(fv)) {
        float fx = (float)lbm_dec_i(fv);
        memcpy(&bits, &fx, sizeof(bits));
      } else {
        return 0;
      }
      uint32_t ax = bits & 0x7FFFFFFFu;
      if (ax == 0u) {
        bits = 0u;
      } else if (BC_UNLIKELY(ax < BC_F32_BUFSET_MIN_BITS || ax >= 0x7F800000u)) {
        return 0;
      }
      uint8_t *data = (uint8_t *)arr->data;
      bc_wr_u32_be(data + idx, bits);
      a[0] = ENC_SYM_TRUE;
      if (BC_UNLIKELY(bc_ram_code_bloom != 0u && data != bc_safe_buf_data)) {
        if (bc_bufset_check_ram_code(data)) return 2;
        bc_safe_buf_data = data;
      }
      return 1;
    }
  }
  return 0;
}

#ifndef LBM64
static BC_COLD bool bc_bufget_f32_i_gc(eval_context_t *ctx, lbm_value *sp, uint32_t bits) {
  float x;
  memcpy(&x, &bits, sizeof(x));
  sp[0] = bc_enc_f32_gc(ctx, sp, x);
  return true;
}
#endif

static BC_NOINLINE bool bc_bufget_f32_i_try(eval_context_t *ctx, lbm_value *sp,
                                            lbm_value buf_v, lbm_uint off) {
  lbm_array_header_t *arr = bc_dec_array_r(buf_v);
  if (BC_LIKELY(arr && off + 4u <= arr->size)) {
    uint32_t bits = bc_rd_u32_be((const uint8_t *)arr->data + off);
    uint32_t e = (bits >> 23) & 0xFFu;
    if (BC_LIKELY(!((e == 0u && (bits << 1) != 0u) || e == 255u))) {
#ifndef LBM64
#ifndef LBM_ALWAYS_GC
      lbm_value cell = lbm_heap_state.freelist;
      if (BC_LIKELY(cell != ENC_SYM_NIL)) {
        lbm_cons_t *p = &lbm_heap_state.heap[lbm_dec_ptr(cell)];
        lbm_heap_state.freelist = p->cdr;
        lbm_heap_state.num_free--;
        p->car = bits;
        p->cdr = ENC_SYM_RAW_F_TYPE;
        sp[0] = cell ^ (LBM_TYPE_CONS ^ LBM_TYPE_FLOAT);
        return true;
      }
#endif
      return bc_bufget_f32_i_gc(ctx, sp, bits);
#else
      (void)ctx;
      sp[0] = ((lbm_uint)bits << LBM_VAL_SHIFT) | LBM_TYPE_FLOAT;
      return true;
#endif
    }
  }
  return false;
}

static BC_NOINLINE int bc_bufset_f32_i_try(lbm_value buf_v, lbm_uint off, lbm_value fv) {
  lbm_array_header_t *arr = bc_dec_array_rw(buf_v);
  if (BC_LIKELY(arr && off + 4u <= arr->size)) {
    uint32_t bits;
    if (BC_LIKELY(BC_IS_F32(fv))) {
#ifndef LBM64
      if (BC_LIKELY((fv & LBM_PTR_TO_CONSTANT_BIT) == 0u)) {
        bits = (uint32_t)lbm_heap_state.heap[lbm_dec_ptr(fv)].car;
      } else {
        bits = bc_dec_f32_bits(fv);
      }
#else
      bits = bc_dec_f32_bits(fv);
#endif
    } else if (BC_IS_I(fv)) {
      float fx = (float)lbm_dec_i(fv);
      memcpy(&bits, &fx, sizeof(bits));
    } else {
      return 0;
    }
    uint32_t ax = bits & 0x7FFFFFFFu;
    if (ax == 0u) {
      bits = 0u;
    } else if (BC_UNLIKELY(ax < BC_F32_BUFSET_MIN_BITS || ax >= 0x7F800000u)) {
      return 0;
    }
    uint8_t *data = (uint8_t *)arr->data;
    bc_wr_u32_be(data + off, bits);
    if (BC_UNLIKELY(bc_ram_code_bloom != 0u && data != bc_safe_buf_data)) {
      if (bc_bufset_check_ram_code(data)) return 2;
      bc_safe_buf_data = data;
    }
    return 1;
  }
  return 0;
}

/* Forward declaration of checked fallback interpreter. */
static BC_NOINLINE BC_OPT_SIZE void bc_run_checked(eval_context_t *ctx,
                                                   lbm_uint fp0, lbm_uint hdr0, lbm_uint pc0);

/* Cold VM-state transition helpers: keeping all cold paths out of
   bc_run_fast shrinks the hot loop to ~3 KB and lets Cortex-M4 keep
   all hot VM registers live in r4..r11 with zero stack spills. */
typedef struct {
  lbm_value         *sp;
  lbm_value         *L;
  const bc_vchunk_t *c;
  const uint8_t     *ip;
  int32_t            budget;
  uint32_t           ram_reverify;
} bc_state_t;

static BC_NOINLINE lbm_uint push_frame_v(eval_context_t *ctx, lbm_value fun, const bc_vchunk_t *vc,
                                         lbm_uint base, lbm_uint argc,
                                         lbm_value ret_pc, lbm_value caller_fp, lbm_value caller_hdr) {
  bc_chunk_t tmp;
  tmp.nparams   = vc->nparams;
  tmp.nlocals   = vc->nlocals;
  tmp.max_stack = (uint16_t)(vc->frame_need - FRAME_HDR_SIZE);
  tmp.flags     = vc->flags;
  return push_frame(ctx, fun, &tmp, base, argc, ret_pc, caller_fp, caller_hdr);
}

/* Resolve fun for a call or tail call out of the frame of st. Not for
   the chunk of that frame itself, which is st->c. */
static BC_NOINLINE const bc_vchunk_t *bc_resolve_callee(const eval_context_t *ctx,
                                                        const bc_state_t *st,
                                                        lbm_value fun, bc_chunk_t *out_raw) {
  lbm_uint fp = (lbm_uint)(st->L - ctx->K.data);
  bc_site_t at = { ctx, fp, fp + st->c->nlocals, BC_PC_NONE, 0 };
  return bc_resolve_chunk(fun, &at, out_raw);
}

static BC_NOINLINE bool bc_reload_mut_state(eval_context_t *ctx, bc_state_t *st) {
  if (!(st->c->flags & BC_FLAG_IS_CONST)) {
    lbm_uint cur_pc  = (lbm_uint)(st->ip - st->c->code);
    lbm_uint cur_fp  = (lbm_uint)(st->L - ctx->K.data);
    lbm_uint cur_hdr = cur_fp + st->c->nlocals;
    if (BC_UNLIKELY(++st->ram_reverify >= 4u)) {
      ctx->K.sp = (lbm_uint)(st->sp - ctx->K.data);
      bc_run_checked(ctx, cur_fp, cur_hdr, cur_pc);
      return false;
    }
    const bc_vchunk_t *nc = bc_resolve_frame(ctx, st->sp, cur_fp, cur_hdr, cur_pc);
    if (BC_UNLIKELY(!nc)) {
      ctx->K.sp = (lbm_uint)(st->sp - ctx->K.data);
      bc_run_checked(ctx, cur_fp, cur_hdr, cur_pc);
      return false;
    }
    st->c  = nc;
    st->ip = nc->code + cur_pc;
  }
  return true;
}

static BC_COLD bool bc_get_global_miss(eval_context_t *ctx, bc_state_t *st, lbm_value sym) {
  if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) {
    *st->sp++ = sym;
    return true;
  }
  lbm_cons_t *pair = bc_gcache_fill(sym);
  if (BC_LIKELY(pair != NULL)) {
    *st->sp++ = pair->cdr;
    return true;
  }
  lbm_uint fp = (lbm_uint)(st->L - ctx->K.data);
  bc_exit_unbound_sym(ctx, st->sp, (lbm_uint)(st->ip - st->c->code),
                      fp, fp + st->c->nlocals, sym, LBM_BC_RESUME);
  return false;
}

static BC_COLD void bc_setq_global_miss(eval_context_t *ctx, lbm_value *sp, lbm_value sym) {
  lbm_cons_t *pair = bc_gcache_fill(sym);
  if (BC_UNLIKELY(pair == NULL)) bc_unbound_error(ctx, sp, sym);
  pair->cdr = sp[-1];
}

static BC_NOINLINE bool bc_call_fund_op(eval_context_t *ctx, bc_state_t *st,
                                        lbm_value sym, lbm_uint argc) {
  lbm_uint ix = SYMBOL_IX(lbm_dec_sym(sym));
  ctx->K.sp = (lbm_uint)(st->sp - ctx->K.data);
  lbm_value res = call_with_gc(fundamental_table[ix], st->sp - argc, argc, sym);
  st->sp -= argc;
  *st->sp++ = res;
  if (BC_UNLIKELY(!fundamental_is_pure(ix, argc))) {
    bc_invalidate_mut();
    return bc_reload_mut_state(ctx, st);
  }
  return true;
}

static BC_NOINLINE bool bc_call_ext_op(eval_context_t *ctx, bc_state_t *st,
                                       lbm_value sym, lbm_uint argc) {
  lbm_uint ix = SYMBOL_IX(lbm_dec_sym(sym));
  extension_fptr ext_f = extension_table[ix].fptr;
  lbm_value *sp = st->sp;
  lbm_value *args = sp - argc;
#ifndef LBM_ALWAYS_GC
  if (BC_LIKELY(lbm_extension_is_pure(ix))) {
    lbm_value res = ext_f(args, argc);
    if (BC_UNLIKELY(lbm_is_error(res))) {
      ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
      if (lbm_is_symbol_merror(res)) {
        lbm_eval_gc();
        res = ext_f(args, argc);
      }
      if (lbm_is_error(res)) {
        lbm_eval_error(res, sym);
      }
    }
    args[0] = res;
    st->sp = args + 1;
    return true;
  }
#endif
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  lbm_value res = call_with_gc(ext_f, args, argc, sym);
  st->sp = args;
  if (BC_UNLIKELY(lbm_eval_handle_blocking_extension())) {
    lbm_uint fp = (lbm_uint)(st->L - ctx->K.data);
    ctx->K.sp = push_exit_record(ctx, (lbm_uint)(args - ctx->K.data),
                                 (lbm_uint)(st->ip - st->c->code),
                                 fp, fp + st->c->nlocals, LBM_BC_RESUME);
    return false;
  }
  *st->sp++ = res;
  if (BC_LIKELY(lbm_extension_is_pure(ix))) return true;
  bc_invalidate_mut();
  return bc_reload_mut_state(ctx, st);
}

static BC_COLD bool bc_bufget_i_slow(eval_context_t *ctx, bc_state_t *st,
                                     lbm_uint ci, lbm_uint buf_slot, lbm_uint off) {
  st->sp[0] = st->L[buf_slot];
  st->sp[1] = lbm_enc_i((lbm_int)off);
  st->sp += 2;
  return bc_call_ext_op(ctx, st, st->c->consts[ci], 2u);
}

static BC_COLD bool bc_bufset_i_slow(eval_context_t *ctx, bc_state_t *st,
                                     lbm_uint ci, lbm_uint buf_slot, lbm_uint off) {
  lbm_value val = st->sp[-1];
  st->sp[-1] = st->L[buf_slot];
  st->sp[0]  = lbm_enc_i((lbm_int)off);
  st->sp[1]  = val;
  st->sp += 2;
  return bc_call_ext_op(ctx, st, st->c->consts[ci], 3u);
}

static BC_NOINLINE bool bc_call_global_slow(eval_context_t *ctx, bc_state_t *st,
                                            lbm_uint ci, lbm_uint argc) {
  lbm_value sym = st->c->consts[ci];
  lbm_uint s = lbm_dec_sym(sym);
  if (s < RUNTIME_SYMBOLS_START &&
      SYMBOL_KIND(s) == SYMBOL_KIND_EXTENSION &&
      SYMBOL_IX(s) < lbm_get_max_extensions() &&
      extension_table[SYMBOL_IX(s)].fptr) {
    return bc_call_ext_op(ctx, st, sym, argc);
  }
  lbm_uint ret_pc   = (lbm_uint)(st->ip - st->c->code);
  lbm_uint instr_pc = ret_pc - 3u;
  lbm_uint caller_fp  = (lbm_uint)(st->L - ctx->K.data);
  lbm_uint caller_hdr = caller_fp + st->c->nlocals;
  lbm_value fun;
  if (s < RUNTIME_SYMBOLS_START) {
    fun = sym;
  } else {
    lbm_cons_t *pair = bc_gcache_get(sym);
    if (BC_UNLIKELY(pair == NULL)) {
      bc_exit_unbound_sym(ctx, st->sp, instr_pc, caller_fp, caller_hdr, sym, LBM_BC_CONTINUE);
      return false;
    }
    fun = pair->cdr;
  }

  bc_chunk_t raw;
  raw.self = ENC_SYM_NIL;
  const bc_vchunk_t *vc = (fun == st->c->self) ? st->c : bc_ccache_lookup_hit(fun);
  if (!vc) vc = bc_resolve_callee(ctx, st, fun, &raw);
  if (BC_LIKELY(vc != NULL || raw.self != ENC_SYM_NIL)) {
    if (BC_UNLIKELY(--st->budget == 0)) {
      if (BC_LIKELY(lbm_eval_quota_remaining())) {
        st->budget = LBM_BC_BURST;
      } else {
        ctx->K.sp = push_exit_record(ctx, (lbm_uint)(st->sp - ctx->K.data),
                                     instr_pc, caller_fp, caller_hdr, LBM_BC_CONTINUE);
        ctx->app_cont = true;
        return false;
      }
    }
    lbm_uint b = (lbm_uint)((st->sp - argc) - ctx->K.data);
    if (BC_LIKELY(vc != NULL)) {
      if (s >= RUNTIME_SYMBOLS_START) {
        bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
        if (ge->sym == sym) ge->vc = vc;
      }
      lbm_uint nsp = push_frame_v(ctx, fun, vc, b, argc,
                                  lbm_enc_u(ret_pc), lbm_enc_u(caller_fp), lbm_enc_u(caller_hdr));
      st->L  = ctx->K.data + b;
      st->sp = ctx->K.data + nsp;
      st->c  = vc;
      st->ip = vc->code;
      return true;
    }
    lbm_uint nsp = push_frame(ctx, fun, &raw, b, argc,
                              lbm_enc_u(ret_pc), lbm_enc_u(caller_fp), lbm_enc_u(caller_hdr));
    ctx->K.sp = nsp;
    bc_run_checked(ctx, b, b + raw.nlocals, 0);
    return false;
  }
  exit_apply(ctx, (lbm_uint)((st->sp - argc) - ctx->K.data), argc, fun, true,
             ret_pc, caller_fp, caller_hdr);
  return false;
}

static BC_COLD bool bc_call_slow(eval_context_t *ctx, bc_state_t *st,
                                 lbm_uint argc) {
  lbm_uint ret_pc     = (lbm_uint)(st->ip - st->c->code);
  lbm_uint instr_pc   = ret_pc - 2u;
  lbm_uint caller_fp  = (lbm_uint)(st->L - ctx->K.data);
  lbm_uint caller_hdr = caller_fp + st->c->nlocals;
  lbm_value *base = st->sp - argc;
  lbm_value fun   = base[-1];
  bc_chunk_t raw;
  raw.self = ENC_SYM_NIL;
  const bc_vchunk_t *vc = (fun == st->c->self) ? st->c : bc_ccache_lookup_hit(fun);
  if (!vc) vc = bc_resolve_callee(ctx, st, fun, &raw);
  if (BC_LIKELY(vc != NULL || raw.self != ENC_SYM_NIL)) {
    if (BC_UNLIKELY(--st->budget == 0)) {
      if (BC_LIKELY(lbm_eval_quota_remaining())) {
        st->budget = LBM_BC_BURST;
      } else {
        ctx->K.sp = push_exit_record(ctx, (lbm_uint)(st->sp - ctx->K.data),
                                     instr_pc, caller_fp, caller_hdr, LBM_BC_CONTINUE);
        ctx->app_cont = true;
        return false;
      }
    }
    move_down(base - 1, base, argc);
    base--;
    lbm_uint b = (lbm_uint)(base - ctx->K.data);
    if (BC_LIKELY(vc != NULL)) {
      lbm_uint nsp = push_frame_v(ctx, fun, vc, b, argc,
                                  lbm_enc_u(ret_pc), lbm_enc_u(caller_fp), lbm_enc_u(caller_hdr));
      st->L  = ctx->K.data + b;
      st->sp = ctx->K.data + nsp;
      st->c  = vc;
      st->ip = vc->code;
      return true;
    }
    lbm_uint nsp = push_frame(ctx, fun, &raw, b, argc,
                              lbm_enc_u(ret_pc), lbm_enc_u(caller_fp), lbm_enc_u(caller_hdr));
    ctx->K.sp = nsp;
    bc_run_checked(ctx, b, b + raw.nlocals, 0);
    return false;
  }
  move_down(base - 1, base, argc);
  base--;
  exit_apply(ctx, (lbm_uint)(base - ctx->K.data), argc, fun, true,
             ret_pc, caller_fp, caller_hdr);
  return false;
}

static BC_COLD bool bc_tail_call_finish(eval_context_t *ctx, bc_state_t *st,
                                        lbm_value fun, lbm_uint argc) {
  lbm_value *hptr      = st->L + st->c->nlocals;
  lbm_value ret_pc     = hptr[HDR_RET_PC];
  lbm_value caller_fp  = hptr[HDR_CALLER_FP];
  lbm_value caller_hdr = hptr[HDR_CALLER_HDR];
  bc_chunk_t raw;
  raw.self = ENC_SYM_NIL;
  /* Resolved while the frame header is in place: the arguments may be
     moved over it. */
  const bc_vchunk_t *vc = (fun == st->c->self) ? st->c : bc_ccache_lookup_hit(fun);
  if (!vc) vc = bc_resolve_callee(ctx, st, fun, &raw);
  move_down(st->L, st->sp - argc, argc);
  lbm_uint f = (lbm_uint)(st->L - ctx->K.data);
  if (BC_LIKELY(vc != NULL)) {
    lbm_uint nsp = push_frame_v(ctx, fun, vc, f, argc, ret_pc, caller_fp, caller_hdr);
    st->sp = ctx->K.data + nsp;
    st->c  = vc;
    st->ip = vc->code;
    if (BC_UNLIKELY(--st->budget == 0)) {
      if (BC_LIKELY(lbm_eval_quota_remaining())) {
        st->budget = LBM_BC_BURST;
      } else {
        ctx->K.sp = push_exit_record(ctx, nsp, 0, f, f + vc->nlocals, LBM_BC_CONTINUE);
        ctx->app_cont = true;
        return false;
      }
    }
    return true;
  }
  if (raw.self != ENC_SYM_NIL) {
    lbm_uint nsp = push_frame(ctx, fun, &raw, f, argc, ret_pc, caller_fp, caller_hdr);
    ctx->K.sp = nsp;
    bc_run_checked(ctx, f, f + raw.nlocals, 0);
    return false;
  }
  if (lbm_is_symbol_nil(caller_hdr)) {
    exit_apply(ctx, f, argc, fun, false, 0, 0, 0);
  } else {
    exit_apply(ctx, f, argc, fun, true,
               lbm_dec_u(ret_pc), lbm_dec_u(caller_fp), lbm_dec_u(caller_hdr));
  }
  return false;
}

static BC_COLD bool bc_tail_call_global_slow(eval_context_t *ctx, bc_state_t *st,
                                             lbm_uint ci, lbm_uint argc) {
  lbm_uint instr_pc = (lbm_uint)(st->ip - st->c->code) - 3u;
  lbm_value sym = st->c->consts[ci];
  lbm_value fun;
  if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) {
    fun = sym;
  } else {
    lbm_cons_t *pair = bc_gcache_get(sym);
    if (BC_UNLIKELY(pair == NULL)) {
      lbm_uint fp = (lbm_uint)(st->L - ctx->K.data);
      bc_exit_unbound_sym(ctx, st->sp, instr_pc, fp, fp + st->c->nlocals, sym, LBM_BC_CONTINUE);
      return false;
    }
    fun = pair->cdr;
  }
  bool ok = bc_tail_call_finish(ctx, st, fun, argc);
  if (ok && lbm_dec_sym(sym) >= RUNTIME_SYMBOLS_START) {
    bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
    if (ge->sym == sym) ge->vc = st->c;
  }
  return ok;
}

static BC_COLD bool bc_return_slow(eval_context_t *ctx, bc_state_t *st) {
  lbm_value r = st->sp[-1];
  lbm_value *hptr = st->L + st->c->nlocals;
  lbm_value caller_hdr = hptr[HDR_CALLER_HDR];
  if (lbm_is_symbol_nil(caller_hdr)) {
    ctx->K.sp = (lbm_uint)(st->L - ctx->K.data);
    ctx->r = r;
    ctx->app_cont = true;
    return false;
  }
  lbm_uint ret_pc = lbm_dec_u(hptr[HDR_RET_PC]);
  lbm_uint c_fp   = lbm_dec_u(hptr[HDR_CALLER_FP]);
  lbm_uint c_hdr  = lbm_dec_u(caller_hdr);
  st->sp = st->L;
  *st->sp++ = r;
  lbm_value *K = ctx->K.data;
  st->L = K + c_fp;
  const bc_vchunk_t *nc = bc_resolve_frame(ctx, st->sp, c_fp, c_hdr, ret_pc);
  if (BC_LIKELY(nc != NULL)) {
    st->c  = nc;
    st->ip = nc->code + ret_pc;
    return true;
  }
  ctx->K.sp = (lbm_uint)(st->sp - K);
  bc_run_checked(ctx, c_fp, c_hdr, ret_pc);
  return false;
}

/****************************************************/
/* Fast VM loop for verified chunks                  */

#if defined(__GNUC__) && !defined(LBM_BC_NO_THREADED_DISPATCH)
#define BC_THREADED
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
#pragma GCC diagnostic ignored "-Woverride-init"
#endif

#define BC_OPCODES \
  BC_OP(LBM_BC_PUSH_NIL) \
  BC_OP(LBM_BC_PUSH_T) \
  BC_OP(LBM_BC_PUSH_I8) \
  BC_OP(LBM_BC_PUSH_CONST) \
  BC_OP(LBM_BC_PUSH_CONST_W) \
  BC_OP(LBM_BC_POP) \
  BC_OP(LBM_BC_DUP) \
  BC_OP(LBM_BC_SLIDE) \
  BC_OP(LBM_BC_BAND_C) \
  BC_OP(LBM_BC_ADD_LLC) \
  BC_OP(LBM_BC_SUB_LCL) \
  BC_OP(LBM_BC_PUSH_MUL_LC) \
  BC_OP(LBM_BC_PUSH_SUB_LC) \
  BC_OP(LBM_BC_ADD_TO_LOCAL) \
  BC_OP(LBM_BC_MADD_LC) \
  BC_OP(LBM_BC_GET_LOCAL) \
  BC_OP(LBM_BC_SET_LOCAL) \
  BC_OP(LBM_BC_TEE_LOCAL) \
  BC_OP(LBM_BC_PUSH_ADD_LL) \
  BC_OP(LBM_BC_PUSH_SUB_LL) \
  BC_OP(LBM_BC_GET_GLOBAL) \
  BC_OP(LBM_BC_SETQ_GLOBAL) \
  BC_OP(LBM_BC_DEFINE_GLOBAL) \
  BC_OP(LBM_BC_SETQ_GLOBAL_POP) \
  BC_OP(LBM_BC_BUFGET_U8_I) \
  BC_OP(LBM_BC_BUFGET_U16_I) \
  BC_OP(LBM_BC_BUFGET_I16_I) \
  BC_OP(LBM_BC_BUFGET_F32_I) \
  BC_OP(LBM_BC_BUFSET_8_I) \
  BC_OP(LBM_BC_BUFSET_16_I) \
  BC_OP(LBM_BC_BUFSET_F32_I) \
  BC_OP(LBM_BC_JMP) \
  BC_OP(LBM_BC_JMP_NIL) \
  BC_OP(LBM_BC_JMP_NIL_KEEP) \
  BC_OP(LBM_BC_JMP_NNIL_KEEP) \
  BC_OP(LBM_BC_TRAP_BEGIN) \
  BC_OP(LBM_BC_TRAP_END) \
  BC_OP(LBM_BC_ATOMIC_BEGIN) \
  BC_OP(LBM_BC_ATOMIC_END) \
  BC_OP(LBM_BC_JMP_LOCAL_NIL) \
  BC_OP(LBM_BC_JMP_LOCAL_NNIL) \
  BC_OP(LBM_BC_UNCONS_JMP) \
  BC_OP(LBM_BC_JNLT) \
  BC_OP(LBM_BC_JNGT) \
  BC_OP(LBM_BC_JNLE) \
  BC_OP(LBM_BC_JNGE) \
  BC_OP(LBM_BC_JNEQ) \
  BC_OP(LBM_BC_CALL_FUND) \
  BC_OP(LBM_BC_CALL_EXT) \
  BC_OP(LBM_BC_CALL_APPFUN) \
  BC_OP(LBM_BC_CALL_GLOBAL) \
  BC_OP(LBM_BC_TAIL_CALL_GLOBAL) \
  BC_OP(LBM_BC_CALL) \
  BC_OP(LBM_BC_TAIL_CALL) \
  BC_OP(LBM_BC_RETURN) \
  BC_OP(LBM_BC_LINCOMB_LCLC) \
  BC_OP(LBM_BC_ADD_JLT_LLL) \
  BC_OP(LBM_BC_MUL_I8) \
  BC_OP(LBM_BC_PUSH_MADD_LLL) \
  BC_OP(LBM_BC_FBOX_LOCAL) \
  BC_OP(LBM_BC_FMA_LC_LOCAL) \
  BC_OP(LBM_BC_MADD_LOCAL) \
  BC_OP(LBM_BC_FCOPY_LOCAL) \
  BC_OP(LBM_BC_ADD) \
  BC_OP(LBM_BC_SUB) \
  BC_OP(LBM_BC_MUL) \
  BC_OP(LBM_BC_NUM_EQ) \
  BC_OP(LBM_BC_LT) \
  BC_OP(LBM_BC_GT) \
  BC_OP(LBM_BC_LE) \
  BC_OP(LBM_BC_GE) \
  BC_OP(LBM_BC_EQ) \
  BC_OP(LBM_BC_DIV) \
  BC_OP(LBM_BC_MOD) \
  BC_OP(LBM_BC_NOT) \
  BC_OP(LBM_BC_CAR) \
  BC_OP(LBM_BC_CDR) \
  BC_OP(LBM_BC_CONS) \
  BC_OP(LBM_BC_ADD_I8) \
  BC_OP(LBM_BC_MOV_LOCAL) \
  BC_OP(LBM_BC_ADDI_LOCAL) \
  BC_OP(LBM_BC_SUBI_LOCAL) \
  BC_OP(LBM_BC_SUB_I8) \
  BC_OP(LBM_BC_PUSH_ADDI) \
  BC_OP(LBM_BC_PUSH_SUBI) \
  BC_OP(LBM_BC_PUSH_MULI) \
  BC_OP(LBM_BC_ADD_LLL) \
  BC_OP(LBM_BC_JNLT_LI) \
  BC_OP(LBM_BC_JNGT_LI) \
  BC_OP(LBM_BC_JNLE_LI) \
  BC_OP(LBM_BC_JNGE_LI) \
  BC_OP(LBM_BC_JNEQ_LI) \
  BC_OP(LBM_BC_SUB_LLL) \
  BC_OP(LBM_BC_MADD) \
  BC_OP(LBM_BC_MSUB) \
  BC_OP(LBM_BC_JNLT_LL) \
  BC_OP(LBM_BC_JNGT_LL) \
  BC_OP(LBM_BC_JNLE_LL) \
  BC_OP(LBM_BC_JNGE_LL) \
  BC_OP(LBM_BC_JNEQ_LL) \
  BC_OP(LBM_BC_JNLT_LC) \
  BC_OP(LBM_BC_JNGT_LC) \
  BC_OP(LBM_BC_JNLE_LC) \
  BC_OP(LBM_BC_JNGE_LC) \
  BC_OP(LBM_BC_MADD_LLL) \
  BC_OP(LBM_BC_MOV_LC) \
  BC_OP(LBM_BC_MOV_LI) \
  BC_OP(LBM_BC_ADDI_JLT_LL) \
  BC_OP(LBM_BC_ADDI_JLE_LL) \
  BC_OP(LBM_BC_ADDI_JLT_LI) \
  BC_OP(LBM_BC_ADDI_JLT_LC) \
  BC_OP(LBM_BC_SHL) \
  BC_OP(LBM_BC_SHR) \
  BC_OP(LBM_BC_BAND) \
  BC_OP(LBM_BC_BOR) \
  BC_OP(LBM_BC_BXOR) \
  BC_OP(LBM_BC_BNOT) \
  BC_OP(LBM_BC_PUSH_SHLI) \
  BC_OP(LBM_BC_PUSH_SHRI) \
  BC_OP(LBM_BC_BUFGET_U8) \
  BC_OP(LBM_BC_BUFGET_I8) \
  BC_OP(LBM_BC_BUFGET_U16) \
  BC_OP(LBM_BC_BUFGET_I16) \
  BC_OP(LBM_BC_BUFSET_8) \
  BC_OP(LBM_BC_BUFSET_16) \
  BC_OP(LBM_BC_BUFGET_F32) \
  BC_OP(LBM_BC_BUFSET_F32)

static BC_OPT_VM void bc_run_fast(eval_context_t *ctx, const bc_vchunk_t *c,
                                  lbm_uint fp0, lbm_uint pc0) {
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#endif
  lbm_value * const K_base = ctx->K.data;
  lbm_value * const K_end  = K_base + ctx->K.size;
  lbm_value *sp            = K_base + ctx->K.sp;
  lbm_value *L             = K_base + fp0;
  const uint8_t *ip        = c->code + pc0;
  const lbm_value *consts  = c->consts;
  int32_t budget           = LBM_BC_BURST;
  lbm_cons_t * const heap_ram = lbm_heap_state.heap;
  (void)heap_ram;
  bc_state_t st;
  st.ram_reverify          = 0;

#ifdef BC_THREADED
#ifdef LBM_BC_USE_CCM_DISPATCH
  /* Keep dispatch table in Flash .rodata and copy once into CCM (.ram4_clear)
     so dispatch loads hit 0-wait-state private CCM instead of contended SRAM1
     or the small STM32 Flash D-cache. */
  static const void *const dispatch_tbl_rom[LBM_BC_NUM_OPCODES] = {
    [0 ... (LBM_BC_NUM_OPCODES - 1)] = &&lbl_bc_bad_op,
#define BC_OP(name) [name] = &&lbl_##name,
    BC_OPCODES
#undef BC_OP
  };
  static LBM_BC_FAST_BSS const void *dispatch_tbl_ccm[LBM_BC_NUM_OPCODES];
  if (BC_UNLIKELY(dispatch_tbl_ccm[0] == NULL)) {
    memcpy((void *)dispatch_tbl_ccm, dispatch_tbl_rom, sizeof(dispatch_tbl_rom));
  }
  const void *const *disp = dispatch_tbl_ccm;
#else
  /* Placed in writable .data (not .rodata) so dispatch loads hit
     zero-wait-state SRAM instead of thrashing the tiny Flash D-cache. */
  static const void *dispatch_tbl[LBM_BC_NUM_OPCODES] = {
    [0 ... (LBM_BC_NUM_OPCODES - 1)] = &&lbl_bc_bad_op,
#define BC_OP(name) [name] = &&lbl_##name,
    BC_OPCODES
#undef BC_OP
  };
  const void *const *disp = dispatch_tbl;
#endif
  __asm__ ("" : "+r"(disp));
#if defined(__arm__) && defined(__GNUC__) && !defined(__clang__)
/* Keep ip and sp in low callee-saved registers (r4..r7) so byte-fetch and
   stack adjustments stay 16-bit Thumb instructions, while holding L, budget,
   c, and consts in registers with zero spills. */
#define BC_LIVE_REGS() __asm__ volatile ("" : : "l"(ip), "l"(sp), "r"(L), "r"(budget), "r"(c), "r"(consts))
#else
#define BC_LIVE_REGS() ((void)0)
#endif
#define CASE(name)  case name: lbl_##name:
#define NEXT        do { BC_LIVE_REGS(); goto *disp[*ip++]; } while (0)
#define NEXT_ADV(n) do { BC_LIVE_REGS(); uint8_t nop_ = ip[(n)]; ip += (n) + 1u; goto *disp[nop_]; } while (0)
#if !defined(__clang__)
#define COLD_NEXT   goto do_next
#else
#define COLD_NEXT   NEXT
#endif
#else
#define CASE(name)  case name:
#define NEXT        goto do_next
#define NEXT_ADV(n) do { ip += (n); goto do_next; } while (0)
#define COLD_NEXT   goto do_next
#endif

#define IX(p)       ((lbm_uint)((p) - K_base))
#define FP_IX       IX(L)
#define HDR_PTR     (L + c->nlocals)
#define HDR_IX      (FP_IX + (lbm_uint)c->nlocals)
#define PC()        ((lbm_uint)(ip - c->code))
#define SYNC()      (ctx->K.sp = IX(sp))
#ifndef LBM64
_Static_assert(sizeof(lbm_value) == 4u && LBM_VAL_SHIFT == 4u, "BC_ENC_FP 32-bit shift mismatch");
#define BC_ENC_FP(L_, K_)       ((((lbm_uint)((uintptr_t)(L_) - (uintptr_t)(K_))) << 2) | LBM_TYPE_U)
#else
_Static_assert(sizeof(lbm_value) == 8u && LBM_VAL_SHIFT == 8u, "BC_ENC_FP 64-bit shift mismatch");
#define BC_ENC_FP(L_, K_)       ((((lbm_uint)((uintptr_t)(L_) - (uintptr_t)(K_))) << 5) | LBM_TYPE_U)
#endif
#define BC_ENC_HDR(efp_, nloc_) ((efp_) + ((lbm_uint)(nloc_) << LBM_VAL_SHIFT))
#if defined(__GNUC__) && !defined(__clang__)
#define BC_IP_BARRIER(p_)       __asm__ ("" : "+r"(p_))
#else
#define BC_IP_BARRIER(p_)       ((void)0)
#endif
#define RD_U8()     (*ip++)
#define RD_I8()     ((int8_t)*ip++)
#define RD_U16()    (ip += 2, (lbm_uint)ip[-2] | ((lbm_uint)ip[-1] << 8))
#define RD_I16()    ((int16_t)RD_U16())

#define PACK_ST()   do { st.sp = sp; st.L = L; st.c = c; st.ip = ip; st.budget = budget; } while (0)
#define UNPACK_ST() do { sp = st.sp; L = st.L; c = st.c; consts = c->consts; ip = st.ip; budget = st.budget; } while (0)

#define TICK_BUDGET()                                           \
  do {                                                          \
    if (BC_UNLIKELY(--budget == 0)) goto do_budget_check;       \
  } while (0)

#define JUMP_OFF(off_)                                          \
  do {                                                          \
    int32_t o_ = (off_);                                        \
    ip += o_;                                                   \
    if (o_ < 0) TICK_BUDGET();                                  \
  } while (0)

#define JUMP_OFF_BACK(off_)                                     \
  do {                                                          \
    ip += (off_);                                               \
    TICK_BUDGET();                                              \
  } while (0)

#ifdef BC_THREADED
#if !defined(__clang__)
do_next:
#endif
  NEXT;
#endif

  for (;;) {
#ifndef BC_THREADED
  do_next:;
#endif
    uint8_t op = *ip++;
    switch (op) {

      /* ============================================================ */
      /* Tier 1: Ultra-hot core loop, local/stack ops, arithmetic,    */
      /* and branches grouped contiguously for Flash I-cache locality */

    CASE(LBM_BC_GET_LOCAL)    { lbm_uint s = ip[0]; *sp++ = L[s]; NEXT_ADV(1); }
    CASE(LBM_BC_SET_LOCAL)    { lbm_uint s = ip[0]; L[s] = *--sp; NEXT_ADV(1); }
    CASE(LBM_BC_TEE_LOCAL)    { lbm_uint s = ip[0]; L[s] = sp[-1]; NEXT_ADV(1); }
    CASE(LBM_BC_PUSH_I8)      { lbm_int v = (int8_t)ip[0]; *sp++ = lbm_enc_i(v); NEXT_ADV(1); }
    CASE(LBM_BC_PUSH_CONST)   { lbm_uint i = ip[0]; *sp++ = consts[i]; NEXT_ADV(1); }
    CASE(LBM_BC_PUSH_NIL)     *sp++ = ENC_SYM_NIL; NEXT;
    CASE(LBM_BC_PUSH_T)       *sp++ = ENC_SYM_TRUE; NEXT;
    CASE(LBM_BC_POP)          sp--; NEXT;
    CASE(LBM_BC_DUP)          { lbm_value v = sp[-1]; *sp++ = v; } NEXT;
    CASE(LBM_BC_MOV_LOCAL)    { L[ip[0]] = L[ip[1]]; NEXT_ADV(2); }
    CASE(LBM_BC_MOV_LC)       { L[ip[0]] = consts[ip[1]]; NEXT_ADV(2); }
    CASE(LBM_BC_MOV_LI)       { lbm_int v = (int8_t)ip[1]; L[ip[0]] = lbm_enc_i(v); NEXT_ADV(2); }

    CASE(LBM_BC_ADD_LLL) {
      lbm_value a = L[ip[1]], b = L[ip[2]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        L[ip[0]] = (a - LBM_TYPE_I) + b;
        NEXT_ADV(3);
      }
      lbm_value r = bc_add_slow(ctx, sp, a, b);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      ip += 3;
    } NEXT;

    CASE(LBM_BC_SUB_LLL) {
      lbm_value a = L[ip[1]], b = L[ip[2]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        L[ip[0]] = (a - b) + LBM_TYPE_I;
        NEXT_ADV(3);
      }
      lbm_value r = bc_sub_slow(ctx, sp, a, b);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      ip += 3;
    } NEXT;

    CASE(LBM_BC_PUSH_ADD_LL) {
      lbm_value a = L[ip[0]], b = L[ip[1]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        *sp++ = (a - LBM_TYPE_I) + b;
        NEXT_ADV(2);
      }
      sp[0] = bc_add_slow(ctx, sp, a, b);
      sp++;
      BC_IP_BARRIER(ip);
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_PUSH_SUB_LL) {
      lbm_value a = L[ip[0]], b = L[ip[1]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        *sp++ = (a - b) + LBM_TYPE_I;
        NEXT_ADV(2);
      }
      sp[0] = bc_sub_slow(ctx, sp, a, b);
      sp++;
      BC_IP_BARRIER(ip);
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_ADD_LLC) {
      lbm_value a = L[ip[1]], b = consts[ip[2]];
      if (BC_BOTH_I(a, b)) {
        L[ip[0]] = (a - LBM_TYPE_I) + b;
        NEXT_ADV(3);
      }
      lbm_value r = bc_add_slow(ctx, sp, a, b);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      ip += 3;
    } NEXT;

    CASE(LBM_BC_SUB_LCL) {
      lbm_value a = consts[ip[1]], b = L[ip[2]];
      if (BC_BOTH_I(a, b)) {
        L[ip[0]] = (a - b) + LBM_TYPE_I;
        NEXT_ADV(3);
      }
      lbm_value r = bc_sub_slow(ctx, sp, a, b);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      ip += 3;
    } NEXT;

    CASE(LBM_BC_ADD_TO_LOCAL) {
      lbm_value a = L[ip[0]], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        L[ip[0]] = (a - LBM_TYPE_I) + b;
        sp--;
        NEXT_ADV(1);
      }
      lbm_value r = bc_add_slow(ctx, sp - 1, a, b);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      sp--;
      ip++;
    } COLD_NEXT;

    CASE(LBM_BC_MADD_LLL) {
      lbm_value a = L[ip[1]], b = L[ip[2]], cv = L[ip[3]];
      if (BC_ALL3_I(cv, a, b)) {
        L[ip[0]] = ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b)) + cv;
        NEXT_ADV(4);
      }
      sp[0] = cv; sp[1] = a; sp[2] = b;
      lbm_value r = bc_madd_slow(ctx, sp + 3);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      ip += 4;
    } NEXT;

    CASE(LBM_BC_LINCOMB_LCLC) {
      lbm_value a = L[ip[1]], k1 = consts[ip[2]], b = L[ip[3]], k2 = consts[ip[4]];
      if (BC_ALL4_I(a, k1, b, k2)) {
        lbm_uint p1 = (a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(k1);
        lbm_uint p2 = (b - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(k2);
        L[ip[0]] = (p1 + p2) | LBM_TYPE_I;
        NEXT_ADV(5);
      }
      lbm_value r = bc_lincomb_slow(ctx, sp, a, k1, b, k2);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      ip += 5;
    } NEXT;

    CASE(LBM_BC_MADD_LC) {
      lbm_value cv = sp[-1], a = L[ip[0]], b = consts[ip[1]];
      if (BC_ALL3_I(cv, a, b)) {
        sp[-1] = ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b)) + cv;
        NEXT_ADV(2);
      }
      sp[0] = a; sp[1] = b;
      sp[-1] = bc_madd_slow(ctx, sp + 2);
      BC_IP_BARRIER(ip);
      ip += 2;
    } NEXT;

    CASE(LBM_BC_PUSH_MADD_LLL) {
      lbm_value a = L[ip[0]], b = L[ip[1]], cv = L[ip[2]];
      if (BC_LIKELY(BC_ALL3_I(cv, a, b))) {
        *sp++ = ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b)) + cv;
        NEXT_ADV(3);
      }
      sp[0] = cv; sp[1] = a; sp[2] = b;
      sp[0] = bc_madd_slow(ctx, sp + 3);
      sp++;
      BC_IP_BARRIER(ip);
      ip += 3;
    } COLD_NEXT;

    CASE(LBM_BC_FBOX_LOCAL) {
      lbm_uint d = ip[0];
      lbm_value v = consts[ip[1]];
#ifndef LBM64
      if (BC_LIKELY(BC_IS_F32(v))) {
        uint32_t bits = ((v & LBM_PTR_TO_CONSTANT_BIT) == 0u)
                            ? (uint32_t)heap_ram[lbm_dec_ptr(v)].car
                            : bc_dec_f32_bits(v);
#ifndef LBM_ALWAYS_GC
        lbm_value cell = lbm_heap_state.freelist;
        if (BC_LIKELY(cell != ENC_SYM_NIL)) {
          lbm_cons_t *p = &heap_ram[lbm_dec_ptr(cell)];
          lbm_heap_state.freelist = p->cdr;
          lbm_heap_state.num_free--;
          p->car = bits;
          p->cdr = ENC_SYM_RAW_F_TYPE;
          L[d] = cell ^ (LBM_TYPE_CONS ^ LBM_TYPE_FLOAT);
          NEXT_ADV(2);
        }
#endif
        float f;
        memcpy(&f, &bits, sizeof(float));
        L[d] = bc_enc_f32_gc(ctx, sp, f);
        BC_IP_BARRIER(ip);
        ip += 2;
        COLD_NEXT;
      }
#endif
      L[d] = v;
      NEXT_ADV(2);
    }

    CASE(LBM_BC_FMA_LC_LOCAL) {
      lbm_uint d = ip[0];
      lbm_value dv = L[d], k1 = consts[ip[1]], k2 = consts[ip[2]];
#ifndef LBM64
      if (BC_LIKELY(BC_IS_RAM_F32(dv) && BC_BOTH_F32(k1, k2))) {
        uint32_t d_ix = lbm_dec_ptr(dv);
        float fd, f1, f2;
        uint32_t bd = (uint32_t)heap_ram[d_ix].car;
        memcpy(&fd, &bd, sizeof(float));
        if (((k1 | k2) & LBM_PTR_TO_CONSTANT_BIT) == 0u) {
          uint32_t b1 = (uint32_t)heap_ram[lbm_dec_ptr(k1)].car;
          uint32_t b2 = (uint32_t)heap_ram[lbm_dec_ptr(k2)].car;
          memcpy(&f1, &b1, sizeof(float));
          memcpy(&f2, &b2, sizeof(float));
        } else {
          f1 = bc_dec_f32(k1);
          f2 = bc_dec_f32(k2);
        }
        float prod = fd * f1;
        float res  = prod + f2;
        uint32_t bres;
        memcpy(&bres, &res, sizeof(uint32_t));
        heap_ram[d_ix].car = bres;
        NEXT_ADV(3);
      }
#else
      if (BC_LIKELY(BC_ALL3_F32(dv, k1, k2))) {
        float prod = bc_dec_f32(dv) * bc_dec_f32(k1);
        L[d] = bc_enc_f32_fast(ctx, sp, prod + bc_dec_f32(k2));
        NEXT_ADV(3);
      }
#endif
      sp[0] = k2; sp[1] = dv; sp[2] = k1;
      L[d] = bc_madd_slow(ctx, sp + 3);
      BC_IP_BARRIER(ip);
      ip += 3;
    } COLD_NEXT;

    CASE(LBM_BC_MADD_LOCAL) {
      lbm_uint d = ip[0];
      lbm_value dv = L[d], a = sp[-2], b = sp[-1];
      sp -= 2;
#ifndef LBM64
      if (BC_LIKELY(BC_IS_RAM_F32(dv) && BC_BOTH_F32(a, b))) {
        uint32_t d_ix = lbm_dec_ptr(dv);
        float fd, fa, fb;
        uint32_t bd = (uint32_t)heap_ram[d_ix].car;
        memcpy(&fd, &bd, sizeof(float));
        if (BC_LIKELY(((a | b) & LBM_PTR_TO_CONSTANT_BIT) == 0u)) {
          uint32_t ba = (uint32_t)heap_ram[lbm_dec_ptr(a)].car;
          uint32_t bb = (uint32_t)heap_ram[lbm_dec_ptr(b)].car;
          memcpy(&fa, &ba, sizeof(float));
          memcpy(&fb, &bb, sizeof(float));
        } else {
          fa = bc_dec_f32(a);
          fb = bc_dec_f32(b);
        }
        float prod = fa * fb;
        float res  = fd + prod;
        uint32_t bres;
        memcpy(&bres, &res, sizeof(uint32_t));
        heap_ram[d_ix].car = bres;
        NEXT_ADV(1);
      }
#else
      if (BC_LIKELY(BC_ALL3_F32(dv, a, b))) {
        float prod = bc_dec_f32(a) * bc_dec_f32(b);
        L[d] = bc_enc_f32_fast(ctx, sp, bc_dec_f32(dv) + prod);
        NEXT_ADV(1);
      }
#endif
      sp[0] = dv; sp[1] = a; sp[2] = b;
      L[d] = bc_madd_slow(ctx, sp + 3);
      BC_IP_BARRIER(ip);
      ip += 1;
    } COLD_NEXT;

    CASE(LBM_BC_FCOPY_LOCAL) {
#ifndef LBM64
      lbm_value *dp = &L[ip[0]];
      if (BC_IS_RAM_F32(*dp)) {
        bc_fcopy_f32(ctx, sp, dp);
        BC_IP_BARRIER(ip);
        ip += 1;
        COLD_NEXT;
      }
#endif
      NEXT_ADV(1);
    }

    CASE(LBM_BC_ADD_JLT_LLL) {
      lbm_uint s = ip[0];
      lbm_value a = L[s];
      lbm_value step = L[ip[1]];
      if (BC_LIKELY(BC_BOTH_I(a, step))) {
        a = (a - LBM_TYPE_I) + step;
        L[s] = a;
        lbm_value b = L[ip[2]];
        if (BC_LIKELY(BC_IS_I(b))) {
          if (BC_LIKELY((lbm_int)a < (lbm_int)b)) {
            int32_t off = bc_rd_i16_at(ip + 3);
            ip += 5;
            JUMP_OFF_BACK(off);
            NEXT;
          }
          NEXT_ADV(5);
        }
        if (bc_jn_lt_slow(ctx, sp, a, b)) goto do_addi_j_taken;
        ip += 5;
        COLD_NEXT;
      }
      a = bc_add_slow(ctx, sp, a, step);
      L[ip[0]] = a;
      if (bc_jn_lt_slow(ctx, sp, a, L[ip[2]])) goto do_addi_j_taken;
      ip += 5;
    } COLD_NEXT;

    CASE(LBM_BC_ADDI_JLT_LL) {
      lbm_uint s = ip[0];
      lbm_int k  = (int8_t)ip[1];
      lbm_value a = L[s];
      if (BC_LIKELY(BC_IS_I(a))) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
        L[s] = a;
        lbm_value b = L[ip[2]];
        if (BC_LIKELY(BC_IS_I(b))) {
          if (BC_LIKELY((lbm_int)a < (lbm_int)b)) {
            int32_t off = bc_rd_i16_at(ip + 3);
            ip += 5;
            JUMP_OFF_BACK(off);
            NEXT;
          }
          NEXT_ADV(5);
        }
        if (bc_jn_lt_slow(ctx, sp, a, b)) goto do_addi_j_taken;
        ip += 5;
        COLD_NEXT;
      }
      a = bc_addi_slow(ctx, sp, a, k, false);
      L[ip[0]] = a;
      if (bc_jn_lt_slow(ctx, sp, a, L[ip[2]])) goto do_addi_j_taken;
      ip += 5;
    } COLD_NEXT;

    CASE(LBM_BC_ADDI_JLE_LL) {
      lbm_uint s = ip[0];
      lbm_int k  = (int8_t)ip[1];
      lbm_value a = L[s];
      if (BC_LIKELY(BC_IS_I(a))) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
        L[s] = a;
        lbm_value b = L[ip[2]];
        if (BC_LIKELY(BC_IS_I(b))) {
          if (BC_LIKELY((lbm_int)a <= (lbm_int)b)) {
            int32_t off = bc_rd_i16_at(ip + 3);
            ip += 5;
            JUMP_OFF_BACK(off);
            NEXT;
          }
          NEXT_ADV(5);
        }
        if (bc_jn_le_slow(ctx, sp, a, b)) goto do_addi_j_taken;
        ip += 5;
        COLD_NEXT;
      }
      a = bc_addi_slow(ctx, sp, a, k, false);
      L[ip[0]] = a;
      if (bc_jn_le_slow(ctx, sp, a, L[ip[2]])) goto do_addi_j_taken;
      ip += 5;
    } COLD_NEXT;

    CASE(LBM_BC_ADDI_JLT_LI) {
      lbm_uint s = ip[0];
      lbm_int k  = (int8_t)ip[1];
      lbm_int lm = (int8_t)ip[2];
      lbm_value a = L[s];
      if (BC_LIKELY(BC_IS_I(a))) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
        L[s] = a;
        if (BC_LIKELY((lbm_int)a < (lbm_int)lbm_enc_i(lm))) goto do_addi_j_taken;
        NEXT_ADV(5);
      }
      a = bc_addi_slow(ctx, sp, a, k, false);
      L[ip[0]] = a;
      if (bc_jn_lt_slow(ctx, sp, a, lbm_enc_i((int8_t)ip[2]))) goto do_addi_j_taken;
      ip += 5;
    } COLD_NEXT;

    CASE(LBM_BC_ADDI_JLT_LC) {
      lbm_uint s = ip[0];
      lbm_int k  = (int8_t)ip[1];
      lbm_value a = L[s];
      lbm_value b = consts[ip[2]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
        L[s] = a;
        if (BC_LIKELY((lbm_int)a < (lbm_int)b)) goto do_addi_j_taken;
        NEXT_ADV(5);
      }
      a = bc_addi_slow(ctx, sp, a, k, false);
      L[ip[0]] = a;
      if (bc_jn_lt_slow(ctx, sp, a, consts[ip[2]])) goto do_addi_j_taken;
      ip += 5;
    } COLD_NEXT;

    CASE(LBM_BC_ADDI_LOCAL) {
      lbm_int k = (int8_t)ip[2];
      lbm_value v = L[ip[1]];
      if (BC_LIKELY(BC_IS_I(v))) {
        L[ip[0]] = v + ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(3);
      }
      lbm_value r = bc_addi_slow(ctx, sp, v, k, false);
      L[ip[0]] = r;
      ip += 3;
    } COLD_NEXT;

    CASE(LBM_BC_SUBI_LOCAL) {
      lbm_int k = (int8_t)ip[2];
      lbm_value v = L[ip[1]];
      if (BC_LIKELY(BC_IS_I(v))) {
        L[ip[0]] = v - ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(3);
      }
      lbm_value r = bc_addi_slow(ctx, sp, v, k, true);
      L[ip[0]] = r;
      ip += 3;
    } COLD_NEXT;

    CASE(LBM_BC_PUSH_ADDI) {
      lbm_value v = L[ip[0]];
      lbm_int k = (int8_t)ip[1];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = v + ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(2);
      }
      sp[0] = bc_add_slow(ctx, sp, v, lbm_enc_i(k));
      sp++;
      BC_IP_BARRIER(ip);
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_PUSH_SUBI) {
      lbm_value v = L[ip[0]];
      lbm_int k = (int8_t)ip[1];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = v - ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(2);
      }
      sp[0] = bc_sub_slow(ctx, sp, v, lbm_enc_i(k));
      sp++;
      BC_IP_BARRIER(ip);
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_PUSH_MULI) {
      lbm_value v = L[ip[0]];
      lbm_int k = (int8_t)ip[1];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = ((v - LBM_TYPE_I) * (lbm_uint)k) | LBM_TYPE_I;
        NEXT_ADV(2);
      }
      sp[0] = bc_mul_slow(ctx, sp, v, lbm_enc_i(k));
      sp++;
      BC_IP_BARRIER(ip);
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_PUSH_MUL_LC) {
      lbm_value a = L[ip[0]], b = consts[ip[1]];
      if (BC_BOTH_I(a, b)) {
        *sp++ = ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b)) | LBM_TYPE_I;
        NEXT_ADV(2);
      }
      sp[0] = bc_mul_slow(ctx, sp, a, b);
      sp++;
      BC_IP_BARRIER(ip);
      ip += 2;
    } NEXT;

    CASE(LBM_BC_PUSH_SUB_LC) {
      lbm_value a = L[ip[0]], b = consts[ip[1]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        *sp++ = (a - b) + LBM_TYPE_I;
        NEXT_ADV(2);
      }
      sp[0] = bc_sub_slow(ctx, sp, a, b);
      sp++;
      BC_IP_BARRIER(ip);
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_ADD_I8) {
      lbm_value v = sp[-1];
      lbm_int k = (int8_t)ip[0];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = v + ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(1);
      }
      sp[-1] = bc_add_slow(ctx, sp - 1, v, lbm_enc_i(k));
      BC_IP_BARRIER(ip);
      ip++;
    } COLD_NEXT;

    CASE(LBM_BC_SUB_I8) {
      lbm_value v = sp[-1];
      lbm_int k = (int8_t)ip[0];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = v - ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(1);
      }
      sp[-1] = bc_sub_slow(ctx, sp - 1, v, lbm_enc_i(k));
      BC_IP_BARRIER(ip);
      ip++;
    } COLD_NEXT;

    CASE(LBM_BC_MUL_I8) {
      lbm_value v = sp[-1];
      lbm_int k = (int8_t)ip[0];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = ((v - LBM_TYPE_I) * (lbm_uint)k) | LBM_TYPE_I;
        NEXT_ADV(1);
      }
      sp[-1] = bc_mul_slow(ctx, sp - 1, v, lbm_enc_i(k));
      BC_IP_BARRIER(ip);
      ip++;
    } COLD_NEXT;

    CASE(LBM_BC_ADD) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = (a - LBM_TYPE_I) + b;
        sp--;
        NEXT;
      }
#ifdef LBM64
      if (BC_LIKELY(BC_BOTH_F32(a, b))) {
        sp[-2] = bc_enc_f32_fast(ctx, sp, bc_dec_f32(a) + bc_dec_f32(b));
        sp--;
        NEXT;
      }
#endif
      sp[-2] = bc_add_slow(ctx, sp - 2, a, b);
      sp--;
    } NEXT;

    CASE(LBM_BC_SUB) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = (a - b) + LBM_TYPE_I;
        sp--;
        NEXT;
      }
#ifdef LBM64
      if (BC_LIKELY(BC_BOTH_F32(a, b))) {
        sp[-2] = bc_enc_f32_fast(ctx, sp, bc_dec_f32(a) - bc_dec_f32(b));
        sp--;
        NEXT;
      }
#endif
      sp[-2] = bc_sub_slow(ctx, sp - 2, a, b);
      sp--;
    } NEXT;

    CASE(LBM_BC_MUL) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b)) | LBM_TYPE_I;
        sp--;
        NEXT;
      }
#ifdef LBM64
      if (BC_LIKELY(BC_BOTH_F32(a, b))) {
        sp[-2] = bc_enc_f32_fast(ctx, sp, bc_dec_f32(a) * bc_dec_f32(b));
        sp--;
        NEXT;
      }
#endif
      sp[-2] = bc_mul_slow(ctx, sp - 2, a, b);
      sp--;
    } NEXT;

    CASE(LBM_BC_MADD) {
      lbm_value cv = sp[-3], a = sp[-2], b = sp[-1];
      if (BC_ALL3_I(cv, a, b)) {
        sp[-3] = ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b)) + cv;
        sp -= 2;
        NEXT;
      }
      sp[-3] = bc_madd_slow(ctx, sp);
      sp -= 2;
    } NEXT;

    CASE(LBM_BC_MSUB) {
      lbm_value cv = sp[-3], a = sp[-2], b = sp[-1];
      if (BC_ALL3_I(cv, a, b)) {
        sp[-3] = cv - ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b));
        sp -= 2;
        NEXT;
      }
      sp[-3] = bc_msub_slow(ctx, sp);
      sp -= 2;
    } NEXT;

    CASE(LBM_BC_JMP) {
      int32_t off = RD_I16();
      JUMP_OFF(off);
    } NEXT;

    CASE(LBM_BC_JMP_NIL) {
      lbm_value v = *--sp;
      if (lbm_is_symbol_nil(v)) {
        int32_t off = RD_I16();
        JUMP_OFF(off);
      } else {
        ip += 2;
      }
    } NEXT;

    CASE(LBM_BC_JMP_LOCAL_NIL) {
      if (lbm_is_symbol_nil(L[ip[0]])) {
        int32_t off = bc_rd_i16_at(ip + 1);
        ip += 3;
        JUMP_OFF(off);
        NEXT;
      }
      NEXT_ADV(3);
    }

    CASE(LBM_BC_JMP_LOCAL_NNIL) {
      if (!lbm_is_symbol_nil(L[ip[0]])) {
        int32_t off = bc_rd_i16_at(ip + 1);
        ip += 3;
        JUMP_OFF(off);
        NEXT;
      }
      NEXT_ADV(3);
    }

    CASE(LBM_BC_UNCONS_JMP) {
      lbm_value v = L[ip[0]];
#ifndef LBM64
      if (BC_LIKELY(BC_IS_RAM_CONS(v))) {
        lbm_cons_t *cell = &heap_ram[lbm_dec_ptr(v)];
        lbm_value h = cell->car;
        lbm_value tl = cell->cdr;
        L[ip[1]] = h;
        L[ip[2]] = tl;
        NEXT_ADV(5);
      }
#endif
      if (BC_IS_CONS(v)) {
        lbm_cons_t *cell = lbm_ref_cell(v);
        lbm_value h = cell->car;
        lbm_value tl = cell->cdr;
        L[ip[1]] = h;
        L[ip[2]] = tl;
        NEXT_ADV(5);
      }
      int32_t off = bc_rd_i16_at(ip + 3);
      ip += 5;
      JUMP_OFF(off);
    } NEXT;

      /* Fused compare-and-jump with lazy jump-offset load. */
#define FAST_JN_LI(OP_NAME, IOP, SLOW_FN)                       \
    CASE(OP_NAME) {                                             \
      lbm_value a = L[ip[0]];                                   \
      lbm_int k = (int8_t)ip[1];                                \
      if (BC_LIKELY(BC_IS_I(a))) {                              \
        lbm_value b = lbm_enc_i(k);                             \
        if ((lbm_int)a IOP (lbm_int)b) {                        \
          NEXT_ADV(4);                                          \
        }                                                       \
        goto do_jn_taken;                                       \
      }                                                         \
      if (!SLOW_FN(ctx, sp, a, lbm_enc_i(k)))                   \
        goto do_jn_taken;                                       \
      NEXT_ADV(4);                                              \
    }

#define FAST_JN_LL(OP_NAME, IOP, SLOW_FN)                       \
    CASE(OP_NAME) {                                             \
      lbm_value a = L[ip[0]];                                   \
      lbm_value b = L[ip[1]];                                   \
      if (BC_LIKELY(BC_BOTH_I(a, b))) {                         \
        if ((lbm_int)a IOP (lbm_int)b) {                        \
          NEXT_ADV(4);                                          \
        }                                                       \
        goto do_jn_taken;                                       \
      }                                                         \
      if (!SLOW_FN(ctx, sp, a, b))                              \
        goto do_jn_taken;                                       \
      NEXT_ADV(4);                                              \
    }

#define FAST_JN_LC(OP_NAME, IOP, SLOW_FN)                       \
    CASE(OP_NAME) {                                             \
      lbm_value a = L[ip[0]];                                   \
      lbm_value b = consts[ip[1]];                              \
      if (BC_BOTH_I(a, b)) {                                    \
        if ((lbm_int)a IOP (lbm_int)b) {                        \
          NEXT_ADV(4);                                          \
        }                                                       \
        goto do_jn_taken;                                       \
      }                                                         \
      if (!SLOW_FN(ctx, sp, a, b))                              \
        goto do_jn_taken;                                       \
      NEXT_ADV(4);                                              \
    }

#define FAST_JN_STACK(OP_NAME, IOP, SLOW_FN)                    \
    CASE(OP_NAME) {                                             \
      lbm_value a = sp[-2], b = sp[-1];                         \
      sp -= 2;                                                  \
      if (BC_LIKELY(BC_BOTH_I(a, b))) {                         \
        if ((lbm_int)a IOP (lbm_int)b) {                        \
          NEXT_ADV(2);                                          \
        }                                                       \
        goto do_jn2_taken;                                      \
      }                                                         \
      if (!SLOW_FN(ctx, sp, a, b))                              \
        goto do_jn2_taken;                                      \
      ip += 2;                                                  \
    } NEXT;

    FAST_JN_LL(LBM_BC_JNLT_LL, <,  bc_jn_lt_slow)
    FAST_JN_LL(LBM_BC_JNLE_LL, <=, bc_jn_le_slow)
    FAST_JN_LI(LBM_BC_JNLT_LI, <,  bc_jn_lt_slow)
    FAST_JN_LI(LBM_BC_JNEQ_LI, ==, bc_jn_eq_slow)
    FAST_JN_LC(LBM_BC_JNGT_LC, >,  bc_jn_gt_slow)
    FAST_JN_LC(LBM_BC_JNLT_LC, <,  bc_jn_lt_slow)
    FAST_JN_STACK(LBM_BC_JNGT, >,  bc_jn_gt_slow)
    FAST_JN_STACK(LBM_BC_JNLT, <,  bc_jn_lt_slow)

    CASE(LBM_BC_GET_GLOBAL) {
      lbm_value sym = consts[ip[0]];
      bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
      if (BC_LIKELY(ge->sym == sym)) {
        *sp++ = ge->pair->cdr;
        NEXT_ADV(1);
      }
      ip++;
      PACK_ST();
      if (BC_LIKELY(bc_get_global_miss(ctx, &st, sym))) {
        sp = st.sp;
        COLD_NEXT;
      }
      return;
    }

    CASE(LBM_BC_SETQ_GLOBAL_POP) {
      lbm_value sym = consts[ip[0]];
      bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
      if (BC_LIKELY(ge->sym == sym)) {
        ge->pair->cdr = sp[-1];
        sp--;
        NEXT_ADV(1);
      }
      ip++;
      bc_setq_global_miss(ctx, sp, sym);
      sp--;
    } COLD_NEXT;

    CASE(LBM_BC_SETQ_GLOBAL) {
      lbm_value sym = consts[ip[0]];
      bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
      if (BC_LIKELY(ge->sym == sym)) {
        ge->pair->cdr = sp[-1];
        NEXT_ADV(1);
      }
      ip++;
      bc_setq_global_miss(ctx, sp, sym);
    } COLD_NEXT;

      /* ============================================================ */
      /* Tier 2: Calls, lists, div/mod, comparisons, bitwise, buffers */

    CASE(LBM_BC_CALL_GLOBAL) {
    do_call_global:;
      lbm_uint ci = ip[0];
      lbm_uint argc = ip[1];
      lbm_value sym = consts[ci];
      bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
      if (BC_LIKELY(ge->sym == sym)) {
        lbm_value fun = ge->pair->cdr;
        const bc_vchunk_t *cc = ge->vc;
        if (BC_LIKELY(cc->self == fun && argc == cc->nparams)) {
          lbm_value *base = sp - argc;
          lbm_uint nloc = cc->nlocals;
          lbm_value *hptr = base + nloc;
          if (BC_LIKELY(hptr + cc->frame_need < K_end)) {
            lbm_uint ret_pc = PC() + 2u;
            lbm_value enc_fp = BC_ENC_FP(L, K_base);
            lbm_value enc_hdr = BC_ENC_HDR(enc_fp, c->nlocals);
            if (BC_UNLIKELY(nloc > argc)) {
              zero_locals(base + argc, hptr);
            }
            hptr[HDR_CHUNK]      = fun;
            hptr[HDR_RET_PC]     = lbm_enc_u(ret_pc);
            hptr[HDR_CALLER_FP]  = enc_fp;
            hptr[HDR_CALLER_HDR] = enc_hdr;
            L = base;
            sp = hptr + FRAME_HDR_SIZE;
            c = cc;
            consts = cc->consts;
            ip = cc->code;
            TICK_BUDGET();
            NEXT;
          }
        }
      }
      goto do_call_global_miss;
    }

    CASE(LBM_BC_RETURN) {
      lbm_value r = sp[-1];
      lbm_value *hptr = HDR_PTR;
      lbm_value caller_hdr = hptr[HDR_CALLER_HDR];
      if (BC_LIKELY(!lbm_is_symbol_nil(caller_hdr))) {
        lbm_uint ret_pc = lbm_dec_u(hptr[HDR_RET_PC]);
        lbm_uint c_fp   = lbm_dec_u(hptr[HDR_CALLER_FP]);
        lbm_uint c_hdr  = lbm_dec_u(caller_hdr);
        lbm_value c_chunk = K_base[c_hdr + HDR_CHUNK];
        if (BC_LIKELY(c_chunk == c->self)) {
          sp = L;
          *sp++ = r;
          L = K_base + c_fp;
          ip = c->code + ret_pc;
          NEXT;
        }
        bc_vchunk_t *cc = bc_ccache_lookup_hit(c_chunk);
        if (BC_LIKELY(cc != NULL)) {
          sp = L;
          *sp++ = r;
          L = K_base + c_fp;
          c = cc;
          consts = cc->consts;
          ip = cc->code + ret_pc;
          NEXT;
        }
      }
      PACK_ST();
      if (BC_LIKELY(bc_return_slow(ctx, &st))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_TAIL_CALL_GLOBAL) {
      lbm_uint ci = RD_U8();
      lbm_uint argc = RD_U8();
      lbm_value sym = consts[ci];
      bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
      if (BC_LIKELY(ge->sym == sym)) {
        lbm_value fun = ge->pair->cdr;
        lbm_value *base = sp - argc;
        if (BC_LIKELY(fun == c->self && argc == c->nparams)) {
          move_down_tail(L, base, argc);
          lbm_uint nloc = c->nlocals;
          if (BC_UNLIKELY(nloc > argc)) {
            zero_locals(L + argc, L + nloc);
          }
          sp = L + nloc + FRAME_HDR_SIZE;
          ip = c->code;
          TICK_BUDGET();
          NEXT;
        }
        const bc_vchunk_t *cc = ge->vc;
        if (BC_LIKELY(cc->self == fun && argc == cc->nparams)) {
          lbm_uint nloc = cc->nlocals;
          lbm_value *hptr = L + nloc;
          if (BC_LIKELY(hptr + cc->frame_need < K_end)) {
            lbm_value *ohdr      = HDR_PTR;
            lbm_value ret_pc     = ohdr[HDR_RET_PC];
            lbm_value caller_fp  = ohdr[HDR_CALLER_FP];
            lbm_value caller_hdr = ohdr[HDR_CALLER_HDR];
            move_down(L, base, argc);
            if (BC_UNLIKELY(nloc > argc)) {
              zero_locals(L + argc, hptr);
            }
            hptr[HDR_CHUNK]      = fun;
            hptr[HDR_RET_PC]     = ret_pc;
            hptr[HDR_CALLER_FP]  = caller_fp;
            hptr[HDR_CALLER_HDR] = caller_hdr;
            sp = hptr + FRAME_HDR_SIZE;
            c = cc;
            consts = cc->consts;
            ip = cc->code;
            TICK_BUDGET();
            NEXT;
          }
        }
      }
      PACK_ST();
      if (BC_LIKELY(bc_tail_call_global_slow(ctx, &st, ci, argc))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_CALL) {
      lbm_uint argc = RD_U8();
      lbm_value *base = sp - argc;
      lbm_value fun = base[-1];
      const bc_vchunk_t *cc = (fun == c->self) ? c : bc_ccache_lookup_hit(fun);
      if (BC_LIKELY(cc != NULL && argc == cc->nparams)) {
        lbm_uint nloc = cc->nlocals;
        lbm_value *nb = base - 1;
        lbm_value *hptr = nb + nloc;
        if (BC_LIKELY(hptr + cc->frame_need < K_end)) {
          lbm_uint ret_pc = PC();
          lbm_value enc_fp = BC_ENC_FP(L, K_base);
          lbm_value enc_hdr = BC_ENC_HDR(enc_fp, c->nlocals);
          move_down(nb, base, argc);
          if (BC_UNLIKELY(nloc > argc)) {
            zero_locals(nb + argc, hptr);
          }
          hptr[HDR_CHUNK]      = fun;
          hptr[HDR_RET_PC]     = lbm_enc_u(ret_pc);
          hptr[HDR_CALLER_FP]  = enc_fp;
          hptr[HDR_CALLER_HDR] = enc_hdr;
          L = nb;
          sp = hptr + FRAME_HDR_SIZE;
          c = cc;
          consts = cc->consts;
          ip = cc->code;
          TICK_BUDGET();
          NEXT;
        }
      }
      PACK_ST();
      if (BC_LIKELY(bc_call_slow(ctx, &st, argc))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_TAIL_CALL) {
      lbm_uint argc = RD_U8();
      lbm_value *base = sp - argc;
      lbm_value fun = base[-1];
      if (BC_LIKELY(fun == c->self && argc == c->nparams)) {
        move_down(L, base, argc);
        lbm_uint nloc = c->nlocals;
        if (BC_UNLIKELY(nloc > argc)) {
          zero_locals(L + argc, L + nloc);
        }
        sp = L + nloc + FRAME_HDR_SIZE;
        ip = c->code;
        TICK_BUDGET();
        NEXT;
      }
      PACK_ST();
      if (BC_LIKELY(bc_tail_call_finish(ctx, &st, fun, argc))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_CAR) {
      lbm_value v = sp[-1];
#ifndef LBM64
      if (BC_LIKELY(BC_IS_RAM_CONS(v))) {
        sp[-1] = heap_ram[lbm_dec_ptr(v)].car;
        NEXT;
      }
#endif
      if (BC_IS_CONS(v)) {
        sp[-1] = lbm_ref_cell(v)->car;
        NEXT;
      }
      if (lbm_is_symbol_nil(v)) NEXT;
      sp[-1] = bc_unop_fund_slow(ctx, sp, SYMBOL_IX(SYM_CAR));
    } COLD_NEXT;

    CASE(LBM_BC_CDR) {
      lbm_value v = sp[-1];
#ifndef LBM64
      if (BC_LIKELY(BC_IS_RAM_CONS(v))) {
        sp[-1] = heap_ram[lbm_dec_ptr(v)].cdr;
        NEXT;
      }
#endif
      if (BC_IS_CONS(v)) {
        sp[-1] = lbm_ref_cell(v)->cdr;
        NEXT;
      }
      if (lbm_is_symbol_nil(v)) NEXT;
      sp[-1] = bc_unop_fund_slow(ctx, sp, SYMBOL_IX(SYM_CDR));
    } COLD_NEXT;

    CASE(LBM_BC_CONS) {
      lbm_value a = sp[-2], b = sp[-1];
      lbm_value r = bc_alloc_cons_fast(a, b);
      if (BC_UNLIKELY(r == ENC_SYM_MERROR)) r = bc_cons_slow(ctx, sp);
      sp[-2] = r;
      sp--;
    } NEXT;

    CASE(LBM_BC_DIV) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b) && b != LBM_TYPE_I)) {
        sp[-2] = lbm_enc_i(lbm_dec_i(a) / lbm_dec_i(b));
        sp--;
        NEXT;
      }
#ifdef LBM64
      if (BC_LIKELY(BC_BOTH_F32(a, b))) {
        float fy = bc_dec_f32(b);
        if (BC_LIKELY(fy != 0.0f)) {
          sp[-2] = bc_enc_f32_fast(ctx, sp, bc_dec_f32(a) / fy);
          sp--;
          NEXT;
        }
      }
#endif
      sp[-2] = bc_div_slow(ctx, sp - 2, a, b);
      sp--;
    } NEXT;

    CASE(LBM_BC_MOD) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b) && b != LBM_TYPE_I)) {
        sp[-2] = lbm_enc_i(lbm_dec_i(a) % lbm_dec_i(b));
        sp--;
        NEXT;
      }
      sp[-2] = bc_mod_slow(ctx, sp);
      sp--;
    } COLD_NEXT;

      /* Comparisons (zero shifts on tagged i28; inline f32 on 64-bit) */
#ifdef LBM64
#define FAST_CMP(IOP, FOP, SLOW_FN)                             \
      {                                                         \
        lbm_value a = sp[-2], b = sp[-1];                       \
        if (BC_LIKELY(BC_BOTH_I(a, b))) {                       \
          sp[-2] = BC_BOOL((lbm_int)a IOP (lbm_int)b);          \
          sp--;                                                 \
          NEXT;                                                 \
        }                                                       \
        if (BC_LIKELY(BC_BOTH_F32(a, b))) {                     \
          sp[-2] = BC_BOOL(FOP(BC_CMP3(bc_dec_f32(a), bc_dec_f32(b)))); \
          sp--;                                                 \
          NEXT;                                                 \
        }                                                       \
        sp[-2] = SLOW_FN(ctx, sp);                              \
        sp--;                                                   \
      } COLD_NEXT;
#else
#define FAST_CMP(IOP, FOP, SLOW_FN)                             \
      {                                                         \
        lbm_value a = sp[-2], b = sp[-1];                       \
        if (BC_LIKELY(BC_BOTH_I(a, b))) {                       \
          sp[-2] = BC_BOOL((lbm_int)a IOP (lbm_int)b);          \
          sp--;                                                 \
          NEXT;                                                 \
        }                                                       \
        sp[-2] = SLOW_FN(ctx, sp);                              \
        sp--;                                                   \
      } NEXT;
#endif

    CASE(LBM_BC_LT)     FAST_CMP(<,  BC_CMP_LT, bc_lt_slow)
    CASE(LBM_BC_GT)     FAST_CMP(>,  BC_CMP_GT, bc_gt_slow)
    CASE(LBM_BC_LE)     FAST_CMP(<=, BC_CMP_LE, bc_le_slow)
    CASE(LBM_BC_GE)     FAST_CMP(>=, BC_CMP_GE, bc_ge_slow)
    CASE(LBM_BC_NUM_EQ) FAST_CMP(==, BC_CMP_EQ, bc_num_eq_slow)

    CASE(LBM_BC_EQ) {
      lbm_value a = sp[-2], b = sp[-1];
#ifndef LBM64
      if (BC_LIKELY(((a & b) & LBM_PTR_BIT) == 0)) {
        sp[-2] = BC_BOOL(a == b);
        sp--;
        NEXT;
      }
#else
      if (BC_LIKELY((((a & b) & LBM_PTR_BIT) == 0) &&
                    !BC_IS_F32(a) && !BC_IS_F32(b))) {
        sp[-2] = BC_BOOL(a == b);
        sp--;
        NEXT;
      }
#endif
      sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_EQ));
      sp--;
    } COLD_NEXT;

    CASE(LBM_BC_NOT) {
      sp[-1] = BC_BOOL(lbm_is_symbol_nil(sp[-1]));
    } NEXT;

    FAST_JN_LI(LBM_BC_JNGT_LI, >,  bc_jn_gt_slow)
    FAST_JN_LI(LBM_BC_JNLE_LI, <=, bc_jn_le_slow)
    FAST_JN_LI(LBM_BC_JNGE_LI, >=, bc_jn_ge_slow)
    FAST_JN_LL(LBM_BC_JNGT_LL, >,  bc_jn_gt_slow)
    FAST_JN_LL(LBM_BC_JNGE_LL, >=, bc_jn_ge_slow)
    FAST_JN_LL(LBM_BC_JNEQ_LL, ==, bc_jn_eq_slow)
    FAST_JN_LC(LBM_BC_JNLE_LC, <=, bc_jn_le_slow)
    FAST_JN_LC(LBM_BC_JNGE_LC, >=, bc_jn_ge_slow)
    FAST_JN_STACK(LBM_BC_JNLE, <=, bc_jn_le_slow)
    FAST_JN_STACK(LBM_BC_JNGE, >=, bc_jn_ge_slow)
    FAST_JN_STACK(LBM_BC_JNEQ, ==, bc_jn_eq_slow)

      /* Bitwise */
    CASE(LBM_BC_PUSH_SHLI) {
      lbm_value v = L[ip[0]];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = ((v - LBM_TYPE_I) << ip[1]) | LBM_TYPE_I;
        NEXT_ADV(2);
      }
      sp[0] = v; sp[1] = lbm_enc_i((lbm_int)ip[1]);
      sp[0] = bc_binop_fund_slow(ctx, sp + 2, SYMBOL_IX(SYM_SHL));
      sp++;
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_PUSH_SHRI) {
      lbm_value v = L[ip[0]];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = ((lbm_uint)((lbm_int)v >> ip[1]) & ~LBM_LOW_RESERVED_BITS) | LBM_TYPE_I;
        NEXT_ADV(2);
      }
      sp[0] = v; sp[1] = lbm_enc_i((lbm_int)ip[1]);
      sp[0] = bc_binop_fund_slow(ctx, sp + 2, SYMBOL_IX(SYM_SHR));
      sp++;
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_BAND_C) {
      lbm_value a = sp[-1], b = consts[ip[0]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-1] = a & b;
        NEXT_ADV(1);
      }
      sp[0] = b;
      sp[-1] = bc_binop_fund_slow(ctx, sp + 1, SYMBOL_IX(SYM_BITWISE_AND));
      ip++;
    } COLD_NEXT;
    CASE(LBM_BC_SHL) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        lbm_int sh = lbm_dec_i(b);
        if (BC_LIKELY((lbm_uint)sh < (sizeof(lbm_uint) * 8u - LBM_VAL_SHIFT))) {
          sp[-2] = ((a - LBM_TYPE_I) << (uint32_t)sh) | LBM_TYPE_I;
          sp--;
          NEXT;
        }
      }
      sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_SHL));
      sp--;
    } COLD_NEXT;

    CASE(LBM_BC_SHR) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        lbm_int sh = lbm_dec_i(b);
        if (BC_LIKELY((lbm_uint)sh < (sizeof(lbm_uint) * 8u - LBM_VAL_SHIFT))) {
          sp[-2] = ((lbm_uint)((lbm_int)a >> (uint32_t)sh) & ~LBM_LOW_RESERVED_BITS) | LBM_TYPE_I;
          sp--;
          NEXT;
        }
      }
      sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_SHR));
      sp--;
    } COLD_NEXT;

    CASE(LBM_BC_BAND) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = a & b;
        sp--;
        NEXT;
      }
      sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_AND));
      sp--;
    } COLD_NEXT;

    CASE(LBM_BC_BOR) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = a | b;
        sp--;
        NEXT;
      }
      sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_OR));
      sp--;
    } COLD_NEXT;

    CASE(LBM_BC_BXOR) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = (a ^ b) | LBM_TYPE_I;
        sp--;
        NEXT;
      }
      sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_XOR));
      sp--;
    } COLD_NEXT;

    CASE(LBM_BC_BNOT) {
      lbm_value v = sp[-1];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = v ^ ~LBM_LOW_RESERVED_BITS;
        NEXT;
      }
      sp[-1] = bc_unop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_NOT));
    } COLD_NEXT;

      /* Inlined byte-buffer extensions (big endian; arity & extension
         symbol kind are already proven by verify_chunk) */
#define FAST_BUFGET(OP_NAME, NBYTES, READ_EXPR)                         \
    CASE(OP_NAME) {                                                     \
      lbm_value *a = sp - 2;                                            \
      lbm_array_header_t *arr = bc_dec_array_r_ram(heap_ram, a[0]);     \
      lbm_value iv = a[1];                                              \
      if (BC_LIKELY(arr && BC_IS_I(iv))) {                              \
        lbm_int idx = lbm_dec_i(iv);                                    \
        if (BC_LIKELY(idx >= 0 && ((NBYTES) == 1u ? ((lbm_uint)idx < arr->size) : ((lbm_uint)idx + (NBYTES) <= arr->size)))) { \
          const uint8_t *d = (const uint8_t *)arr->data + idx;          \
          a[0] = (READ_EXPR);                                           \
          sp = a + 1;                                                   \
          NEXT_ADV(2);                                                  \
        }                                                               \
      }                                                                 \
      goto do_call_global;                                              \
    }

    FAST_BUFGET(LBM_BC_BUFGET_U8,  1u, lbm_enc_i((lbm_int)d[0]))
    FAST_BUFGET(LBM_BC_BUFGET_I8,  1u, lbm_enc_i((int8_t)d[0]))
    FAST_BUFGET(LBM_BC_BUFGET_U16, 2u, lbm_enc_i((lbm_int)bc_rd_u16_be(d)))
    FAST_BUFGET(LBM_BC_BUFGET_I16, 2u, lbm_enc_i((int16_t)bc_rd_u16_be(d)))

    CASE(LBM_BC_BUFGET_F32) {
      lbm_value *a = sp - 2;
      lbm_array_header_t *arr = bc_dec_array_r_ram(heap_ram, a[0]);
      lbm_value iv = a[1];
      if (BC_LIKELY(arr && BC_IS_I(iv))) {
        lbm_int idx = lbm_dec_i(iv);
        if (BC_LIKELY(idx >= 0 && (lbm_uint)idx + 4u <= arr->size)) {
          uint32_t bits = bc_rd_u32_be((const uint8_t *)arr->data + idx);
          uint32_t e = (bits >> 23) & 0xFFu;
          if (BC_LIKELY(!((e == 0u && (bits << 1) != 0u) || e == 255u))) {
#ifndef LBM64
#ifndef LBM_ALWAYS_GC
            lbm_value cell = lbm_heap_state.freelist;
            if (BC_LIKELY(cell != ENC_SYM_NIL)) {
              lbm_cons_t *p = &heap_ram[lbm_dec_ptr(cell)];
              lbm_heap_state.freelist = p->cdr;
              lbm_heap_state.num_free--;
              p->car = bits;
              p->cdr = ENC_SYM_RAW_F_TYPE;
              a[0] = cell ^ (LBM_TYPE_CONS ^ LBM_TYPE_FLOAT);
              sp = a + 1;
              NEXT_ADV(2);
            }
#endif
            bc_bufget_f32_gc(ctx, sp, bits);
            sp = a + 1;
            BC_IP_BARRIER(ip);
            ip += 2;
            COLD_NEXT;
#else
            a[0] = ((lbm_uint)bits << LBM_VAL_SHIFT) | LBM_TYPE_FLOAT;
            sp = a + 1;
            NEXT_ADV(2);
#endif
          }
        }
      }
      goto do_call_global;
    }

    CASE(LBM_BC_BUFSET_8) {
      lbm_value *a = sp - 3;
      lbm_array_header_t *arr = bc_dec_array_rw_ram(heap_ram, a[0]);
      if (BC_LIKELY(arr && BC_BOTH_I(a[1], a[2]))) {
        lbm_int idx = lbm_dec_i(a[1]);
        if (BC_LIKELY(idx >= 0 && (lbm_uint)idx < arr->size)) {
          uint8_t *data = (uint8_t *)arr->data;
          data[idx] = (uint8_t)lbm_dec_i(a[2]);
          a[0] = ENC_SYM_TRUE;
          sp = a + 1;
          if (BC_UNLIKELY(bc_ram_code_bloom != 0u && data != bc_safe_buf_data)) {
            ip += 2;
            if (bc_bufset_check_ram_code(data)) goto do_switch_checked;
            bc_safe_buf_data = data;
            NEXT;
          }
          NEXT_ADV(2);
        }
      }
      goto do_call_global;
    }

    CASE(LBM_BC_BUFSET_16) {
      lbm_value *a = sp - 3;
      lbm_array_header_t *arr = bc_dec_array_rw_ram(heap_ram, a[0]);
      if (BC_LIKELY(arr && BC_BOTH_I(a[1], a[2]))) {
        lbm_int idx = lbm_dec_i(a[1]);
        if (BC_LIKELY(idx >= 0 && (lbm_uint)idx + 2u <= arr->size)) {
          uint8_t *data = (uint8_t *)arr->data;
          bc_wr_u16_be(data + idx, (uint16_t)lbm_dec_i(a[2]));
          a[0] = ENC_SYM_TRUE;
          sp = a + 1;
          if (BC_UNLIKELY(bc_ram_code_bloom != 0u && data != bc_safe_buf_data)) {
            ip += 2;
            if (bc_bufset_check_ram_code(data)) goto do_switch_checked;
            bc_safe_buf_data = data;
            NEXT;
          }
          NEXT_ADV(2);
        }
      }
      goto do_call_global;
    }

    CASE(LBM_BC_BUFSET_F32) {
      int r = bc_bufset_f32_try(sp);
      if (BC_LIKELY(r != 0)) {
        sp -= 2;
        ip += 2;
        if (BC_UNLIKELY(r == 2)) goto do_switch_checked;
        NEXT;
      }
      goto do_call_global;
    }

      /* Inlined byte-buffer ops with local buffer and u8 offset (0..127) */
#define FAST_BUFGET_I(OP_NAME, NBYTES, READ_EXPR)                       \
    CASE(OP_NAME) {                                                     \
      lbm_array_header_t *arr = bc_dec_array_r_ram(heap_ram, L[ip[1]]); \
      lbm_uint off = ip[2];                                             \
      if (BC_LIKELY(arr && ((NBYTES) == 1u ? (off < arr->size) : (off + (NBYTES) <= arr->size)))) { \
        const uint8_t *d = (const uint8_t *)arr->data + off;            \
        *sp++ = (READ_EXPR);                                            \
        NEXT_ADV(3);                                                    \
      }                                                                 \
      lbm_uint ci = ip[0], bs = ip[1];                                  \
      ip += 3;                                                          \
      PACK_ST();                                                        \
      if (BC_LIKELY(bc_bufget_i_slow(ctx, &st, ci, bs, off))) goto do_unpack_next; \
      return;                                                           \
    }

    FAST_BUFGET_I(LBM_BC_BUFGET_U8_I,  1u, lbm_enc_i((lbm_int)d[0]))
    FAST_BUFGET_I(LBM_BC_BUFGET_U16_I, 2u, lbm_enc_i((lbm_int)bc_rd_u16_be(d)))
    FAST_BUFGET_I(LBM_BC_BUFGET_I16_I, 2u, lbm_enc_i((int16_t)bc_rd_u16_be(d)))

    CASE(LBM_BC_BUFGET_F32_I) {
      if (BC_LIKELY(bc_bufget_f32_i_try(ctx, sp, L[ip[1]], ip[2]))) {
        sp++;
        BC_IP_BARRIER(ip);
        ip += 3;
        NEXT;
      }
      lbm_uint ci = ip[0], bs = ip[1], off = ip[2];
      ip += 3;
      PACK_ST();
      if (BC_LIKELY(bc_bufget_i_slow(ctx, &st, ci, bs, off))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_BUFSET_8_I) {
      lbm_array_header_t *arr = bc_dec_array_rw_ram(heap_ram, L[ip[1]]);
      lbm_uint off = ip[2];
      lbm_value val = sp[-1];
      if (BC_LIKELY(arr && BC_IS_I(val) && off < arr->size)) {
        uint8_t *data = (uint8_t *)arr->data;
        data[off] = (uint8_t)lbm_dec_i(val);
        sp[-1] = ENC_SYM_TRUE;
        if (BC_UNLIKELY(bc_ram_code_bloom != 0u && data != bc_safe_buf_data)) {
          ip += 3;
          if (bc_bufset_check_ram_code(data)) goto do_switch_checked;
          bc_safe_buf_data = data;
          NEXT;
        }
        NEXT_ADV(3);
      }
      lbm_uint ci = ip[0], bs = ip[1];
      ip += 3;
      PACK_ST();
      if (BC_LIKELY(bc_bufset_i_slow(ctx, &st, ci, bs, off))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_BUFSET_16_I) {
      lbm_array_header_t *arr = bc_dec_array_rw_ram(heap_ram, L[ip[1]]);
      lbm_uint off = ip[2];
      lbm_value val = sp[-1];
      if (BC_LIKELY(arr && BC_IS_I(val) && off + 2u <= arr->size)) {
        uint8_t *data = (uint8_t *)arr->data;
        bc_wr_u16_be(data + off, (uint16_t)lbm_dec_i(val));
        sp[-1] = ENC_SYM_TRUE;
        if (BC_UNLIKELY(bc_ram_code_bloom != 0u && data != bc_safe_buf_data)) {
          ip += 3;
          if (bc_bufset_check_ram_code(data)) goto do_switch_checked;
          bc_safe_buf_data = data;
          NEXT;
        }
        NEXT_ADV(3);
      }
      lbm_uint ci = ip[0], bs = ip[1];
      ip += 3;
      PACK_ST();
      if (BC_LIKELY(bc_bufset_i_slow(ctx, &st, ci, bs, off))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_BUFSET_F32_I) {
      int r = bc_bufset_f32_i_try(L[ip[1]], ip[2], sp[-1]);
      if (BC_LIKELY(r != 0)) {
        sp[-1] = ENC_SYM_TRUE;
        BC_IP_BARRIER(ip);
        ip += 3;
        if (BC_UNLIKELY(r == 2)) goto do_switch_checked;
        NEXT;
      }
      lbm_uint ci = ip[0], bs = ip[1], off = ip[2];
      ip += 3;
      PACK_ST();
      if (BC_LIKELY(bc_bufset_i_slow(ctx, &st, ci, bs, off))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_CALL_EXT) {
      lbm_uint ci = RD_U8();
      lbm_uint argc = RD_U8();
      PACK_ST();
      if (BC_LIKELY(bc_call_ext_op(ctx, &st, consts[ci], argc))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_CALL_FUND) {
      lbm_uint ci = RD_U8();
      lbm_uint argc = RD_U8();
      lbm_value sym = consts[ci];
      if (BC_LIKELY(sym == ENC_SYM_IS_LIST && argc == 1u)) {
        lbm_value v = sp[-1];
        sp[-1] = BC_BOOL(lbm_is_cons(v) || lbm_is_symbol_nil(v));
        NEXT;
      }
      PACK_ST();
      if (BC_LIKELY(bc_call_fund_op(ctx, &st, sym, argc))) goto do_unpack_next;
      return;
    }

      /* ============================================================ */
      /* Tier 3: Cold / infrequent opcodes                            */

    CASE(LBM_BC_PUSH_CONST_W) { lbm_uint i = bc_rd_u16_at(ip); *sp++ = consts[i]; NEXT_ADV(2); }
    CASE(LBM_BC_SLIDE) {
      lbm_uint n = ip[0];
      sp[-1 - (ptrdiff_t)n] = sp[-1];
      sp -= n;
      NEXT_ADV(1);
    }
    CASE(LBM_BC_DEFINE_GLOBAL) {
      lbm_uint ci = RD_U8();
      bc_define_global_slow(ctx, sp, consts[ci], sp[-1]);
    } COLD_NEXT;

    CASE(LBM_BC_JMP_NIL_KEEP) {
      if (lbm_is_symbol_nil(sp[-1])) {
        int32_t off = RD_I16();
        JUMP_OFF(off);
      } else {
        sp--;
        ip += 2;
      }
    } NEXT;

    CASE(LBM_BC_JMP_NNIL_KEEP) {
      if (!lbm_is_symbol_nil(sp[-1])) {
        int32_t off = RD_I16();
        JUMP_OFF(off);
      } else {
        sp--;
        ip += 2;
      }
    } NEXT;

    CASE(LBM_BC_TRAP_BEGIN) {
      int32_t off = RD_I16();
      sp = bc_trap_begin_op(ctx, sp, (lbm_uint)((lbm_int)PC() + off), FP_IX, HDR_IX);
    } COLD_NEXT;

    CASE(LBM_BC_TRAP_END) {
      sp = bc_trap_end_op(ctx, sp, HDR_PTR[HDR_CHUNK]);
    } COLD_NEXT;

    CASE(LBM_BC_ATOMIC_BEGIN) { SYNC(); lbm_eval_set_atomic(true); } COLD_NEXT;
    CASE(LBM_BC_ATOMIC_END)   { lbm_eval_set_atomic(false); } COLD_NEXT;

    CASE(LBM_BC_CALL_APPFUN) {
      lbm_uint ci = RD_U8();
      lbm_uint argc = RD_U8();
      bc_call_appfun_op(ctx, sp, consts[ci], argc, PC(), FP_IX, HDR_IX);
      return;
    }

    default:
#ifdef BC_THREADED
    lbl_bc_bad_op:
#endif
      bc_malformed(ctx, IX(sp), HDR_PTR[HDR_CHUNK]);
    }
  }

do_unpack_next:
  UNPACK_ST();
  COLD_NEXT;

do_call_global_miss: {
  BC_IP_BARRIER(ip);
  lbm_uint ci = ip[0];
  lbm_uint argc = ip[1];
  ip += 2;
#ifndef LBM_ALWAYS_GC
  lbm_value sym = consts[ci];
  lbm_uint s = lbm_dec_sym(sym);
  if (BC_LIKELY(s < RUNTIME_SYMBOLS_START &&
                SYMBOL_KIND(s) == SYMBOL_KIND_EXTENSION)) {
    lbm_uint ix = SYMBOL_IX(s);
    if (BC_LIKELY(ix < lbm_get_max_extensions() && lbm_extension_is_pure(ix))) {
      extension_fptr ext_f = extension_table[ix].fptr;
      if (BC_LIKELY(ext_f != NULL)) {
        lbm_value *args = sp - argc;
        lbm_value res = ext_f(args, argc);
        if (BC_LIKELY(!lbm_is_error(res))) {
          args[0] = res;
          sp = args + 1;
          NEXT;
        }
      }
    }
  }
#endif
  PACK_ST();
  if (BC_LIKELY(bc_call_global_slow(ctx, &st, ci, argc))) goto do_unpack_next;
  return;
}

do_jn_taken: {
  int32_t off = bc_rd_i16_at(ip + 2);
  ip += 4;
  JUMP_OFF(off);
} NEXT;

do_jn2_taken: {
  int32_t off = RD_I16();
  JUMP_OFF(off);
} NEXT;

do_addi_j_taken: {
  int32_t off = bc_rd_i16_at(ip + 3);
  ip += 5;
  JUMP_OFF_BACK(off);
} NEXT;

do_switch_checked: {
  lbm_uint cur_pc = PC();
  SYNC();
  bc_run_checked(ctx, FP_IX, HDR_IX, cur_pc);
  return;
}

do_budget_check:
  if (BC_LIKELY(lbm_eval_quota_remaining())) {
    budget = LBM_BC_BURST;
    NEXT;
  }
  ctx->K.sp = push_exit_record(ctx, IX(sp), PC(), FP_IX, HDR_IX, LBM_BC_CONTINUE);
  ctx->app_cont = true;
  return;

#undef IX
#undef FP_IX
#undef HDR_PTR
#undef HDR_IX
#undef PC
#undef SYNC
#undef BC_ENC_FP
#undef BC_ENC_HDR
#undef BC_IP_BARRIER
#undef RD_U8
#undef RD_I8
#undef RD_U16
#undef RD_I16
#undef PACK_ST
#undef UNPACK_ST
#undef TICK_BUDGET
#undef JUMP_OFF
#undef JUMP_OFF_BACK
#undef FAST_CMP
#undef FAST_JN_LI
#undef FAST_JN_LL
#undef FAST_JN_LC
#undef FAST_JN_STACK
#undef FAST_BUFGET
#undef FAST_BUFGET_I
#undef CASE
#undef NEXT
#undef NEXT_ADV
#undef COLD_NEXT
}

#ifdef BC_THREADED
#pragma GCC diagnostic pop
#endif
#undef BC_OPCODES

/****************************************************/
/* Compact checked fallback for unverified chunks    */

/* Active operand stack floor in bc_run_checked: prevents popping or
   leaking any live trap record / internal continuation in [ob .. sp). */
static lbm_value *bc_find_trap_ob(lbm_value *ob, lbm_value *sp) {
  for (lbm_value *p = sp; p > ob; ) {
    --p;
    if (BC_UNLIKELY(BC_IS_CONTINUATION(*p))) return p + 1;
  }
  return ob;
}

static BC_NOINLINE BC_OPT_SIZE void bc_run_checked(eval_context_t *ctx,
                                                   lbm_uint fp0, lbm_uint hdr0, lbm_uint pc0) {
  lbm_value *sp = ctx->K.data + ctx->K.sp;
  lbm_value *kend = ctx->K.data + ctx->K.size;
  lbm_value *L;
  lbm_value *ob;
  lbm_value *trap_ob;
  const uint8_t *ip;
  const uint8_t *cend;
  int32_t budget = LBM_BC_BURST;
  bc_chunk_t c;
  lbm_uint c_epoch = 0;
  c.self = ENC_SYM_NIL;

#define IX(p)         ((lbm_uint)((p) - ctx->K.data))
#define FP_IX         IX(L)
#define HDR_IX        (IX(ob) - FRAME_HDR_SIZE)
#define PC()          ((lbm_uint)(ip - c.code))
#define HDR(f)        (ob[(ptrdiff_t)(f) - (ptrdiff_t)FRAME_HDR_SIZE])
#define NLOCALS       ((lbm_uint)(ob - L) - FRAME_HDR_SIZE)
#define SYNC()        (ctx->K.sp = IX(sp))
#define MALFORMED()   bc_malformed(ctx, IX(sp), HDR(HDR_CHUNK))
#define PUSH(v)       do { lbm_value v_ = (v); if (sp >= kend) bc_stack_error(ctx, IX(sp)); *sp++ = v_; } while (0)
#define POP()         ((sp > trap_ob) ? *--sp : (MALFORMED(), ENC_SYM_NIL))
#define NEED_OPS(n)   do { if (sp - trap_ob < (ptrdiff_t)(n)) MALFORMED(); } while (0)
#define NEED_BYTES(n) do { if ((lbm_uint)(cend - ip) < (n)) MALFORMED(); } while (0)
#define RD_U8()       (*ip++)
#define RD_I8()       ((int8_t)*ip++)
#define RD_U16()      (ip += 2, (lbm_uint)ip[-2] | ((lbm_uint)ip[-1] << 8))
#define RD_I16()      ((int16_t)RD_U16())
#define CONST(i)      (((i) < c.nconsts) ? c.consts[(i)] : (MALFORMED(), ENC_SYM_NIL))
#define LOCAL(s)      (*(((s) < NLOCALS) ? &L[(s)] : (MALFORMED(), L)))
#define EXIT(pc, k)   (sp = ctx->K.data + push_exit_record(ctx, IX(sp), (pc), FP_IX, HDR_IX, (k)))
#define LOAD_FRAME(fpi, hdri, pci)                              \
  do {                                                          \
    lbm_uint fp_ = (fpi), hdr_ = (hdri), pc_ = (pci);           \
    if (fp_ > hdr_ || hdr_ > ctx->K.size ||                     \
        ctx->K.size - hdr_ < FRAME_HDR_SIZE)                    \
      bc_malformed(ctx, IX(sp), ENC_SYM_NIL);                   \
    L = ctx->K.data + fp_;                                      \
    ob = ctx->K.data + hdr_ + FRAME_HDR_SIZE;                   \
    if (sp < ob) MALFORMED();                                   \
    if (HDR(HDR_CHUNK) != c.self || c_epoch != bc_checked_epoch) { \
      if (!decode_chunk(HDR(HDR_CHUNK), &c)) MALFORMED();       \
      c_epoch = bc_checked_epoch;                               \
    }                                                           \
    if (hdr_ - fp_ != c.nlocals || pc_ >= c.code_len) MALFORMED(); \
    cend = c.code + c.code_len;                                 \
    ip = c.code + pc_;                                          \
    trap_ob = bc_find_trap_ob(ob, sp);                          \
  } while (0)
#define ENTER_FRAME(fpi)                                        \
  do {                                                          \
    L = ctx->K.data + (fpi);                                    \
    ob = L + c.nlocals + FRAME_HDR_SIZE;                        \
    cend = c.code + c.code_len;                                 \
    ip = c.code;                                                \
    trap_ob = ob;                                               \
  } while (0)
#define RELOAD_FRAME() LOAD_FRAME(FP_IX, HDR_IX, PC())
#define JUMP_TO(off)                                            \
  do {                                                          \
    lbm_int target_ = (lbm_int)PC() + (off);                    \
    if (target_ < 0 || (lbm_uint)target_ >= c.code_len) MALFORMED(); \
    if ((off) < 0 && --budget == 0) {                           \
      if (lbm_eval_quota_remaining()) {                         \
        budget = LBM_BC_BURST;                                  \
      } else {                                                  \
        EXIT((lbm_uint)target_, LBM_BC_CONTINUE);               \
        SYNC();                                                 \
        ctx->app_cont = true;                                   \
        return;                                                 \
      }                                                         \
    }                                                           \
    ip = c.code + target_;                                      \
  } while (0)

  LOAD_FRAME(fp0, hdr0, pc0);

  for (;;) {
    if (BC_UNLIKELY(c_epoch != bc_checked_epoch)) RELOAD_FRAME();
    if (BC_UNLIKELY(cend - ip < LBM_BC_MAX_INSTR_LEN)) {
      if (ip >= cend) MALFORMED();
      unsigned int len = lbm_bc_instr_len(*ip);
      if (len == 0) MALFORMED();
      NEED_BYTES(len);
    }
    uint8_t op = *ip++;

    switch (op) {
    case LBM_BC_PUSH_NIL: PUSH(ENC_SYM_NIL); continue;
    case LBM_BC_PUSH_T:   PUSH(ENC_SYM_TRUE); continue;
    case LBM_BC_PUSH_I8:  { lbm_int v = RD_I8(); PUSH(lbm_enc_i(v)); } continue;
    case LBM_BC_PUSH_CONST: { lbm_uint i = RD_U8(); PUSH(CONST(i)); } continue;
    case LBM_BC_PUSH_CONST_W: { lbm_uint i = RD_U16(); PUSH(CONST(i)); } continue;
    case LBM_BC_POP: (void)POP(); continue;
    case LBM_BC_DUP: { NEED_OPS(1); lbm_value v = sp[-1]; PUSH(v); } continue;
    case LBM_BC_SLIDE: {
      lbm_uint n = RD_U8();
      NEED_OPS(n + 1u);
      sp[-1 - (ptrdiff_t)n] = sp[-1];
      sp -= n;
    } continue;

    case LBM_BC_GET_LOCAL: { lbm_uint s = RD_U8(); PUSH(LOCAL(s)); } continue;
    case LBM_BC_SET_LOCAL: {
      lbm_uint s = RD_U8();
      lbm_value *d = &LOCAL(s);
      *d = POP();
    } continue;
    case LBM_BC_TEE_LOCAL: {
      lbm_uint s = RD_U8();
      NEED_OPS(1);
      lbm_value *d = &LOCAL(s);
      *d = sp[-1];
    } continue;
    case LBM_BC_GET_GLOBAL: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      if (!lbm_is_symbol(sym)) MALFORMED();
      if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) { PUSH(sym); continue; }
      lbm_cons_t *pair = bc_gcache_get(sym);
      if (pair) { PUSH(pair->cdr); continue; }
      bc_exit_unbound_sym(ctx, sp, PC(), FP_IX, HDR_IX, sym, LBM_BC_RESUME);
      return;
    }
    case LBM_BC_SETQ_GLOBAL:
    case LBM_BC_SETQ_GLOBAL_POP: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      NEED_OPS(1);
      if (!lbm_is_symbol(sym) || lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) MALFORMED();
      lbm_cons_t *pair = bc_gcache_get(sym);
      if (!pair) bc_unbound_error(ctx, sp, sym);
      pair->cdr = sp[-1];
      if (op == LBM_BC_SETQ_GLOBAL_POP) sp--;
    } continue;
    case LBM_BC_DEFINE_GLOBAL: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      NEED_OPS(1);
      if (!lbm_is_symbol(sym)) MALFORMED();
      if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) {
        SYNC();
        lbm_set_error_reason((char*)lbm_error_str_built_in);
        lbm_eval_error(ENC_SYM_EERROR, sym);
      }
      bc_define_global_slow(ctx, sp, sym, sp[-1]);
    } continue;

    case LBM_BC_JMP: { lbm_int off = RD_I16(); JUMP_TO(off); } continue;
    case LBM_BC_TRAP_BEGIN: {
      lbm_int off = RD_I16();
      lbm_int target = (lbm_int)PC() + off;
      if (off < 0 || (lbm_uint)target >= c.code_len) MALFORMED();
      sp = bc_trap_begin_op(ctx, sp, (lbm_uint)target, FP_IX, HDR_IX);
      trap_ob = sp;
    } continue;
    case LBM_BC_TRAP_END: {
      if (sp != trap_ob + 1 || trap_ob < ob + 3u + EXIT_RECORD_SIZE) MALFORMED();
      sp = bc_trap_end_op(ctx, sp, HDR(HDR_CHUNK));
      trap_ob = bc_find_trap_ob(ob, sp);
    } continue;
    case LBM_BC_ATOMIC_BEGIN: { SYNC(); lbm_eval_set_atomic(true); } continue;
    case LBM_BC_ATOMIC_END:   { lbm_eval_set_atomic(false); } continue;
    case LBM_BC_JMP_NIL: {
      lbm_int off = RD_I16();
      if (lbm_is_symbol_nil(POP())) JUMP_TO(off);
    } continue;
    case LBM_BC_JMP_NIL_KEEP: {
      lbm_int off = RD_I16();
      NEED_OPS(1);
      if (lbm_is_symbol_nil(sp[-1])) JUMP_TO(off); else sp--;
    } continue;
    case LBM_BC_JMP_NNIL_KEEP: {
      lbm_int off = RD_I16();
      NEED_OPS(1);
      if (!lbm_is_symbol_nil(sp[-1])) JUMP_TO(off); else sp--;
    } continue;
    case LBM_BC_JMP_LOCAL_NIL:
    case LBM_BC_JMP_LOCAL_NNIL: {
      lbm_uint s = RD_U8();
      lbm_int off = RD_I16();
      lbm_value v = LOCAL(s);
      bool is_nil = lbm_is_symbol_nil(v);
      if (op == LBM_BC_JMP_LOCAL_NIL ? is_nil : !is_nil) JUMP_TO(off);
    } continue;
    case LBM_BC_UNCONS_JMP: {
      lbm_uint s = RD_U8(), cd = RD_U8(), td = RD_U8();
      lbm_int off = RD_I16();
      lbm_value v = LOCAL(s);
      lbm_value *cp = &LOCAL(cd);
      lbm_value *tp = &LOCAL(td);
      if (lbm_is_cons(v)) {
        lbm_cons_t *cell = lbm_ref_cell(v);
        lbm_value h = cell->car, tl = cell->cdr;
        *cp = h;
        *tp = tl;
      } else {
        JUMP_TO(off);
      }
    } continue;

    case LBM_BC_CALL_FUND: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_uint argc = RD_U8();
      NEED_OPS(argc);
      lbm_uint s = lbm_is_symbol(sym) ? lbm_dec_sym(sym) : 0;
      if (SYMBOL_KIND(s) != SYMBOL_KIND_FUNDAMENTAL ||
          SYMBOL_IX(s) >= lbm_num_fundamentals) MALFORMED();
      SYNC();
      lbm_value res = call_with_gc(fundamental_table[SYMBOL_IX(s)], sp - argc, argc, sym);
      sp -= argc;
      if (!fundamental_is_pure(SYMBOL_IX(s), argc)) {
        bc_invalidate_mut();
        RELOAD_FRAME();
      }
      PUSH(res);
    } continue;

#define CHK_CALL_EXT(F, SYM, ARGC)                                      \
      {                                                                 \
        SYNC();                                                         \
        lbm_value res = call_with_gc((F), sp - (ARGC), (ARGC), (SYM));  \
        sp -= (ARGC);                                                   \
        if (lbm_eval_handle_blocking_extension()) {                     \
          EXIT(PC(), LBM_BC_RESUME);                                    \
          SYNC();                                                       \
          return;                                                       \
        }                                                               \
        if (!lbm_extension_is_pure(SYMBOL_IX(lbm_dec_sym(SYM)))) {      \
          bc_invalidate_mut();                                          \
          RELOAD_FRAME();                                               \
        }                                                               \
        PUSH(res);                                                      \
      } continue;

    case LBM_BC_CALL_EXT: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_uint argc = RD_U8();
      NEED_OPS(argc);
      lbm_uint s = lbm_is_symbol(sym) ? lbm_dec_sym(sym) : 0;
      if (SYMBOL_KIND(s) != SYMBOL_KIND_EXTENSION ||
          SYMBOL_IX(s) >= lbm_get_max_extensions()) MALFORMED();
      extension_fptr f = extension_table[SYMBOL_IX(s)].fptr;
      if (!f) MALFORMED();
      CHK_CALL_EXT(f, sym, argc)
    }

    case LBM_BC_CALL_APPFUN: {
      lbm_uint ci = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_uint argc = RD_U8();
      NEED_OPS(argc);
      lbm_uint s = lbm_is_symbol(sym) ? lbm_dec_sym(sym) : 0;
      if (SYMBOL_KIND(s) != SYMBOL_KIND_APPFUN ||
          SYMBOL_IX(s) >= lbm_eval_num_apply_funs()) MALFORMED();
      if (sp + EXIT_RECORD_SIZE + 1u >= kend) bc_stack_error(ctx, IX(sp));
      bc_call_appfun_op(ctx, sp, sym, argc, PC(), FP_IX, HDR_IX);
      return;
    }

    case LBM_BC_CALL_GLOBAL:
    case LBM_BC_TAIL_CALL_GLOBAL:
    case LBM_BC_CALL:
    case LBM_BC_TAIL_CALL: {
    chk_call_global:;
      lbm_uint instr_pc = PC() - 1u;
      bool is_tail = (op == LBM_BC_TAIL_CALL_GLOBAL || op == LBM_BC_TAIL_CALL);
      lbm_value fun;
      lbm_uint argc;
      lbm_value *base;

      if (op == LBM_BC_CALL_GLOBAL || op == LBM_BC_TAIL_CALL_GLOBAL) {
        lbm_uint ci = RD_U8();
        lbm_value sym = CONST(ci);
        argc = RD_U8();
        NEED_OPS(argc);
        base = sp - argc;
        if (!lbm_is_symbol(sym)) MALFORMED();
        if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) {
          lbm_uint s = lbm_dec_sym(sym);
          if (op == LBM_BC_CALL_GLOBAL && SYMBOL_KIND(s) == SYMBOL_KIND_EXTENSION &&
              SYMBOL_IX(s) < lbm_get_max_extensions() && extension_table[SYMBOL_IX(s)].fptr) {
            CHK_CALL_EXT(extension_table[SYMBOL_IX(s)].fptr, sym, argc)
          }
          fun = sym;
        } else {
          lbm_cons_t *pair = bc_gcache_get(sym);
          if (!pair) {
            bc_exit_unbound_sym(ctx, sp, instr_pc, FP_IX, HDR_IX, sym, LBM_BC_CONTINUE);
            return;
          }
          fun = pair->cdr;
        }
      } else {
        argc = RD_U8();
        NEED_OPS(argc + 1u);
        base = sp - argc;
        fun = base[-1];
        move_down(base - 1, base, argc);
        base--;
        sp--;
      }

      bc_chunk_t nc;
      const bc_chunk_t *cc = &c;
      lbm_uint dec_epoch = c_epoch;
      if (fun != c.self || c_epoch != bc_checked_epoch) {
        dec_epoch = bc_checked_epoch;
        cc = decode_chunk(fun, &nc) ? &nc : NULL;
      }

      if (!is_tail) {
        if (cc) {
          if (--budget == 0) {
            if (lbm_eval_quota_remaining()) {
              budget = LBM_BC_BURST;
            } else {
              if (op == LBM_BC_CALL) {
                memmove(base + 1, base, argc * sizeof(lbm_uint));
                *base = fun;
                sp++;
              }
              EXIT(instr_pc, LBM_BC_CONTINUE);
              SYNC();
              ctx->app_cont = true;
              return;
            }
          }
          lbm_uint b = IX(base);
          lbm_uint nsp = push_frame(ctx, fun, cc, b, argc,
                                    lbm_enc_u(PC()), lbm_enc_u(FP_IX), lbm_enc_u(HDR_IX));
          sp = ctx->K.data + nsp;
          if (cc != &c) { c = nc; c_epoch = dec_epoch; }
          SYNC();
          ENTER_FRAME(b);
          continue;
        }
        exit_apply(ctx, IX(base), argc, fun, true, PC(), FP_IX, HDR_IX);
        return;
      }

      if (trap_ob != ob) MALFORMED();
      lbm_value ret_pc     = HDR(HDR_RET_PC);
      lbm_value caller_fp  = HDR(HDR_CALLER_FP);
      lbm_value caller_hdr = HDR(HDR_CALLER_HDR);
      move_down(L, base, argc);
      sp = L + argc;
      lbm_uint f = FP_IX;
      if (cc) {
        lbm_uint nsp = push_frame(ctx, fun, cc, f, argc, ret_pc, caller_fp, caller_hdr);
        sp = ctx->K.data + nsp;
        if (cc != &c) { c = nc; c_epoch = dec_epoch; }
        SYNC();
        ENTER_FRAME(f);
        if (--budget == 0) {
          if (lbm_eval_quota_remaining()) {
            budget = LBM_BC_BURST;
          } else {
            EXIT(0, LBM_BC_CONTINUE);
            SYNC();
            ctx->app_cont = true;
            return;
          }
        }
        continue;
      }
      if (lbm_is_symbol_nil(caller_hdr)) {
        exit_apply(ctx, f, argc, fun, false, 0, 0, 0);
      } else {
        exit_apply(ctx, f, argc, fun, true,
                   lbm_dec_u(ret_pc), lbm_dec_u(caller_fp), lbm_dec_u(caller_hdr));
      }
      return;
    }

    case LBM_BC_RETURN: {
      if (trap_ob != ob) MALFORMED();
      lbm_value r = POP();
      lbm_value ret_pc     = HDR(HDR_RET_PC);
      lbm_value caller_fp  = HDR(HDR_CALLER_FP);
      lbm_value caller_hdr = HDR(HDR_CALLER_HDR);
      sp = L;
      if (lbm_is_symbol_nil(caller_hdr)) {
        SYNC();
        ctx->r = r;
        ctx->app_cont = true;
        return;
      }
      LOAD_FRAME(lbm_dec_u(caller_fp), lbm_dec_u(caller_hdr), lbm_dec_u(ret_pc));
      PUSH(r);
    } continue;

    case LBM_BC_ADD:
      NEED_OPS(2);
      if (BC_BOTH_I(sp[-2], sp[-1])) sp[-2] = (sp[-2] - LBM_TYPE_I) + sp[-1];
      else sp[-2] = bc_add_slow(ctx, sp - 2, sp[-2], sp[-1]);
      sp--; continue;
    case LBM_BC_SUB:
      NEED_OPS(2);
      if (BC_BOTH_I(sp[-2], sp[-1])) sp[-2] = (sp[-2] - sp[-1]) + LBM_TYPE_I;
      else sp[-2] = bc_sub_slow(ctx, sp - 2, sp[-2], sp[-1]);
      sp--; continue;
    case LBM_BC_MUL:
      NEED_OPS(2);
      if (BC_BOTH_I(sp[-2], sp[-1])) sp[-2] = ((sp[-2] - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(sp[-1])) | LBM_TYPE_I;
      else sp[-2] = bc_mul_slow(ctx, sp - 2, sp[-2], sp[-1]);
      sp--; continue;
    case LBM_BC_DIV:    NEED_OPS(2); sp[-2] = bc_div_slow(ctx, sp - 2, sp[-2], sp[-1]); sp--; continue;
    case LBM_BC_MOD:    NEED_OPS(2); sp[-2] = bc_mod_slow(ctx, sp); sp--; continue;
    case LBM_BC_LT:     NEED_OPS(2); sp[-2] = bc_lt_slow(ctx, sp); sp--; continue;
    case LBM_BC_GT:     NEED_OPS(2); sp[-2] = bc_gt_slow(ctx, sp); sp--; continue;
    case LBM_BC_LE:     NEED_OPS(2); sp[-2] = bc_le_slow(ctx, sp); sp--; continue;
    case LBM_BC_GE:     NEED_OPS(2); sp[-2] = bc_ge_slow(ctx, sp); sp--; continue;
    case LBM_BC_NUM_EQ: NEED_OPS(2); sp[-2] = bc_num_eq_slow(ctx, sp); sp--; continue;
    case LBM_BC_EQ:     NEED_OPS(2); sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_EQ)); sp--; continue;
    case LBM_BC_SHL:    NEED_OPS(2); sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_SHL)); sp--; continue;
    case LBM_BC_SHR:    NEED_OPS(2); sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_SHR)); sp--; continue;
    case LBM_BC_BAND:   NEED_OPS(2); sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_AND)); sp--; continue;
    case LBM_BC_BOR:    NEED_OPS(2); sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_OR)); sp--; continue;
    case LBM_BC_BXOR:   NEED_OPS(2); sp[-2] = bc_binop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_XOR)); sp--; continue;
    case LBM_BC_BNOT:   NEED_OPS(1); sp[-1] = bc_unop_fund_slow(ctx, sp, SYMBOL_IX(SYM_BITWISE_NOT)); continue;
    case LBM_BC_NOT:    NEED_OPS(1); sp[-1] = BC_BOOL(lbm_is_symbol_nil(sp[-1])); continue;
    case LBM_BC_CAR:    NEED_OPS(1); sp[-1] = bc_unop_fund_slow(ctx, sp, SYMBOL_IX(SYM_CAR)); continue;
    case LBM_BC_CDR:    NEED_OPS(1); sp[-1] = bc_unop_fund_slow(ctx, sp, SYMBOL_IX(SYM_CDR)); continue;
    case LBM_BC_CONS:   NEED_OPS(2); sp[-2] = bc_cons_slow(ctx, sp); sp--; continue;

    case LBM_BC_BUFGET_U8: case LBM_BC_BUFGET_I8:
    case LBM_BC_BUFGET_U16: case LBM_BC_BUFGET_I16:
    case LBM_BC_BUFSET_8: case LBM_BC_BUFSET_16:
    case LBM_BC_BUFGET_F32: case LBM_BC_BUFSET_F32:
      op = LBM_BC_CALL_GLOBAL;
      goto chk_call_global;

    case LBM_BC_BUFGET_U8_I: case LBM_BC_BUFGET_U16_I:
    case LBM_BC_BUFGET_I16_I: case LBM_BC_BUFGET_F32_I: {
      lbm_uint instr_pc = PC() - 1u;
      lbm_uint ci = RD_U8(), bs = RD_U8(), off = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_value bv = LOCAL(bs);
      if (!lbm_is_symbol(sym)) MALFORMED();
      lbm_uint s = lbm_dec_sym(sym);
      PUSH(bv);
      PUSH(lbm_enc_i((lbm_int)off));
      if (s < RUNTIME_SYMBOLS_START && SYMBOL_KIND(s) == SYMBOL_KIND_EXTENSION &&
          SYMBOL_IX(s) < lbm_get_max_extensions() && extension_table[SYMBOL_IX(s)].fptr) {
        CHK_CALL_EXT(extension_table[SYMBOL_IX(s)].fptr, sym, 2u)
      }
      lbm_value fun;
      if (s < RUNTIME_SYMBOLS_START) {
        fun = sym;
      } else {
        lbm_cons_t *pair = bc_gcache_get(sym);
        if (!pair) {
          sp -= 2;
          bc_exit_unbound_sym(ctx, sp, instr_pc, FP_IX, HDR_IX, sym, LBM_BC_CONTINUE);
          return;
        }
        fun = pair->cdr;
      }
      exit_apply(ctx, IX(sp - 2), 2u, fun, true, PC(), FP_IX, HDR_IX);
      return;
    }

    case LBM_BC_BUFSET_8_I: case LBM_BC_BUFSET_16_I: case LBM_BC_BUFSET_F32_I: {
      lbm_uint instr_pc = PC() - 1u;
      lbm_uint ci = RD_U8(), bs = RD_U8(), off = RD_U8();
      lbm_value sym = CONST(ci);
      lbm_value bv = LOCAL(bs);
      NEED_OPS(1);
      if (!lbm_is_symbol(sym)) MALFORMED();
      lbm_uint s = lbm_dec_sym(sym);
      lbm_value val = sp[-1];
      sp[-1] = bv;
      PUSH(lbm_enc_i((lbm_int)off));
      PUSH(val);
      if (s < RUNTIME_SYMBOLS_START && SYMBOL_KIND(s) == SYMBOL_KIND_EXTENSION &&
          SYMBOL_IX(s) < lbm_get_max_extensions() && extension_table[SYMBOL_IX(s)].fptr) {
        CHK_CALL_EXT(extension_table[SYMBOL_IX(s)].fptr, sym, 3u)
      }
      lbm_value fun;
      if (s < RUNTIME_SYMBOLS_START) {
        fun = sym;
      } else {
        lbm_cons_t *pair = bc_gcache_get(sym);
        if (!pair) {
          sp -= 2;
          sp[-1] = val;
          bc_exit_unbound_sym(ctx, sp, instr_pc, FP_IX, HDR_IX, sym, LBM_BC_CONTINUE);
          return;
        }
        fun = pair->cdr;
      }
      exit_apply(ctx, IX(sp - 3), 3u, fun, true, PC(), FP_IX, HDR_IX);
      return;
    }

    case LBM_BC_MOV_LOCAL: {
      lbm_uint d = RD_U8();
      lbm_uint s = RD_U8();
      lbm_value *dp = &LOCAL(d);
      *dp = LOCAL(s);
    } continue;
    case LBM_BC_MOV_LC: {
      lbm_uint d = RD_U8();
      lbm_uint ci = RD_U8();
      lbm_value *dp = &LOCAL(d);
      *dp = CONST(ci);
    } continue;
    case LBM_BC_MOV_LI: {
      lbm_uint d = RD_U8();
      lbm_int k = RD_I8();
      lbm_value *dp = &LOCAL(d);
      *dp = lbm_enc_i(k);
    } continue;

    case LBM_BC_ADD_I8:
    case LBM_BC_SUB_I8:
    case LBM_BC_MUL_I8: {
      lbm_int k = RD_I8();
      NEED_OPS(1);
      if (sp + 1 >= kend) bc_stack_error(ctx, IX(sp));
      sp[-1] = (op == LBM_BC_ADD_I8) ? bc_add_slow(ctx, sp - 1, sp[-1], lbm_enc_i(k))
             : (op == LBM_BC_SUB_I8) ? bc_sub_slow(ctx, sp - 1, sp[-1], lbm_enc_i(k))
             : bc_mul_slow(ctx, sp - 1, sp[-1], lbm_enc_i(k));
    } continue;

    case LBM_BC_PUSH_ADDI:
    case LBM_BC_PUSH_SUBI:
    case LBM_BC_PUSH_MULI: {
      lbm_uint s = RD_U8();
      lbm_int k = RD_I8();
      lbm_value v = LOCAL(s);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      lbm_value kv = lbm_enc_i(k);
      lbm_value r = (op == LBM_BC_PUSH_ADDI) ? bc_add_slow(ctx, sp, v, kv)
                  : (op == LBM_BC_PUSH_SUBI) ? bc_sub_slow(ctx, sp, v, kv)
                  : bc_mul_slow(ctx, sp, v, kv);
      PUSH(r);
    } continue;

    case LBM_BC_PUSH_ADD_LL:
    case LBM_BC_PUSH_SUB_LL: {
      lbm_uint a = RD_U8(), b = RD_U8();
      lbm_value av = LOCAL(a), bv = LOCAL(b);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      lbm_value r = (op == LBM_BC_PUSH_ADD_LL) ? bc_add_slow(ctx, sp, av, bv)
                                              : bc_sub_slow(ctx, sp, av, bv);
      PUSH(r);
    } continue;

    case LBM_BC_ADD_LLL:
    case LBM_BC_SUB_LLL: {
      lbm_uint d = RD_U8(), a = RD_U8(), b = RD_U8();
      lbm_value *dp = &LOCAL(d);
      lbm_value av = LOCAL(a), bv = LOCAL(b);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      *dp = (op == LBM_BC_ADD_LLL) ? bc_add_slow(ctx, sp, av, bv)
                                   : bc_sub_slow(ctx, sp, av, bv);
    } continue;

    case LBM_BC_ADD_LLC: {
      lbm_uint d = RD_U8(), s = RD_U8(), ci = RD_U8();
      lbm_value *dp = &LOCAL(d);
      lbm_value av = LOCAL(s), bv = CONST(ci);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      *dp = bc_add_slow(ctx, sp, av, bv);
    } continue;

    case LBM_BC_SUB_LCL: {
      lbm_uint d = RD_U8(), ci = RD_U8(), s = RD_U8();
      lbm_value *dp = &LOCAL(d);
      lbm_value av = CONST(ci), bv = LOCAL(s);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      *dp = bc_sub_slow(ctx, sp, av, bv);
    } continue;

    case LBM_BC_PUSH_MUL_LC:
    case LBM_BC_PUSH_SUB_LC: {
      lbm_uint s = RD_U8(), ci = RD_U8();
      lbm_value av = LOCAL(s), bv = CONST(ci);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      lbm_value r = (op == LBM_BC_PUSH_MUL_LC) ? bc_mul_slow(ctx, sp, av, bv)
                                               : bc_sub_slow(ctx, sp, av, bv);
      PUSH(r);
    } continue;

    case LBM_BC_ADD_TO_LOCAL: {
      lbm_uint d = RD_U8();
      NEED_OPS(1);
      lbm_value *dp = &LOCAL(d);
      if (sp + 1 >= kend) bc_stack_error(ctx, IX(sp));
      *dp = bc_add_slow(ctx, sp - 1, *dp, sp[-1]);
      sp--;
    } continue;

    case LBM_BC_MADD_LC: {
      lbm_uint s = RD_U8(), ci = RD_U8();
      NEED_OPS(1);
      lbm_value av = LOCAL(s), bv = CONST(ci);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      sp[0] = av; sp[1] = bv;
      sp[-1] = bc_madd_slow(ctx, sp + 2);
    } continue;

    case LBM_BC_BAND_C: {
      lbm_uint ci = RD_U8();
      NEED_OPS(1);
      lbm_value bv = CONST(ci);
      if (sp + 1 >= kend) bc_stack_error(ctx, IX(sp));
      sp[0] = bv;
      sp[-1] = bc_binop_fund_slow(ctx, sp + 1, SYMBOL_IX(SYM_BITWISE_AND));
    } continue;

    case LBM_BC_PUSH_SHLI:
    case LBM_BC_PUSH_SHRI: {
      lbm_uint s = RD_U8(), sh = RD_U8();
      lbm_value v = LOCAL(s);
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      sp[0] = v; sp[1] = lbm_enc_i((lbm_int)sh);
      lbm_value r = bc_binop_fund_slow(ctx, sp + 2,
                                       SYMBOL_IX(op == LBM_BC_PUSH_SHLI ? SYM_SHL : SYM_SHR));
      PUSH(r);
    } continue;

    case LBM_BC_JNLT: case LBM_BC_JNGT: case LBM_BC_JNLE:
    case LBM_BC_JNGE: case LBM_BC_JNEQ: {
      unsigned int cmp = (unsigned int)(op - LBM_BC_JNLT);
      lbm_int off = RD_I16();
      NEED_OPS(2);
      lbm_value a = sp[-2], b = sp[-1];
      sp -= 2;
      bool ok;
      if (BC_BOTH_I(a, b)) {
        switch (cmp) {
        case 0:  ok = (lbm_int)a <  (lbm_int)b; break;
        case 1:  ok = (lbm_int)a >  (lbm_int)b; break;
        case 2:  ok = (lbm_int)a <= (lbm_int)b; break;
        case 3:  ok = (lbm_int)a >= (lbm_int)b; break;
        default: ok = a == b; break;
        }
      } else {
        if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
        ok = bc_jn_fallback(ctx, sp, a, b, cmp);
      }
      if (!ok) JUMP_TO(off);
    } continue;

    case LBM_BC_MADD:
      NEED_OPS(3);
      sp[-3] = bc_madd_slow(ctx, sp);
      sp -= 2;
      continue;
    case LBM_BC_MSUB:
      NEED_OPS(3);
      sp[-3] = bc_msub_slow(ctx, sp);
      sp -= 2;
      continue;
    case LBM_BC_MADD_LLL: {
      lbm_uint d = RD_U8(), a = RD_U8(), b = RD_U8(), cv = RD_U8();
      lbm_value *dp = &LOCAL(d);
      lbm_value av = LOCAL(a), bv = LOCAL(b), cval = LOCAL(cv);
      if (sp + 3 >= kend) bc_stack_error(ctx, IX(sp));
      sp[0] = cval; sp[1] = av; sp[2] = bv;
      *dp = bc_madd_slow(ctx, sp + 3);
    } continue;
    case LBM_BC_LINCOMB_LCLC: {
      lbm_uint d = RD_U8(), a = RD_U8(), k1 = RD_U8(), b = RD_U8(), k2 = RD_U8();
      lbm_value *dp = &LOCAL(d);
      lbm_value av = LOCAL(a), k1v = CONST(k1), bv = LOCAL(b), k2v = CONST(k2);
      if (sp + 3 >= kend) bc_stack_error(ctx, IX(sp));
      *dp = bc_lincomb_slow(ctx, sp, av, k1v, bv, k2v);
    } continue;

    case LBM_BC_PUSH_MADD_LLL: {
      lbm_uint a = RD_U8(), b = RD_U8(), cv = RD_U8();
      lbm_value av = LOCAL(a), bv = LOCAL(b), cval = LOCAL(cv);
      if (sp + 3 >= kend) bc_stack_error(ctx, IX(sp));
      sp[0] = cval; sp[1] = av; sp[2] = bv;
      lbm_value r = bc_madd_slow(ctx, sp + 3);
      PUSH(r);
    } continue;

    case LBM_BC_FBOX_LOCAL: {
      lbm_uint d = RD_U8(), ci = RD_U8();
      lbm_value *dp = &LOCAL(d);
      lbm_value v = CONST(ci);
      if (BC_IS_F32(v)) {
        *dp = bc_enc_f32_fast(ctx, sp, bc_dec_f32(v));
      } else {
        *dp = v;
      }
    } continue;

    case LBM_BC_FMA_LC_LOCAL: {
      lbm_uint d = RD_U8(), c1 = RD_U8(), c2 = RD_U8();
      lbm_value *dp = &LOCAL(d);
      lbm_value dv = *dp, k1v = CONST(c1), k2v = CONST(c2);
      if (sp + 3 >= kend) bc_stack_error(ctx, IX(sp));
      sp[0] = k2v; sp[1] = dv; sp[2] = k1v;
      *dp = bc_madd_slow(ctx, sp + 3);
    } continue;

    case LBM_BC_MADD_LOCAL: {
      lbm_uint d = RD_U8();
      NEED_OPS(2);
      lbm_value *dp = &LOCAL(d);
      lbm_value dv = *dp, av = sp[-2], bv = sp[-1];
      sp -= 2;
      if (sp + 3 >= kend) bc_stack_error(ctx, IX(sp));
      sp[0] = dv; sp[1] = av; sp[2] = bv;
      *dp = bc_madd_slow(ctx, sp + 3);
    } continue;

    case LBM_BC_FCOPY_LOCAL: {
      lbm_uint d = RD_U8();
      lbm_value *dp = &LOCAL(d);
      if (BC_IS_F32(*dp)) {
        *dp = bc_enc_f32_fast(ctx, sp, bc_dec_f32(*dp));
      }
    } continue;

    case LBM_BC_ADD_JLT_LLL: {
      lbm_uint s = RD_U8(), st_s = RD_U8(), lim_s = RD_U8();
      lbm_int off = RD_I16();
      lbm_value *dp = &LOCAL(s);
      lbm_value a = *dp;
      lbm_value step = LOCAL(st_s);
      lbm_value b = LOCAL(lim_s);
      if (BC_BOTH_I(a, step)) {
        a = (a - LBM_TYPE_I) + step;
      } else {
        if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
        a = bc_add_slow(ctx, sp, a, step);
      }
      *dp = a;
      bool cont;
      if (BC_BOTH_I(a, b)) {
        cont = (lbm_int)a < (lbm_int)b;
      } else {
        if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
        cont = bc_jn_lt_slow(ctx, sp, a, b);
      }
      if (cont) JUMP_TO(off);
    } continue;

    case LBM_BC_ADDI_LOCAL:
    case LBM_BC_SUBI_LOCAL: {
      lbm_uint d = RD_U8();
      lbm_uint s = RD_U8();
      lbm_int k = RD_I8();
      lbm_value *dp = &LOCAL(d);
      lbm_value v = LOCAL(s);
      if (BC_IS_I(v)) {
        *dp = (op == LBM_BC_ADDI_LOCAL) ? (v + ((lbm_uint)k << LBM_VAL_SHIFT))
                                        : (v - ((lbm_uint)k << LBM_VAL_SHIFT));
        continue;
      }
      if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
      *dp = bc_addi_slow(ctx, sp, v, k, op == LBM_BC_SUBI_LOCAL);
    } continue;

    case LBM_BC_ADDI_JLT_LL:
    case LBM_BC_ADDI_JLE_LL:
    case LBM_BC_ADDI_JLT_LI:
    case LBM_BC_ADDI_JLT_LC: {
      lbm_uint s = RD_U8();
      lbm_int k = RD_I8();
      lbm_uint arg2 = RD_U8();
      lbm_int off = RD_I16();
      lbm_value *dp = &LOCAL(s);
      lbm_value b_const = (op == LBM_BC_ADDI_JLT_LC) ? CONST(arg2) : ENC_SYM_NIL;
      lbm_value a = *dp;
      if (BC_IS_I(a)) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
      } else {
        if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
        a = bc_addi_slow(ctx, sp, a, k, false);
      }
      *dp = a;
      lbm_value b = (op == LBM_BC_ADDI_JLT_LI) ? lbm_enc_i((int8_t)arg2)
                  : (op == LBM_BC_ADDI_JLT_LC) ? b_const
                  : LOCAL(arg2);
      bool take;
      if (BC_BOTH_I(a, b)) {
        take = (op == LBM_BC_ADDI_JLE_LL) ? ((lbm_int)a <= (lbm_int)b)
                                          : ((lbm_int)a <  (lbm_int)b);
      } else {
        if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
        take = (op == LBM_BC_ADDI_JLE_LL) ? bc_jn_le_slow(ctx, sp, a, b)
                                          : bc_jn_lt_slow(ctx, sp, a, b);
      }
      if (take) JUMP_TO(off);
    } continue;

    case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
    case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI:
    case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
    case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL:
    case LBM_BC_JNLT_LC: case LBM_BC_JNGT_LC: case LBM_BC_JNLE_LC:
    case LBM_BC_JNGE_LC: {
      bool is_lc = op >= LBM_BC_JNLT_LC;
      bool is_ll = !is_lc && op >= LBM_BC_JNLT_LL;
      unsigned int cmp = is_lc ? (unsigned int)(op - LBM_BC_JNLT_LC)
                       : is_ll ? (unsigned int)(op - LBM_BC_JNLT_LL)
                       :         (unsigned int)(op - LBM_BC_JNLT_LI);
      lbm_uint as = RD_U8();
      lbm_value a = LOCAL(as);
      lbm_value b;
      if (is_lc)      { lbm_uint ci = RD_U8(); b = CONST(ci); }
      else if (is_ll) { lbm_uint bs = RD_U8(); b = LOCAL(bs); }
      else            { b = lbm_enc_i(RD_I8()); }
      lbm_int off = RD_I16();
      bool ok;
      if (BC_BOTH_I(a, b)) {
        switch (cmp) {
        case 0:  ok = (lbm_int)a <  (lbm_int)b; break;
        case 1:  ok = (lbm_int)a >  (lbm_int)b; break;
        case 2:  ok = (lbm_int)a <= (lbm_int)b; break;
        case 3:  ok = (lbm_int)a >= (lbm_int)b; break;
        default: ok = a == b; break;
        }
      } else {
        if (sp + 2 >= kend) bc_stack_error(ctx, IX(sp));
        ok = bc_jn_fallback(ctx, sp, a, b, cmp);
      }
      if (!ok) JUMP_TO(off);
    } continue;

    default:
      MALFORMED();
    }
  }

#undef IX
#undef FP_IX
#undef HDR_IX
#undef PC
#undef HDR
#undef NLOCALS
#undef SYNC
#undef MALFORMED
#undef PUSH
#undef POP
#undef NEED_OPS
#undef NEED_BYTES
#undef RD_U8
#undef RD_I8
#undef RD_U16
#undef RD_I16
#undef CONST
#undef LOCAL
#undef EXIT
#undef LOAD_FRAME
#undef ENTER_FRAME
#undef RELOAD_FRAME
#undef JUMP_TO
#undef CHK_CALL_EXT
}

/****************************************************/
/* Entry points                                      */

static void bc_dispatch_entry(eval_context_t *ctx, lbm_uint fp0, lbm_uint hdr0, lbm_uint pc0) {
  bc_invalidate_all();
  if (BC_UNLIKELY(fp0 > hdr0 || hdr0 > ctx->K.sp ||
                  ctx->K.sp - hdr0 < FRAME_HDR_SIZE)) {
    bc_malformed(ctx, ctx->K.sp, ENC_SYM_NIL);
  }
  /* The code may have changed while the VM was left: the frame is
     verified again where it is resumed, at pc 0 as anywhere else. */
  const bc_vchunk_t *vc = bc_resolve_frame(ctx, ctx->K.data + ctx->K.sp, fp0, hdr0, pc0);
  if (BC_LIKELY(vc != NULL)) {
    bc_run_fast(ctx, vc, fp0, pc0);
  } else {
    bc_run_checked(ctx, fp0, hdr0, pc0);
  }
}

void lbm_bc_enter(eval_context_t *ctx, lbm_uint argc) {
  bc_invalidate_all();
  lbm_uint *K = ctx->K.data;
  lbm_uint base = ctx->K.sp - argc - 1u;
  lbm_value fun = K[base];
  bc_chunk_t raw;
  bc_vchunk_t *vc = bc_resolve_chunk(fun, NULL, &raw);
  if (BC_UNLIKELY(raw.self == ENC_SYM_NIL)) {
    lbm_set_error_reason((char*)bc_error_str_malformed);
    lbm_eval_error(ENC_SYM_EERROR, fun);
  }
  move_down(&K[base], &K[base + 1], argc);
  ctx->K.sp = push_frame(ctx, fun, &raw, base, argc,
                         lbm_enc_u(0), lbm_enc_u(0), ENC_SYM_NIL);
  if (BC_LIKELY(vc != NULL)) {
    bc_run_fast(ctx, vc, base, 0);
  } else {
    bc_run_checked(ctx, base, base + raw.nlocals, 0);
  }
}

static void pop_exit_record(eval_context_t *ctx, lbm_uint *pc, lbm_uint *fp, lbm_uint *hdr) {
  lbm_uint *K = ctx->K.data;
  *hdr = lbm_dec_u(K[--ctx->K.sp]);
  *fp  = lbm_dec_u(K[--ctx->K.sp]);
  *pc  = lbm_dec_u(K[--ctx->K.sp]);
}

void lbm_bc_cont_continue(eval_context_t *ctx) {
  lbm_uint pc, fp, hdr;
  pop_exit_record(ctx, &pc, &fp, &hdr);
  bc_dispatch_entry(ctx, fp, hdr, pc);
}

void lbm_bc_cont_resume(eval_context_t *ctx) {
  lbm_uint pc, fp, hdr;
  pop_exit_record(ctx, &pc, &fp, &hdr);
  if (ctx->K.sp >= ctx->K.size) lbm_eval_error(ENC_SYM_STACK_ERROR, ENC_SYM_NIL);
  ctx->K.data[ctx->K.sp++] = ctx->r;
  bc_dispatch_entry(ctx, fp, hdr, pc);
}

#else
// Avoid an empty translation unit when LBM_USE_BYTECODE is not set.
typedef int lbm_eval_bc_unused_t;
#endif
