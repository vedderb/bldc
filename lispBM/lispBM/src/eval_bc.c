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
  Bytecode VM.

  The VM runs as part of the evaluator: it is entered from eval_cps.c
  when a (bytecode code consts) object is applied, and it is resumed
  through the continuations LBM_BC_CONTINUE / LBM_BC_RESUME. All VM
  state lives on the context stack ctx->K, so GC, context switching,
  blocking, call-cc and errors work through the evaluator's existing
  mechanisms. The bytecode format and the instruction set are described
  in lbm_bc_format.h.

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

  Frame trust:
  RETURN goes back to a cached caller at the saved ret_pc with no
  checks, and an exit record is resumed the same way. A frame header or
  exit record is good for that if the fast VM wrote it for the code
  that is in the cache now. bc_epoch is bumped whenever a RAM chunk
  leaves the cache other than by being freed: its code may change from
  then on, unseen by the write barrier, so its frames may go bad.
  A context trusts the headers and exit records at or above
  ctx->bc_floor on its stack while the epoch of ctx is bc_epoch. Anything
  else is checked before it is used: a resumed frame is verified where
  it is resumed, and when the frame whose header is below the floor
  returns, the caller is verified at ret_pc (ctx->bc_dirty tells that
  such a frame can be reached). The checked VM, a continuation that
  restores the stack (call-cc) and an epoch change leave the context
  untrusted.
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
#define BC_OPT_SIZE        __attribute__((optimize("Os", "fp-contract=off")))
#define BC_OPT_VM          __attribute__((optimize("O2", "no-crossjumping", "fp-contract=off")))
#else
#define BC_OPT_SIZE
#define BC_OPT_VM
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

/* Verifier limits: chunks up to BC_VERIFY_STACK_BUF bytes are verified in
   static buffers, which keeps them off the 2 KB ChibiOS eval_thread stack
   (only the evaluator thread verifies); larger chunks up to
   BC_VERIFY_MAX_CODE temporarily use lbm_malloc. */
#define BC_VERIFY_STACK_BUF 256u
#define BC_VERIFY_MAX_CODE  4096u
#define BC_VERIFY_MAX_DEPTH 115
#define BC_VERIFY_WL_CAP    64u

/* Direct-mapped verified chunk cache (8 x 16 B, and 8 code array
   pointers = 160 B on 32-bit) and global binding cell cache (16 x 12 B
   = 192 B on 32-bit). Entries are invalidated eagerly on mutations, GC
   and VM entry so hot lookups need only a single key compare with zero
   epoch loads. */
#define BC_CCACHE_BITS     3u
#define BC_CCACHE_SIZE     (1u << BC_CCACHE_BITS)
#define BC_CCACHE_MASK     (BC_CCACHE_SIZE - 1u)

#define BC_GCACHE_BITS     4u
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
#define BC_IS_RAM_CONS(v)  ((((v) - LBM_TYPE_CONS) < 0x04000000u) && (((v) & LBM_PTR_BIT) != 0u))
#define BC_IS_RAM_F32(v)   ((((v) ^ LBM_TYPE_FLOAT) & LBM_PTR_TYPE_MASK) == 0u && (((v) & LBM_PTR_BIT) != 0u))
#define BC_IS_CONS(v)      ((((v) - LBM_TYPE_CONS) < 0x08000000u) && (((v) & LBM_PTR_BIT) != 0u))
#else
#define BC_IS_F32(v)       (((v) & LBM_LOW_RESERVED_BITS) == LBM_TYPE_FLOAT)
#define BC_BOTH_F32(a, b)  (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT)) & LBM_LOW_RESERVED_BITS) == 0)
#define BC_ALL3_F32(a, b, c) (((((a) ^ LBM_TYPE_FLOAT) | ((b) ^ LBM_TYPE_FLOAT) | ((c) ^ LBM_TYPE_FLOAT)) & LBM_LOW_RESERVED_BITS) == 0)
#define BC_IS_CONS(v)      lbm_is_cons(v)
#endif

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
} bc_gcache_t;

/* Sentinel entry for uncached bc_gcache[].vc pointers (avoids NULL check on CALL_GLOBAL). */
static const bc_vchunk_t bc_empty_vchunk = { BC_EMPTY_KEY, NULL, NULL, 255u, 0, 0, 0 };

static bc_vchunk_t                    bc_ccache[BC_CCACHE_SIZE];
static const uint8_t                 *bc_ccache_code_data[BC_CCACHE_SIZE];
static bc_gcache_t                    bc_gcache[BC_GCACHE_SIZE];
/* Inline bufset must notice a write into the code of a cached RAM chunk.
   bc_safe_buf_data: the array data last written, known not to be such
   code. bc_ram_bloom: Bloom bits of the code and constant arrays and
   the cells of the RAM chunks cached since the last flush, zero when
   there are none; the inline paths only test it for zero, the barrier
   by bit. */
static const uint8_t *bc_safe_buf_data = NULL;
static uint32_t       bc_ram_bloom      = 0;
/* Bumped whenever chunk data may have changed: bc_run_checked decodes
   its chunk again. */
static lbm_uint       bc_checked_epoch  = 1;
/* Set when bc_gcache[] is filled. */
static bool           bc_gcache_dirty   = false;
/* Frame trust epoch, see the top of the file. 64 bits do not wrap. */
static uint64_t       bc_epoch          = 1;
/* Set by lbm_bc_unblocked(), from any thread. */
static volatile bool  bc_unblocked      = false;

static inline uint64_t bc_ctx_epoch(const eval_context_t *ctx) {
  return ((uint64_t)ctx->bc_epoch[1] << 32) | (uint64_t)ctx->bc_epoch[0];
}

static inline bool bc_ctx_current(const eval_context_t *ctx) {
  return bc_ctx_epoch(ctx) == bc_epoch;
}

static inline void bc_ctx_set_epoch(eval_context_t *ctx, uint64_t e) {
  ctx->bc_epoch[0] = (uint32_t)e;
  ctx->bc_epoch[1] = (uint32_t)(e >> 32);
}

static inline lbm_uint bc_ccache_ix(lbm_value fun) {
  return ((fun >> LBM_ADDRESS_SHIFT) ^ (fun >> (LBM_ADDRESS_SHIFT + BC_CCACHE_BITS))) & BC_CCACHE_MASK;
}

static inline lbm_uint bc_gcache_ix(lbm_value sym) {
  return (sym >> LBM_VAL_SHIFT) & BC_GCACHE_MASK;
}

/* Global bindings may have been removed. */
static BC_NOINLINE BC_OPT_SIZE void bc_gcache_flush(void) {
  if (!bc_gcache_dirty) return;
  bc_gcache_dirty = false;
  for (lbm_uint i = 0; i < BC_GCACHE_SIZE; i ++) {
    bc_gcache[i].sym = BC_EMPTY_KEY;
    bc_gcache[i].vc  = &bc_empty_vchunk;
  }
}

/* Drop the cache entries of RAM chunks for which hit() holds (all of
   them for hit == NULL). */
static BC_NOINLINE BC_OPT_SIZE void bc_evict_ram(bool (*hit)(lbm_uint, uintptr_t), uintptr_t arg) {
  bool any = false;
  for (lbm_uint i = 0; i < BC_CCACHE_SIZE; i ++) {
    bc_vchunk_t *e = &bc_ccache[i];
    if (e->self != BC_EMPTY_KEY && !(e->flags & BC_FLAG_IS_CONST) &&
        (!hit || hit(i, arg))) {
      e->self = BC_EMPTY_KEY;
      any = true;
    }
  }
  if (!hit) bc_ram_bloom = 0;
  if (any) {
    bc_epoch++;
    bc_checked_epoch++;
    bc_safe_buf_data = NULL;
  }
}

static bool bc_hit_data(lbm_uint i, uintptr_t data) {
  return (uintptr_t)bc_ccache_code_data[i] == data ||
         (uintptr_t)bc_ccache[i].consts == data;
}

/* The cells of the (bytecode code consts offset) list that decode_chunk
   reads. They are unchanged while the chunk is cached, so the walk sees
   what decode_chunk saw. */
static bool bc_hit_cell(lbm_uint i, uintptr_t cell) {
  lbm_value v = bc_ccache[i].self;
  for (int k = 0; k < 4 && lbm_is_cons(v); k ++) {
    if (v == (lbm_value)cell) return true;
    v = lbm_ref_cell(v)->cdr;
  }
  return false;
}

static inline uint32_t bc_bloom_bit(uintptr_t u) {
  return 1u << (((u >> 3) ^ (u >> 8)) & 31u);
}

BC_OPT_SIZE void lbm_bc_mutation_unknown(void) {
  if (bc_ram_bloom) bc_evict_ram(NULL, 0);
}

BC_OPT_SIZE void lbm_bc_data_written(const void *data) {
  if (bc_ram_bloom & bc_bloom_bit((uintptr_t)data)) bc_evict_ram(bc_hit_data, (uintptr_t)data);
}

BC_OPT_SIZE void lbm_bc_cell_written(lbm_value cell) {
  if (bc_ram_bloom & bc_bloom_bit((uintptr_t)cell)) bc_evict_ram(bc_hit_cell, (uintptr_t)cell);
}

BC_OPT_SIZE void lbm_bc_unblocked(void) {
  bc_unblocked = true;
}

BC_OPT_SIZE void lbm_bc_flush_all(void) {
  for (lbm_uint i = 0; i < BC_CCACHE_SIZE; i ++) {
    bc_ccache[i].self = BC_EMPTY_KEY;
  }
  bc_gcache_dirty = true;
  bc_gcache_flush();
  bc_ram_bloom = 0;
  bc_safe_buf_data = NULL;
  bc_epoch++;
  bc_checked_epoch++;
  bc_unblocked = false;
}

/* On VM entry: the evaluator may have changed global bindings, and code
   outside it may have written arrays. */
static BC_OPT_SIZE void bc_entry_sync(void) {
  if (BC_UNLIKELY(bc_unblocked)) {
    bc_unblocked = false;
    lbm_bc_mutation_unknown();
  }
  bc_gcache_flush();
}

/* Fundamentals that may mutate heap cells, arrays, global bindings,
   move array storage, or run arbitrary C callbacks. All other
   fundamentals are pure. */
static BC_OPT_SIZE bool fundamental_is_pure(lbm_uint ix, lbm_uint argc) {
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

BC_OPT_SIZE bool lbm_bc_is_bytecode(lbm_value v) {
  return lbm_is_cons(v) && lbm_ref_cell(v)->car == ENC_SYM_BYTECODE;
}

/* A chunk in bc_ccache[] is found by the address of its head cell, so
   its entry must not outlive that cell: a bytecode object consed there
   later would be run as the old one, with the old code and constants.
   The sweep leaves ENC_SYM_RECOVERED in the car of a cell it frees.
   Entries of live chunks are kept, the running one among them (the
   stack roots it), as bc_bufset_check_ram_code relies on them. */
BC_OPT_SIZE void lbm_bc_gc_done(void) {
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

static BC_COLD BC_OPT_SIZE noreturn void bc_malformed(eval_context_t *ctx, lbm_uint sp, lbm_value at) {
  ctx->K.sp = sp;
  lbm_set_error_reason((char*)bc_error_str_malformed);
  lbm_eval_error(ENC_SYM_EERROR, at);
}

static BC_COLD BC_OPT_SIZE noreturn void bc_stack_error(eval_context_t *ctx, lbm_uint sp) {
  ctx->K.sp = sp;
  lbm_eval_error(ENC_SYM_STACK_ERROR, ENC_SYM_NIL);
}

static BC_COLD BC_OPT_SIZE noreturn void bc_unbound_error(eval_context_t *ctx, lbm_value *sp, lbm_value sym) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  lbm_set_error_reason((char*)lbm_error_str_variable_not_bound);
  lbm_eval_error(ENC_SYM_NOT_FOUND, sym);
}

static BC_NOINLINE BC_OPT_SIZE lbm_value call_with_gc(lbm_value (*f)(lbm_value *, lbm_uint),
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

static BC_OPT_SIZE lbm_value call_fundamental_ix(lbm_uint ix, lbm_value *args, lbm_uint argc) {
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

static BC_COLD BC_OPT_SIZE lbm_value bc_cons_slow(eval_context_t *ctx, lbm_value *sp) {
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

BC_ALWAYS_INLINE uint32_t bc_dec_f32_bits(lbm_value v) {
#ifndef LBM64
  return (uint32_t)lbm_ref_cell(v)->car;
#else
  return (uint32_t)(v >> LBM_VAL_SHIFT);
#endif
}

/* Union bitcasts: with -fno-builtin-memcpy (ESP-IDF on Xtensa) a 4-byte
   memcpy is a library call. */
BC_ALWAYS_INLINE float bc_bits_to_f32(uint32_t bits) {
  union { uint32_t u; float f; } v;
  v.u = bits;
  return v.f;
}

BC_ALWAYS_INLINE uint32_t bc_f32_to_bits(float f) {
  union { float f; uint32_t u; } v;
  v.f = f;
  return v.u;
}

BC_ALWAYS_INLINE float bc_dec_f32(lbm_value v) {
  return bc_bits_to_f32(bc_dec_f32_bits(v));
}

static BC_NOINLINE BC_OPT_SIZE lbm_value bc_enc_f32_fast(eval_context_t *ctx,
                                                         lbm_value *sp, float f) {
#ifndef LBM64
#ifndef LBM_ALWAYS_GC
  lbm_value cell = lbm_heap_state.freelist;
  if (BC_LIKELY(cell != ENC_SYM_NIL)) {
    uint32_t bits = bc_f32_to_bits(f);
    lbm_cons_t *p = &lbm_heap_state.heap[lbm_dec_ptr(cell)];
    lbm_heap_state.freelist = p->cdr;
    lbm_heap_state.num_free--;
    p->car = bits;
    p->cdr = ENC_SYM_RAW_F_TYPE;
    return cell ^ (LBM_TYPE_CONS ^ LBM_TYPE_FLOAT);
  }
#endif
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
#else
  (void)ctx; (void)sp;
  uint32_t bits = bc_f32_to_bits(f);
  return ((lbm_uint)bits << LBM_VAL_SHIFT) | LBM_TYPE_FLOAT;
#endif
}

static BC_NOINLINE BC_OPT_SIZE bool bc_f32_pair(lbm_value a, lbm_value b,
                                                float *x, float *y) {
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

/* Unified arithmetic slow path: reads a = sp[-2], b = sp[-1],
   op_ix = 0:ADD, 1:SUB, 2:MUL, 3:DIV. */
static BC_NOINLINE BC_OPT_SIZE lbm_value bc_arith_slow(eval_context_t *ctx,
                                                       lbm_value *sp,
                                                       unsigned int op_ix) {
  static const lbm_uint op_sym[4] = { SYM_ADD, SYM_SUB, SYM_MUL, SYM_DIV };
  float fx, fy;
  if (BC_LIKELY(bc_f32_pair(sp[-2], sp[-1], &fx, &fy))) {
    if (op_ix == 3u && fy == 0.0f) goto do_fund;
    float res;
    if (op_ix == 0u)      res = fx + fy;
    else if (op_ix == 1u) res = fx - fy;
    else if (op_ix == 2u) res = fx * fy;
    else                  res = fx / fy;
    return bc_enc_f32_fast(ctx, sp, res);
  }
do_fund:
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(op_sym[op_ix]), sp - 2, 2);
}

/* Unified comparison slow path: reads a = sp[-2], b = sp[-1],
   cmp = 0:LT, 1:GT, 2:LE, 3:GE, 4:EQ. */
static BC_NOINLINE BC_OPT_SIZE bool bc_cmp_slow(eval_context_t *ctx,
                                                lbm_value *sp,
                                                unsigned int cmp) {
  static const lbm_uint cmp_sym[5] = { SYM_LT, SYM_GT, SYM_LEQ, SYM_GEQ, SYM_NUMEQ };
  float fx, fy;
  if (BC_LIKELY(bc_f32_pair(sp[-2], sp[-1], &fx, &fy))) {
    int c3 = BC_CMP3(fx, fy);
    switch (cmp) {
    case 0:  return BC_CMP_LT(c3);
    case 1:  return BC_CMP_GT(c3);
    case 2:  return BC_CMP_LE(c3);
    case 3:  return BC_CMP_GE(c3);
    default: return BC_CMP_EQ(c3);
    }
  }
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  lbm_value r = call_fundamental_ix(SYMBOL_IX(cmp_sym[cmp]), sp - 2, 2);
  return !lbm_is_symbol_nil(r);
}

/* Fused multiply-add slow path (c + (a * b)) with exact non-fused IEEE-754
   rounding and exact LispBM error/GC order: sp[-3] = c, sp[-2] = a, sp[-1] = b. */
static BC_NOINLINE BC_OPT_SIZE lbm_value bc_madd_slow(eval_context_t *ctx,
                                                      lbm_value *sp) {
#if defined(__clang__)
#pragma STDC FP_CONTRACT OFF
#endif
  lbm_value c = sp[-3], a = sp[-2], b = sp[-1];
  if (BC_LIKELY(BC_ALL3_F32(c, a, b))) {
    float prod = bc_dec_f32(a) * bc_dec_f32(b);
    float fc   = bc_dec_f32(c);
    return bc_enc_f32_fast(ctx, sp, fc + prod);
  }
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  lbm_value prod = call_fundamental_ix(SYMBOL_IX(SYM_MUL), sp - 2, 2);
  sp[-2] = prod;
  ctx->K.sp = (lbm_uint)((sp - 1) - ctx->K.data);
  return call_fundamental_ix(SYMBOL_IX(SYM_ADD), sp - 3, 2);
}

static BC_NOINLINE BC_OPT_SIZE lbm_value bc_binop_fund_slow(eval_context_t *ctx, lbm_value *sp,
                                                            lbm_uint sym_ix) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  return call_fundamental_ix(sym_ix, sp - 2, 2);
}

static BC_NOINLINE BC_OPT_SIZE lbm_value bc_unop_fund_slow(eval_context_t *ctx, lbm_value *sp,
                                                           lbm_uint sym_ix) {
  ctx->K.sp = (lbm_uint)(sp - ctx->K.data);
  return call_fundamental_ix(sym_ix, sp - 1, 1);
}

/* Inline array header decoders matching heap.c's lbm_dec_array_r/rw,
   using single-immediate Thumb-2 masks and direct RAM heap access. */
#ifndef LBM64
static BC_COLD BC_OPT_SIZE lbm_array_header_t *bc_dec_array_const_slow(lbm_value v) {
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

static BC_NOINLINE BC_OPT_SIZE lbm_cons_t *bc_gcache_fill(lbm_value sym) {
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
      bc_gcache_dirty = true;
      return c_cell;
    }
    curr = curr_cell->cdr;
  }
  return NULL;
}

static BC_OPT_SIZE lbm_cons_t *bc_gcache_get(lbm_value sym) {
  bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
  if (BC_LIKELY(ge->sym == sym)) return ge->pair;
  return bc_gcache_fill(sym);
}

static BC_NOINLINE BC_OPT_SIZE void bc_define_global_slow(eval_context_t *ctx, lbm_value *sp,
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

static BC_NOINLINE BC_OPT_SIZE bool decode_chunk(lbm_value v, bc_chunk_t *c) {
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
   beyond the code itself. NULL: in a new frame. */
typedef struct {
  const eval_context_t *ctx;
  lbm_uint fp;     // The frame that is resumed with the chunk
  lbm_uint hdr;
  lbm_uint pc;     // at this instruction
  lbm_uint depth;  // with this many operands.
} bc_site_t;

/* Verify that a frame's live operand slice [ob .. ob + d) matches the
   trap floor tf expected by the verified code (at most one active trap
   record when tf > 0, and no internal continuations elsewhere). */
static BC_OPT_SIZE bool verify_stack_traps(const lbm_value *ob, lbm_uint d,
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

/* Packed per-opcode verifier metadata (16 bits/opcode):
   bits  0..4 : Pass-1 operand check kind (VCHK_*)
   bits  5..7 : Pass-2 pops mode (0..3 literal, 4:op1+1, 5:op2, 6:TRAP_BEGIN, 7:TRAP_END)
   bits  8..9 : Pass-2 pushes (0..2)
   bits 10..12: Pass-2 transient headroom (0..7; EXIT_RECORD_SIZE == 4)
   bits 13..15: Pass-2 control flow (VFLOW_*) */
_Static_assert(EXIT_RECORD_SIZE == 4u, "bc_vinfo transient encoding assumes EXIT_RECORD_SIZE == 4");

enum {
  VCHK_NONE = 0,
  VCHK_CW1,
  VCHK_C1,
  VCHK_L1,
  VCHK_L1_SH2,
  VCHK_L1_C2,
  VCHK_L1_C2_C3,
  VCHK_L1_L2,
  VCHK_L1_L2_L3,
  VCHK_L1_L3,
  VCHK_L1_C3,
  VCHK_SYM1,
  VCHK_RT_SYM1,
  VCHK_FUND1,
  VCHK_APPFUN1,
  VCHK_EXT1,
  VCHK_EXT1_A2,
  VCHK_EXT1_A3,
  VCHK_TRAP_B,
  VCHK_TRAP_E
};

enum {
  VPOP_0 = 0, VPOP_1 = 1, VPOP_2 = 2, VPOP_3 = 3,
  VPOP_OP1_P1 = 4, VPOP_OP2 = 5, VPOP_TRAP_B = 6, VPOP_TRAP_E = 7
};

enum {
  VFLOW_SEQ = 0,
  VFLOW_JMP1 = 1,
  VFLOW_JMP2 = 2,
  VFLOW_JMP3 = 3,
  VFLOW_JMP4 = 4,
  VFLOW_JMP1_KEEP = 5,
  VFLOW_UNCOND = 6,
  VFLOW_TERM_NOTRAP = 7
};

#define VI(chk, pop, push, tr, fl) \
  ((uint16_t)(((chk) & 31u) | (((pop) & 7u) << 5) | (((push) & 3u) << 8) | \
              (((tr) & 7u) << 10) | (((fl) & 7u) << 13)))

#define BC_OPCODE_LIST \
  BC_OP(LBM_BC_PUSH_NIL,         VCHK_NONE,        VPOP_0,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_T,           VCHK_NONE,        VPOP_0,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_I8,          VCHK_NONE,        VPOP_0,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_CONST,       VCHK_C1,          VPOP_0,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_CONST_W,     VCHK_CW1,         VPOP_0,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_POP,              VCHK_NONE,        VPOP_1,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_DUP,              VCHK_NONE,        VPOP_1,      2, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_SLIDE,            VCHK_NONE,        VPOP_OP1_P1, 1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_BAND_C,           VCHK_C1,          VPOP_1,      1, 1, VFLOW_SEQ) \
  BC_OP(LBM_BC_ADD_TO_LOCAL,     VCHK_L1,          VPOP_1,      0, 1, VFLOW_SEQ) \
  BC_OP(LBM_BC_GET_LOCAL,        VCHK_L1,          VPOP_0,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_SET_LOCAL,        VCHK_L1,          VPOP_1,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_GET_GLOBAL,       VCHK_SYM1,        VPOP_0,      1, 4, VFLOW_SEQ) \
  BC_OP(LBM_BC_SETQ_GLOBAL,      VCHK_RT_SYM1,     VPOP_1,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_DEFINE_GLOBAL,    VCHK_RT_SYM1,     VPOP_1,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_TEE_LOCAL,        VCHK_L1,          VPOP_1,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_JMP,              VCHK_NONE,        VPOP_0,      0, 4, VFLOW_UNCOND) \
  BC_OP(LBM_BC_JMP_NIL,          VCHK_NONE,        VPOP_1,      0, 4, VFLOW_JMP1) \
  BC_OP(LBM_BC_JMP_NIL_KEEP,     VCHK_NONE,        VPOP_1,      0, 4, VFLOW_JMP1_KEEP) \
  BC_OP(LBM_BC_JMP_NNIL_KEEP,    VCHK_NONE,        VPOP_1,      0, 4, VFLOW_JMP1_KEEP) \
  BC_OP(LBM_BC_TRAP_BEGIN,       VCHK_TRAP_B,      VPOP_TRAP_B, 0, 7, VFLOW_SEQ) \
  BC_OP(LBM_BC_TRAP_END,         VCHK_TRAP_E,      VPOP_TRAP_E, 0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_ATOMIC_BEGIN,     VCHK_NONE,        VPOP_0,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_ATOMIC_END,       VCHK_NONE,        VPOP_0,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_JMP_LOCAL_NIL,    VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP2) \
  BC_OP(LBM_BC_JMP_LOCAL_NNIL,   VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP2) \
  BC_OP(LBM_BC_UNCONS_JMP,       VCHK_L1_L2_L3,    VPOP_0,      0, 4, VFLOW_JMP4) \
  BC_OP(LBM_BC_JNLT,             VCHK_NONE,        VPOP_2,      0, 4, VFLOW_JMP1) \
  BC_OP(LBM_BC_JNGT,             VCHK_NONE,        VPOP_2,      0, 4, VFLOW_JMP1) \
  BC_OP(LBM_BC_JNLE,             VCHK_NONE,        VPOP_2,      0, 4, VFLOW_JMP1) \
  BC_OP(LBM_BC_JNGE,             VCHK_NONE,        VPOP_2,      0, 4, VFLOW_JMP1) \
  BC_OP(LBM_BC_JNEQ,             VCHK_NONE,        VPOP_2,      0, 4, VFLOW_JMP1) \
  BC_OP(LBM_BC_CALL_FUND,        VCHK_FUND1,       VPOP_OP2,    1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_CALL_EXT,         VCHK_EXT1,        VPOP_OP2,    1, 4, VFLOW_SEQ) \
  BC_OP(LBM_BC_CALL_APPFUN,      VCHK_APPFUN1,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_CALL_GLOBAL,      VCHK_SYM1,        VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_TAIL_CALL_GLOBAL, VCHK_SYM1,        VPOP_OP2,    0, 5, VFLOW_TERM_NOTRAP) \
  BC_OP(LBM_BC_CALL,             VCHK_NONE,        VPOP_OP1_P1, 1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_TAIL_CALL,        VCHK_NONE,        VPOP_OP1_P1, 0, 5, VFLOW_TERM_NOTRAP) \
  BC_OP(LBM_BC_RETURN,           VCHK_NONE,        VPOP_1,      0, 0, VFLOW_TERM_NOTRAP) \
  BC_OP(LBM_BC_ADD_JLT_LLL,      VCHK_L1_L2_L3,    VPOP_0,      0, 4, VFLOW_JMP4) \
  BC_OP(LBM_BC_MUL_I8,           VCHK_NONE,        VPOP_1,      1, 1, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_MADD_LLL,    VCHK_L1_L2_L3,    VPOP_0,      1, 3, VFLOW_SEQ) \
  BC_OP(LBM_BC_FBOX_LOCAL,       VCHK_L1_C2,       VPOP_0,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_FMA_LC_LOCAL,     VCHK_L1_C2_C3,    VPOP_0,      0, 3, VFLOW_SEQ) \
  BC_OP(LBM_BC_MADD_LOCAL,       VCHK_L1,          VPOP_2,      0, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_FCOPY_LOCAL,      VCHK_L1,          VPOP_0,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_ADD,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_SUB,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_MUL,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_DIV,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_MOD,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_NUM_EQ,           VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_LT,               VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_GT,               VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_LE,               VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_GE,               VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_EQ,               VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_NOT,              VCHK_NONE,        VPOP_1,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_CAR,              VCHK_NONE,        VPOP_1,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_CDR,              VCHK_NONE,        VPOP_1,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_CONS,             VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_ADD_I8,           VCHK_NONE,        VPOP_1,      1, 1, VFLOW_SEQ) \
  BC_OP(LBM_BC_MOV_LOCAL,        VCHK_L1_L2,       VPOP_0,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_ADDI_LOCAL,       VCHK_L1_L2,       VPOP_0,      0, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_SUBI_LOCAL,       VCHK_L1_L2,       VPOP_0,      0, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_SUB_I8,           VCHK_NONE,        VPOP_1,      1, 1, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_ADDI,        VCHK_L1,          VPOP_0,      1, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_SUBI,        VCHK_L1,          VPOP_0,      1, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_MULI,        VCHK_L1,          VPOP_0,      1, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_ADD_LLL,          VCHK_L1_L2_L3,    VPOP_0,      0, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_JNLT_LI,          VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNGT_LI,          VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNLE_LI,          VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNGE_LI,          VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNEQ_LI,          VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_SUB_LLL,          VCHK_L1_L2_L3,    VPOP_0,      0, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_JNLT_LL,          VCHK_L1_L2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNGT_LL,          VCHK_L1_L2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNLE_LL,          VCHK_L1_L2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNGE_LL,          VCHK_L1_L2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNEQ_LL,          VCHK_L1_L2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNLT_LC,          VCHK_L1_C2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNGT_LC,          VCHK_L1_C2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNLE_LC,          VCHK_L1_C2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_JNGE_LC,          VCHK_L1_C2,       VPOP_0,      0, 4, VFLOW_JMP3) \
  BC_OP(LBM_BC_MOV_LC,           VCHK_L1_C2,       VPOP_0,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_MOV_LI,           VCHK_L1,          VPOP_0,      0, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_ADDI_JLT_LL,      VCHK_L1_L3,       VPOP_0,      0, 4, VFLOW_JMP4) \
  BC_OP(LBM_BC_ADDI_JLE_LL,      VCHK_L1_L3,       VPOP_0,      0, 4, VFLOW_JMP4) \
  BC_OP(LBM_BC_ADDI_JLT_LI,      VCHK_L1,          VPOP_0,      0, 4, VFLOW_JMP4) \
  BC_OP(LBM_BC_ADDI_JLT_LC,      VCHK_L1_C3,       VPOP_0,      0, 4, VFLOW_JMP4) \
  BC_OP(LBM_BC_SHL,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_SHR,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_BAND,             VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_BOR,              VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_BXOR,             VCHK_NONE,        VPOP_2,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_BNOT,             VCHK_NONE,        VPOP_1,      1, 0, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_SHLI,        VCHK_L1_SH2,      VPOP_0,      1, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_PUSH_SHRI,        VCHK_L1_SH2,      VPOP_0,      1, 2, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFGET_U8,        VCHK_EXT1_A2,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFGET_I8,        VCHK_EXT1_A2,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFGET_U16,       VCHK_EXT1_A2,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFGET_I16,       VCHK_EXT1_A2,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFSET_8,         VCHK_EXT1_A3,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFSET_16,        VCHK_EXT1_A3,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFGET_F32,       VCHK_EXT1_A2,     VPOP_OP2,    1, 5, VFLOW_SEQ) \
  BC_OP(LBM_BC_BUFSET_F32,       VCHK_EXT1_A3,     VPOP_OP2,    1, 5, VFLOW_SEQ)

static const uint16_t bc_vinfo[LBM_BC_NUM_OPCODES] = {
#define BC_OP(op, chk, pop, push, tr, fl) [op] = VI(chk, pop, push, tr, fl),
  BC_OPCODE_LIST
#undef BC_OP
};
#undef VI

/* Verify c in linear time, for running it at at (see bc_site_t). */
static BC_NOINLINE BC_OPT_SIZE bool verify_chunk(bc_chunk_t *c, const bc_site_t *at) {
  /* Defrag-backed code/consts can be moved or destroyed by GC when their
     defrag pool is collected; run them in bc_run_checked which reloads
     across every GC epoch. */
  if (c->flags & BC_FLAG_IS_DEFRAG) return false;
#ifdef LBM_BC_FORCE_CHECKED
  /* Test builds: run all bytecode in bc_run_checked. */
  return false;
#endif
  uint32_t clen = c->code_len;
  if (clen == 0 || clen > BC_VERIFY_MAX_CODE) return false;

  static int8_t stack_buf[BC_VERIFY_STACK_BUF];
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
    unsigned int chk = bc_vinfo[op] & 31u;
    if (chk == VCHK_NONE) {
      /* no operand bounds check */
    } else if (chk == VCHK_CW1) {
      if (bc_rd_u16_at(code + pc + 1) >= nconsts) ok = false;
    } else if (chk <= VCHK_L1_C3) {
      /* 2 bits per operand byte pc+1..pc+3: 0=none, 1=<nlocals, 2=<nconsts, 3=<28 */
#define VM(a, b, c) ((uint8_t)((a) | ((b) << 2) | ((c) << 4)))
      static const uint8_t vchk_mask[9] = {
        /* VCHK_C1       */ VM(2, 0, 0),
        /* VCHK_L1       */ VM(1, 0, 0),
        /* VCHK_L1_SH2   */ VM(1, 3, 0),
        /* VCHK_L1_C2    */ VM(1, 2, 0),
        /* VCHK_L1_C2_C3 */ VM(1, 2, 2),
        /* VCHK_L1_L2    */ VM(1, 1, 0),
        /* VCHK_L1_L2_L3 */ VM(1, 1, 1),
        /* VCHK_L1_L3    */ VM(1, 0, 1),
        /* VCHK_L1_C3    */ VM(1, 0, 2),
      };
#undef VM
      uint8_t m = vchk_mask[chk - VCHK_C1];
      for (unsigned int k = 1u; m != 0u; k++, m >>= 2) {
        unsigned int t = m & 3u;
        if (t == 1u)      { if (code[pc + k] >= nlocals) ok = false; }
        else if (t == 2u) { if (code[pc + k] >= nconsts) ok = false; }
        else if (t == 3u) { if (code[pc + k] >= 28u)     ok = false; }
      }
    } else if (chk >= VCHK_TRAP_B) {
      has_trap = true;
      if (chk == VCHK_TRAP_B && bc_rd_i16_at(code + pc + 1) < 0) ok = false;
    } else {
      /* VCHK_SYM1 .. VCHK_EXT1_A3: constant symbol checks */
      uint8_t ci = code[pc + 1];
      if (ci >= nconsts || !lbm_is_symbol(consts[ci])) {
        ok = false;
      } else {
        lbm_uint s = lbm_dec_sym(consts[ci]);
        if (chk == VCHK_RT_SYM1) {
          if (s < RUNTIME_SYMBOLS_START) ok = false;
        } else if (chk == VCHK_FUND1) {
          if (SYMBOL_KIND(s) != SYMBOL_KIND_FUNDAMENTAL ||
              SYMBOL_IX(s) >= lbm_num_fundamentals) ok = false;
        } else if (chk == VCHK_APPFUN1) {
          if (SYMBOL_KIND(s) != SYMBOL_KIND_APPFUN ||
              SYMBOL_IX(s) >= lbm_eval_num_apply_funs()) ok = false;
        } else if (chk >= VCHK_EXT1) {
          if (SYMBOL_KIND(s) != SYMBOL_KIND_EXTENSION ||
              SYMBOL_IX(s) >= lbm_get_max_extensions() ||
              !extension_table[SYMBOL_IX(s)].fptr) {
            ok = false;
          } else if (chk == VCHK_EXT1_A2) {
            if (code[pc + 2] != 2u) ok = false;
          } else if (chk == VCHK_EXT1_A3) {
            if (code[pc + 2] != 3u) ok = false;
          }
        }
      }
    }
    if (!ok) break;
    pc += len;
  }

  static int8_t tfloor_buf[64];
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

  static uint16_t wl[BC_VERIFY_WL_CAP];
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
        uint16_t vi = bc_vinfo[op];
        unsigned int pmode = (vi >> 5) & 7u;
        unsigned int flow  = (vi >> 13) & 7u;
        int pops = 0;
        int pushes = (int)((vi >> 8) & 3u);
        int transient = (int)((vi >> 10) & 7u);
        int tf_next = tf;
        int tf_jmp = tf;
        bool term = false;
        bool has_jmp = false;
        int jmp_target = 0;
        int jmp_depth = 0;

        if (pmode <= 3u) {
          pops = (int)pmode;
        } else if (pmode == VPOP_OP1_P1) {
          pops = (int)code[pc + 1] + 1;
        } else if (pmode == VPOP_OP2) {
          pops = (int)code[pc + 2];
        } else if (pmode == VPOP_TRAP_B) {
          /* Reject nested traps to bc_run_checked so one scalar floor suffices. */
          if (tf != 0) { ok = false; break; }
          pushes = (int)EXIT_RECORD_SIZE + 3;
          tf_next = d + (int)EXIT_RECORD_SIZE + 3;
          tf_jmp = 0;
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 1);
          jmp_depth = d + 1;
        } else {
          /* LBM_BC_TRAP_END */
          if (tf <= 0 || d != tf + 1) { ok = false; break; }
          pops = 4 + (int)EXIT_RECORD_SIZE;
          pushes = 1;
          tf_next = 0;
        }

        if (flow != VFLOW_SEQ) {
          if (flow == VFLOW_TERM_NOTRAP) {
            if (tf != 0) { ok = false; break; }
            term = true;
          } else {
            static const uint8_t joff_tbl[6] = { 1, 2, 3, 4, 1, 1 };
            has_jmp = true;
            jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + joff_tbl[flow - 1u]);
            jmp_depth = (flow == VFLOW_JMP1) ? (d - pops) : d;
            if (flow == VFLOW_UNCOND) term = true;
          }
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

  if (ok && at &&
      (at->pc >= clen || depth[at->pc] < 0 || (lbm_uint)depth[at->pc] != at->depth ||
       !verify_stack_traps(at->ctx->K.data + at->hdr + FRAME_HDR_SIZE, at->depth,
                           at->fp, at->hdr, c, depth, tfloor,
                           tfloor ? tfloor[at->pc] : 0))) {
    ok = false;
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
static BC_NOINLINE BC_OPT_SIZE bc_vchunk_t *bc_resolve_chunk(lbm_value fun, const bc_site_t *at,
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
  if (slot->self != BC_EMPTY_KEY && slot->self != fun && !(slot->flags & BC_FLAG_IS_CONST)) {
    bc_epoch++;
  }
  slot->self      = out_raw->self;
  slot->code      = out_raw->code;
  slot->consts    = out_raw->consts;
  slot->nparams    = out_raw->nparams;
  slot->nlocals    = out_raw->nlocals;
  slot->frame_need = (uint8_t)(FRAME_HDR_SIZE + out_raw->max_stack);
  slot->flags      = out_raw->flags;
  bc_ccache_code_data[ix] = out_raw->code_data;
  if (!(slot->flags & BC_FLAG_IS_CONST)) {
    bc_safe_buf_data = NULL;
    uint32_t bits = bc_bloom_bit((uintptr_t)out_raw->code_data);
    if (out_raw->consts) bits |= bc_bloom_bit((uintptr_t)out_raw->consts);
    lbm_value v = fun;
    for (int k = 0; k < 4 && lbm_is_cons(v); k ++) {
      bits |= bc_bloom_bit((uintptr_t)v);
      v = lbm_ref_cell(v)->cdr;
    }
    bc_ram_bloom |= bits;
  }
  return slot;
}

/* True if data is the code or constants of a cached RAM chunk: the
   entry is then dropped and the caller has to leave the fast VM. */
static BC_COLD BC_OPT_SIZE bool bc_bufset_check_ram_code(const void *data) {
  uint64_t e0 = bc_epoch;
  lbm_bc_data_written(data);
  return bc_epoch != e0;
}

/****************************************************/
/* Frames & out-of-line call/trap/buf helpers        */

static BC_COLD BC_OPT_SIZE lbm_uint bc_args_mismatch(eval_context_t *ctx, lbm_value fun,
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

static BC_NOINLINE BC_OPT_SIZE lbm_uint push_frame(eval_context_t *ctx, lbm_value fun, const bc_chunk_t *c,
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

static inline void move_down(lbm_value *dst, const lbm_value *src, lbm_uint n) {
  for (lbm_uint i = 0; i < n; i ++) {
    dst[i] = src[i];
#ifdef __GNUC__
    __asm__ volatile ("" ::: "memory");
#endif
  }
}

static BC_NOINLINE BC_OPT_SIZE lbm_uint push_exit_record(eval_context_t *ctx, lbm_uint sp,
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
static BC_OPT_SIZE bool bc_callable_sym_valid(lbm_value fun) {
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

static BC_COLD BC_OPT_SIZE void exit_apply(eval_context_t *ctx, lbm_uint base, lbm_uint argc,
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
static BC_NOINLINE BC_OPT_SIZE const bc_vchunk_t *bc_resolve_frame(eval_context_t *ctx, lbm_value *sp,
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
static BC_COLD BC_OPT_SIZE void bc_exit_unbound_sym(eval_context_t *ctx, lbm_value *sp,
                                                    lbm_uint pc, lbm_uint fp, lbm_uint hdr,
                                                    lbm_value sym, lbm_value cont) {
  ctx->K.sp = push_exit_record(ctx, (lbm_uint)(sp - ctx->K.data), pc, fp, hdr, cont);
  ctx->curr_exp = sym;
  ctx->curr_env = ENC_SYM_NIL;
  ctx->app_cont = false;
}

static BC_COLD BC_OPT_SIZE lbm_value *bc_trap_begin_op(eval_context_t *ctx, lbm_value *sp,
                                                       lbm_uint target, lbm_uint fp, lbm_uint hdr) {
  ctx->K.sp = push_exit_record(ctx, (lbm_uint)(sp - ctx->K.data), target, fp, hdr, LBM_BC_RESUME);
  lbm_eval_push_trap(ctx);
  return ctx->K.data + ctx->K.sp;
}

static BC_COLD BC_OPT_SIZE lbm_value *bc_trap_end_op(eval_context_t *ctx, lbm_value *sp, lbm_value chunk_v) {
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

static BC_COLD BC_OPT_SIZE void bc_call_appfun_op(eval_context_t *ctx, lbm_value *sp,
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

/* Big-endian unaligned buffer helpers. memcpy + bswap where unaligned loads
   and byte swaps are cheap (Cortex-M REV, x86 BSWAP, RISC-V Zbb with fast
   misaligned access). Not on Xtensa, where ESP-IDF builds with
   -fno-builtin-memcpy, or on other RISC-V, where bswap is a libcall and the
   unaligned load may be a stack bounce. */
#if defined(__GNUC__) && defined(__BYTE_ORDER__) && \
    (__BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__)
#if !defined(__XTENSA__) && \
    (!defined(__riscv) || (defined(__riscv_zbb) && defined(__riscv_misaligned_fast)))
#define BC_USE_BSWAP_MEMCPY 1
#else
/* Hide d after the first load so GCC does not merge the bytes into a
   little-endian load followed by a software byte swap. */
#define BC_BYTE_BARRIER(d) __asm__ ("" : "+r"(d))
#endif
#endif
#ifndef BC_USE_BSWAP_MEMCPY
#define BC_USE_BSWAP_MEMCPY 0
#endif
#ifndef BC_BYTE_BARRIER
#define BC_BYTE_BARRIER(d) ((void)0)
#endif

static inline uint16_t bc_rd_u16_be(const uint8_t *d) {
#if BC_USE_BSWAP_MEMCPY
  uint16_t u;
  memcpy(&u, d, sizeof(u));
  return __builtin_bswap16(u);
#else
  uint32_t b0 = d[0];
  BC_BYTE_BARRIER(d);
  return (uint16_t)((b0 << 8) | d[1]);
#endif
}

static inline uint32_t bc_rd_u32_be(const uint8_t *d) {
#if BC_USE_BSWAP_MEMCPY
  uint32_t u;
  memcpy(&u, d, sizeof(u));
  return __builtin_bswap32(u);
#else
  uint32_t b0 = d[0];
  BC_BYTE_BARRIER(d);
  return (b0 << 24) | ((uint32_t)d[1] << 16) |
         ((uint32_t)d[2] << 8) | (uint32_t)d[3];
#endif
}

static inline void bc_wr_u16_be(uint8_t *d, uint16_t v) {
#if BC_USE_BSWAP_MEMCPY
  uint16_t u = __builtin_bswap16(v);
  memcpy(d, &u, sizeof(u));
#else
  d[0] = (uint8_t)(v >> 8);
  d[1] = (uint8_t)v;
#endif
}

static inline void bc_wr_u32_be(uint8_t *d, uint32_t v) {
#if BC_USE_BSWAP_MEMCPY
  uint32_t u = __builtin_bswap32(v);
  memcpy(d, &u, sizeof(u));
#else
  d[0] = (uint8_t)(v >> 24);
  d[1] = (uint8_t)(v >> 16);
  d[2] = (uint8_t)(v >> 8);
  d[3] = (uint8_t)v;
#endif
}

/* Out-of-line f32 buffer ops & f32 box copy helper. */
#ifndef LBM64
static BC_COLD BC_OPT_SIZE void bc_bufget_f32_gc(eval_context_t *ctx, lbm_value *sp, uint32_t bits) {
  sp[-2] = bc_enc_f32_fast(ctx, sp, bc_bits_to_f32(bits));
}

/* FBOX_LOCAL / FCOPY_LOCAL: replace the f32 in *dp (rooted there) by a fresh
   RAM box with the same bits, so that a value that may escape is never the box
   that FMA_LC_LOCAL/MADD_LOCAL update in place. */
static BC_COLD BC_OPT_SIZE void bc_fcopy_f32(eval_context_t *ctx, lbm_value *sp, lbm_value *dp) {
  float x = bc_dec_f32(*dp);
  *dp = bc_enc_f32_fast(ctx, sp, x);
}
#endif

/* Out-of-line signed buffer get helper (I8 / I16): a[0]=buf, a[1]=idx. */
static BC_NOINLINE BC_OPT_SIZE bool bc_bufget_signed_try(lbm_value *a, bool is_i16) {
  lbm_array_header_t *arr = bc_dec_array_r(a[0]);
  lbm_uint nb = is_i16 ? 2u : 1u;
  if (BC_LIKELY(arr && BC_IS_I(a[1]))) {
    lbm_int idx = lbm_dec_i(a[1]);
    if (BC_LIKELY(idx >= 0 && (lbm_uint)idx <= arr->size && arr->size - (lbm_uint)idx >= nb)) {
      const uint8_t *d = (const uint8_t *)arr->data + idx;
      a[0] = lbm_enc_i(is_i16 ? (lbm_int)(int16_t)bc_rd_u16_be(d) : (lbm_int)(int8_t)d[0]);
      return true;
    }
  }
  return false;
}

/* Out-of-line f32 buffer set helper: a[0]=buf, a[1]=idx, a[2]=val.
   Returns: 0 = fallback, 1 = done, 2 = done & invalidated RAM code. */
static BC_NOINLINE BC_OPT_SIZE int bc_bufset_f32_try(const lbm_value *a) {
  lbm_array_header_t *arr = bc_dec_array_rw(a[0]);
  if (BC_LIKELY(arr && BC_IS_I(a[1]))) {
    lbm_int idx = lbm_dec_i(a[1]);
    if (BC_LIKELY(idx >= 0 && (lbm_uint)idx <= arr->size && arr->size - (lbm_uint)idx >= 4u)) {
      uint32_t bits;
      lbm_value val = a[2];
      if (BC_LIKELY(BC_IS_F32(val))) {
        bits = bc_dec_f32_bits(val);
      } else if (BC_IS_I(val)) {
        bits = bc_f32_to_bits((float)lbm_dec_i(val));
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
      if (BC_UNLIKELY(bc_ram_bloom != 0u && data != bc_safe_buf_data)) {
        if (bc_bufset_check_ram_code(data)) return 2;
        bc_safe_buf_data = data;
      }
      return 1;
    }
  }
  return 0;
}

/* Forward declaration of checked fallback interpreter. */
static BC_NOINLINE BC_OPT_SIZE void bc_run_checked(eval_context_t *ctx,
                                                   lbm_uint fp0, lbm_uint hdr0, lbm_uint pc0);

/* Cold VM-state transition helpers: keeping all cold paths out of
   bc_run_fast shrinks the hot loop and lets Cortex-M4 keep all hot VM
   registers live in r4..r11 with zero stack spills. */
typedef struct {
  lbm_value         *sp;
  lbm_value         *L;
  const bc_vchunk_t *c;
  const uint8_t     *ip;
  int32_t            budget;
  uint32_t           ram_reverify;
} bc_state_t;

static BC_NOINLINE BC_OPT_SIZE lbm_uint push_frame_v(eval_context_t *ctx, lbm_value fun, const bc_vchunk_t *vc,
                                                     lbm_uint base, lbm_uint argc,
                                                     lbm_value ret_pc, lbm_value caller_fp, lbm_value caller_hdr) {
  bc_chunk_t tmp;
  tmp.nparams   = vc->nparams;
  tmp.nlocals   = vc->nlocals;
  tmp.max_stack = (uint16_t)(vc->frame_need - FRAME_HDR_SIZE);
  tmp.flags     = vc->flags;
  return push_frame(ctx, fun, &tmp, base, argc, ret_pc, caller_fp, caller_hdr);
}

/* The frame with header hdr has been verified where it runs. The ones
   below it, and its own header, the return link, may be stale. */
static BC_NOINLINE BC_OPT_SIZE void bc_trust_from(eval_context_t *ctx, lbm_uint hdr) {
  ctx->bc_floor = hdr + FRAME_HDR_SIZE;
  ctx->bc_dirty = !lbm_is_symbol_nil(ctx->K.data[hdr + HDR_CALLER_HDR]);
  bc_ctx_set_epoch(ctx, bc_epoch);
}

/* bc_epoch has changed while the frame of st was running: its chunk may
   have been dropped from the cache, and the frames below may be stale. */
static BC_NOINLINE BC_OPT_SIZE bool bc_resync(eval_context_t *ctx, bc_state_t *st) {
  lbm_uint cur_pc  = (lbm_uint)(st->ip - st->c->code);
  lbm_uint cur_fp  = (lbm_uint)(st->L - ctx->K.data);
  lbm_uint cur_hdr = cur_fp + st->c->nlocals;
  if (st->c->self != ctx->K.data[cur_hdr + HDR_CHUNK]) {
    const bc_vchunk_t *nc = NULL;
    if (BC_LIKELY(++st->ram_reverify < 4u)) {
      nc = bc_resolve_frame(ctx, st->sp, cur_fp, cur_hdr, cur_pc);
    }
    if (BC_UNLIKELY(!nc)) {
      ctx->K.sp = (lbm_uint)(st->sp - ctx->K.data);
      bc_run_checked(ctx, cur_fp, cur_hdr, cur_pc);
      return false;
    }
    st->c  = nc;
    st->ip = nc->code + cur_pc;
  }
  bc_trust_from(ctx, cur_hdr);
  return true;
}

static BC_COLD BC_OPT_SIZE bool bc_get_global_miss(eval_context_t *ctx, bc_state_t *st, lbm_value sym) {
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

static BC_NOINLINE BC_OPT_SIZE void bc_setq_global_op(eval_context_t *ctx, lbm_value *sp, lbm_value sym) {
  lbm_cons_t *pair = bc_gcache_get(sym);
  if (BC_UNLIKELY(pair == NULL)) bc_unbound_error(ctx, sp, sym);
  pair->cdr = sp[-1];
}

static BC_NOINLINE BC_OPT_SIZE bool bc_call_fund_op(eval_context_t *ctx, bc_state_t *st,
                                                    lbm_value sym, lbm_uint argc) {
  lbm_uint ix = SYMBOL_IX(lbm_dec_sym(sym));
  ctx->K.sp = (lbm_uint)(st->sp - ctx->K.data);
  lbm_value res = call_with_gc(fundamental_table[ix], st->sp - argc, argc, sym);
  st->sp -= argc;
  *st->sp++ = res;
  if (BC_UNLIKELY(!fundamental_is_pure(ix, argc))) {
    /* The fundamentals report their writes to the barrier. */
    bc_gcache_flush();
    if (!bc_ctx_current(ctx)) return bc_resync(ctx, st);
  }
  return true;
}

static BC_NOINLINE BC_OPT_SIZE bool bc_call_ext_op(eval_context_t *ctx, bc_state_t *st,
                                                   lbm_value sym, lbm_uint argc) {
  lbm_uint ix = SYMBOL_IX(lbm_dec_sym(sym));
  lbm_value *args = st->sp - argc;
  ctx->K.sp = (lbm_uint)(st->sp - ctx->K.data);
  bool pure = lbm_extension_is_pure(ix);
  if (!pure) lbm_bc_mutation_unknown();
  lbm_value res = call_with_gc(extension_table[ix].fptr, args, argc, sym);
  st->sp = args;
  if (!pure) {
    bc_gcache_flush();
    if (BC_UNLIKELY(lbm_eval_handle_blocking_extension())) {
      lbm_uint fp = (lbm_uint)(st->L - ctx->K.data);
      ctx->K.sp = push_exit_record(ctx, (lbm_uint)(args - ctx->K.data),
                                   (lbm_uint)(st->ip - st->c->code),
                                   fp, fp + st->c->nlocals, LBM_BC_RESUME);
      return false;
    }
  }
  *st->sp++ = res;
  /* A pure extension may still write arrays through lbm_dec_array_rw. */
  if (BC_UNLIKELY(!bc_ctx_current(ctx))) return bc_resync(ctx, st);
  return true;
}

/* Finish a bytecode/dynamic call: mode 0=CALL_GLOBAL, 1=CALL, 2=TAIL_CALL*. */
static BC_COLD BC_OPT_SIZE bool bc_call_finish(eval_context_t *ctx, bc_state_t *st,
                                               lbm_value fun, lbm_uint argc,
                                               unsigned int mode) {
  bool is_tail = (mode == 2u);
  bool is_dyn  = (mode == 1u);
  lbm_value *hptr = st->L + st->c->nlocals;
  lbm_uint cur_hdr = (lbm_uint)(hptr - ctx->K.data);
  lbm_value ret_pc, caller_fp, caller_hdr;
  lbm_value *dst;
  if (is_tail) {
    ret_pc     = hptr[HDR_RET_PC];
    caller_fp  = hptr[HDR_CALLER_FP];
    caller_hdr = hptr[HDR_CALLER_HDR];
    dst        = st->L;
  } else {
    lbm_uint cfp = (lbm_uint)(st->L - ctx->K.data);
    ret_pc     = lbm_enc_u((lbm_uint)(st->ip - st->c->code));
    caller_fp  = lbm_enc_u(cfp);
    caller_hdr = lbm_enc_u(cfp + st->c->nlocals);
    dst        = st->sp - argc - (is_dyn ? 1u : 0u);
  }
  bc_chunk_t raw;
  raw.self = ENC_SYM_NIL;
  /* Resolve while the current frame header is still intact. */
  const bc_vchunk_t *vc = (fun == st->c->self) ? st->c : bc_ccache_lookup_hit(fun);
  if (!vc) {
    vc = bc_resolve_chunk(fun, NULL, &raw);
  }
  if (is_tail || is_dyn) {
    move_down(dst, st->sp - argc, argc);
  }
  lbm_uint b = (lbm_uint)(dst - ctx->K.data);
  if (BC_LIKELY(vc != NULL || raw.self != ENC_SYM_NIL)) {
    lbm_uint nsp, new_hdr;
    if (BC_LIKELY(vc != NULL)) {
      nsp = push_frame_v(ctx, fun, vc, b, argc, ret_pc, caller_fp, caller_hdr);
      new_hdr = b + vc->nlocals;
      /* A tail call copies the return link, and resolving fun may have
         evicted a RAM caller: trust only above new_hdr. */
      if (!bc_ctx_current(ctx) || (is_tail && cur_hdr < ctx->bc_floor)) {
        bc_trust_from(ctx, new_hdr);
      }
    } else {
      nsp = push_frame(ctx, fun, &raw, b, argc, ret_pc, caller_fp, caller_hdr);
      new_hdr = b + raw.nlocals;
      bc_ctx_set_epoch(ctx, 0);
    }
    if (BC_UNLIKELY(--st->budget == 0)) {
      if (BC_LIKELY(lbm_eval_quota_remaining())) {
        st->budget = LBM_BC_BURST;
      } else {
        ctx->K.sp = push_exit_record(ctx, nsp, 0, b, new_hdr, LBM_BC_CONTINUE);
        ctx->app_cont = true;
        return false;
      }
    }
    if (BC_LIKELY(vc != NULL)) {
      st->L  = ctx->K.data + b;
      st->sp = ctx->K.data + nsp;
      st->c  = vc;
      st->ip = vc->code;
      return true;
    }
    ctx->K.sp = nsp;
    bc_run_checked(ctx, b, new_hdr, 0);
    return false;
  }
  if (lbm_is_symbol_nil(caller_hdr)) {
    exit_apply(ctx, b, argc, fun, false, 0, 0, 0);
  } else {
    exit_apply(ctx, b, argc, fun, true,
               lbm_dec_u(ret_pc), lbm_dec_u(caller_fp), lbm_dec_u(caller_hdr));
  }
  return false;
}

static BC_NOINLINE BC_OPT_SIZE bool bc_call_global_slow(eval_context_t *ctx, bc_state_t *st,
                                                        lbm_uint ci, lbm_uint argc, bool is_tail) {
  lbm_value sym = st->c->consts[ci];
  lbm_uint s = lbm_dec_sym(sym);
  if (!is_tail && s < RUNTIME_SYMBOLS_START &&
      SYMBOL_KIND(s) == SYMBOL_KIND_EXTENSION &&
      SYMBOL_IX(s) < lbm_get_max_extensions() &&
      extension_table[SYMBOL_IX(s)].fptr) {
    return bc_call_ext_op(ctx, st, sym, argc);
  }
  lbm_value fun;
  if (s < RUNTIME_SYMBOLS_START) {
    fun = sym;
  } else {
    lbm_cons_t *pair = bc_gcache_get(sym);
    if (BC_UNLIKELY(pair == NULL)) {
      lbm_uint caller_fp = (lbm_uint)(st->L - ctx->K.data);
      bc_exit_unbound_sym(ctx, st->sp, (lbm_uint)(st->ip - st->c->code) - 3u,
                          caller_fp, caller_fp + st->c->nlocals, sym, LBM_BC_CONTINUE);
      return false;
    }
    fun = pair->cdr;
  }
  bool ok = bc_call_finish(ctx, st, fun, argc, is_tail ? 2u : 0u);
  if (ok && s >= RUNTIME_SYMBOLS_START) {
    bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
    if (ge->sym == sym) ge->vc = st->c;
  }
  return ok;
}

static BC_COLD BC_OPT_SIZE bool bc_return_slow(eval_context_t *ctx, bc_state_t *st) {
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
  bool stale_link = (lbm_uint)(hptr - K) < ctx->bc_floor;
  st->L = K + c_fp;
  const bc_vchunk_t *nc = bc_resolve_frame(ctx, st->sp, c_fp, c_hdr, ret_pc);
  if (BC_LIKELY(nc != NULL)) {
    /* The caller has been verified at ret_pc: from here on its own
       return link is the one to check. */
    if (stale_link || !bc_ctx_current(ctx)) bc_trust_from(ctx, c_hdr);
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
  unsigned int slow_op = 0;
  lbm_uint slow_adv = 0;
  const uint8_t *buf_chk_data = NULL;
  bc_state_t st;
  st.ram_reverify          = 0;

#ifdef BC_THREADED
  /* Placed in writable .data (not .rodata) so dispatch loads hit
     zero-wait-state SRAM instead of thrashing the tiny Flash D-cache. */
  static const void *dispatch_tbl[LBM_BC_NUM_OPCODES] = {
    [0 ... (LBM_BC_NUM_OPCODES - 1)] = &&lbl_bc_bad_op,
#define BC_OP(op, chk, pop, push, tr, fl) [op] = &&lbl_##op,
    BC_OPCODE_LIST
#undef BC_OP
  };
  /* With stale frames below the floor RETURN goes through a check
     first. The table entry is switched, so RETURN costs nothing more
     otherwise. */
#define BC_SET_RETURN() \
  (dispatch_tbl[LBM_BC_RETURN] = ctx->bc_dirty ? &&lbl_bc_return_dirty : &&lbl_LBM_BC_RETURN)
  BC_SET_RETURN();
  const void *const *disp = dispatch_tbl;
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
#define BC_SET_RETURN() ((void)0)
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
    CASE(LBM_BC_PUSH_NIL)     *sp++ = ENC_SYM_NIL; COLD_NEXT;
    CASE(LBM_BC_PUSH_T)       *sp++ = ENC_SYM_TRUE; COLD_NEXT;
    CASE(LBM_BC_POP)          sp--; NEXT;
    CASE(LBM_BC_DUP)          { lbm_value v = sp[-1]; *sp++ = v; } COLD_NEXT;
    CASE(LBM_BC_MOV_LOCAL)    { L[ip[0]] = L[ip[1]]; ip += 2; } COLD_NEXT;
    CASE(LBM_BC_MOV_LC)       { L[ip[0]] = consts[ip[1]]; ip += 2; } COLD_NEXT;
    CASE(LBM_BC_MOV_LI)       { lbm_int v = (int8_t)ip[1]; L[ip[0]] = lbm_enc_i(v); ip += 2; } COLD_NEXT;

    CASE(LBM_BC_ADD_LLL) {
      lbm_value a = L[ip[1]], b = L[ip[2]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        L[ip[0]] = (a - LBM_TYPE_I) + b;
        NEXT_ADV(3);
      }
      sp[0] = a; sp[1] = b; slow_op = 0u; goto do_arith_loc_slow;
    }

    CASE(LBM_BC_SUB_LLL) {
      lbm_value a = L[ip[1]], b = L[ip[2]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        L[ip[0]] = (a - b) + LBM_TYPE_I;
        ip += 3;
        COLD_NEXT;
      }
      sp[0] = a; sp[1] = b; slow_op = 1u; goto do_arith_loc_slow;
    }

    CASE(LBM_BC_ADD_TO_LOCAL) {
      lbm_value a = L[ip[0]], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        L[ip[0]] = (a - LBM_TYPE_I) + b;
        sp--;
        NEXT_ADV(1);
      }
      sp[-1] = a; sp[0] = b;
      lbm_value r = bc_arith_slow(ctx, sp + 1, 0u);
      BC_IP_BARRIER(ip);
      L[ip[0]] = r;
      sp--;
      ip++;
    } COLD_NEXT;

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
      L[d] = v;
#ifndef LBM64
      if (BC_LIKELY(BC_IS_F32(v))) {
        bc_fcopy_f32(ctx, sp, &L[d]);
        BC_IP_BARRIER(ip);
      }
#endif
      ip += 2;
    } COLD_NEXT;

    CASE(LBM_BC_FMA_LC_LOCAL) {
      lbm_uint d = ip[0];
      lbm_value dv = L[d], k1 = consts[ip[1]], k2 = consts[ip[2]];
#ifndef LBM64
      if (BC_LIKELY(BC_IS_RAM_F32(dv) && BC_BOTH_F32(k1, k2))) {
        uint32_t d_ix = lbm_dec_ptr(dv);
        float fd = bc_bits_to_f32((uint32_t)heap_ram[d_ix].car);
        float prod = fd * bc_dec_f32(k1);
        float res  = prod + bc_dec_f32(k2);
        heap_ram[d_ix].car = bc_f32_to_bits(res);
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
      slow_adv = 3u; goto do_madd_loc_slow;
    }

    CASE(LBM_BC_MADD_LOCAL) {
      lbm_uint d = ip[0];
      lbm_value dv = L[d], a = sp[-2], b = sp[-1];
      sp -= 2;
#ifndef LBM64
      if (BC_LIKELY(BC_IS_RAM_F32(dv) && BC_BOTH_F32(a, b))) {
        uint32_t d_ix = lbm_dec_ptr(dv);
        float fd = bc_bits_to_f32((uint32_t)heap_ram[d_ix].car);
        float prod = bc_dec_f32(a) * bc_dec_f32(b);
        float res  = fd + prod;
        heap_ram[d_ix].car = bc_f32_to_bits(res);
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
      slow_adv = 1u; goto do_madd_loc_slow;
    }

    CASE(LBM_BC_FCOPY_LOCAL) {
#ifndef LBM64
      lbm_value *dp = &L[ip[0]];
      if (BC_IS_RAM_F32(*dp)) {
        bc_fcopy_f32(ctx, sp, dp);
        BC_IP_BARRIER(ip);
      }
#endif
      ip += 1;
    } COLD_NEXT;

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
          ip += 5; COLD_NEXT;
        }
        sp[0] = a; sp[1] = b; slow_op = 0u; goto do_loop_cmp_slow;
      }
      goto do_loop_slow;
    }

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
          ip += 5; COLD_NEXT;
        }
        sp[0] = a; sp[1] = b; slow_op = 0u; goto do_loop_cmp_slow;
      }
      goto do_loop_slow;
    }

    CASE(LBM_BC_ADDI_JLE_LL) {
      lbm_uint s = ip[0];
      lbm_int k  = (int8_t)ip[1];
      lbm_value a = L[s];
      if (BC_LIKELY(BC_IS_I(a))) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
        L[s] = a;
        lbm_value b = L[ip[2]];
        if (BC_LIKELY(BC_IS_I(b))) {
          if (BC_LIKELY((lbm_int)a <= (lbm_int)b)) goto do_addi_j_taken;
          ip += 5; COLD_NEXT;
        }
        sp[0] = a; sp[1] = b; slow_op = 2u; goto do_loop_cmp_slow;
      }
      goto do_loop_slow;
    }

    CASE(LBM_BC_ADDI_JLT_LI) {
      lbm_uint s = ip[0];
      lbm_int k  = (int8_t)ip[1];
      lbm_int lm = (int8_t)ip[2];
      lbm_value a = L[s];
      if (BC_LIKELY(BC_IS_I(a))) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
        L[s] = a;
        if (BC_LIKELY((lbm_int)a < (lbm_int)lbm_enc_i(lm))) goto do_addi_j_taken;
        ip += 5; COLD_NEXT;
      }
      goto do_loop_slow;
    }

    CASE(LBM_BC_ADDI_JLT_LC) {
      lbm_uint s = ip[0];
      lbm_int k  = (int8_t)ip[1];
      lbm_value a = L[s];
      lbm_value b = consts[ip[2]];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        a += (lbm_uint)k << LBM_VAL_SHIFT;
        L[s] = a;
        if (BC_LIKELY((lbm_int)a < (lbm_int)b)) goto do_addi_j_taken;
        ip += 5; COLD_NEXT;
      }
      goto do_loop_slow;
    }

    CASE(LBM_BC_ADDI_LOCAL) {
      lbm_int k = (int8_t)ip[2];
      lbm_value v = L[ip[1]];
      if (BC_LIKELY(BC_IS_I(v))) {
        L[ip[0]] = v + ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(3);
      }
      sp[0] = v; sp[1] = lbm_enc_i(k); slow_op = 0u; goto do_arith_loc_slow;
    }

    CASE(LBM_BC_SUBI_LOCAL) {
      lbm_int k = (int8_t)ip[2];
      lbm_value v = L[ip[1]];
      if (BC_LIKELY(BC_IS_I(v))) {
        L[ip[0]] = v - ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(3);
      }
      sp[0] = v; sp[1] = lbm_enc_i(k); slow_op = 1u; goto do_arith_loc_slow;
    }

    CASE(LBM_BC_PUSH_ADDI) {
      lbm_value v = L[ip[0]];
      lbm_int k = (int8_t)ip[1];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = v + ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(2);
      }
      sp[0] = v; sp[1] = lbm_enc_i(k); slow_op = 0u; goto do_arith_push_slow;
    }

    CASE(LBM_BC_PUSH_SUBI) {
      lbm_value v = L[ip[0]];
      lbm_int k = (int8_t)ip[1];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = v - ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(2);
      }
      sp[0] = v; sp[1] = lbm_enc_i(k); slow_op = 1u; goto do_arith_push_slow;
    }

    CASE(LBM_BC_PUSH_MULI) {
      lbm_value v = L[ip[0]];
      lbm_int k = (int8_t)ip[1];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = ((v - LBM_TYPE_I) * (lbm_uint)k) | LBM_TYPE_I;
        NEXT_ADV(2);
      }
      sp[0] = v; sp[1] = lbm_enc_i(k); slow_op = 2u; goto do_arith_push_slow;
    }

    CASE(LBM_BC_ADD_I8) {
      lbm_value v = sp[-1];
      lbm_int k = (int8_t)ip[0];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = v + ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(1);
      }
      slow_op = 0u; goto do_arith_i8_slow;
    }

    CASE(LBM_BC_SUB_I8) {
      lbm_value v = sp[-1];
      lbm_int k = (int8_t)ip[0];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = v - ((lbm_uint)k << LBM_VAL_SHIFT);
        NEXT_ADV(1);
      }
      slow_op = 1u; goto do_arith_i8_slow;
    }

    CASE(LBM_BC_MUL_I8) {
      lbm_value v = sp[-1];
      lbm_int k = (int8_t)ip[0];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = ((v - LBM_TYPE_I) * (lbm_uint)k) | LBM_TYPE_I;
        NEXT_ADV(1);
      }
      slow_op = 2u; goto do_arith_i8_slow;
    }

    CASE(LBM_BC_ADD) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = (a - LBM_TYPE_I) + b;
        sp--;
        NEXT;
      }
      slow_op = 0u; goto do_arith_stack_slow;
    }

    CASE(LBM_BC_SUB) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = (a - b) + LBM_TYPE_I;
        sp--;
        NEXT;
      }
      slow_op = 1u; goto do_arith_stack_slow;
    }

    CASE(LBM_BC_MUL) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = ((a - LBM_TYPE_I) * (lbm_uint)lbm_dec_i(b)) | LBM_TYPE_I;
        sp--;
        NEXT;
      }
      slow_op = 2u; goto do_arith_stack_slow;
    }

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
      if (BC_LIKELY(BC_IS_CONS(v))) {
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
    } COLD_NEXT;

      /* Fused compare-and-jump with lazy jump-offset load. */
#define FAST_JN_LI(OP_NAME, IOP, CMP_IX, DISPATCH)              \
    CASE(OP_NAME) {                                             \
      lbm_value a = L[ip[0]];                                   \
      lbm_int k = (int8_t)ip[1];                                \
      if (BC_LIKELY(BC_IS_I(a))) {                              \
        if ((lbm_int)a IOP (lbm_int)lbm_enc_i(k)) {             \
          DISPATCH;                                             \
        }                                                       \
        goto do_jn_taken;                                       \
      }                                                         \
      sp[0] = a; sp[1] = lbm_enc_i(k); slow_op = (CMP_IX);      \
      goto do_jn_slow;                                          \
    }

#define FAST_JN_LL(OP_NAME, IOP, CMP_IX, DISPATCH)              \
    CASE(OP_NAME) {                                             \
      lbm_value a = L[ip[0]];                                   \
      lbm_value b = L[ip[1]];                                   \
      if (BC_LIKELY(BC_BOTH_I(a, b))) {                         \
        if ((lbm_int)a IOP (lbm_int)b) {                        \
          DISPATCH;                                             \
        }                                                       \
        goto do_jn_taken;                                       \
      }                                                         \
      sp[0] = a; sp[1] = b; slow_op = (CMP_IX);                 \
      goto do_jn_slow;                                          \
    }

#define FAST_JN_LC(OP_NAME, IOP, CMP_IX, DISPATCH)              \
    CASE(OP_NAME) {                                             \
      lbm_value a = L[ip[0]];                                   \
      lbm_value b = consts[ip[1]];                              \
      if (BC_BOTH_I(a, b)) {                                    \
        if ((lbm_int)a IOP (lbm_int)b) {                        \
          DISPATCH;                                             \
        }                                                       \
        goto do_jn_taken;                                       \
      }                                                         \
      sp[0] = a; sp[1] = b; slow_op = (CMP_IX);                 \
      goto do_jn_slow;                                          \
    }

#define FAST_JN_STACK(OP_NAME, IOP, CMP_IX, DISPATCH)           \
    CASE(OP_NAME) {                                             \
      lbm_value a = sp[-2], b = sp[-1];                         \
      sp -= 2;                                                  \
      if (BC_LIKELY(BC_BOTH_I(a, b))) {                         \
        if ((lbm_int)a IOP (lbm_int)b) {                        \
          DISPATCH;                                             \
        }                                                       \
        goto do_jn2_taken;                                      \
      }                                                         \
      slow_op = (CMP_IX); goto do_jn2_slow;                     \
    }

    FAST_JN_LL(LBM_BC_JNLT_LL, <,  0u, NEXT_ADV(4))
    FAST_JN_LL(LBM_BC_JNLE_LL, <=, 2u, NEXT_ADV(4))
    FAST_JN_LI(LBM_BC_JNLT_LI, <,  0u, NEXT_ADV(4))
    FAST_JN_LI(LBM_BC_JNEQ_LI, ==, 4u, NEXT_ADV(4))
    FAST_JN_LC(LBM_BC_JNGT_LC, >,  1u, NEXT_ADV(4))
    FAST_JN_LC(LBM_BC_JNLT_LC, <,  0u, NEXT_ADV(4))
    FAST_JN_STACK(LBM_BC_JNGT, >,  1u, NEXT_ADV(2))
    FAST_JN_STACK(LBM_BC_JNLT, <,  0u, NEXT_ADV(2))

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

    CASE(LBM_BC_SETQ_GLOBAL) {
      bc_setq_global_op(ctx, sp, consts[*ip++]);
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
#ifndef BC_THREADED
      if (BC_UNLIKELY(ctx->bc_dirty) && IX(HDR_PTR) < ctx->bc_floor) goto do_return_slow;
#endif
      lbm_value r = sp[-1];
      lbm_value *hptr = HDR_PTR;
      lbm_value caller_hdr = hptr[HDR_CALLER_HDR];
      if (BC_LIKELY(!lbm_is_symbol_nil(caller_hdr))) {
        lbm_uint ret_pc = lbm_dec_u(hptr[HDR_RET_PC]);
        lbm_uint c_fp   = lbm_dec_u(hptr[HDR_CALLER_FP]);
        lbm_uint c_hdr  = lbm_dec_u(caller_hdr);
        lbm_value c_chunk = K_base[c_hdr + HDR_CHUNK];
        const bc_vchunk_t *cc = (c_chunk == c->self) ? c : bc_ccache_lookup_hit(c_chunk);
        if (BC_LIKELY(cc != NULL)) {
          sp = L;
          *sp++ = r;
          L = K_base + c_fp;
          if (BC_UNLIKELY(cc != c)) {
            c = cc;
            consts = cc->consts;
          }
          ip = cc->code + ret_pc;
          NEXT;
        }
      }
      goto do_return_slow;
    }

    CASE(LBM_BC_TAIL_CALL_GLOBAL) {
      lbm_uint ci = RD_U8();
      lbm_uint argc = RD_U8();
      lbm_value sym = consts[ci];
      bc_gcache_t *ge = &bc_gcache[bc_gcache_ix(sym)];
      if (BC_LIKELY(ge->sym == sym)) {
        lbm_value fun = ge->pair->cdr;
        if (BC_LIKELY(fun == c->self && argc == c->nparams)) {
          move_down(L, sp - argc, argc);
          lbm_uint nloc = c->nlocals;
          if (BC_UNLIKELY(nloc > argc)) {
            zero_locals(L + argc, L + nloc);
          }
          sp = L + nloc + FRAME_HDR_SIZE;
          ip = c->code;
          TICK_BUDGET();
          NEXT;
        }
      }
      PACK_ST();
      if (BC_LIKELY(bc_call_global_slow(ctx, &st, ci, argc, true))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_CALL) {
      lbm_uint argc = RD_U8();
      lbm_value fun = sp[-(ptrdiff_t)argc - 1];
      PACK_ST();
      if (BC_LIKELY(bc_call_finish(ctx, &st, fun, argc, 1u))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_TAIL_CALL) {
      lbm_uint argc = RD_U8();
      lbm_value fun = sp[-(ptrdiff_t)argc - 1];
      PACK_ST();
      if (BC_LIKELY(bc_call_finish(ctx, &st, fun, argc, 2u))) goto do_unpack_next;
      return;
    }

    CASE(LBM_BC_CAR) {
      lbm_value v = sp[-1];
      if (BC_LIKELY(BC_IS_CONS(v))) {
        sp[-1] = lbm_ref_cell(v)->car;
        COLD_NEXT;
      }
      if (lbm_is_symbol_nil(v)) COLD_NEXT;
      slow_op = SYMBOL_IX(SYM_CAR); goto do_unop_fund_slow;
    }

    CASE(LBM_BC_CDR) {
      lbm_value v = sp[-1];
      if (BC_LIKELY(BC_IS_CONS(v))) {
        sp[-1] = lbm_ref_cell(v)->cdr;
        COLD_NEXT;
      }
      if (lbm_is_symbol_nil(v)) COLD_NEXT;
      slow_op = SYMBOL_IX(SYM_CDR); goto do_unop_fund_slow;
    }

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
        COLD_NEXT;
      }
      slow_op = 3u; goto do_arith_stack_slow;
    }

    CASE(LBM_BC_MOD) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b) && b != LBM_TYPE_I)) {
        sp[-2] = lbm_enc_i(lbm_dec_i(a) % lbm_dec_i(b));
        sp--;
        COLD_NEXT;
      }
      slow_op = SYMBOL_IX(SYM_MOD); goto do_binop_fund_slow;
    }

      /* Comparisons (zero shifts on tagged i28) */
#define FAST_CMP(IOP, CMP_IX)                                   \
      {                                                         \
        lbm_value a = sp[-2], b = sp[-1];                       \
        if (BC_LIKELY(BC_BOTH_I(a, b))) {                       \
          sp[-2] = BC_BOOL((lbm_int)a IOP (lbm_int)b);          \
          sp--;                                                 \
          COLD_NEXT;                                            \
        }                                                       \
        slow_op = (CMP_IX); goto do_cmp_slow;                   \
      }

    CASE(LBM_BC_LT)     FAST_CMP(<,  0u)
    CASE(LBM_BC_GT)     FAST_CMP(>,  1u)
    CASE(LBM_BC_LE)     FAST_CMP(<=, 2u)
    CASE(LBM_BC_GE)     FAST_CMP(>=, 3u)
    CASE(LBM_BC_NUM_EQ) FAST_CMP(==, 4u)

    CASE(LBM_BC_EQ) {
      lbm_value a = sp[-2], b = sp[-1];
#ifndef LBM64
      if (BC_LIKELY(((a & b) & LBM_PTR_BIT) == 0)) {
        sp[-2] = BC_BOOL(a == b);
        sp--;
        COLD_NEXT;
      }
#else
      if (BC_LIKELY((((a & b) & LBM_PTR_BIT) == 0) &&
                    !BC_IS_F32(a) && !BC_IS_F32(b))) {
        sp[-2] = BC_BOOL(a == b);
        sp--;
        COLD_NEXT;
      }
#endif
      slow_op = SYMBOL_IX(SYM_EQ); goto do_binop_fund_slow;
    }

    CASE(LBM_BC_NOT) {
      sp[-1] = BC_BOOL(lbm_is_symbol_nil(sp[-1]));
    } COLD_NEXT;

    FAST_JN_LI(LBM_BC_JNGT_LI, >,  1u, ip += 4; COLD_NEXT)
    FAST_JN_LI(LBM_BC_JNLE_LI, <=, 2u, ip += 4; COLD_NEXT)
    FAST_JN_LI(LBM_BC_JNGE_LI, >=, 3u, ip += 4; COLD_NEXT)
    FAST_JN_LL(LBM_BC_JNGT_LL, >,  1u, ip += 4; COLD_NEXT)
    FAST_JN_LL(LBM_BC_JNGE_LL, >=, 3u, ip += 4; COLD_NEXT)
    FAST_JN_LL(LBM_BC_JNEQ_LL, ==, 4u, ip += 4; COLD_NEXT)
    FAST_JN_LC(LBM_BC_JNLE_LC, <=, 2u, ip += 4; COLD_NEXT)
    FAST_JN_LC(LBM_BC_JNGE_LC, >=, 3u, ip += 4; COLD_NEXT)
    FAST_JN_STACK(LBM_BC_JNLE, <=, 2u, ip += 2; COLD_NEXT)
    FAST_JN_STACK(LBM_BC_JNGE, >=, 3u, ip += 2; COLD_NEXT)
    FAST_JN_STACK(LBM_BC_JNEQ, ==, 4u, ip += 2; COLD_NEXT)

      /* Bitwise */
    CASE(LBM_BC_PUSH_SHLI) {
      lbm_value v = L[ip[0]];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = ((v - LBM_TYPE_I) << ip[1]) | LBM_TYPE_I;
        NEXT_ADV(2);
      }
      slow_op = SYMBOL_IX(SYM_SHL); goto do_push_shift_slow;
    }

    CASE(LBM_BC_PUSH_SHRI) {
      lbm_value v = L[ip[0]];
      if (BC_LIKELY(BC_IS_I(v))) {
        *sp++ = ((lbm_uint)((lbm_int)v >> ip[1]) & ~LBM_LOW_RESERVED_BITS) | LBM_TYPE_I;
        NEXT_ADV(2);
      }
      slow_op = SYMBOL_IX(SYM_SHR); goto do_push_shift_slow;
    }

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
      slow_op = SYMBOL_IX(SYM_SHL); goto do_binop_fund_slow;
    }

    CASE(LBM_BC_SHR) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        lbm_int sh = lbm_dec_i(b);
        if (BC_LIKELY((lbm_uint)sh < (sizeof(lbm_uint) * 8u - LBM_VAL_SHIFT))) {
          sp[-2] = ((lbm_uint)((lbm_int)a >> (uint32_t)sh) & ~LBM_LOW_RESERVED_BITS) | LBM_TYPE_I;
          sp--;
          COLD_NEXT;
        }
      }
      slow_op = SYMBOL_IX(SYM_SHR); goto do_binop_fund_slow;
    }

    CASE(LBM_BC_BAND) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = a & b;
        sp--;
        NEXT;
      }
      slow_op = SYMBOL_IX(SYM_BITWISE_AND); goto do_binop_fund_slow;
    }

    CASE(LBM_BC_BOR) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = a | b;
        sp--;
        COLD_NEXT;
      }
      slow_op = SYMBOL_IX(SYM_BITWISE_OR); goto do_binop_fund_slow;
    }

    CASE(LBM_BC_BXOR) {
      lbm_value a = sp[-2], b = sp[-1];
      if (BC_LIKELY(BC_BOTH_I(a, b))) {
        sp[-2] = (a ^ b) | LBM_TYPE_I;
        sp--;
        NEXT;
      }
      slow_op = SYMBOL_IX(SYM_BITWISE_XOR); goto do_binop_fund_slow;
    }

    CASE(LBM_BC_BNOT) {
      lbm_value v = sp[-1];
      if (BC_LIKELY(BC_IS_I(v))) {
        sp[-1] = v ^ ~LBM_LOW_RESERVED_BITS;
        COLD_NEXT;
      }
      slow_op = SYMBOL_IX(SYM_BITWISE_NOT); goto do_unop_fund_slow;
    }

      /* Inlined byte-buffer extensions (big endian; arity & extension
         symbol kind are already proven by verify_chunk) */
#define FAST_BUFGET(OP_NAME, NBYTES, READ_EXPR, DISPATCH)               \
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
          DISPATCH;                                                     \
        }                                                               \
      }                                                                 \
      goto do_call_global;                                              \
    }

    FAST_BUFGET(LBM_BC_BUFGET_U8,  1u, lbm_enc_i((lbm_int)d[0]), NEXT_ADV(2))
    FAST_BUFGET(LBM_BC_BUFGET_U16, 2u, lbm_enc_i((lbm_int)bc_rd_u16_be(d)), NEXT_ADV(2))
    CASE(LBM_BC_BUFGET_I8)  { slow_op = 0u; goto do_bufget_signed_try; }
    CASE(LBM_BC_BUFGET_I16) { slow_op = 1u; goto do_bufget_signed_try; }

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
          if (BC_UNLIKELY(bc_ram_bloom != 0u && data != bc_safe_buf_data)) {
            ip += 2;
            buf_chk_data = data;
            goto do_bufset_ram_check;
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
          if (BC_UNLIKELY(bc_ram_bloom != 0u && data != bc_safe_buf_data)) {
            ip += 2;
            buf_chk_data = data;
            goto do_bufset_ram_check;
          }
          NEXT_ADV(2);
        }
      }
      goto do_call_global;
    }

    CASE(LBM_BC_BUFSET_F32) {
      int r = bc_bufset_f32_try(sp - 3);
      if (BC_LIKELY(r != 0)) {
        sp[-3] = ENC_SYM_TRUE;
        sp -= 2;
        ip += 2;
        if (BC_UNLIKELY(r == 2)) goto do_switch_checked;
        COLD_NEXT;
      }
      goto do_call_global;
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
      PACK_ST();
      if (BC_LIKELY(bc_call_fund_op(ctx, &st, consts[ci], argc))) goto do_unpack_next;
      return;
    }

      /* ============================================================ */
      /* Tier 3: Cold / infrequent opcodes                            */

    CASE(LBM_BC_PUSH_CONST_W) { lbm_uint i = bc_rd_u16_at(ip); *sp++ = consts[i]; ip += 2; } COLD_NEXT;
    CASE(LBM_BC_SLIDE) {
      lbm_uint n = ip[0];
      sp[-1 - (ptrdiff_t)n] = sp[-1];
      sp -= n;
      ip++;
    } COLD_NEXT;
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
    } COLD_NEXT;

    CASE(LBM_BC_JMP_NNIL_KEEP) {
      if (!lbm_is_symbol_nil(sp[-1])) {
        int32_t off = RD_I16();
        JUMP_OFF(off);
      } else {
        sp--;
        ip += 2;
      }
    } COLD_NEXT;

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

#ifdef BC_THREADED
lbl_bc_return_dirty:
  if (IX(HDR_PTR) >= ctx->bc_floor) goto lbl_LBM_BC_RETURN;
#endif
do_return_slow:
  PACK_ST();
  if (BC_LIKELY(bc_return_slow(ctx, &st))) goto do_unpack_next;
  return;

do_unpack_next:
  UNPACK_ST();
  BC_SET_RETURN();
  COLD_NEXT;

do_arith_stack_slow:
  sp[-2] = bc_arith_slow(ctx, sp, slow_op);
  sp--;
  COLD_NEXT;

do_arith_i8_slow:
  BC_IP_BARRIER(ip);
  sp[0] = lbm_enc_i((int8_t)ip[0]);
  sp[-1] = bc_arith_slow(ctx, sp + 1, slow_op);
  ip++;
  COLD_NEXT;

do_arith_push_slow:
  BC_IP_BARRIER(ip);
  sp[0] = bc_arith_slow(ctx, sp + 2, slow_op);
  sp++;
  ip += 2;
  COLD_NEXT;

do_arith_loc_slow:
  BC_IP_BARRIER(ip);
  L[ip[0]] = bc_arith_slow(ctx, sp + 2, slow_op);
  ip += 3;
  COLD_NEXT;

do_madd_loc_slow:
  BC_IP_BARRIER(ip);
  L[ip[0]] = bc_madd_slow(ctx, sp + 3);
  ip += slow_adv;
  COLD_NEXT;

do_cmp_slow:
  sp[-2] = BC_BOOL(bc_cmp_slow(ctx, sp, slow_op));
  sp--;
  COLD_NEXT;

do_jn_slow:
  if (!bc_cmp_slow(ctx, sp + 2, slow_op)) goto do_jn_taken;
  BC_IP_BARRIER(ip);
  ip += 4;
  COLD_NEXT;

do_jn2_slow:
  if (!bc_cmp_slow(ctx, sp + 2, slow_op)) goto do_jn2_taken;
  BC_IP_BARRIER(ip);
  ip += 2;
  COLD_NEXT;

do_loop_slow: {
  BC_IP_BARRIER(ip);
  uint8_t lop = ip[-1];
  lbm_value a = L[ip[0]];
  lbm_value step = (lop == LBM_BC_ADD_JLT_LLL) ? L[ip[1]] : lbm_enc_i((int8_t)ip[1]);
  sp[0] = a; sp[1] = step;
  a = bc_arith_slow(ctx, sp + 2, 0u);
  L[ip[0]] = a;
  lbm_value b = (lop == LBM_BC_ADDI_JLT_LI) ? lbm_enc_i((int8_t)ip[2])
              : (lop == LBM_BC_ADDI_JLT_LC) ? consts[ip[2]]
              : L[ip[2]];
  sp[0] = a; sp[1] = b;
  slow_op = (lop == LBM_BC_ADDI_JLE_LL) ? 2u : 0u;
  goto do_loop_cmp_slow;
}

do_loop_cmp_slow:
  if (bc_cmp_slow(ctx, sp + 2, slow_op)) goto do_addi_j_taken;
  BC_IP_BARRIER(ip);
  ip += 5;
  COLD_NEXT;

do_binop_fund_slow:
  sp[-2] = bc_binop_fund_slow(ctx, sp, slow_op);
  sp--;
  COLD_NEXT;

do_unop_fund_slow:
  sp[-1] = bc_unop_fund_slow(ctx, sp, slow_op);
  COLD_NEXT;

do_push_shift_slow:
  BC_IP_BARRIER(ip);
  sp[0] = L[ip[0]];
  sp[1] = lbm_enc_i((lbm_int)ip[1]);
  sp[0] = bc_binop_fund_slow(ctx, sp + 2, slow_op);
  sp++;
  ip += 2;
  COLD_NEXT;

do_bufget_signed_try:
  if (BC_LIKELY(bc_bufget_signed_try(sp - 2, slow_op != 0u))) {
    sp--;
    ip += 2;
    COLD_NEXT;
  }
  goto do_call_global;

do_bufset_ram_check:
  if (bc_bufset_check_ram_code(buf_chk_data)) goto do_switch_checked;
  bc_safe_buf_data = buf_chk_data;
  COLD_NEXT;

do_call_global_miss: {
  BC_IP_BARRIER(ip);
  lbm_uint ci = ip[0];
  lbm_uint argc = ip[1];
  ip += 2;
  PACK_ST();
  if (BC_LIKELY(bc_call_global_slow(ctx, &st, ci, argc, false))) goto do_unpack_next;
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
#undef BC_SET_RETURN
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
#undef CASE
#undef NEXT
#undef NEXT_ADV
#undef COLD_NEXT
}

#ifdef BC_THREADED
#pragma GCC diagnostic pop
#endif
#undef BC_OPCODE_LIST

/****************************************************/
/* Compact checked fallback for unverified chunks    */

/* Active operand stack floor in bc_run_checked: prevents popping or
   leaking any live trap record / internal continuation in [ob .. sp). */
static BC_OPT_SIZE lbm_value *bc_find_trap_ob(lbm_value *ob, lbm_value *sp) {
  for (lbm_value *p = sp; p > ob; ) {
    --p;
    if (BC_UNLIKELY(BC_IS_CONTINUATION(*p))) return p + 1;
  }
  return ob;
}

typedef struct {
  eval_context_t *ctx;
  lbm_value      *sp;
  lbm_value      *kend;
  lbm_value      *L;
  lbm_value      *ob;
  lbm_value      *trap_ob;
  const uint8_t  *ip;
  const uint8_t  *cend;
  int32_t         budget;
  bc_chunk_t      c;
  lbm_uint        c_epoch;
} bc_chk_t;

static inline lbm_uint chk_ix(const bc_chk_t *s, const lbm_value *p) {
  return (lbm_uint)(p - s->ctx->K.data);
}
static inline lbm_uint chk_pc(const bc_chk_t *s) {
  return (lbm_uint)(s->ip - s->c.code);
}
static inline lbm_value chk_hdr(const bc_chk_t *s, int f) {
  return s->ob[(ptrdiff_t)f - (ptrdiff_t)FRAME_HDR_SIZE];
}

static BC_COLD BC_OPT_SIZE noreturn void chk_malformed(const bc_chk_t *s) {
  bc_malformed(s->ctx, chk_ix(s, s->sp), chk_hdr(s, HDR_CHUNK));
}

static BC_NOINLINE BC_OPT_SIZE uint16_t chk_rd_u16(bc_chk_t *s) {
  uint16_t v = bc_rd_u16_at(s->ip);
  s->ip += 2;
  return v;
}

static BC_NOINLINE BC_OPT_SIZE lbm_value *chk_local(const bc_chk_t *s, lbm_uint idx) {
  lbm_uint nloc = (lbm_uint)(s->ob - s->L) - FRAME_HDR_SIZE;
  if (idx >= nloc) chk_malformed(s);
  return &s->L[idx];
}

static BC_NOINLINE BC_OPT_SIZE lbm_value *chk_rd_local(bc_chk_t *s) {
  return chk_local(s, *s->ip++);
}

static BC_NOINLINE BC_OPT_SIZE lbm_value chk_const(const bc_chk_t *s, lbm_uint idx) {
  if (idx >= s->c.nconsts) chk_malformed(s);
  return s->c.consts[idx];
}

static BC_NOINLINE BC_OPT_SIZE lbm_value chk_rd_const(bc_chk_t *s) {
  return chk_const(s, *s->ip++);
}

static BC_NOINLINE BC_OPT_SIZE void chk_need(const bc_chk_t *s, lbm_uint n) {
  if (s->sp - s->trap_ob < (ptrdiff_t)n) chk_malformed(s);
}

static BC_NOINLINE BC_OPT_SIZE void chk_room(const bc_chk_t *s, lbm_uint n) {
  if ((lbm_uint)(s->kend - s->sp) <= n) bc_stack_error(s->ctx, chk_ix(s, s->sp));
}

static BC_NOINLINE BC_OPT_SIZE void chk_push(bc_chk_t *s, lbm_value v) {
  if (s->sp >= s->kend) bc_stack_error(s->ctx, chk_ix(s, s->sp));
  *s->sp++ = v;
}

static BC_NOINLINE BC_OPT_SIZE lbm_value chk_pop(bc_chk_t *s) {
  if (s->sp <= s->trap_ob) chk_malformed(s);
  return *--s->sp;
}

static BC_NOINLINE BC_OPT_SIZE void chk_load_frame(bc_chk_t *s, lbm_uint fp, lbm_uint hdr, lbm_uint pc) {
  eval_context_t *ctx = s->ctx;
  if (fp > hdr || hdr > ctx->K.size || ctx->K.size - hdr < FRAME_HDR_SIZE) {
    bc_malformed(ctx, chk_ix(s, s->sp), ENC_SYM_NIL);
  }
  s->L = ctx->K.data + fp;
  s->ob = ctx->K.data + hdr + FRAME_HDR_SIZE;
  if (s->sp < s->ob) chk_malformed(s);
  lbm_value chunk_v = chk_hdr(s, HDR_CHUNK);
  if (chunk_v != s->c.self || s->c_epoch != bc_checked_epoch) {
    if (!decode_chunk(chunk_v, &s->c)) chk_malformed(s);
    s->c_epoch = bc_checked_epoch;
  }
  if (hdr - fp != s->c.nlocals || pc >= s->c.code_len) chk_malformed(s);
  s->cend = s->c.code + s->c.code_len;
  s->ip = s->c.code + pc;
  s->trap_ob = bc_find_trap_ob(s->ob, s->sp);
}

static BC_NOINLINE BC_OPT_SIZE void chk_reload_cur(bc_chk_t *s) {
  chk_load_frame(s, chk_ix(s, s->L), chk_ix(s, s->ob) - FRAME_HDR_SIZE, chk_pc(s));
}

static BC_NOINLINE BC_OPT_SIZE uint8_t chk_fetch_op(bc_chk_t *s) {
  if (BC_UNLIKELY(s->c_epoch != bc_checked_epoch)) {
    chk_reload_cur(s);
  }
  if (BC_UNLIKELY(s->cend - s->ip < LBM_BC_MAX_INSTR_LEN)) {
    if (s->ip >= s->cend) chk_malformed(s);
    unsigned int len = lbm_bc_instr_len(*s->ip);
    if (len == 0 || (lbm_uint)(s->cend - s->ip) < len) chk_malformed(s);
  }
  return *s->ip++;
}

static BC_NOINLINE BC_OPT_SIZE void chk_enter_frame(bc_chk_t *s, lbm_uint fp) {
  s->L = s->ctx->K.data + fp;
  s->ob = s->L + s->c.nlocals + FRAME_HDR_SIZE;
  s->cend = s->c.code + s->c.code_len;
  s->ip = s->c.code;
  s->trap_ob = s->ob;
}

static BC_NOINLINE BC_OPT_SIZE bool chk_jump(bc_chk_t *s, lbm_int off) {
  lbm_int target = (lbm_int)chk_pc(s) + off;
  if (target < 0 || (lbm_uint)target >= s->c.code_len) chk_malformed(s);
  if (off < 0 && --s->budget == 0) {
    if (lbm_eval_quota_remaining()) {
      s->budget = LBM_BC_BURST;
    } else {
      eval_context_t *ctx = s->ctx;
      lbm_uint fp = chk_ix(s, s->L), hdr = chk_ix(s, s->ob) - FRAME_HDR_SIZE;
      ctx->K.sp = push_exit_record(ctx, chk_ix(s, s->sp), (lbm_uint)target, fp, hdr, LBM_BC_CONTINUE);
      ctx->app_cont = true;
      return false;
    }
  }
  s->ip = s->c.code + target;
  return true;
}

static BC_NOINLINE BC_OPT_SIZE lbm_value chk_arith(bc_chk_t *s, lbm_value a, lbm_value b,
                                                   unsigned int op_ix) {
  chk_room(s, 2u);
  s->sp[0] = a;
  s->sp[1] = b;
  return bc_arith_slow(s->ctx, s->sp + 2, op_ix);
}

static BC_NOINLINE BC_OPT_SIZE lbm_value chk_madd(bc_chk_t *s, lbm_value cv, lbm_value a, lbm_value b) {
  chk_room(s, 3u);
  s->sp[0] = cv;
  s->sp[1] = a;
  s->sp[2] = b;
  return bc_madd_slow(s->ctx, s->sp + 3);
}

static BC_NOINLINE BC_OPT_SIZE bool chk_call_ext(bc_chk_t *s, extension_fptr fn,
                                                 lbm_value sym, lbm_uint argc) {
  eval_context_t *ctx = s->ctx;
  ctx->K.sp = chk_ix(s, s->sp);
  bool pure = lbm_extension_is_pure(SYMBOL_IX(lbm_dec_sym(sym)));
  if (!pure) lbm_bc_mutation_unknown();
  lbm_value res = call_with_gc(fn, s->sp - argc, argc, sym);
  s->sp -= argc;
  if (lbm_eval_handle_blocking_extension()) {
    lbm_uint fp = chk_ix(s, s->L), hdr = chk_ix(s, s->ob) - FRAME_HDR_SIZE;
    ctx->K.sp = push_exit_record(ctx, chk_ix(s, s->sp), chk_pc(s), fp, hdr, LBM_BC_RESUME);
    return false;
  }
  if (!pure) {
    bc_gcache_flush();
    bc_checked_epoch++;
    chk_reload_cur(s);
  }
  chk_push(s, res);
  return true;
}

static BC_NOINLINE BC_OPT_SIZE bool chk_call_op(bc_chk_t *s, uint8_t op) {
  eval_context_t *ctx = s->ctx;
  lbm_uint instr_pc = chk_pc(s) - 1u;
  lbm_uint fp_ix = chk_ix(s, s->L);
  lbm_uint hdr_ix = chk_ix(s, s->ob) - FRAME_HDR_SIZE;
  bool is_tail = (op == LBM_BC_TAIL_CALL_GLOBAL || op == LBM_BC_TAIL_CALL);
  lbm_value fun;
  lbm_uint argc;
  lbm_value *base;

  if (op == LBM_BC_CALL_GLOBAL || op == LBM_BC_TAIL_CALL_GLOBAL) {
    lbm_value sym = chk_rd_const(s);
    argc = *s->ip++;
    chk_need(s, argc);
    base = s->sp - argc;
    if (!lbm_is_symbol(sym)) chk_malformed(s);
    lbm_uint sym_id = lbm_dec_sym(sym);
    if (sym_id < RUNTIME_SYMBOLS_START) {
      if (!is_tail && SYMBOL_KIND(sym_id) == SYMBOL_KIND_EXTENSION &&
          SYMBOL_IX(sym_id) < lbm_get_max_extensions() && extension_table[SYMBOL_IX(sym_id)].fptr) {
        return chk_call_ext(s, extension_table[SYMBOL_IX(sym_id)].fptr, sym, argc);
      }
      fun = sym;
    } else {
      lbm_cons_t *pair = bc_gcache_get(sym);
      if (!pair) {
        bc_exit_unbound_sym(ctx, s->sp, instr_pc, fp_ix, hdr_ix, sym, LBM_BC_CONTINUE);
        return false;
      }
      fun = pair->cdr;
    }
  } else {
    argc = *s->ip++;
    chk_need(s, argc + 1u);
    base = s->sp - argc;
    fun = base[-1];
    move_down(base - 1, base, argc);
    base--;
    s->sp--;
  }

  lbm_value ret_pc, caller_fp, caller_hdr;
  lbm_value *dst;
  if (is_tail) {
    if (s->trap_ob != s->ob) chk_malformed(s);
    ret_pc     = chk_hdr(s, HDR_RET_PC);
    caller_fp  = chk_hdr(s, HDR_CALLER_FP);
    caller_hdr = chk_hdr(s, HDR_CALLER_HDR);
    dst        = s->L;
  } else {
    ret_pc     = lbm_enc_u(chk_pc(s));
    caller_fp  = lbm_enc_u(fp_ix);
    caller_hdr = lbm_enc_u(hdr_ix);
    dst        = base;
  }

  bc_chunk_t nc;
  const bc_chunk_t *cc = &s->c;
  lbm_uint dec_epoch = s->c_epoch;
  if (fun != s->c.self || s->c_epoch != bc_checked_epoch) {
    dec_epoch = bc_checked_epoch;
    cc = decode_chunk(fun, &nc) ? &nc : NULL;
  }

  if (is_tail) {
    move_down(s->L, base, argc);
    s->sp = s->L + argc;
  }
  lbm_uint b = chk_ix(s, dst);
  if (cc) {
    lbm_uint nsp = push_frame(ctx, fun, cc, b, argc, ret_pc, caller_fp, caller_hdr);
    s->sp = ctx->K.data + nsp;
    if (cc != &s->c) { s->c = nc; s->c_epoch = dec_epoch; }
    ctx->K.sp = nsp;
    chk_enter_frame(s, b);
    if (--s->budget == 0) {
      if (lbm_eval_quota_remaining()) {
        s->budget = LBM_BC_BURST;
      } else {
        ctx->K.sp = push_exit_record(ctx, nsp, 0, b, chk_ix(s, s->ob) - FRAME_HDR_SIZE, LBM_BC_CONTINUE);
        ctx->app_cont = true;
        return false;
      }
    }
    return true;
  }
  if (lbm_is_symbol_nil(caller_hdr)) {
    exit_apply(ctx, b, argc, fun, false, 0, 0, 0);
  } else {
    exit_apply(ctx, b, argc, fun, true,
               lbm_dec_u(ret_pc), lbm_dec_u(caller_fp), lbm_dec_u(caller_hdr));
  }
  return false;
}

static BC_NOINLINE BC_OPT_SIZE void bc_run_checked_loop(bc_chk_t *s) {
  eval_context_t *ctx = s->ctx;

  for (;;) {
    uint8_t op = chk_fetch_op(s);

    switch (op) {
    case LBM_BC_PUSH_NIL:     chk_push(s, ENC_SYM_NIL); continue;
    case LBM_BC_PUSH_T:       chk_push(s, ENC_SYM_TRUE); continue;
    case LBM_BC_PUSH_I8:      chk_push(s, lbm_enc_i((int8_t)*s->ip++)); continue;
    case LBM_BC_PUSH_CONST:   chk_push(s, chk_rd_const(s)); continue;
    case LBM_BC_PUSH_CONST_W: { lbm_uint i = chk_rd_u16(s); chk_push(s, chk_const(s, i)); } continue;
    case LBM_BC_POP:          (void)chk_pop(s); continue;
    case LBM_BC_DUP:          chk_need(s, 1u); chk_push(s, s->sp[-1]); continue;
    case LBM_BC_SLIDE: {
      lbm_uint n = *s->ip++;
      chk_need(s, n + 1u);
      s->sp[-1 - (ptrdiff_t)n] = s->sp[-1];
      s->sp -= n;
    } continue;

    case LBM_BC_GET_LOCAL: chk_push(s, *chk_rd_local(s)); continue;
    case LBM_BC_SET_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      *dp = chk_pop(s);
    } continue;
    case LBM_BC_TEE_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      chk_need(s, 1u);
      *dp = s->sp[-1];
    } continue;
    case LBM_BC_GET_GLOBAL: {
      lbm_value sym = chk_rd_const(s);
      if (!lbm_is_symbol(sym)) chk_malformed(s);
      if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) { chk_push(s, sym); continue; }
      lbm_cons_t *pair = bc_gcache_get(sym);
      if (pair) { chk_push(s, pair->cdr); continue; }
      bc_exit_unbound_sym(ctx, s->sp, chk_pc(s), chk_ix(s, s->L),
                          chk_ix(s, s->ob) - FRAME_HDR_SIZE, sym, LBM_BC_RESUME);
      return;
    }
    case LBM_BC_SETQ_GLOBAL: {
      lbm_value sym = chk_rd_const(s);
      chk_need(s, 1u);
      if (!lbm_is_symbol(sym) || lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) chk_malformed(s);
      bc_setq_global_op(ctx, s->sp, sym);
    } continue;
    case LBM_BC_DEFINE_GLOBAL: {
      lbm_value sym = chk_rd_const(s);
      chk_need(s, 1u);
      if (!lbm_is_symbol(sym)) chk_malformed(s);
      if (lbm_dec_sym(sym) < RUNTIME_SYMBOLS_START) {
        ctx->K.sp = chk_ix(s, s->sp);
        lbm_set_error_reason((char*)lbm_error_str_built_in);
        lbm_eval_error(ENC_SYM_EERROR, sym);
      }
      bc_define_global_slow(ctx, s->sp, sym, s->sp[-1]);
    } continue;

    case LBM_BC_JMP:
      if (!chk_jump(s, (int16_t)chk_rd_u16(s))) return;
      continue;
    case LBM_BC_TRAP_BEGIN: {
      lbm_int off = (int16_t)chk_rd_u16(s);
      lbm_int target = (lbm_int)chk_pc(s) + off;
      if (off < 0 || (lbm_uint)target >= s->c.code_len) chk_malformed(s);
      s->sp = bc_trap_begin_op(ctx, s->sp, (lbm_uint)target, chk_ix(s, s->L),
                               chk_ix(s, s->ob) - FRAME_HDR_SIZE);
      s->trap_ob = s->sp;
    } continue;
    case LBM_BC_TRAP_END: {
      if (s->sp != s->trap_ob + 1 || s->trap_ob < s->ob + 3u + EXIT_RECORD_SIZE) chk_malformed(s);
      s->sp = bc_trap_end_op(ctx, s->sp, chk_hdr(s, HDR_CHUNK));
      s->trap_ob = bc_find_trap_ob(s->ob, s->sp);
    } continue;
    case LBM_BC_ATOMIC_BEGIN: ctx->K.sp = chk_ix(s, s->sp); lbm_eval_set_atomic(true); continue;
    case LBM_BC_ATOMIC_END:   lbm_eval_set_atomic(false); continue;
    case LBM_BC_JMP_NIL: {
      lbm_int off = (int16_t)chk_rd_u16(s);
      if (lbm_is_symbol_nil(chk_pop(s)) && !chk_jump(s, off)) return;
    } continue;
    case LBM_BC_JMP_NIL_KEEP:
    case LBM_BC_JMP_NNIL_KEEP: {
      lbm_int off = (int16_t)chk_rd_u16(s);
      chk_need(s, 1u);
      bool is_nil = lbm_is_symbol_nil(s->sp[-1]);
      if (op == LBM_BC_JMP_NIL_KEEP ? is_nil : !is_nil) {
        if (!chk_jump(s, off)) return;
      } else {
        s->sp--;
      }
    } continue;
    case LBM_BC_JMP_LOCAL_NIL:
    case LBM_BC_JMP_LOCAL_NNIL: {
      lbm_value *p = chk_rd_local(s);
      lbm_int off = (int16_t)chk_rd_u16(s);
      bool is_nil = lbm_is_symbol_nil(*p);
      if ((op == LBM_BC_JMP_LOCAL_NIL ? is_nil : !is_nil) && !chk_jump(s, off)) return;
    } continue;
    case LBM_BC_UNCONS_JMP: {
      lbm_value *sp_ = chk_rd_local(s);
      lbm_value *cp  = chk_rd_local(s);
      lbm_value *tp  = chk_rd_local(s);
      lbm_int off = (int16_t)chk_rd_u16(s);
      if (lbm_is_cons(*sp_)) {
        lbm_cons_t *cell = lbm_ref_cell(*sp_);
        lbm_value h = cell->car, tl = cell->cdr;
        *cp = h;
        *tp = tl;
      } else if (!chk_jump(s, off)) {
        return;
      }
    } continue;

    case LBM_BC_CALL_FUND:
    case LBM_BC_CALL_EXT:
    case LBM_BC_CALL_APPFUN: {
      lbm_value sym = chk_rd_const(s);
      lbm_uint argc = *s->ip++;
      chk_need(s, argc);
      lbm_uint sym_id = lbm_is_symbol(sym) ? lbm_dec_sym(sym) : 0;
      lbm_uint ix = SYMBOL_IX(sym_id);
      if (op == LBM_BC_CALL_FUND) {
        if (SYMBOL_KIND(sym_id) != SYMBOL_KIND_FUNDAMENTAL || ix >= lbm_num_fundamentals) chk_malformed(s);
        ctx->K.sp = chk_ix(s, s->sp);
        lbm_value res = call_with_gc(fundamental_table[ix], s->sp - argc, argc, sym);
        s->sp -= argc;
        if (!fundamental_is_pure(ix, argc)) {
          bc_gcache_flush();
          bc_checked_epoch++;
          chk_reload_cur(s);
        }
        chk_push(s, res);
      } else if (op == LBM_BC_CALL_EXT) {
        if (SYMBOL_KIND(sym_id) != SYMBOL_KIND_EXTENSION || ix >= lbm_get_max_extensions() ||
            !extension_table[ix].fptr) chk_malformed(s);
        if (!chk_call_ext(s, extension_table[ix].fptr, sym, argc)) return;
      } else {
        if (SYMBOL_KIND(sym_id) != SYMBOL_KIND_APPFUN || ix >= lbm_eval_num_apply_funs()) chk_malformed(s);
        chk_room(s, EXIT_RECORD_SIZE + 1u);
        bc_call_appfun_op(ctx, s->sp, sym, argc, chk_pc(s), chk_ix(s, s->L),
                          chk_ix(s, s->ob) - FRAME_HDR_SIZE);
        return;
      }
    } continue;

    case LBM_BC_BUFGET_U8: case LBM_BC_BUFGET_I8:
    case LBM_BC_BUFGET_U16: case LBM_BC_BUFGET_I16:
    case LBM_BC_BUFSET_8: case LBM_BC_BUFSET_16:
    case LBM_BC_BUFGET_F32: case LBM_BC_BUFSET_F32:
      op = LBM_BC_CALL_GLOBAL;
      /* fall through */
    case LBM_BC_CALL_GLOBAL:
    case LBM_BC_TAIL_CALL_GLOBAL:
    case LBM_BC_CALL:
    case LBM_BC_TAIL_CALL:
      if (!chk_call_op(s, op)) return;
      continue;

    case LBM_BC_RETURN: {
      if (s->trap_ob != s->ob) chk_malformed(s);
      lbm_value r = chk_pop(s);
      lbm_value ret_pc     = chk_hdr(s, HDR_RET_PC);
      lbm_value caller_fp  = chk_hdr(s, HDR_CALLER_FP);
      lbm_value caller_hdr = chk_hdr(s, HDR_CALLER_HDR);
      s->sp = s->L;
      if (lbm_is_symbol_nil(caller_hdr)) {
        ctx->K.sp = chk_ix(s, s->sp);
        ctx->r = r;
        ctx->app_cont = true;
        return;
      }
      chk_load_frame(s, lbm_dec_u(caller_fp), lbm_dec_u(caller_hdr), lbm_dec_u(ret_pc));
      chk_push(s, r);
    } continue;

    case LBM_BC_ADD: case LBM_BC_SUB: case LBM_BC_MUL: case LBM_BC_DIV:
      chk_need(s, 2u);
      s->sp[-2] = bc_arith_slow(ctx, s->sp, (unsigned int)(op - LBM_BC_ADD));
      s->sp--; continue;
    case LBM_BC_NUM_EQ: case LBM_BC_LT: case LBM_BC_GT: case LBM_BC_LE: case LBM_BC_GE: {
      unsigned int cmp = (op == LBM_BC_NUM_EQ) ? 4u : (unsigned int)(op - LBM_BC_LT);
      chk_need(s, 2u);
      s->sp[-2] = BC_BOOL(bc_cmp_slow(ctx, s->sp, cmp));
      s->sp--; continue;
    }
    case LBM_BC_MOD:  case LBM_BC_EQ:
    case LBM_BC_SHL:  case LBM_BC_SHR:
    case LBM_BC_BAND: case LBM_BC_BOR: case LBM_BC_BXOR: {
      static const uint8_t bit_ix[5] = {
        SYMBOL_IX(SYM_SHL), SYMBOL_IX(SYM_SHR),
        SYMBOL_IX(SYM_BITWISE_AND), SYMBOL_IX(SYM_BITWISE_OR), SYMBOL_IX(SYM_BITWISE_XOR)
      };
      lbm_uint ix = (op == LBM_BC_MOD) ? SYMBOL_IX(SYM_MOD)
                  : (op == LBM_BC_EQ)  ? SYMBOL_IX(SYM_EQ)
                  :                      bit_ix[op - LBM_BC_SHL];
      chk_need(s, 2u);
      s->sp[-2] = bc_binop_fund_slow(ctx, s->sp, ix);
      s->sp--; continue;
    }
    case LBM_BC_BNOT: case LBM_BC_CAR: case LBM_BC_CDR: {
      lbm_uint ix = (op == LBM_BC_BNOT) ? SYMBOL_IX(SYM_BITWISE_NOT)
                  : (op == LBM_BC_CAR)  ? SYMBOL_IX(SYM_CAR) : SYMBOL_IX(SYM_CDR);
      chk_need(s, 1u);
      lbm_value v = s->sp[-1];
      if (op != LBM_BC_BNOT && lbm_is_cons(v)) {
        s->sp[-1] = (op == LBM_BC_CAR) ? lbm_car(v) : lbm_cdr(v);
      } else {
        s->sp[-1] = bc_unop_fund_slow(ctx, s->sp, ix);
      }
    } continue;
    case LBM_BC_NOT:  chk_need(s, 1u); s->sp[-1] = BC_BOOL(lbm_is_symbol_nil(s->sp[-1])); continue;
    case LBM_BC_CONS: chk_need(s, 2u); s->sp[-2] = bc_cons_slow(ctx, s->sp); s->sp--; continue;

    case LBM_BC_MOV_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      *dp = *chk_rd_local(s);
    } continue;
    case LBM_BC_MOV_LC: {
      lbm_value *dp = chk_rd_local(s);
      *dp = chk_rd_const(s);
    } continue;
    case LBM_BC_MOV_LI: {
      lbm_value *dp = chk_rd_local(s);
      *dp = lbm_enc_i((int8_t)*s->ip++);
    } continue;

    case LBM_BC_ADD_I8: case LBM_BC_SUB_I8: case LBM_BC_MUL_I8: {
      lbm_int k = (int8_t)*s->ip++;
      chk_need(s, 1u);
      chk_room(s, 1u);
      s->sp[0] = lbm_enc_i(k);
      s->sp[-1] = bc_arith_slow(ctx, s->sp + 1,
                                (op == LBM_BC_ADD_I8) ? 0u : (op == LBM_BC_SUB_I8) ? 1u : 2u);
    } continue;

    case LBM_BC_PUSH_ADDI: case LBM_BC_PUSH_SUBI: case LBM_BC_PUSH_MULI: {
      lbm_value a = *chk_rd_local(s);
      lbm_value b = lbm_enc_i((int8_t)*s->ip++);
      chk_push(s, chk_arith(s, a, b, (unsigned int)(op - LBM_BC_PUSH_ADDI)));
    } continue;

    case LBM_BC_ADD_LLL: case LBM_BC_SUB_LLL:
    case LBM_BC_ADDI_LOCAL: case LBM_BC_SUBI_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      lbm_value a = *chk_rd_local(s);
      lbm_value b = (op == LBM_BC_ADDI_LOCAL || op == LBM_BC_SUBI_LOCAL)
                  ? lbm_enc_i((int8_t)*s->ip++)
                  : *chk_rd_local(s);
      unsigned int aop = (op == LBM_BC_SUB_LLL || op == LBM_BC_SUBI_LOCAL) ? 1u : 0u;
      *dp = chk_arith(s, a, b, aop);
    } continue;

    case LBM_BC_ADD_TO_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      chk_need(s, 1u);
      chk_room(s, 1u);
      s->sp[0] = s->sp[-1]; s->sp[-1] = *dp;
      *dp = bc_arith_slow(ctx, s->sp + 1, 0u);
      s->sp--;
    } continue;

    case LBM_BC_BAND_C: {
      lbm_value bv = chk_rd_const(s);
      chk_need(s, 1u);
      chk_room(s, 1u);
      s->sp[0] = bv;
      s->sp[-1] = bc_binop_fund_slow(ctx, s->sp + 1, SYMBOL_IX(SYM_BITWISE_AND));
    } continue;

    case LBM_BC_PUSH_SHLI: case LBM_BC_PUSH_SHRI: {
      lbm_value a = *chk_rd_local(s);
      lbm_uint sh = *s->ip++;
      chk_room(s, 2u);
      s->sp[0] = a; s->sp[1] = lbm_enc_i((lbm_int)sh);
      chk_push(s, bc_binop_fund_slow(ctx, s->sp + 2,
                                     SYMBOL_IX(op == LBM_BC_PUSH_SHLI ? SYM_SHL : SYM_SHR)));
    } continue;

    case LBM_BC_PUSH_MADD_LLL: {
      lbm_value a  = *chk_rd_local(s);
      lbm_value b  = *chk_rd_local(s);
      lbm_value cv = *chk_rd_local(s);
      chk_push(s, chk_madd(s, cv, a, b));
    } continue;
    case LBM_BC_FBOX_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      lbm_value v   = chk_rd_const(s);
      *dp = BC_IS_F32(v) ? bc_enc_f32_fast(ctx, s->sp, bc_dec_f32(v)) : v;
    } continue;
    case LBM_BC_FMA_LC_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      lbm_value k1v = chk_rd_const(s);
      lbm_value k2v = chk_rd_const(s);
      *dp = chk_madd(s, k2v, *dp, k1v);
    } continue;
    case LBM_BC_MADD_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      chk_need(s, 2u);
      lbm_value av = s->sp[-2], bv = s->sp[-1];
      s->sp -= 2;
      *dp = chk_madd(s, *dp, av, bv);
    } continue;
    case LBM_BC_FCOPY_LOCAL: {
      lbm_value *dp = chk_rd_local(s);
      if (BC_IS_F32(*dp)) *dp = bc_enc_f32_fast(ctx, s->sp, bc_dec_f32(*dp));
    } continue;

    case LBM_BC_ADD_JLT_LLL:
    case LBM_BC_ADDI_JLT_LL: case LBM_BC_ADDI_JLE_LL:
    case LBM_BC_ADDI_JLT_LI: case LBM_BC_ADDI_JLT_LC: {
      lbm_value *dp   = chk_rd_local(s);
      lbm_uint arg1   = *s->ip++;
      lbm_uint arg2   = *s->ip++;
      lbm_int off     = (int16_t)chk_rd_u16(s);
      lbm_value step  = (op == LBM_BC_ADD_JLT_LLL) ? *chk_local(s, arg1) : lbm_enc_i((int8_t)arg1);
      lbm_value b_val = (op == LBM_BC_ADDI_JLT_LC) ? chk_const(s, arg2)
                      : (op == LBM_BC_ADDI_JLT_LI) ? lbm_enc_i((int8_t)arg2) : ENC_SYM_NIL;
      lbm_value *limp = (op != LBM_BC_ADDI_JLT_LC && op != LBM_BC_ADDI_JLT_LI)
                      ? chk_local(s, arg2) : NULL;
      lbm_value a = chk_arith(s, *dp, step, 0u);
      *dp = a;
      s->sp[0] = a;
      s->sp[1] = limp ? *limp : b_val;
      if (bc_cmp_slow(ctx, s->sp + 2, op == LBM_BC_ADDI_JLE_LL ? 2u : 0u) && !chk_jump(s, off)) return;
    } continue;

    case LBM_BC_JNLT: case LBM_BC_JNGT: case LBM_BC_JNLE:
    case LBM_BC_JNGE: case LBM_BC_JNEQ:
    case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
    case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI:
    case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
    case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL:
    case LBM_BC_JNLT_LC: case LBM_BC_JNGT_LC: case LBM_BC_JNLE_LC:
    case LBM_BC_JNGE_LC: {
      unsigned int cmp;
      lbm_int off;
      bool ok;
      if (op <= LBM_BC_JNEQ) {
        cmp = (unsigned int)(op - LBM_BC_JNLT);
        off = (int16_t)chk_rd_u16(s);
        chk_need(s, 2u);
        ok = bc_cmp_slow(ctx, s->sp, cmp);
        s->sp -= 2;
      } else {
        bool is_lc = op >= LBM_BC_JNLT_LC;
        bool is_ll = !is_lc && op >= LBM_BC_JNLT_LL;
        cmp = is_lc ? (unsigned int)(op - LBM_BC_JNLT_LC)
            : is_ll ? (unsigned int)(op - LBM_BC_JNLT_LL)
            :         (unsigned int)(op - LBM_BC_JNLT_LI);
        lbm_value a = *chk_rd_local(s);
        lbm_value b = is_lc ? chk_rd_const(s)
                    : is_ll ? *chk_rd_local(s)
                    :         lbm_enc_i((int8_t)*s->ip++);
        off = (int16_t)chk_rd_u16(s);
        chk_room(s, 2u);
        s->sp[0] = a; s->sp[1] = b;
        ok = bc_cmp_slow(ctx, s->sp + 2, cmp);
      }
      if (!ok && !chk_jump(s, off)) return;
    } continue;

    default:
      chk_malformed(s);
    }
  }
}

static BC_NOINLINE BC_OPT_SIZE void bc_run_checked(eval_context_t *ctx,
                                                   lbm_uint fp0, lbm_uint hdr0, lbm_uint pc0) {
  bc_chk_t s;
  /* Frames written here are not known to be good for the fast VM. */
  bc_ctx_set_epoch(ctx, 0);
  s.ctx     = ctx;
  s.sp      = ctx->K.data + ctx->K.sp;
  s.kend    = ctx->K.data + ctx->K.size;
  s.budget  = LBM_BC_BURST;
  s.c.self  = ENC_SYM_NIL;
  s.c_epoch = 0;

  chk_load_frame(&s, fp0, hdr0, pc0);
  bc_run_checked_loop(&s);
}

/****************************************************/
/* Entry points                                      */

/* Resume the frame (fp0, hdr0) at pc0 from the exit record that was
   at rec on the stack. */
static BC_OPT_SIZE void bc_dispatch_entry(eval_context_t *ctx, lbm_uint fp0, lbm_uint hdr0,
                                          lbm_uint pc0, lbm_uint rec) {
  bc_entry_sync();
  if (BC_UNLIKELY(fp0 > hdr0 || hdr0 > ctx->K.sp ||
                  ctx->K.sp - hdr0 < FRAME_HDR_SIZE)) {
    bc_malformed(ctx, ctx->K.sp, ENC_SYM_NIL);
  }
  bool trusted = bc_ctx_current(ctx) && rec >= ctx->bc_floor;
  const bc_vchunk_t *vc;
  if (trusted) {
    /* The fast VM wrote the record for the code that is cached. */
    vc = bc_ccache_lookup_hit(ctx->K.data[hdr0 + HDR_CHUNK]);
    if (BC_LIKELY(vc && vc->nlocals == hdr0 - fp0 && hdr0 + vc->frame_need < ctx->K.size)) {
      bc_run_fast(ctx, vc, fp0, pc0);
      return;
    }
  }
  /* Verify the frame where it is resumed, at pc 0 as anywhere else. */
  vc = bc_resolve_frame(ctx, ctx->K.data + ctx->K.sp, fp0, hdr0, pc0);
  if (BC_LIKELY(vc != NULL)) {
    if (!trusted || !bc_ctx_current(ctx)) bc_trust_from(ctx, hdr0);
    bc_run_fast(ctx, vc, fp0, pc0);
  } else {
    bc_run_checked(ctx, fp0, hdr0, pc0);
  }
}

BC_OPT_SIZE void lbm_bc_enter(eval_context_t *ctx, lbm_uint argc) {
  bc_entry_sync();
  lbm_uint *K = ctx->K.data;
  lbm_uint base = ctx->K.sp - argc - 1u;
  lbm_value fun = K[base];
  bc_chunk_t raw;
  const bc_vchunk_t *vc = bc_ccache_lookup_hit(fun);
  if (!vc) {
    vc = bc_resolve_chunk(fun, NULL, &raw);
    if (BC_UNLIKELY(raw.self == ENC_SYM_NIL)) {
      lbm_set_error_reason((char*)bc_error_str_malformed);
      lbm_eval_error(ENC_SYM_EERROR, fun);
    }
  }
  move_down(&K[base], &K[base + 1], argc);
  if (BC_LIKELY(vc != NULL)) {
    ctx->K.sp = push_frame_v(ctx, fun, vc, base, argc,
                             lbm_enc_u(0), lbm_enc_u(0), ENC_SYM_NIL);
  } else {
    ctx->K.sp = push_frame(ctx, fun, &raw, base, argc,
                           lbm_enc_u(0), lbm_enc_u(0), ENC_SYM_NIL);
  }
  if (BC_LIKELY(vc != NULL)) {
    /* Everything from base up is new. */
    if (!bc_ctx_current(ctx) || base < ctx->bc_floor) {
      ctx->bc_floor = base;
      ctx->bc_dirty = false;
      bc_ctx_set_epoch(ctx, bc_epoch);
    }
    bc_run_fast(ctx, vc, base, 0);
  } else {
    bc_run_checked(ctx, base, base + raw.nlocals, 0);
  }
}

static BC_OPT_SIZE void pop_exit_record(eval_context_t *ctx, lbm_uint *pc, lbm_uint *fp, lbm_uint *hdr) {
  lbm_uint *K = ctx->K.data;
  *hdr = lbm_dec_u(K[--ctx->K.sp]);
  *fp  = lbm_dec_u(K[--ctx->K.sp]);
  *pc  = lbm_dec_u(K[--ctx->K.sp]);
}

BC_OPT_SIZE void lbm_bc_cont_continue(eval_context_t *ctx) {
  lbm_uint pc, fp, hdr;
  pop_exit_record(ctx, &pc, &fp, &hdr);
  bc_dispatch_entry(ctx, fp, hdr, pc, ctx->K.sp);
}

BC_OPT_SIZE void lbm_bc_cont_resume(eval_context_t *ctx) {
  lbm_uint pc, fp, hdr;
  pop_exit_record(ctx, &pc, &fp, &hdr);
  if (ctx->K.sp >= ctx->K.size) lbm_eval_error(ENC_SYM_STACK_ERROR, ENC_SYM_NIL);
  ctx->K.data[ctx->K.sp++] = ctx->r;
  bc_dispatch_entry(ctx, fp, hdr, pc, ctx->K.sp - 1u);
}

#else
// Avoid an empty translation unit when LBM_USE_BYTECODE is not set.
typedef int lbm_eval_bc_unused_t;
#endif
