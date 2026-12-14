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

/** \file eval_cps_internal.h
 *
 * Evaluator internals shared between eval_cps.c and eval_bc.c.
 * NOT part of the public LispBM API.
 *
 * Every function declared here may only be called from code running
 * inside the evaluator, i.e. on a call chain that starts in
 * lbm_run_eval(). The error functions longjmp back into lbm_run_eval,
 * so calling them from anywhere else (extensions running on other
 * threads, the C interop API, ...) is undefined behaviour.
 */

#ifndef EVAL_CPS_INTERNAL_H_
#define EVAL_CPS_INTERNAL_H_

#include <stdnoreturn.h>
#include "lbm_types.h"
#include "lbm_defines.h"
#include "eval_cps.h"

/* Encoding of internal continuations (as in eval_cps.c). */
#define LBM_CONTINUATION(x) (((x) << LBM_ADDRESS_SHIFT) | LBM_CONTINUATION_INTERNAL)

/* Marks the record of a trap on the stack, see lbm_eval_push_trap. */
#define LBM_EXCEPTION_HANDLER      LBM_CONTINUATION(45)

#ifdef LBM_USE_BYTECODE
/* Continuations owned by the bytecode VM. Indices continue after
 * the last continuation defined in eval_cps.c. */
#define LBM_BC_CONT_IX_FIRST       53
#define LBM_BC_APPLICATION_ARGS    LBM_CONTINUATION(53)
#define LBM_BC_CONTINUE            LBM_CONTINUATION(54)
#define LBM_BC_RESUME              LBM_CONTINUATION(55)
#define LBM_BC_NUM_CONTINUATIONS   3
#endif

/** Push the record of trap: [(exit-ok nil) flags LBM_EXCEPTION_HANDLER],
 *  and make errors unwind to it, where they continue with the
 *  continuation below the record and (exit-error err) in ctx->r. */
void lbm_eval_push_trap(eval_context_t *ctx);

/** End a trap normally: rec points at the first two values of its
 *  record. Returns (exit-ok v) and restores the context flags, or nil
 *  if rec is not a trap record. */
lbm_value lbm_eval_end_trap(eval_context_t *ctx, lbm_value *rec, lbm_value v);

/** Enter or leave an atomic block, as atomic does. Entering one while
 *  in one is an error. */
void lbm_eval_set_atomic(bool on);

/** Run the garbage collector. All live values must be reachable from
 *  roots, in particular everything the caller needs must be below
 *  ctx->K.sp. */
int lbm_eval_gc(void);

/** Raise an error in the running context (does not return). */
noreturn void lbm_eval_error(lbm_value err_val, lbm_value at);

/** True if the extension that just ran called lbm_block_ctx_from_extension*
 *  and is still holding blocking_extension_mutex. */
bool lbm_eval_blocking_pending(void);

/** To be called directly after an extension call. If the extension
 *  requested that the context blocks, the running context is blocked
 *  (as in application() in eval_cps.c) and true is returned. The
 *  caller must then return to the evaluator without touching
 *  ctx->r. When the context is unblocked, ctx->r holds the result and
 *  the continuation on top of the stack is applied. */
bool lbm_eval_handle_blocking_extension(void);

/** Number of apply-funs (SYMBOL_KIND_APPFUN symbols). */
lbm_uint lbm_eval_num_apply_funs(void);

/** Call apply-fun ix. The stack must hold [fun a1 .. an] on top and
 *  args must point to a1. The apply-fun drops argc+1 elements and
 *  either sets ctx->r/app_cont, sets up further evaluation, or blocks
 *  the context. */
void lbm_eval_apply_fun(lbm_uint ix, lbm_value *args, lbm_uint argc, eval_context_t *ctx);

/** Apply an arbitrary function value to arguments on the stack.
 *  The stack must hold [fun a1 .. an] on top. Behaves like (apply fun
 *  (list a1 .. an)): the result is delivered to the continuation
 *  below the arguments. */
void lbm_eval_apply_stacked(eval_context_t *ctx, lbm_uint argc);

/** True if the running context still has quota remaining and no state
 *  change (pause/reset/kill) is pending, so the bytecode VM may refill
 *  its burst counter without yielding back to lbm_run_eval(). */
bool lbm_eval_quota_remaining(void);

#endif
