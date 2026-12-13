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

/** \file eval_bc.h
 *
 * Bytecode VM entry points, called from eval_cps.c, and the write
 * barrier that keeps the VM's cache of verified RAM bytecode valid.
 * See eval_cps_internal.h for the rules on calling into the evaluator.
 *
 * C stack: the deepest path through the VM uses about 430 B of the
 * evaluator thread's stack on Cortex-M4 (arm-none-eabi-gcc -O2), about
 * 180 B more than the previous VM. An integration with a small
 * evaluator thread stack may have to raise it.
 */

#ifndef EVAL_BC_H_
#define EVAL_BC_H_

#ifdef LBM_USE_BYTECODE

#include "lbm_types.h"
#include "eval_cps.h"

/** True if v is a (bytecode ...) object. Only the head symbol is
 *  checked, the VM validates the rest at run time. */
bool lbm_bc_is_bytecode(lbm_value v);

/** Enter a bytecode function. The stack holds [fun a1 .. an] on top,
 *  where fun is a bytecode object. On return the result is delivered
 *  to the continuation below fun (ctx->r, app_cont). */
void lbm_bc_enter(eval_context_t *ctx, lbm_uint argc);

/** Continuation LBM_BC_CONTINUE: resume a suspended VM. */
void lbm_bc_cont_continue(eval_context_t *ctx);

/** Continuation LBM_BC_RESUME: push ctx->r and resume a suspended VM. */
void lbm_bc_cont_resume(eval_context_t *ctx);

/** The heap has been swept: forget the cached chunks whose bytecode
 *  object was freed. Called by the GC of the evaluator. */
void lbm_bc_gc_done(void);

/** The stack of ctx was replaced or cut by a continuation: none of the
 *  VM frames on it are trusted any more. */
static inline void lbm_bc_stack_replaced(eval_context_t *ctx) {
  ctx->bc_epoch[0] = 0;
  ctx->bc_epoch[1] = 0;
}

/* Write barrier.
 *
 * The VM keeps verified RAM bytecode in a cache and runs it without
 * checks. Code that changes heap cells or array data, while the
 * evaluator runs, reports it here. Writes through lbm_dec_array_rw()
 * are reported by it. Extensions not registered with
 * lbm_add_pure_extension() are assumed to change anything. */

/** The data of an array is about to change or be freed. */
void lbm_bc_data_written(const void *data);

/** The car or cdr of the cons cell is about to change. */
void lbm_bc_cell_written(lbm_value cell);

/** Anything in RAM may have changed. */
void lbm_bc_mutation_unknown(void);

/** A context was unblocked from outside the evaluator. The code that
 *  did so may have written arrays before: the VM forgets its RAM
 *  chunks before it runs again. May be called from any thread. */
void lbm_bc_unblocked(void);

/** Forget all cached bytecode, flash included: the heap, the constant
 *  heap or the image is being set up again. */
void lbm_bc_flush_all(void);

#else

#define lbm_bc_stack_replaced(ctx) ((void)(ctx))
#define lbm_bc_data_written(data)  ((void)(data))
#define lbm_bc_cell_written(cell)  ((void)(cell))
#define lbm_bc_mutation_unknown()  ((void)0)
#define lbm_bc_unblocked()         ((void)0)
#define lbm_bc_flush_all()         ((void)0)

#endif
#endif
