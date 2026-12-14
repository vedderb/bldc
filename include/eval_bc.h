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
 * Bytecode VM entry points, called from eval_cps.c only, and the
 * constructors of bytecode objects.
 * See eval_cps_internal.h for the rules on calling into the evaluator.
 *
 * C stack: the deepest path through the VM uses about 350 B of the
 * evaluator thread's stack on Cortex-M4 (arm-none-eabi-gcc -O2).
 * An integration with a small evaluator thread stack may have to raise it.
 */

#ifndef EVAL_BC_H_
#define EVAL_BC_H_

#ifdef LBM_USE_BYTECODE

#include "lbm_types.h"
#include "eval_cps.h"

/** Create a bytecode object (LBM_TYPE_BYTECODE) from a chunk and its
 *  constants. The object is immutable: the constants are copied, and the
 *  code is copied unless it is constant and can be borrowed.
 *
 *  \param chunk      Chunk header followed by the instructions.
 *  \param avail      Number of bytes available at chunk.
 *  \param has_offset The chunk is a slice of a larger array: the header's
 *                    CODE_LEN gives the number of instruction bytes.
 *                    Otherwise all of avail is the chunk.
 *  \param is_const   chunk is in constant memory and outlives the object.
 *  \param consts     The constants (may be NULL when nconsts is 0).
 *  \param nconsts    Number of constants.
 *  \return The bytecode object, ENC_SYM_EERROR if the chunk is malformed,
 *          or ENC_SYM_MERROR if heap or lbm_memory is exhausted.
 */
lbm_value lbm_bc_create(const uint8_t *chunk, lbm_uint avail, bool has_offset,
                        bool is_const, const lbm_value *consts, lbm_uint nconsts);

/** Allocate a bytecode object whose nconsts constants are nil and are
 *  filled in by the caller before lbm_bc_finalize. Until then the object
 *  must not be run. Arguments and results as lbm_bc_create.
 */
lbm_value lbm_bc_alloc(const uint8_t *chunk, lbm_uint avail, bool has_offset,
                       bool is_const, lbm_uint nconsts);

/** Verify an object from lbm_bc_alloc once its constants are in place.
 *  \return bc, ENC_SYM_EERROR if it is malformed or ENC_SYM_MERROR if
 *          the verifier is out of memory. On error the object is freed
 *          and its cell no longer refers to it.
 */
lbm_value lbm_bc_finalize(lbm_value bc);

/** Enter a bytecode function. The stack holds [fun a1 .. an] on top,
 *  where fun is a bytecode object. On return the result is delivered
 *  to the continuation below fun (ctx->r, app_cont). With defer the
 *  frame is only set up and the evaluator runs it via LBM_BC_CONTINUE,
 *  so a caller inside the VM (apply) does not nest it on the C stack. */
void lbm_bc_enter(eval_context_t *ctx, lbm_uint argc, bool defer);

/** Continuation LBM_BC_CONTINUE: resume a suspended VM. */
void lbm_bc_cont_continue(eval_context_t *ctx);

/** Continuation LBM_BC_RESUME: push ctx->r and resume a suspended VM. */
void lbm_bc_cont_resume(eval_context_t *ctx);

/** The heap has been swept: forget the global binding cache, whose
 *  cells and bytecode objects may have been freed. Called by the GC of
 *  the evaluator. */
void lbm_bc_gc_done(void);

/** Global binding cells have been removed or replaced: forget the global
 *  binding cache. Called by the environment functions. */
void lbm_bc_env_changed(void);

#endif
#endif
