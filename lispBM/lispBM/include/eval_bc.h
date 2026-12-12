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
 * Bytecode VM entry points, called from eval_cps.c only.
 * See eval_cps_internal.h for the rules on calling into the evaluator.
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

#endif
#endif
