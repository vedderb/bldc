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

#ifndef LBMC_INTERNAL_H_
#define LBMC_INTERNAL_H_

#include "lbmc.h"

typedef enum {
  LBMC_BUILTIN_SPECIAL_FORM,
  LBMC_BUILTIN_FUNDAMENTAL,
  LBMC_BUILTIN_APPFUN,
  LBMC_BUILTIN_SYMBOL        /* other built-in symbol, self-evaluating */
} lbmc_builtin_kind_t;

typedef struct {
  const char *name;
  lbmc_builtin_kind_t kind;
} lbmc_builtin_t;

extern const lbmc_builtin_t lbmc_builtins[];
extern const unsigned int lbmc_num_builtins;

/* ------------------------------------------------------------------ */
/* Intermediate code                                                  */

/* The compiler emits a list of instructions with symbolic labels. The
   peephole pass rewrites the list, and the assembler then lays out
   bytes and resolves labels to jump offsets. Because labels are entries
   in the list, a pattern can never match across a jump target.

   Operand conventions (a, b, c, d):
     one-operand instructions        a
     CALL_FUND/EXT/APPFUN/GLOBAL,
     TAIL_CALL_GLOBAL                 a = constant index, b = argc
     JMP, JMP_NIL, JMP_*_KEEP         a = label
     JMP_LOCAL_NIL, JMP_LOCAL_NNIL    a = slot, b = label
     MOV_LOCAL, MOV_LC, MOV_LI        a = dst, b = src / const / immediate
     PUSH_ADDI, PUSH_SUBI, PUSH_MULI  a = src, b = immediate
     ADDI_LOCAL, SUBI_LOCAL           a = dst, b = src, c = immediate
     ADD_LLL, SUB_LLL                 a = dst, b = lhs, c = rhs
     MADD_LLL                         a = dst, b = lhs, c = rhs, d = acc
     JN*_LI / JN*_LL / JN*_LC         a = slot, b = immediate / slot / const, c = label
     UNCONS_JMP                       a = src, b = car_d, c = cdr_d, d = label
     ADDI_JLT_* / ADDI_JLE_LL         a = slot, b = step, c = lim/const, d = label
     LBMC_IR_LABEL                    a = label                          */

#define LBMC_IR_LABEL 0xFF

typedef struct {
  uint8_t op;
  int32_t a, b, c, d, e;
} lbmc_ir_t;

/* ------------------------------------------------------------------ */
/* Peephole rules: "if you see pattern P, replace it with R"          */

typedef enum {
  LBMC_OPD_NONE = 0,  /* operand not used / not checked                 */
  LBMC_OPD_VAR,       /* pattern: bind or compare variable; replacement:
                         value of the variable                          */
  LBMC_OPD_LIT        /* pattern: must equal value; replacement: value  */
} lbmc_opd_kind_t;

typedef struct {
  uint8_t kind;
  int16_t val;        /* variable number or literal                     */
} lbmc_opd_t;

typedef struct {
  uint8_t    op;
  lbmc_opd_t a, b, c, d, e;
} lbmc_pinstr_t;

#define LBMC_MAX_PATTERN 6
#define LBMC_MAX_VARS    6

typedef struct {
  const char   *name;
  unsigned int  npat;
  lbmc_pinstr_t pat[LBMC_MAX_PATTERN];
  unsigned int  nrep;                    /* must be < npat (termination) */
  lbmc_pinstr_t rep[LBMC_MAX_PATTERN];
  /* Optional extra condition on (and transformation of) the bound
     variables. Return false to reject the match. */
  bool (*guard)(int32_t vars[LBMC_MAX_VARS]);
} lbmc_rule_t;

extern const lbmc_rule_t lbmc_rules[];
extern const unsigned int lbmc_num_rules;

/* Apply the rules until none matches. Rewrites ir in place and returns
   the new length. */
unsigned int lbmc_peephole(lbmc_ir_t *ir, unsigned int n);

#endif
