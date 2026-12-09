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
  Peephole rewrite rules: "if you see pattern P, replace it with R".

  To add a rule, add an entry to lbmc_rules[] below:

      { "name",
        PATTERN(instr, instr, ...),
        REPLACE(instr, ...),        or  REPLACE_WITH_NOTHING
        guard-or-NULL },

  Instructions are written with I0/I1/I2/I3 (number of operands), using
  the operand conventions in lbmc_internal.h. Operands:

      V(n)   variable n. In the pattern, the first occurrence binds it and
             later occurrences must be equal. In the replacement, its value.
      L(x)   literal x (must be equal / is emitted).
      NA     unused.

  Rules:
   - The replacement must be shorter than the pattern (guarantees
     termination), and must have the same net effect on the operand
     stack and the same observable behaviour, including errors.
   - Patterns never match across a jump target (labels are entries in
     the instruction list), so straight-line reasoning is sound.
   - Rules are tried in table order at each position, so put longer or
     more profitable patterns first.
   - A guard can reject a match or transform the bound variables (e.g.
     check a range) before the replacement is built.
*/

#include "lbmc_internal.h"
#include "lbm_bc_format.h"

#define NA    {LBMC_OPD_NONE, 0}
#define V(n)  {LBMC_OPD_VAR, (n)}
#define L(x)  {LBMC_OPD_LIT, (x)}

#define I0(op)          {LBM_BC_##op, NA, NA, NA}
#define I1(op, a)       {LBM_BC_##op, a,  NA, NA}
#define I2(op, a, b)    {LBM_BC_##op, a,  b,  NA}
#define I3(op, a, b, c) {LBM_BC_##op, a,  b,  c}

#define COUNT(...)  (sizeof((lbmc_pinstr_t[]){__VA_ARGS__}) / sizeof(lbmc_pinstr_t))
#define PATTERN(...) COUNT(__VA_ARGS__), {__VA_ARGS__}
#define REPLACE(...) COUNT(__VA_ARGS__), {__VA_ARGS__}
#define REPLACE_WITH_NOTHING 0, {I0(INVALID)}

/* Compare-and-branch: (op a b) followed by JMP_NIL becomes one
   "jump if not (a op b)" instruction. */
#define CMP_JUMP_LI(cmp, fused)                                           \
  { "cmp-jump-li-" #cmp,                                                  \
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(cmp), I1(JMP_NIL, V(2))), \
    REPLACE(I3(fused, V(0), V(1), V(2))),                                 \
    NULL }
#define CMP_JUMP_LL(cmp, fused)                                           \
  { "cmp-jump-ll-" #cmp,                                                  \
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I0(cmp), I1(JMP_NIL, V(2))), \
    REPLACE(I3(fused, V(0), V(1), V(2))),                                 \
    NULL }

const lbmc_rule_t lbmc_rules[] = {

  /* x = x + k, keeping the value: (setq x (+ y k)) as a loop result */
  { "addi-local-dup",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(ADD), I0(DUP), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADDI_LOCAL, V(2), V(0), V(1)), I1(GET_LOCAL, V(2))),
    NULL },
  { "subi-local-dup",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(SUB), I0(DUP), I1(SET_LOCAL, V(2))),
    REPLACE(I3(SUBI_LOCAL, V(2), V(0), V(1)), I1(GET_LOCAL, V(2))),
    NULL },

  /* dst = src + k / dst = src - k */
  { "addi-local",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(ADD), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADDI_LOCAL, V(2), V(0), V(1))),
    NULL },
  { "subi-local",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(SUB), I1(SET_LOCAL, V(2))),
    REPLACE(I3(SUBI_LOCAL, V(2), V(0), V(1))),
    NULL },

  /* compare local with immediate / local, then branch */
  CMP_JUMP_LI(LT, JNLT_LI),
  CMP_JUMP_LI(GT, JNGT_LI),
  CMP_JUMP_LI(LE, JNLE_LI),
  CMP_JUMP_LI(GE, JNGE_LI),
  CMP_JUMP_LI(NUM_EQ, JNEQ_LI),
  CMP_JUMP_LL(LT, JNLT_LL),
  CMP_JUMP_LL(GT, JNGT_LL),
  CMP_JUMP_LL(LE, JNLE_LL),
  CMP_JUMP_LL(GE, JNGE_LL),
  CMP_JUMP_LL(NUM_EQ, JNEQ_LL),

  /* (setq x e) whose value is discarded */
  { "dup-set-pop",
    PATTERN(I0(DUP), I1(SET_LOCAL, V(0)), I0(POP)),
    REPLACE(I1(SET_LOCAL, V(0))),
    NULL },

  /* local to local move */
  { "mov-local",
    PATTERN(I1(GET_LOCAL, V(0)), I1(SET_LOCAL, V(1))),
    REPLACE(I2(MOV_LOCAL, V(1), V(0))),
    NULL },

  /* values pushed only to be dropped */
  { "push-nil-pop", PATTERN(I0(PUSH_NIL), I0(POP)),         REPLACE_WITH_NOTHING, NULL },
  { "push-t-pop",   PATTERN(I0(PUSH_T), I0(POP)),           REPLACE_WITH_NOTHING, NULL },
  { "push-i8-pop",  PATTERN(I1(PUSH_I8, V(0)), I0(POP)),    REPLACE_WITH_NOTHING, NULL },
  { "const-pop",    PATTERN(I1(PUSH_CONST, V(0)), I0(POP)), REPLACE_WITH_NOTHING, NULL },
  { "local-pop",    PATTERN(I1(GET_LOCAL, V(0)), I0(POP)),  REPLACE_WITH_NOTHING, NULL },
  { "dup-pop",      PATTERN(I0(DUP), I0(POP)),              REPLACE_WITH_NOTHING, NULL },
};

const unsigned int lbmc_num_rules = sizeof(lbmc_rules) / sizeof(lbmc_rules[0]);
