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

#define I0(op)                {LBM_BC_##op, NA, NA, NA, NA, NA}
#define I1(op, a)             {LBM_BC_##op, a,  NA, NA, NA, NA}
#define I2(op, a, b)          {LBM_BC_##op, a,  b,  NA, NA, NA}
#define I3(op, a, b, c)       {LBM_BC_##op, a,  b,  c,  NA, NA}
#define I4(op, a, b, c, d)    {LBM_BC_##op, a,  b,  c,  d,  NA}
#define I5(op, a, b, c, d, e) {LBM_BC_##op, a,  b,  c,  d,  e}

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
#define CMP_JUMP_IL(cmp, fused)                                           \
  { "cmp-jump-il-" #cmp,                                                  \
    PATTERN(I1(PUSH_I8, V(1)), I1(GET_LOCAL, V(0)), I0(cmp), I1(JMP_NIL, V(2))), \
    REPLACE(I3(fused, V(0), V(1), V(2))),                                 \
    NULL }
#define CMP_JUMP_LC(cmp, fused)                                           \
  { "cmp-jump-lc-" #cmp,                                                  \
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_CONST, V(1)), I0(cmp), I1(JMP_NIL, V(2))), \
    REPLACE(I3(fused, V(0), V(1), V(2))),                                 \
    NULL }
#define CMP_JUMP_CL(cmp, fused)                                           \
  { "cmp-jump-cl-" #cmp,                                                  \
    PATTERN(I1(PUSH_CONST, V(1)), I1(GET_LOCAL, V(0)), I0(cmp), I1(JMP_NIL, V(2))), \
    REPLACE(I3(fused, V(0), V(1), V(2))),                                 \
    NULL }

static bool guard_shift_imm(int32_t vars[LBMC_MAX_VARS]) {
  return vars[1] >= 0 && vars[1] < 28;
}

const lbmc_rule_t lbmc_rules[] = {

  /* 6-instruction fused multiply-accumulate into local (6 -> 1, saves float alloc) */
  { "madd-lll-ca",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I1(GET_LOCAL, V(2)),
            I0(MUL), I0(ADD), I1(SET_LOCAL, V(3))),
    REPLACE(I4(MADD_LLL, V(3), V(1), V(2), V(0))),
    NULL },
  { "madd-lll-ac",
    PATTERN(I1(GET_LOCAL, V(1)), I1(GET_LOCAL, V(2)), I0(MUL),
            I1(GET_LOCAL, V(0)), I0(ADD), I1(SET_LOCAL, V(3))),
    REPLACE(I4(MADD_LLL, V(3), V(1), V(2), V(0))),
    NULL },

  /* 5-instruction rules */
  /* push a * b + c (5 -> 1; must follow 6-instr madd-lll) */
  { "push-madd-lll-ca",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I1(GET_LOCAL, V(2)),
            I0(MUL), I0(ADD)),
    REPLACE(I3(PUSH_MADD_LLL, V(1), V(2), V(0))),
    NULL },
  { "push-madd-lll-ac",
    PATTERN(I1(GET_LOCAL, V(1)), I1(GET_LOCAL, V(2)), I0(MUL),
            I1(GET_LOCAL, V(0)), I0(ADD)),
    REPLACE(I3(PUSH_MADD_LLL, V(1), V(2), V(0))),
    NULL },
  /* x = x + k, keeping the value: (setq x (+ y k)) as a loop result */
  { "addi-local-dup",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(ADD), I0(DUP), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADDI_LOCAL, V(2), V(0), V(1)), I1(GET_LOCAL, V(2))),
    NULL },
  { "addi-local-dup-comm",
    PATTERN(I1(PUSH_I8, V(1)), I1(GET_LOCAL, V(0)), I0(ADD), I0(DUP), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADDI_LOCAL, V(2), V(0), V(1)), I1(GET_LOCAL, V(2))),
    NULL },
  { "subi-local-dup",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(SUB), I0(DUP), I1(SET_LOCAL, V(2))),
    REPLACE(I3(SUBI_LOCAL, V(2), V(0), V(1)), I1(GET_LOCAL, V(2))),
    NULL },
  { "add-lll-dup",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I0(ADD), I0(DUP), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADD_LLL, V(2), V(0), V(1)), I1(GET_LOCAL, V(2))),
    NULL },
  { "sub-lll-dup",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I0(SUB), I0(DUP), I1(SET_LOCAL, V(2))),
    REPLACE(I3(SUB_LLL, V(2), V(0), V(1)), I1(GET_LOCAL, V(2))),
    NULL },
  /* (+ (* local k1) k2) -> push k2; MADD_LC local, k1 (5 -> 2, saves float alloc) */
  { "madd-lc-comm",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_CONST, V(1)), I0(MUL), I1(PUSH_CONST, V(2)), I0(ADD)),
    REPLACE(I1(PUSH_CONST, V(2)), I2(MADD_LC, V(0), V(1))),
    NULL },

  /* 4-instruction rules */
  /* dst = src + k / dst = src - k */
  { "addi-local",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(ADD), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADDI_LOCAL, V(2), V(0), V(1))),
    NULL },
  { "addi-local-comm",
    PATTERN(I1(PUSH_I8, V(1)), I1(GET_LOCAL, V(0)), I0(ADD), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADDI_LOCAL, V(2), V(0), V(1))),
    NULL },
  { "subi-local",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(SUB), I1(SET_LOCAL, V(2))),
    REPLACE(I3(SUBI_LOCAL, V(2), V(0), V(1))),
    NULL },
  /* dst = a + b / dst = a - b */
  { "add-lll",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I0(ADD), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADD_LLL, V(2), V(0), V(1))),
    NULL },
  { "sub-lll",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I0(SUB), I1(SET_LOCAL, V(2))),
    REPLACE(I3(SUB_LLL, V(2), V(0), V(1))),
    NULL },
  /* dst = src + const / dst = const - src */
  { "add-llc",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_CONST, V(1)), I0(ADD), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADD_LLC, V(2), V(0), V(1))),
    NULL },
  { "add-llc-comm",
    PATTERN(I1(PUSH_CONST, V(1)), I1(GET_LOCAL, V(0)), I0(ADD), I1(SET_LOCAL, V(2))),
    REPLACE(I3(ADD_LLC, V(2), V(0), V(1))),
    NULL },
  { "sub-lcl",
    PATTERN(I1(PUSH_CONST, V(1)), I1(GET_LOCAL, V(0)), I0(SUB), I1(SET_LOCAL, V(2))),
    REPLACE(I3(SUB_LCL, V(2), V(1), V(0))),
    NULL },
  /* stack + local * const (4 -> 1, saves float alloc; must precede push-mul-lc) */
  { "madd-lc",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_CONST, V(1)), I0(MUL), I0(ADD)),
    REPLACE(I2(MADD_LC, V(0), V(1))),
    NULL },
  { "madd-lc-sym",
    PATTERN(I1(PUSH_CONST, V(1)), I1(GET_LOCAL, V(0)), I0(MUL), I0(ADD)),
    REPLACE(I2(MADD_LC, V(0), V(1))),
    NULL },

  /* compare local with immediate / local / const, then branch */
  CMP_JUMP_LI(LT, JNLT_LI),
  CMP_JUMP_LI(GT, JNGT_LI),
  CMP_JUMP_LI(LE, JNLE_LI),
  CMP_JUMP_LI(GE, JNGE_LI),
  CMP_JUMP_LI(NUM_EQ, JNEQ_LI),
  CMP_JUMP_IL(LT, JNGT_LI),
  CMP_JUMP_IL(GT, JNLT_LI),
  CMP_JUMP_IL(LE, JNGE_LI),
  CMP_JUMP_IL(GE, JNLE_LI),
  CMP_JUMP_IL(NUM_EQ, JNEQ_LI),
  CMP_JUMP_LL(LT, JNLT_LL),
  CMP_JUMP_LL(GT, JNGT_LL),
  CMP_JUMP_LL(LE, JNLE_LL),
  CMP_JUMP_LL(GE, JNGE_LL),
  CMP_JUMP_LL(NUM_EQ, JNEQ_LL),
  CMP_JUMP_LC(LT, JNLT_LC),
  CMP_JUMP_LC(GT, JNGT_LC),
  CMP_JUMP_LC(LE, JNLE_LC),
  CMP_JUMP_LC(GE, JNGE_LC),
  CMP_JUMP_CL(LT, JNGT_LC),
  CMP_JUMP_CL(GT, JNLT_LC),
  CMP_JUMP_CL(LE, JNGE_LC),
  CMP_JUMP_CL(GE, JNLE_LC),

  /* (if (eq x nil) ...) -> jump if x != nil */
  { "jmp-local-nnil-eq1",
    PATTERN(I1(GET_LOCAL, V(0)), I0(PUSH_NIL), I0(EQ), I1(JMP_NIL, V(1))),
    REPLACE(I2(JMP_LOCAL_NNIL, V(0), V(1))),
    NULL },
  { "jmp-local-nnil-eq2",
    PATTERN(I0(PUSH_NIL), I1(GET_LOCAL, V(0)), I0(EQ), I1(JMP_NIL, V(1))),
    REPLACE(I2(JMP_LOCAL_NNIL, V(0), V(1))),
    NULL },

  /* 3-instruction rules */
  /* dst = a*k1 + b*k2 (after push-mul-lc + madd-lc; saves 1 float alloc) */
  { "lincomb-lclc",
    PATTERN(I2(PUSH_MUL_LC, V(0), V(1)), I2(MADD_LC, V(2), V(3)), I1(SET_LOCAL, V(4))),
    REPLACE(I5(LINCOMB_LCLC, V(4), V(0), V(1), V(2), V(3))),
    NULL },

  /* (setq g ...) immediately followed by reading g */
  { "setq-global-pop-get",
    PATTERN(I1(SETQ_GLOBAL, V(0)), I0(POP), I1(GET_GLOBAL, V(0))),
    REPLACE(I1(SETQ_GLOBAL, V(0))),
    NULL },

  /* (if (not x) ...) -> jump if x != nil */
  { "jmp-local-nnil-not",
    PATTERN(I1(GET_LOCAL, V(0)), I0(NOT), I1(JMP_NIL, V(1))),
    REPLACE(I2(JMP_LOCAL_NNIL, V(0), V(1))),
    NULL },

  /* (setq x e) whose value is discarded */
  { "dup-set-pop",
    PATTERN(I0(DUP), I1(SET_LOCAL, V(0)), I0(POP)),
    REPLACE(I1(SET_LOCAL, V(0))),
    NULL },

  /* push local op i8 (3 -> 1) */
  { "push-addi",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(ADD)),
    REPLACE(I2(PUSH_ADDI, V(0), V(1))),
    NULL },
  { "push-addi-comm",
    PATTERN(I1(PUSH_I8, V(1)), I1(GET_LOCAL, V(0)), I0(ADD)),
    REPLACE(I2(PUSH_ADDI, V(0), V(1))),
    NULL },
  { "push-subi",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(SUB)),
    REPLACE(I2(PUSH_SUBI, V(0), V(1))),
    NULL },
  { "push-muli",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(MUL)),
    REPLACE(I2(PUSH_MULI, V(0), V(1))),
    NULL },
  { "push-muli-comm",
    PATTERN(I1(PUSH_I8, V(1)), I1(GET_LOCAL, V(0)), I0(MUL)),
    REPLACE(I2(PUSH_MULI, V(0), V(1))),
    NULL },
  /* push local op const / shift immediate (3 -> 1) */
  { "push-mul-lc",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_CONST, V(1)), I0(MUL)),
    REPLACE(I2(PUSH_MUL_LC, V(0), V(1))),
    NULL },
  { "push-mul-lc-comm",
    PATTERN(I1(PUSH_CONST, V(1)), I1(GET_LOCAL, V(0)), I0(MUL)),
    REPLACE(I2(PUSH_MUL_LC, V(0), V(1))),
    NULL },
  { "push-sub-lc",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_CONST, V(1)), I0(SUB)),
    REPLACE(I2(PUSH_SUB_LC, V(0), V(1))),
    NULL },
  { "push-shli",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(SHL)),
    REPLACE(I2(PUSH_SHLI, V(0), V(1))),
    guard_shift_imm },
  { "push-shri",
    PATTERN(I1(GET_LOCAL, V(0)), I1(PUSH_I8, V(1)), I0(SHR)),
    REPLACE(I2(PUSH_SHRI, V(0), V(1))),
    guard_shift_imm },

  /* push local op local (3 -> 1; placed after 4+ instr add-lll/sub-lll) */
  { "push-add-ll",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I0(ADD)),
    REPLACE(I2(PUSH_ADD_LL, V(0), V(1))),
    NULL },
  { "push-sub-ll",
    PATTERN(I1(GET_LOCAL, V(0)), I1(GET_LOCAL, V(1)), I0(SUB)),
    REPLACE(I2(PUSH_SUB_LL, V(0), V(1))),
    NULL },

  /* 2-instruction rules */
  { "setq-global-pop-get2",
    PATTERN(I1(SETQ_GLOBAL_POP, V(0)), I1(GET_GLOBAL, V(0))),
    REPLACE(I1(SETQ_GLOBAL, V(0))),
    NULL },
  { "jnlt-stack", PATTERN(I0(LT),     I1(JMP_NIL, V(0))), REPLACE(I1(JNLT, V(0))), NULL },
  { "jngt-stack", PATTERN(I0(GT),     I1(JMP_NIL, V(0))), REPLACE(I1(JNGT, V(0))), NULL },
  { "jnle-stack", PATTERN(I0(LE),     I1(JMP_NIL, V(0))), REPLACE(I1(JNLE, V(0))), NULL },
  { "jnge-stack", PATTERN(I0(GE),     I1(JMP_NIL, V(0))), REPLACE(I1(JNGE, V(0))), NULL },
  { "jneq-stack", PATTERN(I0(NUM_EQ), I1(JMP_NIL, V(0))), REPLACE(I1(JNEQ, V(0))), NULL },
  { "band-c",
    PATTERN(I1(PUSH_CONST, V(0)), I0(BAND)),
    REPLACE(I1(BAND_C, V(0))),
    NULL },
  { "setq-global-pop",
    PATTERN(I1(SETQ_GLOBAL, V(0)), I0(POP)),
    REPLACE(I1(SETQ_GLOBAL_POP, V(0))),
    NULL },
  { "jmp-local-nil",
    PATTERN(I1(GET_LOCAL, V(0)), I1(JMP_NIL, V(1))),
    REPLACE(I2(JMP_LOCAL_NIL, V(0), V(1))),
    NULL },
  { "madd",
    PATTERN(I0(MUL), I0(ADD)),
    REPLACE(I0(MADD)),
    NULL },
  { "msub",
    PATTERN(I0(MUL), I0(SUB)),
    REPLACE(I0(MSUB)),
    NULL },
  { "add-i8",
    PATTERN(I1(PUSH_I8, V(0)), I0(ADD)),
    REPLACE(I1(ADD_I8, V(0))),
    NULL },
  { "sub-i8",
    PATTERN(I1(PUSH_I8, V(0)), I0(SUB)),
    REPLACE(I1(SUB_I8, V(0))),
    NULL },
  { "mul-i8",
    PATTERN(I1(PUSH_I8, V(0)), I0(MUL)),
    REPLACE(I1(MUL_I8, V(0))),
    NULL },

  /* redundant self-copy */
  { "mov-local-self",
    PATTERN(I1(GET_LOCAL, V(0)), I1(SET_LOCAL, V(0))),
    REPLACE_WITH_NOTHING,
    NULL },

  /* local / const / i8 to local move */
  { "mov-local",
    PATTERN(I1(GET_LOCAL, V(0)), I1(SET_LOCAL, V(1))),
    REPLACE(I2(MOV_LOCAL, V(1), V(0))),
    NULL },
  { "mov-lc",
    PATTERN(I1(PUSH_CONST, V(0)), I1(SET_LOCAL, V(1))),
    REPLACE(I2(MOV_LC, V(1), V(0))),
    NULL },
  { "mov-li",
    PATTERN(I1(PUSH_I8, V(0)), I1(SET_LOCAL, V(1))),
    REPLACE(I2(MOV_LI, V(1), V(0))),
    NULL },

  /* store local while keeping value on stack (SET_LOCAL+GET_LOCAL is folded
     in lbmc_peephole's post-pass so multi-instruction GET_LOCAL rules win first) */
  { "dup-set-local",
    PATTERN(I0(DUP), I1(SET_LOCAL, V(0))),
    REPLACE(I1(TEE_LOCAL, V(0))),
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
