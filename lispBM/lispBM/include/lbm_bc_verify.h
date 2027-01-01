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

/** \file lbm_bc_verify.h
 *
 * The part of the bytecode verifier that needs no runtime: instruction
 * bounds, operand bounds and operand stack depths. It is a header so that
 * the VM and compilers such as lbmc can include it without changes to
 * their builds, and so that a compiler only emits code the VM accepts.
 */

#ifndef LBM_BC_VERIFY_H_
#define LBM_BC_VERIFY_H_

#include <stdint.h>
#include <stdbool.h>
#include <string.h>
#include "lbm_bc_format.h"

#ifndef LBM_BC_VERIFY_ATTR
#define LBM_BC_VERIFY_ATTR
#endif

/* The VM's exit record, which calls that may hand control to the
   evaluator push on top of the operand stack. */
#define LBM_BC_EXIT_RECORD 4

/* Each instruction that adds a branch target is at least 3 bytes, and
   a target is added once, so this bounds the work list. */
#define LBM_BC_VERIFY_WL_CAP(clen) ((clen) / 3u + 1u)
/* Depth of a pc that is not an instruction start, or not yet reached. */
#define LBM_BC_V_NONE   0xFFu
#define LBM_BC_V_UNSEEN 0xFEu

static inline int16_t bc_rd_i16_at(const uint8_t *p) {
  uint16_t u = (uint16_t)((uint16_t)p[0] | ((uint16_t)p[1] << 8));
  return (int16_t)u;
}

static inline uint16_t bc_rd_u16_at(const uint8_t *p) {
  return (uint16_t)((uint16_t)p[0] | ((uint16_t)p[1] << 8));
}

/* Packed per-opcode verifier metadata (16 bits/opcode):
   bits  0..4 : Pass-1 operand check kind (VCHK_*)
   bits  5..7 : Pass-2 pops mode (0..3 literal, 4:op1+1, 5:op2, 6:TRAP_BEGIN, 7:TRAP_END)
   bits  8..9 : Pass-2 pushes (0..2)
   bits 10..12: Pass-2 transient headroom (0..7; EXIT_RECORD_SIZE == 4)
   bits 13..15: Pass-2 control flow (VFLOW_*) */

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

/* Checks the symbol constant that instr refers to, for the kinds
   VCHK_SYM1 .. VCHK_EXT1_A3. Only the runtime knows them. */
typedef bool (*lbm_bc_sym_check_t)(void *arg, unsigned int chk, const uint8_t *instr);

/* Pass 1: instruction boundaries, opcodes and operand bounds. depth, of
   clen bytes, gets the instruction starts. sym_ok may be NULL. */
static LBM_BC_VERIFY_ATTR bool lbm_bc_verify_instrs(const uint8_t *code, uint32_t clen,
                                                    uint32_t nlocals, uint32_t nconsts,
                                                    uint8_t *depth, lbm_bc_sym_check_t sym_ok,
                                                    void *arg, bool *has_trap, bool *has_atomic) {
  memset(depth, LBM_BC_V_NONE, clen);
  *has_trap = false;
  *has_atomic = false;
  uint32_t pc = 0;
  while (pc < clen) {
    uint8_t op = code[pc];
    unsigned int len = lbm_bc_instr_len(op);
    if (len == 0 || pc + len > clen) return false;
    depth[pc] = LBM_BC_V_UNSEEN;
    unsigned int chk = bc_vinfo[op] & 31u;
    bool ok = true;
    if (chk == VCHK_NONE) {
      if (op == LBM_BC_ATOMIC_BEGIN || op == LBM_BC_ATOMIC_END) *has_atomic = true;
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
      *has_trap = true;
      if (chk == VCHK_TRAP_B && bc_rd_i16_at(code + pc + 1) < 0) ok = false;
    } else if (code[pc + 1] >= nconsts) {
      ok = false;
    } else if ((chk == VCHK_EXT1_A2 && code[pc + 2] != 2u) ||
               (chk == VCHK_EXT1_A3 && code[pc + 2] != 3u)) {
      ok = false;
    } else if (sym_ok && !sym_ok(arg, chk, code + pc)) {
      ok = false;
    }
    if (!ok) return false;
    pc += len;
  }
  return true;
}

/* Pass 2: operand stack depths along all paths, from the instruction
   starts of pass 1. tfloor and adepth, each of clen bytes, are only
   needed when pass 1 found a trap or atomic instruction. wl has
   LBM_BC_VERIFY_WL_CAP(clen) entries. On success, *max_out is the bound
   on the operand stack, exit records included. */
static LBM_BC_VERIFY_ATTR bool lbm_bc_verify_depths(const uint8_t *code, uint32_t clen,
                                                    uint8_t *depth, uint8_t *tfloor,
                                                    uint8_t *adepth, uint16_t *wl,
                                                    int *max_out) {
  uint32_t wl_top = 0;
  int max_d = 0;
  /* tfloor and adepth are only read where depth is set, so need no init. */
  depth[0] = 0;
  if (tfloor) tfloor[0] = 0;
  if (adepth) adepth[0] = 0;
  wl[wl_top++] = 0;

  while (wl_top > 0) {
    uint32_t pc = wl[--wl_top];
    int d = depth[pc];
    int tf = tfloor ? tfloor[pc] : 0;
    int a = adepth ? adepth[pc] : 0;

    for (;;) {
      uint8_t op = code[pc];
      uint32_t next = pc + lbm_bc_instr_len(op);
      uint16_t vi = bc_vinfo[op];
      unsigned int pmode = (vi >> 5) & 7u;
      unsigned int flow  = (vi >> 13) & 7u;
      int pops = 0;
      int pushes = (int)((vi >> 8) & 3u);
      int transient = (int)((vi >> 10) & 7u);
      int tf_next = tf;
      int tf_jmp = tf;
      int a_next = a;
      bool term = false;
      bool has_jmp = false;
      int jmp_target = 0;
      int jmp_depth = 0;

      if (adepth) {
        if (op == LBM_BC_ATOMIC_BEGIN) {
          if (a + 1 >= (int)LBM_BC_V_UNSEEN) return false;
          a_next = a + 1;
        } else if (op == LBM_BC_ATOMIC_END) {
          if (a == 0) return false;
          a_next = a - 1;
        }
      }

      if (pmode <= 3u) {
        pops = (int)pmode;
      } else if (pmode == VPOP_OP1_P1) {
        pops = (int)code[pc + 1] + 1;
      } else if (pmode == VPOP_OP2) {
        pops = (int)code[pc + 2];
      } else if (pmode == VPOP_TRAP_B) {
        /* Nested traps are refused, so one scalar floor suffices. */
        if (tf != 0) return false;
        pushes = LBM_BC_EXIT_RECORD + 3;
        tf_next = d + LBM_BC_EXIT_RECORD + 3;
        tf_jmp = 0;
        has_jmp = true;
        jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + 1);
        jmp_depth = d + 1;
      } else {
        /* LBM_BC_TRAP_END */
        if (tf <= 0 || d != tf + 1) return false;
        pops = 4 + LBM_BC_EXIT_RECORD;
        pushes = 1;
        tf_next = 0;
      }

      if (flow != VFLOW_SEQ) {
        if (flow == VFLOW_TERM_NOTRAP) {
          /* A return or tail call would leave a trap record or atomic state behind. */
          if (tf != 0 || a != 0) return false;
          term = true;
        } else {
          static const uint8_t joff_tbl[6] = { 1, 2, 3, 4, 1, 1 };
          has_jmp = true;
          jmp_target = (int)next + (int)bc_rd_i16_at(code + pc + joff_tbl[flow - 1u]);
          jmp_depth = (flow == VFLOW_JMP1) ? (d - pops) : d;
          if (flow == VFLOW_UNCOND) term = true;
        }
      }

      /* Stack underflow, or popping the trap record. */
      if (d < pops || (op != LBM_BC_TRAP_END && d - pops < tf)) return false;
      int peak = d + transient;
      int d_next = d - pops + pushes;
      if (d_next > peak) peak = d_next;
      if (peak > max_d) max_d = peak;
      if (max_d > LBM_BC_MAX_STACK) return false;

      if (has_jmp) {
        if (jmp_target < 0 || (uint32_t)jmp_target >= clen ||
            depth[jmp_target] == LBM_BC_V_NONE || jmp_depth < 0 ||
            jmp_depth > LBM_BC_MAX_STACK) {
          return false;
        }
        if (depth[jmp_target] == LBM_BC_V_UNSEEN) {
          depth[jmp_target] = (uint8_t)jmp_depth;
          if (tfloor) tfloor[jmp_target] = (uint8_t)tf_jmp;
          if (adepth) adepth[jmp_target] = (uint8_t)a;
          wl[wl_top++] = (uint16_t)jmp_target;
        } else if (depth[jmp_target] != jmp_depth ||
                   (tfloor && tfloor[jmp_target] != tf_jmp) ||
                   (adepth && adepth[jmp_target] != a)) {
          return false;
        }
      }

      if (term) break;
      if (next >= clen) return false;
      if (depth[next] == LBM_BC_V_UNSEEN) {
        depth[next] = (uint8_t)d_next;
        if (tfloor) tfloor[next] = (uint8_t)tf_next;
        if (adepth) adepth[next] = (uint8_t)a_next;
        pc = next;
        d = d_next;
        tf = tf_next;
        a = a_next;
      } else if (depth[next] != d_next ||
                 (tfloor && tfloor[next] != tf_next) ||
                 (adepth && adepth[next] != a_next)) {
        return false;
      } else {
        break;
      }
    }
  }
  *max_out = max_d;
  return true;
}

#endif
