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

#include <stdio.h>
#include <stdarg.h>
#include "lbmc.h"
#include "lbm_bc_format.h"

static const char *op_name(uint8_t op) {
  switch (op) {
  case LBM_BC_PUSH_NIL: return "PUSH_NIL";
  case LBM_BC_PUSH_T: return "PUSH_T";
  case LBM_BC_PUSH_I8: return "PUSH_I8";
  case LBM_BC_PUSH_CONST: return "PUSH_CONST";
  case LBM_BC_PUSH_CONST_W: return "PUSH_CONST_W";
  case LBM_BC_POP: return "POP";
  case LBM_BC_DUP: return "DUP";
  case LBM_BC_SLIDE: return "SLIDE";
  case LBM_BC_BAND_C: return "BAND_C";
  case LBM_BC_ADD_LLC: return "ADD_LLC";
  case LBM_BC_SUB_LCL: return "SUB_LCL";
  case LBM_BC_PUSH_MUL_LC: return "PUSH_MUL_LC";
  case LBM_BC_PUSH_SUB_LC: return "PUSH_SUB_LC";
  case LBM_BC_ADD_TO_LOCAL: return "ADD_TO_LOCAL";
  case LBM_BC_MADD_LC: return "MADD_LC";
  case LBM_BC_GET_LOCAL: return "GET_LOCAL";
  case LBM_BC_SET_LOCAL: return "SET_LOCAL";
  case LBM_BC_TEE_LOCAL: return "TEE_LOCAL";
  case LBM_BC_PUSH_ADD_LL: return "PUSH_ADD_LL";
  case LBM_BC_PUSH_SUB_LL: return "PUSH_SUB_LL";
  case LBM_BC_LINCOMB_LCLC: return "LINCOMB_LCLC";
  case LBM_BC_ADD_JLT_LLL: return "ADD_JLT_LLL";
  case LBM_BC_MUL_I8: return "MUL_I8";
  case LBM_BC_PUSH_MADD_LLL: return "PUSH_MADD_LLL";
  case LBM_BC_FBOX_LOCAL: return "FBOX_LOCAL";
  case LBM_BC_FMA_LC_LOCAL: return "FMA_LC_LOCAL";
  case LBM_BC_MADD_LOCAL: return "MADD_LOCAL";
  case LBM_BC_FCOPY_LOCAL: return "FCOPY_LOCAL";
  case LBM_BC_GET_GLOBAL: return "GET_GLOBAL";
  case LBM_BC_SETQ_GLOBAL: return "SETQ_GLOBAL";
  case LBM_BC_DEFINE_GLOBAL: return "DEFINE_GLOBAL";
  case LBM_BC_SETQ_GLOBAL_POP: return "SETQ_GLOBAL_POP";
  case LBM_BC_JMP: return "JMP";
  case LBM_BC_JMP_NIL: return "JMP_NIL";
  case LBM_BC_JMP_NIL_KEEP: return "JMP_NIL_KEEP";
  case LBM_BC_JMP_NNIL_KEEP: return "JMP_NNIL_KEEP";
  case LBM_BC_TRAP_BEGIN: return "TRAP_BEGIN";
  case LBM_BC_TRAP_END: return "TRAP_END";
  case LBM_BC_ATOMIC_BEGIN: return "ATOMIC_BEGIN";
  case LBM_BC_ATOMIC_END: return "ATOMIC_END";
  case LBM_BC_JMP_LOCAL_NIL: return "JMP_LOCAL_NIL";
  case LBM_BC_JMP_LOCAL_NNIL: return "JMP_LOCAL_NNIL";
  case LBM_BC_UNCONS_JMP: return "UNCONS_JMP";
  case LBM_BC_JNLT: return "JNLT";
  case LBM_BC_JNGT: return "JNGT";
  case LBM_BC_JNLE: return "JNLE";
  case LBM_BC_JNGE: return "JNGE";
  case LBM_BC_JNEQ: return "JNEQ";
  case LBM_BC_CALL_FUND: return "CALL_FUND";
  case LBM_BC_CALL_EXT: return "CALL_EXT";
  case LBM_BC_CALL_APPFUN: return "CALL_APPFUN";
  case LBM_BC_CALL_GLOBAL: return "CALL_GLOBAL";
  case LBM_BC_TAIL_CALL_GLOBAL: return "TAIL_CALL_GLOBAL";
  case LBM_BC_CALL: return "CALL";
  case LBM_BC_TAIL_CALL: return "TAIL_CALL";
  case LBM_BC_RETURN: return "RETURN";
  case LBM_BC_ADD: return "ADD";
  case LBM_BC_SUB: return "SUB";
  case LBM_BC_MUL: return "MUL";
  case LBM_BC_DIV: return "DIV";
  case LBM_BC_MOD: return "MOD";
  case LBM_BC_NUM_EQ: return "NUM_EQ";
  case LBM_BC_LT: return "LT";
  case LBM_BC_GT: return "GT";
  case LBM_BC_LE: return "LE";
  case LBM_BC_GE: return "GE";
  case LBM_BC_EQ: return "EQ";
  case LBM_BC_NOT: return "NOT";
  case LBM_BC_CAR: return "CAR";
  case LBM_BC_CDR: return "CDR";
  case LBM_BC_CONS: return "CONS";
  case LBM_BC_SHL: return "SHL";
  case LBM_BC_SHR: return "SHR";
  case LBM_BC_BAND: return "BAND";
  case LBM_BC_BOR: return "BOR";
  case LBM_BC_BXOR: return "BXOR";
  case LBM_BC_BNOT: return "BNOT";
  case LBM_BC_PUSH_SHLI: return "PUSH_SHLI";
  case LBM_BC_PUSH_SHRI: return "PUSH_SHRI";
  case LBM_BC_BUFGET_U8: return "BUFGET_U8";
  case LBM_BC_BUFGET_I8: return "BUFGET_I8";
  case LBM_BC_BUFGET_U16: return "BUFGET_U16";
  case LBM_BC_BUFGET_I16: return "BUFGET_I16";
  case LBM_BC_BUFSET_8: return "BUFSET_8";
  case LBM_BC_BUFSET_16: return "BUFSET_16";
  case LBM_BC_BUFGET_F32: return "BUFGET_F32";
  case LBM_BC_BUFSET_F32: return "BUFSET_F32";
  case LBM_BC_BUFGET_U8_I: return "BUFGET_U8_I";
  case LBM_BC_BUFGET_U16_I: return "BUFGET_U16_I";
  case LBM_BC_BUFGET_I16_I: return "BUFGET_I16_I";
  case LBM_BC_BUFGET_F32_I: return "BUFGET_F32_I";
  case LBM_BC_BUFSET_8_I: return "BUFSET_8_I";
  case LBM_BC_BUFSET_16_I: return "BUFSET_16_I";
  case LBM_BC_BUFSET_F32_I: return "BUFSET_F32_I";
  case LBM_BC_MOV_LOCAL: return "MOV_LOCAL";
  case LBM_BC_MOV_LC: return "MOV_LC";
  case LBM_BC_MOV_LI: return "MOV_LI";
  case LBM_BC_ADDI_LOCAL: return "ADDI_LOCAL";
  case LBM_BC_SUBI_LOCAL: return "SUBI_LOCAL";
  case LBM_BC_ADD_I8: return "ADD_I8";
  case LBM_BC_SUB_I8: return "SUB_I8";
  case LBM_BC_PUSH_ADDI: return "PUSH_ADDI";
  case LBM_BC_PUSH_SUBI: return "PUSH_SUBI";
  case LBM_BC_PUSH_MULI: return "PUSH_MULI";
  case LBM_BC_ADD_LLL: return "ADD_LLL";
  case LBM_BC_SUB_LLL: return "SUB_LLL";
  case LBM_BC_MADD: return "MADD";
  case LBM_BC_MSUB: return "MSUB";
  case LBM_BC_MADD_LLL: return "MADD_LLL";
  case LBM_BC_JNLT_LI: return "JNLT_LI";
  case LBM_BC_JNGT_LI: return "JNGT_LI";
  case LBM_BC_JNLE_LI: return "JNLE_LI";
  case LBM_BC_JNGE_LI: return "JNGE_LI";
  case LBM_BC_JNEQ_LI: return "JNEQ_LI";
  case LBM_BC_JNLT_LL: return "JNLT_LL";
  case LBM_BC_JNGT_LL: return "JNGT_LL";
  case LBM_BC_JNLE_LL: return "JNLE_LL";
  case LBM_BC_JNGE_LL: return "JNGE_LL";
  case LBM_BC_JNEQ_LL: return "JNEQ_LL";
  case LBM_BC_JNLT_LC: return "JNLT_LC";
  case LBM_BC_JNGT_LC: return "JNGT_LC";
  case LBM_BC_JNLE_LC: return "JNLE_LC";
  case LBM_BC_JNGE_LC: return "JNGE_LC";
  case LBM_BC_ADDI_JLT_LL: return "ADDI_JLT_LL";
  case LBM_BC_ADDI_JLE_LL: return "ADDI_JLE_LL";
  case LBM_BC_ADDI_JLT_LI: return "ADDI_JLT_LI";
  case LBM_BC_ADDI_JLT_LC: return "ADDI_JLT_LC";
  default: return NULL;
  }
}

typedef struct { char *buf; size_t size; size_t n; } out_t;

static void put(out_t *o, const char *fmt, ...) {
  va_list ap;
  va_start(ap, fmt);
  size_t room = o->n < o->size ? o->size - o->n : 0;
  int w = vsnprintf(room ? o->buf + o->n : NULL, room, fmt, ap);
  va_end(ap);
  if (w > 0) o->n += (size_t)w;
}

/* Format one instruction (no newline). c/n: instructions after the
   chunk header. Returns the instruction length, 0 if it is invalid. */
static unsigned int fmt_instr(out_t *o, const uint8_t *c, size_t n, size_t pc) {
  uint8_t op = c[pc];
  unsigned int il = lbm_bc_instr_len(op);
  const char *name = op_name(op);
  if (!name || il == 0 || pc + il > n) {
    put(o, "%4u: <bad opcode 0x%02x>", (unsigned int)pc, op);
    return 0;
  }
    put(o, "%4u: %-16s", (unsigned int)pc, name);
    switch (op) {
    case LBM_BC_JMP: case LBM_BC_JMP_NIL: case LBM_BC_JMP_NIL_KEEP: case LBM_BC_JMP_NNIL_KEEP:
    case LBM_BC_TRAP_BEGIN:
    case LBM_BC_JNLT: case LBM_BC_JNGT: case LBM_BC_JNLE:
    case LBM_BC_JNGE: case LBM_BC_JNEQ: {
      int16_t off = (int16_t)(c[pc + 1] | (c[pc + 2] << 8));
      put(o, " -> %ld", (long)pc + 3 + off);
    } break;
    case LBM_BC_PUSH_I8: case LBM_BC_ADD_I8: case LBM_BC_SUB_I8: case LBM_BC_MUL_I8:
      put(o, " %d", (int)(int8_t)c[pc + 1]);
      break;
    case LBM_BC_PUSH_CONST_W:
      put(o, " k%u", (unsigned int)(c[pc + 1] | (c[pc + 2] << 8)));
      break;
    case LBM_BC_PUSH_CONST: case LBM_BC_GET_GLOBAL: case LBM_BC_SETQ_GLOBAL:
    case LBM_BC_DEFINE_GLOBAL: case LBM_BC_SETQ_GLOBAL_POP:
    case LBM_BC_BAND_C:
      put(o, " k%u", c[pc + 1]);
      break;
    case LBM_BC_JMP_LOCAL_NIL: case LBM_BC_JMP_LOCAL_NNIL: {
      int16_t off = (int16_t)(c[pc + 2] | (c[pc + 3] << 8));
      put(o, " local %u -> %ld", c[pc + 1], (long)pc + 4 + off);
    } break;
    case LBM_BC_UNCONS_JMP: {
      int16_t off = (int16_t)(c[pc + 4] | (c[pc + 5] << 8));
      put(o, " local %u -> (%u . %u) else %ld", c[pc + 1], c[pc + 2], c[pc + 3], (long)pc + 6 + off);
    } break;
    case LBM_BC_CALL_FUND: case LBM_BC_CALL_EXT: case LBM_BC_CALL_APPFUN:
    case LBM_BC_CALL_GLOBAL: case LBM_BC_TAIL_CALL_GLOBAL:
    case LBM_BC_BUFGET_U8: case LBM_BC_BUFGET_I8: case LBM_BC_BUFGET_U16:
    case LBM_BC_BUFGET_I16: case LBM_BC_BUFSET_8: case LBM_BC_BUFSET_16:
    case LBM_BC_BUFGET_F32: case LBM_BC_BUFSET_F32:
      put(o, " k%u %u", c[pc + 1], c[pc + 2]);
      break;
    case LBM_BC_BUFGET_U8_I: case LBM_BC_BUFGET_U16_I:
    case LBM_BC_BUFGET_I16_I: case LBM_BC_BUFGET_F32_I:
    case LBM_BC_BUFSET_8_I: case LBM_BC_BUFSET_16_I: case LBM_BC_BUFSET_F32_I:
      put(o, " k%u local %u [%u]", c[pc + 1], c[pc + 2], c[pc + 3]);
      break;
    case LBM_BC_MOV_LOCAL:
      put(o, " %u <- %u", c[pc + 1], c[pc + 2]);
      break;
    case LBM_BC_MOV_LC:
      put(o, " %u <- k%u", c[pc + 1], c[pc + 2]);
      break;
    case LBM_BC_MOV_LI:
      put(o, " %u <- %d", c[pc + 1], (int)(int8_t)c[pc + 2]);
      break;
    case LBM_BC_PUSH_ADDI: case LBM_BC_PUSH_SUBI: case LBM_BC_PUSH_MULI:
      put(o, " local %u %s %d", c[pc + 1],
          op == LBM_BC_PUSH_ADDI ? "+" : (op == LBM_BC_PUSH_SUBI ? "-" : "*"),
          (int)(int8_t)c[pc + 2]);
      break;
    case LBM_BC_ADDI_LOCAL: case LBM_BC_SUBI_LOCAL:
      put(o, " %u <- %u %s %d", c[pc + 1], c[pc + 2],
          op == LBM_BC_ADDI_LOCAL ? "+" : "-", (int)(int8_t)c[pc + 3]);
      break;
    case LBM_BC_ADD_LLL: case LBM_BC_SUB_LLL:
      put(o, " %u <- %u %s %u", c[pc + 1], c[pc + 2],
          op == LBM_BC_ADD_LLL ? "+" : "-", c[pc + 3]);
      break;
    case LBM_BC_ADD_LLC:
      put(o, " %u <- %u + k%u", c[pc + 1], c[pc + 2], c[pc + 3]);
      break;
    case LBM_BC_SUB_LCL:
      put(o, " %u <- k%u - %u", c[pc + 1], c[pc + 2], c[pc + 3]);
      break;
    case LBM_BC_PUSH_MUL_LC:
      put(o, " local %u * k%u", c[pc + 1], c[pc + 2]);
      break;
    case LBM_BC_MADD_LC:
      put(o, " + local %u * k%u", c[pc + 1], c[pc + 2]);
      break;
    case LBM_BC_PUSH_SUB_LC:
      put(o, " local %u - k%u", c[pc + 1], c[pc + 2]);
      break;
    case LBM_BC_PUSH_SHLI: case LBM_BC_PUSH_SHRI:
      put(o, " local %u %s %u", c[pc + 1],
          op == LBM_BC_PUSH_SHLI ? "<<" : ">>", c[pc + 2]);
      break;
    case LBM_BC_MADD_LLL:
      put(o, " %u <- %u * %u + %u", c[pc + 1], c[pc + 2], c[pc + 3], c[pc + 4]);
      break;
    case LBM_BC_LINCOMB_LCLC:
      put(o, " %u <- %u * k%u + %u * k%u", c[pc + 1], c[pc + 2], c[pc + 3], c[pc + 4], c[pc + 5]);
      break;
    case LBM_BC_PUSH_MADD_LLL:
      put(o, " local %u * local %u + local %u", c[pc + 1], c[pc + 2], c[pc + 3]);
      break;
    case LBM_BC_FBOX_LOCAL:
      put(o, " %u <- fbox(k%u)", c[pc + 1], c[pc + 2]);
      break;
    case LBM_BC_FMA_LC_LOCAL:
      put(o, " %u <- %u * k%u + k%u", c[pc + 1], c[pc + 1], c[pc + 2], c[pc + 3]);
      break;
    case LBM_BC_MADD_LOCAL:
      put(o, " local %u", c[pc + 1]);
      break;
    case LBM_BC_PUSH_ADD_LL: case LBM_BC_PUSH_SUB_LL:
      put(o, " local %u %s local %u", c[pc + 1],
          op == LBM_BC_PUSH_ADD_LL ? "+" : "-", c[pc + 2]);
      break;
    case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
    case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI: {
      int16_t off = (int16_t)(c[pc + 3] | (c[pc + 4] << 8));
      put(o, " local %u, %d -> %ld", c[pc + 1], (int)(int8_t)c[pc + 2], (long)pc + 5 + off);
    } break;
    case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
    case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL: {
      int16_t off = (int16_t)(c[pc + 3] | (c[pc + 4] << 8));
      put(o, " local %u, local %u -> %ld", c[pc + 1], c[pc + 2], (long)pc + 5 + off);
    } break;
    case LBM_BC_JNLT_LC: case LBM_BC_JNGT_LC: case LBM_BC_JNLE_LC:
    case LBM_BC_JNGE_LC: {
      int16_t off = (int16_t)(c[pc + 3] | (c[pc + 4] << 8));
      put(o, " local %u, k%u -> %ld", c[pc + 1], c[pc + 2], (long)pc + 5 + off);
    } break;
    case LBM_BC_ADDI_JLT_LL: case LBM_BC_ADDI_JLE_LL: {
      int16_t off = (int16_t)(c[pc + 4] | (c[pc + 5] << 8));
      put(o, " local %u += %d, local %u -> %ld", c[pc + 1], (int)(int8_t)c[pc + 2],
          c[pc + 3], (long)pc + 6 + off);
    } break;
    case LBM_BC_ADDI_JLT_LI: {
      int16_t off = (int16_t)(c[pc + 4] | (c[pc + 5] << 8));
      put(o, " local %u += %d, %d -> %ld", c[pc + 1], (int)(int8_t)c[pc + 2],
          (int)(int8_t)c[pc + 3], (long)pc + 6 + off);
    } break;
    case LBM_BC_ADDI_JLT_LC: {
      int16_t off = (int16_t)(c[pc + 4] | (c[pc + 5] << 8));
      put(o, " local %u += %d, k%u -> %ld", c[pc + 1], (int)(int8_t)c[pc + 2],
          c[pc + 3], (long)pc + 6 + off);
    } break;
    case LBM_BC_ADD_JLT_LLL: {
      int16_t off = (int16_t)(c[pc + 4] | (c[pc + 5] << 8));
      put(o, " local %u += local %u, local %u -> %ld", c[pc + 1], c[pc + 2],
          c[pc + 3], (long)pc + 6 + off);
    } break;
    default:
      if (il == 2) put(o, " %u", c[pc + 1]);
    }
  return il;
}

size_t lbmc_disassemble_header(const uint8_t *code, size_t len, char *buf, size_t buf_size) {
  out_t o = { buf, buf_size, 0 };
  if (buf_size) buf[0] = 0;
  if (len < LBM_BC_HDR_SIZE) { put(&o, "<truncated header>"); return o.n; }
  put(&o, "; version %u, params %u, locals %u, max_stack %u",
      code[LBM_BC_HDR_VERSION], code[LBM_BC_HDR_NPARAMS], code[LBM_BC_HDR_NLOCALS],
      (unsigned int)(code[LBM_BC_HDR_MAX_STACK] | (code[LBM_BC_HDR_MAX_STACK + 1] << 8)));
  return o.n;
}

size_t lbmc_disassemble_instr(const uint8_t *code, size_t len, size_t pc,
                              char *buf, size_t buf_size, size_t *next) {
  out_t o = { buf, buf_size, 0 };
  if (buf_size) buf[0] = 0;
  if (len < LBM_BC_HDR_SIZE || pc >= len - LBM_BC_HDR_SIZE) { *next = pc; return 0; }
  size_t n = len - LBM_BC_HDR_SIZE;
  unsigned int il = fmt_instr(&o, code + LBM_BC_HDR_SIZE, n, pc);
  *next = il ? pc + il : n;   /* stop after a bad opcode */
  return o.n;
}

size_t lbmc_disassemble(const uint8_t *code, size_t len, char *buf, size_t buf_size) {
  out_t o = { buf, buf_size, 0 };
  if (buf_size) buf[0] = 0;
  char line[160];
  lbmc_disassemble_header(code, len, line, sizeof(line));
  put(&o, "%s\n", line);
  size_t pc = 0, next;
  while (lbmc_disassemble_instr(code, len, pc, line, sizeof(line), &next)) {
    put(&o, "%s\n", line);
    pc = next;
  }
  return o.n;
}
