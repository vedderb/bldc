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

/** \file lbm_bc_format.h
 *
 * LispBM bytecode format: opcodes and chunk header layout.
 *
 * This header has no dependencies other than <stdint.h> and is shared
 * by the bytecode VM (src/eval_bc.c), the compiler library
 * (utils/lbmc) and tools such as disassemblers.
 *
 * A compiled function is the LispBM value
 *
 *     (bytecode <code-bytearray> <consts-lisparray>)
 *     (bytecode <code-bytearray> <consts-lisparray> <offset>)
 *
 * Without an offset the whole bytearray is one chunk (header followed
 * by instructions). With an offset, the chunk header starts at that
 * byte offset and LBM_BC_HDR_CODE_LEN gives the number of instruction
 * bytes, so many chunks can share one bytearray (e.g. a .lbc file
 * loaded with import, see LBM_BC_FILE_*).
 *
 * Rules that keep bytecode portable across boots, images and flash:
 *
 *  1. The code bytes never contain symbol IDs or any other encoded
 *     lbm_value. Symbols are referenced through the constant array,
 *     whose symbols are interned by the reader (or by the creator of
 *     the constant array) at load time. Symbol numbering may therefore
 *     differ between boots without affecting bytecode.
 *  2. Resolved or cached information (e.g. symbol -> binding caches)
 *     is never written back into the code array. It may live in flash
 *     or in a saved image and would be stale after a reboot.
 *  3. All positions are offsets, never pointers.
 */

#ifndef LBM_BC_FORMAT_H_
#define LBM_BC_FORMAT_H_

#include <stdint.h>

#define LBM_BC_FORMAT_VERSION    8

/* Chunk header, at the start of the code bytearray. */
#define LBM_BC_HDR_VERSION       0  /* u8  */
#define LBM_BC_HDR_NPARAMS       1  /* u8  */
#define LBM_BC_HDR_NLOCALS       2  /* u8, includes params */
#define LBM_BC_HDR_FLAGS         3  /* u8, LBM_BC_FLAG_* */
#define LBM_BC_HDR_MAX_STACK     4  /* u16 LE, operand stack bound */
#define LBM_BC_HDR_CODE_LEN      6  /* u16 LE, instruction bytes (used with an offset) */
#define LBM_BC_HDR_SIZE          8

/* The extra arguments of a call, as a list in local nparams */
#define LBM_BC_FLAG_REST_ARGS    0x01

/* .lbc files: concatenated chunks preceded by a file header. Offsets
 * in (bytecode code consts offset) objects are relative to the start
 * of the file, i.e. they point at chunk headers after the file header. */
#define LBM_BC_FILE_MAGIC_0      'L'
#define LBM_BC_FILE_MAGIC_1      'B'
#define LBM_BC_FILE_MAGIC_2      'C'
#define LBM_BC_FILE_HDR_SIZE     4  /* magic (3 bytes) + format version */

/* Opcodes. Operand encodings:
 *   u8, i8, u16 (little endian), i16 (little endian).
 *   Jump offsets are relative to the start of the next instruction.
 *   "c" operands index the constant array.
 */
typedef enum {
  LBM_BC_INVALID          = 0x00,

  /* Constants and stack */
  LBM_BC_PUSH_NIL         = 0x01, /* -> nil                           */
  LBM_BC_PUSH_T           = 0x02, /* -> t                             */
  LBM_BC_PUSH_I8          = 0x03, /* [i8] -> i                        */
  LBM_BC_PUSH_CONST       = 0x04, /* [u8 c] -> consts[c]              */
  LBM_BC_PUSH_CONST_W     = 0x05, /* [u16 c] -> consts[c]             */
  LBM_BC_POP              = 0x06, /* v ->                             */
  LBM_BC_DUP              = 0x07, /* v -> v v                         */
  LBM_BC_SLIDE            = 0x08, /* [u8 n] x1..xn v -> v             */
  LBM_BC_BAND_C           = 0x09, /* [u8 c] a -> (bitwise-and a consts[c]) */
  LBM_BC_ADD_LLC          = 0x0A, /* [u8 d, u8 s, u8 c] L[d] = (+ L[s] consts[c]) */
  LBM_BC_SUB_LCL          = 0x0B, /* [u8 d, u8 c, u8 s] L[d] = (- consts[c] L[s]) */
  LBM_BC_PUSH_MUL_LC      = 0x0C, /* [u8 s, u8 c] -> (* L[s] consts[c]) */
  LBM_BC_PUSH_SUB_LC      = 0x0D, /* [u8 s, u8 c] -> (- L[s] consts[c]) */
  LBM_BC_ADD_TO_LOCAL     = 0x0E, /* [u8 d] v -> (L[d] = (+ L[d] v))  */
  LBM_BC_MADD_LC          = 0x0F, /* [u8 s, u8 c] v -> (+ v (* L[s] consts[c])) */

  /* Variables */
  LBM_BC_GET_LOCAL        = 0x10, /* [u8 s] -> locals[s]              */
  LBM_BC_SET_LOCAL        = 0x11, /* [u8 s] v ->                      */
  LBM_BC_GET_GLOBAL       = 0x12, /* [u8 c] -> value of consts[c]     */
  LBM_BC_SETQ_GLOBAL      = 0x13, /* [u8 c] v -> v                    */
  LBM_BC_DEFINE_GLOBAL    = 0x14, /* [u8 c] v -> v                    */
  LBM_BC_SETQ_GLOBAL_POP  = 0x15, /* [u8 c] v ->                      */
  /* Inlined byte array extensions with local buffer and u8 offset (0..127) */
  LBM_BC_BUFGET_U8_I      = 0x16, /* [u8 c, u8 buf, u8 off] -> r      */
  LBM_BC_BUFGET_U16_I     = 0x17, /* [u8 c, u8 buf, u8 off] -> r      */
  LBM_BC_BUFGET_I16_I     = 0x18, /* [u8 c, u8 buf, u8 off] -> r      */
  LBM_BC_BUFGET_F32_I     = 0x19, /* [u8 c, u8 buf, u8 off] -> r      */
  LBM_BC_BUFSET_8_I       = 0x1A, /* [u8 c, u8 buf, u8 off] v -> t    */
  LBM_BC_BUFSET_16_I      = 0x1B, /* [u8 c, u8 buf, u8 off] v -> t    */
  LBM_BC_BUFSET_F32_I     = 0x1C, /* [u8 c, u8 buf, u8 off] v -> t    */
  LBM_BC_TEE_LOCAL        = 0x1D, /* [u8 s] v -> v (locals[s] = v)    */
  LBM_BC_PUSH_ADD_LL      = 0x1E, /* [u8 a, u8 b] -> (+ L[a] L[b])    */
  LBM_BC_PUSH_SUB_LL      = 0x1F, /* [u8 a, u8 b] -> (- L[a] L[b])    */

  /* Control flow */
  LBM_BC_JMP              = 0x20, /* [i16]                            */
  LBM_BC_JMP_NIL          = 0x21, /* [i16] v ->                       */
  LBM_BC_JMP_NIL_KEEP     = 0x22, /* [i16] v -> v (taken) / -> (not)  */
  LBM_BC_JMP_NNIL_KEEP    = 0x23, /* [i16] v -> v (taken) / -> (not)  */
  /* (trap body): TRAP_BEGIN body TRAP_END, with the offset of the
     instruction after TRAP_END, where an error in the body continues
     with (exit-error err) pushed. Between them the stack holds an exit
     record and the evaluator's trap record. */
  LBM_BC_TRAP_BEGIN       = 0x24, /* [i16] -> record                  */
  LBM_BC_TRAP_END         = 0x25, /* record v -> (exit-ok v)          */
  /* (atomic body): ATOMIC_BEGIN body ATOMIC_END */
  LBM_BC_ATOMIC_BEGIN     = 0x26, /* ->                               */
  LBM_BC_ATOMIC_END       = 0x27, /* ->                               */
  LBM_BC_JMP_LOCAL_NIL    = 0x28, /* [u8 s, i16 off] jump if locals[s] == nil */
  LBM_BC_JMP_LOCAL_NNIL   = 0x29, /* [u8 s, i16 off] jump if locals[s] != nil */
  LBM_BC_UNCONS_JMP       = 0x2A, /* [u8 s, u8 car_d, u8 cdr_d, i16 off]      */
  /* Stack compare-and-branch: a b ->, jump if not (a OP b) */
  LBM_BC_JNLT             = 0x2B, /* [i16 off]                        */
  LBM_BC_JNGT             = 0x2C, /* [i16 off]                        */
  LBM_BC_JNLE             = 0x2D, /* [i16 off]                        */
  LBM_BC_JNGE             = 0x2E, /* [i16 off]                        */
  LBM_BC_JNEQ             = 0x2F, /* [i16 off] numerical =            */

  /* Calls */
  LBM_BC_CALL_FUND        = 0x30, /* [u8 c, u8 argc] a1..an -> r      */
  LBM_BC_CALL_EXT         = 0x31, /* [u8 c, u8 argc] a1..an -> r      */
  LBM_BC_CALL_APPFUN      = 0x32, /* [u8 c, u8 argc] a1..an -> r      */
  LBM_BC_CALL_GLOBAL      = 0x33, /* [u8 c, u8 argc] a1..an -> r      */
  LBM_BC_TAIL_CALL_GLOBAL = 0x34, /* [u8 c, u8 argc] a1..an ->        */
  LBM_BC_CALL             = 0x35, /* [u8 argc] f a1..an -> r          */
  LBM_BC_TAIL_CALL        = 0x36, /* [u8 argc] f a1..an ->            */
  LBM_BC_RETURN           = 0x37, /* r ->                             */
  LBM_BC_LINCOMB_LCLC     = 0x38, /* [u8 d, u8 a, u8 k1, u8 b, u8 k2] L[d] = (+ (* L[a] K[k1]) (* L[b] K[k2])) */
  LBM_BC_ADD_JLT_LLL      = 0x39, /* [u8 it, u8 st, u8 lim, i16 off] L[it]+=L[st]; if (< L[it] L[lim]) jmp */
  LBM_BC_MUL_I8           = 0x3A, /* [i8 k] a -> (* a k)              */
  LBM_BC_PUSH_MADD_LLL    = 0x3B, /* [u8 a, u8 b, u8 c] -> (+ (* L[a] L[b]) L[c]) */
  LBM_BC_FBOX_LOCAL       = 0x3C, /* [u8 d, u8 c] L[d] = fresh mutable RAM f32 copy of consts[c] */
  LBM_BC_FMA_LC_LOCAL     = 0x3D, /* [u8 d, u8 k1, u8 k2] L[d] = (+ (* L[d] K[k1]) K[k2]) (in-place if RAM f32) */
  LBM_BC_MADD_LOCAL       = 0x3E, /* [u8 d] a b -> (L[d] = (+ L[d] (* a b)), in-place if RAM f32) */
  LBM_BC_FCOPY_LOCAL      = 0x3F, /* [u8 d] L[d] = fresh copy of L[d] if it is a RAM f32 */

  /* Inlined built-ins (base arity only) */
  LBM_BC_ADD              = 0x40, /* a b -> r   (+)                   */
  LBM_BC_SUB              = 0x41, /* a b -> r   (-)                   */
  LBM_BC_MUL              = 0x42, /* a b -> r   (*)                   */
  LBM_BC_DIV              = 0x43, /* a b -> r   (/)                   */
  LBM_BC_MOD              = 0x44, /* a b -> r   (mod)                 */
  LBM_BC_NUM_EQ           = 0x45, /* a b -> t/nil (=)                 */
  LBM_BC_LT               = 0x46, /* a b -> t/nil (<)                 */
  LBM_BC_GT               = 0x47, /* a b -> t/nil (>)                 */
  LBM_BC_LE               = 0x48, /* a b -> t/nil (<=)                */
  LBM_BC_GE               = 0x49, /* a b -> t/nil (>=)                */
  LBM_BC_EQ               = 0x4A, /* a b -> t/nil (eq)                */
  LBM_BC_NOT              = 0x4B, /* v -> t/nil (not)                 */
  LBM_BC_CAR              = 0x4C, /* v -> r     (car)                 */
  LBM_BC_CDR              = 0x4D, /* v -> r     (cdr)                 */
  LBM_BC_CONS             = 0x4E, /* a b -> c   (cons)                */
  LBM_BC_ADD_I8           = 0x4F, /* [i8 k] a -> (+ a k)              */

  /* Fused instructions, produced by the compiler's peephole rules.
     Semantics are exactly those of the sequences they replace. */
  LBM_BC_MOV_LOCAL        = 0x50, /* [u8 dst, u8 src]   locals[dst] = locals[src]          */
  LBM_BC_ADDI_LOCAL       = 0x51, /* [u8 dst, u8 src, i8 k] locals[dst] = (+ locals[src] k) */
  LBM_BC_SUBI_LOCAL       = 0x52, /* [u8 dst, u8 src, i8 k] locals[dst] = (- locals[src] k) */
  LBM_BC_SUB_I8           = 0x53, /* [i8 k] a -> (- a k)              */
  LBM_BC_PUSH_ADDI        = 0x54, /* [u8 s, i8 k] -> (+ locals[s] k)  */
  LBM_BC_PUSH_SUBI        = 0x55, /* [u8 s, i8 k] -> (- locals[s] k)  */
  LBM_BC_PUSH_MULI        = 0x56, /* [u8 s, i8 k] -> (* locals[s] k)  */
  LBM_BC_ADD_LLL          = 0x57, /* [u8 d, u8 a, u8 b] L[d] = (+ L[a] L[b]) */
  /* Compare and jump if false: "jump if not (a OP b)".
     _LI: a = locals[u8], b = i8 immediate.  _LL: a, b = locals[u8].
     _LC: a = locals[u8], b = consts[u8].
     Operands: [u8 a, u8/i8 b, i16 offset]. */
  LBM_BC_JNLT_LI          = 0x58,
  LBM_BC_JNGT_LI          = 0x59,
  LBM_BC_JNLE_LI          = 0x5A,
  LBM_BC_JNGE_LI          = 0x5B,
  LBM_BC_JNEQ_LI          = 0x5C, /* numerical = */
  LBM_BC_SUB_LLL          = 0x5D, /* [u8 d, u8 a, u8 b] L[d] = (- L[a] L[b]) */
  LBM_BC_MADD             = 0x5E, /* c a b -> (+ c (* a b))           */
  LBM_BC_MSUB             = 0x5F, /* c a b -> (- c (* a b))           */
  LBM_BC_JNLT_LL          = 0x60,
  LBM_BC_JNGT_LL          = 0x61,
  LBM_BC_JNLE_LL          = 0x62,
  LBM_BC_JNGE_LL          = 0x63,
  LBM_BC_JNEQ_LL          = 0x64,
  LBM_BC_JNLT_LC          = 0x65,
  LBM_BC_JNGT_LC          = 0x66,
  LBM_BC_JNLE_LC          = 0x67,
  LBM_BC_JNGE_LC          = 0x68,
  LBM_BC_MADD_LLL         = 0x69, /* [u8 d, u8 a, u8 b, u8 c] L[d] = (+ L[c] (* L[a] L[b])) */
  LBM_BC_MOV_LC           = 0x6A, /* [u8 d, u8 c] L[d] = consts[c]    */
  LBM_BC_MOV_LI           = 0x6B, /* [u8 d, i8 k] L[d] = k            */
  /* Counted loop step-and-branch: L[s] = (+ L[s] k); if (L[s] OP lim) jump off */
  LBM_BC_ADDI_JLT_LL      = 0x6C, /* [u8 s, i8 k, u8 lim, i16 off]    */
  LBM_BC_ADDI_JLE_LL      = 0x6D, /* [u8 s, i8 k, u8 lim, i16 off]    */
  LBM_BC_ADDI_JLT_LI      = 0x6E, /* [u8 s, i8 k, i8 lim, i16 off]    */
  LBM_BC_ADDI_JLT_LC      = 0x6F, /* [u8 s, i8 k, u8 c,   i16 off]    */

  /* Inlined bitwise built-ins */
  LBM_BC_SHL              = 0x70, /* a b -> r   (shl)                 */
  LBM_BC_SHR              = 0x71, /* a b -> r   (shr)                 */
  LBM_BC_BAND             = 0x72, /* a b -> r   (bitwise-and)         */
  LBM_BC_BOR              = 0x73, /* a b -> r   (bitwise-or)          */
  LBM_BC_BXOR             = 0x74, /* a b -> r   (bitwise-xor)         */
  LBM_BC_BNOT             = 0x75, /* v -> r     (bitwise-not)         */
  LBM_BC_PUSH_SHLI        = 0x76, /* [u8 s, u8 sh] -> (shl L[s] sh)   */
  LBM_BC_PUSH_SHRI        = 0x77, /* [u8 s, u8 sh] -> (shr L[s] sh)   */

  /* Inlined byte array extensions, big endian. Operands as CALL_GLOBAL,
     which they behave as unless the extension can be done inline. */
  LBM_BC_BUFGET_U8        = 0x78, /* [u8 c, u8 argc] a i -> r         */
  LBM_BC_BUFGET_I8        = 0x79,
  LBM_BC_BUFGET_U16       = 0x7A,
  LBM_BC_BUFGET_I16       = 0x7B,
  LBM_BC_BUFSET_8         = 0x7C, /* [u8 c, u8 argc] a i v -> t       */
  LBM_BC_BUFSET_16        = 0x7D,
  LBM_BC_BUFGET_F32       = 0x7E,
  LBM_BC_BUFSET_F32       = 0x7F,

  LBM_BC_NUM_OPCODES
} lbm_bc_op_t;

/* Longest instruction (opcode + operands) in bytes. */
#define LBM_BC_MAX_INSTR_LEN     6

/* Total instruction length in bytes (opcode + operands), or 0 for an
 * undefined opcode. Used by the VM, the compiler and disassemblers. */
static inline unsigned int lbm_bc_instr_len(uint8_t op) {
  switch (op) {
  case LBM_BC_PUSH_NIL: case LBM_BC_PUSH_T: case LBM_BC_POP:
  case LBM_BC_DUP: case LBM_BC_RETURN:
  case LBM_BC_ADD: case LBM_BC_SUB: case LBM_BC_MUL: case LBM_BC_DIV:
  case LBM_BC_MOD: case LBM_BC_NUM_EQ: case LBM_BC_LT: case LBM_BC_GT:
  case LBM_BC_LE: case LBM_BC_GE: case LBM_BC_EQ: case LBM_BC_NOT:
  case LBM_BC_CAR: case LBM_BC_CDR: case LBM_BC_CONS:
  case LBM_BC_MADD: case LBM_BC_MSUB:
  case LBM_BC_SHL: case LBM_BC_SHR: case LBM_BC_BAND: case LBM_BC_BOR:
  case LBM_BC_BXOR: case LBM_BC_BNOT: case LBM_BC_TRAP_END:
  case LBM_BC_ATOMIC_BEGIN: case LBM_BC_ATOMIC_END:
    return 1;
  case LBM_BC_PUSH_I8: case LBM_BC_PUSH_CONST: case LBM_BC_SLIDE:
  case LBM_BC_GET_LOCAL: case LBM_BC_SET_LOCAL: case LBM_BC_TEE_LOCAL:
  case LBM_BC_GET_GLOBAL:
  case LBM_BC_SETQ_GLOBAL: case LBM_BC_DEFINE_GLOBAL:
  case LBM_BC_SETQ_GLOBAL_POP:
  case LBM_BC_ADD_I8: case LBM_BC_SUB_I8: case LBM_BC_MUL_I8:
  case LBM_BC_BAND_C: case LBM_BC_ADD_TO_LOCAL: case LBM_BC_MADD_LOCAL:
  case LBM_BC_FCOPY_LOCAL:
  case LBM_BC_CALL: case LBM_BC_TAIL_CALL:
    return 2;
  case LBM_BC_PUSH_CONST_W:
  case LBM_BC_JMP: case LBM_BC_JMP_NIL: case LBM_BC_JMP_NIL_KEEP:
  case LBM_BC_JMP_NNIL_KEEP: case LBM_BC_TRAP_BEGIN:
  case LBM_BC_JNLT: case LBM_BC_JNGT: case LBM_BC_JNLE:
  case LBM_BC_JNGE: case LBM_BC_JNEQ:
  case LBM_BC_CALL_FUND: case LBM_BC_CALL_EXT: case LBM_BC_CALL_APPFUN:
  case LBM_BC_CALL_GLOBAL: case LBM_BC_TAIL_CALL_GLOBAL:
  case LBM_BC_MOV_LOCAL: case LBM_BC_MOV_LC: case LBM_BC_MOV_LI:
  case LBM_BC_FBOX_LOCAL:
  case LBM_BC_PUSH_ADDI: case LBM_BC_PUSH_SUBI: case LBM_BC_PUSH_MULI:
  case LBM_BC_PUSH_MUL_LC: case LBM_BC_PUSH_SUB_LC: case LBM_BC_MADD_LC:
  case LBM_BC_PUSH_ADD_LL: case LBM_BC_PUSH_SUB_LL:
  case LBM_BC_PUSH_SHLI: case LBM_BC_PUSH_SHRI:
  case LBM_BC_BUFGET_U8: case LBM_BC_BUFGET_I8: case LBM_BC_BUFGET_U16:
  case LBM_BC_BUFGET_I16: case LBM_BC_BUFSET_8: case LBM_BC_BUFSET_16:
  case LBM_BC_BUFGET_F32: case LBM_BC_BUFSET_F32:
    return 3;
  case LBM_BC_ADDI_LOCAL: case LBM_BC_SUBI_LOCAL:
  case LBM_BC_ADD_LLL: case LBM_BC_SUB_LLL:
  case LBM_BC_ADD_LLC: case LBM_BC_SUB_LCL:
  case LBM_BC_PUSH_MADD_LLL: case LBM_BC_FMA_LC_LOCAL:
  case LBM_BC_JMP_LOCAL_NIL: case LBM_BC_JMP_LOCAL_NNIL:
  case LBM_BC_BUFGET_U8_I: case LBM_BC_BUFGET_U16_I:
  case LBM_BC_BUFGET_I16_I: case LBM_BC_BUFGET_F32_I:
  case LBM_BC_BUFSET_8_I: case LBM_BC_BUFSET_16_I: case LBM_BC_BUFSET_F32_I:
    return 4;
  case LBM_BC_JNLT_LI: case LBM_BC_JNGT_LI: case LBM_BC_JNLE_LI:
  case LBM_BC_JNGE_LI: case LBM_BC_JNEQ_LI:
  case LBM_BC_JNLT_LL: case LBM_BC_JNGT_LL: case LBM_BC_JNLE_LL:
  case LBM_BC_JNGE_LL: case LBM_BC_JNEQ_LL:
  case LBM_BC_JNLT_LC: case LBM_BC_JNGT_LC: case LBM_BC_JNLE_LC:
  case LBM_BC_JNGE_LC:
  case LBM_BC_MADD_LLL:
    return 5;
  case LBM_BC_UNCONS_JMP:
  case LBM_BC_LINCOMB_LCLC:
  case LBM_BC_ADDI_JLT_LL: case LBM_BC_ADDI_JLE_LL:
  case LBM_BC_ADDI_JLT_LI: case LBM_BC_ADDI_JLT_LC:
  case LBM_BC_ADD_JLT_LLL:
    return 6;
  default:
    return 0;
  }
}

#endif
