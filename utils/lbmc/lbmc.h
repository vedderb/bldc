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

/** \file lbmc.h
 *
 * lbmc: LispBM bytecode compiler library.
 *
 * Pure C99, no dependency on the LispBM runtime (heap, lbm_memory,
 * symbol table). The program is read through an AST traversal API
 * (lbmc_ast_api_t) and the result is delivered through an output sink
 * (lbmc_sink_t). Front ends can be a LispBM heap (on-device
 * compilation), a host-side parser, a bison/yacc AST, ...
 *
 * Unit of compilation: one top-level form. Function definitions
 *
 *     (defun name (params) body)
 *     (defunret name (params) body)
 *     (define name (lambda (params) body))
 *
 * are compiled if their body only uses supported constructs. Everything
 * else is handed back unchanged through sink->passthrough together with
 * a reason, and stays interpreted.
 */

#ifndef LBMC_H_
#define LBMC_H_

#include <stdint.h>
#include <stddef.h>
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

/* ------------------------------------------------------------------ */
/* AST traversal API                                                  */

typedef const void *lbmc_node;                   /* owned by the front end */
typedef struct { uintptr_t s[2]; } lbmc_iter_t;  /* front-end defined use  */

typedef enum {
  LBMC_NODE_LIST,     /* proper list, including the empty list          */
  LBMC_NODE_SYMBOL,
  LBMC_NODE_NUMBER,
  LBMC_NODE_STRING,
  LBMC_NODE_OTHER     /* arrays and other self-evaluating literals      */
} lbmc_kind_t;

typedef enum {
  LBMC_NUM_BYTE,      /* 'b' suffix */
  LBMC_NUM_I,         /* default integer */
  LBMC_NUM_U,
  LBMC_NUM_I32,
  LBMC_NUM_U32,
  LBMC_NUM_I64,
  LBMC_NUM_U64,
  LBMC_NUM_F32,       /* default float */
  LBMC_NUM_F64
} lbmc_num_type_t;

typedef struct {
  lbmc_num_type_t type;
  union { int64_t i; uint64_t u; float f; double d; } v;
} lbmc_number_t;

/* Classification of a non-built-in symbol, answered by the front end. */
typedef enum {
  LBMC_SYM_UNKNOWN,   /* compiled as a global (looked up at run time)   */
  LBMC_SYM_EXTENSION, /* C extension: called with CALL_EXT              */
  LBMC_SYM_MACRO      /* user macro: the form is not compiled           */
} lbmc_sym_class_t;

typedef struct {
  lbmc_kind_t (*kind)(void *fe, lbmc_node n);
  /* Start iterating over the elements of a list. False if n is not a
     proper list. */
  bool (*list_begin)(void *fe, lbmc_node n, lbmc_iter_t *it);
  /* Next element. False at the end of the list. */
  bool (*list_next)(void *fe, lbmc_iter_t *it, lbmc_node *out);
  /* Name of a symbol node (not necessarily 0-terminated). */
  const char *(*symbol_name)(void *fe, lbmc_node n, size_t *len);
  bool (*number)(void *fe, lbmc_node n, lbmc_number_t *out);

  /* Optional (may be NULL). */
  bool (*location)(void *fe, lbmc_node n, uint32_t *line, uint32_t *col);
  lbmc_sym_class_t (*classify_symbol)(void *fe, const char *name, size_t len);
} lbmc_ast_api_t;

/* ------------------------------------------------------------------ */
/* Output sink                                                        */

typedef enum {
  LBMC_OK = 0,
  LBMC_NOT_A_FUNCTION,      /* top-level form is not a function definition */
  LBMC_UNSUPPORTED_FORM,    /* special form not supported by the compiler  */
  LBMC_CLOSURE,             /* lambda inside the body (not in v1)          */
  LBMC_MACRO,               /* use of a user macro or non-core macro       */
  LBMC_ENV_DEPENDENT,       /* eval/setvar/rest-args need a local env      */
  LBMC_ESCAPING_BREAK,      /* break/return used other than as a call      */
  LBMC_HYGIENE,             /* reference to a name bound by a core macro   */
  LBMC_SYNTAX,              /* malformed form                              */
  LBMC_LIMIT,               /* too many locals/constants/args, code size   */
  LBMC_DEPTH,               /* nesting deeper than env->max_depth          */
  LBMC_UNVERIFIED,          /* output the VM's verifier would refuse       */
  LBMC_NO_MEMORY,
  LBMC_SINK_ERROR           /* the sink reported failure                   */
} lbmc_reason_t;

const char *lbmc_reason_str(lbmc_reason_t r);

/* All callbacks return false on failure (e.g. out of memory), which
 * aborts compilation with LBMC_SINK_ERROR. The sink is then responsible
 * for discarding a partially delivered function.
 *
 * Order for a compiled function:
 *   begin_function, const_* (in constant index order), end_function.
 */
typedef struct {
  bool (*begin_function)(void *out, const char *name, size_t len);
  bool (*const_number)(void *out, const lbmc_number_t *v);
  bool (*const_symbol)(void *out, const char *name, size_t len);
  /* Quoted data, strings and other literals: the sink serialises the
     node using its own knowledge of the AST. */
  bool (*const_datum)(void *out, lbmc_node datum);
  /* code holds the complete code bytearray: header + instructions. */
  bool (*end_function)(void *out, const uint8_t *code, size_t len);
  /* The form was not compiled. at is the offending sub-form (or form). */
  bool (*passthrough)(void *out, lbmc_node form, lbmc_reason_t why, lbmc_node at);
  /* A constant list: the const_* and nested lists delivered between
     list_begin and list_end are its elements. */
  bool (*list_begin)(void *out);
  bool (*list_end)(void *out);
} lbmc_sink_t;

/* ------------------------------------------------------------------ */
/* Resources                                                          */

typedef struct {
  void *(*alloc)(void *ctx, size_t n);
  void  (*free)(void *ctx, void *p);
  void  *ctx;
  unsigned int max_depth;   /* bound on expression nesting (C recursion) */
} lbmc_env_t;

/* ------------------------------------------------------------------ */
/* Entry points                                                       */

/* Compile one top-level form. Returns LBMC_OK if a function was
 * delivered to the sink, otherwise the reason it was passed through (or
 * LBMC_SINK_ERROR / LBMC_NO_MEMORY, in which case passthrough is not
 * called). Uses no global state. */
lbmc_reason_t lbmc_compile_toplevel(const lbmc_ast_api_t *ast, void *fe,
                                    lbmc_node form,
                                    const lbmc_sink_t *sink, void *out,
                                    const lbmc_env_t *env);

/* Compile a function given its parameter list and body directly (for
 * front ends that start from a function value rather than a definition
 * form, e.g. compiling an existing closure on the device). On failure
 * sink->passthrough is called with body as the form. */
lbmc_reason_t lbmc_compile_function(const lbmc_ast_api_t *ast, void *fe,
                                    const char *name, size_t name_len,
                                    lbmc_node params, lbmc_node body,
                                    const lbmc_sink_t *sink, void *out,
                                    const lbmc_env_t *env);

/* Compile the loop of a top-level (loopwhile-thd stk cnd body) as a
 * function of no arguments named name. The front end then writes
 * (spawn stk ... name), with the elements of stk when it is a list, in
 * place of the form. Returns LBMC_NOT_A_FUNCTION for any other form. */
lbmc_reason_t lbmc_compile_thread(const lbmc_ast_api_t *ast, void *fe,
                                  const char *name, size_t name_len, lbmc_node form,
                                  const lbmc_sink_t *sink, void *out,
                                  const lbmc_env_t *env);

/* LispBM number literal syntax: [-]digits[.digits][suffix], 0x hex,
 * suffixes b i u i32 u32 i64 u64 f32 f64. Shared by front ends so that
 * they classify literals exactly like the LispBM reader. Returns the
 * length of the number at the start of s, which the reader ends there
 * even when more of the token follows, or 0 when s does not start with
 * one or the reader would give a read error. */
size_t lbmc_parse_number(const char *s, size_t len, lbmc_number_t *out);

/* Disassemble a code bytearray (header + instructions) into buf.
 * Returns the number of characters written (excluding the 0). */
size_t lbmc_disassemble(const uint8_t *code, size_t len, char *buf, size_t buf_size);

/* Line by line disassembly with a small buffer: the header line, then
 * one instruction at pc (0 for the first). Each returns the number of
 * characters written, lbmc_disassemble_instr returns 0 after the last
 * instruction and sets *next to the following pc. */
size_t lbmc_disassemble_header(const uint8_t *code, size_t len, char *buf, size_t buf_size);
size_t lbmc_disassemble_instr(const uint8_t *code, size_t len, size_t pc,
                              char *buf, size_t buf_size, size_t *next);

#ifdef __cplusplus
}
#endif

#endif
