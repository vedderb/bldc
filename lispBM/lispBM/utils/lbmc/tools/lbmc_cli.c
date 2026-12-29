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
  lbmc command line tool and test front end.

  Reads a LispBM source file with a small standalone s-expression
  parser (no LispBM runtime involved) and writes the program back out
  with every compilable function definition replaced by

      (define name (bytecode [ ...code bytes... ] [| ...constants... |] 0))

  Forms that are not compiled are copied verbatim from the source.

  Usage: lbmc [-d] [-v] [-e ext-name]... input.lisp > output.lisp
         lbmc [-d] [-v] [-e ext-name]... -o base [-i import-path] [-s sym] input.lisp
    -d          disassemble compiled functions to stderr
    -e name     treat name as a C extension (CALL_EXT)
    -v          report why forms were not compiled (stderr)
    -o base     split output: base.lisp (Lisp) + base.lbc (binary code).
                The Lisp file imports the binary and refers to chunks in it:
                  (import "base.lbc" 'base-bc)
                  (define f (bytecode base-bc [| consts |] offset))
    -i path     path used in the import form (default: base.lbc)
    -s sym      symbol the binary is bound to (default: <basename>-bc)
    -t bytes    in split mode, keep functions whose code is at most this
                many bytes inline as (bytecode [...] ...) calls
                (default 0: everything goes to the .lbc file)

  The parser handles the subset needed for testing: lists, {} blocks,
  quote ('), strings, numbers, symbols, byte-array literals [...] and
  ; comments. A form with quasiquotation (` , ,@) is read but not
  compiled, as VESC Tool does. Anything else is a parse error.
*/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include "lbmc.h"
#include "lbm_bc_format.h"

/* ------------------------------------------------------------------ */
/* AST                                                                */

typedef struct node_s {
  lbmc_kind_t     kind;
  const char     *src;      /* source slice, for verbatim printing */
  size_t          src_len;
  const char     *name;     /* symbols */
  size_t          name_len;
  lbmc_number_t   num;
  struct node_s **elems;    /* lists */
  size_t          nelems;
  unsigned int    line;
  unsigned int    col;
} node_t;

typedef struct {
  const char *text;
  size_t      len;
  size_t      pos;
  unsigned int line;
  unsigned int col;
  const char *err;
  unsigned int err_line;   /* position the error refers to */
  unsigned int err_col;
  const struct node_s *quasi; /* first quasiquotation in the form being read */
} parser_t;

static char *lower_copy(const char *s, size_t len) {
  char *b = (char*)malloc(len + 1);
  if (!b) { fprintf(stderr, "out of memory\n"); exit(1); }
  for (size_t i = 0; i < len; i ++) {
    char ch = s[i];
    b[i] = (ch >= 'A' && ch <= 'Z') ? (char)(ch + 32) : ch;
  }
  b[len] = 0;
  return b;
}

static node_t *new_node(lbmc_kind_t k) {
  node_t *n = (node_t*)calloc(1, sizeof(node_t));
  if (!n) { fprintf(stderr, "out of memory\n"); exit(1); }
  n->kind = k;
  return n;
}

static void add_elem(node_t *l, node_t *e) {
  l->elems = (node_t**)realloc(l->elems, (l->nelems + 1) * sizeof(node_t*));
  if (!l->elems) { fprintf(stderr, "out of memory\n"); exit(1); }
  l->elems[l->nelems++] = e;
}

static int peek(parser_t *p) { return p->pos < p->len ? (unsigned char)p->text[p->pos] : -1; }

static void adv(parser_t *p) {
  if (p->text[p->pos] == '\n') { p->line ++; p->col = 1; } else p->col ++;
  p->pos ++;
}

static void skip_ws(parser_t *p) {
  for (;;) {
    int ch = peek(p);
    if (ch == ';') { while (peek(p) != -1 && peek(p) != '\n') adv(p); }
    else if (ch == ' ' || ch == '\t' || ch == '\n' || ch == '\r') adv(p);
    else return;
  }
}

static bool is_delim(int ch) {
  return ch == -1 || ch == ' ' || ch == '\t' || ch == '\n' || ch == '\r' ||
         ch == '(' || ch == ')' || ch == '{' || ch == '}' || ch == '[' ||
         ch == ']' || ch == ';' || ch == '"' || ch == '\'';
}

static node_t *parse(parser_t *p);

static node_t *parse_seq(parser_t *p, const char *head) {
  node_t *l = new_node(LBMC_NODE_LIST);
  size_t start = p->pos;
  l->line = p->line; l->col = p->col;
  adv(p); /* opening bracket */
  if (head) {
    node_t *h = new_node(LBMC_NODE_SYMBOL);
    h->name = head; h->name_len = strlen(head);
    h->src = head; h->src_len = h->name_len;
    add_elem(l, h);
  }
  for (;;) {
    skip_ws(p);
    int ch = peek(p);
    if (ch == -1) {
      p->err = "unterminated list (opened here)";
      p->err_line = l->line; p->err_col = l->col;
      return NULL;
    }
    /* As in the LispBM reader, ')' and '}' are the same token: either
       closes a list opened with '(' or '{'. */
    if (ch == ')' || ch == '}') { adv(p); break; }
    node_t *e = parse(p);
    if (!e) return NULL;
    add_elem(l, e);
  }
  l->src = p->text + start;
  l->src_len = p->pos - start;
  return l;
}

static node_t *parse(parser_t *p) {
  skip_ws(p);
  int ch = peek(p);
  size_t start = p->pos;
  unsigned int line = p->line, col = p->col;
  node_t *n = NULL;
  if (ch == -1) { p->err = "unexpected end of input"; return NULL; }
  if (ch == '(') n = parse_seq(p, NULL);
  else if (ch == '{') n = parse_seq(p, "progn");
  else if (ch == '\'' || ch == '`' || ch == ',') {
    adv(p);
    if (ch == ',' && peek(p) == '@') adv(p);
    n = new_node(LBMC_NODE_LIST);
    /* lbmc does not expand quasiquotation as the reader does, so the
       form is only passed through. */
    if (ch != '\'' && !p->quasi) p->quasi = n;
    node_t *q = parse(p);
    if (!q) return NULL;
    node_t *h = new_node(LBMC_NODE_SYMBOL);
    h->name = "quote"; h->name_len = 5; h->src = "quote"; h->src_len = 5;
    add_elem(n, h);
    add_elem(n, q);
  } else if (ch == '"') {
    adv(p);
    while (peek(p) != -1 && peek(p) != '"') {
      if (peek(p) == '\\') adv(p);
      if (peek(p) != -1) adv(p);
    }
    if (peek(p) != '"') { p->err = "unterminated string"; return NULL; }
    adv(p);
    n = new_node(LBMC_NODE_STRING);
  } else if (ch == '[') {
    /* byte array or [| lisp array |] literal: kept verbatim */
    int depth = 0;
    do {
      int c = peek(p);
      if (c == '"') {
        adv(p);
        while (peek(p) != -1 && peek(p) != '"') {
          if (peek(p) == '\\') adv(p);
          if (peek(p) != -1) adv(p);
        }
        if (peek(p) != '"') { p->err = "unterminated string"; return NULL; }
        adv(p);
      } else if (c == ';') {
        while (peek(p) != -1 && peek(p) != '\n') adv(p);
      } else if (c == '\\' && p->pos + 2 < p->len && p->text[p->pos + 1] == '#') {
        adv(p); adv(p);
        if (peek(p) == '\\' && p->pos + 1 < p->len) adv(p);
        if (peek(p) != -1) adv(p);
      } else {
        if (c == '[') depth ++;
        if (c == ']') depth --;
        adv(p);
      }
    } while (depth > 0 && peek(p) != -1);
    if (depth) { p->err = "unterminated array"; return NULL; }
    n = new_node(LBMC_NODE_OTHER);
  } else if (ch == '\\' && p->pos + 2 < p->len && p->text[p->pos + 1] == '#') {
    /* character literal: \#c or \#\<escape>. Its value is a byte
       (character), the same as a number with the b suffix. */
    adv(p); adv(p);
    unsigned int val;
    if (peek(p) == '\\') {
      adv(p);
      int e = peek(p);
      switch (e) {
      case '0':  val = 0;    break;
      case 'a':  val = '\a'; break;
      case 'b':  val = '\b'; break;
      case 't':  val = '\t'; break;
      case 'n':  val = '\n'; break;
      case 'v':  val = '\v'; break;
      case 'f':  val = '\f'; break;
      case 'r':  val = '\r'; break;
      case 'e':  val = 27;   break;
      case 's':  val = 32;   break;
      case '"':  val = '"';  break;
      case '\\': val = '\\'; break;
      case 'd':  val = 127;  break;
      default: p->err = "unknown character escape"; return NULL;
      }
    } else {
      val = (unsigned int)peek(p);
    }
    adv(p);
    n = new_node(LBMC_NODE_NUMBER);
    n->num.type = LBMC_NUM_BYTE;
    n->num.v.u = val;
  } else if (ch == ')' || ch == '}' || ch == ']') {
    p->err = "unexpected closing bracket";
    return NULL;
  } else {
    while (!is_delim(peek(p))) adv(p);
    const char *s = p->text + start;
    size_t len = p->pos - start;
    lbmc_number_t num;
    size_t num_len = lbmc_parse_number(s, len, &num);
    if (num_len) {
      /* The reader reads the rest of the token as a token of its own */
      p->col -= (unsigned int)(len - num_len);
      p->pos = start + num_len;
      n = new_node(LBMC_NODE_NUMBER);
      n->num = num;
    } else if ((s[0] >= '0' && s[0] <= '9') ||
               (s[0] == '-' && len > 1 && ((s[1] >= '0' && s[1] <= '9') || s[1] == '.'))) {
      p->err = "invalid number literal";
      return NULL;
    } else {
      n = new_node(LBMC_NODE_SYMBOL);
      bool has_upper = false;
      for (size_t i = 0; i < len; i ++) {
        if (s[i] >= 'A' && s[i] <= 'Z') { has_upper = true; break; }
      }
      n->name = has_upper ? lower_copy(s, len) : s;
      n->name_len = len;
    }
  }
  if (!n) return NULL;
  if (!n->src) { n->src = p->text + start; n->src_len = p->pos - start; }
  n->line = line; n->col = col;
  return n;
}

/* ------------------------------------------------------------------ */
/* lbmc AST API                                                       */

typedef struct {
  const char **exts;  size_t nexts;
  const char **macros; size_t nmacros;
} fe_t;

static lbmc_kind_t fe_kind(void *fe, lbmc_node n) { (void)fe; return ((const node_t*)n)->kind; }

static bool fe_list_begin(void *fe, lbmc_node n, lbmc_iter_t *it) {
  (void)fe;
  const node_t *l = (const node_t*)n;
  if (l->kind != LBMC_NODE_LIST) return false;
  it->s[0] = (uintptr_t)l;
  it->s[1] = 0;
  return true;
}

static bool fe_list_next(void *fe, lbmc_iter_t *it, lbmc_node *out) {
  (void)fe;
  const node_t *l = (const node_t*)it->s[0];
  if (it->s[1] >= l->nelems) return false;
  *out = l->elems[it->s[1]++];
  return true;
}

static const char *fe_symbol_name(void *fe, lbmc_node n, size_t *len) {
  (void)fe;
  *len = ((const node_t*)n)->name_len;
  return ((const node_t*)n)->name;
}

static bool fe_number(void *fe, lbmc_node n, lbmc_number_t *out) {
  (void)fe;
  *out = ((const node_t*)n)->num;
  return true;
}

static bool fe_location(void *fe, lbmc_node n, uint32_t *line, uint32_t *col) {
  (void)fe;
  *line = ((const node_t*)n)->line;
  *col = ((const node_t*)n)->col;
  return true;
}

static bool in_list(const char **names, size_t n, const char *s, size_t len) {
  for (size_t i = 0; i < n; i ++) {
    if (strlen(names[i]) == len && memcmp(names[i], s, len) == 0) return true;
  }
  return false;
}

static lbmc_sym_class_t fe_classify(void *fev, const char *name, size_t len) {
  fe_t *fe = (fe_t*)fev;
  if (in_list(fe->exts, fe->nexts, name, len)) return LBMC_SYM_EXTENSION;
  if (in_list(fe->macros, fe->nmacros, name, len)) return LBMC_SYM_MACRO;
  return LBMC_SYM_UNKNOWN;
}

/* ------------------------------------------------------------------ */
/* Text sink                                                          */

typedef struct {
  FILE   *out;
  FILE   *lbc;       /* split mode: binary code file, else NULL */
  size_t  inline_max; /* split mode: inline chunks up to this size */
  size_t  lbc_pos;
  const char *code_sym;
  char   *consts;    /* constant text, accumulated */
  size_t  clen, ccap;
  char    name[257];
  bool    disasm;
  bool    verbose;
} sink_t;

static bool cappend(sink_t *s, const char *str, size_t len) {
  if (s->clen + len + 2 > s->ccap) {
    size_t nc = (s->ccap ? s->ccap * 2 : 256) + len;
    char *b = (char*)realloc(s->consts, nc);
    if (!b) return false;
    s->consts = b;
    s->ccap = nc;
  }
  memcpy(s->consts + s->clen, str, len);
  s->clen += len;
  s->consts[s->clen++] = ' ';
  return true;
}

static bool sk_begin(void *o, const char *name, size_t len) {
  sink_t *s = (sink_t*)o;
  if (len >= sizeof(s->name)) return false;
  memcpy(s->name, name, len);
  s->name[len] = 0;
  s->clen = 0;
  return true;
}

/* Format a float for the LispBM reader (tok_double accepts plain decimal
   or e<digits>/e-<digits> without '+' and up to 127 chars). sig significant
   digits (9 for f32, 17 for f64) round-trip exactly. */
static bool fmt_real(char *buf, size_t n, double v, int sig, const char *suffix) {
  if (isnan(v)) return false;
  if (isinf(v)) {
    snprintf(buf, n, "%s1.0e%s%s", signbit(v) ? "-" : "",
             sig <= 9 ? "40" : "400", suffix);
    return true;
  }
  if (v == 0.0) {
    snprintf(buf, n, "%s0.0%s", signbit(v) ? "-" : "", suffix);
    return true;
  }
  int e = (int)floor(log10(fabs(v)));
  if (e >= -4 && e < 15) {
    int prec = sig - 1 - e;
    if (prec < 1) prec = 1;
    snprintf(buf, n, "%.*f%s", prec, v, suffix);
    return true;
  }
  char tmp[64];
  snprintf(tmp, sizeof(tmp), "%.*e", sig - 1, v);
  char *plus = strstr(tmp, "e+");
  if (plus) memmove(plus + 1, plus + 2, strlen(plus + 2) + 1);
  snprintf(buf, n, "%s%s", tmp, suffix);
  return true;
}

static bool sk_number(void *o, const lbmc_number_t *v) {
  char buf[400];
  switch (v->type) {
  case LBMC_NUM_BYTE: snprintf(buf, sizeof(buf), "%llub", (unsigned long long)v->v.u); break;
  case LBMC_NUM_I:    snprintf(buf, sizeof(buf), "%lld", (long long)v->v.i); break;
  case LBMC_NUM_U:    snprintf(buf, sizeof(buf), "%lluu", (unsigned long long)v->v.u); break;
  case LBMC_NUM_I32:  snprintf(buf, sizeof(buf), "%lldi32", (long long)v->v.i); break;
  case LBMC_NUM_U32:  snprintf(buf, sizeof(buf), "%lluu32", (unsigned long long)v->v.u); break;
  case LBMC_NUM_I64:  snprintf(buf, sizeof(buf), "%lldi64", (long long)v->v.i); break;
  case LBMC_NUM_U64:  snprintf(buf, sizeof(buf), "%lluu64", (unsigned long long)v->v.u); break;
  case LBMC_NUM_F32:  if (!fmt_real(buf, sizeof(buf), (double)v->v.f, 9, "f32")) return false; break;
  case LBMC_NUM_F64:  if (!fmt_real(buf, sizeof(buf), v->v.d, 17, "f64")) return false; break;
  }
  return cappend((sink_t*)o, buf, strlen(buf));
}

static bool sk_symbol(void *o, const char *name, size_t len) {
  return cappend((sink_t*)o, name, len);
}

static bool sk_datum(void *o, lbmc_node d) {
  const node_t *n = (const node_t*)d;
  return cappend((sink_t*)o, n->src, n->src_len);
}

static bool sk_list_begin(void *o) { return cappend((sink_t*)o, "(", 1); }
static bool sk_list_end(void *o)   { return cappend((sink_t*)o, ")", 1); }

static void print_consts(sink_t *s) {
  if (s->clen == 0) fprintf(s->out, "nil");
  else fprintf(s->out, "[| %.*s|]", (int)s->clen, s->consts);
}

static bool sk_end(void *o, const uint8_t *code, size_t len) {
  sink_t *s = (sink_t*)o;
  if (s->lbc && len > s->inline_max) {
    /* The chunk is a slice of the imported array. When the array is
       constant, the bytecode object borrows its code from it. */
    size_t offset = s->lbc_pos;
    if (fwrite(code, 1, len, s->lbc) != len) return false;
    s->lbc_pos += len;
    fprintf(s->out, "(define %s (bytecode %s ", s->name, s->code_sym);
    print_consts(s);
    fprintf(s->out, " %lu))\n", (unsigned long)offset);
  } else {
    fprintf(s->out, "(define %s (bytecode [", s->name);
    for (size_t i = 0; i < len; i ++) fprintf(s->out, i ? " %u" : "%u", code[i]);
    fprintf(s->out, "] ");
    print_consts(s);
    fprintf(s->out, " 0))\n"); /* offset 0: same shape as .lbc slices */
  }
  if (s->disasm) {
    char buf[16384];
    lbmc_disassemble(code, len, buf, sizeof(buf));
    fprintf(stderr, "; ---- %s ----\n%s", s->name, buf);
    if (s->clen) fprintf(stderr, "; consts: %.*s\n", (int)s->clen, s->consts);
  }
  return true;
}

static bool sk_passthrough(void *o, lbmc_node form, lbmc_reason_t why, lbmc_node at) {
  sink_t *s = (sink_t*)o;
  const node_t *f = (const node_t*)form;
  const node_t *a = (const node_t*)at;
  fprintf(s->out, "%.*s\n", (int)f->src_len, f->src);
  if (s->verbose && why != LBMC_NOT_A_FUNCTION) {
    fprintf(stderr, "line %u: not compiled: %s (at line %u col %u: %.*s)\n",
            f->line, lbmc_reason_str(why), a->line, a->col,
            (int)(a->src_len > 40 ? 40 : a->src_len), a->src);
  }
  return true;
}

/* A top-level (loopwhile-thd stk cnd body): its loop compiled as a function
   named after the line, spawned as the macro would spawn the closure. */
static lbmc_reason_t compile_thread(const lbmc_ast_api_t *api, fe_t *fe, const node_t *form,
                                    const lbmc_sink_t *sk, sink_t *sink, const lbmc_env_t *env) {
  if (form->kind != LBMC_NODE_LIST || form->nelems != 4 || form->elems[0]->kind != LBMC_NODE_SYMBOL ||
      form->elems[0]->name_len != 13 || memcmp(form->elems[0]->name, "loopwhile-thd", 13) != 0) {
    return LBMC_NOT_A_FUNCTION;
  }
  char name[32];
  int len = snprintf(name, sizeof(name), "loopwhile-thd-%u", form->line);
  lbmc_reason_t r = lbmc_compile_thread(api, fe, name, (size_t)len, form, sk, sink, env);
  if (r == LBMC_OK) {
    const node_t *stk = form->elems[1];
    fprintf(sink->out, "(spawn ");
    if (stk->kind == LBMC_NODE_LIST) {
      for (size_t i = 0; i < stk->nelems; i ++) {
        fprintf(sink->out, "%.*s ", (int)stk->elems[i]->src_len, stk->elems[i]->src);
      }
    } else if (!(stk->kind == LBMC_NODE_SYMBOL && stk->name_len == 3 &&
                 memcmp(stk->name, "nil", 3) == 0)) {
      fprintf(sink->out, "%.*s ", (int)stk->src_len, stk->src);
    }
    fprintf(sink->out, "%s)\n", name);
  }
  return r;
}

/* ------------------------------------------------------------------ */
/* Allocator                                                          */

static void *c_alloc(void *ctx, size_t n) { (void)ctx; return malloc(n); }
static void c_free(void *ctx, void *p) { (void)ctx; free(p); }

/* Record (define/def x (macro ...)) and (defmacro x ...) as macros. */
static void note_macros(fe_t *fe, const node_t *f) {
  if (f->kind != LBMC_NODE_LIST || f->nelems < 2) return;
  const node_t *h = f->elems[0];
  if (h->kind != LBMC_NODE_SYMBOL) return;
  if (h->name_len == 5 && memcmp(h->name, "progn", 5) == 0) {
    for (size_t i = 1; i < f->nelems; i ++) note_macros(fe, f->elems[i]);
    return;
  }
  if (f->nelems < 3 || f->elems[1]->kind != LBMC_NODE_SYMBOL) return;
  bool is_macro = false;
  if (h->name_len == 8 && memcmp(h->name, "defmacro", 8) == 0) is_macro = true;
  if (((h->name_len == 6 && memcmp(h->name, "define", 6) == 0) ||
       (h->name_len == 3 && memcmp(h->name, "def", 3) == 0)) &&
      f->elems[2]->kind == LBMC_NODE_LIST && f->elems[2]->nelems > 0) {
    const node_t *v = f->elems[2]->elems[0];
    if (v->kind == LBMC_NODE_SYMBOL && v->name_len == 5 && memcmp(v->name, "macro", 5) == 0)
      is_macro = true;
  }
  if (!is_macro) return;
  char *name = (char*)malloc(f->elems[1]->name_len + 1);
  if (!name) { fprintf(stderr, "out of memory\n"); exit(1); }
  memcpy(name, f->elems[1]->name, f->elems[1]->name_len);
  name[f->elems[1]->name_len] = 0;
  fe->macros = (const char**)realloc((void*)fe->macros, (fe->nmacros + 1) * sizeof(char*));
  if (!fe->macros) { fprintf(stderr, "out of memory\n"); exit(1); }
  fe->macros[fe->nmacros++] = name;
}

int main(int argc, char **argv) {
  fe_t fe = {0};
  sink_t sink;
  memset(&sink, 0, sizeof(sink));
  sink.out = stdout;
  const char *path = NULL;
  const char *base = NULL;
  const char *import_path = NULL;
  const char *code_sym = NULL;

  for (int i = 1; i < argc; i ++) {
    if (strcmp(argv[i], "-d") == 0) sink.disasm = true;
    else if (strcmp(argv[i], "-o") == 0 && i + 1 < argc) base = argv[++i];
    else if (strcmp(argv[i], "-i") == 0 && i + 1 < argc) import_path = argv[++i];
    else if (strcmp(argv[i], "-s") == 0 && i + 1 < argc) code_sym = argv[++i];
    else if (strcmp(argv[i], "-t") == 0 && i + 1 < argc) sink.inline_max = (size_t)strtoul(argv[++i], NULL, 10);
    else if (strcmp(argv[i], "-v") == 0) sink.verbose = true;
    else if (strcmp(argv[i], "-e") == 0 && i + 1 < argc) {
      const char *ext = argv[++i];
      fe.exts = (const char**)realloc((void*)fe.exts, (fe.nexts + 1) * sizeof(char*));
      if (!fe.exts) { fprintf(stderr, "out of memory\n"); return 1; }
      fe.exts[fe.nexts++] = lower_copy(ext, strlen(ext));
    } else path = argv[i];
  }
  if (!path) {
    fprintf(stderr, "usage: lbmc [-d] [-v] [-e ext-name]... [-o base [-i import-path] [-s sym] [-t bytes]] input.lisp\n");
    return 1;
  }

  FILE *f = fopen(path, "rb");
  if (!f) { perror(path); return 1; }
  size_t sz = 0, cap = 4096;
  char *text = (char*)malloc(cap);
  if (!text) { fprintf(stderr, "out of memory\n"); return 1; }
  for (;;) {
    if (sz + 1 >= cap) {
      cap *= 2;
      text = (char*)realloc(text, cap);
      if (!text) { fprintf(stderr, "out of memory\n"); return 1; }
    }
    size_t n = fread(text + sz, 1, cap - 1 - sz, f);
    sz += n;
    if (n == 0) break;
  }
  if (ferror(f)) { perror(path); return 1; }
  text[sz] = 0;
  fclose(f);

  /* Parse everything first: on a parse error no output is produced. */
  parser_t p = { text, sz, 0, 1, 1, NULL, 0, 0, NULL };
  node_t **forms = NULL;
  const node_t **quasi = NULL;
  size_t nforms = 0;
  for (;;) {
    skip_ws(&p);
    if (peek(&p) == -1) break;
    unsigned int fl = p.line, fc = p.col;
    p.quasi = NULL;
    node_t *form = parse(&p);
    if (!form) {
      if (!p.err_line) { p.err_line = p.line; p.err_col = p.col; }
      fprintf(stderr, "%s:%u:%u: parse error: %s (in the form starting at %u:%u)\n",
              path, p.err_line, p.err_col, p.err, fl, fc);
      return 1;
    }
    forms = (node_t**)realloc(forms, (nforms + 1) * sizeof(node_t*));
    quasi = (const node_t**)realloc(quasi, (nforms + 1) * sizeof(node_t*));
    if (!forms || !quasi) { fprintf(stderr, "out of memory\n"); return 1; }
    quasi[nforms] = p.quasi;
    forms[nforms++] = form;
  }

  char lisp_name[1024], lbc_name[1024], sym_buf[256];
  if (base) {
    snprintf(lisp_name, sizeof(lisp_name), "%s.lisp", base);
    snprintf(lbc_name, sizeof(lbc_name), "%s.lbc", base);
    if (!import_path) import_path = lbc_name;
    if (!code_sym) {
      /* <basename>-bc, with characters that are awkward in symbols replaced */
      const char *bn = strrchr(base, '/');
      bn = bn ? bn + 1 : base;
      size_t j = 0;
      for (; bn[j] && j < sizeof(sym_buf) - 4; j ++) {
        char ch = bn[j];
        sym_buf[j] = (ch == '.' || ch == ' ') ? '-' : ch;
      }
      strcpy(sym_buf + j, "-bc");
      code_sym = sym_buf;
    }
    sink.out = fopen(lisp_name, "w");
    sink.lbc = fopen(lbc_name, "wb");
    if (!sink.out || !sink.lbc) { perror(base); return 1; }
    const unsigned char fhdr[4] = { 'L', 'B', 'C', LBM_BC_FORMAT_VERSION };
    fwrite(fhdr, 1, sizeof(fhdr), sink.lbc);
    sink.lbc_pos = sizeof(fhdr);
    sink.code_sym = code_sym;
    fprintf(sink.out, "(import \"%s\" '%s)\n", import_path, code_sym);
  }

  lbmc_ast_api_t api = {
    fe_kind, fe_list_begin, fe_list_next, fe_symbol_name, fe_number,
    fe_location, fe_classify
  };
  lbmc_sink_t sk = { sk_begin, sk_number, sk_symbol, sk_datum, sk_end, sk_passthrough,
                     sk_list_begin, sk_list_end };
  lbmc_env_t env = { c_alloc, c_free, NULL, 200 };

  for (size_t fi = 0; fi < nforms; fi ++) note_macros(&fe, forms[fi]);

  unsigned int compiled = 0, total = 0;
  for (size_t fi = 0; fi < nforms; fi ++) {
    node_t *form = forms[fi];
    if (quasi[fi]) {
      sk_passthrough(&sink, form, LBMC_UNSUPPORTED_FORM, (lbmc_node)quasi[fi]);
      continue;
    }
    lbmc_reason_t r = compile_thread(&api, &fe, form, &sk, &sink, &env);
    if (r == LBMC_NOT_A_FUNCTION) r = lbmc_compile_toplevel(&api, &fe, form, &sk, &sink, &env);
    if (r == LBMC_OK) compiled ++;
    else if (r == LBMC_NO_MEMORY || r == LBMC_SINK_ERROR) {
      fprintf(stderr, "error: %s\n", lbmc_reason_str(r));
      if (base) {   /* do not leave half written output behind */
        fclose(sink.out);
        fclose(sink.lbc);
        remove(lisp_name);
        remove(lbc_name);
      }
      return 1;
    }
    if (r != LBMC_NOT_A_FUNCTION) total ++;
  }
  fprintf(stderr, "lbmc: compiled %u of %u function definitions\n", compiled, total);
  if (base) {
    fclose(sink.out);
    fclose(sink.lbc);
    fprintf(stderr, "lbmc: wrote %s and %s (%lu bytes of code)\n", lisp_name, lbc_name,
            (unsigned long)sink.lbc_pos);
  }
  return 0;
}
