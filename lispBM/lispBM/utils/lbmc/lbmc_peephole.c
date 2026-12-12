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

/* Table driven peephole optimizer. The rules are in lbmc_rules.c. */

#include <string.h>
#include "lbmc_internal.h"
#include "lbm_bc_format.h"

static bool match_opd(const lbmc_opd_t *p, int32_t v, int32_t vars[], bool bound[]) {
  switch (p->kind) {
  case LBMC_OPD_VAR:
    if (bound[p->val]) return vars[p->val] == v;
    vars[p->val] = v;
    bound[p->val] = true;
    return true;
  case LBMC_OPD_LIT:
    return v == p->val;
  default:
    return true;
  }
}

static bool match_rule(const lbmc_rule_t *r, const lbmc_ir_t *ir, unsigned int n,
                       unsigned int i, int32_t vars[]) {
  bool bound[LBMC_MAX_VARS] = {false};
  if (i + r->npat > n) return false;
  for (unsigned int j = 0; j < r->npat; j ++) {
    const lbmc_pinstr_t *p = &r->pat[j];
    const lbmc_ir_t *x = &ir[i + j];
    if (x->op != p->op) return false;   /* labels never match a rule op */
    if (!match_opd(&p->a, x->a, vars, bound) ||
        !match_opd(&p->b, x->b, vars, bound) ||
        !match_opd(&p->c, x->c, vars, bound) ||
        !match_opd(&p->d, x->d, vars, bound) ||
        !match_opd(&p->e, x->e, vars, bound)) return false;
  }
  return r->guard ? r->guard(vars) : true;
}

static int32_t build_opd(const lbmc_opd_t *p, const int32_t vars[]) {
  switch (p->kind) {
  case LBMC_OPD_VAR: return vars[p->val];
  case LBMC_OPD_LIT: return p->val;
  default:           return 0;
  }
}

unsigned int lbmc_peephole(lbmc_ir_t *ir, unsigned int n) {
  unsigned int i = 0;
  while (i < n) {
    bool applied = false;
    for (unsigned int k = 0; k < lbmc_num_rules; k ++) {
      const lbmc_rule_t *r = &lbmc_rules[k];
      int32_t vars[LBMC_MAX_VARS] = {0};
      if (r->nrep >= r->npat || !match_rule(r, ir, n, i, vars)) continue;
      lbmc_ir_t rep[LBMC_MAX_PATTERN];
      for (unsigned int j = 0; j < r->nrep; j ++) {
        rep[j].op = r->rep[j].op;
        rep[j].a = build_opd(&r->rep[j].a, vars);
        rep[j].b = build_opd(&r->rep[j].b, vars);
        rep[j].c = build_opd(&r->rep[j].c, vars);
        rep[j].d = build_opd(&r->rep[j].d, vars);
        rep[j].e = build_opd(&r->rep[j].e, vars);
      }
      memmove(&ir[i + r->nrep], &ir[i + r->npat], (n - i - r->npat) * sizeof(lbmc_ir_t));
      memcpy(&ir[i], rep, r->nrep * sizeof(lbmc_ir_t));
      n -= r->npat - r->nrep;
      /* Step back so that patterns overlapping the rewrite are found. */
      i = (i >= LBMC_MAX_PATTERN - 1) ? i - (LBMC_MAX_PATTERN - 1) : 0;
      applied = true;
      break;
    }
    if (!applied) i ++;
  }
  /* Post-pass: fold remaining SET_LOCAL s; GET_LOCAL s -> TEE_LOCAL s
     only after all multi-instruction GET_LOCAL fusions have already run. */
  unsigned int out = 0;
  for (unsigned int j = 0; j < n; j ++) {
    if (j + 1 < n &&
        ir[j].op == LBM_BC_SET_LOCAL &&
        ir[j + 1].op == LBM_BC_GET_LOCAL &&
        ir[j].a == ir[j + 1].a) {
      ir[out] = ir[j];
      ir[out].op = LBM_BC_TEE_LOCAL;
      out ++;
      j ++;
    } else {
      ir[out++] = ir[j];
    }
  }
  return out;
}
