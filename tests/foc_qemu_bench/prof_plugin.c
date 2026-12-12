/*
 * QEMU TCG Profiler Plugin for ARM Cortex-M4F (STM32F405 @ 168 MHz)
 *
 * Measures per-benchmark-invocation:
 *  - Exact executed instruction count
 *  - Cortex-M4F cycle count (ARM Cortex-M4 TRM FPU/LSU/branch latencies)
 *  - STM32F405 ART Flash cache cycle count (warm 64x16B I-cache and cold flush)
 *  - Per-function hotspot breakdown (using nm symbol table)
 *  - Per-category instruction/cycle breakdown (VDIV, VSQRT, VFMA, VFP, MEM, BRANCH, etc.)
 *
 * Triggered by guest calls to bench_mark_start(uint32_t cfg_id) and bench_mark_end(uint32_t cfg_id).
 */

#include <qemu-plugin.h>
#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
#include <stdbool.h>
#include <string.h>
#include <ctype.h>

QEMU_PLUGIN_EXPORT int qemu_plugin_version = QEMU_PLUGIN_VERSION;

#define MAX_SYMS        8192
#define MAX_CFGS        64
#define ART_CACHE_LINES 64
#define FLASH_BASE      0x08000000U
#define FLASH_END       0x08100000U
#define FLASH_WS        5U

enum insn_cat {
    CAT_INT_ALU = 0,
    CAT_INT_DIV,
    CAT_MEM_INT,
    CAT_MEM_VFP,
    CAT_MEM_MULTI,
    CAT_VFP_ALU,
    CAT_VFMA,
    CAT_VDIV,
    CAT_VSQRT,
    CAT_BRANCH,
    CAT_CALL_RET,
    CAT_COUNT
};

static const char *cat_names[CAT_COUNT] = {
    "INT_ALU", "INT_DIV", "MEM_INT", "MEM_VFP", "MEM_MULTI",
    "VFP_ALU", "VFMA", "VDIV", "VSQRT", "BRANCH", "CALL_RET"
};

typedef struct {
    uint32_t addr;
    uint32_t size;
    char name[128];
} sym_t;

typedef struct {
    uint32_t vaddr;
    uint32_t end_vaddr;
    uint32_t n_insns;
    uint32_t base_cycles;
    bool ends_cond_branch;
    bool is_flash;
    int func_id;
    uint32_t cat_insns[CAT_COUNT];
    uint32_t cat_cycles[CAT_COUNT];
} tb_info_t;

typedef struct {
    uint32_t lines[ART_CACHE_LINES];
    uint64_t lru[ART_CACHE_LINES];
    uint64_t clock;
} art_cache_t;

typedef struct {
    uint64_t count;
    uint64_t sum_insns, min_insns, max_insns;
    uint64_t sum_m4, min_m4, max_m4;
    uint64_t sum_warm, min_warm, max_warm;
    uint64_t sum_cold, min_cold, max_cold;
    uint64_t sum_warm_misses, sum_cold_misses;
    uint64_t cat_insns[CAT_COUNT];
    uint64_t cat_cycles[CAT_COUNT];
    uint64_t func_cycles[MAX_SYMS];
    uint64_t func_insns[MAX_SYMS];
    uint64_t max_func_cycles[MAX_SYMS];
} cfg_stats_t;

static sym_t syms[MAX_SYMS];
static int n_syms = 0;

static uint32_t addr_mark_start = 0;
static uint32_t addr_mark_end = 0;
static struct qemu_plugin_register *reg_r0 = NULL;
static char out_path[512] = "";

static bool active = false;
static uint32_t cur_cfg = 0;
static uint32_t last_cfg = 0xFFFFFFFFU;
static uint32_t prev_tb_end = 0;
static bool prev_ends_cond_branch = false;

static uint64_t cur_insns = 0;
static uint64_t cur_m4 = 0;
static uint64_t cur_warm_ws = 0;
static uint64_t cur_cold_ws = 0;
static uint64_t cur_warm_misses = 0;
static uint64_t cur_cold_misses = 0;
static uint64_t cur_cat_insns[CAT_COUNT];
static uint64_t cur_cat_cycles[CAT_COUNT];
static uint64_t cur_func_cycles[MAX_SYMS];
static uint64_t cur_func_insns[MAX_SYMS];

static art_cache_t art_warm;
static art_cache_t art_cold;
static cfg_stats_t stats[MAX_CFGS];

static void art_reset(art_cache_t *c) {
    memset(c, 0, sizeof(*c));
    for (int i = 0; i < ART_CACHE_LINES; i++) {
        c->lines[i] = 0xFFFFFFFFU;
    }
}

static bool art_access(art_cache_t *c, uint32_t addr) {
    uint32_t line = addr >> 4;
    c->clock++;
    for (int i = 0; i < ART_CACHE_LINES; i++) {
        if (c->lines[i] == line) {
            c->lru[i] = c->clock;
            return true; /* hit */
        }
    }
    int victim = 0;
    uint64_t oldest = c->lru[0];
    for (int i = 1; i < ART_CACHE_LINES; i++) {
        if (c->lru[i] < oldest) {
            oldest = c->lru[i];
            victim = i;
        }
    }
    c->lines[victim] = line;
    c->lru[victim] = c->clock;
    return false; /* miss */
}

static int sym_cmp(const void *a, const void *b) {
    const sym_t *sa = (const sym_t *)a;
    const sym_t *sb = (const sym_t *)b;
    if (sa->addr < sb->addr) return -1;
    if (sa->addr > sb->addr) return 1;
    return 0;
}

static void load_syms(const char *path) {
    FILE *f = fopen(path, "r");
    if (!f) {
        fprintf(stderr, "[prof_plugin] Cannot open syms file: %s\n", path);
        return;
    }
    char line[512];
    while (fgets(line, sizeof(line), f) && n_syms < MAX_SYMS) {
        uint32_t addr = 0, size = 0;
        char type = 0;
        char name[128] = {0};
        if (sscanf(line, "%x %x %c %127s", &addr, &size, &type, name) == 4) {
            if (type == 't' || type == 'T' || type == 'w' || type == 'W') {
                addr &= ~1U; /* clear thumb bit */
                if (strcmp(name, "bench_mark_start") == 0) {
                    addr_mark_start = addr;
                } else if (strcmp(name, "bench_mark_end") == 0) {
                    addr_mark_end = addr;
                }
                syms[n_syms].addr = addr;
                syms[n_syms].size = size ? size : 4;
                strncpy(syms[n_syms].name, name, sizeof(syms[n_syms].name) - 1);
                n_syms++;
            }
        } else if (sscanf(line, "%x %c %127s", &addr, &type, name) == 3) {
            if (type == 't' || type == 'T' || type == 'w' || type == 'W') {
                addr &= ~1U;
                if (strcmp(name, "bench_mark_start") == 0) {
                    addr_mark_start = addr;
                } else if (strcmp(name, "bench_mark_end") == 0) {
                    addr_mark_end = addr;
                }
                syms[n_syms].addr = addr;
                syms[n_syms].size = 0;
                strncpy(syms[n_syms].name, name, sizeof(syms[n_syms].name) - 1);
                n_syms++;
            }
        }
    }
    fclose(f);
    qsort(syms, n_syms, sizeof(sym_t), sym_cmp);
    /* Fill zero sizes from next symbol */
    for (int i = 0; i < n_syms; i++) {
        if (syms[i].size == 0 && i + 1 < n_syms && syms[i + 1].addr > syms[i].addr) {
            syms[i].size = syms[i + 1].addr - syms[i].addr;
        }
    }
}

static int find_func(uint32_t addr) {
    int lo = 0, hi = n_syms - 1, best = -1;
    while (lo <= hi) {
        int mid = (lo + hi) / 2;
        if (syms[mid].addr <= addr) {
            best = mid;
            lo = mid + 1;
        } else {
            hi = mid - 1;
        }
    }
    if (best >= 0) {
        if (syms[best].size == 0 || addr < syms[best].addr + syms[best].size) {
            return best;
        }
    }
    return -1;
}

static int count_reg_words(const char *ops, bool *loads_pc) {
    const char *lb = strchr(ops, '{');
    const char *rb = lb ? strchr(lb, '}') : NULL;
    if (!lb || !rb) return 1;
    int words = 0;
    const char *p = lb + 1;
    while (p < rb) {
        while (p < rb && (*p == ' ' || *p == ',' || *p == '\t')) p++;
        if (p >= rb) break;
        if (strncmp(p, "pc", 2) == 0 && loads_pc) {
            *loads_pc = true;
        }
        /* Check for range like s16-s31 or d8-d15 */
        char prefix = *p;
        if ((prefix == 's' || prefix == 'd') && isdigit((unsigned char)p[1])) {
            int first = atoi(p + 1);
            const char *q = p + 1;
            while (q < rb && isdigit((unsigned char)*q)) q++;
            if (q < rb && *q == '-' && q + 2 < rb && q[1] == prefix && isdigit((unsigned char)q[2])) {
                int last = atoi(q + 2);
                int cnt = (last >= first) ? (last - first + 1) : 1;
                words += (prefix == 'd') ? (cnt * 2) : cnt;
                p = q + 2;
                while (p < rb && isdigit((unsigned char)*p)) p++;
                continue;
            } else {
                words += (prefix == 'd') ? 2 : 1;
                p = q;
                continue;
            }
        }
        words += 1;
        while (p < rb && *p != ',' && *p != '}') p++;
    }
    return words > 0 ? words : 1;
}

static bool is_cond_suffix(const char *s) {
    static const char *conds[] = {
        "eq", "ne", "cs", "hs", "cc", "lo", "mi", "pl",
        "vs", "vc", "hi", "ls", "ge", "lt", "gt", "le", NULL
    };
    for (int i = 0; conds[i]; i++) {
        if (strcmp(s, conds[i]) == 0) return true;
    }
    return false;
}

static void classify_insn(const char *disas, bool prev_was_ls,
                          enum insn_cat *cat_out, uint32_t *cyc_out,
                          bool *is_ls_out, bool *is_cond_br_out) {
    char mnem[32] = {0};
    const char *p = disas;
    while (*p && isspace((unsigned char)*p)) p++;
    int i = 0;
    while (*p && !isspace((unsigned char)*p) && i < 31) {
        mnem[i++] = (char)tolower((unsigned char)*p++);
    }
    mnem[i] = '\0';
    const char *ops = p;

    /* Strip .w / .n width qualifiers from mnemonic copy for matching */
    char base[32];
    strncpy(base, mnem, sizeof(base));
    base[31] = '\0';
    size_t blen = strlen(base);
    if (blen > 2 && (strcmp(base + blen - 2, ".w") == 0 || strcmp(base + blen - 2, ".n") == 0)) {
        base[blen - 2] = '\0';
        blen -= 2;
    }

    *is_ls_out = false;
    *is_cond_br_out = false;

    /* IT blocks: folded to 0 cycles on Cortex-M4 */
    if (base[0] == 'i' && base[1] == 't') {
        bool all_te = true;
        for (size_t k = 2; k < blen; k++) {
            if (base[k] != 't' && base[k] != 'e') all_te = false;
        }
        if (all_te && blen <= 5) {
            *cat_out = CAT_INT_ALU;
            *cyc_out = 0;
            return;
        }
    }

    /* VFP instructions */
    if (base[0] == 'v') {
        if (strncmp(base, "vdiv", 4) == 0) {
            *cat_out = CAT_VDIV;
            *cyc_out = 14;
            return;
        }
        if (strncmp(base, "vsqrt", 5) == 0) {
            *cat_out = CAT_VSQRT;
            *cyc_out = 14;
            return;
        }
        if (strncmp(base, "vfma", 4) == 0 || strncmp(base, "vfms", 4) == 0 ||
            strncmp(base, "vfnma", 5) == 0 || strncmp(base, "vfnms", 5) == 0 ||
            strncmp(base, "vmla", 4) == 0 || strncmp(base, "vmls", 4) == 0 ||
            strncmp(base, "vnmla", 5) == 0 || strncmp(base, "vnmls", 5) == 0) {
            *cat_out = CAT_VFMA;
            *cyc_out = 3;
            return;
        }
        if (strncmp(base, "vldr", 4) == 0 || strncmp(base, "vstr", 4) == 0) {
            *cat_out = CAT_MEM_VFP;
            *is_ls_out = true;
            /* Check if 64-bit d-register */
            const char *q = ops;
            while (*q && isspace((unsigned char)*q)) q++;
            if (*q == 'd') {
                *cyc_out = 3;
            } else {
                *cyc_out = prev_was_ls ? 1 : 2;
            }
            return;
        }
        if (strncmp(base, "vpush", 5) == 0 || strncmp(base, "vpop", 4) == 0 ||
            strncmp(base, "vldm", 4) == 0 || strncmp(base, "vstm", 4) == 0) {
            *cat_out = CAT_MEM_MULTI;
            int w = count_reg_words(ops, NULL);
            *cyc_out = 1 + (uint32_t)w;
            return;
        }
        *cat_out = CAT_VFP_ALU;
        *cyc_out = 1;
        return;
    }

    /* Calls and returns */
    if (strcmp(base, "bl") == 0 || strcmp(base, "blx") == 0 ||
        strcmp(base, "bx") == 0 || (strncmp(base, "bx", 2) == 0 && is_cond_suffix(base + 2))) {
        *cat_out = CAT_CALL_RET;
        *cyc_out = 3;
        return;
    }

    /* Table branches */
    if (strcmp(base, "tbb") == 0 || strcmp(base, "tbh") == 0) {
        *cat_out = CAT_BRANCH;
        *cyc_out = 4;
        return;
    }

    /* Branches */
    if (strcmp(base, "b") == 0) {
        *cat_out = CAT_BRANCH;
        *cyc_out = 3;
        return;
    }
    if (strcmp(base, "cbz") == 0 || strcmp(base, "cbnz") == 0 ||
        (base[0] == 'b' && blen == 3 && is_cond_suffix(base + 1))) {
        *cat_out = CAT_BRANCH;
        *cyc_out = 1; /* +2 added dynamically if taken */
        *is_cond_br_out = true;
        return;
    }

    /* Integer divide */
    if (strncmp(base, "sdiv", 4) == 0 || strncmp(base, "udiv", 4) == 0) {
        *cat_out = CAT_INT_DIV;
        *cyc_out = 7;
        return;
    }

    /* Multi-register load/store */
    if (strncmp(base, "push", 4) == 0 || strncmp(base, "pop", 3) == 0 ||
        strncmp(base, "ldm", 3) == 0 || strncmp(base, "stm", 3) == 0) {
        *cat_out = CAT_MEM_MULTI;
        bool loads_pc = false;
        int w = count_reg_words(ops, &loads_pc);
        *cyc_out = 1 + (uint32_t)w + (loads_pc ? 2U : 0U);
        return;
    }

    /* Doubleword load/store */
    if (strncmp(base, "ldrd", 4) == 0 || strncmp(base, "strd", 4) == 0) {
        *cat_out = CAT_MEM_INT;
        *cyc_out = 3;
        return;
    }

    /* Single load/store */
    if (strncmp(base, "ldr", 3) == 0 || strncmp(base, "str", 3) == 0) {
        *cat_out = CAT_MEM_INT;
        *is_ls_out = true;
        *cyc_out = prev_was_ls ? 1 : 2;
        return;
    }

    /* Default integer ALU */
    *cat_out = CAT_INT_ALU;
    *cyc_out = 1;
}

static uint32_t read_r0_val(void) {
    if (!reg_r0) return 0;
    GByteArray *buf = g_byte_array_sized_new(4);
    uint32_t val = 0;
    if (qemu_plugin_read_register(reg_r0, buf) >= 4) {
        memcpy(&val, buf->data, 4);
    }
    g_byte_array_free(buf, TRUE);
    return val;
}

static void on_mark_start(unsigned int vcpu_index, void *udata) {
    (void)vcpu_index; (void)udata;
    uint32_t cfg = read_r0_val();
    if (cfg >= MAX_CFGS) cfg = MAX_CFGS - 1;
    cur_cfg = cfg;
    if (cfg != last_cfg) {
        art_reset(&art_warm);
        last_cfg = cfg;
    }
    art_reset(&art_cold);

    cur_insns = 0;
    cur_m4 = 0;
    cur_warm_ws = 0;
    cur_cold_ws = 0;
    cur_warm_misses = 0;
    cur_cold_misses = 0;
    memset(cur_cat_insns, 0, sizeof(cur_cat_insns));
    memset(cur_cat_cycles, 0, sizeof(cur_cat_cycles));
    memset(cur_func_cycles, 0, sizeof(cur_func_cycles));
    memset(cur_func_insns, 0, sizeof(cur_func_insns));
    prev_tb_end = 0;
    prev_ends_cond_branch = false;
    active = true;
}

static void on_mark_end(unsigned int vcpu_index, void *udata) {
    (void)vcpu_index; (void)udata;
    if (!active) return;
    active = false;

    /* Subtract the single bx lr from bench_mark_start if it was counted */
    cfg_stats_t *st = &stats[cur_cfg];
    uint64_t total_warm = cur_m4 + cur_warm_ws;
    uint64_t total_cold = cur_m4 + cur_cold_ws;

    if (st->count == 0) {
        st->min_insns = st->max_insns = cur_insns;
        st->min_m4 = st->max_m4 = cur_m4;
        st->min_warm = st->max_warm = total_warm;
        st->min_cold = st->max_cold = total_cold;
        memcpy(st->max_func_cycles, cur_func_cycles, sizeof(cur_func_cycles));
    } else {
        if (cur_insns < st->min_insns) st->min_insns = cur_insns;
        if (cur_insns > st->max_insns) st->max_insns = cur_insns;
        if (cur_m4 < st->min_m4) st->min_m4 = cur_m4;
        if (cur_m4 > st->max_m4) {
            st->max_m4 = cur_m4;
            memcpy(st->max_func_cycles, cur_func_cycles, sizeof(cur_func_cycles));
        }
        if (total_warm < st->min_warm) st->min_warm = total_warm;
        if (total_warm > st->max_warm) st->max_warm = total_warm;
        if (total_cold < st->min_cold) st->min_cold = total_cold;
        if (total_cold > st->max_cold) st->max_cold = total_cold;
    }

    st->count++;
    st->sum_insns += cur_insns;
    st->sum_m4 += cur_m4;
    st->sum_warm += total_warm;
    st->sum_cold += total_cold;
    st->sum_warm_misses += cur_warm_misses;
    st->sum_cold_misses += cur_cold_misses;

    for (int i = 0; i < CAT_COUNT; i++) {
        st->cat_insns[i] += cur_cat_insns[i];
        st->cat_cycles[i] += cur_cat_cycles[i];
    }
    for (int i = 0; i < n_syms; i++) {
        st->func_cycles[i] += cur_func_cycles[i];
        st->func_insns[i] += cur_func_insns[i];
    }
}

static void on_tb_exec(unsigned int vcpu_index, void *udata) {
    (void)vcpu_index;
    if (!active) return;
    tb_info_t *info = (tb_info_t *)udata;

    /* Ignore the marker functions themselves */
    if (info->vaddr == addr_mark_start || info->vaddr == addr_mark_end) {
        return;
    }

    uint32_t extra_cyc = 0;
    bool non_seq = (prev_tb_end != 0 && info->vaddr != prev_tb_end);

    /* If previous TB ended in conditional branch and we jumped non-sequentially, branch was taken (+2 cycles) */
    if (non_seq && prev_ends_cond_branch) {
        extra_cyc += 2;
        cur_cat_cycles[CAT_BRANCH] += 2;
    }

    /* STM32F405 ART I-cache check on non-sequential Flash branch targets */
    if (info->is_flash) {
        if (non_seq || prev_tb_end == 0) {
            if (!art_access(&art_warm, info->vaddr)) {
                cur_warm_ws += FLASH_WS;
                cur_warm_misses++;
            }
            if (!art_access(&art_cold, info->vaddr)) {
                cur_cold_ws += FLASH_WS;
                cur_cold_misses++;
            }
        }
    }

    uint32_t tb_cyc = info->base_cycles + extra_cyc;
    cur_insns += info->n_insns;
    cur_m4 += tb_cyc;
    for (int i = 0; i < CAT_COUNT; i++) {
        cur_cat_insns[i] += info->cat_insns[i];
        cur_cat_cycles[i] += info->cat_cycles[i];
    }
    if (info->func_id >= 0 && info->func_id < n_syms) {
        cur_func_cycles[info->func_id] += tb_cyc;
        cur_func_insns[info->func_id] += info->n_insns;
    }

    prev_tb_end = info->end_vaddr;
    prev_ends_cond_branch = info->ends_cond_branch;
}

static void on_tb_trans(qemu_plugin_id_t id, struct qemu_plugin_tb *tb) {
    (void)id;
    size_t n = qemu_plugin_tb_n_insns(tb);
    if (n == 0) return;

    uint32_t tb_vaddr = (uint32_t)qemu_plugin_tb_vaddr(tb);

    /* Check if any instruction in this TB is our start/end marker */
    for (size_t i = 0; i < n; i++) {
        struct qemu_plugin_insn *insn = qemu_plugin_tb_get_insn(tb, i);
        uint32_t iv = (uint32_t)qemu_plugin_insn_vaddr(insn);
        if (addr_mark_start && iv == addr_mark_start) {
            qemu_plugin_register_vcpu_insn_exec_cb(insn, on_mark_start, QEMU_PLUGIN_CB_R_REGS, NULL);
        } else if (addr_mark_end && iv == addr_mark_end) {
            qemu_plugin_register_vcpu_insn_exec_cb(insn, on_mark_end, QEMU_PLUGIN_CB_NO_REGS, NULL);
        }
    }

    if (tb_vaddr == addr_mark_start || tb_vaddr == addr_mark_end) {
        return;
    }

    tb_info_t *info = calloc(1, sizeof(tb_info_t));
    info->vaddr = tb_vaddr;
    info->n_insns = (uint32_t)n;
    info->is_flash = (tb_vaddr >= FLASH_BASE && tb_vaddr < FLASH_END);
    info->func_id = find_func(tb_vaddr);

    bool prev_was_ls = false;
    uint32_t end_addr = tb_vaddr;
    for (size_t i = 0; i < n; i++) {
        struct qemu_plugin_insn *insn = qemu_plugin_tb_get_insn(tb, i);
        uint32_t iv = (uint32_t)qemu_plugin_insn_vaddr(insn);
        uint32_t isz = (uint32_t)qemu_plugin_insn_size(insn);
        end_addr = iv + isz;

        char *disas = qemu_plugin_insn_disas(insn);
        enum insn_cat cat;
        uint32_t cyc;
        bool is_ls, is_cond_br;
        classify_insn(disas ? disas : "", prev_was_ls, &cat, &cyc, &is_ls, &is_cond_br);
        g_free(disas);

        info->base_cycles += cyc;
        info->cat_insns[cat]++;
        info->cat_cycles[cat] += cyc;
        prev_was_ls = is_ls;
        if (i == n - 1) {
            info->ends_cond_branch = is_cond_br;
        }
    }
    info->end_vaddr = end_addr;

    qemu_plugin_register_vcpu_tb_exec_cb(tb, on_tb_exec, QEMU_PLUGIN_CB_NO_REGS, info);
}

static void on_vcpu_init(qemu_plugin_id_t id, unsigned int vcpu_index) {
    (void)id; (void)vcpu_index;
    GArray *regs = qemu_plugin_get_registers();
    if (!regs) return;
    for (guint i = 0; i < regs->len; i++) {
        qemu_plugin_reg_descriptor *r = &g_array_index(regs, qemu_plugin_reg_descriptor, i);
        if (strcmp(r->name, "r0") == 0) {
            reg_r0 = r->handle;
            break;
        }
    }
    g_array_free(regs, TRUE);
}

static void on_atexit(qemu_plugin_id_t id, void *udata) {
    (void)id; (void)udata;
    FILE *out = stdout;
    if (out_path[0]) {
        out = fopen(out_path, "w");
        if (!out) out = stdout;
    }

    fprintf(out, "{\n  \"configs\": [\n");
    bool first_cfg = true;
    for (int c = 0; c < MAX_CFGS; c++) {
        cfg_stats_t *st = &stats[c];
        if (st->count == 0) continue;
        if (!first_cfg) fprintf(out, ",\n");
        first_cfg = false;

        fprintf(out, "    {\n");
        fprintf(out, "      \"id\": %d, \"iters\": %llu,\n", c, (unsigned long long)st->count);
        fprintf(out, "      \"insns\": {\"min\": %llu, \"avg\": %.1f, \"max\": %llu},\n",
                (unsigned long long)st->min_insns, (double)st->sum_insns / st->count, (unsigned long long)st->max_insns);
        fprintf(out, "      \"m4_cycles\": {\"min\": %llu, \"avg\": %.1f, \"max\": %llu},\n",
                (unsigned long long)st->min_m4, (double)st->sum_m4 / st->count, (unsigned long long)st->max_m4);
        fprintf(out, "      \"art_warm\": {\"min\": %llu, \"avg\": %.1f, \"max\": %llu, \"avg_misses\": %.1f},\n",
                (unsigned long long)st->min_warm, (double)st->sum_warm / st->count, (unsigned long long)st->max_warm,
                (double)st->sum_warm_misses / st->count);
        fprintf(out, "      \"art_cold\": {\"min\": %llu, \"avg\": %.1f, \"max\": %llu, \"avg_misses\": %.1f},\n",
                (unsigned long long)st->min_cold, (double)st->sum_cold / st->count, (unsigned long long)st->max_cold,
                (double)st->sum_cold_misses / st->count);

        fprintf(out, "      \"categories\": {");
        for (int i = 0; i < CAT_COUNT; i++) {
            if (i) fprintf(out, ", ");
            fprintf(out, "\"%s\": {\"insns\": %.1f, \"cycles\": %.1f}",
                    cat_names[i], (double)st->cat_insns[i] / st->count, (double)st->cat_cycles[i] / st->count);
        }
        fprintf(out, "},\n");

        /* Top functions sorted by avg m4_cycles */
        int top_idx[32];
        int top_n = 0;
        for (int i = 0; i < n_syms; i++) {
            if (st->func_cycles[i] == 0) continue;
            int pos = top_n;
            if (pos < 32) {
                top_idx[pos] = i;
                top_n++;
            } else if (st->func_cycles[i] > st->func_cycles[top_idx[31]]) {
                top_idx[31] = i;
                pos = 31;
            } else {
                continue;
            }
            while (pos > 0 && st->func_cycles[top_idx[pos]] > st->func_cycles[top_idx[pos - 1]]) {
                int tmp = top_idx[pos];
                top_idx[pos] = top_idx[pos - 1];
                top_idx[pos - 1] = tmp;
                pos--;
            }
        }
        fprintf(out, "      \"top_funcs\": [");
        for (int k = 0; k < top_n; k++) {
            int idx = top_idx[k];
            if (k) fprintf(out, ", ");
            fprintf(out, "{\"name\": \"%s\", \"avg_cycles\": %.1f, \"max_cycles\": %llu, \"avg_insns\": %.1f}",
                    syms[idx].name,
                    (double)st->func_cycles[idx] / st->count,
                    (unsigned long long)st->max_func_cycles[idx],
                    (double)st->func_insns[idx] / st->count);
        }
        fprintf(out, "]\n");
        fprintf(out, "    }");
    }
    fprintf(out, "\n  ]\n}\n");

    if (out != stdout) {
        fclose(out);
    }
}

QEMU_PLUGIN_EXPORT int qemu_plugin_install(qemu_plugin_id_t id,
                                           const qemu_info_t *info,
                                           int argc, char **argv) {
    (void)info;
    for (int i = 0; i < argc; i++) {
        if (strncmp(argv[i], "syms=", 5) == 0) {
            load_syms(argv[i] + 5);
        } else if (strncmp(argv[i], "out=", 4) == 0) {
            strncpy(out_path, argv[i] + 4, sizeof(out_path) - 1);
        }
    }
    if (!addr_mark_start || !addr_mark_end) {
        fprintf(stderr, "[prof_plugin] WARNING: bench_mark_start=0x%x bench_mark_end=0x%x\n",
                addr_mark_start, addr_mark_end);
    }
    qemu_plugin_register_vcpu_init_cb(id, on_vcpu_init);
    qemu_plugin_register_vcpu_tb_trans_cb(id, on_tb_trans);
    qemu_plugin_register_atexit_cb(id, on_atexit, NULL);
    return 0;
}
