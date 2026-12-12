#!/usr/bin/env python3
"""
QEMU Cortex-M4F FOC ISR Profiler Report & Before/After Comparison Tool.
"""
import json
import sys
import re

CPU_HZ = 168_000_000.0
REF_FS = 30_000.0  # 30 kHz reference switching frequency (5600 cycles/period)

def load_names(verify_path):
    names = {}
    if not verify_path:
        return names
    try:
        with open(verify_path) as f:
            for line in f:
                m = re.match(r"VERIFY id=(\d+)\s+name=(\S+)", line)
                if m:
                    names[int(m.group(1))] = m.group(2)
    except FileNotFoundError:
        pass
    return names

def print_single(json_path, verify_path=None, verbose=False):
    with open(json_path) as f:
        data = json.load(f)
    names = load_names(verify_path)

    print(f"{'ID':>2} {'Config':<25} {'Insns(avg/max)':>14} {'M4Cyc(avg/max)':>14} {'ART-W(avg/max)':>14} {'ART-C(max)':>10} {'us(M4max)':>9} {'us(Cmax)':>9} {'CPU@30k':>8}")
    print("-" * 114)
    for c in data["configs"]:
        cid = c["id"]
        name = names.get(cid, f"cfg_{cid:02d}")
        ia, im = c["insns"]["avg"], c["insns"]["max"]
        ma, mm = c["m4_cycles"]["avg"], c["m4_cycles"]["max"]
        wa, wm = c["art_warm"]["avg"], c["art_warm"]["max"]
        cm = c["art_cold"]["max"]
        us_m4 = mm / (CPU_HZ / 1e6)
        us_cold = cm / (CPU_HZ / 1e6)
        cpu_30k = 100.0 * wa / (CPU_HZ / REF_FS)
        print(f"{cid:2d} {name:<25} {ia:6.0f}/{im:<7d} {ma:6.0f}/{mm:<7d} {wa:6.0f}/{wm:<7d} {cm:10d} {us_m4:8.2f}u {us_cold:8.2f}u {cpu_30k:7.1f}%")

    if verbose:
        print("\n=== Per-Configuration Hotspots & Instruction Categories ===")
        for c in data["configs"]:
            cid = c["id"]
            name = names.get(cid, f"cfg_{cid:02d}")
            print(f"\n[{cid:02d}] {name}  (M4 avg={c['m4_cycles']['avg']:.1f}, max={c['m4_cycles']['max']}, ART-cold max={c['art_cold']['max']})")
            cats = c["categories"]
            cat_str = "  Cats(cyc): " + ", ".join(
                f"{k}={v['cycles']:.0f}({v['insns']:.0f}i)"
                for k, v in sorted(cats.items(), key=lambda kv: -kv[1]["cycles"])
                if v["cycles"] > 0
            )
            print(cat_str)
            funcs = c["top_funcs"][:10]
            func_str = "  TopFuncs:  " + ", ".join(
                f"{fn['name']}={fn['avg_cycles']:.0f}c(max {fn['max_cycles']})"
                for fn in funcs
            )
            print(func_str)

def print_compare(base_json, opt_json, verify_path=None):
    with open(base_json) as f:
        base = {c["id"]: c for c in json.load(f)["configs"]}
    with open(opt_json) as f:
        opt = {c["id"]: c for c in json.load(f)["configs"]}
    names = load_names(verify_path)

    print(f"{'ID':>2} {'Config':<24} {'Insns avg':>15} {'M4 avg':>16} {'M4 max':>16} {'ART-W avg':>16} {'ART-C max':>16}")
    print("-" * 112)
    sum_bm4 = sum_om4 = sum_bmax = sum_omax = sum_bcold = sum_ocold = 0.0
    n = 0
    for cid in sorted(base.keys()):
        if cid not in opt:
            continue
        b, o = base[cid], opt[cid]
        name = names.get(cid, f"cfg_{cid:02d}")
        di = 100.0 * (o["insns"]["avg"] - b["insns"]["avg"]) / b["insns"]["avg"]
        dma = 100.0 * (o["m4_cycles"]["avg"] - b["m4_cycles"]["avg"]) / b["m4_cycles"]["avg"]
        dmm = 100.0 * (o["m4_cycles"]["max"] - b["m4_cycles"]["max"]) / b["m4_cycles"]["max"]
        dwa = 100.0 * (o["art_warm"]["avg"] - b["art_warm"]["avg"]) / b["art_warm"]["avg"]
        dcm = 100.0 * (o["art_cold"]["max"] - b["art_cold"]["max"]) / b["art_cold"]["max"]
        print(f"{cid:2d} {name:<24} {b['insns']['avg']:4.0f}->{o['insns']['avg']:4.0f}({di:+5.1f}%) "
              f"{b['m4_cycles']['avg']:4.0f}->{o['m4_cycles']['avg']:4.0f}({dma:+5.1f}%) "
              f"{b['m4_cycles']['max']:4d}->{o['m4_cycles']['max']:4d}({dmm:+5.1f}%) "
              f"{b['art_warm']['avg']:4.0f}->{o['art_warm']['avg']:4.0f}({dwa:+5.1f}%) "
              f"{b['art_cold']['max']:4d}->{o['art_cold']['max']:4d}({dcm:+5.1f}%)")
        sum_bm4 += b["m4_cycles"]["avg"]
        sum_om4 += o["m4_cycles"]["avg"]
        sum_bmax += b["m4_cycles"]["max"]
        sum_omax += o["m4_cycles"]["max"]
        sum_bcold += b["art_cold"]["max"]
        sum_ocold += o["art_cold"]["max"]
        n += 1
    if n:
        print("-" * 112)
        print(f"AVERAGE ACROSS {n} CONFIGS: M4 avg {100*(sum_om4-sum_bm4)/sum_bm4:+.1f}% ({sum_bm4/sum_om4:.2f}x), "
              f"M4 max {100*(sum_omax-sum_bmax)/sum_bmax:+.1f}% ({sum_bmax/sum_omax:.2f}x), "
              f"ART-cold max {100*(sum_ocold-sum_bcold)/sum_bcold:+.1f}% ({sum_bcold/sum_ocold:.2f}x)")

if __name__ == "__main__":
    if len(sys.argv) >= 2 and sys.argv[1] == "compare":
        print_compare(sys.argv[2], sys.argv[3], sys.argv[4] if len(sys.argv) > 4 else None)
    else:
        verbose = "--verbose" in sys.argv or "-v" in sys.argv
        args = [a for a in sys.argv[1:] if not a.startswith("-")]
        print_single(args[0], args[1] if len(args) > 1 else None, verbose=verbose)
