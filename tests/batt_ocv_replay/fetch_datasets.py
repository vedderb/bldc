#!/usr/bin/env python3
"""Fetch and compact public CC BY 4.0 battery datasets into CSV fixtures for replay."""

import csv
import hashlib
import os
import struct
import sys
import urllib.parse
import urllib.request
import zlib

REPO_DIR = os.path.dirname(os.path.abspath(__file__))
DATA_DIR = os.path.join(REPO_DIR, "data")
RAW_CACHE = "/tmp/batt_datasets"

LGHG2_SHA = "486d31407fff83f831ac65dc01cba1949a94172c"
PANPF_SHA = "c1caae3ec0d89a5e87f4b6f20e748230c7848037"

SOURCES = {
    "lg_c20": (
        f"https://raw.githubusercontent.com/ArpanBiswas99/Battery-State-of-Charge-Estimation/{LGHG2_SHA}/"
        "dataset/LG_HG2_data/25degC/549_C20DisCh.csv",
        "lghg2/549_C20DisCh.csv",
        "52eff1a8d273f353d557af8172139c2f23709499d36130ac24ffbbb820e8f232",
    ),
    "lg_hppc": (
        f"https://raw.githubusercontent.com/ArpanBiswas99/Battery-State-of-Charge-Estimation/{LGHG2_SHA}/"
        "dataset/LG_HG2_data/25degC/549_HPPC.csv",
        "lghg2/549_HPPC.csv",
        "70ffb357511dd77e7c6bc14c642a095ddd51d6918b547987247100a3bd2ea29d",
    ),
    "lg_us06": (
        f"https://raw.githubusercontent.com/ArpanBiswas99/Battery-State-of-Charge-Estimation/{LGHG2_SHA}/"
        "dataset/LG_HG2_data/25degC/551_US06.csv",
        "lghg2/551_US06.csv",
        "4e43498d29ee21da6d6dcd7ef47bbedcd2cd3ed92100a0e8094976dbd0fa2d96",
    ),
    "lg_la92": (
        f"https://raw.githubusercontent.com/ArpanBiswas99/Battery-State-of-Charge-Estimation/{LGHG2_SHA}/"
        "dataset/LG_HG2_data/25degC/551_LA92.csv",
        "lghg2/551_LA92.csv",
        "baa7c87f649bdc247614b4b22ee590107e407e2bd45aedebb7ec3dd1022420e2",
    ),
    "pan_c20": (
        f"https://raw.githubusercontent.com/fededc88/Panasonic-18650PF-Data/{PANPF_SHA}/"
        + urllib.parse.quote(
            "Panasonic 18650PF Data/25degC/C20 OCV and 1C discharge tests_start_of_tests/"
            "05-08-17_13.26 C20 OCV Test_C20_25dC.mat"
        ),
        "pan18650pf/c20.mat",
        "c52c1941bc6ef8897578efea5316521297a05d5f6c042d07e66003bd5427f7fa",
    ),
    "pan_hppc": (
        f"https://raw.githubusercontent.com/fededc88/Panasonic-18650PF-Data/{PANPF_SHA}/"
        + urllib.parse.quote(
            "Panasonic 18650PF Data/25degC/5 pulse disch/"
            "03-11-17_08.47 25degC_5Pulse_HPPC_Pan18650PF.mat"
        ),
        "pan18650pf/hppc.mat",
        "21f5d94812f5059bc484ce44cccf1485c3b0dc02e36f36d80f9d24173ac1a8e6",
    ),
    "pan_us06": (
        f"https://raw.githubusercontent.com/fededc88/Panasonic-18650PF-Data/{PANPF_SHA}/"
        + urllib.parse.quote(
            "Panasonic 18650PF Data/25degC/Drive cycles/"
            "03-20-17_01.43 25degC_US06_Pan18650PF.mat"
        ),
        "pan18650pf/us06.mat",
        "c12a57f8fa2bfcb7fcd30f243781390e1567acb369da647e6bdc08885deb0ac4",
    ),
    "pan_dis1c_start": (
        f"https://raw.githubusercontent.com/fededc88/Panasonic-18650PF-Data/{PANPF_SHA}/"
        + urllib.parse.quote(
            "Panasonic 18650PF Data/25degC/C20 OCV and 1C discharge tests_start_of_tests/"
            "03-09-17_17.59 3349_Dis1C_1.mat"
        ),
        "pan18650pf/dis1c_start.mat",
        "5a8f33036ec16bc5c9668933bab91a1713e320f852af4b139658f9984d7614d3",
    ),
    "pan_dis1c_end": (
        f"https://raw.githubusercontent.com/fededc88/Panasonic-18650PF-Data/{PANPF_SHA}/"
        + urllib.parse.quote(
            "Panasonic 18650PF Data/25degC/1C discharge tests_end_of_tests/"
            "07-22-17_22.44 4020_Dis1C_1.mat"
        ),
        "pan18650pf/dis1c_end.mat",
        "b5ebae050424732782628467123588ccdec022bc8047710f25ab4b13e968f008",
    ),
}

MAT_DTYPE = {
    1: ("b", 1),
    2: ("B", 1),
    3: ("h", 2),
    4: ("H", 2),
    5: ("i", 4),
    6: ("I", 4),
    7: ("f", 4),
    9: ("d", 8),
    12: ("q", 8),
    13: ("Q", 8),
}


def _sha256_file(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        while True:
            chunk = f.read(65536)
            if not chunk:
                break
            h.update(chunk)
    return h.hexdigest()


def ensure_raw(cache_dir=RAW_CACHE):
    paths = {}
    for key, (url, rel, expected_sha256) in SOURCES.items():
        dst = os.path.join(cache_dir, rel)
        os.makedirs(os.path.dirname(dst), exist_ok=True)
        if not os.path.exists(dst) or _sha256_file(dst) != expected_sha256:
            req = urllib.request.Request(url, headers={"User-Agent": "vesc-replay/1.0"})
            with urllib.request.urlopen(req, timeout=60) as resp:
                data = resp.read()
            actual = hashlib.sha256(data).hexdigest()
            if actual != expected_sha256:
                raise RuntimeError(
                    f"SHA-256 mismatch for {key}: got {actual}, expected {expected_sha256}"
                )
            with open(dst, "wb") as f:
                f.write(data)
        paths[key] = dst
    return paths


def _mat_tag(buf, pos):
    v = struct.unpack("<I", buf[pos : pos + 4])[0]
    if (v >> 16) != 0:
        dt = v & 0xFFFF
        nb = (v >> 16) & 0xFFFF
        return dt, nb, buf[pos + 4 : pos + 4 + nb], pos + 8
    dt, nb = struct.unpack("<II", buf[pos : pos + 8])
    return dt, nb, buf[pos + 8 : pos + 8 + nb], pos + 8 + ((nb + 7) & ~7)


def _mat_elem(buf, pos):
    dt, _, data, nxt = _mat_tag(buf, pos)
    if dt == 15:  # miCOMPRESSED
        return _mat_elem(zlib.decompress(data), 0)[0], nxt
    if dt == 14:  # miMATRIX
        p = 0
        _, _, fd, p = _mat_tag(data, p)
        cls = struct.unpack("<II", fd)[0] & 0xFF
        _, _, _, p = _mat_tag(data, p)  # dims
        _, _, nd, p = _mat_tag(data, p)
        name = nd.decode("ascii", "ignore")
        if cls == 2:  # mxSTRUCT
            _, _, nld, p = _mat_tag(data, p)
            flen = struct.unpack("<i", nld)[0]
            _, _, fnd, p = _mat_tag(data, p)
            fnames = [fnd[i : i + flen].split(b"\x00", 1)[0].decode() for i in range(0, len(fnd), flen)]
            out = {}
            for fn in fnames:
                val, p = _mat_elem(data, p)
                out[fn] = val
            return (name, out), nxt
        if cls in range(6, 16):
            adt, _, rd, p = _mat_tag(data, p)
            fmt, sz = MAT_DTYPE[adt]
            return (name, struct.unpack("<" + fmt * (len(rd) // sz), rd)), nxt
        return (name, None), nxt
    return None, nxt


def load_mat_series(path):
    with open(path, "rb") as f:
        buf = f.read()
    (_, m), _ = _mat_elem(buf, 128)
    return list(zip(m["Time"][1], m["Voltage"][1], m["Current"][1], m["Ah"][1]))


def load_lg_csv_series(path):
    with open(path, "r") as f:
        rows = list(csv.reader(f))
    hi = next(i for i, r in enumerate(rows) if r and r[0] == "Time Stamp")
    hdr = rows[hi]
    vi = hdr.index("Voltage")
    ii = hdr.index("Current")
    ci = hdr.index("Capacity")
    ti = hdr.index("Prog Time")
    out = []
    t0 = None
    max_idx = max(vi, ii, ci, ti)
    for r in rows[hi + 2 :]:
        if len(r) <= max_idx or not r[vi]:
            continue
        hms = r[ti].split(":")
        t = float(hms[0]) * 3600.0 + float(hms[1]) * 60.0 + float(hms[2])
        if t0 is None:
            t0 = t
        out.append((t - t0, float(r[vi]), float(r[ii]), float(r[ci])))
    return out


def decimate(rows, max_rows):
    if len(rows) <= max_rows:
        return rows
    step = (len(rows) - 1) / (max_rows - 1)
    return [rows[round(i * step)] for i in range(max_rows)]


def export_c20(pts, out_path):
    dch = [(v, -ah) for (_, v, cur, ah) in pts if cur < -0.05]
    ah0 = dch[0][1]
    dch = [(v, ah - ah0) for (v, ah) in dch]
    ah_32 = max((ah for v, ah in dch if v >= 3.20), default=dch[-1][1])
    rows = decimate(dch, 320)
    with open(out_path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["v_cell", "ah_dch"])
        for v, ah in rows:
            w.writerow([f"{v:.5f}", f"{ah:.6f}"])
    return ah_32


def export_rests(pts, out_path, min_dwell_s=120.0):
    rests = []
    run_start = None
    for idx, (t, v, cur, ah) in enumerate(pts):
        if abs(cur) < 0.03:
            if run_start is None:
                run_start = t
        else:
            if run_start is not None and (pts[idx - 1][0] - run_start) >= min_dwell_s:
                rests.append(pts[idx - 1])
            run_start = None
    if run_start is not None and (pts[-1][0] - run_start) >= min_dwell_s:
        rests.append(pts[-1])
    with open(out_path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["t_s", "v_cell", "ah_dch"])
        for t, v, _, ah in rests:
            w.writerow([f"{t:.1f}", f"{v:.5f}", f"{-ah:.6f}"])
    return len(rests)


def export_drive(traces, out_path, q_32, min_dt=2.0):
    n_rows = 0
    with open(out_path, "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["cycle", "dt_s", "v_cell", "i_cell", "ah_dch", "soc_usable"])
        for cname, pts in traces:
            ah0 = pts[0][3]
            last_t = pts[0][0]
            for idx, (t, v, cur, ah) in enumerate(pts):
                dt = t - last_t
                if idx != 0 and dt < min_dt and idx + 1 != len(pts):
                    continue
                ah_dch = max(0.0, ah0 - ah)
                soc = max(0.0, min(1.0, (q_32 - ah_dch) / q_32))
                w.writerow([cname, f"{max(0.0, dt):.3f}", f"{v:.5f}", f"{cur:.4f}", f"{ah_dch:.6f}", f"{soc:.5f}"])
                last_t = t
                n_rows += 1
    return n_rows


def main():
    os.makedirs(DATA_DIR, exist_ok=True)
    raw = ensure_raw()

    lg_c20 = load_lg_csv_series(raw["lg_c20"])
    lg_hppc = load_lg_csv_series(raw["lg_hppc"])
    lg_us06 = load_lg_csv_series(raw["lg_us06"])
    lg_la92 = load_lg_csv_series(raw["lg_la92"])
    lg_q32 = export_c20(lg_c20, os.path.join(DATA_DIR, "lg_hg2_c20.csv"))
    lg_nr = export_rests(lg_hppc, os.path.join(DATA_DIR, "lg_hg2_rests.csv"))
    lg_nd = export_drive(
        [("US06", lg_us06), ("LA92", lg_la92)],
        os.path.join(DATA_DIR, "lg_hg2_drive.csv"),
        lg_q32,
        min_dt=5.0,
    )

    pan_c20 = load_mat_series(raw["pan_c20"])
    pan_hppc = load_mat_series(raw["pan_hppc"])
    pan_us06 = load_mat_series(raw["pan_us06"])
    pan_d1s = load_mat_series(raw["pan_dis1c_start"])
    pan_d1e = load_mat_series(raw["pan_dis1c_end"])
    pan_q32 = export_c20(pan_c20, os.path.join(DATA_DIR, "pan_18650pf_c20.csv"))
    pan_nr = export_rests(pan_hppc, os.path.join(DATA_DIR, "pan_18650pf_rests.csv"))
    pan_nd = export_drive(
        [("US06", pan_us06)],
        os.path.join(DATA_DIR, "pan_18650pf_drive.csv"),
        pan_q32,
        min_dt=3.0,
    )

    # Export aged vs fresh end-of-tests 1C discharge capacity fade for Panasonic 18650PF
    with open(os.path.join(DATA_DIR, "pan_18650pf_fade.csv"), "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["stage", "v_cell", "ah_dch"])
        for tag, pts in [("start", pan_d1s), ("end", pan_d1e)]:
            dch = [(v, -ah) for (_, v, cur, ah) in pts if cur < -0.5]
            ah0 = dch[0][1]
            for v, ah in decimate(dch, 160):
                w.writerow([tag, f"{v:.5f}", f"{ah - ah0:.6f}"])

    print(
        f"Exported: LG HG2 (q32={lg_q32:.4f} Ah, rests={lg_nr}, drive_rows={lg_nd}), "
        f"Pan 18650PF (q32={pan_q32:.4f} Ah, rests={pan_nr}, drive_rows={pan_nd})"
    )


if __name__ == "__main__":
    sys.exit(main())
