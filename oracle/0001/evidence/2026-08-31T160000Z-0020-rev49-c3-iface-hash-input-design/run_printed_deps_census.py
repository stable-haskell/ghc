#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Produce printed-deps-census.json for 160000Z (all deep-sample rows).

Read-only on preserved outs. Does NOT claim mi_self_recomp_info or mi_deps
equality — only show-iface projections (imports + addDependentFile lines).
"""
from __future__ import annotations

import json
import re
import subprocess
import sys
from pathlib import Path

EV = Path(__file__).resolve().parent
PRIOR = EV.parent / (
    "2026-08-31T150000Z-0020-rev49-c3-causal-attribution-byte-diff-nonhi"
)
BASE = Path("/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/1zczfqngn460k3s9kbssj6308znhnlhd-ghc-jvm-native-oracle-9.14")
GHC = str(BASE / "bin/ghc")
STORE_RE = re.compile(r"/nix/store/[0-9a-z]{32}-[^/\s\"']+")
DEP_LINE = re.compile(r'addDependentFile\s+"([^"]+)"\s+([0-9a-f]+)')
IMPORT_LINE = re.compile(r"import\s+[^\n]*?([0-9a-f]{32})")
HASH_LINE = re.compile(
    r"^\s*(ABI hash|interface hash|src hash|opt hash):\s*([0-9a-f]+)", re.M
)
BASE_HASH = "hm27f8b1gcd3ssbbxmrxyr649ypbh4qx"
CHECK_HASH = "1zczfqngn460k3s9kbssj6308znhnlhd"


def show(p: Path) -> str:
    r = subprocess.run(
        [GHC, "--show-iface", str(p)],
        capture_output=True,
        text=True,
        timeout=90,
        check=False,
    )
    return (r.stdout or "") + (r.stderr or "")


def norm(t: str) -> str:
    return STORE_RE.sub("/nix/store/<STORE>", t)


def drop_iface(t: str) -> str:
    lines = [ln for ln in norm(t).splitlines() if "interface hash:" not in ln]
    return "\n".join(lines)


def main() -> int:
    hi = json.loads((PRIOR / "hi-byte-diff-attribution.json").read_text())
    probes = hi["probes"]
    rows = []
    printed_self_equal = 0
    usage_file_path_eq = 0
    usage_file_hash_eq = 0
    usage_file_set_eq = 0
    iface_diff = 0
    baseline_out_in_check = 0
    check_out_in_check = 0

    for p in probes:
        rel = p["rel"]
        bt, ct = show(BASE / rel), show(CHECK / rel)
        bh = dict(HASH_LINE.findall(bt))
        ch = dict(HASH_LINE.findall(ct))
        bdeps = DEP_LINE.findall(bt)
        cdeps = DEP_LINE.findall(ct)
        bimps = set(IMPORT_LINE.findall(bt))
        cimps = set(IMPORT_LINE.findall(ct))
        b_uf = [
            (STORE_RE.sub("/nix/store/<STORE>", path), h) for path, h in bdeps
        ]
        c_uf = [
            (STORE_RE.sub("/nix/store/<STORE>", path), h) for path, h in cdeps
        ]
        path_eq = [x[0] for x in b_uf] == [x[0] for x in c_uf]
        hash_eq = [x[1] for x in b_uf] == [x[1] for x in c_uf]
        set_eq = set(b_uf) == set(c_uf)
        if path_eq:
            usage_file_path_eq += 1
        if hash_eq:
            usage_file_hash_eq += 1
        if set_eq:
            usage_file_set_eq += 1
        if drop_iface(bt) == drop_iface(ct):
            printed_self_equal += 1
        if bh.get("interface hash") != ch.get("interface hash"):
            iface_diff += 1
        if BASE_HASH in ct:
            baseline_out_in_check += 1
        if CHECK_HASH in ct:
            check_out_in_check += 1
        rows.append(
            {
                "rel": rel,
                "first_diff_offset": p["first_diff_offset"],
                "baseline_iface": bh.get("interface hash"),
                "check_iface": ch.get("interface hash"),
                "ABI_equal": bh.get("ABI hash") == ch.get("ABI hash"),
                "src_equal": bh.get("src hash") == ch.get("src hash"),
                "opt_equal": bh.get("opt hash") == ch.get("opt hash"),
                "import_fp_set_equal": bimps == cimps,
                "usage_file_path_seq_equal_store_norm": path_eq,
                "usage_file_content_hash_seq_equal": hash_eq,
                "usage_file_set_equal_store_norm": set_eq,
                "n_usage_file": [len(bdeps), len(cdeps)],
                "check_show_iface_mentions_baseline_out": BASE_HASH in ct,
                "check_show_iface_mentions_check_out": CHECK_HASH in ct,
                "printed_text_equal_except_iface_hash_store_norm": drop_iface(bt)
                == drop_iface(ct),
            }
        )

    n = len(probes)
    census = {
        "schema_version": 2,
        "kind": "iface-hash-input-printed-projection-census",
        "not_an_oracle": True,
        "producer": "run_printed_deps_census.py",
        "deep_sample_n": n,
        "sample_rows_embedded": len(rows),
        "iface_hash_differs_n": iface_diff,
        "printed_text_equal_except_iface_hash_store_norm_n": printed_self_equal,
        "usage_file_path_seq_equal_store_norm_n": usage_file_path_eq,
        "usage_file_content_hash_seq_equal_n": usage_file_hash_eq,
        "usage_file_set_equal_store_norm_n": usage_file_set_eq,
        "check_show_iface_mentions_baseline_out_n": baseline_out_in_check,
        "check_show_iface_mentions_check_out_n": check_out_in_check,
        "disclaimer": (
            "Printed show-iface projections only. UsageFile/addDependentFile "
            "and import lines live under mi_sr_usages ⊆ mi_self_recomp_info; "
            "they are NOT mi_deps. pprUsage UsageFile omits usg_file_label; "
            "pprDeps omits dep_sig_mods_. This census CANNOT establish equality "
            "of fingerprint-tuple components mi_self_recomp_info or mi_deps."
        ),
        "structural_gaps": [
            "UsageFile/addDependentFile ∈ mi_sr_usages under mi_self_recomp_info, not mi_deps",
            "pprUsage UsageFile omits Binary field usg_file_label",
            "pprDeps omits dep_sig_mods_",
            "self-recomp flag detail fingerprint-only without -fwrite-if-self-recomp-flags",
        ],
        "facts": [
            f"deep_sample_n={n}",
            f"sample_rows_embedded={len(rows)}",
            f"iface_differs={iface_diff}/{n}",
            f"printed_equal_except_iface={printed_self_equal}/{n}",
            f"usage_file_path_seq_equal_store_norm={usage_file_path_eq}/{n}",
            f"usage_file_content_hash_seq_equal={usage_file_hash_eq}/{n}",
            f"check_show_mentions_baseline_out={baseline_out_in_check}/{n}",
            f"check_show_mentions_check_out={check_out_in_check}/{n}",
            "cannot_prove_mi_self_recomp_info_or_mi_deps_equality=true",
        ],
        "samples": rows,
    }
    (EV / "printed-deps-census.json").write_text(
        json.dumps(census, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps(census["facts"], indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
