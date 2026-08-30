#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compare baseline vs check outs: full file census + .hi class summary."""
from __future__ import annotations

import hashlib
import json
import os
import sys
from collections import Counter
from pathlib import Path

ORACLE = "ghc-jvm-native-oracle-9.14"


def md5_file(p: Path) -> str:
    h = hashlib.md5()
    with p.open("rb") as f:
        for chunk in iter(lambda: f.read(1024 * 1024), b""):
            h.update(chunk)
    return h.hexdigest()


def iter_rel_files(root: Path) -> dict[str, Path]:
    out: dict[str, Path] = {}
    for dirpath, _dirnames, filenames in os.walk(root):
        for name in filenames:
            p = Path(dirpath) / name
            try:
                if not p.is_file() or p.is_symlink():
                    # follow? store trees are real files; skip dangling
                    if not p.exists():
                        continue
            except OSError:
                continue
            rel = str(p.relative_to(root))
            out[rel] = p
    return out


def hi_class(rel: str) -> str:
    if "/GHC/Platform/" in rel or rel.startswith("GHC/Platform/"):
        return "platform"
    if "Paths_Cabal" in rel:
        return "paths_cabal"
    if "Paths_alex" in rel or "Paths_happy" in rel or "Paths_hsc2hs" in rel:
        return "paths_tool"
    if "/Heap/Layout" in rel or "Heap.Layout" in rel:
        return "heap_layout"
    if rel.endswith(".hi"):
        return "other_hi"
    return "non_hi"


def main() -> int:
    if len(sys.argv) != 4:
        print(f"usage: {sys.argv[0]} <baseline> <check> <report.json>", file=sys.stderr)
        return 2
    base = Path(sys.argv[1])
    check = Path(sys.argv[2])
    report_path = Path(sys.argv[3])
    if not base.is_dir() or not check.is_dir():
        print("missing baseline or check out", file=sys.stderr)
        return 1
    base_hash = base.name.split("-", 1)[0]
    check_hash = check.name.split("-", 1)[0]
    bmap = iter_rel_files(base)
    cmap = iter_rel_files(check)
    only_base = sorted(set(bmap) - set(cmap))
    only_check = sorted(set(cmap) - set(bmap))
    common = sorted(set(bmap) & set(cmap))
    differ: list[dict] = []
    hi_class_diff: Counter[str] = Counter()
    hi_equal = 0
    hi_diff = 0
    equal = 0
    for rel in common:
        bp, cp = bmap[rel], cmap[rel]
        try:
            if bp.stat().st_size == cp.stat().st_size:
                # fast path: compare md5 always for accuracy on equal size too
                pass
            bm, cm = md5_file(bp), md5_file(cp)
        except OSError:
            continue
        if bm == cm:
            equal += 1
            if rel.endswith(".hi"):
                hi_equal += 1
            continue
        row = {"rel": rel, "base_md5": bm, "check_md5": cm, "class": hi_class(rel)}
        differ.append(row)
        if rel.endswith(".hi"):
            hi_diff += 1
            hi_class_diff[row["class"]] += 1
    # Sample NoRegs
    noregs_rel = (
        "cabal-store/stage1/host/aarch64-apple-darwin/lib/ghc-9.14/"
        "GHC/Platform/NoRegs.hi"
    )
    noregs = None
    if noregs_rel in bmap and noregs_rel in cmap:
        bd, cd = bmap[noregs_rel].read_bytes(), cmap[noregs_rel].read_bytes()
        noregs = {
            "rel": noregs_rel,
            "md5_equal": md5_file(bmap[noregs_rel]) == md5_file(cmap[noregs_rel]),
            "base_has_base_hash_near_machregs": (
                base_hash.encode() in bd and b"MachRegs.h" in bd
            ),
            "check_has_check_hash_near_machregs": (
                check_hash.encode() in cd and b"MachRegs.h" in cd
            ),
            "base_has_shadow": b".p-det-optp-out-stable" in bd and b"rts-headers" in bd,
            "check_has_shadow": b".p-det-optp-out-stable" in cd and b"rts-headers" in cd,
        }
    report = {
        "schema_version": 1,
        "kind": "same-drv-check-full-comparison",
        "not_an_oracle": True,
        "baseline_out": str(base),
        "check_out": str(check),
        "baseline_hash": base_hash,
        "check_hash": check_hash,
        "n_files_baseline": len(bmap),
        "n_files_check": len(cmap),
        "n_only_baseline": len(only_base),
        "n_only_check": len(only_check),
        "n_common": len(common),
        "n_md5_equal": equal,
        "n_md5_differ": len(differ),
        "hi_equal": hi_equal,
        "hi_differ": hi_diff,
        "hi_diff_by_class": dict(hi_class_diff),
        "only_baseline_sample": only_base[:40],
        "only_check_sample": only_check[:40],
        "differ_sample": differ[:80],
        "noregs": noregs,
        "outputs_identical": (
            len(only_base) == 0
            and len(only_check) == 0
            and len(differ) == 0
        ),
    }
    report_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(json.dumps({k: report[k] for k in report if k not in {
        "only_baseline_sample", "only_check_sample", "differ_sample", "noregs"
    }}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
