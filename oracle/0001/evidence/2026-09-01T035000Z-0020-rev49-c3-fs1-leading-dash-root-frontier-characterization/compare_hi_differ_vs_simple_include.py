#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Compare MD5-differing .hi path sets: leading-dash outs vs simple-include outs.

Fact-only accounting for the 5681 vs 5682 .hi count delta. No causality claim.
"""
from __future__ import annotations

import hashlib
import json
import os
from pathlib import Path

EV = Path(__file__).resolve().parent
LD_B = Path("/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14")
LD_C = Path("/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14")
SI_B = Path("/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14")
SI_C = Path("/nix/store/s2cc547lzcy2l2i475s6zh375jnv7bh1-ghc-jvm-native-oracle-9.14")


def md5(p: Path) -> str:
    h = hashlib.md5()
    with p.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def differing_hi(base: Path, check: Path) -> set[str]:
    out: set[str] = set()
    for dp, _, fns in os.walk(base):
        for fn in fns:
            if not fn.endswith(".hi"):
                continue
            bp = Path(dp) / fn
            if bp.is_symlink() or not bp.is_file():
                continue
            rel = str(bp.relative_to(base))
            cp = check / rel
            if not cp.is_file() or cp.is_symlink():
                continue
            if md5(bp) != md5(cp):
                out.add(rel)
    return out


def main() -> None:
    assert LD_B.is_dir() and LD_C.is_dir() and SI_B.is_dir() and SI_C.is_dir()
    print("scanning leading-dash hi diffs...")
    ld = differing_hi(LD_B, LD_C)
    print("scanning simple-include hi diffs...")
    si = differing_hi(SI_B, SI_C)
    only_ld = sorted(ld - si)
    only_si = sorted(si - ld)
    common = sorted(ld & si)
    report = {
        "schema_version": 1,
        "kind": "hi-differ-set-comparison-leading-dash-vs-simple-include",
        "not_an_oracle": True,
        "leading_dash": {
            "baseline": str(LD_B),
            "check": str(LD_C),
            "n_hi_differ": len(ld),
        },
        "simple_include": {
            "baseline": str(SI_B),
            "check": str(SI_C),
            "n_hi_differ": len(si),
            "prior_package_reported_hi_differ": 5682,
        },
        "delta_n": len(ld) - len(si),
        "n_common_paths_both_differ": len(common),
        "n_only_leading_dash_differ": len(only_ld),
        "n_only_simple_include_differ": len(only_si),
        "only_leading_dash_differ_paths": only_ld,
        "only_simple_include_differ_paths": only_si,
        "note": (
            "Path-set comparison across two distinct same-drv --check campaigns "
            "(different drv/out identities). Counts are facts; shared path names "
            "do not imply identical bytes or shared cause."
        ),
    }
    (EV / "hi-differ-set-comparison-vs-simple-include.json").write_text(
        json.dumps(report, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({k: report[k] for k in report if k.startswith("n_") or k in ("delta_n",)}, indent=2))
    print("only_ld", only_ld[:20], "n=", len(only_ld))
    print("only_si", only_si[:20], "n=", len(only_si))


if __name__ == "__main__":
    main()
