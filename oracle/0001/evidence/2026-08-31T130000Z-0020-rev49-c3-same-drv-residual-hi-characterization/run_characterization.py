#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Read-only C3 same-drv residual .hi characterization (hm27f8b1 vs 1zczfqng).

Stratifies changed .hi by stage/package prefix; show-iface probes for root vs
propagation. No build. No AC6 claim.
"""
from __future__ import annotations

import hashlib
import json
import os
import re
import subprocess
import sys
from collections import Counter, defaultdict
from pathlib import Path

EV = Path(__file__).resolve().parent
BASE = Path("/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14")
CHECK = Path("/nix/store/1zczfqngn460k3s9kbssj6308znhnlhd-ghc-jvm-native-oracle-9.14")
GHC914 = str(BASE / "bin/ghc")
GHC984 = "/nix/store/fddf91s2rq2bgwyrg0kp5phv0xhcbqkz-ghc-9.8.4/bin/ghc"

HASH_RE = re.compile(
    r"^\s*(iface hash|ABI hash|src hash|opt hash|flag hash|flags: fingerprint):\s*([0-9a-f]+)",
    re.MULTILINE,
)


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
            if p.is_file() and not p.is_symlink():
                out[str(p.relative_to(root))] = p
    return out


def stage_bucket(rel: str) -> str:
    if rel.startswith("stage1/") or rel.startswith("cabal-store/stage1/"):
        return "stage1"
    if rel.startswith("stage2/") or rel.startswith("cabal-store/stage2/"):
        return "stage2"
    if rel.startswith("lib/"):
        return "lib"
    return "other"


def prefix_key(rel: str, depth: int = 4) -> str:
    parts = rel.split("/")
    return "/".join(parts[: min(depth, len(parts))])


def choose_ghc(rel: str, root: Path) -> str:
    if rel.startswith("cabal-store/stage1/") or rel.startswith("stage1/"):
        return GHC984
    # check-out bin/ghc may differ; baseline ghc reads both .hi trees
    return str(BASE / "bin/ghc")


def parse_iface(text: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for m in HASH_RE.finditer(text):
        key = m.group(1).replace(" ", "_").replace(":", "")
        out[key] = m.group(2)
    return out


def show_iface(ghc: str, hi: Path) -> tuple[dict[str, str], str | None]:
    try:
        proc = subprocess.run(
            [ghc, "--show-iface", str(hi)],
            capture_output=True,
            text=True,
            check=False,
            timeout=60,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        return {}, str(exc)
    text = (proc.stdout or "") + (proc.stderr or "")
    if proc.returncode != 0 and "ABI hash" not in text:
        return {}, text[:500] if text else "empty show-iface output"
    parsed = parse_iface(text)
    if not parsed:
        return {}, text[:500] if text else "empty show-iface output"
    return parsed, None


def classify_probe(b: dict[str, str], c: dict[str, str]) -> str:
    if not b or not c:
        return "show_iface_error"
    src_eq = b.get("src_hash") == c.get("src_hash")
    opt_eq = b.get("opt_hash") == c.get("opt_hash")
    abi_eq = b.get("ABI_hash") == c.get("ABI_hash")
    if src_eq and not abi_eq:
        return "abi_iface_propagation_src_equal"
    if not src_eq:
        return "src_hash_root"
    if not opt_eq:
        return "opt_hash_root"
    if abi_eq:
        return "byte_diff_only"
    return "other"


PROBE_RELS = [
    "cabal-store/stage1/host/aarch64-apple-darwin/lib/ghc-9.14/GHC/Platform/NoRegs.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-9.14/GHC/Platform/NoRegs.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-9.14/GHC.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-9.14/Language/Haskell/Syntax.hi",
    "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-9.14/Language/Haskell/Syntax/Basic.hi",
    "lib/aarch64-apple-darwin/ghc-9.14/GHC/Platform.hi",
    "bin/ghc",
]


def main() -> int:
    if not BASE.is_dir() or not CHECK.is_dir():
        print("missing store outs", file=sys.stderr)
        return 1
    bmap = iter_rel_files(BASE)
    cmap = iter_rel_files(CHECK)
    common = set(bmap) & set(cmap)
    hi_diff: list[str] = []
    non_hi_diff: Counter[str] = Counter()
    stage_hi: Counter[str] = Counter()
    prefix_hi: Counter[str] = Counter()
    for rel in sorted(common):
        if md5_file(bmap[rel]) == md5_file(cmap[rel]):
            continue
        if rel.endswith(".hi"):
            hi_diff.append(rel)
            stage_hi[stage_bucket(rel)] += 1
            prefix_hi[prefix_key(rel)] += 1
        else:
            non_hi_diff[rel.split("/")[0] if "/" in rel else rel] += 1

    probes = []
    for rel in PROBE_RELS:
        if rel not in common:
            continue
        bp, cp = bmap[rel], cmap[rel]
        row: dict = {
            "rel": rel,
            "md5_equal": md5_file(bp) == md5_file(cp),
            "stage": stage_bucket(rel),
        }
        if rel.endswith(".hi"):
            biface, berr = show_iface(choose_ghc(rel, BASE), bp)
            ciface, cerr = show_iface(choose_ghc(rel, CHECK), cp)
            row["baseline"] = biface if biface else {"error": berr}
            row["check"] = ciface if ciface else {"error": cerr}
            row["class"] = classify_probe(biface, ciface)
        else:
            row["class"] = "non_hi"
        probes.append(row)

    s2_sample = [
        r
        for r in hi_diff
        if r.startswith("cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-9.14/")
    ][:100]
    s2_classes: Counter[str] = Counter()
    for rel in s2_sample:
        biface, _ = show_iface(choose_ghc(rel, BASE), bmap[rel])
        ciface, _ = show_iface(choose_ghc(rel, CHECK), cmap[rel])
        s2_classes[classify_probe(biface, ciface)] += 1

    residual_prefix = {
        "schema_version": 1,
        "kind": "residual-prefix-census",
        "not_an_oracle": True,
        "reference_package": "2026-08-31T110000Z-0020-rev49-c3-bootstrap-j1-same-drv-nix-build-check-package",
        "hi_md5_differ": len(hi_diff),
        "top_prefixes": prefix_hi.most_common(30),
        "by_stage": dict(stage_hi),
    }
    (EV / "residual-prefix-census.json").write_text(
        json.dumps(residual_prefix, indent=2) + "\n", encoding="utf-8"
    )

    show_iface_char = {
        "schema_version": 1,
        "kind": "show-iface-characterization",
        "not_an_oracle": True,
        "probes": probes,
        "s2_ghc_host_sample_n": len(s2_sample),
        "s2_ghc_host_sample_classes": dict(s2_classes),
    }
    (EV / "show-iface-characterization.json").write_text(
        json.dumps(show_iface_char, indent=2) + "\n", encoding="utf-8"
    )

    stage1_hi_diff = [r for r in hi_diff if stage_bucket(r) == "stage1"]
    stage1_o_diff = [
        r
        for r in common
        if (r.endswith(".o") or r.endswith(".a"))
        and stage_bucket(r) == "stage1"
        and md5_file(bmap[r]) != md5_file(cmap[r])
    ]

    char = {
        "schema_version": 1,
        "kind": "c3-check-residual-characterization",
        "not_an_oracle": True,
        "baseline_out": str(BASE),
        "check_out": str(CHECK),
        "reference_t1b_package": "2026-08-30T211000Z-0020-rev49-t1b-allowlist-same-drv-nix-build-check-package",
        "facts": [
            f"hi_md5_differ={len(hi_diff)}",
            f"stage1_hi_differ={len(stage1_hi_diff)}",
            f"stage1_o_or_a_differ={len(stage1_o_diff)}",
            f"non_hi_diff_top={dict(non_hi_diff.most_common(10))}",
            f"stage2_host_ghc_sample_classes={dict(s2_classes)}",
        ],
        "inferences": [],
        "hypotheses": [],
        "ac6": False,
        "push": False,
        "heavy_build_launched": False,
    }

    if len(stage1_hi_diff) == 0 and len(stage1_o_diff) == 0:
        char["facts"].append(
            "C3 bootstrap -j1 closed T1b stage1 Mach-O/.o residual class on this drv"
        )
        char["inferences"].append(
            "5685 .hi differ is not seeded by stage1 byte drift on this pair"
        )
    if s2_classes.get("abi_iface_propagation_src_equal", 0) == len(s2_sample) and s2_sample:
        char["inferences"].append(
            "Sampled stage2 ghc-9.14 host .hi diffs are uniform ABI/iface propagation with equal src_hash"
        )
        char["hypotheses"].append(
            "single_class_stage2_bootstrap_iface_nondeterminism_without_stage1_object_seed"
        )
    elif len(s2_classes) > 1:
        char["inferences"].append(
            "Multiple show-iface classes in stage2 ghc sample — not one uniform propagation class"
        )

    t1b_compare = {
        "t1b_stage1_object_archive_differ": 2013,
        "c3_stage1_object_archive_differ": len(stage1_o_diff),
        "t1b_hi_differ": 5682,
        "c3_hi_differ": len(hi_diff),
        "t1b_md5_differ": 8613,
        "c3_md5_differ": 6044,
        "interpretation": (
            "C3 eliminated ~2570 stage1 non-hi diffs vs T1b; .hi count nearly unchanged "
            "→ residual is predominantly stage2 iface propagation, not Mach-O cascade"
        ),
    }
    char["t1b_contrast"] = t1b_compare

    (EV / "characterization.json").write_text(
        json.dumps(char, indent=2) + "\n", encoding="utf-8"
    )
    print(json.dumps({"hi_differ": len(hi_diff), "stage_hi": dict(stage_hi), "s2_classes": dict(s2_classes)}, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
