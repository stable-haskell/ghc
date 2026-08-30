#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Harvest Option A placeholder evidence (Cabal-scoped after 090000Z).

Validates Paths_Cabal*.hs/.hi/.o use eeee only (no realization hash).
Requires Paths_alex / Paths_happy to retain the realization hash (not eeee).
"""
from __future__ import annotations

import hashlib
import json
import re
import sys
from pathlib import Path

PLACEHOLDER = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"
ORACLE = "ghc-jvm-native-oracle-9.14"
STORE_RE = re.compile(rf"/nix/store/([0-9a-z]{{32}})-{re.escape(ORACLE)}")
PLACEHOLDER_B = PLACEHOLDER.encode("ascii")
CABAL_BASENAMES = frozenset({"Paths_Cabal.hs", "Paths_Cabal_syntax.hs"})
TOOL_BASENAMES = frozenset({"Paths_alex.hs", "Paths_happy.hs"})


def md5_file(p: Path) -> str:
    h = hashlib.md5()
    h.update(p.read_bytes())
    return h.hexdigest()


def scan_named_paths(root: Path, basenames: frozenset[str]) -> list[dict]:
    rows = []
    for p in sorted(root.rglob("Paths_*.hs")):
        if p.name not in basenames:
            continue
        try:
            text = p.read_text(encoding="utf-8", errors="surrogateescape")
        except OSError:
            continue
        hashes = sorted(set(STORE_RE.findall(text)))
        rows.append(
            {
                "rel": str(p.relative_to(root)),
                "kind": "hs",
                "name": p.name,
                "md5": md5_file(p),
                "store_hashes": hashes,
                "has_placeholder": PLACEHOLDER in hashes,
                "has_non_placeholder": any(h != PLACEHOLDER for h in hashes),
                "n_oracle_roots": len(STORE_RE.findall(text)),
            }
        )
    return rows


def scan_bin_artifacts(root: Path, out_hash: str, name_prefixes: tuple[str, ...]) -> dict:
    out_b = out_hash.encode("ascii") if out_hash else b""
    kinds = (".hi", ".o", ".dyn_hi", ".dyn_o")
    n = 0
    with_eeee = 0
    with_out = 0
    samples_eeee: list[str] = []
    samples_out: list[str] = []
    for p in root.rglob("*"):
        if not p.is_file():
            continue
        name = p.name
        if not any(name.startswith(pref) for pref in name_prefixes):
            continue
        if not any(name.endswith(k) for k in kinds):
            continue
        n += 1
        try:
            data = p.read_bytes()
        except OSError:
            continue
        has_e = PLACEHOLDER_B in data
        has_o = bool(out_b) and out_b in data
        rel = str(p.relative_to(root))
        if has_e:
            with_eeee += 1
            if len(samples_eeee) < 12:
                samples_eeee.append(rel)
        if has_o:
            with_out += 1
            if len(samples_out) < 12:
                samples_out.append(rel)
    return {
        "paths_artifact_count": n,
        "artifacts_with_placeholder": with_eeee,
        "artifacts_with_out_hash": with_out,
        "all_scanned_have_placeholder": n > 0 and with_eeee == n,
        "any_scanned_have_out_hash": with_out > 0,
        "sample_eeee": samples_eeee,
        "sample_out_hash": samples_out,
    }


def main() -> int:
    if len(sys.argv) != 3:
        print(f"usage: {sys.argv[0]} <out-store-path> <report.json>", file=sys.stderr)
        return 2
    out = Path(sys.argv[1])
    report_path = Path(sys.argv[2])
    if not out.is_dir():
        print(f"missing out: {out}", file=sys.stderr)
        return 1
    out_hash = out.name.split("-", 1)[0] if out.name else ""
    cabal_hs = scan_named_paths(out, CABAL_BASENAMES)
    tool_hs = scan_named_paths(out, TOOL_BASENAMES)
    cabal_bin = scan_bin_artifacts(out, out_hash, ("Paths_Cabal", "Paths_Cabal_syntax"))
    tool_bin = scan_bin_artifacts(out, out_hash, ("Paths_alex", "Paths_happy"))

    cabal_hs_ok = bool(cabal_hs) and all(
        r["has_placeholder"] and not r["has_non_placeholder"] for r in cabal_hs
    )
    cabal_out_absent = not any(out_hash in r["store_hashes"] for r in cabal_hs)
    cabal_art_ok = (
        cabal_bin["paths_artifact_count"] > 0
        and cabal_bin["all_scanned_have_placeholder"]
        and not cabal_bin["any_scanned_have_out_hash"]
    )
    tools_real = bool(tool_hs) and all(
        (not r["has_placeholder"]) and r["has_non_placeholder"] for r in tool_hs
    )
    tools_bin_real = (
        tool_bin["paths_artifact_count"] == 0
        or (
            tool_bin["artifacts_with_out_hash"] == tool_bin["paths_artifact_count"]
            and tool_bin["artifacts_with_placeholder"] == 0
        )
    )
    ok = cabal_hs_ok and cabal_out_absent and cabal_art_ok and tools_real and tools_bin_real
    report = {
        "schema_version": 1,
        "kind": "option_a_paths_placeholder_harvest_v3_cabal_scoped",
        "not_an_oracle": True,
        "out": str(out),
        "out_hash": out_hash,
        "placeholder_hash": PLACEHOLDER,
        "cabal_paths_hs_count": len(cabal_hs),
        "cabal_paths_hs_placeholder_only": cabal_hs_ok,
        "cabal_out_hash_absent": cabal_out_absent,
        "cabal_bin_artifacts": cabal_bin,
        "tool_paths_hs_count": len(tool_hs),
        "tool_paths_keep_realization_hash": tools_real,
        "tool_bin_artifacts": tool_bin,
        "tools_bin_keep_realization_hash": tools_bin_real,
        "validation_ok": ok,
        "cabal_paths_hs": cabal_hs,
        "tool_paths_hs": tool_hs,
    }
    report_path.parent.mkdir(parents=True, exist_ok=True)
    report_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(json.dumps({k: report[k] for k in report if k not in {"cabal_paths_hs", "tool_paths_hs"}}, indent=2))
    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
