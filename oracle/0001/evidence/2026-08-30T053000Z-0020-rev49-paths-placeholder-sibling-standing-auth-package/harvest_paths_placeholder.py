#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Harvest Option A placeholder evidence: Paths_*.hs/.hi/.o must use eeee only."""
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


def md5_file(p: Path) -> str:
    h = hashlib.md5()
    h.update(p.read_bytes())
    return h.hexdigest()


def scan_text_paths(root: Path) -> list[dict]:
    rows = []
    for p in sorted(root.rglob("Paths_*.hs")):
        try:
            text = p.read_text(encoding="utf-8", errors="surrogateescape")
        except OSError:
            continue
        hashes = sorted(set(STORE_RE.findall(text)))
        rows.append(
            {
                "rel": str(p.relative_to(root)),
                "kind": "hs",
                "md5": md5_file(p),
                "store_hashes": hashes,
                "has_placeholder": PLACEHOLDER in hashes,
                "has_non_placeholder": any(h != PLACEHOLDER for h in hashes),
                "n_oracle_roots": len(STORE_RE.findall(text)),
            }
        )
    return rows


def scan_bin_artifacts(root: Path, out_hash: str) -> dict:
    """Scan Paths_*.hi / Paths_*.o (and dyn variants) for placeholder vs out hash."""
    out_b = out_hash.encode("ascii") if out_hash else b""
    kinds = (".hi", ".o", ".dyn_hi", ".dyn_o")
    n = 0
    with_eeee = 0
    with_out = 0
    samples_eeee: list[str] = []
    samples_out: list[str] = []
    samples_neither: list[str] = []
    for p in root.rglob("*"):
        if not p.is_file():
            continue
        name = p.name
        if not name.startswith("Paths_"):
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
        if not has_e and not has_o and len(samples_neither) < 8:
            samples_neither.append(rel)
    return {
        "paths_artifact_count": n,
        "artifacts_with_placeholder": with_eeee,
        "artifacts_with_out_hash": with_out,
        "all_scanned_have_placeholder": n > 0 and with_eeee == n,
        "any_scanned_have_out_hash": with_out > 0,
        "sample_eeee": samples_eeee,
        "sample_out_hash": samples_out,
        "sample_neither": samples_neither,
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
    hs_rows = scan_text_paths(out)
    bin_stats = scan_bin_artifacts(out, out_hash)
    cabal_hs = [r for r in hs_rows if "Paths_Cabal.hs" in r["rel"]]
    hs_ok = bool(hs_rows) and all(
        r["has_placeholder"] and not r["has_non_placeholder"] for r in hs_rows
    )
    hs_out_absent = not any(out_hash in r["store_hashes"] for r in hs_rows)
    art_ok = (
        bin_stats["paths_artifact_count"] > 0
        and bin_stats["all_scanned_have_placeholder"]
        and not bin_stats["any_scanned_have_out_hash"]
    )
    ok = hs_ok and hs_out_absent and art_ok
    report = {
        "schema_version": 1,
        "kind": "option_a_paths_placeholder_harvest_v2",
        "not_an_oracle": True,
        "out": str(out),
        "out_hash": out_hash,
        "placeholder_hash": PLACEHOLDER,
        "paths_hs_count": len(hs_rows),
        "all_paths_hs_use_placeholder_only": hs_ok,
        "out_hash_appears_in_any_paths_hs": not hs_out_absent,
        "bin_artifacts": bin_stats,
        "cabal_paths_hs": cabal_hs,
        "host_cabal_hs_sample": [
            r for r in cabal_hs if "/host/" in r["rel"] or r["rel"].startswith("host/")
        ][:8],
        "validation_ok": ok,
        "all_paths_hs": hs_rows,
    }
    report_path.parent.mkdir(parents=True, exist_ok=True)
    report_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    summary = {k: report[k] for k in report if k != "all_paths_hs"}
    print(json.dumps(summary, indent=2))
    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
