#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Harvest Option A Paths_* placeholder evidence from a realized native-ghc out."""
from __future__ import annotations

import hashlib
import json
import os
import re
import sys
from pathlib import Path

PLACEHOLDER = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"
ORACLE = "ghc-jvm-native-oracle-9.14"
STORE_RE = re.compile(rf"/nix/store/([0-9a-z]{{32}})-{re.escape(ORACLE)}")


def md5_file(p: Path) -> str:
    h = hashlib.md5()
    h.update(p.read_bytes())
    return h.hexdigest()


def scan_paths_hs(root: Path) -> list[dict]:
    rows = []
    for p in sorted(root.rglob("Paths_*.hs")):
        text = p.read_text(encoding="utf-8", errors="surrogateescape")
        hashes = sorted(set(STORE_RE.findall(text)))
        rows.append(
            {
                "rel": str(p.relative_to(root)),
                "md5": md5_file(p),
                "store_hashes": hashes,
                "has_placeholder": PLACEHOLDER in hashes,
                "has_non_placeholder": any(h != PLACEHOLDER for h in hashes),
                "n_oracle_roots": len(STORE_RE.findall(text)),
            }
        )
    return rows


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
    rows = scan_paths_hs(out)
    host = [r for r in rows if "/host/" in r["rel"] or r["rel"].startswith("host/")]
    cabal_host = [r for r in rows if "Paths_Cabal.hs" in r["rel"]]
    ok_all_placeholder = bool(rows) and all(r["has_placeholder"] and not r["has_non_placeholder"] for r in rows)
    report = {
        "schema_version": 1,
        "kind": "option_a_paths_placeholder_harvest",
        "not_an_oracle": True,
        "out": str(out),
        "out_hash": out_hash,
        "placeholder_hash": PLACEHOLDER,
        "paths_hs_count": len(rows),
        "all_paths_hs_use_placeholder_only": ok_all_placeholder,
        "out_hash_appears_in_any_paths_hs": any(out_hash in r["store_hashes"] for r in rows),
        "cabal_paths": cabal_host,
        "host_paths_sample": host[:20],
        "all_paths": rows,
    }
    report_path.parent.mkdir(parents=True, exist_ok=True)
    report_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(json.dumps({k: report[k] for k in report if k != "all_paths"}, indent=2))
    return 0 if ok_all_placeholder and not report["out_hash_appears_in_any_paths_hs"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
