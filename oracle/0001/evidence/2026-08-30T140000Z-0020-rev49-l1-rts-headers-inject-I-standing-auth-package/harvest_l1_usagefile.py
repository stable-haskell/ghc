#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Harvest L1 UsageFile shadow evidence + Cabal Paths guard.

Positive: NoRegs.hi UsageFile path for MachRegs.h uses
``.p-det-optp-out-stable/.../rts-headers.../MachRegs.h`` and excludes the
realization out hash from that include path.

Negative / guard: Paths_Cabal* remain eeee-only; Paths_alex/happy keep
realization hash (Option A not broadened).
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
SHADOW = b".p-det-optp-out-stable"
RTS = b"rts-headers"
MACH = b"MachRegs.h"
NOREGS_CANDIDATES = (
    "cabal-store/stage1/host/aarch64-apple-darwin/lib/ghc-9.14/GHC/Platform/NoRegs.hi",
    "stage1/build/host/aarch64-apple-darwin/ghc-9.14/build/GHC/Platform/NoRegs.hi",
)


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
            }
        )
    return rows


def extract_machregs_contexts(data: bytes, window: int = 160) -> list[str]:
    out = []
    start = 0
    while True:
        i = data.find(MACH, start)
        if i < 0:
            break
        s = max(0, i - window)
        e = min(len(data), i + len(MACH) + 8)
        chunk = data[s:e]
        printable = "".join(chr(b) if 32 <= b < 127 else "." for b in chunk)
        out.append(printable)
        start = i + len(MACH)
    return out


def analyze_noregs(hi: Path, out_hash: str) -> dict:
    data = hi.read_bytes()
    contexts = extract_machregs_contexts(data)
    out_b = out_hash.encode("ascii") if out_hash else b""
    # A MachRegs UsageFile is "shadow-clean" if some context has SHADOW+RTS+MACH
    # and that same context lacks the realization out hash.
    shadow_ok = False
    residual_out_in_machregs = False
    for ctx in contexts:
        cb = ctx.encode("ascii", errors="ignore")
        has_shadow = SHADOW in cb and RTS in cb and MACH in cb
        has_out = bool(out_b) and out_b in cb
        if has_shadow and not has_out:
            shadow_ok = True
        if has_out and RTS in cb and MACH in cb:
            residual_out_in_machregs = True
    # Also byte-scan: absolute /nix/store/<outhash>-.../rts-headers.../MachRegs.h
    abs_pat = (
        f"/nix/store/{out_hash}-{ORACLE}/".encode("ascii")
        + b""  # keep structure clear
    )
    # Prefer direct find of out_hash near rts-headers+MachRegs
    residual_byte = False
    if out_b:
        pos = 0
        while True:
            i = data.find(MACH, pos)
            if i < 0:
                break
            window = data[max(0, i - 200) : i + 20]
            if out_b in window and RTS in window:
                residual_byte = True
                break
            pos = i + len(MACH)
    return {
        "rel": str(hi),
        "md5": md5_file(hi),
        "machregs_context_count": len(contexts),
        "machregs_contexts": contexts[:6],
        "shadow_machregs_without_out_hash": shadow_ok,
        "residual_out_hash_near_machregs": residual_out_in_machregs or residual_byte,
        "has_shadow_marker": SHADOW in data,
        "has_rts_headers": RTS in data,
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

    noregs_hits = []
    for rel in NOREGS_CANDIDATES:
        p = out / rel
        if p.is_file():
            noregs_hits.append(analyze_noregs(p, out_hash))
    if not noregs_hits:
        # Fallback search
        for p in out.rglob("NoRegs.hi"):
            noregs_hits.append(analyze_noregs(p, out_hash))
            if len(noregs_hits) >= 4:
                break

    l1_ok = bool(noregs_hits) and all(
        r["shadow_machregs_without_out_hash"] and not r["residual_out_hash_near_machregs"]
        for r in noregs_hits
    )

    cabal_hs = scan_named_paths(out, CABAL_BASENAMES)
    tool_hs = scan_named_paths(out, TOOL_BASENAMES)
    cabal_hs_ok = bool(cabal_hs) and all(
        r["has_placeholder"] and not r["has_non_placeholder"] for r in cabal_hs
    )
    tools_real = bool(tool_hs) and all(
        (not r["has_placeholder"]) and r["has_non_placeholder"] for r in tool_hs
    )

    ok = l1_ok and cabal_hs_ok and tools_real
    report = {
        "schema_version": 1,
        "kind": "l1_rts_headers_inject_I_harvest",
        "not_an_oracle": True,
        "out": str(out),
        "out_hash": out_hash,
        "l1_usagefile_shadow_ok": l1_ok,
        "cabal_paths_placeholder_only": cabal_hs_ok,
        "tool_paths_keep_realization_hash": tools_real,
        "validation_ok": ok,
        "ac6": False,
        "noregs": noregs_hits,
        "cabal_paths_hs": cabal_hs,
        "tool_paths_hs": tool_hs,
    }
    report_path.parent.mkdir(parents=True, exist_ok=True)
    report_path.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    summary = {k: report[k] for k in report if k not in {"noregs", "cabal_paths_hs", "tool_paths_hs"}}
    print(json.dumps(summary, indent=2))
    return 0 if ok else 1


if __name__ == "__main__":
    raise SystemExit(main())
