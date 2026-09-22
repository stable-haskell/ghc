#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail while any W0.3 Nix→fast stopgap marker remains under BUILD_ROOT.

GATE-STOPGAP / WAVE0-CLOSE SG-1: the wave-plan gate path is ``nix build``.
Markers under ``BUILD_ROOT/W0.3-NIX-OFFLINE-FALLBACK-*.txt`` mean a module
was built via ``jvm_module_build_fast`` instead. This leaf stays red until
W0.3j (nixpkgs pin or dev-shell JDK) retires the stopgap. Visible is the point.
"""
from __future__ import annotations

import os
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]


def build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT", ".build")
    p = Path(raw)
    return p if p.is_absolute() else (ROOT / p).resolve()


def fallback_markers(root: Path) -> list[Path]:
    if not root.is_dir():
        return []
    return sorted(root.glob("W0.3-NIX-OFFLINE-FALLBACK-*.txt"))


def main() -> int:
    root = build_root()
    markers = fallback_markers(root)
    if not markers:
        print(f"nix-gate-path-check: OK (no W0.3 fallback markers under {root})")
        return 0
    print(
        "nix-gate-path-check: FAIL — Nix gate path diverted to *-fast stopgap",
        file=sys.stderr,
    )
    print(f"BUILD_ROOT={root}", file=sys.stderr)
    print(f"markers={len(markers)} (retire via W0.3j-nix-jvm-module-pin)", file=sys.stderr)
    for m in markers:
        print(f"  MARKER {m}", file=sys.stderr)
        try:
            body = m.read_text(encoding="utf-8").strip()
        except OSError as exc:
            print(f"    (unreadable: {exc})", file=sys.stderr)
            continue
        for line in body.splitlines():
            print(f"    {line}", file=sys.stderr)
    return 1


if __name__ == "__main__":
    raise SystemExit(main())
