#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""043000Z Option A: stable placeholder for Paths_*.hs $out store hash.

Rewrites only Paths_*.hs compile inputs so Cabal-generated absolute install
dirs do not embed the realization-specific nix out hash. Placeholder is a
fixed 32-char store hash under the same oracle package name. Not a general
path framework. No telemetry.

045000Z: callers must apply this to the *original* Paths_*.hs paths (user
argv + initial cwd) *before* optp shadowing. Rewriting a post-shadow copy
breaks optp's byte-identity check on the next ghc invocation.
"""
from __future__ import annotations

import os
import re
from pathlib import Path

ORACLE_OUT_NAME = "ghc-jvm-native-oracle-9.14"
PLACEHOLDER_HASH = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee"
PLACEHOLDER_STORE = f"/nix/store/{PLACEHOLDER_HASH}-{ORACLE_OUT_NAME}"
# Any realization of this oracle package (baseline or --check alternate).
ORACLE_STORE_RE = re.compile(
    rf"/nix/store/[0-9a-z]{{32}}-{re.escape(ORACLE_OUT_NAME)}"
)


def is_paths_hs_name(name: str) -> bool:
    base = os.path.basename(name)
    return base.startswith("Paths_") and base.endswith(".hs")


def placeholderize_paths_hs_text(text: str) -> tuple[str, int]:
    """Replace oracle $out store roots with PLACEHOLDER_STORE. Returns (text, n)."""
    count = 0

    def _sub(_m: re.Match[str]) -> str:
        nonlocal count
        count += 1
        return PLACEHOLDER_STORE

    return ORACLE_STORE_RE.sub(_sub, text), count


def should_rewrite_paths_hs(path: str | Path) -> bool:
    p = Path(path)
    return p.is_file() and is_paths_hs_name(p.name)


def rewrite_paths_hs_file(path: str | Path) -> dict:
    """Rewrite one Paths_*.hs in place. No-op if no oracle store roots."""
    p = Path(path)
    if not should_rewrite_paths_hs(p):
        return {"path": str(p), "rewritten": False, "replacements": 0, "reason": "not_paths_hs"}
    raw = p.read_text(encoding="utf-8", errors="surrogateescape")
    new, n = placeholderize_paths_hs_text(raw)
    if n == 0:
        return {"path": str(p), "rewritten": False, "replacements": 0, "reason": "no_oracle_store"}
    if new == raw:
        return {"path": str(p), "rewritten": False, "replacements": 0, "reason": "already_placeholder"}
    p.write_text(new, encoding="utf-8", errors="surrogateescape")
    return {"path": str(p), "rewritten": True, "replacements": n, "reason": "ok"}


def collect_paths_hs_from_argv(argv: list[str], cwd: str) -> list[str]:
    """Haskell source inputs on argv that are Paths_*.hs files."""
    found: list[str] = []
    seen: set[str] = set()
    for a in argv:
        if not a or a.startswith("-"):
            continue
        # response files are not Paths sources
        if a.startswith("@"):
            continue
        if not is_paths_hs_name(a):
            continue
        path = a if os.path.isabs(a) else os.path.join(cwd, a)
        try:
            real = os.path.realpath(path)
        except OSError:
            continue
        if real in seen:
            continue
        if os.path.isfile(real):
            seen.add(real)
            found.append(real)
    return found


def apply_paths_out_placeholder(argv: list[str], cwd: str) -> list[dict]:
    """Rewrite Paths_*.hs compile inputs referenced by argv. Returns per-file results."""
    results: list[dict] = []
    for path in collect_paths_hs_from_argv(argv, cwd):
        results.append(rewrite_paths_hs_file(path))
    return results
