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

053000Z: Cabal --make often passes bare Paths_* module names with -i autogen
dirs rather than Paths_*.hs file tokens; discovery must cover -i dirs and
bare module tokens as well as explicit .hs paths.

090000Z: rewriting *all* Paths_*.hs broke alex/happy datadir lookup (placeholder
store path does not exist). Residual iface class is Paths_Cabal*; only those
modules are placeholderized. Build-tool Paths stay realization-real.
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
# Residual class stage1_paths_cabal_out_store_hash_self_reference.
PLACEHOLDER_PATHS_BASENAMES = frozenset(
    {
        "Paths_Cabal.hs",
        "Paths_Cabal_syntax.hs",
    }
)


def is_paths_hs_name(name: str) -> bool:
    base = os.path.basename(name)
    return base.startswith("Paths_") and base.endswith(".hs")


def is_placeholder_target_paths_hs(name: str) -> bool:
    """True only for Cabal Paths modules in the residual iface class."""
    return os.path.basename(name) in PLACEHOLDER_PATHS_BASENAMES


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
    return p.is_file() and is_placeholder_target_paths_hs(p.name)


def rewrite_paths_hs_file(path: str | Path) -> dict:
    """Rewrite one allowlisted Paths_*.hs in place. No-op if no oracle store roots."""
    p = Path(path)
    if not p.is_file() or not is_paths_hs_name(p.name):
        return {"path": str(p), "rewritten": False, "replacements": 0, "reason": "not_paths_hs"}
    if not is_placeholder_target_paths_hs(p.name):
        return {
            "path": str(p),
            "rewritten": False,
            "replacements": 0,
            "reason": "not_placeholder_target",
        }
    raw = p.read_text(encoding="utf-8", errors="surrogateescape")
    new, n = placeholderize_paths_hs_text(raw)
    if n == 0:
        return {"path": str(p), "rewritten": False, "replacements": 0, "reason": "no_oracle_store"}
    if new == raw:
        return {"path": str(p), "rewritten": False, "replacements": 0, "reason": "already_placeholder"}
    p.write_text(new, encoding="utf-8", errors="surrogateescape")
    return {"path": str(p), "rewritten": True, "replacements": n, "reason": "ok"}


def collect_idirs_from_argv(argv: list[str], cwd: str) -> list[str]:
    """Collect -i include directories from ghc argv (attached and split forms)."""
    dirs: list[str] = []
    seen: set[str] = set()
    i = 0
    while i < len(argv):
        a = argv[i]
        raw: str | None = None
        if a == "-i" and i + 1 < len(argv) and not argv[i + 1].startswith("-"):
            raw = argv[i + 1]
            i += 2
        elif a.startswith("-i") and len(a) > 2 and not a.startswith("-i@"):
            # Attached -iPATH (Cabal emits one -i per dir; colon lists not split).
            raw = a[2:]
            i += 1
        else:
            i += 1
            continue
        if raw is None:
            continue
        path = raw if os.path.isabs(raw) else os.path.join(cwd, raw)
        try:
            real = os.path.realpath(path)
        except OSError:
            continue
        if not os.path.isdir(real) or real in seen:
            continue
        seen.add(real)
        dirs.append(real)
    return dirs


def is_paths_module_token(tok: str) -> bool:
    """Bare module name Paths_* (no dots, no path separators)."""
    if not tok or tok.startswith("-") or tok.startswith("@"):
        return False
    if "/" in tok or "\\" in tok or "." in tok:
        return False
    return tok.startswith("Paths_") and tok[6:].replace("_", "").isalnum()


def collect_paths_hs_from_argv(argv: list[str], cwd: str) -> list[str]:
    """Allowlisted Paths_*.hs compile inputs: explicit .hs, -i dirs, bare modules."""
    found: list[str] = []
    seen: set[str] = set()

    def _add(path: str) -> None:
        try:
            real = os.path.realpath(path)
        except OSError:
            return
        if real in seen or not os.path.isfile(real):
            return
        if not is_placeholder_target_paths_hs(real):
            return
        seen.add(real)
        found.append(real)

    for a in argv:
        if not a or a.startswith("-") or a.startswith("@"):
            continue
        if is_paths_hs_name(a):
            path = a if os.path.isabs(a) else os.path.join(cwd, a)
            _add(path)

    idirs = collect_idirs_from_argv(argv, cwd)
    for d in idirs:
        try:
            for name in os.listdir(d):
                if is_placeholder_target_paths_hs(name):
                    _add(os.path.join(d, name))
        except OSError:
            continue

    for a in argv:
        if not is_paths_module_token(a):
            continue
        if not is_placeholder_target_paths_hs(a + ".hs"):
            continue
        for d in idirs:
            _add(os.path.join(d, a + ".hs"))

    return found


def apply_paths_out_placeholder(argv: list[str], cwd: str) -> list[dict]:
    """Rewrite Paths_*.hs compile inputs referenced by argv. Returns per-file results."""
    results: list[dict] = []
    for path in collect_paths_hs_from_argv(argv, cwd):
        results.append(rewrite_paths_hs_file(path))
    return results
