#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail-closed GHC-internal import boundary (Goal 0002 AC2).

Paths that MAY import GHC internals: ``patches/ghc/`` (the Goal 0002 adapter
overlay). Paths that may NOT: ``backend/`` and ``runtime/`` (general
backend / RTS). Those deny roots must exist and contain at least one
scanned file; an empty scan is a fail, not a green skip.

Forbidden needle: a GHC compiler-internal module name
(``GHC.Stg``, ``GHC.Core``, ``GHC.Cmm``, ``GHC.Driver``, ``GHC.Types``,
``GHC.Builtin``, ``GHC.Iface``, ``GHC.Tc``, ``GHC.Hs``, ``GHC.Unit``,
``GHC.StgToCmm``, ``GHC.StgToJS``). ``GHC.Internal`` in oracle STG dumps
is not scanned; deny-roots are backend/runtime only.

Exit 0: deny-roots scanned, no forbidden needle.
Exit 2: missing root, empty scan, or forbidden needle (named).
Exit 1: usage.
"""
from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

ALLOW = ("patches/ghc/",)
# backend/ is the general-backend tree (Goal 0004). It MUST exist and be
# non-empty so the check cannot pass by scanning nothing. runtime/ is
# scanned too when present (Goal 0005+); a missing runtime/ is not a pass
# of that root, it is "not yet in the tree".
DENY_REQUIRED = ("backend/",)
DENY_OPTIONAL = ("runtime/",)
DENY = DENY_REQUIRED
SKIP_PARTS = {".git", "observed", "build", "__pycache__"}
# 2026-09-06 AC10 review, F9. '.refuse' was missing, so the AC3 Cmm scan
# reported scanned=6 over a seven-file emit tree: the six .txt files hold
# 20-21 bytes each ('ACCEPT module=Cn') and the ONLY file with content --
# C7Reject.refuse, which carries the refusal reason -- was skipped. AC3 was
# demonstrated over near-empty templates.
SCAN_SUFFIX = {
    ".hs", ".hs-boot", ".hsc", ".py", ".java", ".md", ".txt", ".refuse",
}

#: Files where a `GHC.X` token really is a module reference, so the allowlist
#: rule below applies. Prose in .md/.txt naming GHC.Core is not a dependency
#: and keeps the needle behaviour instead.
HS_SUFFIX = {".hs", ".hs-boot", ".hsc"}

#: A qualified GHC module reference.
GHC_MODULE = re.compile(r"\bGHC(?:\.[A-Z][A-Za-z0-9_']*)+")

#: 2026-09-06 AC10 review, F4. FORBIDDEN below is a twelve-prefix DENYLIST, and
#: a finite denylist cannot express "no GHC internals". GHC.Exts.Heap -- the
#: canonical route to info tables and raw closure payloads from ordinary
#: Haskell, via getClosureData and StgInfoTable -- matched none of the twelve,
#: and neither did GHC.Plugins, GHC.Runtime.Heap.Layout, GHC.Linker.Types,
#: GHC.ByteCode.Types or GHC.Utils.Outputable.
#:
#: Empty on purpose. The general backend is meant to have NO GHC dependency, so
#: every entry added here is a documented exception, not a convenience.
ALLOWED_GHC_MODULES: frozenset[str] = frozenset()
FORBIDDEN = (
    "GHC.Stg",
    "GHC.StgToCmm",
    "GHC.StgToJS",
    "GHC.Core",
    "GHC.Cmm",
    "GHC.Driver",
    "GHC.Types",
    "GHC.Builtin",
    "GHC.Iface",
    "GHC.Tc",
    "GHC.Hs",
    "GHC.Unit",
)

# Adapter-output prohibition (Goal 0002 AC3). Distinct from GHC-internal
# import needles. Injected as a whole token in emit files.
CMM_FORBIDDEN = (
    "Cmm.Reg",
    "HpLim",
    "SpLim",
    "INFO_TBL",
    "tables-next-to-code",
    "BYTE_OFF",
    "callerSaves",
    "VanillaReg",
    "StgReg.Sp",
)


def iter_files(root: Path) -> list[Path]:
    out: list[Path] = []
    if not root.is_dir():
        return out
    for p in sorted(root.rglob("*")):
        if not p.is_file():
            continue
        if any(part in SKIP_PARTS for part in p.parts):
            continue
        if p.suffix.lower() not in SCAN_SUFFIX:
            continue
        out.append(p)
    return out


def scan_file(
    path: Path, needles: tuple[str, ...] = FORBIDDEN
) -> list[tuple[int, str]]:
    hits: list[tuple[int, str]] = []
    text = path.read_text(encoding="utf-8", errors="replace")
    for i, line in enumerate(text.splitlines(), 1):
        for needle in needles:
            if needle in line:
                hits.append((i, needle))
    return hits


def ghc_module_hits(path: Path) -> list[tuple[int, str]]:
    """GHC module references in a Haskell source that are not allowlisted."""
    if path.suffix not in HS_SUFFIX:
        return []
    text = path.read_text(encoding="utf-8", errors="replace")
    hits: list[tuple[int, str]] = []
    for i, line in enumerate(text.splitlines(), 1):
        for m in GHC_MODULE.finditer(line):
            if m.group(0) not in ALLOWED_GHC_MODULES:
                hits.append((i, m.group(0)))
    return hits


def check_scan(
    repo: Path,
    rel_root: str,
    needles: tuple[str, ...],
    hit_prefix: str,
    pass_msg: str,
) -> int:
    """Fail-closed scan of one root. Missing/empty is non-zero."""
    root = repo / rel_root.rstrip("/")
    if not root.is_dir():
        print(
            f"FAIL-CLOSED: MISSING_DENY_ROOT {rel_root} (empty scan is not a pass)",
            file=sys.stderr,
        )
        return 2
    files = iter_files(root)
    if not files:
        print(
            f"FAIL-CLOSED: EMPTY_SCAN {rel_root} no scannable files",
            file=sys.stderr,
        )
        return 2
    hits: list[str] = []
    for f in files:
        for line, needle in scan_file(f, needles):
            rel_f = f.relative_to(repo).as_posix()
            hits.append(f"{hit_prefix} path={rel_f} line={line} needle={needle}")
    if hits:
        for h in hits:
            print(h, file=sys.stderr)
        print(f"FAIL-CLOSED: {len(hits)} forbidden hit(s)", file=sys.stderr)
        return 2
    print(f"PASS: scanned={len(files)} root={rel_root} {pass_msg}")
    return 0


def effective_deny(repo: Path, deny: tuple[str, ...] | None = None) -> tuple[str, ...]:
    if deny:
        return deny
    roots = list(DENY_REQUIRED)
    for rel in DENY_OPTIONAL:
        if (repo / rel.rstrip("/")).is_dir():
            roots.append(rel)
    return tuple(roots)


def check(repo: Path, deny: tuple[str, ...] | None = None) -> int:
    scanned = 0
    hits: list[str] = []
    deny = effective_deny(repo, deny)
    for rel in deny:
        root = repo / rel.rstrip("/")
        if not root.is_dir():
            print(
                f"FAIL-CLOSED: MISSING_DENY_ROOT {rel} (empty scan is not a pass)",
                file=sys.stderr,
            )
            return 2
        files = iter_files(root)
        if not files:
            print(
                f"FAIL-CLOSED: EMPTY_SCAN {rel} no scannable files",
                file=sys.stderr,
            )
            return 2
        for f in files:
            scanned += 1
            for line, needle in scan_file(f, FORBIDDEN) + ghc_module_hits(f):
                rel_f = f.relative_to(repo).as_posix()
                hits.append(
                    f"FORBIDDEN_GHC_INTERNAL path={rel_f} line={line} needle={needle}"
                )
    if scanned < 1:
        print("FAIL-CLOSED: EMPTY_SCAN no files", file=sys.stderr)
        return 2
    if hits:
        for h in hits:
            print(h, file=sys.stderr)
        print(f"FAIL-CLOSED: {len(hits)} forbidden GHC-internal hit(s)", file=sys.stderr)
        return 2
    print(f"PASS: scanned={scanned} deny={','.join(deny)} no GHC-internal import")
    return 0


def main(argv: list[str]) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--repo", type=Path, required=True)
    p.add_argument(
        "--deny",
        action="append",
        default=[],
        help="deny-root relative to --repo (repeatable). Default backend/ runtime/",
    )
    p.add_argument(
        "--print-paths",
        action="store_true",
        help="print allow/deny boundary and exit 0 without scanning",
    )
    p.add_argument(
        "--cmm-root",
        default=None,
        help="scan this repo-relative root for Cmm-level tokens (AC3)",
    )
    args = p.parse_args(argv)
    deny = tuple(args.deny) if args.deny else None
    if args.cmm_root:
        return check_scan(
            args.repo,
            args.cmm_root,
            CMM_FORBIDDEN,
            "FORBIDDEN_CMM",
            "no Cmm-level token",
        )
    if args.print_paths:
        eff = effective_deny(args.repo, deny)
        print("allow=" + ",".join(ALLOW))
        print("deny=" + ",".join(eff))
        return 0
    return check(args.repo, deny)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
