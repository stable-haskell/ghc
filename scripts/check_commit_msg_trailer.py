#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Refuse a commit message that touches a lowering path without a line-start trailer.

Governor commit path (operator decision 2026-09-24): any commit whose changed
paths intersect ``tests.goal0005.test_order.LOWERING`` must carry a line-start
``Goal-0005-Category:`` trailer (same regex as ``test_order.TRAILER``). Mid-line
trailers do not count.

Usage:
  check_commit_msg_trailer.py --message-file MSG --paths PATH [PATH ...]
  check_commit_msg_trailer.py --message-file MSG --staged   # git diff --cached --name-only
  check_commit_msg_trailer.py --message-file MSG --commit SHA

Exit 0 when OK (no lowering paths, or trailer present). Exit 1 on refuse.
Prints one line to stdout on refuse; nothing on success unless ``--verbose``.
"""
from __future__ import annotations

import argparse
import re
import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tests" / "goal0005"))
from test_order import ID, LOWERING, TRAILER  # noqa: E402

# Note [B3 Python Tooling Perf]
# Single-pass O(N) lowering-path and trailer checks. The ``LOWERING``
# prefix list is indexed once into an exact-match set plus one
# ``str.startswith`` tuple (a single C-level scan per path instead of a
# Python-level loop per prefix), and the commit message is scanned for
# trailers once per ``check`` call instead of twice. Refusal messages,
# exit codes, and CLI surface are unchanged.
# See Note [B3 Python Tooling Perf].

# Exact paths (prefix with trailing "/" stripped) for O(1) lookup; the
# tuple form lets one str.startswith call test every prefix at once.
_LOWERING_EXACT: frozenset[str] = frozenset(p.rstrip("/") for p in LOWERING)
_LOWERING_PREFIXES: tuple[str, ...] = tuple(LOWERING)


def touches_lowering(paths: list[str]) -> list[str]:
    hit: list[str] = []
    for raw in paths:
        p = raw.replace("\\", "/")
        if p in _LOWERING_EXACT or p.startswith(_LOWERING_PREFIXES):
            hit.append(p)
    return hit


def line_start_trailers(message: str) -> list[str]:
    return TRAILER.findall(message)


def trailer_ids_or_none_ok(message: str) -> bool:
    """True when every line-start trailer names a P/N id or is ``none`` (test_order)."""
    trailers = line_start_trailers(message)
    if not trailers:
        return False
    ids = {i for t in trailers for i in ID.findall(t)}
    if ids:
        return True
    return any(t.strip().startswith("none") for t in trailers)


def has_line_start_trailer(message: str) -> bool:
    return bool(line_start_trailers(message))


def _trailer_ok(trailers: list[str]) -> bool:
    """True when line-start trailers name a P/N id or are ``none``."""
    if not trailers:
        return False
    ids = {i for t in trailers for i in ID.findall(t)}
    if ids:
        return True
    return any(t.strip().startswith("none") for t in trailers)


def check(message: str, paths: list[str]) -> str | None:
    """Return an error string if the commit must be refused, else None."""
    lowering = touches_lowering(paths)
    if not lowering:
        return None
    # Single scan: reuse one findall for both the presence and the id/none
    # checks instead of rescanning the message per predicate.
    trailers = line_start_trailers(message)
    if not trailers:
        return (
            f"refused: changes lowering path {lowering[0]} without a line-start "
            f"Goal-0005-Category: trailer"
        )
    if not _trailer_ok(trailers):
        return (
            f"refused: Goal-0005-Category trailer names no id and is not 'none' "
            f"(path {lowering[0]})"
        )
    return None


def staged_paths(repo: Path) -> list[str]:
    out = subprocess.run(
        ["git", "diff", "--cached", "--name-only", "-z"],
        cwd=repo,
        capture_output=True,
        check=True,
    ).stdout
    if not out:
        return []
    return [p.decode() for p in out.split(b"\0") if p]


def commit_paths(repo: Path, sha: str) -> list[str]:
    out = subprocess.run(
        ["git", "diff-tree", "--no-commit-id", "--name-only", "-r", "-z", sha],
        cwd=repo,
        capture_output=True,
        check=True,
    ).stdout
    if not out:
        return []
    return [p.decode() for p in out.split(b"\0") if p]


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--message-file", required=True, type=Path)
    ap.add_argument("--paths", nargs="*", default=[])
    ap.add_argument("--staged", action="store_true")
    ap.add_argument("--commit", metavar="SHA")
    ap.add_argument("--repo", type=Path, default=ROOT)
    ap.add_argument("--verbose", action="store_true")
    args = ap.parse_args(argv)

    message = args.message_file.read_text(encoding="utf-8", errors="replace")
    paths = list(args.paths)
    if args.staged:
        paths.extend(staged_paths(args.repo))
    if args.commit:
        paths.extend(commit_paths(args.repo, args.commit))

    err = check(message, paths)
    if err:
        print(err)
        return 1
    if args.verbose:
        print("ok")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
