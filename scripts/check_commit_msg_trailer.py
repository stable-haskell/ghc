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
from test_order import LOWERING, TRAILER  # noqa: E402


def touches_lowering(paths: list[str]) -> list[str]:
    hit: list[str] = []
    for p in paths:
        p = p.replace("\\", "/")
        for prefix in LOWERING:
            if p == prefix.rstrip("/") or p.startswith(prefix):
                hit.append(p)
                break
    return hit


def has_line_start_trailer(message: str) -> bool:
    return TRAILER.search(message) is not None


def check(message: str, paths: list[str]) -> str | None:
    """Return an error string if the commit must be refused, else None."""
    lowering = touches_lowering(paths)
    if not lowering:
        return None
    if has_line_start_trailer(message):
        return None
    return (
        f"refused: changes lowering path {lowering[0]} without a line-start "
        f"Goal-0005-Category: trailer"
    )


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
