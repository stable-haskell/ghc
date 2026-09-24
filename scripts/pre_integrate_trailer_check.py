#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pre-integrate: every commit in base..tip that touches LOWERING has a line-start trailer.

Governor integration procedure (operator IWFU on W1.GOV-trailer-check e2df45ea):
run this over ``master..tip`` **before** fast-forwarding a Spec-touching tip.

Usage:
  pre_integrate_trailer_check.py --base MASTER --tip TIP
  pre_integrate_trailer_check.py --range MASTER..TIP

Exit 0 when every commit in the range that touches a lowering path has a
line-start ``Goal-0005-Category:`` trailer. Exit 1 on the first refusal;
prints each checked SHA and any error line.
"""
from __future__ import annotations

import argparse
import subprocess
import sys
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
from check_commit_msg_trailer import check, commit_paths  # noqa: E402


def rev_list(repo: Path, base: str, tip: str) -> list[str]:
    out = subprocess.run(
        ["git", "rev-list", "--reverse", f"{base}..{tip}"],
        cwd=repo,
        capture_output=True,
        text=True,
        check=True,
    ).stdout
    return [ln.strip() for ln in out.splitlines() if ln.strip()]


def commit_message(repo: Path, sha: str) -> str:
    return subprocess.run(
        ["git", "log", "-1", "--format=%B", sha],
        cwd=repo,
        capture_output=True,
        text=True,
        check=True,
    ).stdout


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--repo", type=Path, default=ROOT)
    ap.add_argument("--base")
    ap.add_argument("--tip")
    ap.add_argument("--range", dest="rev_range", help="BASE..TIP shorthand")
    args = ap.parse_args(argv)

    if args.rev_range:
        if ".." not in args.rev_range:
            print("refused: --range needs BASE..TIP", file=sys.stderr)
            return 2
        base, tip = args.rev_range.split("..", 1)
    elif args.base and args.tip:
        base, tip = args.base, args.tip
    else:
        print("refused: need --base/--tip or --range BASE..TIP", file=sys.stderr)
        return 2

    shas = rev_list(args.repo, base, tip)
    if not shas:
        print(f"pre-integrate-trailer-check: empty range {base}..{tip} (ok)")
        return 0

    failures = 0
    for sha in shas:
        msg = commit_message(args.repo, sha)
        paths = commit_paths(args.repo, sha)
        err = check(msg, paths)
        short = sha[:8]
        if err:
            print(f"{short}: {err}")
            failures += 1
        else:
            print(f"{short}: ok")
    if failures:
        print(f"pre-integrate-trailer-check: {failures} failure(s) in {base}..{tip}")
        return 1
    print(f"pre-integrate-trailer-check: {len(shas)} commit(s) ok in {base}..{tip}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
