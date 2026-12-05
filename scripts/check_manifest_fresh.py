#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail when tracked content commits landed after the last MANIFEST refresh.

ADR 0014 §6 / wave plan §6.4: the governor refreshes ``MANIFEST.json`` and
``SHA256SUMS`` in every integration commit. A silent skip leaves validate red
until a batch regen (G2, 2026-09-23). This leaf fails as soon as HEAD has any
content commit after the tip that last touched ``MANIFEST.json``.

Live enforcement belongs on ``make ready`` only (PG-1 / POSTHOC-a14384a0):
``make check`` / foundation-tests must not require a fresh MANIFEST on every
WP branch. Hermetic behaviour is covered by unit tests on a temporary git repo.
"""
from __future__ import annotations

import argparse
import subprocess
import sys
from pathlib import Path

DEFAULT_ROOT = Path(__file__).resolve().parents[1]

MANIFEST = "MANIFEST.json"
HASH_FILES = frozenset({"MANIFEST.json", "SHA256SUMS"})

#: Fail-closed ceiling (seconds) for every git probe. A hung git must
#: report FAIL loudly instead of wedging the readiness gate forever.
GIT_TIMEOUT_S = 60


def run(root: Path, *args: str) -> subprocess.CompletedProcess[str]:
    # May raise OSError (git missing/unexecutable) or TimeoutExpired;
    # check() maps those to FAIL fail-closed. A git that runs but exits
    # non-zero (e.g. rev-parse outside a work tree) still returns normally
    # so the "not a git repository yet" OK path keeps working.
    return subprocess.run(
        args,
        cwd=root,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=GIT_TIMEOUT_S,
    )


def check(root: Path) -> int:
    # Transport failures (missing git, hung git) fail closed here; the
    # inner body keeps its historical return codes byte-identical.
    try:
        return _check_inner(root)
    except (OSError, subprocess.TimeoutExpired) as exc:
        print(
            "manifest-fresh-check: FAIL — git probe failed: %s" % (exc,),
            file=sys.stderr,
        )
        return 1


def _check_inner(root: Path) -> int:
    if run(root, "git", "rev-parse", "--is-inside-work-tree").returncode != 0:
        print("manifest-fresh-check: OK (not a git repository yet)")
        return 0

    last = run(root, "git", "log", "-1", "--format=%H", "--", MANIFEST)
    if last.returncode != 0 or not last.stdout.strip():
        print(
            "manifest-fresh-check: FAIL — no commit touches MANIFEST.json",
            file=sys.stderr,
        )
        return 1
    tip = last.stdout.strip()

    # Commits after the last MANIFEST-touching commit (exclusive tip..HEAD).
    after = run(root, "git", "rev-list", "--reverse", f"{tip}..HEAD")
    if after.returncode != 0:
        print(
            "manifest-fresh-check: FAIL — cannot list commits after "
            f"MANIFEST tip {tip[:8]}",
            file=sys.stderr,
        )
        return 1
    shas = [s for s in after.stdout.splitlines() if s]
    if not shas:
        print(
            f"manifest-fresh-check: OK (MANIFEST tip is HEAD {tip[:8]})"
        )
        return 0

    offenders: list[str] = []
    for sha in shas:
        names = run(
            root, "git", "diff-tree", "--no-commit-id", "--name-only", "-r", sha
        )
        if names.returncode != 0:
            print(
                f"manifest-fresh-check: FAIL — cannot list files for {sha[:8]}",
                file=sys.stderr,
            )
            return 1
        changed = {p for p in names.stdout.splitlines() if p}
        content = changed - HASH_FILES
        if content:
            subj = run(root, "git", "log", "-1", "--format=%s", sha)
            summary = subj.stdout.strip() if subj.returncode == 0 else ""
            offenders.append(f"{sha[:8]} {summary}".rstrip())

    if not offenders:
        # Only hash-file commits after tip — unusual but not a drift.
        print(
            "manifest-fresh-check: OK "
            f"({len(shas)} hash-only commit(s) after MANIFEST tip {tip[:8]})"
        )
        return 0

    # Single-pass output: one buffered write carries the identical bytes
    # instead of one syscall per offender line.
    sys.stderr.write(
        "manifest-fresh-check: FAIL — content commits after last MANIFEST "
        f"refresh ({tip[:8]}); run `make hashes` and include MANIFEST.json / "
        "SHA256SUMS in the integration commit (ADR 0014 §6)\n"
        + "".join(f"  {line}\n" for line in offenders)
    )
    return 1


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--root",
        type=Path,
        default=DEFAULT_ROOT,
        help="repository root to inspect (default: checkout containing this script)",
    )
    args = parser.parse_args(argv)
    return check(args.root.resolve())


if __name__ == "__main__":
    raise SystemExit(main())
