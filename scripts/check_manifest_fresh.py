#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Fail when tracked content commits landed after the last MANIFEST refresh.

ADR 0014 §6 / wave plan §6.4: the governor refreshes ``MANIFEST.json`` and
``SHA256SUMS`` in every integration commit. A silent skip leaves validate red
until a batch regen (G2, 2026-09-23). This leaf fails as soon as HEAD has any
content commit after the tip that last touched ``MANIFEST.json``.
"""
from __future__ import annotations

import subprocess
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

MANIFEST = "MANIFEST.json"
HASH_FILES = frozenset({"MANIFEST.json", "SHA256SUMS"})


def run(*args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        args,
        cwd=ROOT,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )


def main() -> int:
    if run("git", "rev-parse", "--is-inside-work-tree").returncode != 0:
        print("manifest-fresh-check: OK (not a git repository yet)")
        return 0

    last = run("git", "log", "-1", "--format=%H", "--", MANIFEST)
    if last.returncode != 0 or not last.stdout.strip():
        print(
            "manifest-fresh-check: FAIL — no commit touches MANIFEST.json",
            file=sys.stderr,
        )
        return 1
    tip = last.stdout.strip()

    # Commits after the last MANIFEST-touching commit (exclusive tip..HEAD).
    after = run("git", "rev-list", "--reverse", f"{tip}..HEAD")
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
        names = run("git", "diff-tree", "--no-commit-id", "--name-only", "-r", sha)
        if names.returncode != 0:
            print(
                f"manifest-fresh-check: FAIL — cannot list files for {sha[:8]}",
                file=sys.stderr,
            )
            return 1
        changed = {p for p in names.stdout.splitlines() if p}
        content = changed - HASH_FILES
        if content:
            subj = run("git", "log", "-1", "--format=%s", sha)
            summary = subj.stdout.strip() if subj.returncode == 0 else ""
            offenders.append(f"{sha[:8]} {summary}".rstrip())

    if not offenders:
        # Only hash-file commits after tip — unusual but not a drift.
        print(
            "manifest-fresh-check: OK "
            f"({len(shas)} hash-only commit(s) after MANIFEST tip {tip[:8]})"
        )
        return 0

    print(
        "manifest-fresh-check: FAIL — content commits after last MANIFEST "
        f"refresh ({tip[:8]}); run `make hashes` and include MANIFEST.json / "
        "SHA256SUMS in the integration commit (ADR 0014 §6)",
        file=sys.stderr,
    )
    for line in offenders:
        print(f"  {line}", file=sys.stderr)
    return 1


if __name__ == "__main__":
    raise SystemExit(main())
