#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Keep a work-package build out of another checkout's BUILD_ROOT.

A linked worktree that inherits ``BUILD_ROOT=<main>/.build`` compiles its
sources into the main checkout. That is how a W1.8 ``Primops`` class
(``registerSparkFamily``) landed in the main ``ghc-jvm-compiler.jar``.
"""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path


def resolve_build_root(repo: Path) -> Path:
    """Absolute BUILD_ROOT. Relative values resolve against ``repo``.

    A path inside a different worktree of this repository is refused.
    The main checkout may use its own ``.build``. A work package may use
    its own worktree ``.build`` or a scratch directory outside every checkout.
    """
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        p = Path(raw)
        if not p.is_absolute():
            p = repo / p
        p = p.resolve()
    else:
        p = (repo / ".build").resolve()
    assert_isolated(repo, p)
    return p


def assert_isolated(repo: Path, build: Path) -> None:
    foreign = foreign_checkout(build, repo, other_worktrees(repo))
    if foreign is None:
        return
    raise SystemExit(
        f"REFUSE: BUILD_ROOT {build} is inside checkout {foreign}, "
        f"not this tree {repo.resolve()}. "
        "Work-package builds use that worktree's .build or a scratch "
        "path outside every checkout."
    )


def foreign_checkout(build: Path, repo: Path, others: list[Path]) -> Path | None:
    """Return the other checkout that contains ``build``, if any."""
    build = build.resolve()
    repo = repo.resolve()
    for other in others:
        other = other.resolve()
        if other == repo:
            continue
        if build == other or other in build.parents:
            return other
    return None


def other_worktrees(repo: Path) -> list[Path]:
    """Linked worktrees other than ``repo``. Empty when git cannot answer."""
    try:
        proc = subprocess.run(
            ["git", "-C", str(repo), "worktree", "list", "--porcelain"],
            capture_output=True,
            text=True,
            timeout=30,
            check=False,
        )
    except (OSError, subprocess.TimeoutExpired):
        return []
    if proc.returncode != 0:
        return []
    repo = repo.resolve()
    found: list[Path] = []
    for line in proc.stdout.splitlines():
        if not line.startswith("worktree "):
            continue
        path = Path(line[len("worktree ") :]).resolve()
        if path != repo:
            found.append(path)
    return found


def main(argv: list[str] | None = None) -> int:
    repo = Path(__file__).resolve().parents[1]
    try:
        root = resolve_build_root(repo)
    except SystemExit as exc:
        print(exc, file=sys.stderr)
        return 1
    print(root)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
