#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Copy untracked gate inputs into a worktree (D10). Never creates a .cache symlink."""
from __future__ import annotations

import argparse
import os
import shutil
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]

# Listed explicitly in make worktree-bootstrap / BUILD-LAYOUT.md (B3-3).
# Never whole .cache; never a symlink.
GATE_INPUTS: tuple[tuple[str, str], ...] = (
    ("file", "patches/ghc/sentinel/build/Sentinel.o"),
    ("file", "patches/ghc/sentinel/build/Sentinel.hi"),
    (
        "file",
        "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/Hub.o",
    ),
    (
        "file",
        "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/Hub.o",
    ),
    (
        "file",
        ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/"
        "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc",
    ),
    (
        "dir",
        ".cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14",
    ),
)


def copy_file(src: Path, dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists() or dest.is_symlink():
        if dest.is_dir() and not dest.is_symlink():
            raise SystemExit(f"REFUSE: destination is a directory: {dest}")
        dest.unlink()
    # copy2 follows symlinks on the source and writes a regular file.
    shutil.copy2(src, dest, follow_symlinks=True)
    if dest.is_symlink():
        dest.unlink()
        raise SystemExit(f"REFUSE: destination became a symlink: {dest}")


def copy_tree(src: Path, dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists() or dest.is_symlink():
        if dest.is_symlink():
            dest.unlink()
        elif dest.is_dir():
            shutil.rmtree(dest)
        else:
            dest.unlink()
    # dirs_exist_ok=False; we removed dest above. follow_symlinks=True so the
    # tree is materialised as regular files (never a symlink farm).
    shutil.copytree(src, dest, symlinks=False, ignore_dangling_symlinks=False)
    if dest.is_symlink():
        shutil.rmtree(dest, ignore_errors=True)
        raise SystemExit(f"REFUSE: destination became a symlink: {dest}")


def main(argv: list[str] | None = None) -> int:
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument(
        "--donor",
        type=Path,
        default=None,
        help="Donor tree that already holds the gate products (required unless GHC_JVM_DONOR is set)",
    )
    p.add_argument(
        "--dest",
        type=Path,
        default=ROOT,
        help="Destination worktree root (default: this repository)",
    )
    p.add_argument(
        "--also-cache",
        action="store_true",
        help="REFUSED: historical hazard; keeping the flag to fail closed with a clear message",
    )
    p.add_argument(
        "--list-inputs",
        action="store_true",
        help="Print GATE_INPUTS (kind\\trelpath) and exit 0",
    )
    args = p.parse_args(argv)

    if args.list_inputs:
        for kind, rel in GATE_INPUTS:
            print(f"{kind}\t{rel}")
        return 0

    if args.also_cache:
        print(
            "REFUSE: worktree-bootstrap must never create or copy a .cache symlink "
            "(D10 / IF-2). Copy only the listed gate inputs.",
            file=sys.stderr,
        )
        return 2

    donor = args.donor
    if donor is None:
        env = os.environ.get("GHC_JVM_DONOR")
        if not env:
            print(
                "usage: worktree_bootstrap.py --donor /path/to/main-tree "
                "(or set GHC_JVM_DONOR)",
                file=sys.stderr,
            )
            return 2
        donor = Path(env)
    donor = donor.resolve()
    dest = args.dest.resolve()

    if not donor.is_dir():
        print(f"REFUSE: donor is not a directory: {donor}", file=sys.stderr)
        return 2
    if dest == donor:
        print("REFUSE: dest must differ from donor", file=sys.stderr)
        return 2

    missing: list[str] = []
    for kind, rel in GATE_INPUTS:
        src = donor / rel
        if kind == "file":
            if not src.is_file():
                missing.append(rel)
                continue
            copy_file(src, dest / rel)
        elif kind == "dir":
            if not src.is_dir():
                missing.append(rel)
                continue
            copy_tree(src, dest / rel)
        else:
            raise SystemExit(f"internal: unknown GATE_INPUTS kind {kind!r}")
        print(f"copied {rel}")

    if missing:
        for rel in missing:
            print(f"missing donor product: {rel}", file=sys.stderr)
        return 1

    # Hard refuse if a prior operator left a .cache symlink in dest.
    cache = dest / ".cache"
    if cache.is_symlink():
        print(
            f"REFUSE: {cache} is a symlink; remove it before relying on this worktree "
            "(worktree-bootstrap will not create or replace .cache).",
            file=sys.stderr,
        )
        return 2

    print("worktree-bootstrap: ok")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
