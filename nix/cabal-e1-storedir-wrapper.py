#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E1+E2: rewrite Cabal --store-dir and --builddir.

P-DET-STOREDIR E1: --store-dir -> $out/cabal-store/stageN.
P-DET-BUILDDIR E2: --builddir -> $out/stageN.
Do not add E3-E7 knobs.
"""
from __future__ import annotations

import os
import sys


def map_store_dir(val: str, out: str) -> str:
    posix = val.replace("\\", "/").rstrip("/")
    if posix.endswith("/stage1/store"):
        return os.path.join(out, "cabal-store", "stage1")
    if posix.endswith("/stage2/store"):
        return os.path.join(out, "cabal-store", "stage2")
    if posix.endswith("/stage3/store"):
        return os.path.join(out, "cabal-store", "stage3")
    return os.path.join(out, "cabal-store")


def map_builddir(val: str, out: str) -> str:
    posix = val.replace("\\", "/").rstrip("/")
    if posix.endswith("/stage1"):
        return os.path.join(out, "stage1")
    if posix.endswith("/stage2"):
        return os.path.join(out, "stage2")
    if posix.endswith("/stage3"):
        return os.path.join(out, "stage3")
    return os.path.join(out, "stage")


def rewrite_argv(argv: list[str], out: str) -> list[str]:
    new: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--store-dir" and i + 1 < len(argv):
            dest = map_store_dir(argv[i + 1], out)
            new.extend(["--store-dir", dest])
            i += 2
            continue
        if arg.startswith("--store-dir="):
            dest = map_store_dir(arg.split("=", 1)[1], out)
            new.append("--store-dir=" + dest)
            i += 1
            continue
        if arg == "--builddir" and i + 1 < len(argv):
            dest = map_builddir(argv[i + 1], out)
            new.extend(["--builddir", dest])
            i += 2
            continue
        if arg.startswith("--builddir="):
            dest = map_builddir(arg.split("=", 1)[1], out)
            new.append("--builddir=" + dest)
            i += 1
            continue
        new.append(arg)
        i += 1
    return new


def main() -> None:
    cabal = os.environ["GHC_JVM_CABAL"]
    out = os.environ["out"]
    new = rewrite_argv(sys.argv[1:], out)
    i = 0
    while i < len(new):
        if new[i] == "--store-dir" and i + 1 < len(new):
            os.makedirs(new[i + 1], exist_ok=True)
        elif new[i].startswith("--store-dir="):
            os.makedirs(new[i].split("=", 1)[1], exist_ok=True)
        elif new[i] == "--builddir" and i + 1 < len(new):
            os.makedirs(new[i + 1], exist_ok=True)
        elif new[i].startswith("--builddir="):
            os.makedirs(new[i].split("=", 1)[1], exist_ok=True)
        i += 1
    os.execv(cabal, [cabal, "--offline", *new])


if __name__ == "__main__":
    main()
