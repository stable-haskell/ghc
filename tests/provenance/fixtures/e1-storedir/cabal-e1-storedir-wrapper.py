#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E1 P-DET-STOREDIR: rewrite Cabal --store-dir only.

Do not rewrite --builddir. Do not add E2-E7 knobs.
Primary post-build falsifier is Paths_Cabal.hi nonce.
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
        i += 1
    os.execv(cabal, [cabal, "--offline", *new])


if __name__ == "__main__":
    main()
