#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E1-E4: rewrite Cabal --store-dir/--builddir; inject C file-prefix-map
and GHC -fobject-determinism.

P-DET-STOREDIR E1: --store-dir -> $out/cabal-store/stageN.
P-DET-BUILDDIR E2: --builddir -> $out/stageN.
P-DET-C-FILEMAP E3: on cabal build, --ghc-options
-optc-ffile-prefix-map=${NIX_BUILD_TOP}=/build.
P-DET-OBJECT-DETERMINISM E4: on cabal build, --ghc-options
-fobject-determinism only when --with-compiler is the stage1
GHC 9.14 (not bootstrap ghc-9.8.4).
Do not add E5-E7 knobs.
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


def c_filemap_flag(nix_build_top: str) -> str:
    top = nix_build_top.replace("\\", "/").rstrip("/")
    return f"-optc-ffile-prefix-map={top}=/build"


def is_build_invocation(argv: list[str]) -> bool:
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg in (
            "--store-dir",
            "--builddir",
            "--logs-dir",
            "--ghc-options",
            "--project-file",
            "--with-compiler",
            "--with-build-compiler",
            "--remote-repo-cache",
        ) and i + 1 < len(argv):
            i += 2
            continue
        if arg.startswith("--"):
            i += 1
            continue
        if arg == "build":
            return True
        i += 1
    return False


def inject_c_filemap(argv: list[str], nix_build_top: str) -> list[str]:
    if not is_build_invocation(argv):
        return list(argv)
    flag = c_filemap_flag(nix_build_top)
    if flag in argv:
        return list(argv)
    return [*argv, "--ghc-options", flag]


def object_determinism_flag() -> str:
    return "-fobject-determinism"


def with_compiler_value(argv: list[str]) -> str | None:
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--with-compiler":
            if i + 1 >= len(argv):
                return None
            val = argv[i + 1]
            if val == "" or val.startswith("-"):
                return None
            return val
        if arg.startswith("--with-compiler="):
            val = arg.split("=", 1)[1]
            if val == "":
                return None
            return val
        i += 1
    return None


def is_stage1_ghc14_compiler(path: str | None) -> bool:
    if path is None:
        return False
    posix = path.replace("\\", "/").strip().rstrip("/")
    if not posix.endswith("/bin/ghc"):
        return False
    if "ghc-9.8.4" in posix:
        return False
    if "/stage1/store/" in posix:
        return True
    if "/cabal-store/stage1/" in posix:
        return True
    return False


def inject_object_determinism(argv: list[str]) -> list[str]:
    if not is_build_invocation(argv):
        return list(argv)
    if not is_stage1_ghc14_compiler(with_compiler_value(argv)):
        return list(argv)
    flag = object_determinism_flag()
    ghc_opts = [
        argv[i + 1]
        for i, arg in enumerate(argv)
        if arg == "--ghc-options" and i + 1 < len(argv)
    ]
    if flag in ghc_opts or flag in argv:
        return list(argv)
    return [*argv, "--ghc-options", flag]


def main() -> None:
    cabal = os.environ["GHC_JVM_CABAL"]
    out = os.environ["out"]
    top = os.environ.get("NIX_BUILD_TOP")
    if not top:
        print("E3 P-DET-C-FILEMAP: NIX_BUILD_TOP is unset", file=sys.stderr)
        sys.exit(2)
    new = inject_object_determinism(
        inject_c_filemap(rewrite_argv(sys.argv[1:], out), top)
    )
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
