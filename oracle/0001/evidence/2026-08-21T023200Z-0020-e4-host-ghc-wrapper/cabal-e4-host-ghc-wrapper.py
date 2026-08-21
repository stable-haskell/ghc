#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Proposed E4 host-GHC wrap (NOT wired into nix/native-ghc.nix).

P-DET-HOST-GHC-WRAP: on a Cabal build whose --with-compiler is the
stage1 GHC 9.14, rewrite that path to $out/e4-host-ghc/bin/ghc, a
dedicated wrapper that execs the real compiler with
-fobject-determinism. Symlink sibling tools from the real compiler
directory (ghc-pkg, hsc2hs, runghc, haddock, hpc, ...). Pass
--with-hc-pkg to the wrap-dir ghc-pkg when missing. Do not rewrite
--with-build-compiler. Do not inject --ghc-options -fobject-determinism
(that channel leaks to build: units). Keep E3 --ghc-options
-optc-ffile-prefix-map. Do not add E5-E7.

This module is evidence. Live nix/cabal-e1-storedir-wrapper.py still
uses the failed --ghc-options injection.
"""
from __future__ import annotations

import os


WRAP_BIN_REL = os.path.join("e4-host-ghc", "bin")
OBJDET = "-fobject-determinism"
GHC_PKG = "ghc-pkg"


def object_determinism_flag() -> str:
    return OBJDET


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
            "--with-hc-pkg",
            "--with-build-hc-pkg",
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


def _flag_value(argv: list[str], name: str) -> str | None:
    i = 0
    prefix = name + "="
    while i < len(argv):
        arg = argv[i]
        if arg == name:
            if i + 1 >= len(argv):
                return None
            val = argv[i + 1]
            if val == "" or val.startswith("-"):
                return None
            return val
        if arg.startswith(prefix):
            val = arg.split("=", 1)[1]
            return None if val == "" else val
        i += 1
    return None


def with_compiler_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-compiler")


def with_build_compiler_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-build-compiler")


def with_hc_pkg_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-hc-pkg")


def is_stage1_ghc14_compiler(path: str | None) -> bool:
    if path is None:
        return False
    posix = path.replace("\\", "/").strip().rstrip("/")
    if not posix.endswith("/bin/ghc"):
        return False
    if "ghc-9.8.4" in posix:
        return False
    if "/e4-host-ghc/" in posix:
        return False
    if "/stage1/store/" in posix:
        return True
    if "/cabal-store/stage1/" in posix:
        return True
    return False


def wrap_bin_dir(out: str) -> str:
    return os.path.join(out, WRAP_BIN_REL)


def wrap_ghc_path(out: str) -> str:
    return os.path.join(wrap_bin_dir(out), "ghc")


def wrap_ghc_pkg_path(out: str) -> str:
    return os.path.join(wrap_bin_dir(out), GHC_PKG)


def _replace_flag(argv: list[str], name: str, new_val: str) -> list[str]:
    new: list[str] = []
    i = 0
    prefix = name + "="
    replaced = False
    while i < len(argv):
        arg = argv[i]
        if arg == name and i + 1 < len(argv):
            new.extend([name, new_val])
            i += 2
            replaced = True
            continue
        if arg.startswith(prefix):
            new.append(prefix + new_val)
            i += 1
            replaced = True
            continue
        new.append(arg)
        i += 1
    if not replaced:
        new.extend([name, new_val])
    return new


def strip_object_determinism_ghc_options(argv: list[str]) -> list[str]:
    new: list[str] = []
    i = 0
    while i < len(argv):
        arg = argv[i]
        if arg == "--ghc-options" and i + 1 < len(argv) and argv[i + 1] == OBJDET:
            i += 2
            continue
        if arg == "--ghc-options=" + OBJDET:
            i += 1
            continue
        new.append(arg)
        i += 1
    return new


def plan_host_wrap(argv: list[str], out: str) -> list[str]:
    """Return Cabal argv for the proposed host-only wrap. Pure; no IO."""
    if not is_build_invocation(argv):
        return list(argv)
    compiler = with_compiler_value(argv)
    if not is_stage1_ghc14_compiler(compiler):
        return list(argv)
    new = strip_object_determinism_ghc_options(list(argv))
    new = _replace_flag(new, "--with-compiler", wrap_ghc_path(out))
    if with_hc_pkg_value(new) is None:
        new = [*new, "--with-hc-pkg", wrap_ghc_pkg_path(out)]
    return new


def wrapper_script(real_ghc: str) -> str:
    return (
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec "{real_ghc}" {OBJDET} "$@"\n'
    )


def sibling_names(compiler_path: str) -> list[str]:
    directory = os.path.dirname(compiler_path)
    names: list[str] = []
    try:
        entries = os.listdir(directory)
    except OSError:
        return names
    for name in sorted(entries):
        if name in {"ghc", "ghc.py"}:
            continue
        names.append(name)
    return names


def materialize_host_wrap(real_ghc: str, wrap_bin: str) -> None:
    """Create wrap dir: ghc script plus symlinks to every sibling tool."""
    os.makedirs(wrap_bin, exist_ok=True)
    ghc = os.path.join(wrap_bin, "ghc")
    with open(ghc, "w", encoding="utf-8") as fh:
        fh.write(wrapper_script(real_ghc))
    os.chmod(ghc, 0o755)
    src_dir = os.path.dirname(real_ghc)
    for name in sibling_names(real_ghc):
        dest = os.path.join(wrap_bin, name)
        if os.path.lexists(dest):
            continue
        os.symlink(os.path.join(src_dir, name), dest)


if __name__ == "__main__":
    raise SystemExit("proposed helper; not a cabal driver")
