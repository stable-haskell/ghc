#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Proposed E4 host-GHC farm (NOT wired into nix/native-ghc.nix).

P-DET-HOST-GHC-FARM (review 7d7a5a1 alternative):
- Dedicated $out/e4-host-ghc/bin wrap dir with sibling tool farm.
- Do NOT pass --with-hc-pkg or --with-build-hc-pkg.
- realpath every stage1 tool onto $out/cabal-store/stage1 before
  writing the ghc script or any symlink.
- Fail closed if realpath still contains a Nix sandbox nonce or is
  not under $out/cabal-store/stage1.
- Rewrite --with-compiler to the wrap ghc only. Leave
  --with-build-compiler unchanged.
- Strip leaked --ghc-options -fobject-determinism. Keep E3 filemap.
- No recursive wrap. No E5-E7.

Rejected parent P-DET-HOST-GHC-WRAP (9852f9b / 7d7a5a1) appended
--with-hc-pkg and exec'd the given GHC1 path (NIX_BUILD_TOP symlink).
"""
from __future__ import annotations

import os

WRAP_BIN_REL = os.path.join("e4-host-ghc", "bin")
OBJDET = "-fobject-determinism"
NONCE_NEEDLE = "/nix/var/nix/builds/"
STAGE1_STORE_PREFIX = os.path.join("cabal-store", "stage1")

# Cabal 3.17 compilerProgramDb guessToolFromGhcPath names.
CABAL_GUESSED_FROM_GHC = ("ghc-pkg", "hsc2hs", "haddock", "hpc", "runghc")
CABAL_REQUIRED_FROM_GHC = ("ghc-pkg",)

# Realized E3 stage1 bindir (xikqjf9z cabal-store/stage1/.../bin),
# excluding ghc which becomes the wrap script.
STAGE1_BIN_SIBLINGS = (
    "deriveConstants",
    "genapply",
    "genprimopcode",
    "ghc-pkg",
    "ghc-toolchain-bin",
    "hsc2hs",
    "unlit",
)


def object_determinism_flag() -> str:
    return OBJDET


def contains_sandbox_nonce(path: str) -> bool:
    return NONCE_NEEDLE in path.replace("\\", "/")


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


def with_build_hc_pkg_value(argv: list[str]) -> str | None:
    return _flag_value(argv, "--with-build-hc-pkg")


def wrap_bin_dir(out: str) -> str:
    return os.path.join(out, WRAP_BIN_REL)


def wrap_ghc_path(out: str) -> str:
    return os.path.join(wrap_bin_dir(out), "ghc")


def is_wrap_ghc_path(path: str | None, out: str) -> bool:
    if path is None:
        return False
    return os.path.normpath(path) == os.path.normpath(wrap_ghc_path(out))


def is_stage1_ghc14_given(path: str | None) -> bool:
    """True for Makefile GHC1 / E1-E2 store paths. False for wrap dir and 9.8.4."""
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


def cabal_store_stage1_prefix(out: str) -> str:
    return os.path.realpath(os.path.join(out, STAGE1_STORE_PREFIX))


def resolve_stage1_realpath(given: str | None, out: str) -> str | None:
    """realpath onto $out/cabal-store/stage1. None if nonce remains or prefix misses."""
    if given is None:
        return None
    try:
        real = os.path.realpath(given)
    except OSError:
        return None
    if contains_sandbox_nonce(real):
        return None
    prefix = cabal_store_stage1_prefix(out)
    posix_real = real.replace("\\", "/")
    posix_prefix = prefix.replace("\\", "/").rstrip("/")
    if posix_real == posix_prefix or posix_real.startswith(posix_prefix + "/"):
        return real
    return None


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


def plan_host_farm(argv: list[str], out: str) -> list[str]:
    """Pure argv transform. Never adds --with-hc-pkg. No IO."""
    if not is_build_invocation(argv):
        return list(argv)
    compiler = with_compiler_value(argv)
    if is_wrap_ghc_path(compiler, out):
        return strip_object_determinism_ghc_options(list(argv))
    if not is_stage1_ghc14_given(compiler):
        return list(argv)
    new = strip_object_determinism_ghc_options(list(argv))
    new = _replace_flag(new, "--with-compiler", wrap_ghc_path(out))
    return new


def wrapper_script(real_ghc: str) -> str:
    if contains_sandbox_nonce(real_ghc):
        raise ValueError("wrapper_script: real_ghc still contains sandbox nonce")
    return (
        "#!/bin/sh\n"
        "# SPDX-License-Identifier: Apache-2.0\n"
        f'exec "{real_ghc}" {OBJDET} "$@"\n'
    )


def sibling_names(real_ghc: str) -> list[str]:
    directory = os.path.dirname(real_ghc)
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


def materialize_host_farm(given_ghc: str, wrap_bin: str, out: str) -> dict:
    """Write wrap dir from realpath($out/cabal-store/stage1) tools only."""
    real_ghc = resolve_stage1_realpath(given_ghc, out)
    if real_ghc is None:
        raise ValueError("materialize_host_farm: compiler is not a nonce-free stage1 ghc")
    os.makedirs(wrap_bin, exist_ok=True)
    ghc = os.path.join(wrap_bin, "ghc")
    with open(ghc, "w", encoding="utf-8") as fh:
        fh.write(wrapper_script(real_ghc))
    os.chmod(ghc, 0o755)
    src_dir = os.path.dirname(real_ghc)
    linked: list[str] = []
    for name in sibling_names(real_ghc):
        src = os.path.join(src_dir, name)
        dest = os.path.join(wrap_bin, name)
        real_src = os.path.realpath(src)
        if contains_sandbox_nonce(real_src):
            raise ValueError(f"materialize_host_farm: sibling {name} realpath has nonce")
        if os.path.lexists(dest):
            os.remove(dest)
        os.symlink(real_src, dest)
        linked.append(name)
    return {"real_ghc": real_ghc, "siblings": linked}


def scan_nonce(root: str, extra_needles: tuple[str, ...] = ()) -> list[dict]:
    needles = (NONCE_NEEDLE, *extra_needles)
    hits: list[dict] = []

    def hit(kind: str, path: str, text: str) -> None:
        for needle in needles:
            if needle and needle in text:
                hits.append({"kind": kind, "path": path, "needle": needle})

    for dirpath, dirnames, filenames in os.walk(root, followlinks=False):
        hit("dir", dirpath, dirpath)
        for name in dirnames + filenames:
            p = os.path.join(dirpath, name)
            hit("path", p, p)
            if os.path.islink(p):
                target = os.readlink(p)
                hit("symlink-target", p, target)
                try:
                    hit("symlink-realpath", p, os.path.realpath(p))
                except OSError:
                    pass
            elif os.path.isfile(p):
                try:
                    with open(p, encoding="utf-8", errors="replace") as fh:
                        data = fh.read()
                except OSError:
                    continue
                hit("content", p, data)
    return hits


if __name__ == "__main__":
    raise SystemExit("proposed helper; not a cabal driver")
