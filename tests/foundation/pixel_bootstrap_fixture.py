#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Shared pixel-bootstrap fixture (Goal 0037 cutover); import-safe.

Base tests call ``stage_env(tmp, repo, env)`` from ``base_env`` and wrap
every make/gmake stub body with ``make_stub(body)``.  The prepended shell
honours the actual make argv variables (``BUILD_ROOT=``, ``PREFIX=``,
``EXE_GHC=``/``GHC_JVM_EXE_GHC=``, libdir spellings, boot-jar and
``PRODUCTION_BOOT_CAPTURE=``) wherever they appear (``PYTHON=`` may lead),
writes production outputs at those paths, never exits early, and leaves
the original body/logic/diagnostics intact.  Only sh builtins plus
mkdir/cp/ln/chmod/rm/printf (already on the fixture PATH) are used.
"""
from __future__ import annotations
import os, stat
from pathlib import Path

# _PB_* names never shadow the original body.  Every action is guarded on
# a non-empty arg; existing dirs/files/symlinks degrade to idempotent
# overwrites (fresh-prefix repeats never wedge).  install-demo writes the
# exact layout pixel_remote_bootstrap.sh verifies (byte-identical regular
# executable bin/ghc, alias symlink, lib/settings, boot.jar, JarMain,
# bcprov jar, native.json, LICENSE).
_PREPEND = r"""_PB_BR=""; _PB_PF=""; _PB_EXE=""; _PB_BJ=""; _PB_LIB=""; _PB_CAP=""
for _pb_a in "$@"; do case "$_pb_a" in
  BUILD_ROOT=*) _PB_BR="${_pb_a#BUILD_ROOT=}" ;;
  PREFIX=*) _PB_PF="${_pb_a#PREFIX=}" ;;
  EXE_GHC=*) _PB_EXE="${_pb_a#EXE_GHC=}" ;;
  GHC_JVM_EXE_GHC=*) [ -n "${_pb_a#GHC_JVM_EXE_GHC=}" ] && _PB_EXE="${_pb_a#GHC_JVM_EXE_GHC=}" ;;
  GHC_JVM_PRODUCTION_BOOT_JAR=*) _PB_BJ="${_pb_a#GHC_JVM_PRODUCTION_BOOT_JAR=}" ;;
  GHC_LIBDIR=*) _PB_LIB="${_pb_a#GHC_LIBDIR=}" ;;
  GHC_JVM_GHC_LIBDIR=*) [ -n "${_pb_a#GHC_JVM_GHC_LIBDIR=}" ] && _PB_LIB="${_pb_a#GHC_JVM_GHC_LIBDIR=}" ;;
  PRODUCTION_BOOT_CAPTURE=*) _PB_CAP="${_pb_a#PRODUCTION_BOOT_CAPTURE=}" ;;
esac; done
if [ -n "$_PB_CAP" ]; then
  mkdir -p "$_PB_CAP/docs"
  printf '{"module":"X"}\n' > "$_PB_CAP/docs/X.jstg.json"
  printf '{"module":"GHC.Internal.Prim.Panic"}\n' > "$_PB_CAP/GHC.Internal.Prim.Panic.jstg.json"
fi
for _pb_a in "$@"; do case "$_pb_a" in
  prepare-boot-archive-data)
    if [ -n "$_PB_BR" ]; then
      mkdir -p "$_PB_BR/boot-archive"
      printf 'jar\n' > "$_PB_BR/boot-archive/boot-archive.jar"
      printf 'producer=production-boot-jar\n' > "$_PB_BR/boot-archive/producer-evidence.txt"
      printf 'r\n' > "$_PB_BR/boot-archive/production-boot-producer-receipt.sha256"
    fi ;;
  install-demo)
    if [ -n "$_PB_PF" ]; then
      _PB_L="$_PB_PF/libexec/ghc-jvm"
      mkdir -p "$_PB_PF/bin" "$_PB_L/deps" "$_PB_L/rts-classes/ghcjvm/rts" "$_PB_L/nativedir" "$_PB_L/licenses"
      if [ -n "$_PB_EXE" ] && [ -f "$_PB_EXE" ]; then
        [ -L "$_PB_PF/bin/ghc" ] && rm -f "$_PB_PF/bin/ghc"
        cp "$_PB_EXE" "$_PB_PF/bin/ghc" && chmod 755 "$_PB_PF/bin/ghc"
      fi
      ln -sf ghc "$_PB_PF/bin/jvm-unknown-java25-ghc"
      if [ -n "$_PB_LIB" ] && [ -d "$_PB_LIB" ] && { [ -L "$_PB_L/lib" ] || [ ! -e "$_PB_L/lib" ]; }; then
        ln -sf "$_PB_LIB" "$_PB_L/lib"
      fi
      if [ ! -s "$_PB_L/lib/settings" ]; then mkdir -p "$_PB_L/lib"; printf 'x\n' > "$_PB_L/lib/settings"; fi
      if [ -n "$_PB_BJ" ] && [ -f "$_PB_BJ" ]; then cp "$_PB_BJ" "$_PB_L/boot.jar"; fi
      printf 'c\n' > "$_PB_L/rts-classes/ghcjvm/rts/JarMain.class"
      printf 'b\n' > "$_PB_L/deps/bcprov-jdk18on-1.83.jar"
      printf '{"sha256":"x"}\n' > "$_PB_L/nativedir/native.json"
      printf 'Apache-2.0\n' > "$_PB_L/licenses/LICENSE"
    fi ;;
esac; done
"""


def make_stub(body: str) -> str:
    """*body* with production mock logic right after its shebang; the
    original body (logging, diagnostics, exit status) follows verbatim."""
    if body.startswith("#!"):
        head, sep, rest = body.partition("\n")
        return head + "\n" + _PREPEND + (rest if sep else "")
    return "#!/bin/sh\n" + _PREPEND + body


def _sq(path: Path) -> str:
    return "'" + str(path).replace("'", "'\\''") + "'"


def stage_env(tmp: Path, repo: Path, env: dict) -> None:
    """Matched stub stage1 exe+libdir in *tmp*, linked sources in *repo*.

    Sources precede the exe so entry_check_stage1_exe_fresh (native-hs +
    the four frontend modules) passes.  Only canonical EXE_GHC/GHC_LIBDIR
    are set (GHC_JVM_* dropped) so per-test overrides of either spelling
    still fail closed.  Idempotent across base_env calls.
    """
    tmp, repo = Path(tmp), Path(repo)
    lib = tmp / "pixel-libdir"
    (lib / "package.conf.d").mkdir(parents=True, exist_ok=True)
    for rel, text in (("settings", "x\n"), ("package.conf.d/base.conf", "id: base\n")):
        f = lib / rel
        if not f.is_file() or f.stat().st_size == 0:
            f.write_text(text, encoding="utf-8")
    sources: list[Path] = []
    native_hs = repo / "native-hs"
    native_hs.mkdir(parents=True, exist_ok=True)
    stub = native_hs / "Stub.hs"
    if not stub.exists():
        stub.write_text("module Stub where\n", encoding="utf-8")
    sources.append(stub)
    for name in ("Driver", "Json", "Export", "GhcCompatAdapter"):
        src = repo / "frontend" / ("app" if name == "Driver" else "src") / "GhcJvm/Frontend"
        src.mkdir(parents=True, exist_ok=True)
        f = src / f"{name}.hs"
        if not f.exists():
            f.write_text(f"module {name} where\n", encoding="utf-8")
        sources.append(f)
    exe = tmp / "ghc"
    exe.write_text("#!/bin/sh\ncase \"${1:-}\" in\n"
                   f"  --print-libdir) echo {_sq(lib)} ;;\n"
                   "  --version) echo 'GHC version 9.14.1' ;;\nesac\n", encoding="utf-8")
    exe.chmod(exe.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    newest = max((s.stat().st_mtime for s in sources if s.is_file()), default=0.0)
    if exe.stat().st_mtime <= newest:
        os.utime(exe, (newest + 1.0, newest + 1.0))
    for k in ("GHC_JVM_EXE_GHC", "GHC_JVM_EXE", "GHC_JVM_GHC_LIBDIR"):
        env.pop(k, None)
    env["EXE_GHC"], env["GHC_LIBDIR"] = str(exe), str(lib)
