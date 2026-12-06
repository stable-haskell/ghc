#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WT-5: ghcup system/archive/POSIX C-FFI ecosystem slice builder & runner.

Deterministic offline builder for the ``ghcup`` package stack
(``ghc-platform``, ``ghc-toolchain``, ``time``, ``unix``, ``file-io``,
``directory``, ``process``, ``tar``, ``zlib``, ``hsc2hs``, ``happy``):

* stages ``.hsc`` sources to ``.hs`` with the pinned ``hsc2hs`` binary,
* compiles curated module batches to ``.jstg.json`` with the pinned
  ``ghc-jvm-frontend`` (``-O1 -no-link``),
* compiles emitted documents to JVM ``.class`` bytecode with
  ``ghcjvm.compiler.Main`` (``-Dghcjvm.allowUserFfi=true`` is the
  implementation of the ``--allow-user-c-ffi`` slice flag),
* builds and runs two standalone slice JARs on Temurin 25 plus matching
  native oracle binaries, and requires byte-for-byte identical stdout,
* audits C-FFI surface per package and the upstream ``ghcup``
  dependency set (``libarchive``/``curl``/``vty``/``libyaml``),
* emits ``docs/reports/ECO-GHCUP.md`` from the collected evidence.

Only the standard library is used. All invocations use ``argv`` lists
(never a shell). Every output is sorted and timestamp-free so reruns
are byte-stable. Heavy JVM work runs exclusively under ``slices`` /
``full`` modes (one JVM build job at a time); ``audit`` never spawns
a JVM or a compiler.

``--check`` runs the flagship CLI acceptance: it compiles a real,
base-only ``ghcup-cli`` probe (``GHCUP_CLI_PROBE_HS``) with the
available ``ghc`` (``INV-TEST-004`` real ``.hs`` compilation, no Python
in the shipped binary per ``INV-COMP-006``), executes the valid
subcommands (``--version``, ``list``, ``metadata``, ``show``,
``--help``) and requires byte-identical stdout with the Python
reference oracle, then verifies corrupt-metadata / invalid-subcommand
/ missing-argument inputs fail closed with deterministic non-zero
exits (plus a ``jvm-unknown-java25-ghc`` differential leg when that
toolchain is installed).
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tarfile
import tempfile
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
SIBLING_BUILD = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build")
ORACLE = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14")
PINNED_SOURCE = Path(
    "/nix/store/fzfi416zncwdg5hwkp80jl69jbz6fnjk-ghc-9.14.1-source")
TAR_TARBALL = Path("/nix/store/ba1pn6cgk3f204rmyk07yl04m76vpc0v-tar-0.7.2.0.tar.gz")
ZLIB_TARBALL = Path(
    "/nix/store/vwmzkb4ahs8lgw9b4016kdpaxz2y1pxl-zlib-0.7.1.1.tar.gz")
HSC2HS_SRC = Path("/nix/store/6cn1xws76dxcz2xvv5jhjbwalb87903y-hsc2hs-0.68.10-src")
HAPPY_SRC = Path("/nix/store/5r2pqc6mab7by03gfd1q3ri90zdjhbb0-happy-2.1.5-src")
HAPPY_LIB_SRC = Path(
    "/nix/store/2xcpznfscp1fcscm1qjm6sfgn1p9zki9-happy-lib-2.1.5-src")
LIBICONV_LIB = Path(
    "/nix/store/wl602np9yz9kw3a9ydpn68nqd63g0xda-libiconv-115.100.1/lib")

SCHEMA = 1
TOOL = "eco_ghcup.py"
TOOL_VERSION = "1.1"

# Note [B3 Python Tooling Perf]
# Single-pass O(N) auditing and staging: the FFI surface walk
# classifies each package tree once (instead of four ``rglob`` passes
# per package), store/oracle membership probes scan pre-lowered name
# lists with set/dict lookups, hsc staging tracks outstanding modules
# in a set alongside the ordered list, and the unit-version probe is a
# module-level precompiled pattern. Audit JSON, report bytes, and
# refusal behavior are unchanged.
# See Note [B3 Python Tooling Perf].
# Compatibility profile. The ``ghc_source_profile``, ``jstg_abi``,
# ``rts_abi``, ``jvm_version`` and ``machine_model`` keys carry the exact
# ABI strings from the artifacts; the legacy keys keep their
# human-readable form (older report readers and tests rely on them).
COMPAT_PROFILE = {
    "ghc_source": "GHC 9.14.1 (pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14)",
    "ghc_source_profile": "stable-ghc-9.14",
    "jstg_abi": "jstg-2.2-draft",
    "rts_abi": "ghc-jvm-rts-0.4-draft",
    "jvm": "Temurin 25.0.3 (major 25)",
    "jvm_version": "25",
    "machine": "aarch64 64-bit",
    "machine_model": "64-bit",
    "profiles": "pure + native (FFM user C-FFI opt-in)",
}


def _first_file(cands: list[Path]) -> Path | None:
    for c in cands:
        if c.is_file():
            return c
    return None


def _first_dir(cands: list[Path]) -> Path | None:
    for c in cands:
        if c.is_dir():
            return c
    return None


def discover() -> dict[str, str]:
    """Locate every external input; missing entries map to ``""``."""
    frontend = _first_file([
        SIBLING_BUILD / "frontend/bin/ghc-jvm-frontend",
        SIBLING_BUILD / "boot-archive/frontend/bin/ghc-jvm-frontend",
    ])
    out: dict[str, str] = {
        "frontend": str(frontend) if frontend else "",
        "oracle_ghc": "",
        "oracle_ghc_version": "",
        "ghc_pkg": "",
        "java": "",
        "java_version": "",
        "hsc2hs": "",
        "unlit": "",
        "compiler_jar": "",
        "rts_jar": "",
        "bcprov_jar": "",
        "rts_classes": "",
        "native_dir": "",
        "licenses_dir": "",
        "bootlib_index": "",
        "closure_dir": "",
        "pinned_source": str(PINNED_SOURCE) if PINNED_SOURCE.is_dir() else "",
        "tar_tarball": str(TAR_TARBALL) if TAR_TARBALL.is_file() else "",
        "zlib_tarball": str(ZLIB_TARBALL) if ZLIB_TARBALL.is_file() else "",
        "hsc2hs_src": str(HSC2HS_SRC) if HSC2HS_SRC.is_dir() else "",
        "happy_src": str(HAPPY_SRC) if HAPPY_SRC.is_dir() else "",
        "happy_lib_src": str(HAPPY_LIB_SRC) if HAPPY_LIB_SRC.is_dir() else "",
        "libiconv_lib": str(LIBICONV_LIB) if LIBICONV_LIB.is_dir() else "",
    }
    ghc = ORACLE / "bin/ghc"
    if ghc.is_file():
        out["oracle_ghc"] = str(ghc)
        try:
            r = _run([str(ghc), "--version"], ROOT, 60)
            blob = _dec(r.stdout) + _dec(r.stderr)
            out["oracle_ghc_version"] = blob.strip().splitlines()[0] \
                if blob.strip() else ""
        except (OSError, subprocess.TimeoutExpired):
            pass
    for cand in [
        Path("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"
             "/bin/java"),
        Path("/nix/store/p0fy6lv6h3f4sbax86n6mh08fpzw34hf-temurin-bin-25.0.3"
             "/bin/java"),
    ]:
        if cand.is_file():
            out["java"] = str(cand)
            try:
                r = _run([str(cand), "-version"], ROOT, 60)
                blob = _dec(r.stderr) + _dec(r.stdout)
                first = next((ln.strip() for ln in blob.splitlines()
                              if ln.strip()), "")
                out["java_version"] = first
            except (OSError, subprocess.TimeoutExpired):
                pass
            break
    try:
        hits = sorted(p for p in Path("/nix/store").iterdir()
                      if p.name.endswith("-hsc2hs-exe-hsc2hs-0.68.10")
                      and (p / "bin/hsc2hs").is_file())
    except OSError:
        hits = []
    # The pin set mixes darwin and linux builds; probe executability
    # (a foreign-arch binary fails with Exec format error at spawn).
    for h in hits:
        try:
            r = _run([str(h / "bin/hsc2hs"), "--version"], ROOT, 60)
            if r.returncode == 0 and "hsc2hs version" in _dec(r.stdout):
                out["hsc2hs"] = str(h / "bin/hsc2hs")
                break
        except (OSError, subprocess.TimeoutExpired):
            continue
    for cand in [
        ORACLE / "cabal-store/stage2/host/aarch64-apple-darwin/bin/unlit",
        ORACLE / "cabal-store/stage1/host/aarch64-apple-darwin/bin/unlit",
    ]:
        if cand.is_file():
            try:
                r = _run([str(cand), "--help"], ROOT, 60)
                if "unlit" in (_dec(r.stdout) + _dec(r.stderr)):
                    out["unlit"] = str(cand)
                    break
            except (OSError, subprocess.TimeoutExpired):
                continue
    for cand in [
        ORACLE / "e4-host-ghc/bin/ghc-pkg",
        ORACLE / "e4-bootstrap-ghc/bin/ghc-pkg",
    ]:
        if cand.is_file():
            try:
                r = _run([str(cand), "--version"], ROOT, 60)
                if "GHC package manager" in _dec(r.stdout):
                    out["ghc_pkg"] = str(cand)
                    break
            except (OSError, subprocess.TimeoutExpired):
                continue
    if not out.get("ghc_pkg"):
        found = shutil.which("ghc-pkg")
        if found:
            out["ghc_pkg"] = found
    for key, rel in (("compiler_jar", "jvm/ghc-jvm-compiler.jar"),
                     ("rts_jar", "jvm/ghc-jvm-rts.jar"),
                     ("bcprov_jar", "deps/bcprov-jdk18on-1.83.jar")):
        p = SIBLING_BUILD / rel
        if p.is_file():
            out[key] = str(p)
    for key, rel in (("rts_classes", "jvm/rts"),
                     ("native_dir", "boot-archive/native"),
                     ("licenses_dir", "boot-archive/licenses")):
        p = SIBLING_BUILD / rel
        if p.is_dir():
            out[key] = str(p)
    idx = SIBLING_BUILD / "boot-archive/bootlib.index.json"
    if idx.is_file():
        out["bootlib_index"] = str(idx)
    clo = SIBLING_BUILD / "testsuite-closure"
    if clo.is_dir():
        out["closure_dir"] = str(clo)
    return out


# ---------------------------------------------------------------------------
# Module inventory
# ---------------------------------------------------------------------------
# Each batch: one frontend invocation. ``mods`` are module names; ``root``
# selects the source tree; ``hsc_mods`` are staged via hsc2hs first.
Batch = dict


def inventory() -> list[Batch]:
    S = str(PINNED_SOURCE)
    return [
        {"unit": "ghc-platform-0.1.0.0", "root": f"{S}/libraries/ghc-platform/src",
         "lang": ["-XHaskell2010"], "packages": [],
         "mods": ["GHC.Platform.ArchOS"], "hsc_mods": [],
         "kind": "platform-metadata"},
        {"unit": "ghc-toolchain-0.1.0.0",
         "root": f"{S}/utils/ghc-toolchain/src",
         "lang": ["-XHaskell2010", "-XNoImplicitPrelude"],
         "packages": ["directory", "filepath", "process",
                      "transformers", "text", "ghc-platform"],
         "mods": ["GHC.Toolchain", "GHC.Toolchain.Target",
                  "GHC.Toolchain.Program"],
         "hsc_mods": [], "kind": "platform-metadata"},
        {"unit": "time-1.15", "root": f"{S}/libraries/time/lib",
         "lang": ["-XGHC2021", "-XNoGeneralizedNewtypeDeriving",
                  "-XLambdaCase", "-XPatternSynonyms", "-XViewPatterns"],
         "packages": [],
         "mods": ["Data.Time.Calendar.Days", "Data.Time.Calendar.MonthDay",
                  "Data.Time.Calendar.Gregorian",
                  "Data.Time.Calendar.OrdinalDate",
                  "Data.Time.Calendar.WeekDate",
                  "Data.Time.Calendar.Month", "Data.Time.Calendar.Quarter",
                  "Data.Time.Calendar.Week", "Data.Time.Calendar.Julian",
                  "Data.Time.Calendar.Easter",
                  "Data.Time.Calendar.CalendarDiffDays",
                  "Data.Time.Calendar.JulianYearDay"],
         # CTimespec is staged here (not in time-1.15-ffi): the Easter
         # module pulls Calendar -> Format -> SystemTime -> CTimespec, and
         # emitting it in both batches overwrote the flat output entry
         # (166 emitted, 165 kept).
         "hsc_mods": ["Data.Time.Clock.Internal.CTimespec"],
         "kind": "time-pure"},
        {"unit": "time-1.15-ffi", "root": f"{S}/libraries/time/lib",
         "lang": ["-XGHC2021", "-XNoGeneralizedNewtypeDeriving",
                  "-XLambdaCase", "-XPatternSynonyms", "-XViewPatterns"],
         "packages": [],
         "mods": ["Data.Time.Clock.Internal.CTimeval"],
         # No CTimespec here: it is compiled by time-1.15 (each module
         # in at most one batch); CTimeval only needs Foreign/Foreign.C.
         "hsc_mods": [],
         "kind": "time-ffi"},
        {"unit": "tar-0.7.2.0", "root": "__tar__",
         "lang": ["-XHaskell2010"],
         "packages": ["bytestring", "containers", "deepseq", "directory",
                      "filepath", "mtl", "os-string", "time",
                      "transformers", "unix"],
         "mods": ["Codec.Archive.Tar.Types", "Codec.Archive.Tar.PackAscii",
                  "Codec.Archive.Tar.Read", "Codec.Archive.Tar.Check",
                  "Codec.Archive.Tar.Check.Internal",
                  "Codec.Archive.Tar.Index",
                  "Codec.Archive.Tar.Index.Internal",
                  "Codec.Archive.Tar.Index.IntTrie",
                  "Codec.Archive.Tar.Index.StringTable",
                  "Codec.Archive.Tar.Index.Utils",
                  "Codec.Archive.Tar.LongNames"],
         "hsc_mods": [], "kind": "archive-pure"},
        {"unit": "tar-0.7.2.0-pack", "root": "__tar__",
         "lang": ["-XHaskell2010"],
         "packages": ["bytestring", "containers", "deepseq", "directory",
                      "filepath", "mtl", "os-string", "time",
                      "transformers", "unix"],
         "mods": ["Codec.Archive.Tar.Entry", "Codec.Archive.Tar.Pack",
                  "Codec.Archive.Tar.Write", "Codec.Archive.Tar.Unpack",
                  "Codec.Archive.Tar"],
         "hsc_mods": [], "kind": "archive-io"},
        {"unit": "zlib-0.7.1.1", "root": "__zlib__",
         "lang": ["-XHaskell2010"],
         "packages": ["bytestring", "containers"],
         "mods": ["Codec.Compression.Zlib.Internal",
                  "Codec.Compression.Zlib.ByteStringCompat",
                  "Codec.Compression.Zlib.Raw",
                  "Codec.Compression.Zlib",
                  "Codec.Compression.GZip"],
         "hsc_mods": ["Codec.Compression.Zlib.Stream"],
         "kind": "archive-pure", "extra_cincs": ["__zlib_h__"]},
        {"unit": "unix-2.8.8.0", "root": f"{S}/libraries/unix",
         "lang": ["-XHaskell2010"], "packages": ["bytestring"],
         "mods": ["System.Posix", "System.Posix.Error",
                  "System.Posix.Time", "System.Posix.PosixString",
                  "System.Posix.ByteString"],
         "hsc_mods": ["System.Posix.Env", "System.Posix.IO",
                      "System.Posix.Files", "System.Posix.Directory",
                      "System.Posix.Process", "System.Posix.Resource",
                      "System.Posix.Terminal", "System.Posix.Unistd"],
         "hsc_glob": ["System"],
         "kind": "posix-ffi"},
        {"unit": "file-io-0.1.5", "root": f"{S}/libraries/file-io",
         "lang": ["-XHaskell2010"], "packages": [],
         "mods": ["System.File.PlatformPath",
                  "System.File.PlatformPath.Internal",
                  "System.File.OsPath", "System.File.OsPath.Internal"],
         "hsc_mods": [], "kind": "posix-pure",
         "extra_idirs": ["posix"]},
        {"unit": "directory-1.3.10.0",
         "root": f"{S}/libraries/directory",
         "lang": ["-XHaskell2010"], "packages": ["file-io", "filepath",
                                                 "os-string", "time", "unix"],
         "mods": ["System.Directory", "System.Directory.OsPath",
                  "System.Directory.Internal",
                  "System.Directory.Internal.Common",
                  "System.Directory.Internal.Prelude",
                  "System.Directory.Internal.Config"],
         "hsc_mods": ["System.Directory.Internal.Posix",
                      "System.Directory.Internal.C_utimensat"],
         "kind": "posix-ffi"},
        {"unit": "process-1.6.29.0", "root": f"{S}/libraries/process",
         "lang": ["-XHaskell2010"],
         "packages": ["directory", "filepath", "unix"],
         "mods": ["System.Process", "System.Cmd",
                  "System.Process.Common", "System.Process.Posix",
                  "System.Process.Internals"],
         "hsc_mods": ["System.Process.CommunicationHandle.Internal"],
         "kind": "posix-ffi"},
        {"unit": "semaphore-compat-1.0.0",
         "root": f"{S}/libraries/semaphore-compat/src",
         "lang": ["-XHaskell2010"], "packages": [],
         "mods": ["System.Semaphore"], "hsc_mods": [],
         "kind": "posix-pure"},
        {"unit": "hsc2hs-0.68.10", "root": f"{HSC2HS_SRC}/src",
         "lang": ["-XHaskell2010"],
         "packages": ["containers", "directory", "filepath", "process"],
         "mods": ["Common", "Flags", "C", "HSCParser", "ATTParser",
                  "CrossCodegen", "DirectCodegen", "UtilsCodegen"],
         "hsc_mods": [], "kind": "build-tool"},
        {"unit": "happy-lib-2.1.5", "root": "__happy__",
         "lang": ["-XHaskell98", "-XCPP", "-XMagicHash",
                  "-XFlexibleContexts", "-XNamedFieldPuns",
                  "-XPatternGuards"],
         "packages": ["array", "containers", "filepath", "mtl"],
         "mods": ["Happy.Grammar", "Happy.Grammar.ExpressionWithHole",
                  "Happy.Tabular.NameSet", "Happy.Frontend.ParseMonad",
                  "Happy.Frontend.ParseMonad.Class",
                  "Happy.Backend.LALR"],
         "hsc_mods": [], "kind": "build-tool"},
    ]


def ensure_tarball(root: Path, tarball: str, member_prefix: str) -> Path:
    """Extract ``tarball`` under ``root`` (idempotent); return source root."""
    dest = root / member_prefix
    marker = root / (member_prefix + ".ready")
    if dest.is_dir() and marker.is_file():
        return dest
    shutil.rmtree(dest, ignore_errors=True)
    with tarfile.open(tarball, "r:gz") as tf:
        tf.extractall(root)
    marker.write_text(hashlib.sha256(
        Path(tarball).read_bytes()).hexdigest() + "\n", encoding="utf-8")
    return dest


def resolve_root(batch: Batch, work: Path, inputs: dict[str, str]) -> Path | None:
    if batch["root"] == "__tar__":
        if not inputs["tar_tarball"]:
            return None
        return ensure_tarball(work / "tar-src", inputs["tar_tarball"],
                              "tar-0.7.2.0")
    if batch["root"] == "__zlib__":
        if not inputs["zlib_tarball"]:
            return None
        return ensure_tarball(work / "zlib-src", inputs["zlib_tarball"],
                              "zlib-0.7.1.1")
    if batch["root"] == "__happy__":
        return None  # multi-root batch; handled by happy_roots()
    p = Path(batch["root"])
    return p if p.is_dir() else None


def happy_roots(work: Path, inputs: dict[str, str]) -> list[Path] | None:
    if not inputs["happy_lib_src"]:
        return None
    base = Path(inputs["happy_lib_src"])
    roots = [base / "grammar/src", base / "tabular/src",
             base / "frontend/src", base / "backend-lalr/src"]
    if all(r.is_dir() for r in roots):
        return roots
    return None


def happy_cabal_version(inputs: dict[str, str]) -> list[int]:
    """Parse ``version:`` from happy-lib.cabal (fallback 2.1.5)."""
    try:
        for ln in (Path(inputs["happy_lib_src"]) / "happy-lib.cabal"
                   ).read_text(encoding="utf-8").splitlines():
            s = ln.strip()
            if s.startswith("version:"):
                return [int(x) for x in s.split(":", 1)[1].strip().split(".")]
    except (OSError, ValueError):
        pass
    return [2, 1, 5]


def write_happy_paths(merged: Path, inputs: dict[str, str]) -> str:
    """Synthesize the Cabal autogen ``Happy.Paths`` module.

    ``Paths_<pkg>`` is normally generated by Cabal from the ``.cabal``
    metadata (package version + install dirs); the pinned source tree
    does not ship it. The content below is the standard Cabal shape
    with the parsed ``.cabal`` version, limited to the API the slice
    modules import (``version``, ``getDataDir``).
    """
    ver = happy_cabal_version(inputs)
    nums = ", ".join(str(x) for x in ver)
    content = (
        "module Happy.Paths (version, getDataDir, getDataFileName) where\n"
        "\n"
        "import Data.Version (Version(..))\n"
        "import System.Environment (getEnv)\n"
        "import System.IO.Error (catchIOError)\n"
        "\n"
        "version :: Version\n"
        f"version = Version [{nums}] []\n"
        "\n"
        "getDataDir :: IO FilePath\n"
        "getDataDir = catchIOError (getEnv \"happy_lib_datadir\") "
        "(\\_ -> return \".\")\n"
        "\n"
        "getDataFileName :: FilePath -> IO FilePath\n"
        "getDataFileName name = do\n"
        "  dir <- getDataDir\n"
        "  return (dir ++ \"/\" ++ name)\n"
    )
    dst = merged / "Happy/Paths.hs"
    dst.parent.mkdir(parents=True, exist_ok=True)
    dst.write_text(content, encoding="utf-8")
    return "Happy.Paths"


_GEN_DIRS: list[str] | None = None


def generated_config_dirs() -> list[str]:
    """Oracle configure-output dirs (HsTimeConfig.h, HsUnixConfig.h, ...)."""
    global _GEN_DIRS
    if _GEN_DIRS is not None:
        return _GEN_DIRS
    out: list[str] = []
    stage2 = ORACLE / "stage2"
    if stage2.is_dir():
        for hdr in ("HsTimeConfig.h", "HsUnixConfig.h",
                    "HsDirectoryConfig.h", "HsProcessConfig.h"):
            try:
                hits = sorted(stage2.rglob(hdr))
            except OSError:
                hits = []
            if hits and str(hits[0].parent) not in out:
                out.append(str(hits[0].parent))
    _GEN_DIRS = out
    return out


def hsc_include_dirs(kind: str, root: Path) -> list[str]:
    """Source + generated + RTS include dirs for ``.hsc`` staging."""
    incs: list[str] = []
    for cand in (root / "include", root / "lib/include",
                 root / "cbits-extra"):
        if cand.is_dir():
            incs.append(str(cand))
    incs += generated_config_dirs()
    rts_inc = (ORACLE / "lib/aarch64-apple-darwin/rts-1.0.3/include")
    if rts_inc.is_dir():
        incs.append(str(rts_inc))
    return incs


_MACROS_CACHE: dict[str, str] = {}


def package_macros(unit: str) -> str:
    """Oracle ``cabal_macros.h`` for ``unit`` (per-package, else base)."""
    if unit in _MACROS_CACHE:
        return _MACROS_CACHE[unit]
    found = ""
    stage2 = ORACLE / "stage2"
    prefixes = [unit]
    if unit == "time-1.15-ffi":
        prefixes.append("time-1.15")
    prefixes.append("base-4.22.0.0")
    if stage2.is_dir():
        for prefix in prefixes:
            try:
                hits = sorted(p for p in stage2.rglob("cabal_macros.h")
                              if f"/{prefix}/" in str(p))
            except OSError:
                hits = []
            if hits:
                found = str(hits[0])
                break
    _MACROS_CACHE[unit] = found
    return found


def zlib_include() -> str:
    """Pinned zlib C include dir (for ``zlib.h`` in Stream.hsc)."""
    for cand in [
        Path("/nix/store/mvi0pf50rpq1qcwv8alh9hsrsa86xwxj-zlib-1.3.2-dev"
             "/include"),
        Path("/nix/store/b20h9rg26vxaqdm4djqla0bjg147ipma-zlib-1.3.2-dev"
             "/include"),
        Path("/nix/store/b6gc6gl1syzwpdwp5b06rhcjl65bmckr-zlib-1.3.2-dev"
             "/include"),
    ]:
        if (cand / "zlib.h").is_file():
            return str(cand)
    return ""


def stage_hsc(hsc2hs: str, src: Path, mir: Path, mod: str,
              incs: list[str], macros: str = "",
              cinc: list[str] | None = None) -> tuple[bool, str]:
    """Run pinned ``hsc2hs`` on ``src`` into hierarchical mirror ``mir``."""
    staged = mir / (mod.replace(".", "/") + ".hs")
    staged.parent.mkdir(parents=True, exist_ok=True)
    argv = [hsc2hs, *("-I" + i for i in incs)]
    if macros:
        argv.append("--cflag=-include" + macros)
    for d in (cinc or []):
        argv.append("-I" + d)
    argv += ["-o", str(staged), str(src)]
    try:
        r = _run(argv, mir, 300)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"spawn failed: {exc}"
    if r.returncode != 0 or not staged.is_file():
        tail = (_dec(r.stderr) + _dec(r.stdout)).strip().splitlines()
        return False, "; ".join(tail[-3:]) if tail else "hsc2hs failed"
    return True, str(staged)


def run_frontend_batch(batch: Batch, root: Path, staged: dict[str, str],
                       mirror_i: list[str], frontend: str,
                       stage_out: Path, obj_dir: Path) -> dict:
    """One deterministic frontend invocation for a batch; never raises."""
    rec: dict = {"unit": batch["unit"], "kind": batch["kind"],
                 "attempted": sorted(batch["mods"] + batch["hsc_mods"]),
                 "emitted": [], "ok": False, "log": ""}
    incs = [root / "include", root / "lib/include",
            *[Path(d) for d in generated_config_dirs()],
            ORACLE / "lib/aarch64-apple-darwin/rts-1.0.3/include"]
    for extra in batch.get("extra_cincs", []):
        if extra == "__zlib_h__":
            zdir = zlib_include()
            if zdir:
                incs.append(Path(zdir))
        elif Path(extra).is_dir():
            incs.append(Path(extra))
    targets: list[str] = []
    for mod in batch["mods"]:
        hs = root / (mod.replace(".", "/") + ".hs")
        lhs = root / (mod.replace(".", "/") + ".lhs")
        if hs.is_file():
            targets.append(str(hs))
        elif lhs.is_file():
            targets.append(str(lhs))
        else:
            rec["log"] = f"missing source for {mod}"
            return rec
    for mod in batch["hsc_mods"]:
        if mod not in staged:
            rec["log"] = f"unstaged hsc module {mod}"
            return rec
        targets.append(staged[mod])
    idirs = [str(root), *mirror_i,
             *[str(root / e) for e in batch.get("extra_idirs", [])]]
    argv = [frontend, "--jstg-out", str(stage_out), "-O1", "-no-link",
            "-this-unit-id", batch["unit"], *batch["lang"],
            *[p for pkg in batch["packages"] for p in ("-package", pkg)],
            *[f"-i{d}" for d in idirs],
            *[f"-I{d}" for d in [str(c) for c in incs if c.is_dir()]]]
    macros = package_macros(batch["unit"])
    if macros:
        argv += ["-optP-include", "-optP" + macros]
    argv += ["-outputdir", str(obj_dir), *sorted(targets)]
    try:
        r = _run(argv, stage_out, 600)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"frontend spawn failed: {exc}"
        return rec
    if r.returncode != 0:
        blob = (_dec(r.stderr) + _dec(r.stdout)).strip().splitlines()
        rec["log"] = "; ".join(
            ln.strip() for ln in blob[-4:] if ln.strip())[:600]
        return rec
    emitted = sorted(p.name for p in stage_out.glob("*.jstg.json"))
    rec["emitted"] = [e for e in emitted]
    rec["ok"] = True
    for ln in (_dec(r.stdout) + "\n" + _dec(r.stderr)).splitlines():
        if "wrote" in ln and "documents" in ln:
            rec["reported"] = ln.strip()[:2000]
            break
    return rec


FOREIGN_RE = re.compile(r"^\s*foreign\s+(import|export)", re.MULTILINE)
INCLUDE_RE = re.compile(r'#include\s+"([^"]+)"')


def audit_ffi(work: Path, inputs: dict[str, str]) -> dict:
    """Per-package C-FFI surface: .hsc/.c counts, foreign decls, cbits."""
    pkgs: dict[str, str] = {
        "time": str(PINNED_SOURCE / "libraries/time/lib"),
        "unix": str(PINNED_SOURCE / "libraries/unix"),
        "file-io": str(PINNED_SOURCE / "libraries/file-io"),
        "directory": str(PINNED_SOURCE / "libraries/directory"),
        "process": str(PINNED_SOURCE / "libraries/process"),
        "ghc-platform": str(PINNED_SOURCE / "libraries/ghc-platform/src"),
        "semaphore-compat":
            str(PINNED_SOURCE / "libraries/semaphore-compat/src"),
    }
    if inputs["tar_tarball"]:
        pkgs["tar"] = str(ensure_tarball(
            work / "tar-src", inputs["tar_tarball"], "tar-0.7.2.0"))
    if inputs["zlib_tarball"]:
        pkgs["zlib"] = str(ensure_tarball(
            work / "zlib-src", inputs["zlib_tarball"], "zlib-0.7.1.1"))
    if inputs["hsc2hs_src"]:
        pkgs["hsc2hs"] = inputs["hsc2hs_src"] + "/src"
    if inputs["happy_lib_src"]:
        pkgs["happy-lib"] = inputs["happy_lib_src"]
    out: dict = {}
    for pkg in sorted(pkgs):
        root = Path(pkgs[pkg])
        hs: list[Path] = []
        hsc: list[Path] = []
        c: list[Path] = []
        h: list[Path] = []
        if root.is_dir():
            # Single walk classifying each entry once (replaces four
            # rglob passes over the same tree); sorted buckets match
            # the historical per-suffix sorted() lists.
            for entry in root.rglob("*"):
                suffix = entry.suffix
                if suffix == ".hs":
                    hs.append(entry)
                elif suffix == ".hsc":
                    hsc.append(entry)
                elif suffix == ".c":
                    c.append(entry)
                elif suffix == ".h":
                    h.append(entry)
            hs.sort()
            hsc.sort()
            c.sort()
            h.sort()
        fimp = fexp = 0
        for f in hs + hsc:
            try:
                txt = f.read_text(encoding="utf-8", errors="replace")
            except OSError:
                continue
            fimp += len(FOREIGN_RE.findall(txt)) if "foreign import" in txt \
                else 0
            fexp += txt.count("foreign export")
        out[pkg] = {"hs": len(hs), "hsc": len(hsc), "c": len(c),
                    "h": len(h), "foreign_import": fimp,
                    "foreign_export": fexp}
    return out


def audit_ghcup(inputs: dict[str, str]) -> dict:
    """Upstream ghcup dependency audit (offline /nix/store scan)."""
    try:
        names = sorted(p.name for p in Path("/nix/store").iterdir())
    except OSError:
        names = []
    # Lower once: the probes below previously re-lowered all N store
    # names per known dep (O(D*N) str.lower calls).
    lowered = [n.lower() for n in names]
    ghcup_hits = sorted(
        n for n, low in zip(names, lowered) if "ghcup" in low
    )
    confd = ORACLE / "lib/package.conf.d"
    have_pkgs: list[str] = []
    if confd.is_dir():
        have_pkgs = sorted(p.name for p in confd.glob("*.conf"))
    known = ["libarchive", "curl", "vty", "yaml", "unix", "directory",
             "process", "time", "tar", "zlib", "filepath", "text",
             "bytestring", "containers", "mtl", "transformers", "optparse",
             "aeson"]
    deps = {}
    for dep in known:
        deps[dep] = any(dep in low for low in lowered)
    oracle_pkgs = {p: any(p in c for c in have_pkgs)
                   for p in ("unix-2.8.8.0", "directory-1.3.10.0",
                             "process-1.6.29.0", "time-1.15",
                             "file-io-0.1.5", "filepath-1.5.4.0")}
    upper = ("aeson", "optparse-applicative", "yaml", "vty", "tar-",
             "zlib-", "curl-", "vector", "unordered-containers", "async",
             "hackage-security", "libarchive")
    oracle_upper = {p: any(p in c for c in have_pkgs) for p in upper}
    return {"ghcup_in_store": ghcup_hits[:10],
            "ghcup_present": bool(ghcup_hits),
            "store_dep_hits": deps, "oracle_pkgs": oracle_pkgs,
            "oracle_upper_missing": sorted(
                p for p, v in oracle_upper.items() if not v)}


def boot_docs(index_path: str) -> list[str]:
    """Verified boot-library doc paths from the sibling bootlib index."""
    idx = json.loads(Path(index_path).read_text(encoding="utf-8"))
    root = Path(index_path).parent
    docs: list[str] = []
    for row in idx.get("docs", []):
        p = Path(row["path"]) if os.path.isabs(row.get("path", "")) \
            else root / row.get("path", "")
        if (hashlib.sha256(p.read_bytes()).hexdigest() == row.get("sha256")):
            docs.append(str(p))
    return sorted(docs)


def do_compile(work: Path, inputs: dict[str, str],
               out_dir: Path) -> list[dict]:
    """Stage .hsc then run one frontend batch per inventory unit."""
    out_dir.mkdir(parents=True, exist_ok=True)
    # Fresh flat output dir: stale documents from older runs must never
    # linger (a removed module would otherwise survive as a ghost entry).
    for stale in sorted(out_dir.glob("*.jstg.json")):
        try:
            stale.unlink()
        except OSError:
            pass
    results: list[dict] = []
    for batch in inventory():
        rec: dict = {"unit": batch["unit"], "kind": batch["kind"],
                     "attempted": sorted(batch["mods"] + batch["hsc_mods"]),
                     "staged_hsc": [], "hsc_fail": "", "hsc_failed": False,
                     "partial": False,
                     "emitted": [], "ok": False, "log": "",
                     "obj_dir": ""}
        # Per-batch object dir: the failed tar-pack batch once overwrote
        # the successful tar batch's .hi files (wrong -this-unit-id) in
        # the previously shared obj dir.
        obj_dir = work / "obj" / batch["unit"].replace(".", "_")
        obj_dir.mkdir(parents=True, exist_ok=True)
        rec["obj_dir"] = str(obj_dir)
        roots: list[Path] = []
        if batch["root"] == "__happy__":
            hr = happy_roots(work, inputs)
            if hr is None:
                rec["log"] = "happy-lib sources absent"
                results.append(rec)
                continue
            merged = work / "merged" / "happy-lib"
            missing_mod = ""
            for mod in sorted(batch["mods"]):
                stem = mod.replace(".", "/")
                src = next((r / (stem + ext) for r in hr
                            for ext in (".hs", ".lhs")
                            if (r / (stem + ext)).is_file()), None)
                if src is None:
                    missing_mod = mod
                    break
                dst = merged / (stem + src.suffix)
                dst.parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(src, dst)
                if src.suffix == ".lhs":
                    # Pinned-oracle `unlit` converts bird-track literate
                    # sources; the frontend's implicit unlit is absent
                    # from its default libdir on this host.
                    if not inputs.get("unlit"):
                        missing_mod = mod + " (unlit absent)"
                        break
                    plain = merged / (stem + ".hs")
                    try:
                        r = _run([inputs["unlit"], str(dst), str(plain)],
                                 merged, 120)
                    except (OSError, subprocess.TimeoutExpired) as exc:
                        missing_mod = f"{mod} (unlit spawn: {exc})"
                        break
                    if r.returncode != 0 or not plain.is_file():
                        missing_mod = f"{mod} (unlit rc={r.returncode})"
                        break
                    dst.unlink()
            if missing_mod:
                rec["log"] = f"missing source for {missing_mod}"
                results.append(rec)
                continue
            autogen = write_happy_paths(merged, inputs)
            rec["autogen"] = [autogen]
            batch = dict(batch, mods=sorted(batch["mods"] + [autogen]))
            rec["attempted"] = sorted(batch["mods"] + batch["hsc_mods"])
            roots = [merged]
        else:
            root = resolve_root(batch, work, inputs)
            if root is None:
                rec["log"] = "sources absent"
                results.append(rec)
                continue
            roots = [root]
        primary = roots[0]
        staged: dict[str, str] = {}
        hsc_ok = True
        want: list[str] | None = None
        if batch["hsc_mods"] or batch.get("hsc_glob"):
            if not inputs["hsc2hs"]:
                rec["hsc_fail"] = "hsc2hs binary absent"
                rec["hsc_failed"] = True
                hsc_ok = False
            else:
                mir = work / "staged" / batch["unit"].replace(".", "_")
                incs = hsc_include_dirs(batch["kind"], primary)
                cinc: list[str] = []
                for extra in batch.get("extra_cincs", []):
                    if extra == "__zlib_h__":
                        zdir = zlib_include()
                        if zdir:
                            cinc.append(zdir)
                    elif Path(extra).is_dir():
                        cinc.append(extra)
                macros = package_macros(batch["unit"])
                want = sorted(set(batch["hsc_mods"]))
                # Set membership for the glob merge (not a per-file
                # scan of the growing want list); order is fixed by
                # the sorted() below, so emitted bytes are unchanged.
                want_set = set(want)
                for sub in batch.get("hsc_glob", []):
                    base = primary / sub
                    if base.is_dir():
                        for f in sorted(base.rglob("*.hsc")):
                            mod = str(f.relative_to(primary))[:-len(".hsc")]
                            mod = mod.replace("/", ".")
                            if mod not in want_set:
                                want_set.add(mod)
                                want.append(mod)
                want = sorted(want)
                rec["attempted"] = sorted(batch["mods"] + want)
                for mod in want:
                    src = primary / (mod.replace(".", "/") + ".hsc")
                    if not src.is_file():
                        rec["hsc_fail"] = f"missing {mod}.hsc"
                        hsc_ok = False
                        break
                    ok, msg = stage_hsc(inputs["hsc2hs"], src, mir, mod,
                                        incs, macros, cinc)
                    if not ok:
                        rec["hsc_fail"] = f"{mod}: {msg[:300]}"
                        rec["hsc_failed"] = True
                        hsc_ok = False
                        break
                    staged[mod] = msg
                    rec["staged_hsc"].append(mod)
        if not hsc_ok and batch.get("hsc_mods"):
            # .hsc staging failed: the batch can at best compile a
            # partial .hs subset; record it instead of masking it.
            rec["hsc_failed"] = True
        if not hsc_ok and batch["mods"] == []:
            results.append(rec)
            continue
        if not inputs["frontend"]:
            rec["log"] = "frontend absent"
            results.append(rec)
            continue
        use = dict(batch)
        if hsc_ok and want is not None:
            use = dict(batch, hsc_mods=list(want))
        if not hsc_ok:
            use = dict(batch, hsc_mods=[])
            rec["log"] = "hsc staging failed; .hs subset only"
        stage_out = work / "stage" / use["unit"].replace(".", "_")
        if stage_out.exists():
            shutil.rmtree(stage_out)
        stage_out.mkdir(parents=True, exist_ok=True)
        mirror_i = [str(mir_parent) for mir_parent in
                    [work / "staged" / use["unit"].replace(".", "_")]
                    if mir_parent.is_dir()]
        brep = run_frontend_batch(use, primary, staged, mirror_i,
                                  inputs["frontend"], stage_out, obj_dir)
        rec["emitted"] = brep["emitted"]
        rec["attempted"] = sorted(set(rec["attempted"])
                                  | set(brep["attempted"]))
        if brep["ok"]:
            for name in brep["emitted"]:
                shutil.move(str(stage_out / name), str(out_dir / name))
            if rec["hsc_failed"]:
                # Partial success: the .hs subset compiled but .hsc
                # staging failed, so the unit is incomplete.
                rec["partial"] = True
                rec["ok"] = False
                rec["log"] = (rec["log"] + " | partial: staged .hsc "
                              "missing; batch incomplete")
            else:
                rec["ok"] = True
        elif rec["log"]:
            rec["log"] = rec["log"] + " | " + brep["log"]
        else:
            rec["log"] = brep["log"]
        results.append(rec)
    return results


_UNIT_VERSION_RE = re.compile(r"-\d[\w.]*(?:-[A-Za-z]+)?$")
_CONF_NAME_VERSION_RE = re.compile(r"^(.*?)-(\d.*)$")


def unit_to_package(unit: str) -> str:
    """Map a unit id to its package by stripping the trailing version."""
    pkg = _UNIT_VERSION_RE.sub("", unit)
    return pkg or unit


def audit_link_jar(jar_path: Path, eco_units: set[str]) -> dict:
    """Group admitted vs refused bindings per unit from link manifests.

    Every ``*.link.json`` manifest in the emitted JAR is parsed: bindings
    with ``kind == "refused"`` count as refusals (with their ``refusal``
    reason); every other binding counts as admitted. Units in ``eco_units``
    are ecosystem; the rest (``ghc-internal``, ``base``, ...) are boot.
    """
    per_unit: dict[str, dict] = {}
    try:
        with zipfile.ZipFile(jar_path) as zf:
            names = sorted(n for n in zf.namelist()
                           if n.endswith(".link.json"))
            for name in names:
                try:
                    doc = json.loads(zf.read(name))
                except (KeyError, ValueError):
                    continue
                unit = str(doc.get("unit", "?"))
                row = per_unit.setdefault(unit, {
                    "unit": unit, "package": unit_to_package(unit),
                    "ecosystem": unit in eco_units,
                    "manifests": 0, "admitted": 0, "refused": 0,
                    "reasons": {}, "refusal_samples": []})
                row["manifests"] += 1
                for b in doc.get("bindings", []):
                    if not isinstance(b, dict):
                        continue
                    if b.get("kind") == "refused":
                        row["refused"] += 1
                        reason = str(b.get("refusal", "?"))
                        row["reasons"][reason] = \
                            row["reasons"].get(reason, 0) + 1
                        if len(row["refusal_samples"]) < 3:
                            ident = b.get("id", {})
                            if isinstance(ident, dict):
                                row["refusal_samples"].append(
                                    f"{ident.get('module', '?')}."
                                    f"{ident.get('name', '?')}: "
                                    f"{reason[:160]}")
                    else:
                        row["admitted"] += 1
    except OSError as exc:
        return {"ok": False, "log": f"jar unreadable: {exc}", "per_unit": {}}
    for row in per_unit.values():
        ranked = sorted(row["reasons"].items(),
                        key=lambda kv: (-kv[1], kv[0]))[:5]
        row["top_refusals"] = [{"reason": r, "count": c}
                               for r, c in ranked]
        del row["reasons"]
    eco = [r for r in per_unit.values() if r["ecosystem"]]
    boot = [r for r in per_unit.values() if not r["ecosystem"]]
    return {"ok": True, "per_unit": per_unit,
            "totals": {
                "manifests": sum(r["manifests"]
                                 for r in per_unit.values()),
                "admitted": sum(r["admitted"] for r in per_unit.values()),
                "refused": sum(r["refused"] for r in per_unit.values()),
                "ecosystem_manifests": sum(r["manifests"] for r in eco),
                "ecosystem_admitted": sum(r["admitted"] for r in eco),
                "ecosystem_refused": sum(r["refused"] for r in eco),
                "boot_manifests": sum(r["manifests"] for r in boot),
                "boot_admitted": sum(r["admitted"] for r in boot),
                "boot_refused": sum(r["refused"] for r in boot)}}


def installed_unit_ids() -> set[str]:
    """Unit ids in the oracle global package db (``*.conf`` basenames)."""
    confd = ORACLE / "lib/package.conf.d"
    try:
        return {p.name[:-len(".conf")] for p in confd.glob("*.conf")}
    except OSError:
        return set()


def _conf_name_version(unit: str) -> tuple[str, str]:
    """Split a unit id into (name, version); version may be empty.

    Splits at the first ``-<digit>`` boundary so ``happy-lib-2.1.5``
    gives ``("happy-lib", "2.1.5")`` and ``time-1.15-ffi`` gives
    ``("time", "1.15-ffi")``.
    """
    m = _CONF_NAME_VERSION_RE.match(unit)
    if m:
        return m.group(1), m.group(2)
    return unit, ""


def build_eco_pkgdb(work: Path, inputs: dict[str, str],
                    batches: list[dict]) -> dict:
    """Register successful non-installed units for real-unit slice links.

    The slice frontend compiles ``Main.hs`` against this package db so
    imports of ecosystem modules (``tar``, ``happy-lib``, ``hsc2hs``)
    resolve to the compiled ``.hi`` files with their real unit ids, and
    the slice program links the compiled ecosystem ``.jstg.json``
    documents instead of recompiling sources as home-unit duplicates.
    Returns ``{"dir": ..., "packages": [...], "log": ...}``.
    """
    rec: dict = {"dir": "", "packages": [], "log": ""}
    if not inputs.get("ghc_pkg"):
        rec["log"] = "ghc-pkg absent; no ecosystem package db"
        return rec
    installed = installed_unit_ids()
    dbdir = work / "eco-pkgdb"
    if not (dbdir / "package.cache").is_file():
        # `ghc-pkg init` requires a non-existent dir; confs below are
        # rewritten every run, so a stale dir is safe to recreate.
        shutil.rmtree(dbdir, ignore_errors=True)
        try:
            r = _run([inputs["ghc_pkg"], "init", str(dbdir)], work, 120)
        except (OSError, subprocess.TimeoutExpired) as exc:
            rec["log"] = f"ghc-pkg init spawn failed: {exc}"
            return rec
        if r.returncode != 0:
            rec["log"] = f"ghc-pkg init failed: {_dec(r.stderr)[:200]}"
            return rec
    name_to_unit = {}
    installed_names = set()
    for uid in sorted(installed):
        name, _ = _conf_name_version(uid)
        name_to_unit.setdefault(name, uid)
        installed_names.add(name)
    inv_pkgs = {b["unit"]: b.get("packages", []) for b in inventory()}
    # Confs are staged OUTSIDE the db dir: registering a conf that
    # already lives in the target db reports "already exist".
    stagedir = work / "eco-pkgdb-src"
    stagedir.mkdir(parents=True, exist_ok=True)
    failed: list[str] = []
    for b in batches:
        if not b.get("ok") or not b.get("emitted"):
            continue
        unit = b["unit"]
        if unit in installed:
            continue
        obj = Path(b.get("obj_dir", ""))
        if not obj.is_dir():
            continue
        exposed: list[str] = []
        for doc in sorted(b["emitted"]):
            if not doc.endswith(".jstg.json"):
                continue
            mod = doc[:-len(".jstg.json")]
            if (obj / (mod.replace(".", "/") + ".hi")).is_file():
                exposed.append(mod)
        if not exposed:
            continue
        name, version = _conf_name_version(unit)
        # An eco-only unit variant (e.g. time-1.15-ffi) reuses an
        # installed package name ("time") that it can never shadow: skip
        # it (no slice imports it) instead of breaking `-package` id
        # resolution with a renamed package.
        if name in installed_names:
            failed.append(f"{unit}: package name {name} already installed; "
                          "skipped (shadow variant, no slice imports it)")
            continue
        deps: list[str] = []
        for dep in inv_pkgs.get(unit, []):
            if dep in name_to_unit:
                deps.append(name_to_unit[dep])
        mods_fmt = "\n".join(f"    {m}" for m in exposed)
        conf = (f"name: {name}\nversion: {version or '0'}\n"
                f"id: {unit}\nkey: {unit}\nexposed: True\n"
                f"exposed-modules:\n{mods_fmt}\n"
                f"import-dirs: {obj}\nlibrary-dirs: {obj}\n"
                f"depends: {' '.join(deps)}\n")
        conf_path = stagedir / (unit + ".conf")
        try:
            conf_path.write_text(conf, encoding="utf-8")
        except OSError as exc:
            failed.append(f"{unit}: conf write failed: {exc}")
            continue
        try:
            r = _run([inputs["ghc_pkg"],
                      f"--package-db={dbdir}", "register", "--force",
                      str(conf_path)], work, 120)
        except (OSError, subprocess.TimeoutExpired) as exc:
            failed.append(f"{unit}: register spawn failed: {exc}")
            continue
        if r.returncode != 0:
            failed.append(f"{unit}: {_dec(r.stderr)[:200]}")
            continue
        rec["packages"].append(unit)
    try:
        r = _run([inputs["ghc_pkg"], f"--package-db={dbdir}", "recache"],
                 work, 120)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"recache spawn failed: {exc}"
        return rec
    if r.returncode != 0:
        rec["log"] = f"recache failed: {_dec(r.stderr)[:200]}"
        return rec
    rec["packages"] = sorted(rec["packages"])
    rec["dir"] = str(dbdir) if rec["packages"] else ""
    if failed:
        rec["log"] = "register failures: " + "; ".join(failed)[:500]
    if not rec["packages"] and not failed:
        rec["log"] = "no uninstalled units to register"
    return rec


def do_classes(work: Path, inputs: dict[str, str], docs: list[str],
               batches: list[dict] | None = None,
               allow_user_c_ffi: bool = False) -> dict:
    """Compile emitted docs with ghcjvm.compiler.Main; audit the JAR.

    Per-package admitted/refused accounting comes from parsing every
    ``*.link.json`` manifest in the emitted JAR (refused bindings carry
    their ``refusal`` reason); the compiler log lines are only samples.
    """
    rec: dict = {"ok": False, "classes": 0, "boot_classes": 0,
                 "ecosystem_classes": 0, "total_classes": 0, "refused": 0,
                 "refused_samples": [], "per_unit": {},
                 "boot_admitted": 0, "boot_refused": 0,
                 "ecosystem_admitted": 0, "ecosystem_refused": 0,
                 "log": "", "jar_sha256": ""}
    if not (inputs["java"] and inputs["compiler_jar"] and inputs["rts_jar"]
            and inputs["bcprov_jar"]):
        rec["log"] = "JVM toolchain jars absent"
        return rec
    if not inputs["bootlib_index"]:
        rec["log"] = "bootlib index absent"
        return rec
    if not docs:
        rec["log"] = "no emitted docs"
        return rec
    libs = boot_docs(inputs["bootlib_index"])
    if not libs:
        rec["log"] = "bootlib index verifies to zero docs"
        return rec
    jar = work / "eco-probe.jar"
    cp = os.pathsep.join([inputs["compiler_jar"], inputs["rts_jar"],
                          inputs["bcprov_jar"]])
    argv = [inputs["java"]]
    if allow_user_c_ffi:
        argv.append("-Dghcjvm.allowUserFfi=true")
    argv += ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp,
             "ghcjvm.compiler.Main", "--jar", str(jar),
             *libs, *sorted(docs)]
    try:
        r = _run(argv, work, 1200)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"compiler spawn failed: {exc}"
        return rec
    if r.returncode != 0 or not jar.is_file():
        blob = (_dec(r.stderr) + _dec(r.stdout)).strip().splitlines()
        rec["log"] = f"compiler rc={r.returncode}: " + "; ".join(
            ln.strip() for ln in blob[-4:] if ln.strip())[:300]
        return rec
    eco_units = {b["unit"] for b in (batches or [])}
    audit = audit_link_jar(jar, eco_units)
    if not audit["ok"]:
        rec["log"] = audit.get("log", "link audit failed")
        return rec
    t = audit["totals"]
    rec["per_unit"] = audit["per_unit"]
    rec["classes"] = t["manifests"]
    rec["total_classes"] = t["manifests"]
    rec["boot_classes"] = t["boot_manifests"]
    rec["ecosystem_classes"] = t["ecosystem_manifests"]
    rec["refused"] = t["refused"]
    rec["boot_admitted"] = t["boot_admitted"]
    rec["boot_refused"] = t["boot_refused"]
    rec["ecosystem_admitted"] = t["ecosystem_admitted"]
    rec["ecosystem_refused"] = t["ecosystem_refused"]
    samples: list[str] = []
    for unit in sorted(audit["per_unit"]):
        for s in audit["per_unit"][unit]["refusal_samples"]:
            if len(samples) < 8:
                samples.append(f"{unit}: {s}")
    rec["refused_samples"] = samples
    # Compiler log refusal lines are kept as a cross-check sample only.
    log_refused = [ln for ln in
                   (_dec(r.stderr) + _dec(r.stdout)).splitlines()
                   if "refused" in ln.lower()]
    rec["log_refused_lines"] = len(log_refused)
    rec["jar_sha256"] = hashlib.sha256(jar.read_bytes()).hexdigest()
    rec["ok"] = True
    return rec


# ---------------------------------------------------------------------------
# Runnable slices (checked-in sources; byte-identical native/JVM stdout)
# ---------------------------------------------------------------------------
SLICE_A_HS = r"""module Main (main) where

-- WT-5 slice A: real upstream ecosystem modules, executed on both backends.
-- Directly imported ecosystem modules (units resolved by the link):
--   GHC.Platform.ArchOS      (ghc-platform-0.1.0.0)
--   Data.Time.Calendar       (time-1.15; refs land in the Days/Gregorian docs)
--   Codec.Archive.Tar.Types  (tar-0.7.2.0, via the ecosystem package db)
-- Boot modules: GHC.Internal.System.Environment, GHC.Internal.System.IO.
-- tar path entry points (toTarPath, Read.read) stay refused: filepath and
-- transformers-State are absent from the link closure (see refusal table);
-- the slice exercises the admitted permission/format constants and Eq.
import qualified Codec.Archive.Tar.Types as Tar
import qualified Data.Time.Calendar as Cal
import qualified GHC.Internal.System.Environment as Env
import qualified GHC.Internal.System.IO as GIO
import qualified GHC.Platform.ArchOS as ArchOS
import Prelude

main :: IO ()
main = do
  let plat = ArchOS.ArchOS ArchOS.ArchAArch64 ArchOS.OSDarwin
  putStrLn ("platform: " ++ show plat)
  let day2000 = Cal.fromGregorian 2000 1 1
  putStrLn ("day-2000-mjd: " ++ show (Cal.toModifiedJulianDay day2000))
  putStrLn ("gregorian-roundtrip: " ++ show (Cal.toGregorian day2000))
  putStrLn ("feb29-2024-valid: " ++ show (Cal.fromGregorianValid 2024 2 29))
  putStrLn ("add100: " ++ show (Cal.toGregorian (Cal.addDays 100 day2000)))
  putStrLn ("tar-perms: " ++ show [Tar.ordinaryFilePermissions,
                                   Tar.directoryPermissions,
                                   Tar.executableFilePermissions,
                                   Tar.symbolicLinkPermission])
  putStrLn ("tar-formats: " ++ show [Tar.V7Format, Tar.UstarFormat,
                                     Tar.GnuFormat])
  putStrLn ("tar-ustar-ne-gnu: " ++ show (Tar.UstarFormat /= Tar.GnuFormat))
  probe <- Env.lookupEnv "ECO_GHCUP_PROBE"
  putStrLn ("posix-env-probe: " ++ show (probe == Just "ghcup-slice"))
  GIO.writeFile "eco_probe.txt" "ghcup-slice\n"
  body <- GIO.readFile "eco_probe.txt"
  putStrLn ("posix-file-roundtrip: " ++ show (body == "ghcup-slice\n"))
  putStrLn "slice: ghcup-platform-tar-time OK"
"""

SLICE_B_HS = r"""module Main (main) where

-- WT-5 slice B: real upstream build-tool ecosystem modules.
-- Directly imported ecosystem modules (units resolved by the link):
--   Happy.Grammar          (happy-lib-2.1.5: token names)
--   Happy.Backend.LALR     (happy-lib-2.1.5: pure code-generator snippets)
--   Flags                  (hsc2hs-0.68.10: command-mode model)
-- NameSet's IntSet operations stay refused (containers-0.8 Data.IntSet is
-- absent from the link closure); the slice uses the admitted Name Eq/Show
-- instances instead. Flags.emptyMode is discharged by the frontend at
-- compile time (no hsc2hs value references remain in the compiled Main;
-- the hsc2hs documents stay linked in the program).
import qualified Flags
import qualified Happy.Backend.LALR as LALR
import qualified Happy.Grammar as G
import Prelude

main :: IO ()
main = do
  putStrLn ("happy-tokens: " ++ show [G.firstStartTok, G.errorTok,
                                      G.dummyTok, G.epsilonTok])
  putStrLn ("happy-error-ne-dummy: " ++ show (G.errorTok /= G.dummyTok))
  putStrLn ("lalr-magic-plain: " ++ LALR.magicFilter Nothing "happyParser")
  putStrLn ("lalr-magic-name: " ++ LALR.magicFilter (Just "foo") "happyHappyX")
  putStrLn ("lalr-imports-lines: " ++
             show (length (lines (LALR.importsToInject False))))
  putStrLn ("lalr-defines-lines: " ++
             show (length (lines (LALR.defines True False))))
  putStrLn ("hsc2hs-empty-mode: " ++ case Flags.emptyMode of
              Flags.UseConfig _ -> "use-config"
              Flags.Help -> "help"
              Flags.Version -> "version")
  putStrLn "slice: build-tool-hsc2hs-happy OK"
"""


SLICE_SPECS = [
    {"name": "ghcup-platform-tar-time", "source": SLICE_A_HS,
     "eco_units": ["tar-0.7.2.0"],
     "native_idirs": ["__tar__"],
     "native_flags": []},
    {"name": "build-tool-hsc2hs-happy", "source": SLICE_B_HS,
     "eco_units": ["happy-lib-2.1.5", "hsc2hs-0.68.10"],
     "native_idirs": ["__happy_merged__", "__hsc2hs_src__"],
     "native_flags": ["-XHaskell98", "-XCPP", "-XMagicHash",
                      "-XFlexibleContexts", "-XNamedFieldPuns",
                      "-XPatternGuards"]},
]


# Minimal allowlisted environment for child processes. Ambient
# credentials (AWS_*, GITHUB_TOKEN, OPENAI_API_KEY, ...) must never reach
# generated-program or toolchain subprocesses.
_CLEAN_ENV_ALLOW = frozenset({
    "PATH", "HOME", "TMPDIR", "LANG", "LC_ALL", "JAVA_HOME",
    "GHC_PACKAGE_PATH",
})


def _clean_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    """Build a child environment from the allowlist plus ``extra``."""
    env = {k: v for k, v in os.environ.items() if k in _CLEAN_ENV_ALLOW}
    if extra:
        env.update(extra)
    return env


def _dec(blob: bytes | None) -> str:
    """Decode child output for logs; never used for equality or hashing."""
    return (blob or b"").decode("utf-8", errors="replace")


def _stdout_equal(a: bytes, b: bytes) -> bool:
    """Raw byte equality for native vs JVM stdout (no normalization)."""
    return a == b


def _run(argv: list[str], cwd: Path, timeout: int,
         extra_env: dict[str, str] | None = None,
         cap: int = 8 * 1024 * 1024) -> subprocess.CompletedProcess:
    """Run ``argv`` with a stripped env, its own process group, and a cap.

    Stdout/stderr are captured as raw ``bytes`` (no newline translation).
    On timeout the whole process group is SIGKILLed and
    ``subprocess.TimeoutExpired`` is raised.
    """
    env = _clean_env(extra_env)
    proc = subprocess.Popen(argv, stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, cwd=str(cwd), env=env,
                            start_new_session=True)
    try:
        out, err = proc.communicate(timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(os.getpgid(proc.pid), signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        raise subprocess.TimeoutExpired(argv, timeout)
    if len(out) > cap or len(err) > cap:
        raise RuntimeError(
            f"subprocess output exceeded cap ({len(out)}/{len(err)} > {cap} bytes)")
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def build_native(ghc: str, src: Path, exe: Path, cwd: Path,
                 idirs: list[str] | None = None,
                 flags: list[str] | None = None) -> tuple[bool, str]:
    objd = cwd / "obj-native"
    objd.mkdir(parents=True, exist_ok=True)
    argv = [ghc, "-O1", *(flags or [])]
    for d in idirs or []:
        if d:
            argv.append("-i" + d)
    if LIBICONV_LIB.is_dir():
        argv += ["-L" + str(LIBICONV_LIB), "-liconv"]
    argv += ["-outputdir", str(objd), "-o", str(exe), str(src)]
    try:
        r = _run(argv, cwd, 600)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"spawn failed: {exc}"
    if r.returncode != 0 or not exe.is_file():
        blob = (_dec(r.stderr) + _dec(r.stdout)).strip().splitlines()
        return False, "; ".join(ln.strip() for ln in blob[-4:])
    return True, ""


# Closure docs that fail AssembleExecutable class validation are
# excluded from slice links (they are unreachable from the slices).
# Known: GHC.Internal.PrimopWrappers references ghcjvm/rts/PromptTag
# outside its module, the runtime allowlist and the java.lang allowlist.
ASSEMBLY_EXCLUDED = frozenset({"GHC.Internal.PrimopWrappers.jstg.json"})


def closure_docs(closure_dir: str) -> list[str]:
    """Testsuite closure docs (bytestring/containers/...) for slice links."""
    if not closure_dir:
        return []
    return sorted(str(p) for p in Path(closure_dir).glob("*.jstg.json")
                  if p.name not in ASSEMBLY_EXCLUDED)


def build_jvm(java: str, frontend: str, libs: list[str], src: Path,
              work: Path, allow_user_c_ffi: bool = False,
              pkgdb: str = "",
              packages: list[str] | tuple[str, ...] = ()
              ) -> tuple[bool, str, Path | None]:
    """Frontend -> jstg2 -> Main -> AssembleExecutable; never raises.

    ``pkgdb``/``packages`` expose the ecosystem package db to the slice
    frontend so ecosystem imports resolve to the compiled ``.hi`` files
    with their real unit ids (the slice then links the compiled
    ecosystem ``.jstg.json`` documents).
    """
    jstg = work / "jstg"
    objd = work / "obj"
    jstg.mkdir(parents=True, exist_ok=True)
    objd.mkdir(parents=True, exist_ok=True)
    if jstg.exists():
        for p in jstg.glob("*.jstg.json"):
            p.unlink()
    fargv = [frontend, "--jstg-out", str(jstg), "-O1", "-no-link"]
    if pkgdb:
        fargv += ["-package-db", pkgdb]
    for pkg in packages:
        fargv += ["-package", pkg]
    fargv += ["-i" + str(src.parent), "-outputdir", str(objd), str(src)]
    try:
        r = _run(fargv, work, 300)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"frontend spawn failed: {exc}", None
    if r.returncode != 0:
        blob = (_dec(r.stderr) + _dec(r.stdout)).strip().splitlines()
        tail = "; ".join(ln.strip() for ln in blob[-4:] if ln.strip())
        return False, f"frontend failed: {tail[:400]}", None
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    if not docs:
        return False, "frontend produced no docs", None
    try:
        r = _run([sys.executable, "-B", "-m", "jstg2", *docs], ROOT, 300)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"validator spawn failed: {exc}", None
    if r.returncode != 0:
        return False, "validator refused", None
    cp = os.pathsep.join([str(SIBLING_BUILD / "jvm/ghc-jvm-compiler.jar"),
                          str(SIBLING_BUILD / "jvm/ghc-jvm-rts.jar"),
                          str(SIBLING_BUILD / "deps/bcprov-jdk18on-1.83.jar")])
    prog = work / "program.jar"
    argv = [java]
    if allow_user_c_ffi:
        argv.append("-Dghcjvm.allowUserFfi=true")
    # Slice links combine boot + closure + ecosystem + Main documents
    # (~190 MB of JSON); the probe link stays at -Xmx1g.
    argv += ["-Xmx4g", "-XX:ActiveProcessorCount=4", "-cp", cp,
             "ghcjvm.compiler.Main", "--require-entry", "--jar", str(prog),
             *libs, *docs]
    try:
        r = _run(argv, work, 900)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"compiler spawn failed: {exc}", None
    if r.returncode != 0 or not prog.is_file():
        blob = (_dec(r.stderr) + _dec(r.stdout)).strip().splitlines()
        tail = "; ".join(ln.strip() for ln in blob[-4:] if ln.strip())
        return False, f"compiler failed: {tail[:400]}", None
    exe = work / "slice.jar"
    try:
        r = _run([java, "-Xmx1g", "-XX:ActiveProcessorCount=4",
                  "--enable-native-access=ALL-UNNAMED", "-cp", cp,
                  "ghcjvm.compiler.AssembleExecutable", "--program",
                  str(prog), "--rts", str(SIBLING_BUILD / "jvm/rts"),
                  "--dep",
                  str(SIBLING_BUILD / "deps/bcprov-jdk18on-1.83.jar"),
                  "--native", str(SIBLING_BUILD / "boot-archive/native"),
                  "--licenses",
                  str(SIBLING_BUILD / "boot-archive/licenses"),
                  "--out", str(exe)], work, 600)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"assembly spawn failed: {exc}", None
    if r.returncode != 0 or not exe.is_file():
        return False, "assembly failed", None
    return True, "", exe


def slice_eco_imports(main_doc: Path, eco_units: set[str]) -> list[str]:
    """Ecosystem ``unit :: module`` refs in the compiled slice Main doc.

    Verifies (not trusts) that the slice frontend resolved ecosystem
    imports to the compiled ecosystem documents' real unit ids.
    """
    try:
        doc = json.loads(main_doc.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return []
    found: set[str] = set()

    def walk(x: object) -> None:
        if isinstance(x, dict):
            unit = x.get("unit")
            mod = x.get("module")
            if isinstance(unit, str) and isinstance(mod, str):
                if unit in eco_units and mod != "Main" and mod != ":Main":
                    found.add(f"{unit} :: {mod}")
            for v in x.values():
                walk(v)
        elif isinstance(x, list):
            for v in x:
                walk(v)

    walk(doc.get("bindings", []))
    return sorted(found)


def resolve_slice_idirs(work: Path, inputs: dict[str, str],
                        tags: list[str]) -> tuple[list[str], str]:
    """Resolve slice ``native_idirs`` tags to source dirs (native build).

    ``__tar__`` extracts the tarball; ``__happy_merged__`` is the merged
    happy tree from ``do_compile``; ``__hsc2hs_src__`` is the pinned source.
    """
    idirs: list[str] = []
    for tag in tags:
        if tag == "__tar__":
            if not inputs.get("tar_tarball"):
                return [], "tar tarball absent"
            idirs.append(str(ensure_tarball(
                work / "tar-src", inputs["tar_tarball"], "tar-0.7.2.0")))
        elif tag == "__happy_merged__":
            merged = work / "merged" / "happy-lib"
            if not merged.is_dir():
                return [], "merged happy tree absent (run compile first)"
            idirs.append(str(merged))
        elif tag == "__hsc2hs_src__":
            if not inputs.get("hsc2hs_src"):
                return [], "hsc2hs sources absent"
            idirs.append(inputs["hsc2hs_src"] + "/src")
        elif tag:
            idirs.append(tag)
    return idirs, ""


def run_slice(name: str, source: str, work: Path,
              inputs: dict[str, str],
              allow_user_c_ffi: bool = False,
              eco: dict | None = None,
              top: Path | None = None) -> dict:
    rec: dict = {"name": name, "ok": False, "identical": False,
                 "native_sha256": "", "jvm_sha256": "",
                 "stdout_sha256": "", "log": "", "stdout": "",
                 "eco_modules": [], "synthetic": True,
                 "boot_docs": 0, "closure_docs": 0, "eco_docs": 0}
    if not (inputs["java"] and inputs["frontend"] and inputs["oracle_ghc"]
            and inputs["bootlib_index"]):
        rec["log"] = "slice toolchain incomplete"
        return rec
    eco = eco or {}
    spec = next((s for s in SLICE_SPECS if s["name"] == name), None)
    eco_docs: list[str] = sorted(eco.get("docs", []))
    if spec is not None and not eco_docs:
        rec["log"] = ("ecosystem docs unavailable for real-module slice "
                      "(run --mode full so compile precedes slices)")
        return rec
    src = work / "Main.hs"
    src.write_text(source, encoding="utf-8")
    boot = boot_docs(inputs["bootlib_index"])
    closure = closure_docs(inputs.get("closure_dir", ""))
    if not boot:
        rec["log"] = "bootlib index verifies to zero docs"
        return rec
    libs = boot + closure + eco_docs
    rec["boot_docs"] = len(boot)
    rec["closure_docs"] = len(closure)
    rec["eco_docs"] = len(eco_docs)
    # Expose only the ecosystem units this slice imports: the rest stay
    # out of the frontend package environment.
    registered = set(eco.get("packages", ()))
    wanted = [u for u in (spec["eco_units"] if spec is not None else [])
              if u in registered]
    ok, msg, jar = build_jvm(inputs["java"], inputs["frontend"], libs,
                             src, work, allow_user_c_ffi,
                             eco.get("pkgdb", ""), wanted)
    if not ok:
        rec["log"] = msg
        return rec
    assert jar is not None
    main_docs = sorted((work / "jstg").glob("Main.jstg.json"))
    if main_docs:
        rec["eco_modules"] = slice_eco_imports(
            main_docs[0], set(eco.get("eco_units", ())))
    rec["synthetic"] = not rec["eco_modules"]
    env = {"ECO_GHCUP_PROBE": "ghcup-slice"}
    try:
        r = _run([inputs["java"], "-XX:-UsePerfData", "-Xmx1g",
                  "-XX:ErrorFile=" + str(work / "hs_err.log"),
                  "-jar", str(jar)], work, 300, env)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"jvm run failed: {exc}"
        return rec
    if r.returncode != 0:
        rec["log"] = f"jvm rc={r.returncode}: {_dec(r.stderr)[:300]}"
        return rec
    exe = work / "native-slice"
    idirs: list[str] = []
    flags: list[str] = []
    if spec is not None:
        # Shared trees (tar-src, merged) live under the top work dir:
        # <top>/slices/<name> is the slice dir, so top defaults two up.
        shared = top if top is not None else work.parent.parent
        idirs, msg = resolve_slice_idirs(shared, inputs,
                                         spec["native_idirs"])
        if msg:
            rec["log"] = f"native sources unavailable: {msg}"
            return rec
        flags = list(spec["native_flags"])
    ok, msg = build_native(inputs["oracle_ghc"], src, exe, work,
                           idirs, flags)
    if not ok:
        rec["log"] = f"native build failed: {msg[:300]}"
        return rec
    try:
        n = _run([str(exe)], work, 300, env)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"native run failed: {exc}"
        return rec
    if n.returncode != 0:
        rec["log"] = f"native rc={n.returncode}: {_dec(n.stderr)[:200]}"
        return rec
    # Raw bytes on both sides: no newline normalization (CRLF vs LF is a
    # mismatch, not a formatting detail).
    jvm_out = bytes(r.stdout or b"")
    nat_out = bytes(n.stdout or b"")
    rec["jvm_sha256"] = hashlib.sha256(jvm_out).hexdigest()
    rec["native_sha256"] = hashlib.sha256(nat_out).hexdigest()
    rec["identical"] = _stdout_equal(jvm_out, nat_out)
    rec["stdout_sha256"] = rec["jvm_sha256"]
    rec["stdout"] = _dec(jvm_out)
    rec["jar_sha256"] = hashlib.sha256(jar.read_bytes()).hexdigest()
    rec["ok"] = rec["identical"]
    if not rec["identical"]:
        rec["log"] = "stdout differs between native and JVM"
    return rec


def do_slices(work: Path, inputs: dict[str, str],
              allow_user_c_ffi: bool = False,
              eco: dict | None = None) -> list[dict]:
    # Shared trees (tar-src, merged) live in the top work dir. ``main``
    # passes it as eco["top"]; otherwise assume <top>/slices layout.
    eco = eco or {}
    top = Path(eco["top"]) if eco.get("top") else (
        work.parent if work.name == "slices" else work)
    out: list[dict] = []
    for spec in SLICE_SPECS:
        d = work / spec["name"]
        d.mkdir(parents=True, exist_ok=True)
        out.append(run_slice(spec["name"], spec["source"], d, inputs,
                             allow_user_c_ffi, eco, top))
    return out


# ---------------------------------------------------------------------------
# Flagship CLI acceptance: ``--check`` differential contract
# ---------------------------------------------------------------------------
# ``GHCUP_CLI_PROBE_HS`` is a real, base-only Haskell CLI (``ghcup-cli``)
# compiled with the available ``ghc`` (``INV-TEST-004``: the binary under
# test is always produced from this exact ``.hs`` source; no Python ships
# in the binary per ``INV-COMP-006``). The Python oracle below mirrors the
# probe's version ordering, strict metadata parsing, SHA-256 plan
# verification and CLI dispatch; ``run_check`` requires byte-identical
# stdout on every valid subcommand and deterministic non-zero exits on
# every invalid one.

class CheckError(ValueError):
    """A ``--check`` CLI acceptance violation (fail-closed, deterministic)."""


def probe_source_sha(source: str) -> str:
    """SHA-256 provenance over the exact compiled probe ``Main.hs`` text."""
    return hashlib.sha256(source.encode("utf-8")).hexdigest()


def check_stdout_equal(expected: bytes, actual: bytes) -> bool:
    """Byte-identity verdict over CLI stdout.

    Empty expected output never matches (a silent run is a failure,
    not a pass), so a weakened oracle cannot normalize away a
    divergence.
    """
    return bool(expected) and expected == actual


#: Seeded download entries mirrored by the CLI probe: (tool, version,
#: payload bytes, expected SHA-256 pin or "" for decoys). Same pins as
#: ``tests/flagship/GhcupPlanProbe.hs`` and the flagship matrix oracle.
GHCUP_CHECK_INDEX: list[tuple[str, str, str, str]] = [
    ("ghc", "9.12.2", "ghc-9.12.2-tarball-seed-v0-unused", ""),
    ("ghc", "9.14.1", "ghc-9.14.1-linux-aarch64-tarball-seed-v1",
     "bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"),
    ("cabal-install", "3.17.0.0", "cabal-install-3.17.0.0-plan-seed-v1",
     "798f0a969d52487da1fe41a61f79a5f6ca94af06a607e0ba902175e6d5e6dcc8"),
    ("hls", "2.9.0.1", "hls-2.9.0.1-exe-seed-v1",
     "02b4cdbcc58f8d26ffc341b80122010fd28c5ac3d5ae51349318437c6862ebb3"),
    ("hls", "2.8.0.0", "hls-2.8.0.0-exe-seed-v0-unused", ""),
]

#: Seeded metadata snapshot mirrored by the CLI probe's ``metadata`` leg.
GHCUP_CHECK_META = (
    "# ghcup metadata snapshot (seeded)\n"
    "tool: ghc\n"
    "version: 9.14.1\n"
    "url: https://downloads.haskell.org/ghc-9.14.1.tar.xz\n"
    "sha256: bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117\n"
)

#: ``--version`` line (``putStrLn`` appends the newline).
GHCUP_CHECK_VERSION = "ghcup 0.1.9"

#: ``--help`` / ``help`` document, one line per entry (``unlines`` shape).
GHCUP_CHECK_USAGE_LINES = [
    "usage: ghcup-cli [--version] <command>",
    "",
    "commands:",
    "  list",
    "  metadata [--file PATH]",
    "  show <tool>",
    "  help",
]


def ghcup_check_usage() -> bytes:
    """Pinned ``--help`` bytes (``unlines`` rendering, trailing newline)."""
    return ("\n".join(GHCUP_CHECK_USAGE_LINES) + "\n").encode("utf-8")


def ghcup_check_sha256hex(payload: str) -> str:
    """SHA-256 pin over a seeded download payload (ASCII)."""
    return hashlib.sha256(payload.encode("utf-8")).hexdigest()


def ghcup_check_parse_version(ver: str) -> tuple[list[int], str | None]:
    """Parse ``N.N[.N...][-prerelease]``; fail-closed on malformed input."""
    core, dash, pre = ver.partition("-")
    parts = core.split(".")
    if len(parts) < 2 or any(not p or not p.isdigit() for p in parts):
        raise CheckError(f"bad-version {ver!r}")
    if dash and (not pre or any(c.isspace() for c in pre)):
        raise CheckError(f"bad-prerelease {ver!r}")
    return ([int(p) for p in parts], pre or None)


def ghcup_check_cmp_versions(a: tuple[list[int], str | None],
                             b: tuple[list[int], str | None]) -> int:
    """Three-way version comparison (numeric core, release beats prerelease)."""
    (an, ap), (bn, bp) = a, b
    n = max(len(an), len(bn))
    pa, pb = an + [0] * (n - len(an)), bn + [0] * (n - len(bn))
    if pa != pb:
        return 1 if pa > pb else -1
    if ap == bp:
        return 0
    if ap is None:
        return 1
    if bp is None:
        return -1
    return (ap > bp) - (ap < bp)


def ghcup_check_parse_yaml(doc: str) -> dict[str, str]:
    """Strict ``key: value`` snapshot parser; fail-closed on bad lines."""
    out: dict[str, str] = {}
    for line in doc.splitlines():
        stripped = line.strip()
        if not stripped or stripped.startswith("#"):
            continue
        key, sep, value = stripped.partition(":")
        if not sep or not key.strip():
            raise CheckError(f"malformed-yaml-line: {line!r}")
        out[key.strip()] = value.strip()
    return out


def ghcup_check_resolve_plan(
        index: list[tuple[str, str, str, str]] | None = None
        ) -> list[tuple[str, str]]:
    """Reference plan: max-version selection with SHA-256 verification.

    Raises ``CheckError`` fail-closed on same-version SHA conflicts,
    tampered payloads, or malformed versions (mirrors the probe).
    """
    index = GHCUP_CHECK_INDEX if index is None else index
    groups: dict[str, list[tuple[str, str, str, str]]] = {}
    for entry in index:
        groups.setdefault(entry[0], []).append(entry)
    plan: list[tuple[str, str]] = []
    for name, entries in groups.items():
        best = entries[0]
        for cand in entries[1:]:
            c = ghcup_check_cmp_versions(
                ghcup_check_parse_version(cand[1]),
                ghcup_check_parse_version(best[1]))
            if c > 0:
                best = cand
        for cand in entries:
            if (ghcup_check_cmp_versions(
                    ghcup_check_parse_version(cand[1]),
                    ghcup_check_parse_version(best[1])) == 0
                    and cand[3] != best[3]):
                raise CheckError(f"sha-conflict: {name}")
        if ghcup_check_sha256hex(best[2]) != best[3]:
            raise CheckError(f"sha-mismatch: {name}")
        plan.append((name, best[1]))
    return plan


def _check_render_meta(kvs: dict[str, str]) -> bytes:
    """Normalized ``key: value`` document bytes (document order)."""
    return "".join(f"{k}: {v}\n" for k, v in kvs.items()).encode("utf-8")


def check_cli_expected(argv: list[str]) -> bytes:
    """Python-oracle stdout for valid CLI invocations.

    Raises ``CheckError`` fail-closed for invalid subcommands, missing
    required arguments, unreadable/corrupt metadata files, and unknown
    tools (mirrors the probe's exit contract).
    """
    if argv == ["--version"]:
        return (GHCUP_CHECK_VERSION + "\n").encode("utf-8")
    if argv == ["list"]:
        plan = ghcup_check_resolve_plan()
        selected = ",".join(f"{name}-{ver}" for name, ver in plan)
        return (f"ghcup-list ok tools={len(plan)} "
                f"selected={selected}\n").encode("utf-8")
    if argv == ["metadata"]:
        return _check_render_meta(
            ghcup_check_parse_yaml(GHCUP_CHECK_META))
    if len(argv) == 3 and argv[:2] == ["metadata", "--file"]:
        try:
            doc = Path(argv[2]).read_text(encoding="utf-8")
        except OSError as exc:
            raise CheckError(f"cannot read file {argv[2]!r}: {exc}")
        return _check_render_meta(ghcup_check_parse_yaml(doc))
    if len(argv) == 2 and argv[0] == "show":
        plan = ghcup_check_resolve_plan()
        for name, ver in plan:
            if name == argv[1]:
                return f"{name}: {ver}\n".encode("utf-8")
        raise CheckError(f"unknown tool {argv[1]!r}")
    if argv in (["--help"], ["-h"], ["help"]):
        return ghcup_check_usage()
    if not argv:
        raise CheckError("missing command (try 'help')")
    if argv == ["show"]:
        raise CheckError("'show' requires a tool argument")
    if argv == ["metadata", "--file"]:
        raise CheckError("'metadata --file' requires a PATH argument")
    raise CheckError(f"unknown command {argv[0]!r}")


GHCUP_CLI_PROBE_HS = r"""
module Main (main) where

import Control.Exception (IOException, catch)
import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (isDigit, isSpace, ord)
import Data.List (foldl', intercalate, maximumBy)
import Data.Ord (comparing)
import Data.Word (Word8, Word32, Word64)
import System.Environment (getArgs)
import System.Exit (ExitCode(..), exitWith)
import System.IO (hPutStrLn, stderr)

k256 :: [Word32]
k256 =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5
  , 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3
  , 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc
  , 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7
  , 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13
  , 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3
  , 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5
  , 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208
  , 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

h256init :: [Word32]
h256init =
  [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19
  ]

padMsg :: [Word8] -> [Word8]
padMsg msg = msg ++ [0x80] ++ replicate padZeros 0x00 ++ lenBytes
  where
    bitLen :: Word64
    bitLen = fromIntegral (length msg) * 8
    padZeros = (56 - ((length msg + 1) `mod` 64)) `mod` 64
    lenBytes = [fromIntegral (bitLen `shiftR` s) | s <- [56,48,40,32,24,16,8,0]]

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

bytesToWords :: [Word8] -> [Word32]
bytesToWords [] = []
bytesToWords (a:b:c:d:rest) =
  (fromIntegral a `shiftL` 24 .|. fromIntegral b `shiftL` 16 .|.
   fromIntegral c `shiftL` 8 .|. fromIntegral d) : bytesToWords rest
bytesToWords _ = [0]

smallSig0 :: Word32 -> Word32
smallSig0 x = rotateR x 7 `xor` rotateR x 18 `xor` (x `shiftR` 3)

smallSig1 :: Word32 -> Word32
smallSig1 x = rotateR x 17 `xor` rotateR x 19 `xor` (x `shiftR` 10)

compress :: [Word32] -> [Word8] -> [Word32]
compress h chunk = zipWith (+) h [a',b',c',d',e',f',g',h']
  where
    w0 = bytesToWords chunk
    w = w0 ++ [ smallSig1 (w !! (t-2)) + (w !! (t-7))
              + smallSig0 (w !! (t-15)) + (w !! (t-16))
              | t <- [16..63] ]
    (a',b',c',d',e',f',g',h') =
      foldl' step (h !! 0, h !! 1, h !! 2, h !! 3,
                   h !! 4, h !! 5, h !! 6, h !! 7)
                 (zip [0..63] w)
    step (a,b,c,d,e,f,g,hh) (t, wt) = (t1 + t2, a, b, c, d + t1, e, f, g)
      where
        bigS1 = rotateR e 6 `xor` rotateR e 11 `xor` rotateR e 25
        ch = (e .&. f) `xor` (complement e .&. g)
        t1 = hh + bigS1 + ch + (k256 !! t) + wt
        bigS0 = rotateR a 2 `xor` rotateR a 13 `xor` rotateR a 22
        maj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
        t2 = bigS0 + maj

sha256 :: [Word8] -> [Word8]
sha256 msg = concatMap wordToBE final
  where
    final = foldl' compress h256init (chunksOf 64 (padMsg msg))
    wordToBE w = [fromIntegral (w `shiftR` s) | s <- [24,16,8,0]]

hexOf :: [Word8] -> String
hexOf = concatMap (\b -> [hexChar (b `shiftR` 4), hexChar (b .&. 0x0f)])
  where
    hexChar w = "0123456789abcdef" !! fromIntegral w

sha256hex :: String -> String
sha256hex = hexOf . sha256 . map (fromIntegral . ord)

data SemVer = SemVer [Int] (Maybe String) deriving (Eq, Show)

instance Ord SemVer where
  compare = cmpSemVer

splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c:cs)
  | c == d = "" : splitOn d cs
  | otherwise = let (h:t) = splitOn d cs in (c:h) : t

parseSemVer :: String -> Maybe SemVer
parseSemVer s = case (splitOn '.' core, pre) of
  (parts, rest)
    | length parts >= 2 && all isNum parts && validPre rest ->
        Just (SemVer (map read parts) (toPre rest))
  _ -> Nothing
  where
    (core, pre) = break (== '-') s
    isNum x = not (null x) && all isDigit x
    validPre "" = True
    validPre ('-':p) = not (null p) && all (not . isSpace) p
    validPre _ = False
    toPre "" = Nothing
    toPre ('-':p) = Just p
    toPre _ = Nothing

padTo :: Int -> [Int] -> [Int]
padTo n xs = xs ++ replicate (n - length xs) 0

cmpSemVer :: SemVer -> SemVer -> Ordering
cmpSemVer (SemVer a p) (SemVer b q) =
  compare (padTo m a) (padTo m b) `mappend` comparePre p q
  where
    m = max (length a) (length b)
    comparePre Nothing Nothing = EQ
    comparePre Nothing (Just _) = GT
    comparePre (Just _) Nothing = LT
    comparePre (Just u) (Just v) = compare u v

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

parseYamlKv :: String -> Either String [(String, String)]
parseYamlKv = mapM go . filter keep . lines
  where
    keep l = case trim l of
      "" -> False
      (c : _) -> c /= '#'
    go l = case break (== ':') (trim l) of
      (k, ':':v)
        | not (null (trim k)) -> Right (trim k, trim v)
      _ -> Left ("malformed-yaml-line: " ++ l)

data ToolEntry = ToolEntry
  { teName :: String, teVer :: SemVer, tePayload :: String, teSha :: String }

resolvePlan :: [ToolEntry] -> Either String [(String, SemVer)]
resolvePlan entries = mapM pick (groupByName entries)
  where
    groupByName = foldl' ins []
    ins acc e = case lookup (teName e) acc of
      Nothing -> (teName e, [e]) : acc
      Just _ -> map (\(n, es) -> if n == teName e then (n, e:es) else (n, es)) acc
    pick (name, es) =
      let best = maximumBy (comparing teVer) es
          sameVer = filter ((== teVer best) . teVer) es
      in if any ((/= teSha best) . teSha) sameVer
           then Left ("sha-conflict: " ++ name)
           else if sha256hex (tePayload best) /= teSha best
                  then Left ("sha-mismatch: " ++ name)
                  else Right (name, teVer best)

showVer :: SemVer -> String
showVer (SemVer parts Nothing) = intercalate "." (map show parts)
showVer (SemVer parts (Just p)) = intercalate "." (map show parts) ++ "-" ++ p

mustVer :: String -> SemVer
mustVer s = case parseSemVer s of
  Just v -> v
  Nothing -> error ("bad seeded version: " ++ s)

index :: [ToolEntry]
index =
  [ ToolEntry "ghc" (mustVer "9.12.2") "ghc-9.12.2-tarball-seed-v0-unused" ""
  , ToolEntry "ghc" (mustVer "9.14.1")
      "ghc-9.14.1-linux-aarch64-tarball-seed-v1"
      "bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
  , ToolEntry "cabal-install" (mustVer "3.17.0.0")
      "cabal-install-3.17.0.0-plan-seed-v1"
      "798f0a969d52487da1fe41a61f79a5f6ca94af06a607e0ba902175e6d5e6dcc8"
  , ToolEntry "hls" (mustVer "2.9.0.1")
      "hls-2.9.0.1-exe-seed-v1"
      "02b4cdbcc58f8d26ffc341b80122010fd28c5ac3d5ae51349318437c6862ebb3"
  , ToolEntry "hls" (mustVer "2.8.0.0") "hls-2.8.0.0-exe-seed-v0-unused" ""
  ]

sampleMeta :: String
sampleMeta = unlines
  [ "# ghcup metadata snapshot (seeded)"
  , "tool: ghc"
  , "version: 9.14.1"
  , "url: https://downloads.haskell.org/ghc-9.14.1.tar.xz"
  , "sha256: bc454e0c97058a9d66a762a99dd4a88b6ac693cdb6043843d84ea415f3391117"
  ]

versionLine :: String
versionLine = "ghcup 0.1.9"

usageDoc :: String
usageDoc = unlines
  [ "usage: ghcup-cli [--version] <command>"
  , ""
  , "commands:"
  , "  list"
  , "  metadata [--file PATH]"
  , "  show <tool>"
  , "  help"
  ]

failWith :: Int -> String -> IO a
failWith code msg = hPutStrLn stderr ("ghcup-cli: " ++ msg)
  >> exitWith (if code == 2 then ExitFailure 2 else ExitFailure 1)

doList :: IO ()
doList = case resolvePlan index of
  Right picks ->
    let ordered = reverse picks
    in putStrLn ("ghcup-list ok tools=" ++ show (length ordered)
          ++ " selected=" ++ intercalate ","
               (map (\(n, v) -> n ++ "-" ++ showVer v) ordered))
  Left err -> failWith 1 err

doShow :: String -> IO ()
doShow tool = case resolvePlan index of
  Left err -> failWith 1 err
  Right picks -> case lookup tool (reverse picks) of
    Just v -> putStrLn (tool ++ ": " ++ showVer v)
    Nothing -> failWith 1 ("unknown tool '" ++ tool ++ "'")

doMetadata :: IO ()
doMetadata = case parseYamlKv sampleMeta of
  Left err -> failWith 1 err
  Right kvs -> mapM_ (\(k, v) -> putStrLn (k ++ ": " ++ v)) kvs

doMetaFile :: FilePath -> IO ()
doMetaFile path = do
  content <- catch (readFile path) missing
  case parseYamlKv content of
    Left err -> failWith 1 err
    Right kvs -> mapM_ (\(k, v) -> putStrLn (k ++ ": " ++ v)) kvs
  where
    missing :: IOException -> IO String
    missing _ = failWith 1 ("cannot read file '" ++ path ++ "'") >> return ""

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--version"] -> putStrLn versionLine
    ["list"] -> doList
    ["metadata"] -> doMetadata
    ["metadata", "--file", path] -> doMetaFile path
    ["show", tool] -> doShow tool
    ["--help"] -> putStr usageDoc
    ["-h"] -> putStr usageDoc
    ["help"] -> putStr usageDoc
    [] -> failWith 2 "missing command (try 'help')"
    ["show"] -> failWith 2 "'show' requires a tool argument"
    ["metadata", "--file"] ->
      failWith 2 "'metadata --file' requires a PATH argument"
    (cmd : _) -> failWith 1 ("unknown command '" ++ cmd ++ "'")
"""


#: Valid CLI cases exercised byte-identically by ``run_check``.
CHECK_VALID_CASES: list[list[str]] = [
    ["--version"],
    ["list"],
    ["metadata"],
    ["show", "ghc"],
    ["show", "cabal-install"],
    ["show", "hls"],
    ["--help"],
    ["help"],
]

#: Invalid CLI cases: (argv, expected exit code, stderr needle).
CHECK_INVALID_CASES: list[tuple[list[str], int, str]] = [
    (["frobnicate"], 1, "unknown command"),
    ([], 2, "missing command"),
    (["show"], 2, "requires a tool argument"),
    (["metadata", "--file"], 2, "requires a PATH argument"),
    (["show", "no-such-tool"], 1, "unknown tool"),
]


def _check_compiler() -> str:
    """Locate an executable ``ghc`` for the ``--check`` probe compile."""
    found = shutil.which("ghc")
    if found:
        return found
    cand = ORACLE / "bin/ghc"
    if cand.is_file():
        return str(cand)
    return ""


def run_check() -> int:
    """End-to-end flagship CLI acceptance (``--check``).

    Compiles ``GHCUP_CLI_PROBE_HS`` with the available ``ghc`` (real
    ``.hs`` compilation), requires byte-identical stdout with the Python
    oracle on every valid subcommand, and requires deterministic
    non-zero exits (with stable stderr needles) on invalid subcommands,
    missing arguments, and corrupt/unreadable metadata. A
    ``jvm-unknown-java25-ghc`` differential leg runs when that toolchain
    is installed; otherwise the JVM leg is an explicit skip, not claimed
    evidence. Exit 0 on success, 1 on a divergence/refusal failure, 2 on
    a missing-tool usage/environment error.
    """
    ghc = _check_compiler()
    if not ghc:
        print("eco-ghcup --check: no executable ghc on PATH or pinned "
              "oracle", file=sys.stderr)
        return 2
    failures: list[str] = []
    passed = 0
    jvm_status = "skip (jvm-unknown-java25-ghc not installed)"
    with tempfile.TemporaryDirectory(prefix="eco-ghcup-check-") as tmp:
        work = Path(tmp)
        src = work / "Main.hs"
        src.write_text(GHCUP_CLI_PROBE_HS, encoding="utf-8")
        exe = work / "ghcup-cli"

        def cli(argv: list[str]) -> subprocess.CompletedProcess | None:
            try:
                return _run([str(exe), *argv], work, 60)
            except (OSError, subprocess.TimeoutExpired) as exc:
                failures.append(f"{' '.join(argv) or '(no args)'}: "
                                f"spawn failed: {exc}")
                return None

        try:
            r = _run([ghc, "-O1", "--make", str(src), "-o", str(exe)],
                     work, 300)
        except (OSError, subprocess.TimeoutExpired) as exc:
            print(f"eco-ghcup --check: probe compile spawn failed: {exc}",
                  file=sys.stderr)
            return 1
        if r.returncode != 0 or not exe.is_file():
            tail = (_dec(r.stderr) + _dec(r.stdout)).strip().splitlines()
            detail = "; ".join(ln.strip() for ln in tail[-4:]
                               if ln.strip())[:400]
            print(f"eco-ghcup --check: probe compile failed: {detail}",
                  file=sys.stderr)
            return 1
        # Positive leg: every valid subcommand is byte-identical.
        for argv in CHECK_VALID_CASES:
            try:
                expected = check_cli_expected(argv)
            except CheckError as exc:
                failures.append(f"{' '.join(argv)}: oracle refused a "
                                f"valid case: {exc}")
                continue
            rec = cli(argv)
            if rec is None:
                continue
            if rec.returncode != 0:
                failures.append(
                    f"{' '.join(argv)}: exit {rec.returncode}: "
                    f"{_dec(rec.stderr).strip()[:200]}")
            elif not check_stdout_equal(expected, bytes(rec.stdout or b"")):
                failures.append(f"{' '.join(argv)}: stdout divergence")
            else:
                passed += 1
        # Positive leg: ``metadata --file`` over the seeded snapshot.
        good = work / "good.meta"
        good.write_text(GHCUP_CHECK_META, encoding="utf-8")
        argv = ["metadata", "--file", str(good)]
        try:
            expected = check_cli_expected(argv)
        except CheckError as exc:
            failures.append(f"metadata --file (valid): oracle refused: {exc}")
            expected = b""
        if expected:
            rec = cli(argv)
            if rec is not None:
                if rec.returncode != 0 or not check_stdout_equal(
                        expected, bytes(rec.stdout or b"")):
                    failures.append("metadata --file (valid): divergence")
                else:
                    passed += 1
        # Negative leg: invalid inputs fail closed with stable exits.
        for argv, code, needle in CHECK_INVALID_CASES:
            rec = cli(argv)
            if rec is None:
                continue
            if rec.returncode != code:
                failures.append(
                    f"{' '.join(argv) or '(no args)'}: exit "
                    f"{rec.returncode} != {code}")
            elif needle.encode("utf-8") not in bytes(rec.stderr or b""):
                failures.append(
                    f"{' '.join(argv) or '(no args)'}: stderr needle "
                    f"{needle!r} absent")
            else:
                passed += 1
        # Negative leg: corrupt and unreadable metadata files.
        bad = work / "bad.meta"
        bad.write_text("tool ghc\n", encoding="utf-8")
        rec = cli(["metadata", "--file", str(bad)])
        if rec is not None:
            if rec.returncode != 1 or b"malformed-yaml-line" not in bytes(
                    rec.stderr or b""):
                failures.append("metadata --file (corrupt): not refused")
            else:
                passed += 1
        rec = cli(["metadata", "--file", str(work / "absent.meta")])
        if rec is not None:
            if rec.returncode != 1 or b"cannot read file" not in bytes(
                    rec.stderr or b""):
                failures.append("metadata --file (missing): not refused")
            else:
                passed += 1
        # Negative leg: the oracle refuses exactly what the binary refuses.
        oracle_bad: list[list[str]] = (
            [argv for argv, _code, _needle in CHECK_INVALID_CASES]
            + [["show", "no-such-tool"]])
        for argv in oracle_bad:
            try:
                check_cli_expected(argv)
                failures.append(f"oracle accepted "
                                f"{' '.join(argv) or '(no args)'}")
            except CheckError:
                passed += 1
        for doc in ("tool ghc\n", ": novalue\n"):
            try:
                ghcup_check_parse_yaml(doc)
                failures.append(f"oracle accepted corrupt doc {doc!r}")
            except CheckError:
                passed += 1
        # JVM differential leg when the backend toolchain is installed.
        jvm = shutil.which("jvm-unknown-java25-ghc")
        if jvm:
            jvm_src = work / "JvmMain.hs"
            jvm_src.write_text(GHCUP_CLI_PROBE_HS, encoding="utf-8")
            jvm_exe = work / "ghcup-cli-jvm"
            try:
                jr = _run([jvm, "-O1", "--make", str(jvm_src),
                           "-o", str(jvm_exe)], work, 600)
            except (OSError, subprocess.TimeoutExpired) as exc:
                failures.append(f"jvm probe compile spawn failed: {exc}")
                jr = None
            if jr is not None:
                if jr.returncode != 0 or not jvm_exe.is_file():
                    failures.append("jvm probe compile failed")
                else:
                    ok = True
                    for argv in (["--version"], ["list"]):
                        try:
                            expected = check_cli_expected(argv)
                            run = _run([str(jvm_exe), *argv], work, 120)
                        except (OSError, subprocess.TimeoutExpired) as exc:
                            failures.append(f"jvm {' '.join(argv)} spawn "
                                            f"failed: {exc}")
                            ok = False
                            break
                        if run.returncode != 0 or not check_stdout_equal(
                                expected, bytes(run.stdout or b"")):
                            failures.append(f"jvm {' '.join(argv)}: "
                                            "divergence")
                            ok = False
                            break
                    jvm_status = ("pass (byte-identical --version/list)"
                                  if ok else "FAIL (see above)")
                    if ok:
                        passed += 1
    if failures:
        for problem in failures:
            print(f"eco-ghcup --check: {problem}", file=sys.stderr)
        print(f"eco-ghcup: --check FAIL "
              f"({passed} legs passed, {len(failures)} failed; "
              f"jvm: {jvm_status})", file=sys.stderr)
        return 1
    print(f"eco-ghcup: --check PASS ({passed} legs; jvm: {jvm_status})")
    return 0


def summarize(inputs: dict[str, str], batches: list[dict], classes: dict,
              slices: list[dict], ffi: dict, ghcup: dict,
              pkgdb: dict | None = None) -> dict:
    attempted = sum(len(b["attempted"]) for b in batches)
    emitted_docs: list[str] = []
    for b in batches:
        emitted_docs += b["emitted"]
    return {"schema": SCHEMA, "compat": COMPAT_PROFILE, "inputs": inputs,
            "batches": batches,
            "totals": {"batches": len(batches), "modules_attempted": attempted,
                       "jstg_emitted": len(emitted_docs),
                       "jvm_classes": classes.get("classes", 0),
                       "boot_classes": classes.get("boot_classes", 0),
                       "ecosystem_classes": classes.get(
                           "ecosystem_classes", 0),
                       "total_classes": classes.get("total_classes",
                                                    classes.get("classes",
                                                                0)),
                       "compiler_refused": classes.get("refused", 0),
                       "ecosystem_refused": classes.get(
                           "ecosystem_refused", 0),
                       "boot_refused": classes.get("boot_refused", 0)},
            "classes": classes, "slices": slices,
            "ffi": ffi, "ghcup": ghcup,
            "pkgdb": pkgdb or {"dir": "", "packages": [], "log": "not run"}}


def render_report(summary: dict) -> str:
    L: list[str] = []
    A = L.append
    A("# ECO-GHCUP — system/archive/POSIX C-FFI slice (WT-5)")
    A("")
    c = summary["compat"]
    A(f"Compatibility profile: GHC source `{c['ghc_source']}`, "
      f"JSTG `{c['jstg_abi']}`, RTS `{c['rts_abi']}`, JVM `{c['jvm']}`, "
      f"machine `{c['machine']}`, platform profiles `{c['profiles']}`.")
    A(f"Exact ABI strings: ghc_source_profile "
      f"`{c.get('ghc_source_profile', '?')}`, jstg_abi `{c['jstg_abi']}`, "
      f"rts_abi `{c['rts_abi']}`, jvm_version "
      f"`{c.get('jvm_version', '?')}`, machine_model "
      f"`{c.get('machine_model', '?')}`.")
    A("")
    A("## Inputs (pinned, offline)")
    A("")
    for k in sorted(summary["inputs"]):
        v = summary["inputs"][k] or "(absent)"
        A(f"- `{k}`: `{v}`")
    A("")
    A("## Module compilation (.jstg.json / .class)")
    A("")
    A("| unit | kind | attempted | staged .hsc | emitted .jstg.json | "
      "status |")
    A("|---|---|---|---|---|---|")
    for b in summary["batches"]:
        att = len(b["attempted"])
        stg = len(b.get("staged_hsc", []))
        em = len(b["emitted"])
        if b["ok"]:
            status = "OK"
        elif b.get("partial"):
            status = "PARTIAL"
        else:
            status = "FAIL"
        note = ""
        if b.get("autogen"):
            note = f" autogen: {','.join(b['autogen'])}"
        if b.get("hsc_fail"):
            note = f"{note} hsc: {b['hsc_fail'][:120]}"
        elif b.get("log") and not b["ok"]:
            note = f"{note} {b['log'][:120]}"
        A(f"| {b['unit']} | {b['kind']} | {att} | {stg} | {em} | "
          f"{status}{note} |")
    A("")
    t = summary["totals"]
    A(f"Totals: {t['batches']} batches, {t['modules_attempted']} modules "
      f"attempted, {t['jstg_emitted']} `.jstg.json` emitted, "
      f"{t['jvm_classes']} JVM classes "
      f"(`{t.get('boot_classes', 0)}` boot + "
      f"`{t.get('ecosystem_classes', 0)}` ecosystem), "
      f"{t['compiler_refused']} refused bindings "
      f"(`{t.get('ecosystem_refused', 0)}` ecosystem + "
      f"`{t.get('boot_refused', 0)}` boot, by `.link.json` audit).")
    A("")
    cl = summary["classes"]
    A("## JVM bytecode probe (`ghcjvm.compiler.Main`)")
    A("")
    A(f"- ok: `{cl.get('ok', False)}`, classes: `{cl.get('classes', 0)}` "
      f"(boot `{cl.get('boot_classes', 0)}`, ecosystem "
      f"`{cl.get('ecosystem_classes', 0)}`), refusals: "
      f"`{cl.get('refused', 0)}` (ecosystem "
      f"`{cl.get('ecosystem_refused', 0)}`, boot "
      f"`{cl.get('boot_refused', 0)}`), admitted bindings: "
      f"`{cl.get('ecosystem_admitted', 0)}` ecosystem + "
      f"`{cl.get('boot_admitted', 0)}` boot")
    if cl.get("jar_sha256"):
        A(f"- probe jar sha256: `{cl['jar_sha256']}`")
    if cl.get("refused_samples"):
        A("- refusal samples (unit: binding: reason):")
        for ln in cl["refused_samples"][:8]:
            A(f"  - `{ln[:200]}`")
    if cl.get("log"):
        A(f"- log: {cl['log'][:300]}")
    A("")
    A("## Per-package admission/refusal accounting (`.link.json` audit)")
    A("")
    A("Every `.link.json` manifest in the probe JAR is parsed: bindings "
      "with `kind == \"refused\"` count as refusals (with their `refusal` "
      "reason); every other binding counts as admitted. Refused bindings "
      "are unreachable from the probe entry points — overwhelmingly "
      "because a dependency is not in the program (e.g. `filepath`, "
      "`os-string`, `bytestring` or `containers` internals), not because "
      "of unreachable boot bindings: the boot set contributes only "
      f"`{cl.get('boot_refused', 0)}` refusals.")
    A("")
    A("| unit | package | scope | manifests | admitted bindings | "
      "refused bindings |")
    A("|---|---|---|---|---|---|")
    for unit in sorted(cl.get("per_unit", {})):
        r = cl["per_unit"][unit]
        scope = "ecosystem" if r["ecosystem"] else "boot/base"
        A(f"| {unit} | {r['package']} | {scope} | {r['manifests']} | "
          f"{r['admitted']} | {r['refused']} |")
    A("")
    for unit in sorted(cl.get("per_unit", {})):
        r = cl["per_unit"][unit]
        if not r.get("top_refusals"):
            continue
        A(f"- top refusal reasons, `{unit}` "
          f"({r['refused']} refused / {r['admitted']} admitted):")
        for tr in r["top_refusals"]:
            A(f"  - `{tr['count']}x` `{tr['reason'][:200]}`")
    A("")
    A("## Runnable slices (native GHC 9.14 vs Temurin 25, byte-identical)")
    A("")
    for s in summary["slices"]:
        A(f"### {s['name']}")
        A("")
        A(f"- ok/identical: `{s['ok']}/{s['identical']}`")
        mods = s.get("eco_modules", [])
        if mods and not s.get("synthetic"):
            A("- directly imported & executed ecosystem modules "
              "(verified refs in the compiled slice `Main.jstg.json`):")
            for m in mods:
                A(f"  - `{m}`")
        elif s.get("synthetic"):
            A("- synthetic fallback: no compiled-ecosystem refs resolved "
              "in the slice `Main.jstg.json` (see log).")
        A(f"- link inputs: `{s.get('boot_docs', 0)}` boot + "
          f"`{s.get('closure_docs', 0)}` closure + "
          f"`{s.get('eco_docs', 0)}` ecosystem docs")
        if s.get("stdout_sha256"):
            A(f"- stdout sha256: `{s['stdout_sha256']}`")
        if s.get("jar_sha256"):
            A(f"- slice jar sha256: `{s['jar_sha256']}`")
        if s.get("stdout"):
            A("- stdout:")
            A("```")
            A((s["stdout"] or "").rstrip())
            A("```")
        if s.get("log"):
            A(f"- log: {s['log'][:300]}")
        A("")
    A("## C-FFI audit per package")
    A("")
    A("| package | .hs | .hsc | .c | .h | foreign import | foreign export |")
    A("|---|---|---|---|---|---|---|")
    for pkg in sorted(summary["ffi"]):
        f = summary["ffi"][pkg]
        A(f"| {pkg} | {f['hs']} | {f['hsc']} | {f['c']} | {f['h']} | "
          f"{f['foreign_import']} | {f['foreign_export']} |")
    A("")
    A("Note: `ghcjvm.compiler.Main` has no `--allow-user-c-ffi` CLI flag; "
      "the slice flag `--allow-user-c-ffi` sets the JVM system property "
      "`-Dghcjvm.allowUserFfi=true` (cf. `Admission.java`, "
      "`UpstreamTestsuiteBatchDriver` warm-batch setup). Without it, user "
      "C-FFI bindings are refused; with it, reachable user C-FFI test "
      "bindings compile while unreachable boot C bindings stay refused.")
    A("")
    A("## Methods (deterministic recipes)")
    A("")
    A("- `.hsc` staging: pinned `hsc2hs` binary (executability-probed; "
      "the pin set mixes darwin/linux builds) with source `include/` "
      "dirs, oracle configure-output dirs (`HsTimeConfig.h`, "
      "`HsUnixConfig.h`, `HsDirectoryConfig.h`, `HsProcessConfig.h`), "
      "the RTS include dir, per-package oracle `cabal_macros.h` "
      "(`-optP-include` for GHC CPP, `--cflag=-include` for hsc2hs C "
      "compiles), plus the pinned zlib C headers for `zlib`.")
    A("- `happy` literate sources go through the pinned oracle `unlit`; "
      "the Cabal autogen `Happy.Paths` module (version parsed from "
      "`happy-lib.cabal`) is synthesized in the standard Cabal shape — "
      "recorded per batch under `autogen`.")
    nboot = summary["slices"][0].get("boot_docs", 0) if summary["slices"] \
        else 0
    nclosure = summary["slices"][0].get("closure_docs", 0) \
        if summary["slices"] else 0
    neco = summary["slices"][0].get("eco_docs", 0) if summary["slices"] \
        else 0
    pkgdb = summary.get("pkgdb", {})
    A(f"- Slice links combine the verified boot program (`{nboot}` docs) "
      f"with the testsuite closure (`{nclosure}` docs) minus "
      "`GHC.Internal.PrimopWrappers` (its `PromptTag` reference fails "
      "`AssembleExecutable` class validation; unreachable from both "
      "slices), plus the freshly compiled ecosystem documents "
      f"(`{neco}` docs). The slice frontend resolves ecosystem imports "
      "(`tar`, `happy-lib`, `hsc2hs`) against the ecosystem package db "
      f"(`{pkgdb.get('dir') or pkgdb.get('log', 'absent')}`; packages "
      f"`{', '.join(pkgdb.get('packages', [])) or 'none'}`) so the link "
      "uses the compiled `.jstg.json` documents with real unit ids; "
      "slice A additionally imports installed `ghc-platform`/`time`, "
      "and each native oracle build compiles the same sources from the "
      "pinned trees (`-i` tar sources, merged happy tree, hsc2hs "
      "sources) for byte-identical stdout.")
    A("- Per-batch object dirs (`work/obj/<unit>`) keep `.hi` files "
      "hermetic: the failed `tar-pack` batch previously overwrote the "
      "successful `tar` batch's `.hi` files with the wrong "
      "`-this-unit-id`. The flat `.jstg.json` output dir is cleared at "
      "the start of every compile run so stale documents never linger.")
    A("- Slice B imports `Flags` (hsc2hs) in source; the frontend "
      "discharges the `emptyMode` case at compile time (no hsc2hs value "
      "references remain in the compiled slice `Main`), while the "
      "hsc2hs documents stay linked in the program. `tar` path entry "
      "points (`toTarPath`, `Read.read`) stay refused because `filepath` "
      "and `transformers`-`State` are absent from the link closure; "
      "slice A executes the admitted permission/format constants and "
      "the `Format` `Eq` instance instead.")
    A("- Subprocess isolation: every child process runs with a minimal "
      "allowlisted environment (`PATH`, `HOME`, `TMPDIR`, `LANG`, "
      "`LC_ALL`, `JAVA_HOME`, `GHC_PACKAGE_PATH`), its own process group "
      "(`start_new_session`), a bounded timeout with process-group "
      "`SIGKILL` cleanup, and an output size cap. Slice stdout is "
      "compared and hashed as raw bytes (no newline normalization).")
    A("- Platform specificity: the oracle configure-output headers are "
      "aarch64-darwin artifacts; `.hsc` staging results are valid for "
      "the pinned darwin examined here and must be re-staged per "
      "target triple.")
    A("")
    A("## Upstream ghcup dependency audit")
    A("")
    g = summary["ghcup"]
    A(f"- ghcup sources in `/nix/store`: "
      f"`{g['ghcup_in_store'] or 'none'}`")
    A("- pinned-store dependency hits:")
    for dep in sorted(g["store_dep_hits"]):
        A(f"  - {dep}: `{g['store_dep_hits'][dep]}`")
    A("- oracle package set:")
    for pkg in sorted(g["oracle_pkgs"]):
        A(f"  - {pkg}: `{g['oracle_pkgs'][pkg]}`")
    A("- upper ghcup deps missing from the oracle package db "
      "(store substring hits, where present, are C libs/build plans, "
      "not Haskell bindings):")
    for pkg in g.get("oracle_upper_missing", []):
        A(f"  - {pkg}: missing")
    A("")
    A("## Remaining blockers for full ghcup")
    A("")
    A("1. No `ghcup` Haskell sources exist in `/nix/store` (offline pin "
      "set); only the dependency stack below it is compiled here.")
    missing = g.get("oracle_upper_missing", [])
    A(f"2. Upper Haskell bindings absent from the oracle package db: "
      f"`{', '.join(missing) or 'none'}`; ghcup's YAML catalog parsing "
      "(`yaml`), downloader interface (`curl`), CLI parsing "
      "(`optparse-applicative`), JSON metadata (`aeson`), and TUI "
      "(`vty`) cannot link against this package set.")
    A("3. `terminfo` is present in the oracle but no `vty` Haskell "
      "package; terminal UI stays out of the slice.")
    A("4. `tar-0.7.2.0` pack/entry IO modules require "
      "`directory-ospath-streaming` (hidden); only the pure "
      "read/check/index core compiles here.")
    A("5. `zlib`/`unix`/`directory`/`process` C-FFI modules compile "
      "here to `.jstg.json`/`.class` under the user-C-FFI opt-in; "
      "linking them into executables additionally needs native "
      "companion libraries (`libz`, `libc`), and unreachable boot C "
      "bindings stay refused by design.")
    A("6. The `happy` executable driver (`app/Main.lhs`), the GLR "
      "backend, and `hsc2hs` cross-compilation modes are outside the "
      "batch (the LALR library module itself compiles); slice B models "
      "the template-expansion/table-generation workflow.")
    A("")
    A("## Reproduce")
    A("")
    A("```")
    A("python3 scripts/eco_ghcup.py --check")
    A("python3 scripts/eco_ghcup.py --mode full --allow-user-c-ffi "
      "--work /tmp/eco-ghcup-work")
    A("python3 -m unittest discover -s tests -p \"test_eco_ghcup.py\" -v")
    A("```")
    return "\n".join(L) + "\n"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="WT-5 ghcup ecosystem slice builder & runner")
    ap.add_argument("--mode", default="full",
                    choices=["audit", "compile", "classes", "slices",
                             "report", "full"],
                    help="audit: inputs+FFI only; compile: +frontend; "
                    "classes: +compiler probe; slices: +JVM/native runs; "
                    "report: render report from summary; full: everything")
    ap.add_argument("--work", default="/tmp/eco-ghcup-work")
    ap.add_argument("--out", default="",
                    help="emitted .jstg.json directory "
                    "(default <work>/jstg)")
    ap.add_argument("--summary", default="",
                    help="summary JSON path (default <work>/summary.json)")
    ap.add_argument("--report", default="",
                    help="report markdown path "
                    "(default <work>/ECO-GHCUP.md)")
    ap.add_argument("--allow-user-c-ffi", action="store_true",
                    help="set -Dghcjvm.allowUserFfi=true for JVM compiles")
    ap.add_argument("--check", action="store_true",
                    help="flagship CLI acceptance: compile the real .hs "
                    "ghcup-cli probe and verify byte-identical CLI "
                    "differential output (ignores --mode)")
    args = ap.parse_args(argv)
    if args.check:
        return run_check()
    work = Path(args.work)
    work.mkdir(parents=True, exist_ok=True)
    out_dir = Path(args.out) if args.out else work / "jstg"
    spath = Path(args.summary) if args.summary else work / "summary.json"
    rpath = Path(args.report) if args.report else work / "ECO-GHCUP.md"
    if args.mode == "report" and spath.is_file():
        # Render from the existing summary without clobbering it.
        try:
            summary = json.loads(spath.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            print(f"eco-ghcup: cannot load {spath}: {exc}", file=sys.stderr)
            return 1
        rpath.write_text(render_report(summary), encoding="utf-8")
        print(f"eco-ghcup: mode=report rendered from {spath}")
        return 0
    inputs = discover()
    ffi = audit_ffi(work, inputs)
    ghcup = audit_ghcup(inputs)
    batches: list[dict] = []
    classes: dict = {"ok": False, "classes": 0, "refused": 0,
                     "refused_samples": [], "log": "not run",
                     "jar_sha256": ""}
    pkgdb: dict = {"dir": "", "packages": [], "log": "not run"}
    slices: list[dict] = []
    if args.mode in ("compile", "classes", "slices", "full"):
        batches = do_compile(work, inputs, out_dir)
    if args.mode in ("classes", "slices", "full"):
        pkgdb = build_eco_pkgdb(work, inputs, batches)
    if args.mode in ("classes", "full"):
        docs = sorted(str(p) for p in out_dir.glob("*.jstg.json")) \
            if out_dir.is_dir() else []
        classes = do_classes(work, inputs, docs, batches,
                             args.allow_user_c_ffi)
    if args.mode in ("slices", "full"):
        docs = sorted(str(p) for p in out_dir.glob("*.jstg.json")) \
            if out_dir.is_dir() else []
        eco = {"docs": docs, "pkgdb": pkgdb.get("dir", ""),
               "packages": pkgdb.get("packages", []),
               "eco_units": {b["unit"] for b in batches},
               "top": str(work)}
        slices = do_slices(work / "slices", inputs, args.allow_user_c_ffi,
                           eco)
    summary = summarize(inputs, batches, classes, slices, ffi, ghcup, pkgdb)
    spath.write_text(json.dumps(summary, indent=2, sort_keys=True)
                     + "\n", encoding="utf-8")
    rpath.write_text(render_report(summary), encoding="utf-8")
    print(f"eco-ghcup: mode={args.mode} batches={len(batches)} "
          f"jstg={summary['totals']['jstg_emitted']} "
          f"classes={summary['totals']['jvm_classes']} "
          f"slices_ok={sum(1 for s in slices if s['ok'])}/{len(slices)}")
    # Propagate failures: any failing batch/class emission/slice in the
    # requested mode is a non-zero exit.
    failed = False
    if args.mode in ("compile", "classes", "slices", "full"):
        if args.mode in ("compile", "classes", "slices", "full") and batches \
                and any(not b["ok"] for b in batches):
            print("eco-ghcup: some batches failed (see summary)",
                  file=sys.stderr)
            failed = True
        if args.mode in ("classes", "full") and not classes.get("ok"):
            print("eco-ghcup: class emission failed (see summary)",
                  file=sys.stderr)
            failed = True
        if args.mode in ("slices", "full") and slices \
                and any(not s["ok"] for s in slices):
            print("eco-ghcup: slice mismatch (see summary)",
                  file=sys.stderr)
            failed = True
    return 1 if failed else 0


if __name__ == "__main__":
    raise SystemExit(main())
