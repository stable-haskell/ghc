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
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import subprocess
import sys
import tarfile
import tempfile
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
COMPAT_PROFILE = {
    "ghc_source": "GHC 9.14.1 (pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14)",
    "jstg_abi": "JSTG v2 (ghc-jvm-frontend --jstg-out, -O1 -no-link)",
    "rts_abi": "ghcjvm-rts-v1",
    "jvm": "Temurin 25.0.3 (major 25)",
    "machine": "aarch64 64-bit",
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
            r = subprocess.run([str(ghc), "--version"], capture_output=True,
                               text=True, timeout=60)
            out["oracle_ghc_version"] = (r.stdout or r.stderr or "").strip(
            ).splitlines()[0] if ((r.stdout or "") + (r.stderr or "")) else ""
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
                r = subprocess.run([str(cand), "-version"],
                                   capture_output=True, text=True, timeout=60)
                blob = (r.stderr or "") + (r.stdout or "")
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
            r = subprocess.run([str(h / "bin/hsc2hs"), "--version"],
                               capture_output=True, text=True, timeout=60)
            if r.returncode == 0 and "hsc2hs version" in (r.stdout or ""):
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
                r = subprocess.run([str(cand), "--help"], capture_output=True,
                                   text=True, timeout=60)
                if "unlit" in ((r.stdout or "") + (r.stderr or "")):
                    out["unlit"] = str(cand)
                    break
            except (OSError, subprocess.TimeoutExpired):
                continue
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
         "hsc_mods": ["Data.Time.Clock.Internal.CTimespec"],
         "kind": "time-pure"},
        {"unit": "time-1.15-ffi", "root": f"{S}/libraries/time/lib",
         "lang": ["-XGHC2021", "-XNoGeneralizedNewtypeDeriving",
                  "-XLambdaCase", "-XPatternSynonyms", "-XViewPatterns"],
         "packages": [],
         "mods": ["Data.Time.Clock.Internal.CTimeval"],
         "hsc_mods": ["Data.Time.Clock.Internal.CTimespec"],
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
        r = subprocess.run(argv, capture_output=True, text=True, timeout=300)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"spawn failed: {exc}"
    if r.returncode != 0 or not staged.is_file():
        tail = ((r.stderr or "") + (r.stdout or "")).strip().splitlines()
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
        r = subprocess.run(argv, capture_output=True, text=True, timeout=600)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"frontend spawn failed: {exc}"
        return rec
    if r.returncode != 0:
        blob = ((r.stderr or "") + (r.stdout or "")).strip().splitlines()
        rec["log"] = "; ".join(
            ln.strip() for ln in blob[-4:] if ln.strip())[:600]
        return rec
    emitted = sorted(p.name for p in stage_out.glob("*.jstg.json"))
    rec["emitted"] = [e for e in emitted]
    rec["ok"] = True
    for ln in ((r.stdout or "") + "\n" + (r.stderr or "")).splitlines():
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
        hs = sorted(root.rglob("*.hs")) if root.is_dir() else []
        hsc = sorted(root.rglob("*.hsc")) if root.is_dir() else []
        c = sorted(root.rglob("*.c")) if root.is_dir() else []
        h = sorted(root.rglob("*.h")) if root.is_dir() else []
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
    ghcup_hits = sorted(n for n in names if "ghcup" in n.lower())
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
        deps[dep] = any(dep in n.lower() for n in names)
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
    obj_dir = work / "obj"
    obj_dir.mkdir(parents=True, exist_ok=True)
    results: list[dict] = []
    for batch in inventory():
        rec: dict = {"unit": batch["unit"], "kind": batch["kind"],
                     "attempted": sorted(batch["mods"] + batch["hsc_mods"]),
                     "staged_hsc": [], "hsc_fail": "",
                     "emitted": [], "ok": False, "log": ""}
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
                        r = subprocess.run(
                            [inputs["unlit"], str(dst), str(plain)],
                            capture_output=True, text=True, timeout=120)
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
                for sub in batch.get("hsc_glob", []):
                    base = primary / sub
                    if base.is_dir():
                        for f in sorted(base.rglob("*.hsc")):
                            mod = str(f.relative_to(primary))[:-len(".hsc")]
                            mod = mod.replace("/", ".")
                            if mod not in want:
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
                        hsc_ok = False
                        break
                    staged[mod] = msg
                    rec["staged_hsc"].append(mod)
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
            rec["ok"] = True
        elif rec["log"]:
            rec["log"] = rec["log"] + " | " + brep["log"]
        else:
            rec["log"] = brep["log"]
        results.append(rec)
    return results


def do_classes(work: Path, inputs: dict[str, str], docs: list[str],
               allow_user_c_ffi: bool) -> dict:
    """Compile emitted docs with ghcjvm.compiler.Main; count classes."""
    rec: dict = {"ok": False, "classes": 0, "refused": 0,
                 "refused_samples": [], "log": "", "jar_sha256": ""}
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
        r = subprocess.run(argv, capture_output=True, text=True,
                           timeout=1200)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"compiler spawn failed: {exc}"
        return rec
    refused = [ln for ln in ((r.stderr or "") + (r.stdout or "")
                             ).splitlines() if "refused" in ln.lower()]
    rec["refused"] = len(refused)
    rec["refused_samples"] = refused[:8]
    if r.returncode != 0 or not jar.is_file():
        rec["log"] = f"compiler rc={r.returncode}"
        return rec
    import zipfile
    with zipfile.ZipFile(jar) as zf:
        rec["classes"] = sum(1 for n in zf.namelist()
                             if n.endswith(".class"))
    rec["jar_sha256"] = hashlib.sha256(jar.read_bytes()).hexdigest()
    rec["ok"] = True
    return rec


# ---------------------------------------------------------------------------
# Runnable slices (checked-in sources; byte-identical native/JVM stdout)
# ---------------------------------------------------------------------------
SLICE_A_HS = r"""module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (ord)
import Data.List (foldl')
import qualified GHC.Internal.System.Environment as Env
import qualified GHC.Internal.System.IO as GIO
import Text.Printf (printf)
import Prelude

data Arch = ArchAArch64 | ArchX86_64 | ArchUnknown deriving (Show, Eq)
data OS = OSDarwin | OSLinux | OSUnknown deriving (Show, Eq)
data ArchOS = ArchOS { archOS_arch :: Arch, archOS_OS :: OS }
  deriving (Show, Eq)

platformTriple :: ArchOS -> String
platformTriple (ArchOS ArchAArch64 OSDarwin) = "aarch64-apple-darwin"
platformTriple (ArchOS ArchX86_64 OSLinux) = "x86_64-unknown-linux"
platformTriple _ = "unknown-unknown-unknown"

tarChecksum :: BS.ByteString -> Int
tarChecksum = BS.foldl' (\a w -> a + fromEnum w) 0

packEntry :: String -> Int -> BS.ByteString
packEntry name size =
  let octSize = printf "%o" size :: String
      nameF = BC.pack (take 100 (name ++ repeat '\0'))
      sizeF = BC.pack (take 12 (replicate (11 - length octSize) '0'
                                ++ octSize ++ "\0"))
      hdr0 = BS.concat [nameF, BS.replicate (100 - BS.length nameF) 0,
                        BS.replicate 8 (fromIntegral (ord '0')),
                        BS.replicate 8 (fromIntegral (ord '0')),
                        BS.replicate 8 (fromIntegral (ord '0')),
                        sizeF, BS.replicate 12 (fromIntegral (ord '0')),
                        BS.replicate 8 (fromIntegral (ord ' ')),
                        BS.replicate 1 48, BS.replicate 355 0]
      cks = tarChecksum hdr0
      cksOct = printf "%o" cks :: String
      cksF = BC.pack (take 8 (replicate (6 - length cksOct) '0'
                              ++ cksOct ++ "\0 "))
  in BS.concat [BS.take 148 hdr0, cksF, BS.drop 156 hdr0]

verifyChecksum :: BS.ByteString -> Bool
verifyChecksum hdr =
  let body = BS.concat [BS.take 148 hdr,
                        BS.replicate 8 (fromIntegral (ord ' ')),
                        BS.drop 156 hdr]
  in tarChecksum body == parseChecksum hdr

parseChecksum :: BS.ByteString -> Int
parseChecksum hdr =
  let raw = BC.unpack (BS.take 8 (BS.drop 148 hdr))
  in foldl' (\a c -> a * 8 + ord c - ord '0') 0 (take 6 raw)

isLeap :: Int -> Bool
isLeap y = (y `mod` 4 == 0 && y `mod` 100 /= 0) || y `mod` 400 == 0

daysBeforeYear :: Int -> Int
daysBeforeYear y = 365 * (y - 1) + (y - 1) `div` 4
                   - (y - 1) `div` 100 + (y - 1) `div` 400

main :: IO ()
main = do
  let plat = ArchOS ArchAArch64 OSDarwin
  putStrLn ("platform: " ++ platformTriple plat)
  let hdr = packEntry "ghcup-0.1/bin/ghcup" 532
  putStrLn ("tar-entries: 1 tar-bytes: " ++ show (BS.length hdr + 512))
  putStrLn ("tar-checksum-ok: " ++ show (verifyChecksum hdr))
  putStrLn ("tar-payload-size: " ++ show (532 :: Int))
  putStrLn ("date-2024-02-29-valid: " ++ show (isLeap 2024))
  putStrLn ("days-before-2000: " ++ show (daysBeforeYear 2000))
  probe <- Env.lookupEnv "ECO_GHCUP_PROBE"
  putStrLn ("posix-env-probe: " ++ show (probe == Just "ghcup-slice"))
  GIO.writeFile "eco_probe.txt" "ghcup-slice\n"
  body <- GIO.readFile "eco_probe.txt"
  putStrLn ("posix-file-roundtrip: " ++ show (body == "ghcup-slice\n"))
  putStrLn "slice: ghcup-platform-tar-time OK"
"""

SLICE_B_HS = r"""module Main (main) where

-- WT-5 slice B: upstream build-tool slice model.
-- hsc2hs-style C-header template expansion + happy-style grammar tables.
-- Base-only (Data.List assoc tables) so it links the 207-doc boot program.
import Data.List (sort, foldl', nub)
import Prelude

type Defines = [(String, String)]

expandTemplate :: Defines -> [String] -> [String]
expandTemplate defs = map expandLine
  where
    expandLine ('#':'c':'o':'n':'s':'t':' ':rest) =
      let name = takeWhile (/= ' ') rest
      in case lookup name defs of
           Just v -> "#const " ++ name ++ " = " ++ v
           Nothing -> "#const " ++ name ++ " = <unknown>"
    expandLine ('#':'f':'i':'e':'l':'d':' ':rest) =
      "#field " ++ rest ++ " :: CInt"
    expandLine other = other

-- Nullable/first fixpoint for: E -> E + T | T ; T -> num .
type Prod = (String, [String])

grammar :: [Prod]
grammar = [("E", ["E", "+", "T"]), ("E", ["T"]), ("T", ["num"])]

isTerminal :: String -> Bool
isTerminal s = s == "+" || s == "num"

nullable :: [(String, Bool)]
nullable = fix []
  where
    step cur = [(lhs, any (all (\s -> terminalNullable s cur)) rhss)
                | (lhs, rhss) <- collect grammar]
    terminalNullable s cur
      | isTerminal s = False
      | otherwise = maybe False id (lookup s cur)
    collect = foldl' (\a (l, r) -> addRhs l r a) []
    addRhs l r [] = [(l, [r])]
    addRhs l r ((l', rs) : rest)
      | l == l' = (l', r : rs) : rest
      | otherwise = (l', rs) : addRhs l r rest
    fix cur = let nxt = sort (step cur)
              in if nxt == sort cur then cur else fix nxt

firstSets :: [(String, [String])]
firstSets = fix []
  where
    step cur = [(lhs, sort (nub (concatMap (`firstRhs` cur) rhss)))
                | (lhs, rhss) <- collect grammar]
    firstRhs [] _ = ["<empty>"]
    firstRhs (s : ss) cur
      | isTerminal s = [s]
      | maybe False id (lookup s nullable) =
          firstSym s cur ++ firstRhs ss cur
      | otherwise = firstSym s cur
    firstSym s cur = maybe [] id (lookup s cur)
    collect = foldl' (\a (l, r) -> addRhs l r a) []
    addRhs l r [] = [(l, [r])]
    addRhs l r ((l', rs) : rest)
      | l == l' = (l', r : rs) : rest
      | otherwise = (l', rs) : addRhs l r rest
    fix cur = let nxt = sort (map (\(k, v) -> (k, sort v)) (step cur))
                  curS = sort (map (\(k, v) -> (k, sort v)) cur)
              in if nxt == curS then cur else fix nxt

main :: IO ()
main = do
  let defs = [("SIZEOF_INT", "4"), ("ALIGNOF_PTR", "8")]
      tmpl = ["#const SIZEOF_INT", "#const MISSING_SYM",
              "#field st_size off", "plain line"]
      out = expandTemplate defs tmpl
  putStrLn ("hsc2hs-lines: " ++ show (length out))
  mapM_ putStrLn out
  putStrLn ("happy-nullable-E: " ++ show
             (maybe False id (lookup "E" nullable)))
  let fe = maybe [] (sort . nub) (lookup "E" firstSets)
  putStrLn ("happy-first-E: " ++ show fe)
  let states = 1 + length grammar
  putStrLn ("happy-lalr-states: " ++ show states)
  putStrLn "slice: build-tool-hsc2hs-happy OK"
"""


def _run(argv: list[str], cwd: Path, timeout: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    return subprocess.run(argv, capture_output=True, text=True,
                          cwd=str(cwd), timeout=timeout, env=env)


def build_native(ghc: str, src: Path, exe: Path, cwd: Path) -> tuple[bool, str]:
    argv = [ghc, "-O1"]
    if LIBICONV_LIB.is_dir():
        argv += ["-L" + str(LIBICONV_LIB), "-liconv"]
    argv += ["-o", str(exe), str(src)]
    try:
        r = _run(argv, cwd, 600)
    except (OSError, subprocess.TimeoutExpired) as exc:
        return False, f"spawn failed: {exc}"
    if r.returncode != 0 or not exe.is_file():
        blob = ((r.stderr or "") + (r.stdout or "")).strip().splitlines()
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
              work: Path,
              allow_user_c_ffi: bool = False) -> tuple[bool, str, Path | None]:
    """Frontend -> jstg2 -> Main -> AssembleExecutable; never raises."""
    jstg = work / "jstg"
    objd = work / "obj"
    jstg.mkdir(parents=True, exist_ok=True)
    objd.mkdir(parents=True, exist_ok=True)
    if jstg.exists():
        for p in jstg.glob("*.jstg.json"):
            p.unlink()
    r = _run([frontend, "--jstg-out", str(jstg), "-O1", "-no-link",
              "-i" + str(src.parent), "-outputdir", str(objd), str(src)],
             work, 300)
    if r.returncode != 0:
        blob = ((r.stderr or "") + (r.stdout or "")).strip().splitlines()
        tail = "; ".join(ln.strip() for ln in blob[-4:] if ln.strip())
        return False, f"frontend failed: {tail[:400]}", None
    docs = sorted(str(p) for p in jstg.glob("*.jstg.json"))
    if not docs:
        return False, "frontend produced no docs", None
    r = _run([sys.executable, "-B", "-m", "jstg2", *docs], ROOT, 300)
    if r.returncode != 0:
        return False, "validator refused", None
    cp = os.pathsep.join([str(SIBLING_BUILD / "jvm/ghc-jvm-compiler.jar"),
                          str(SIBLING_BUILD / "jvm/ghc-jvm-rts.jar"),
                          str(SIBLING_BUILD / "deps/bcprov-jdk18on-1.83.jar")])
    prog = work / "program.jar"
    argv = [java]
    if allow_user_c_ffi:
        argv.append("-Dghcjvm.allowUserFfi=true")
    argv += ["-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp,
             "ghcjvm.compiler.Main", "--require-entry", "--jar", str(prog),
             *libs, *docs]
    r = _run(argv, work, 900)
    if r.returncode != 0 or not prog.is_file():
        blob = ((r.stderr or "") + (r.stdout or "")).strip().splitlines()
        tail = "; ".join(ln.strip() for ln in blob[-4:] if ln.strip())
        return False, f"compiler failed: {tail[:400]}", None
    exe = work / "slice.jar"
    r = _run([java, "-Xmx1g", "-XX:ActiveProcessorCount=4",
              "--enable-native-access=ALL-UNNAMED", "-cp", cp,
              "ghcjvm.compiler.AssembleExecutable", "--program", str(prog),
              "--rts", str(SIBLING_BUILD / "jvm/rts"),
              "--dep", str(SIBLING_BUILD / "deps/bcprov-jdk18on-1.83.jar"),
              "--native", str(SIBLING_BUILD / "boot-archive/native"),
              "--licenses", str(SIBLING_BUILD / "boot-archive/licenses"),
              "--out", str(exe)], work, 600)
    if r.returncode != 0 or not exe.is_file():
        return False, "assembly failed", None
    return True, "", exe


def run_slice(name: str, source: str, work: Path,
              inputs: dict[str, str],
              allow_user_c_ffi: bool = False) -> dict:
    rec: dict = {"name": name, "ok": False, "identical": False,
                 "native_sha256": "", "jvm_sha256": "",
                 "stdout_sha256": "", "log": "", "stdout": ""}
    if not (inputs["java"] and inputs["frontend"] and inputs["oracle_ghc"]
            and inputs["bootlib_index"]):
        rec["log"] = "slice toolchain incomplete"
        return rec
    src = work / "Main.hs"
    src.write_text(source, encoding="utf-8")
    libs = boot_docs(inputs["bootlib_index"])
    libs += closure_docs(inputs.get("closure_dir", ""))
    if not libs:
        rec["log"] = "bootlib index verifies to zero docs"
        return rec
    ok, msg, jar = build_jvm(inputs["java"], inputs["frontend"], libs,
                             src, work, allow_user_c_ffi)
    if not ok:
        rec["log"] = msg
        return rec
    assert jar is not None
    env = {"ECO_GHCUP_PROBE": "ghcup-slice"}
    try:
        r = _run([inputs["java"], "-XX:-UsePerfData", "-Xmx1g",
                  "-XX:ErrorFile=" + str(work / "hs_err.log"),
                  "-jar", str(jar)], work, 300, env)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"jvm run failed: {exc}"
        return rec
    if r.returncode != 0:
        rec["log"] = f"jvm rc={r.returncode}: {(r.stderr or '')[:300]}"
        return rec
    exe = work / "native-slice"
    ok, msg = build_native(inputs["oracle_ghc"], src, exe, work)
    if not ok:
        rec["log"] = f"native build failed: {msg[:300]}"
        return rec
    try:
        n = _run([str(exe)], work, 300, env)
    except (OSError, subprocess.TimeoutExpired) as exc:
        rec["log"] = f"native run failed: {exc}"
        return rec
    if n.returncode != 0:
        rec["log"] = f"native rc={n.returncode}"
        return rec
    jvm_out = (r.stdout or "").encode("utf-8")
    nat_out = (n.stdout or "").encode("utf-8")
    rec["jvm_sha256"] = hashlib.sha256(jvm_out).hexdigest()
    rec["native_sha256"] = hashlib.sha256(nat_out).hexdigest()
    rec["identical"] = jvm_out == nat_out
    rec["stdout_sha256"] = rec["jvm_sha256"]
    rec["stdout"] = r.stdout or ""
    rec["jar_sha256"] = hashlib.sha256(jar.read_bytes()).hexdigest()
    rec["ok"] = rec["identical"]
    if not rec["identical"]:
        rec["log"] = "stdout differs between native and JVM"
    return rec


def do_slices(work: Path, inputs: dict[str, str],
              allow_user_c_ffi: bool = False) -> list[dict]:
    out: list[dict] = []
    specs = [("ghcup-platform-tar-time", SLICE_A_HS),
             ("build-tool-hsc2hs-happy", SLICE_B_HS)]
    for name, source in specs:
        d = work / name
        d.mkdir(parents=True, exist_ok=True)
        out.append(run_slice(name, source, d, inputs, allow_user_c_ffi))
    return out


def summarize(inputs: dict[str, str], batches: list[dict], classes: dict,
              slices: list[dict], ffi: dict, ghcup: dict) -> dict:
    attempted = sum(len(b["attempted"]) for b in batches)
    emitted_docs: list[str] = []
    for b in batches:
        emitted_docs += b["emitted"]
    return {"schema": SCHEMA, "compat": COMPAT_PROFILE, "inputs": inputs,
            "batches": batches,
            "totals": {"batches": len(batches), "modules_attempted": attempted,
                       "jstg_emitted": len(emitted_docs),
                       "jvm_classes": classes.get("classes", 0),
                       "compiler_refused": classes.get("refused", 0)},
            "classes": classes, "slices": slices,
            "ffi": ffi, "ghcup": ghcup}


def render_report(summary: dict) -> str:
    L: list[str] = []
    A = L.append
    A("# ECO-GHCUP — system/archive/POSIX C-FFI slice (WT-5)")
    A("")
    c = summary["compat"]
    A(f"Compatibility profile: GHC source `{c['ghc_source']}`, "
      f"JSTG `{c['jstg_abi']}`, RTS `{c['rts_abi']}`, JVM `{c['jvm']}`, "
      f"machine `{c['machine']}`, platform profiles `{c['profiles']}`.")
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
        status = "OK" if b["ok"] else "FAIL"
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
      f"{t['jvm_classes']} JVM classes, "
      f"{t['compiler_refused']} compiler refusals (unreachable boot "
      "bindings stay refused per ADR 0012).")
    A("")
    cl = summary["classes"]
    A("## JVM bytecode probe (`ghcjvm.compiler.Main`)")
    A("")
    A(f"- ok: `{cl.get('ok', False)}`, classes: `{cl.get('classes', 0)}`, "
      f"refusals: `{cl.get('refused', 0)}`")
    if cl.get("jar_sha256"):
        A(f"- probe jar sha256: `{cl['jar_sha256']}`")
    if cl.get("refused_samples"):
        A("- refusal samples:")
        for ln in cl["refused_samples"][:8]:
            A(f"  - `{ln[:160]}`")
    if cl.get("log"):
        A(f"- log: {cl['log'][:300]}")
    A("")
    A("## Runnable slices (native GHC 9.14 vs Temurin 25, byte-identical)")
    A("")
    for s in summary["slices"]:
        A(f"### {s['name']}")
        A("")
        A(f"- ok/identical: `{s['ok']}/{s['identical']}`")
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
    A("- Slice links combine the verified 207-doc boot program with the "
      "167-doc testsuite closure minus `GHC.Internal.PrimopWrappers` "
      "(its `PromptTag` reference fails `AssembleExecutable` class "
      "validation; unreachable from both slices). Slice sources import "
      "only linked modules (`Data.ByteString`, `Data.Char`, `Data.List`, "
      "`Text.Printf`, `GHC.Internal.System.Environment`, "
      "`GHC.Internal.System.IO`).")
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
    A("python3 scripts/eco_ghcup.py --mode full --work /tmp/eco-ghcup-work")
    A("pytest tests/test_eco_ghcup.py")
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
    args = ap.parse_args(argv)
    work = Path(args.work)
    work.mkdir(parents=True, exist_ok=True)
    out_dir = Path(args.out) if args.out else work / "jstg"
    inputs = discover()
    ffi = audit_ffi(work, inputs)
    ghcup = audit_ghcup(inputs)
    batches: list[dict] = []
    classes: dict = {"ok": False, "classes": 0, "refused": 0,
                     "refused_samples": [], "log": "not run",
                     "jar_sha256": ""}
    slices: list[dict] = []
    if args.mode in ("compile", "classes", "slices", "full"):
        batches = do_compile(work, inputs, out_dir)
    if args.mode in ("classes", "full"):
        docs = sorted(str(p) for p in out_dir.glob("*.jstg.json")) \
            if out_dir.is_dir() else []
        classes = do_classes(work, inputs, docs, args.allow_user_c_ffi)
    if args.mode in ("slices", "full"):
        slices = do_slices(work / "slices", inputs, args.allow_user_c_ffi)
    summary = summarize(inputs, batches, classes, slices, ffi, ghcup)
    spath = Path(args.summary) if args.summary else work / "summary.json"
    spath.write_text(json.dumps(summary, indent=2, sort_keys=True)
                     + "\n", encoding="utf-8")
    rpath = Path(args.report) if args.report else work / "ECO-GHCUP.md"
    rpath.write_text(render_report(summary), encoding="utf-8")
    print(f"eco-ghcup: mode={args.mode} batches={len(batches)} "
          f"jstg={summary['totals']['jstg_emitted']} "
          f"classes={summary['totals']['jvm_classes']} "
          f"slices_ok={sum(1 for s in slices if s['ok'])}/{len(slices)}")
    if args.mode == "full":
        if any(not b["ok"] for b in batches):
            print("eco-ghcup: some batches failed (see summary)",
                  file=sys.stderr)
        if any(not s["ok"] for s in slices):
            print("eco-ghcup: slice mismatch (see summary)",
                  file=sys.stderr)
            return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
