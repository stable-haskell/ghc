#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WT-3 deterministic builder & vertical-slice runner for the cabal-install ecosystem.

Compiles Layer-1 boot libraries (pretty, stm, exceptions, os-string,
filepath, parsec) and Layer-2 Cabal packages (Cabal-syntax, Cabal,
cabal-install-solver, cabal-install lib) from the pinned GHC 9.14
sources through ``ghc-jvm-frontend --jstg-out`` into ``.jstg.json``
documents, then builds and executes standalone JVM vertical slices on
Temurin 25 (via the sibling checkout's ``UpstreamTestsuiteBatchDriver``
+ ``ghcjvm.rts.Main``) and compares slice stdout byte-for-byte against
the native GHC 9.14 oracle (``INV-TEST-001`` differential oracle).

Layout of the work directory (``--workdir``, default
``.build/eco-cabal-install``):

- ``jstg/<unit-id>/``: emitted ``.jstg.json`` documents, one batch per unit.
- ``slices/<name>/``: per-slice Main sources, native outputs, JVM jars.
- ``results.json``: machine-readable per-unit and per-slice records.

Idempotence: a unit batch is skipped when every expected document is
already present and parses (``--rebuild`` forces recompilation).
Determinism: one frontend invocation per unit (self-consistent
same-unit interface hashes, exactly like
``scripts/build_testsuite_closure.py``); fixed ``-O1``; argv-style
subprocesses with bounded timeouts; no network.

Flag notes (all verified against the pinned oracle ``ghc``):
- Layer-1 units use their ``.cabal`` ``other-extensions`` verbatim,
  except ``stm`` (per-module ``{-# LANGUAGE Safe #-}`` pragmas conflict
  with a command-line ``-XTrustworthy``, so neither Safe dialect flag
  is passed globally).
- ``Cabal-syntax``/``Cabal`` use their ``.cabal`` extensions with two
  justified deviations: ``-XTypeFamilies`` is *omitted* (no module uses
  type families; its only effect is implying ``MonoLocalBinds``, which
  breaks the rank-2 ``singletonF``/``moduleRenamingParsec`` call sites
  the sources explicitly eta-expand for) and ``-XExtendedDefaultRules``
  is *added* (the reference build necessarily resolves the
  ``Foldable.elem``/``OverloadedStrings`` ambiguity sites; vanilla GHC
  9.14 rejects them without it).
- ``Cabal-syntax`` needs its generated ``Lexer.hs`` (alex output found
  in the oracle build dir, ``-i`` first), the ``autogen/cabal_macros.h``
  include, and ``-fno-ignore-asserts`` (matching its ``ghc-options``).
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import queue
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

TOOL = "eco_cabal_install.py"
TOOL_VERSION = "1.0"

# Note [B3 Python Tooling Perf]
# Single-pass O(N) batch planning: module/exclude membership is tested
# against frozensets (not list scans), per-round argv filtering and
# importer blame use precomputed flag/root sets with one dict/set
# lookup per element, guard-edge import regexes are compiled once per
# distinct module and cached, and the shadow-hide marker file is read
# once per process per marker (memoized) instead of once per hidden
# file. Batch contents, JSON records, and refusal behavior are
# unchanged.
# See Note [B3 Python Tooling Perf].

# Cabal-syntax documents nest STG deeply (representation annotations);
# Python's default 1000-frame limit cannot decode the deepest ones.
sys.setrecursionlimit(100000)

ROOT = Path(__file__).resolve().parents[1]

PINNED_SOURCE = Path(
    "/nix/store/fzfi416zncwdg5hwkp80jl69jbz6fnjk-ghc-9.14.1-source/libraries")
ORACLE = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14")
ORACLE_GHC = ORACLE / "bin/ghc"

CABAL_SYNTAX_ROOT = Path(
    "/nix/store/2qs3fm6n3l4ja2v8qcrra0bnv0rpjfkv"
    "-source-Cabal-syntax-lib-Cabal-syntax-root/Cabal-syntax")
CABAL_ROOT = Path(
    "/nix/store/zb7jbxzwjwcjwx1bv4jkz6kmwplly5ah"
    "-source-Cabal-lib-Cabal-root/Cabal")
SOLVER_ROOT = Path(
    "/nix/store/29zrz2qfk4ymikabkq6a4i1zjwpzniqn"
    "-source-cabal-install-solver-lib-cabal-install-solver-root"
    "/cabal-install-solver")
INSTALL_LIB_ROOT = Path(
    "/nix/store/gwzc63f0d12517v5ycxiwa15wawmaz74"
    "-source-cabal-install-lib-cabal-install-root/cabal-install")
INSTALL_EXE_ROOT = Path(
    "/nix/store/j2ihw1qkaqn84li66fqilk4drsrx17k2"
    "-source-cabal-install-exe-cabal-root/cabal-install")

# Pinned third-party sdists compiled home (same batch): the offline
# oracle does not install these packages, and each is pure Haskell
# (no .hsc, no FFI, no C sources) whose own imports are all satisfied
# by the oracle or by this same map. Packages needing C, .hsc,
# configure, or further absent sources (tar + tar-internal, zlib,
# HTTP + network, hackage-security, cryptohash-sha256, ed25519,
# base64-bytestring, regex-posix, async + hashable, random + splitmix,
# resolv) are NEVER shadowed; their importers stay excluded instead
# (see INSTALL_SEED_EXCLUDE and the report). Value: (tarball name,
# source subdirs relative to the extracted top dir; "" means the top
# dir itself; "<os>" selects the open-browser platform branch).
DEP_SDIST = {
    "edit-distance-0.2.2.1":
        ("v29bi8zz0vjlz77xavvms2zf7hwwmhhz-edit-distance-0.2.2.1.tar.gz",
         [""]),
    "network-uri-2.6.4.2":
        ("jzwm4kwkhsdkpk8w44mr6kpcq5ja62x6-network-uri-2.6.4.2.tar.gz",
         [""]),
    "open-browser-0.4.0.0":
        ("shqyiws8imf6c9h8859qh2kzpbdrphq9-open-browser-0.4.0.0.tar.gz",
         ["lib", "lib/<os>"]),
    "safe-exceptions-0.1.7.4":
        ("5zaq4mnyvy4jl3gk25lj9wh4436n7sr9-safe-exceptions-0.1.7.4.tar.gz",
         ["src"]),
}

# Install-lib modules whose OWN imports reach never-shadowed packages
# (seed for the downsweep-derived closure; each seed is re-validated
# with the real preprocessor before it counts, so guarded imports
# never over-exclude). Hackage.Security, HTTP/Network, tar, zlib,
# Crypto.Hash.SHA256, Text.Regex.Posix, Control.Concurrent.Async.
INSTALL_SEED_EXCLUDE = [
    "Distribution.Client.BuildReports.Upload",
    "Distribution.Client.CmdUpdate",
    "Distribution.Client.Compat.Tar",
    "Distribution.Client.Errors",
    "Distribution.Client.FetchUtils",
    "Distribution.Client.GZipUtils",
    "Distribution.Client.GlobalFlags",
    "Distribution.Client.HashValue",
    "Distribution.Client.HttpUtils",
    "Distribution.Client.IndexUtils",
    "Distribution.Client.IndexUtils.Timestamp",
    "Distribution.Client.List",
    "Distribution.Client.ProjectConfig",
    "Distribution.Client.ProjectPlanning",
    "Distribution.Client.Security.HTTP",
    "Distribution.Client.SrcDist",
    "Distribution.Client.Tar",
    "Distribution.Client.Targets",
    "Distribution.Client.Upload",
]

# Solver seeds: none (network-uri and edit-distance are shadowed home;
# the only known gap is the missing MessageUtils test source, which
# surfaces as missing_sources, never as an exclusion).
SOLVER_EXCLUDE: list[str] = []


def _os_dep_subdir() -> str:
    """Platform branch for the open-browser sources."""
    if sys.platform == "darwin":
        return "unix-like/open"
    if sys.platform.startswith("linux"):
        return "unix-like/xdg-open"
    if sys.platform == "win32":
        return "windows"
    return "unsupported-os"


def ensure_dep_sources(workdir: Path, spec: UnitSpec) -> None:
    """Extract pinned third-party sdists and shadow them home.

    Deterministic: fixed tarballs, fixed layout; skipped when the
    marker for each package is present. Appends one -i dir per
    configured source subdir (order is irrelevant: nothing installed
    in the oracle provides these modules).
    """
    import tarfile
    base = workdir / "extsrc" / "deps"
    base.mkdir(parents=True, exist_ok=True)
    added: list[Path] = []
    for name, (tarball, subdirs) in sorted(DEP_SDIST.items()):
        dest = base / name
        marker = dest / ".eco-extracted"
        if not marker.is_file():
            with tarfile.open(Path("/nix/store") / tarball, "r:gz") as tf:
                try:
                    tf.extractall(dest, filter="data")
                except TypeError:
                    # Python < 3.12 predates the filter parameter; the
                    # tarballs are pinned store content.
                    tf.extractall(dest)
            marker.write_text(tarball + "\n", encoding="utf-8")
        tops = sorted(d for d in dest.iterdir() if d.is_dir())
        if len(tops) != 1:
            raise SystemExit(f"unexpected layout in {dest}: {tops}")
        root = tops[0]
        for sub in subdirs:
            cand = (root if sub in ("", ".")
                    else root / sub.replace("<os>", _os_dep_subdir()))
            if not cand.is_dir():
                raise SystemExit(f"missing dep src dir {cand}")
            added.append(cand)
    spec.src_dirs = [*spec.src_dirs, *added]


#: Version stamped into the generated Paths_cabal_install module; must
#: match the install snapshot's `Version:` field.
INSTALL_VERSION = "3.17.0.0"


def ensure_paths_module(workdir: Path, spec: UnitSpec) -> None:
    """Generate the Cabal-autogen Paths_cabal_install module.

    Paths_* modules are build artifacts Cabal generates at configure
    time (like cabal_macros.h), not third-party sources; generating
    the fixed-shape module keeps the --version slice faithful without
    synthesizing any missing dependency.
    """
    dest = workdir / "extsrc" / "autogen" / "Paths_cabal_install.hs"
    if not dest.is_file():
        ver = ", ".join(INSTALL_VERSION.split("."))
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_text(
            "{-# LANGUAGE CPP #-}\n"
            "{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}\n"
            "{-# OPTIONS_GHC -w #-}\n"
            "module Paths_cabal_install (\n"
            "    version,\n"
            "    getBinDir, getLibDir, getDynLibDir, getDataDir,\n"
            "    getLibexecDir, getDataFileName, getSysconfDir\n"
            "  ) where\n"
            "\n"
            "import qualified Control.Exception as Exception\n"
            "import Data.Version (Version(..))\n"
            "import System.Environment (getEnv)\n"
            "import Prelude\n"
            "\n"
            "version :: Version\n"
            f"version = Version [{ver}] []\n"
            "\n"
            "getBinDir, getLibDir, getDynLibDir, getDataDir, getLibexecDir,"
            " getSysconfDir :: IO FilePath\n"
            "getBinDir = catchIO (getEnv \"cabal_install_bindir\") "
            "(\\_ -> return \"/opt/cabal-install-3.17.0.0/bin\")\n"
            "getLibDir = catchIO (getEnv \"cabal_install_libdir\") "
            "(\\_ -> return \"/opt/cabal-install-3.17.0.0/lib\")\n"
            "getDynLibDir = catchIO (getEnv \"cabal_install_dynlibdir\") "
            "(\\_ -> return \"/opt/cabal-install-3.17.0.0/lib\")\n"
            "getDataDir = catchIO (getEnv \"cabal_install_datadir\") "
            "(\\_ -> return \"/opt/cabal-install-3.17.0.0/share\")\n"
            "getLibexecDir = catchIO (getEnv \"cabal_install_libexecdir\") "
            "(\\_ -> return \"/opt/cabal-install-3.17.0.0/libexec\")\n"
            "getSysconfDir = catchIO (getEnv \"cabal_install_sysconfdir\") "
            "(\\_ -> return \"/opt/cabal-install-3.17.0.0/etc\")\n"
            "\n"
            "getDataFileName :: FilePath -> IO FilePath\n"
            "getDataFileName name = do\n"
            "  dir <- getDataDir\n"
            "  return (dir ++ \"/\" ++ name)\n"
            "\n"
            "catchIO :: IO a -> (Exception.IOException -> IO a) -> IO a\n"
            "catchIO = Exception.catch\n",
            encoding="utf-8")
    if dest.parent not in spec.src_dirs:
        spec.src_dirs = [*spec.src_dirs, dest.parent]


def ensure_install_extras(workdir: Path, spec: UnitSpec) -> None:
    """Install-batch preparation: deps + Paths + syntax/Cabal shadows."""
    ensure_dep_sources(workdir, spec)
    ensure_paths_module(workdir, spec)
    ensure_syntax_shadow(workdir, spec)
    ensure_cabal_shadow(workdir, spec)

# Sibling checkout carrying the built JVM toolchain (compiler classes,
# boot archive, RTS jar). Used ONLY for the JVM lower+run step;
# `.jstg.json` emission needs just the frontend + oracle + sources.
# Override with --build-root.
DEFAULT_BUILD_ROOT = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/.build")

TEMURIN_JAVA = Path(
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q"
    "-temurin-bin-25.0.3/bin/java")

FRONTEND_TIMEOUT = 1500
DRIVER_TIMEOUT = 600
RUNTIME_TIMEOUT = 120
#: Native oracle compiles of slice Mains (standalone Mach-O binaries via
#: the pinned GHC, then executed under the deny-default sandbox profile).
ORACLE_TIMEOUT = 600


# --------------------------------------------------------------------------
# Sandboxed subprocesses
# --------------------------------------------------------------------------
#
# Every compiler, oracle, and generated-program child runs argv-style with
# a credential-stripped environment (``_sanitized_process_env``), in its
# own process session (``start_new_session=True``), and with whole-group
# SIGKILL + reap on timeout. Generated programs additionally go through
# ``run_sandboxed_program``, which delegates to ``scripts/jvm_sandbox.py``
# (deny-default ``sandbox-exec`` profile, ``readable`` limited to the
# named inputs).

try:  # Preferred shared harness (absent in this checkout).
    from run_test_matrix import (  # type: ignore
        _sanitized_process_env as _rtm_sanitized_env,
    )
except ImportError:  # Fallback below; identical contract.
    _rtm_sanitized_env = None
_rtm_sandboxed_program = None  # Retired: sandboxing goes via jvm_sandbox.


#: Substrings (upper-cased) that disqualify an env var from reaching a
#: child process. Ambient credentials must never reach compiler, oracle,
#: or generated-program subprocesses.
_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")


def _fallback_sanitized_env(
        extra: dict[str, str] | None = None) -> dict[str, str]:
    """Credential-stripped child environment (fallback implementation)."""
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in _SECRET_ENV_SUBSTRINGS)}
    env["GHC_DAEMON"] = "0"
    env["LC_ALL"] = "C"
    if extra:
        env.update(extra)
    return env


def _sanitized_process_env(
        extra: dict[str, str] | None = None) -> dict[str, str]:
    """Environment for every compiler/oracle/generated-program child."""
    if _rtm_sanitized_env is not None:
        if extra is None:
            return dict(_rtm_sanitized_env())
        return dict(_rtm_sanitized_env(extra))
    return _fallback_sanitized_env(extra)


def _java_bin() -> str:
    """Java launcher for JVM slices, honoring ``JAVA_HOME``/Temurin 25.

    Single helper shared by ``BatchDriver.start``, ``run_slice``, and
    ``collect_provenance`` so every leg resolves the same binary.
    """
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        return f"{java_home}/bin/java"
    return str(TEMURIN_JAVA)


def run_sandboxed_program(
        argv: list[str] | tuple[str, ...], *,
        cwd: Path | str,
        extra_ro_paths: object = (),
        extra_rw_paths: object = (),
        timeout: float,
        env: dict[str, str] | None = None,
        ) -> subprocess.CompletedProcess[bytes]:
    """Run a generated program inside the ``jvm_sandbox`` profile.

    Java launchers run with ``jdk`` derived from ``argv[0]`` and
    ``extra_ro_paths`` (rts, jar, posi, cwd, build root, ...) as the
    readable set. Compiled native oracle binaries run with ``readable``
    limited to ``jvm_sandbox.native_inputs(argv[0])`` (probed under the
    sanitized child environment) plus ``extra_ro_paths`` and ``cwd``.
    ``env`` is accepted for harness-API compatibility; only ``HOME``
    reaches the fixed sandbox environment (``jvm_sandbox`` allowlist).
    A reader-ended run with ``ended == "timeout"`` raises
    ``subprocess.TimeoutExpired``, like the pre-sandbox contract.
    """
    del extra_rw_paths  # Writes are confined to launch's private run dir.
    sys.path.insert(0, str(ROOT / "scripts"))
    import jvm_sandbox  # noqa: E402  -- generated programs run sandboxed
    ro = [Path(p) for p in (extra_ro_paths or ())]  # type: ignore[arg-type]
    if cwd is not None:
        ro.append(Path(cwd))
    args = [str(a) for a in argv]
    if Path(args[0]).name == "java":
        jdk = Path(args[0]).resolve().parent.parent
        env_extra = {"HOME": env["HOME"]} if env and "HOME" in env else None
        rec = jvm_sandbox.launch(
            args, readable=ro, timeout=timeout,
            cpu_seconds=int(timeout), jdk=jdk, env_extra=env_extra)
    else:
        sanitized = _sanitized_process_env()
        old_environ = dict(os.environ)
        os.environ.clear()
        os.environ.update(sanitized)
        try:
            inputs = jvm_sandbox.native_inputs(Path(args[0]))
        finally:
            os.environ.clear()
            os.environ.update(old_environ)
        env_extra = {"HOME": env["HOME"]} if env and "HOME" in env else None
        rec = jvm_sandbox.launch(
            args, readable=[*inputs, *ro], timeout=timeout,
            cpu_seconds=int(timeout), jdk=None, env_extra=env_extra)
    if rec.ended == "timeout":
        raise subprocess.TimeoutExpired(
            args, timeout, output=rec.stdout, stderr=rec.stderr)
    return subprocess.CompletedProcess(args, rec.status,
                                       rec.stdout, rec.stderr)


def _run_compiler(argv: list[str], *, timeout: float,
                  cwd: Path | str | None = None,
                  text: bool = True,
                  extra_env: dict[str, str] | None = None
                  ) -> subprocess.CompletedProcess:
    """Run one compiler/oracle/javac argv with sanitized env + group cleanup.

    New session per child; on timeout the whole process group is
    SIGKILLed and reaped before ``TimeoutExpired`` propagates.
    """
    env = _sanitized_process_env(extra_env)
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=None if cwd is None else str(cwd),
        env=env, text=text, start_new_session=True)
    try:
        out, err = proc.communicate(timeout=timeout)
    except subprocess.TimeoutExpired:
        # start_new_session=True guarantees pgid == proc.pid even after
        # the leader exits (never resolve the pgid from the leader pid
        # here: it raises ProcessLookupError once the leader is gone
        # while a descendant still holds the pipe open).
        pgid = proc.pid
        try:
            os.killpg(pgid, signal.SIGTERM)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        deadline = time.time() + 0.5
        while time.time() < deadline:
            try:
                os.killpg(pgid, 0)
            except (ProcessLookupError, PermissionError, OSError):
                break
            time.sleep(0.05)
        try:
            os.killpg(pgid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        for stream in (proc.stdout, proc.stderr):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


# --------------------------------------------------------------------------
# Toolchain resolution
# --------------------------------------------------------------------------

def resolve_frontend(explicit: str | None) -> Path:
    """Locate the pinned ``ghc-jvm-frontend`` binary."""
    cands: list[Path] = []
    if explicit:
        cands.append(Path(explicit))
    cands.append(ROOT / ".build/frontend/bin/ghc-jvm-frontend")
    cands.append(DEFAULT_BUILD_ROOT / "frontend/bin/ghc-jvm-frontend")
    for cand in cands:
        if cand.is_file():
            return cand
    raise SystemExit(
        f"ghc-jvm-frontend not found (tried {cands}); pass --frontend")


def resolve_build_root(explicit: str | None) -> Path | None:
    """Locate the built JVM toolchain dir (classes, boot jar, RTS jar).

    Returns ``None`` when absent; JVM slices are then skipped with a
    recorded reason instead of failing.
    """
    if explicit:
        cand = Path(explicit)
        return cand if cand.is_dir() else None
    env = os.environ.get("JVM_GHC_BUILD_ROOT")
    if env and Path(env).is_dir():
        return Path(env)
    if (ROOT / ".build/jvm/compiler").is_dir():
        return ROOT / ".build"
    if (DEFAULT_BUILD_ROOT / "jvm/compiler").is_dir():
        return DEFAULT_BUILD_ROOT
    return None


# --------------------------------------------------------------------------
# INV-COMP-003 compatibility tuple & provenance
# --------------------------------------------------------------------------
#
# Compatibility claims always name the GHC source profile, JSTG ABI, RTS
# ABI, JVM version, 64-bit machine model, and pure/native platform
# profile. ``collect_provenance`` probes the live toolchain for the
# concrete values plus content digests; ``write_results`` stamps the
# tuple into results.json and refuses to reuse records from a different
# toolchain/ABI.

GHC_SOURCE_PROFILE = "ghc-9.14.1"
JSTG_ABI = "1.0.0"
RTS_ABI = "ghcjvm-rts-1"
MACHINE_MODEL = "64-bit"
PLATFORM_PROFILE = "native-ffm"

#: Provenance fields compared for evidence reuse (the INV-COMP-003
#: tuple plus content digests that identify the exact toolchain build).
PROVENANCE_CMP_FIELDS = ("ghc_source_profile", "jstg_abi", "rts_abi",
                         "jvm_version", "machine_model", "platform_profile",
                         "frontend_sha256", "compiler_jar_sha256",
                         "rts_jar_sha256", "compiler_classes_sha256",
                         "rts_classes_sha256",
                         "compiler_test_classes_sha256")

#: Core keys that invalidate a reused ``out_dir``: when the stamped
#: ``.provenance.json`` sidecar disagrees on any of these, the cached
#: documents come from a different toolchain/ABI and are recompiled.
#: This is the full INV-COMP-003 tuple plus every content digest,
#: including the ``BatchDriver`` classpath class directories.
PROVENANCE_REUSE_FIELDS = ("frontend_sha256", "compiler_jar_sha256",
                           "rts_jar_sha256", "compiler_classes_sha256",
                           "rts_classes_sha256",
                           "compiler_test_classes_sha256",
                           "jstg_abi", "rts_abi", "ghc_source_profile",
                           "jvm_version", "machine_model",
                           "platform_profile")


def _sha256_file(path: Path) -> str:
    """Hex digest of a file; ``""`` when it cannot be read."""
    try:
        digest = hashlib.sha256()
        with open(path, "rb") as fh:
            for chunk in iter(lambda: fh.read(1 << 20), b""):
                digest.update(chunk)
        return digest.hexdigest()
    except OSError:
        return ""


def _probe_first_line(argv: list[str], timeout: float = 30) -> str:
    """First non-empty output line of a probe; ``""`` on any failure."""
    try:
        proc = _run_compiler(argv, timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    blob = f"{proc.stdout or ''}\n{proc.stderr or ''}"
    for line in blob.splitlines():
        if line.strip():
            return line.strip()
    return ""


def _dir_class_digest(path: Path | None) -> str:
    """Hex digest over every ``.class`` file under a directory.

    Names and contents both feed the digest in sorted order, so any
    added, removed, or rebuilt class changes the value. ``""`` when the
    directory is absent or unreadable (probe degrades, never raises).
    """
    if path is None:
        return ""
    try:
        files = sorted(path.rglob("*.class"))
    except OSError:
        return ""
    if not files:
        return ""
    digest = hashlib.sha256()
    for raw in files:
        try:
            rel = raw.relative_to(path).as_posix()
        except (OSError, ValueError):
            continue
        digest.update(rel.encode("utf-8") + b"\0")
        try:
            with open(raw, "rb") as fh:
                for chunk in iter(lambda: fh.read(1 << 20), b""):
                    digest.update(chunk)
        except OSError:
            return ""
        digest.update(b"\0")
    return digest.hexdigest()


def collect_provenance(frontend: Path | str | object | None = None,
                       build_root: Path | str | object | None = None
                       ) -> dict[str, str]:
    """Probe the live toolchain for the INV-COMP-003 provenance record.

    ``frontend``/``build_root`` are the actual paths used by the run
    (passed from ``main``); anything that is not a usable path falls
    back to default resolution, so provenance is always probed, never
    passed in. Never raises: every probe degrades to ``""`` when its
    input is absent.
    """
    if not isinstance(frontend, Path):
        try:
            frontend = Path(frontend) if frontend is not None else None
        except TypeError:
            frontend = None
    if frontend is None:
        try:
            frontend = resolve_frontend(None)
        except SystemExit:
            frontend = None
    if not isinstance(build_root, Path):
        try:
            build_root = Path(build_root) if build_root is not None else None
        except TypeError:
            build_root = None
    if build_root is None:
        try:
            build_root = resolve_build_root(None)
        except Exception:  # noqa: BLE001 -- probe degrades to ""
            build_root = None
    prov: dict[str, str] = {
        "ghc_source_profile": GHC_SOURCE_PROFILE,
        "jstg_abi": JSTG_ABI,
        "rts_abi": RTS_ABI,
        "jvm_version": "25",
        "machine_model": MACHINE_MODEL,
        "platform_profile": PLATFORM_PROFILE,
    }
    java_cands = [Path(_java_bin())]
    which_java = shutil.which("java")
    if which_java and Path(which_java) not in java_cands:
        java_cands.append(Path(which_java))
    for cand in java_cands:
        try:
            if cand.is_file():
                prov["java_path"] = str(cand)
                prov["java_version"] = _probe_first_line(
                    [str(cand), "-version"])
                break
        except OSError:
            continue
    else:
        prov["java_path"] = ""
        prov["java_version"] = ""
    prov["oracle_ghc"] = str(ORACLE_GHC)
    try:
        if ORACLE_GHC.is_file():
            prov["oracle_ghc_version"] = _probe_first_line(
                [str(ORACLE_GHC), "--version"])
        else:
            prov["oracle_ghc_version"] = ""
    except OSError:
        prov["oracle_ghc_version"] = ""
    prov["frontend_path"] = str(frontend) if frontend is not None else ""
    prov["frontend_sha256"] = (
        _sha256_file(frontend) if frontend is not None else "")
    compiler_jar = (build_root / "jvm/ghc-jvm-compiler.jar"
                    if build_root is not None else None)
    rts_jar = (build_root / "jvm/ghc-jvm-rts.jar"
               if build_root is not None else None)
    prov["compiler_jar"] = (
        str(compiler_jar)
        if compiler_jar is not None and compiler_jar.is_file() else "")
    prov["rts_jar"] = (
        str(rts_jar)
        if rts_jar is not None and rts_jar.is_file() else "")
    prov["compiler_jar_sha256"] = (
        _sha256_file(compiler_jar)
        if compiler_jar is not None and compiler_jar.is_file() else "")
    prov["rts_jar_sha256"] = (
        _sha256_file(rts_jar)
        if rts_jar is not None and rts_jar.is_file() else "")
    # BatchDriver puts build_root/jvm/{compiler,rts,compiler-test}
    # on its classpath (see BatchDriver.start), so the provenance digests
    # hash exactly those class directories.
    compiler_classes = (build_root / "jvm" / "compiler"
                        if build_root is not None else None)
    rts_classes = (build_root / "jvm" / "rts"
                   if build_root is not None else None)
    compiler_test_classes = (build_root / "jvm" / "compiler-test"
                             if build_root is not None else None)
    prov["compiler_classes_sha256"] = _dir_class_digest(compiler_classes)
    prov["rts_classes_sha256"] = _dir_class_digest(rts_classes)
    prov["compiler_test_classes_sha256"] = _dir_class_digest(
        compiler_test_classes)
    return prov


#: Alias kept for the class-directory digest helper name used by callers.
_dir_classes_sha256 = _dir_class_digest


# --------------------------------------------------------------------------
# Unit specifications
# --------------------------------------------------------------------------

def modules_from_cabal(cabal: Path, stanza: str | None = None
                       ) -> tuple[list[str], list[str]]:
    """Parse exposed/other module lists from a pinned ``.cabal`` file.

    With ``stanza="library"``, only the first top-level library stanza
    is considered (multi-stanza packages re-list modules in their
    executables and test suites).
    """
    text = cabal.read_text(encoding="utf-8")
    if stanza is not None:
        lines = text.splitlines(keepends=True)
        head = _stanza_head_re(stanza)
        start = next(i for i, l in enumerate(lines)
                     if head.match(l))
        end = next((i for i in range(start + 1, len(lines))
                    if _STANZA_BOUNDARY_RE.match(lines[i])),
                   len(lines))
        text = "".join(lines[start:end])
    out: dict[str, list[str]] = {"exposed-modules": [], "other-modules": []}
    seen_fields: dict[str, set[str]] = {field: set() for field in out}
    for field in out:
        for m in re.finditer(field + r"\s*:(.*?)(?=\n  \S|\Z)", text, re.S):
            for line in m.group(1).splitlines():
                line = line.strip()
                # Order-preserving dedupe via a per-field set (not a
                # list scan): some snapshots list a module under both
                # exposed- and other-modules.
                if (line and not line.startswith("--")
                        and _MODULE_LINE_RE.match(line)
                        and line not in ("if", "else")
                        and line not in seen_fields[field]):
                    seen_fields[field].add(line)
                    out[field].append(line)
    return out["exposed-modules"], out["other-modules"]


GLOB_CPP_HAZARD_CLOSURE = [
    # -XCPP comment-eating victims: Distribution.Simple.Glob.hs carries a
    # Haddock comment with `@**/*.txt@`; the `/*` opens a C comment that
    # swallows lines up to the next `*/`, so the module cannot be compiled
    # with -XCPP (clang-traditional and GCC CPP alike). The other 15
    # modules are its transitive importers (auto-pulled home otherwise).
    "Distribution.PackageDescription.Check",
    "Distribution.PackageDescription.Check.Common",
    "Distribution.PackageDescription.Check.Conditional",
    "Distribution.PackageDescription.Check.Monad",
    "Distribution.PackageDescription.Check.Paths",
    "Distribution.PackageDescription.Check.Target",
    "Distribution.Simple",
    "Distribution.Simple.Bench",
    "Distribution.Simple.Build",
    "Distribution.Simple.Configure",
    "Distribution.Simple.ConfigureScript",
    "Distribution.Simple.Glob",
    "Distribution.Simple.Haddock",
    "Distribution.Simple.Install",
    "Distribution.Simple.SrcDist",
    "Distribution.Simple.Test",
]

# Closure members that genuinely need CPP directives (so they can join
# neither the -XCPP batch, which eats Glob.hs, nor the no-CPP batch).
GLOB_CPP_BLOCKED = [
    "Distribution.Simple.Build",
    "Distribution.Simple.ConfigureScript",
]


class UnitSpec:
    """One same-unit frontend batch."""

    def __init__(self, unit_id: str, src_dirs: list[Path],
                 flags: list[str], modules: list[str],
                 include_dirs: list[Path] | None = None,
                 opt_include: Path | None = None,
                 extra_flags: list[str] | None = None,
                 exclude: list[str] | None = None,
                 out_name: str | None = None,
                 prune_roots: list[Path] | None = None) -> None:
        self.unit_id = unit_id
        self.src_dirs = src_dirs
        # Package-owned roots eligible for downsweep pruning (shadow,
        # generated, and oracle dirs are never pruned).
        self.prune_roots = prune_roots or []
        self.flags = flags
        # Order-preserving dedupe: some snapshots list a module under
        # both exposed- and other-modules.
        seen: set[str] = set()
        uniq = []
        for m in modules:
            if m not in seen:
                seen.add(m)
                uniq.append(m)
        # Set membership (not a list scan) for the exclude filter.
        self._exclude_set: frozenset[str] = frozenset(exclude or ())
        self.modules = [m for m in uniq
                        if m not in self._exclude_set]
        self.excluded = sorted(exclude or [])
        # Output directory name (defaults to the unit id). Split batches
        # of one unit use distinct dirs so they cannot clobber each other.
        self.out_name = out_name or unit_id
        self.include_dirs = include_dirs or []
        self.opt_include = opt_include
        self.extra_flags = extra_flags or []

    def resolve_targets(self) -> tuple[list[str], list[str]]:
        """Map modules to source files (generated-first); split missing."""
        targets: list[str] = []
        missing: list[str] = []
        for mod in self.modules:
            rel = mod.replace(".", "/") + ".hs"
            hit = next((d / rel for d in self.src_dirs if (d / rel).is_file()),
                       None)
            if hit is None:
                missing.append(mod)
            else:
                targets.append(str(hit))
        return targets, missing


def _cabal_syntax_spec() -> UnitSpec:
    gen = (ORACLE / "stage2/build/host/aarch64-apple-darwin"
           / "Cabal-syntax-3.17.0.0/build")
    macros = gen / "autogen/cabal_macros.h"
    exposed, _ = modules_from_cabal(CABAL_SYNTAX_ROOT / "Cabal-syntax.cabal")
    flags = ["-XHaskell2010", "-XCPP", "-XBangPatterns", "-XDefaultSignatures",
             "-XDeriveDataTypeable", "-XDeriveFoldable", "-XDeriveFunctor",
             "-XDeriveGeneric", "-XDeriveTraversable",
             "-XExistentialQuantification", "-XFlexibleContexts",
             "-XFlexibleInstances", "-XGeneralizedNewtypeDeriving",
             "-XImplicitParams", "-XKindSignatures",
             "-XNondecreasingIndentation", "-XOverloadedStrings",
             "-XPatternSynonyms", "-XRankNTypes", "-XRecordWildCards",
             "-XScopedTypeVariables", "-XStandaloneDeriving",
             "-XTypeOperators", "-XTypeSynonymInstances",
             "-XUndecidableInstances",
             # See module docstring: TypeFamilies unused-but-implying-MLB
             # is omitted; ExtendedDefaultRules resolves the
             # Foldable.elem/OverloadedStrings ambiguity sites.
             "-XExtendedDefaultRules"]
    return UnitSpec(
        unit_id="Cabal-syntax-3.17.0.0",
        src_dirs=[gen, CABAL_SYNTAX_ROOT / "src", gen / "autogen"],
        flags=flags,
        modules=exposed,
        include_dirs=[],
        opt_include=macros if macros.is_file() else None,
        extra_flags=["-fno-ignore-asserts"])


def _cabal_spec() -> UnitSpec:
    gen = (ORACLE / "stage2/build/host/aarch64-apple-darwin"
           / "Cabal-3.17.0.1/build")
    macros = gen / "autogen/cabal_macros.h"
    exposed, other = modules_from_cabal(CABAL_ROOT / "Cabal.cabal")
    syntax_gen = (ORACLE / "stage2/build/host/aarch64-apple-darwin"
                  / "Cabal-syntax-3.17.0.0/build")
    # Paths_Cabal is autogen-only; keep it when the oracle generated it.
    # Interface drift: the task's Cabal sources are a pre-release snapshot
    # (e.g. Distribution.Compiler still has the UHC flavor) while the
    # oracle's installed Cabal-syntax .hi files are the release interface
    # (CompilerFlavor{GHC MHS OtherCompiler}). The task's Cabal-syntax
    # sources are therefore shadowed home (searched last) so Cabal modules
    # typecheck against the interfaces they were written against; shadowed
    # foreign-unit docs are dropped after emission (see compile_unit).
    flags = ["-XHaskell2010", "-XCPP", "-XBangPatterns", "-XDefaultSignatures",
             "-XDeriveDataTypeable", "-XDeriveFoldable", "-XDeriveFunctor",
             "-XDeriveGeneric", "-XDeriveTraversable",
             "-XExistentialQuantification", "-XFlexibleContexts",
             "-XFlexibleInstances", "-XGeneralizedNewtypeDeriving",
             "-XImplicitParams", "-XKindSignatures", "-XLambdaCase",
             "-XNondecreasingIndentation", "-XOverloadedStrings",
             "-XPatternSynonyms", "-XRankNTypes", "-XRecordWildCards",
             "-XScopedTypeVariables", "-XStandaloneDeriving",
             "-XTypeOperators", "-XTypeSynonymInstances",
             "-XUndecidableInstances", "-XExtendedDefaultRules"]
    spec = UnitSpec(
        unit_id="Cabal-3.17.0.1",
        src_dirs=[gen, CABAL_ROOT / "src", gen / "autogen",
                  syntax_gen, CABAL_SYNTAX_ROOT / "src",
                  syntax_gen / "autogen"],
        flags=flags,
        modules=exposed + other,
        include_dirs=[],
        opt_include=macros if macros.is_file() else None,
        extra_flags=["-fno-ignore-asserts"])
    syntax_exposed, _ = modules_from_cabal(
        CABAL_SYNTAX_ROOT / "Cabal-syntax.cabal")
    spec.shadow_drop = syntax_exposed  # type: ignore[attr-defined]
    spec = _apply_cabal_exclude(spec)
    return spec


def _apply_cabal_exclude(spec: UnitSpec) -> UnitSpec:
    """Attach the Glob-hazard exclusion to a Cabal-batch spec."""
    spec.modules = [m for m in spec.modules
                    if m not in GLOB_CPP_HAZARD_CLOSURE]
    spec.excluded = sorted(set(spec.excluded) | set(GLOB_CPP_HAZARD_CLOSURE))
    return spec


def _cabal_nocpp_spec() -> UnitSpec:
    """No-CPP batch for the Glob-hazard closure (minus CPP-needing pair).

    These 14 modules carry no CPP directives, so omitting -XCPP is
    semantics-preserving and dodges the comment-eating. The two members
    that need real preprocessing (Build, ConfigureScript) stay blocked.
    """
    gen = (ORACLE / "stage2/build/host/aarch64-apple-darwin"
           / "Cabal-3.17.0.1/build")
    macros = gen / "autogen/cabal_macros.h"
    syntax_gen = (ORACLE / "stage2/build/host/aarch64-apple-darwin"
                  / "Cabal-syntax-3.17.0.0/build")
    exposed, other = modules_from_cabal(CABAL_ROOT / "Cabal.cabal")
    wanted = [m for m in exposed + other
              if m in GLOB_CPP_HAZARD_CLOSURE
              and m not in GLOB_CPP_BLOCKED]
    flags = ["-XHaskell2010", "-XBangPatterns", "-XDefaultSignatures",
             "-XDeriveDataTypeable", "-XDeriveFoldable", "-XDeriveFunctor",
             "-XDeriveGeneric", "-XDeriveTraversable",
             "-XExistentialQuantification", "-XFlexibleContexts",
             "-XFlexibleInstances", "-XGeneralizedNewtypeDeriving",
             "-XImplicitParams", "-XKindSignatures", "-XLambdaCase",
             "-XNondecreasingIndentation", "-XOverloadedStrings",
             "-XPatternSynonyms", "-XRankNTypes", "-XRecordWildCards",
             "-XScopedTypeVariables", "-XStandaloneDeriving",
             "-XTypeOperators", "-XTypeSynonymInstances",
             "-XUndecidableInstances", "-XExtendedDefaultRules"]
    spec = UnitSpec(
        unit_id="Cabal-3.17.0.1",
        out_name="Cabal-3.17.0.1-nocpp",
        src_dirs=[gen, CABAL_ROOT / "src", gen / "autogen",
                  syntax_gen, CABAL_SYNTAX_ROOT / "src",
                  syntax_gen / "autogen"],
        flags=flags,
        modules=wanted,
        include_dirs=[],
        opt_include=None,
        extra_flags=["-fno-ignore-asserts"])
    syntax_exposed, _ = modules_from_cabal(
        CABAL_SYNTAX_ROOT / "Cabal-syntax.cabal")
    spec.shadow_drop = syntax_exposed  # type: ignore[attr-defined]
    return spec


def _syntax_shadow_dirs() -> list[Path]:
    """Snapshot Cabal-syntax sources, searched home (before the package db).

    The task snapshot is newer than the oracle's installed Cabal-syntax
    (e.g. three-parameter ``CondTree v c a`` vs two-parameter); solver
    and install sources were written against the snapshot interface,
    so it shadows home exactly like in the Cabal batch.
    """
    gen = (ORACLE / "stage2/build/host/aarch64-apple-darwin"
           / "Cabal-syntax-3.17.0.0/build")
    return [gen, CABAL_SYNTAX_ROOT / "src", gen / "autogen"]


#: Snapshot syntax modules that must NOT shadow home in the solver and
#: install batches. Snapshot task sources still import
#: ``Distribution.Compat.Prelude.Internal`` (removed in the snapshot's
#: rename to ``Distribution.Compat.Prelude``), which resolves only to
#: the oracle .hi and re-exports the oracle's
#: ``Distribution.Utils.Structured`` entity; a home-shadowing snapshot
#: ``Structured`` in the same scope is a name-identity clash
#: (GHC-87543), not a semantic difference, so the oracle twin wins.
SYNTAX_SHADOW_HIDE = [
    "Distribution/Utils/Structured.hs",
]

#: Snapshot Cabal modules that must NOT shadow home in the solver and
#: install batches. These die under the batch's single global -XCPP
#: (the Haddock ``@**/`` comment in ``Distribution.Simple.Glob`` opens
#: a C comment that eats two lines), exactly like in the split Cabal
#: batches; hiding them forces the same blame-the-importer path as a
#: missing module instead of killing the whole downsweep.
CABAL_SHADOW_HIDE = [
    *(f"Distribution/Simple/{m}.hs" for m in [
        "Build", "ConfigureScript", "Glob"]),
    *(f"Distribution/Simple/{m}.hs" for m in [
        "Bench", "Configure", "Haddock", "Install", "SrcDist", "Test"]),
    "Distribution/Simple.hs",
    *(f"Distribution/PackageDescription/Check/{m}.hs" for m in [
        "Common", "Conditional", "Monad", "Paths", "Target"]),
    "Distribution/PackageDescription/Check.hs",
]


def _pruned_shadow_copy(workdir: Path, name: str, src_root: Path,
                        hide: list[str]) -> Path:
    """Copy a shadow source tree aside minus hide-listed files.

    Returns the copy dir. Never synthesized: hidden modules resolve
    to the oracle twins (or to a precise missing-module blame).
    Deterministic: pinned sources, recorded hide list.
    """
    base = workdir / "shadow-pruned"
    base.mkdir(parents=True, exist_ok=True)
    dest = base / name
    marker = dest / ".eco-shadow"
    want = "\n".join(sorted(hide)) + "\n"
    if not marker.is_file() or marker.read_text(encoding="utf-8") != want:
        if dest.is_dir():
            def _onerror(func: object, path: str, _exc: object) -> None:
                try:
                    os.chmod(path, 0o755)
                    if callable(func):
                        func(path)
                except OSError:
                    pass
            shutil.rmtree(dest, onerror=_onerror)  # type: ignore[arg-type]
        shutil.copytree(src_root, dest)
        for p in [dest, *dest.rglob("*")]:
            try:
                p.chmod(0o755 if p.is_dir() else 0o644)
            except OSError:
                pass
        for rel in hide:
            victim = dest / rel
            if victim.is_file():
                victim.unlink()
        marker.write_text(want, encoding="utf-8")
    return dest


def ensure_syntax_shadow(workdir: Path, spec: UnitSpec) -> None:
    """Swap the snapshot syntax shadow for a selectively pruned copy."""
    dest = _pruned_shadow_copy(workdir, "Cabal-syntax-src",
                               CABAL_SYNTAX_ROOT / "src",
                               SYNTAX_SHADOW_HIDE)
    spec.src_dirs = [dest if d == CABAL_SYNTAX_ROOT / "src" else d
                     for d in spec.src_dirs]


def _cabal_shadow_dirs() -> list[Path]:
    """Snapshot Cabal sources, searched home (before the package db).

    Solver and install sources exchange Cabal values with snapshot
    Cabal-syntax types (e.g. three-parameter ``CondTree`` flowing into
    ``Distribution.Simple.PackageIndex``), so oracle-Cabal interfaces
    mismatch by name identity; the snapshot Cabal shadows home.
    """
    gen = (ORACLE / "stage2/build/host/aarch64-apple-darwin"
           / "Cabal-3.17.0.1/build")
    return [gen, CABAL_ROOT / "src", gen / "autogen"]


def ensure_cabal_shadow(workdir: Path, spec: UnitSpec) -> None:
    """Swap the snapshot Cabal shadow for a selectively pruned copy."""
    dest = _pruned_shadow_copy(workdir, "Cabal-src",
                               CABAL_ROOT / "src", CABAL_SHADOW_HIDE)
    spec.src_dirs = [dest if d == CABAL_ROOT / "src" else d
                     for d in spec.src_dirs]


def shadow_copy_of(workdir: Path, path: Path) -> Path | None:
    """Return the shadow-copy root containing path, if any."""
    try:
        rel = path.relative_to(workdir / "shadow-pruned")
    except ValueError:
        return None
    parts = rel.parts
    return workdir / "shadow-pruned" / parts[0] if parts else None


def _solver_spec() -> UnitSpec:
    exposed, other = modules_from_cabal(
        SOLVER_ROOT / "cabal-install-solver.cabal")
    # NOTE: no -XGeneralizedNewtypeDeriving here on purpose. The solver
    # .cabal declares no global extensions (modules carry per-file
    # pragmas), and GND globally taints Safe-Haskell inference, which
    # breaks the shadowed edit-distance sources (whose top module is
    # {-# LANGUAGE Safe #-}).
    flags = ["-XHaskell2010", "-XCPP", "-XBangPatterns", "-XDeriveDataTypeable",
             "-XDeriveFoldable", "-XDeriveFunctor", "-XDeriveGeneric",
             "-XDeriveTraversable", "-XFlexibleContexts", "-XFlexibleInstances",
             "-XMultiParamTypeClasses",
             "-XOverloadedStrings", "-XRankNTypes", "-XRecordWildCards",
             "-XScopedTypeVariables", "-XStandaloneDeriving",
             "-XTypeOperators", "-XTypeSynonymInstances",
             "-XExtendedDefaultRules"]
    spec = UnitSpec(
        unit_id="cabal-install-solver-3.17.0.0",
        src_dirs=[SOLVER_ROOT / "src", SOLVER_ROOT / "src-assertion",
                  *_syntax_shadow_dirs(), *_cabal_shadow_dirs()],
        flags=flags,
        modules=exposed + other,
        exclude=SOLVER_EXCLUDE,
        prune_roots=[SOLVER_ROOT / "src", SOLVER_ROOT / "src-assertion"])
    # Third-party packages missing from the oracle are shadowed home
    # from pinned sdists (edit-distance, network-uri, open-browser,
    # safe-exceptions); snapshot Cabal(-syntax) shadows home so the
    # batch typechecks one snapshot-consistent world. Shadowed Cabal
    # docs carry this batch's unit tag; the canonical docs live in the
    # Cabal batch dirs. The sound module set is derived at build time
    # via the oracle downsweep plus a native typecheck
    # (see derive_sound_targets).
    def _prepare(workdir: Path, spec: UnitSpec) -> None:
        ensure_dep_sources(workdir, spec)
        ensure_syntax_shadow(workdir, spec)
        ensure_cabal_shadow(workdir, spec)
    spec.prepare = _prepare  # type: ignore[attr-defined]
    syntax_exposed, _ = modules_from_cabal(
        CABAL_SYNTAX_ROOT / "Cabal-syntax.cabal")
    cabal_exposed, cabal_other = modules_from_cabal(
        CABAL_ROOT / "Cabal.cabal")
    spec.shadow_drop = (syntax_exposed  # type: ignore[attr-defined]
                        + cabal_exposed + cabal_other)
    return spec


def _install_lib_spec() -> tuple[UnitSpec, list[str]]:
    """Best-effort spec over the module sources present in the pinned root.

    The library stanza lists 145 unique modules (repeated under both
    exposed- and other-modules). MIN_VERSION_* macros come from GHC's
    own generated header (same mechanism as every batch: no -optP
    header is passed because GHC redefines stock macros and aborts
    under -traditional). Paths_cabal_install is generated as fixed
    Cabal-autogen content. The sound module set is derived at build
    time via the oracle downsweep (see derive_sound_targets).
    """
    exposed, other = modules_from_cabal(
        INSTALL_LIB_ROOT / "cabal-install.cabal", stanza="library")
    # NOTE: no -XGeneralizedNewtypeDeriving (see the solver note: it
    # taints Safe-Haskell inference; per-file pragmas cover real needs).
    flags = ["-XHaskell2010", "-XCPP", "-XTypeOperators", "-XBangPatterns",
             "-XDeriveDataTypeable", "-XDeriveGeneric", "-XFlexibleContexts",
             "-XFlexibleInstances", "-XMultiParamTypeClasses",
             "-XOverloadedStrings", "-XRankNTypes", "-XRecordWildCards",
             "-XScopedTypeVariables", "-XStandaloneDeriving",
             "-XExtendedDefaultRules"]
    spec = UnitSpec(
        unit_id="cabal-install-3.17.0.0",
        src_dirs=[INSTALL_LIB_ROOT / "src", *_syntax_shadow_dirs(),
                  *_cabal_shadow_dirs()],
        flags=flags,
        modules=exposed + other,
        exclude=INSTALL_SEED_EXCLUDE,
        prune_roots=[INSTALL_LIB_ROOT / "src"])
    spec.prepare = ensure_install_extras  # type: ignore[attr-defined]
    syntax_exposed, _ = modules_from_cabal(
        CABAL_SYNTAX_ROOT / "Cabal-syntax.cabal")
    cabal_exposed, cabal_other = modules_from_cabal(
        CABAL_ROOT / "Cabal.cabal")
    # Snapshot docs shadowed home carry this batch's unit tag; the
    # canonical docs live in the Cabal batch dirs.
    spec.shadow_drop = (syntax_exposed  # type: ignore[attr-defined]
                        + cabal_exposed + cabal_other)
    return spec, exposed + other


def layer1_specs() -> list[UnitSpec]:
    """Layer-1 boot-library specs (all sources in the pinned GHC tree)."""
    lib = PINNED_SOURCE
    return [
        UnitSpec(
            unit_id="pretty-1.1.3.6",
            src_dirs=[lib / "pretty/src"],
            flags=["-XHaskell2010", "-XCPP", "-XBangPatterns",
                   "-XDeriveGeneric"],
            modules=["Text.PrettyPrint", "Text.PrettyPrint.HughesPJ",
                     "Text.PrettyPrint.HughesPJClass",
                     "Text.PrettyPrint.Annotated",
                     "Text.PrettyPrint.Annotated.HughesPJ",
                     "Text.PrettyPrint.Annotated.HughesPJClass"]),
        UnitSpec(
            unit_id="stm-2.5.3.1",
            src_dirs=[lib / "stm"],
            # No Safe-dialect flag: sources carry per-module
            # {-# LANGUAGE Safe #-} pragmas; a global -XTrustworthy
            # collides with them (GHC "Incompatible Safe Haskell flags").
            flags=["-XHaskell2010", "-XCPP", "-XDeriveDataTypeable",
                   "-XFlexibleInstances", "-XMagicHash",
                   "-XMultiParamTypeClasses", "-XUnboxedTuples"],
            modules=["Control.Concurrent.STM",
                     "Control.Concurrent.STM.TArray",
                     "Control.Concurrent.STM.TVar",
                     "Control.Concurrent.STM.TChan",
                     "Control.Concurrent.STM.TMVar",
                     "Control.Concurrent.STM.TQueue",
                     "Control.Concurrent.STM.TBQueue",
                     "Control.Concurrent.STM.TSem",
                     "Control.Monad.STM",
                     "Control.Sequential.STM"]),
        UnitSpec(
            unit_id="exceptions-0.10.11",
            src_dirs=[lib / "exceptions/src"],
            flags=["-XHaskell2010"],
            modules=["Control.Monad.Catch", "Control.Monad.Catch.Pure"]),
        UnitSpec(
            unit_id="filepath-1.5.4.0",
            src_dirs=[lib / "filepath"],
            flags=["-XHaskell2010", "-XCPP", "-XPatternGuards"],
            modules=["System.FilePath", "System.FilePath.Posix",
                     "System.FilePath.Windows", "System.OsPath",
                     "System.OsPath.Encoding", "System.OsPath.Internal",
                     "System.OsPath.Posix", "System.OsPath.Posix.Internal",
                     "System.OsPath.Types", "System.OsPath.Windows",
                     "System.OsPath.Windows.Internal"]),
        UnitSpec(
            unit_id="os-string-2.0.8",
            src_dirs=[lib / "os-string"],
            flags=["-XHaskell2010", "-XCPP", "-XPatternGuards"],
            modules=["System.OsString.Data.ByteString.Short",
                     "System.OsString.Data.ByteString.Short.Internal",
                     "System.OsString.Data.ByteString.Short.Word16",
                     "System.OsString.Encoding",
                     "System.OsString.Encoding.Internal",
                     "System.OsString",
                     "System.OsString.Internal",
                     "System.OsString.Internal.Exception",
                     "System.OsString.Internal.Types",
                     "System.OsString.Posix",
                     "System.OsString.Windows"]),
        UnitSpec(
            unit_id="parsec-3.1.18.0",
            src_dirs=[lib / "parsec/src"],
            flags=["-XHaskell2010", "-XCPP", "-XDeriveDataTypeable",
                   "-XExistentialQuantification", "-XFlexibleContexts",
                   "-XFlexibleInstances", "-XFunctionalDependencies",
                   "-XMultiParamTypeClasses", "-XPolymorphicComponents",
                   "-XStandaloneDeriving"],
            modules=["Text.Parsec", "Text.Parsec.ByteString",
                     "Text.Parsec.ByteString.Lazy", "Text.Parsec.Char",
                     "Text.Parsec.Combinator", "Text.Parsec.Error",
                     "Text.Parsec.Expr", "Text.Parsec.Language",
                     "Text.Parsec.Perm", "Text.Parsec.Pos", "Text.Parsec.Prim",
                     "Text.Parsec.String", "Text.Parsec.Text",
                     "Text.Parsec.Text.Lazy", "Text.Parsec.Token",
                     "Text.ParserCombinators.Parsec",
                     "Text.ParserCombinators.Parsec.Char",
                     "Text.ParserCombinators.Parsec.Combinator",
                     "Text.ParserCombinators.Parsec.Error",
                     "Text.ParserCombinators.Parsec.Expr",
                     "Text.ParserCombinators.Parsec.Language",
                     "Text.ParserCombinators.Parsec.Perm",
                     "Text.ParserCombinators.Parsec.Pos",
                     "Text.ParserCombinators.Parsec.Prim",
                     "Text.ParserCombinators.Parsec.Token"]),
    ]


def layer2_specs() -> list[UnitSpec]:
    """Layer-2 Cabal-package specs."""
    specs = [_cabal_syntax_spec(), _cabal_spec(), _cabal_nocpp_spec(),
             _solver_spec()]
    install_spec, _ = _install_lib_spec()
    specs.append(install_spec)
    return specs


def all_specs() -> list[UnitSpec]:
    """All specs in dependency order (Layer 1 before Layer 2)."""
    return layer1_specs() + layer2_specs()


# --------------------------------------------------------------------------
# Unit compilation
# --------------------------------------------------------------------------

def _doc_module_name(doc: object) -> str | None:
    mod = doc.get("module") if isinstance(doc, dict) else None
    if isinstance(mod, dict):
        name = mod.get("name")
        return name if isinstance(name, str) else None
    return mod if isinstance(mod, str) else None


def _existing_jstg_valid(path: Path, expected_module: str,
                         expected_unit_id: str | None = None) -> bool:
    """Strict validity of one emitted ``.jstg.json`` document.

    Accepts both the versioned ``schema_version``/``binds`` shape and the
    real frontend shape (``format: jstg`` + ``module: {name, unit}`` +
    ``bindings`` list). Rejects wrong-schema documents, module-name
    mismatches, non-list bind tables, and — when ``expected_unit_id`` is
    given — documents from the wrong unit.
    """
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return False
    if not isinstance(data, dict):
        return False
    schema = data.get("schema_version")
    if "schema_version" in data:
        if not isinstance(schema, str) or not (
                schema == "1.0.0" or schema.startswith("1.")):
            return False
    else:
        fmt, ver = data.get("format"), data.get("version")
        if fmt is not None or ver is not None:
            if fmt != "jstg" or not isinstance(ver, str) or not ver:
                return False
    mod = data.get("module")
    if isinstance(mod, dict):
        name, unit = mod.get("name"), mod.get("unit")
    elif isinstance(mod, str):
        name = mod
        unit = data.get("unit_id", data.get("unit"))
    else:
        return False
    if name != expected_module:
        return False
    if expected_unit_id is not None and unit != expected_unit_id:
        return False
    binds = data.get("binds", data.get("bindings"))
    return isinstance(binds, list)


def validate_docs(out_dir: Path, spec: UnitSpec) -> dict[str, object]:
    """Classify emitted documents: ok / corrupt / missing per module."""
    ok: list[str] = []
    corrupt: dict[str, str] = {}
    for mod in spec.modules:
        path = out_dir / f"{mod}.jstg.json"
        if not path.is_file():
            continue
        if not _existing_jstg_valid(path, mod, spec.unit_id):
            try:
                doc = json.loads(path.read_text(encoding="utf-8"))
            except (OSError, ValueError) as exc:
                corrupt[mod] = f"unparseable: {exc}"
                continue
            if _doc_module_name(doc) != mod:
                corrupt[mod] = "module name mismatch"
            else:
                corrupt[mod] = "schema/unit/binds mismatch"
            continue
        ok.append(mod)
    missing = [m for m in spec.modules
               if m not in ok and m not in corrupt]
    return {"ok": ok, "corrupt": corrupt, "missing": missing}


def extra_valid_docs(out_dir: Path, spec: UnitSpec) -> list[str]:
    """On-disk docs outside spec.modules (shadowed dep docs, kept).

    Only counts documents that parse and name their own module (same
    validity bar as validate_docs).
    """
    wanted = set(spec.modules)
    found: list[str] = []
    if not out_dir.is_dir():
        return found
    for path in sorted(out_dir.glob("*.jstg.json")):
        mod = doc_module(path)
        if mod in wanted:
            continue
        if _existing_jstg_valid(path, mod):
            found.append(mod)
    return found


def up_to_date(out_dir: Path, spec: UnitSpec) -> bool:
    """Skip recompilation when every expected document is present+valid."""
    rec = validate_docs(out_dir, spec)
    return (not rec["missing"] and not rec["corrupt"]
            and len(rec["ok"]) == len(spec.modules))


def _unit_provenance_matches(out_dir: Path | str,
                             current_provenance: object) -> bool:
    """Whether a unit ``out_dir`` may be reused under ``current_provenance``.

    Reads the stamped ``.provenance.json`` sidecar and compares every core
    key (``PROVENANCE_REUSE_FIELDS``: the INV-COMP-003 tuple plus all
    content digests). A missing or unreadable sidecar, a sidecar that is
    not a ``dict``, a non-``dict`` current provenance, or any key
    disagreement vetoes reuse (returns ``False``) so the unit recompiles.
    """
    if not isinstance(current_provenance, dict):
        return False
    try:
        sidecar = Path(out_dir) / ".provenance.json"
    except TypeError:
        return False
    if not sidecar.is_file():
        return False
    try:
        prev = json.loads(sidecar.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return False
    if not isinstance(prev, dict):
        return False
    return all(prev.get(f) == current_provenance.get(f)
               for f in PROVENANCE_REUSE_FIELDS)


def static_home_imports(src_dirs: list[Path]) -> dict[str, set[str]]:
    """Map home module -> statically imported module names.

    Pure regex over `^import` lines; CPP guards are NOT evaluated, so
    every edge derived from this table must be re-validated with the
    real preprocessor (see derive_sound_targets).
    """
    table: dict[str, set[str]] = {}
    for root in src_dirs:
        if not root.is_dir():
            continue
        for path in sorted(root.rglob("*.hs")):
            try:
                rel = path.relative_to(root)
            except ValueError:
                continue
            mod = ".".join(rel.parts)[:-3]
            try:
                text = path.read_text(encoding="utf-8")
            except OSError:
                continue
            table[mod] = set(_HOME_IMPORT_RE.findall(text))
    return table


def _batch_cpp_argv(spec: UnitSpec, extra_idirs: list[Path]) -> list[str]:
    """Native-ghc argv mirroring the batch's preprocessor environment."""
    argv = [str(ORACLE_GHC), *spec.flags, *spec.extra_flags]
    for src in [*spec.src_dirs, *extra_idirs]:
        argv.append(f"-i{src}")
        inc = src / "include"
        if inc.is_dir():
            argv.append(f"-I{inc}")
    for inc in spec.include_dirs:
        argv.append(f"-I{inc}")
    if spec.opt_include is not None:
        argv += ["-optP-include", f"-optP{spec.opt_include}"]
    return argv


def _ghc_preprocess(argv_base: list[str], path: Path,
                    timeout: int = 120) -> tuple[bool, str]:
    """Run `ghc -E` on one file; return (ok, preprocessed source).

    Pinned GHC's ``-E`` writes a ``.hspp`` file next to the input
    (which fails for read-only store inputs) unless ``-o`` names the
    output, so always request an explicit temp output and read it back.
    """
    with tempfile.TemporaryDirectory() as td:
        out_hspp = Path(td) / "out.hspp"
        try:
            proc = _run_compiler(
                [*argv_base, "-E", "-o", str(out_hspp), str(path)],
                cwd=Path(td), timeout=timeout)
        except subprocess.TimeoutExpired:
            return False, ""
        if proc.returncode == 0 and out_hspp.is_file():
            return True, out_hspp.read_text(encoding="utf-8",
                                            errors="replace")
        return proc.returncode == 0, proc.stdout


def _ghc_downsweep(argv_base: list[str], targets: list[str],
                   timeout: int = 300) -> tuple[bool, str]:
    """Run `ghc -M` over explicit target files; return (ok, stderr).

    The dependency makefile itself is discarded (``-dep-makefile
    /dev/null``): callers only need stderr. Never let GHC pick its
    default ``./Makefile`` output — it would clobber the repo file
    when the driver runs from the worktree root.
    """
    try:
        proc = _run_compiler(
            [*argv_base, "-M", "-dep-makefile", "/dev/null", *targets],
            timeout=timeout)
    except subprocess.TimeoutExpired:
        return False, "downsweep timeout"
    return proc.returncode == 0, proc.stderr


def _ghc_typecheck(argv_base: list[str], targets: list[str],
                   objdir: Path, timeout: int = 900) -> tuple[bool, str]:
    """Run `ghc -fno-code` over explicit targets; return (ok, stderr).

    Native typecheck pass: catches every SourceError the frontend
    batch would die whole on (parse/CPP/import/type errors), while
    frontend-specific lowering refusals stay per-module (rc=3) and out
    of scope here.
    """
    try:
        proc = _run_compiler(
            [*argv_base, "-fno-code", "-outputdir", str(objdir),
             *targets],
            timeout=timeout)
    except subprocess.TimeoutExpired:
        return False, "typecheck timeout"
    return proc.returncode == 0, proc.stderr


_MISSING_MOD_RE = re.compile(r"Could not find module .?([A-Za-z0-9_.']+)")
_FILE_ERROR_RE = re.compile(r"^(\S+\.hs):\d+:\d+:\s*error", re.M)

# Module-level precompiled patterns (previously recompiled inline on
# hot paths: the .cabal module-line test, stanza scans, GHC-87543
# block splitting, and guard-edge import probes).
_MODULE_LINE_RE = re.compile(r"^[A-Za-z0-9_.']+$")
_STANZA_BOUNDARY_RE = re.compile(
    r"^(library|executable|test-suite|benchmark|common|flag)\b"
)
_GHC87543_SPLIT_RE = re.compile(
    r"(?=^\S+\.hs:\d+:\d+: error: \[GHC-87543\])", re.M
)
_ORIGIN_DEFINED_RE = re.compile(r"originally defined (?:in|at) ([^\s)]+)")
_TOOL_VERSION_RE = re.compile(r"[0-9]+(\.[0-9]+)+")
_INSTALL_VERSION_RE = re.compile(r"[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+")
_HOME_IMPORT_RE = re.compile(
    r"^import\s+(?:qualified\s+)?([A-Za-z0-9_.']+)", re.M
)

_STANZA_RES: dict[str, re.Pattern[str]] = {}


def _stanza_head_re(stanza: str) -> re.Pattern[str]:
    """Compiled ``^<stanza>\\b`` probe, cached per stanza name."""
    hit = _STANZA_RES.get(stanza)
    if hit is None:
        hit = re.compile(rf"^{stanza}\b")
        _STANZA_RES[stanza] = hit
    return hit


# Per-process memo of shadow-hide marker contents, keyed by marker
# path. Every writer goes through hide_shadow_file below, so the memo
# stays coherent within a process; it turns one marker re-read plus one
# list scan per hidden file into a single dict hit.
_SHADOW_HIDE_CACHE: dict[str, set[str]] = {}


_IMPORT_EDGE_RES: dict[str, re.Pattern[str]] = {}


def _import_edge_re(mod: str) -> re.Pattern[str]:
    """Compiled guard-edge ``^import ... <mod>`` probe, cached per module.

    Replaces per-seed/per-miss ``re.search`` recompiles in the prune
    loop; the pattern bytes are identical to the historical inline
    ``re.search`` call.
    """
    hit = _IMPORT_EDGE_RES.get(mod)
    if hit is None:
        hit = re.compile(
            rf"^import\s+(?:qualified\s+)?{re.escape(mod)}\b", re.M
        )
        _IMPORT_EDGE_RES[mod] = hit
    return hit


def _oracle_modules(workdir: Path) -> set[str]:
    """Module names provided by the oracle's installed packages.

    Scanned once from the installed `.hi` files and cached in the
    workdir (the store is immutable, so the cache never goes stale).
    """
    cache = workdir / "oracle_modules.json"
    if cache.is_file():
        try:
            return set(json.loads(cache.read_text(encoding="utf-8")))
        except (OSError, ValueError):
            pass
    lib = (ORACLE / "stage2/store/host/aarch64-apple-darwin/lib")
    mods: set[str] = set()
    if lib.is_dir():
        for hi in lib.rglob("*.hi"):
            parts = hi.relative_to(lib).parts[1:]
            mods.add(".".join(parts)[:-3])
    workdir.mkdir(parents=True, exist_ok=True)
    cache.write_text(json.dumps(sorted(mods)), encoding="utf-8")
    return mods


def derive_sound_targets(spec: UnitSpec, workdir: Path) -> dict[str, object]:
    """Prune modules that cannot survive the batch downsweep.

    A frontend batch dies whole (rc=1, zero docs) when any home module
    in its transitive closure fails parsing, CPP, or import
    resolution, so the batch must only SEE sound modules. This loop
    copies the package-owned roots aside, then repeatedly runs the
    native oracle downsweep (`ghc -M`, same flags and -i path) and
    drops exactly the modules the real preprocessor blames:

    - a file-level error names its module directly;
    - a missing module is blamed on its importers only after `ghc -E`
      proves the importing edge is guard-active.

    Returns {extra_excluded, rounds, notes}; mutates spec (modules,
    excluded, src_dirs) on success.
    """
    notes: list[str] = []
    oracle_mods = _oracle_modules(workdir)
    present = static_home_imports(spec.src_dirs)
    owned = {m for m in present
             if any((r / (m.replace(".", "/") + ".hs")).is_file()
                    for r in spec.prune_roots)}
    # Candidates in cabal order: live modules plus owned seeds (seeds
    # left over from static analysis re-enter only if validated).
    # Set membership (not a per-seed list scan of spec.modules).
    module_set = set(spec.modules)
    candidates = ([*spec.modules]
                  + [s for s in spec.excluded if s in owned
                     and s not in module_set])
    missing_home = [m for m in candidates
                    if not any((r / (m.replace(".", "/") + ".hs")).is_file()
                               for r in spec.src_dirs)]
    if missing_home:
        notes.append(f"missing sources (never synthesized): "
                     f"{sorted(missing_home)}")
    cache_path = workdir / "pruned" / f"{spec.out_name}.json"
    cache_key = json.dumps({
        "modules": sorted(candidates),
        "flags": spec.flags, "extra_flags": spec.extra_flags,
        "src_dirs": sorted(str(d) for d in spec.src_dirs),
        "deps": sorted(DEP_SDIST.items()),
        "shadow_hide": sorted(SYNTAX_SHADOW_HIDE),
        "install_version": INSTALL_VERSION,
    }, sort_keys=True)
    prune_dir = workdir / "pruned" / spec.out_name
    if cache_path.is_file():
        try:
            cached = json.loads(cache_path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            cached = {}
        markers_ok = True
        for shadow_name, recorded in (
                cached.get("shadow_hide", {}) or {}).items():
            marker = (workdir / "shadow-pruned" / shadow_name
                      / ".eco-shadow")
            try:
                live = sorted(marker.read_text(encoding="utf-8").split())
            except OSError:
                live = []
            if live != sorted(recorded):
                markers_ok = False
                notes.append(f"shadow hides drifted for {shadow_name}; "
                             f"re-deriving")
                break
        if (cached.get("key") == cache_key and markers_ok and
                all((prune_dir / r.name).is_dir() or not cached.get("extra")
                    for r in spec.prune_roots)):
            extra = set(cached.get("extra", []))
            notes.append(f"prune cache hit "
                         f"(rounds={cached.get('rounds', '?')})")
            if extra:
                spec.modules = [m for m in candidates if m not in extra]
                spec.excluded = sorted(set(spec.excluded) | extra)
                spec.src_dirs = [
                    prune_dir / r.name if r in spec.prune_roots else r
                    for r in spec.src_dirs]
            return {"extra_excluded": sorted(extra),
                    "rounds": cached.get("rounds", 0),
                    "notes": notes + cached.get("notes", [])}
    extra: set[str] = set()
    # Seed validation: a seed counts only if the real preprocessor
    # keeps one of its statically-dead imports (guarded seeds drop).
    argv0 = _batch_cpp_argv(spec, [])
    for seed in sorted(set(spec.excluded) & owned):
        path = next((r / (seed.replace(".", "/") + ".hs"))
                    for r in spec.prune_roots
                    if (r / (seed.replace(".", "/") + ".hs")).is_file())
        ok, out = _ghc_preprocess(argv0, path)
        dead_seen = {i for i in present.get(seed, set())
                     if i not in present and i not in oracle_mods}
        if ok and not any(_import_edge_re(i).search(out)
                          for i in dead_seen):
            notes.append(f"seed {seed} imports only guarded-away "
                         f"modules; un-excluded")
        else:
            extra.add(seed)
    # Pruned copy of the owned roots (shadows/gens stay live).
    if prune_dir.is_dir():
        shutil.rmtree(prune_dir)
    prune_dir.mkdir(parents=True, exist_ok=True)
    root_map: dict[Path, Path] = {}
    for root in spec.prune_roots:
        dest = prune_dir / root.name
        shutil.copytree(root, dest)
        # Store sources are read-only; the copy must be deletable.
        for p in [dest, *dest.rglob("*")]:
            try:
                p.chmod(0o755 if p.is_dir() else 0o644)
            except OSError:
                pass
        root_map[root] = dest
    rounds = 0

    # Indexed once: argv filtering and root membership below are O(1)
    # per element instead of O(R) scans over spec.prune_roots.
    prune_flag_set = {f"-i{r}" for r in spec.prune_roots}
    prune_set = frozenset(spec.prune_roots)

    def round_inputs() -> tuple[list[str], list[str]]:
        """Batch argv + pruned-copy targets for the current extra set."""
        live = sorted(m for m in candidates if m not in extra)
        argv = [a for a in _batch_cpp_argv(spec, [])
                if a not in prune_flag_set]
        # Point the owned roots at their pruned copies.
        argv += [f"-i{root_map[r]}" for r in spec.prune_roots
                 if r in root_map]
        for root in spec.prune_roots:
            if root in root_map:
                argv += ([f"-I{root_map[root] / 'include'}"]
                         if (root_map[root] / "include").is_dir() else [])
        seen_targets: set[str] = set()
        targets: list[str] = []
        for m in live:
            for r in spec.prune_roots:
                if r not in root_map:
                    continue
                cand = root_map[r] / (m.replace(".", "/") + ".hs")
                if cand.is_file() and str(cand) not in seen_targets:
                    seen_targets.add(str(cand))
                    targets.append(str(cand))
        return argv, targets

    def owned_module_of(path: Path) -> str | None:
        """Map a pruned-copy file to its owned module, if any."""
        for _root, dest in root_map.items():
            try:
                return ".".join(path.relative_to(dest).parts)[:-3]
            except ValueError:
                continue
        return None

    def blame_missing(miss: str, live: list[str], argv: list[str]) -> bool:
        """Exclude exactly the guard-active importers of miss."""
        # Set membership (not a per-importer scan of the live list).
        live_set = set(live)
        importers = sorted(m for m, im in present.items()
                           if miss in im and m in live_set
                           and m not in extra)
        if not importers:
            notes.append(f"round {rounds}: missing {miss} blamed "
                         f"on nobody (dangling edge)")
            return False
        hit_any = False
        for imp in importers:
            rel = imp.replace(".", "/") + ".hs"
            hits = ([root_map[r] / rel for r in spec.prune_roots
                     if r in root_map]
                    + [r / rel for r in spec.src_dirs
                       if r not in prune_set])
            hit = next((d for d in hits if d.is_file()), None)
            if hit is None:
                notes.append(f"round {rounds}: importer {imp} "
                             f"has no live file")
                continue
            ok_e, out_e = _ghc_preprocess(argv, hit)
            if not ok_e or _import_edge_re(miss).search(out_e):
                if imp in owned and imp not in extra:
                    extra.add(imp)
                    notes.append(f"round {rounds}: {imp} needs "
                                 f"missing {miss}")
                    hit_any = True
        return hit_any

    def hide_shadow_file(def_loc: str) -> bool:
        """Hide one shadow-copy file (it loses to its oracle twin)."""
        p = Path(def_loc)
        copy_root = shadow_copy_of(workdir, p)
        if copy_root is None:
            return False
        try:
            rel = str(p.relative_to(copy_root))
        except ValueError:
            return False
        if not rel.endswith(".hs"):
            return False
        marker = copy_root / ".eco-shadow"
        # Memoized marker contents: one file read per marker per process
        # (plus O(1) set membership) instead of a re-read and list
        # scan per hidden file. Written bytes are unchanged.
        key = str(marker)
        current = _SHADOW_HIDE_CACHE.get(key)
        if current is None:
            try:
                current = set(marker.read_text(encoding="utf-8").split())
            except OSError:
                current = set()
            _SHADOW_HIDE_CACHE[key] = current
        if rel not in current:
            current.add(rel)
            marker.write_text("\n".join(sorted(current)) + "\n",
                              encoding="utf-8")
        if p.is_file():
            p.unlink()
        notes.append(f"round {rounds}: shadow file hidden: {rel} "
                     f"(oracle twin wins)")
        return True

    def fix_ambiguities(err: str) -> bool:
        """Hide shadow sides of GHC-87543 clashes; else exclude user."""
        progressed = False
        blocks = _GHC87543_SPLIT_RE.split(err or "")
        for block in blocks[1:]:
            user_m = _FILE_ERROR_RE.match(block)
            if not user_m:
                continue
            user_file = Path(user_m.group(1))
            defs = _ORIGIN_DEFINED_RE.findall(block)
            shadow_defs = [d.strip("'\"") for d in defs
                           if shadow_copy_of(workdir, Path(d.strip("'\"")))
                           is not None]
            if shadow_defs:
                if hide_shadow_file(shadow_defs[0]):
                    progressed = True
                continue
            user_mod = owned_module_of(user_file)
            if user_mod is not None and user_mod not in extra:
                extra.add(user_mod)
                notes.append(f"round {rounds}: {user_mod} has an "
                             f"unresolvable ambiguity (no shadow side)")
                progressed = True
            else:
                notes.append(f"round {rounds}: ambiguity outside owned "
                             f"modules: {user_file}")
        return progressed

    while True:
        rounds += 1
        if rounds > 60:
            notes.append("round cap reached; keeping current set")
            break
        argv, targets = round_inputs()
        live = sorted(m for m in candidates if m not in extra)
        ok, err = _ghc_downsweep(argv, targets)
        if ok:
            notes.append(f"downsweep sound after {rounds} round(s)")
            break
        missing = set(_MISSING_MOD_RE.findall(err or ""))
        file_errs = set(_FILE_ERROR_RE.findall(err or ""))
        progressed = False
        if fix_ambiguities(err or ""):
            progressed = True
        for f in sorted(file_errs):
            mod = owned_module_of(Path(f))
            if mod is not None and mod not in extra:
                # A module whose own file fails CPP can never compile.
                extra.add(mod)
                notes.append(f"round {rounds}: {mod} fails own CPP")
                progressed = True
            elif mod is None:
                if hide_shadow_file(f):
                    progressed = True
                else:
                    notes.append(f"round {rounds}: shadow/gen file fails "
                                 f"CPP: {f}")
        for miss in sorted(missing):
            if blame_missing(miss, live, argv):
                progressed = True
        for mod in sorted(extra):
            for _root, dest in root_map.items():
                victim = dest / (mod.replace(".", "/") + ".hs")
                if victim.is_file():
                    victim.unlink()
        if not progressed:
            notes.append(f"round {rounds}: no progress; stderr tail: "
                         f"{(err or '')[-500:]}")
            break
    # Phase 2: native typecheck. Anything left that the real batch
    # would die whole on (parse/CPP/import/type errors) is excluded
    # (owned) or hidden (shadow) here; frontend lowering refusals stay
    # per-module and out of scope.
    import tempfile
    while True:
        rounds += 1
        if rounds > 60:
            notes.append("round cap reached; keeping current set")
            break
        argv, targets = round_inputs()
        live = sorted(m for m in candidates if m not in extra)
        with tempfile.TemporaryDirectory(prefix="eco-typecheck-") as tmp:
            ok, err = _ghc_typecheck(argv, targets, Path(tmp))
        if ok:
            notes.append(f"typecheck sound after {rounds} round(s)")
            break
        missing = set(_MISSING_MOD_RE.findall(err or ""))
        file_errs = set(_FILE_ERROR_RE.findall(err or ""))
        progressed = False
        if fix_ambiguities(err or ""):
            progressed = True
        for f in sorted(file_errs):
            mod = owned_module_of(Path(f))
            if mod is not None and mod not in extra:
                extra.add(mod)
                notes.append(f"round {rounds}: {mod} fails typecheck")
                progressed = True
            elif mod is None:
                if hide_shadow_file(f):
                    progressed = True
                else:
                    notes.append(f"round {rounds}: unowned file fails "
                                 f"typecheck: {f}")
        for miss in sorted(missing):
            if blame_missing(miss, live, argv):
                progressed = True
        for mod in sorted(extra):
            for _root, dest in root_map.items():
                victim = dest / (mod.replace(".", "/") + ".hs")
                if victim.is_file():
                    victim.unlink()
        if not progressed:
            notes.append(f"round {rounds}: no progress; stderr tail: "
                         f"{(err or '')[-500:]}")
            break
    # Record the live shadow-hide state (loop-extended hides change
    # shadow content, so the prune cache must track them).
    shadow_hide: dict[str, list[str]] = {}
    for shadow_name in ("Cabal-syntax-src", "Cabal-src"):
        marker = workdir / "shadow-pruned" / shadow_name / ".eco-shadow"
        try:
            shadow_hide[shadow_name] = sorted(
                marker.read_text(encoding="utf-8").split())
        except OSError:
            pass
    if extra:
        spec.modules = [m for m in candidates if m not in extra]
        spec.excluded = sorted(set(spec.excluded) | extra)
        spec.src_dirs = [root_map.get(r, r) for r in spec.src_dirs]
        # Drop stale docs of pruned modules so slices never load them.
        stale_dir = workdir / "jstg" / spec.out_name
        for mod in sorted(extra):
            stale = stale_dir / f"{mod}.jstg.json"
            if stale.is_file():
                stale.unlink()
    else:
        spec.modules = list(candidates)
        # No pruning needed; keep the real tree (no copy drift).
        shutil.rmtree(prune_dir, ignore_errors=True)
    cache_path.parent.mkdir(parents=True, exist_ok=True)
    cache_path.write_text(json.dumps(
        {"key": cache_key, "extra": sorted(extra), "rounds": rounds,
         "shadow_hide": shadow_hide,
         "notes": notes[-10:]}, indent=2), encoding="utf-8")
    return {"extra_excluded": sorted(extra), "rounds": rounds,
            "notes": notes}


def compile_unit(frontend: Path, spec: UnitSpec, workdir: Path,
                 rebuild: bool = False,
                 provenance: dict[str, str] | None = None,
                 build_root: Path | None = None
                 ) -> dict[str, object]:
    """Compile one unit batch; return a JSON-serializable record.

    ``provenance`` is the current INV-COMP-003 record (computed from
    the run's ``frontend`` and ``build_root`` when omitted): it is
    stamped to ``.provenance.json`` whenever compilation finishes, and
    a missing, malformed, or stale sidecar vetoes cache reuse (see
    ``_unit_provenance_matches``) so a retooled toolchain recompiles.
    """
    frontend = Path(frontend).resolve()
    workdir = Path(workdir).resolve()
    if build_root is not None:
        build_root = Path(build_root).resolve()
    started = time.time()
    out_root = workdir / "jstg"
    out_root.mkdir(parents=True, exist_ok=True)
    out_dir = out_root / spec.out_name
    out_dir.mkdir(parents=True, exist_ok=True)
    # Optional per-spec preparation (e.g. extracting a pinned sdist
    # whose sources join the home search path, or generating a macros
    # header). Hooks mutate the spec in place.
    prepare = getattr(spec, "prepare", None)
    if prepare is not None:
        prepare(workdir, spec)
    prune_info: dict[str, object] = {"extra_excluded": [], "rounds": 0,
                                     "notes": []}
    if spec.prune_roots:
        # A frontend batch dies whole when any home module in its
        # transitive closure fails the downsweep, so prune to the
        # oracle-validated sound set before resolving targets.
        prune_info = derive_sound_targets(spec, workdir)
    targets, missing_sources = spec.resolve_targets()
    record: dict[str, object] = {
        "unit": spec.unit_id,
        "out_dir": spec.out_name,
        "listed_modules": len(spec.modules),
        "excluded_modules": spec.excluded,
        "missing_sources": missing_sources,
        "flags": spec.flags + spec.extra_flags,
        "skipped": False,
        "prune_extra_excluded": prune_info["extra_excluded"],
        "prune_rounds": prune_info["rounds"],
        "prune_notes": prune_info["notes"],
        "src_dirs": [str(d) for d in spec.src_dirs],
        "needs_home_sources": bool(spec.prune_roots),
    }
    if provenance is None:
        provenance = collect_provenance(frontend=frontend,
                                        build_root=build_root)
    if (not rebuild and not missing_sources and up_to_date(out_dir, spec)
            and _unit_provenance_matches(out_dir, provenance)):
        rec = validate_docs(out_dir, spec)
        record.update({"skipped": True, "emitted": sorted(rec["ok"]),
                       "failed": {}, "unemitted": sorted(rec["missing"]),
                       "extra_docs": sorted(extra_valid_docs(out_dir, spec)),
                       "rc": 0,
                       "elapsed_s": round(time.time() - started, 1)})
        return record
    if not targets:
        # No sources at all: emit nothing, report precisely.
        record.update({"emitted": [], "failed": {}, "unemitted": [],
                       "rc": None, "note": "no present sources, skipped",
                       "elapsed_s": round(time.time() - started, 1)})
        return record
    # Partial batches compile the present sources; absent modules are
    # reported as missing_sources (never synthesized).
    with tempfile.TemporaryDirectory(prefix="eco-cabal-") as tmp:
        stage = Path(tmp) / "out"
        stage.mkdir()
        obj = Path(tmp) / "obj"
        obj.mkdir()
        argv = [str(frontend), "--jstg-out", str(stage), "-O1", "-no-link",
                "-this-unit-id", spec.unit_id, *spec.flags,
                *spec.extra_flags]
        for src in spec.src_dirs:
            argv.append(f"-i{src}")
            inc = src / "include"
            if inc.is_dir():
                argv.append(f"-I{inc}")
        for inc in spec.include_dirs:
            argv.append(f"-I{inc}")
        if spec.opt_include is not None:
            argv += ["-optP-include", f"-optP{spec.opt_include}"]
        argv += ["-outputdir", str(obj), *targets]
        try:
            proc = _run_compiler(argv, timeout=FRONTEND_TIMEOUT)
            rc: int | None = proc.returncode
            stderr = proc.stderr
        except subprocess.TimeoutExpired as exc:
            rc, stderr = None, f"frontend timeout: {exc}"
        record["rc"] = rc
        record["frontend_stderr_tail"] = (stderr or "")[-2000:]
        # Full stderr for diagnosis (the record keeps only the tail).
        try:
            log_dir = workdir / "logs"
            log_dir.mkdir(parents=True, exist_ok=True)
            (log_dir / f"{spec.out_name}.stderr.txt").write_text(
                stderr or "", encoding="utf-8")
            record["frontend_stderr_log"] = (
                f"logs/{spec.out_name}.stderr.txt")
        except OSError:
            pass
        # Validate what THIS build emitted (the fresh staging dir first):
        # stale out_dir docs from a previous run must never mask a
        # failed rebuild.
        stage_docs = sorted(stage.glob("*.jstg.json"))
        record["stage_emitted"] = sorted(
            doc_module(p) for p in stage_docs
            if _existing_jstg_valid(p, doc_module(p), spec.unit_id))
        # Compilation actually ran, so out_dir must reflect only what
        # THIS run produced: any prior docs move aside for diagnosis
        # before staged docs land, whether or not --rebuild was passed.
        # Otherwise a failed run keeps stale docs that validate_docs
        # would then misreport as emitted.
        retained = workdir / "retained-prev" / spec.out_name
        retained.mkdir(parents=True, exist_ok=True)
        for old in sorted(out_dir.glob("*.jstg.json")):
            dest = retained / old.name
            try:
                if dest.is_file():
                    dest.unlink()
                shutil.move(str(old), str(dest))
            except OSError:
                pass
        if rc == 0 or stage_docs:
            # rc 3 (per-module serialization refusal) still emits the
            # healthy documents; move whatever was produced.
            for path in stage_docs:
                try:
                    shutil.move(str(path), str(out_dir / path.name))
                except OSError:
                    pass
        # Drop shadowed foreign-unit docs (e.g. Cabal-syntax sources
        # compiled home inside the Cabal batch for interface fidelity):
        # they carry this batch's unit tag and must not pollute slices.
        shadowed = sorted(getattr(spec, "shadow_drop", []))
        dropped = []
        for mod in shadowed:
            path = out_dir / f"{mod}.jstg.json"
            if path.is_file():
                path.unlink()
                dropped.append(mod)
        record["shadow_dropped"] = dropped
        rec = validate_docs(out_dir, spec)
        record.update({"emitted": sorted(rec["ok"]),
                       "failed": rec["corrupt"],
                       "unemitted": sorted(rec["missing"]),
                       "extra_docs": sorted(extra_valid_docs(out_dir, spec)),
                       "elapsed_s": round(time.time() - started, 1)})
        try:
            (out_dir / ".provenance.json").write_text(
                json.dumps(provenance, indent=1, sort_keys=True) + "\n",
                encoding="utf-8")
        except OSError:
            pass
    return record


def build_all(frontend: Path, workdir: Path,
              only: list[str] | None = None,
              rebuild: bool = False,
              provenance: dict[str, str] | None = None,
              build_root: Path | None = None
              ) -> list[dict[str, object]]:
    """Compile every (selected) unit batch; returns per-unit records."""
    frontend = Path(frontend).resolve()
    workdir = Path(workdir).resolve()
    if build_root is not None:
        build_root = Path(build_root).resolve()
    records = []
    for spec in all_specs():
        if only and spec.unit_id not in only:
            continue
        print(f"[eco] unit {spec.unit_id} ...", flush=True)
        rec = compile_unit(frontend, spec, workdir, rebuild=rebuild,
                           provenance=provenance, build_root=build_root)
        print(f"[eco]   listed={rec['listed_modules']} "
              f"emitted={len(rec['emitted'])} "  # type: ignore[index]
              f"missing_src={len(rec['missing_sources'])} "  # type: ignore[index]
              f"rc={rec['rc']}", flush=True)
        records.append(rec)
    return records


# --------------------------------------------------------------------------
# Vertical slices
# --------------------------------------------------------------------------

#: Slice name -> (Haskell Main source, units whose docs must be in the
#: program, entry module). All slice Mains are compiled at -O1 with no
#: -this-unit-id (unit ``main``), exactly like the upstream campaign's
#: test Mains; cross-unit imports resolve to the installed oracle ``.hi``
#: files, and agreement is same-unit-only so fresh eco docs admit.
SLICES: dict[str, tuple[str, list[str]]] = {
    "pretty": (r'''module Main (main) where

import Prelude hiding ((<>))
import Text.PrettyPrint.HughesPJ (Doc, render, text, (<>), ($$), nest)

greeting :: Doc
greeting = text "hello" <> text " " <> text "cabal"

main :: IO ()
main = do
  putStrLn (render greeting)
  putStrLn (render (nest 2 (text "pretty" $$ text "1.1.3.6")))
''', ["pretty-1.1.3.6"]),
    "filepath": (r'''module Main (main) where

import System.FilePath ((</>), (<.>), takeDirectory, takeFileName,
                         takeExtension, normalise, splitPath)

main :: IO ()
main = do
  let p = "usr" </> "local" </> "bin" </> "cabal"
  putStrLn (normalise (p </> ".." </> "lib"))
  putStrLn (takeDirectory p)
  putStrLn (takeFileName (p <.> "exe"))
  putStrLn (takeExtension (p <.> "exe"))
  print (splitPath p)
''', ["filepath-1.5.4.0", "os-string-2.0.8"]),
    "parsec": (r'''module Main (main) where

import Text.Parsec (parse, many1, digit, char, sepBy, spaces)
import Text.Parsec.String (Parser)

number :: Parser Integer
number = read <$> many1 digit

expr :: Parser Integer
expr = sum <$> sepBy number (spaces >> char '+' >> spaces)

main :: IO ()
main = do
  print (parse expr "<slice>" "1+2+30")
  print (parse expr "<slice>" "7 + 8")
''', ["parsec-3.1.18.0"]),
    "cabal-version": (r'''module Main (main) where

import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
import Distribution.Types.Version (Version, mkVersion, versionNumbers)

main :: IO ()
main = do
  let v317 = mkVersion [3, 17, 0, 0]
  print (versionNumbers v317)
  putStrLn (prettyShow v317)
  print ((simpleParsec "3.17.0.0" :: Maybe Version) == Just v317)
  print ((simpleParsec "oops" :: Maybe Version) == Nothing)
''', ["Cabal-syntax-3.17.0.0", "pretty-1.1.3.6", "parsec-3.1.18.0",
      "filepath-1.5.4.0", "os-string-2.0.8"]),
    # VersionRange evaluation slice: withinRange, intersectVersionRanges,
    # and simplifyVersionRange all evaluate through
    # Distribution.Types.VersionRange.Internal, whose diverging
    # pattern-synonym fail join point the frontend used to refuse to
    # serialize ("representation not known: binder $j"). The $j binder
    # now exports as a lifted 0-argument closure and the whole unit
    # reaches 139/139 emitted JSTG documents. See the report for the
    # native reference outputs.
    "cabal-versionrange": (r'''module Main (main) where

import Distribution.Pretty (prettyShow)
import Distribution.Types.Version (mkVersion)
import Distribution.Version (VersionRange, intersectVersionRanges,
                             orLaterVersion, simplifyVersionRange,
                             thisVersion, unionVersionRanges, withinRange)

cabalRange :: VersionRange
cabalRange = unionVersionRanges (thisVersion (mkVersion [3, 17]))
                                 (orLaterVersion (mkVersion [3, 18]))

main :: IO ()
main = do
  let v316 = mkVersion [3, 16, 0, 0]
      v317 = mkVersion [3, 17, 0, 0]
      v400 = mkVersion [4, 0, 0]
  print (withinRange v316 cabalRange)
  print (withinRange v317 cabalRange)
  print (withinRange v400 cabalRange)
  putStrLn (prettyShow (intersectVersionRanges cabalRange
                          (thisVersion (mkVersion [3, 17]))))
  putStrLn (prettyShow (simplifyVersionRange cabalRange))
''', ["Cabal-syntax-3.17.0.0", "pretty-1.1.3.6", "parsec-3.1.18.0",
      "filepath-1.5.4.0", "os-string-2.0.8"]),
    # Solver-constraint slice: real cabal-install-solver constraint
    # construction, scope matching, and pretty-printing. Deliberately
    # avoids VersionRange *evaluation* (withinRange and friends now
    # serialize through the fixed Internal module, but this slice
    # exercises constraint construction only); no range values are built.
    "cabal-solver": (r'''module Main (main) where

import Distribution.Pretty (prettyShow)
import Distribution.Solver.Types.PackageConstraint
  (PackageConstraint(..), PackageProperty(..), scopeToplevel,
   scopeToPackageName)
import Distribution.Types.PackageName (mkPackageName)

installedCabal :: PackageConstraint
installedCabal = PackageConstraint
  (scopeToplevel (mkPackageName "cabal-install"))
  PackagePropertyInstalled

sourceFoo :: PackageConstraint
sourceFoo = PackageConstraint
  (scopeToplevel (mkPackageName "foo"))
  PackagePropertySource

main :: IO ()
main = do
  putStrLn (prettyShow installedCabal)
  putStrLn (prettyShow sourceFoo)
  print (scopeToPackageName (scopeToplevel (mkPackageName "bar"))
        == mkPackageName "bar")
''', ["cabal-install-solver-3.17.0.0", "Cabal-syntax-3.17.0.0",
      "pretty-1.1.3.6", "parsec-3.1.18.0", "filepath-1.5.4.0",
      "os-string-2.0.8"]),
    # CLI --version slice: the real install-lib Version module
    # (cabalInstallVersion from the generated Paths_cabal_install plus
    # the empty GIT_REV git hash) pretty-printed like `cabal --version`.
    "cabal-version-cli": (r'''module Main (main) where

import Distribution.Client.Version (cabalInstallGitInfo,
                                    cabalInstallVersion)
import Distribution.Pretty (prettyShow)

main :: IO ()
main = do
  putStrLn ("cabal-install version " ++ prettyShow cabalInstallVersion)
  putStrLn ("git info: " ++ cabalInstallGitInfo)
''', ["cabal-install-3.17.0.0", "Cabal-syntax-3.17.0.0",
      "pretty-1.1.3.6", "parsec-3.1.18.0", "filepath-1.5.4.0",
      "os-string-2.0.8"]),
}


def _oracle_link_lib_dirs() -> list[str]:
    """Nix store lib dirs the pinned oracle ``ghc`` itself links.

    Standalone ``ghc`` links (``-o``) shell out to the platform linker,
    which finds ``-liconv`` only via an explicit ``-L`` dir: this bare
    environment carries no ``NIX_LDFLAGS`` for the Nix cc wrapper to
    apply. Probing the pinned oracle binary with ``otool -L`` (the same
    technique ``jvm_sandbox.native_inputs`` uses for execution) derives
    exactly the store lib dirs the oracle links, deterministically.
    Degrades to ``[]`` when the probe fails (the link then fails loudly
    instead of silently picking another libiconv).
    """
    try:
        proc = subprocess.run(
            ["otool", "-L", str(ORACLE_GHC)],
            capture_output=True, text=True, timeout=60, check=True)
    except (OSError, subprocess.SubprocessError):
        return []
    dirs: set[str] = set()
    for line in proc.stdout.splitlines()[1:]:
        lib = line.strip().split(" ", 1)[0] if line.strip() else ""
        if lib.startswith("/nix/store/") and lib.endswith(".dylib"):
            dirs.add(str(Path(lib).parent))
    return sorted(dirs)


def native_oracle_output(main_src: str, staging: Path,
                         idirs: list[str] | None = None,
                         flags: list[str] | None = None
                         ) -> tuple[bool, bytes, str]:
    """Run a slice Main with the oracle compiler (differential oracle).

    Two steps, mirroring the JVM leg's sandboxing: first compile the
    slice Main to a standalone native binary with the pinned oracle
    ``ghc`` (same compiler, same installed libraries, same semantics;
    units not installed in the oracle — solver, install — compile from
    the recorded home sources, the same -i path the frontend batch
    used), then execute that binary under the deny-default
    ``sandbox-exec`` profile. The compile must not run sandboxed:
    ``ghc`` needs its ``lib/settings``, package databases, linker, and
    object-file outputs, while the standalone binary only needs its
    linked dylibs (allowlisted via ``jvm_sandbox.native_inputs``).
    Returns (ok, stdout, detail).
    """
    staging = Path(staging).resolve()
    resolved_idirs = [str(Path(idir).resolve()) for idir in idirs or []]
    staging.mkdir(parents=True, exist_ok=True)
    main_hs = staging / "Main.hs"
    main_hs.write_text(main_src, encoding="utf-8")
    obj_dir = staging / "oracle-obj"
    oracle_bin = staging / "oracle-bin"
    argv = [str(ORACLE_GHC)]
    for flag in flags or []:
        if flag.startswith("-X") or flag.startswith("-D"):
            argv.append(flag)
    for idir in resolved_idirs:
        argv.append(f"-i{idir}")
    # The standalone link needs the oracle's own Nix store lib dirs
    # (notably libiconv) on the search path; see _oracle_link_lib_dirs.
    for libdir in _oracle_link_lib_dirs():
        argv.append(f"-L{libdir}")
    argv += ["-outputdir", str(obj_dir), "-o", str(oracle_bin),
             str(main_hs)]
    try:
        proc = _run_compiler(argv, cwd=staging, timeout=ORACLE_TIMEOUT)
    except subprocess.TimeoutExpired:
        return False, b"", "native oracle compile timeout"
    if proc.returncode != 0 or not oracle_bin.is_file():
        rc = proc.returncode or 1
        detail = (proc.stderr or "")[-1000:]
        return False, b"", f"native oracle compile rc={rc}: {detail}"
    try:
        bin_proc = run_sandboxed_program(
            [str(oracle_bin)], cwd=staging,
            extra_ro_paths=[str(staging)],
            extra_rw_paths=[str(staging)], timeout=ORACLE_TIMEOUT)
    except subprocess.TimeoutExpired:
        return False, b"", "native oracle timeout"
    if bin_proc.returncode != 0:
        err = bin_proc.stderr
        detail = (err.decode("utf-8", "replace") if isinstance(err, bytes)
                  else str(err or ""))[-1000:]
        return False, b"", \
            f"native oracle rc={bin_proc.returncode}: {detail}"
    return True, bin_proc.stdout, ""


def emit_main_doc(frontend: Path, main_src: str,
                  staging: Path,
                  idirs: list[str] | None = None,
                  flags: list[str] | None = None) -> tuple[Path | None, str]:
    """Emit a slice Main's ``.jstg.json`` via the frontend at -O1."""
    staging = Path(staging).resolve()
    resolved_idirs = [str(Path(idir).resolve()) for idir in idirs or []]
    src_dir = staging / "src"
    src_dir.mkdir(parents=True, exist_ok=True)
    (src_dir / "Main.hs").write_text(main_src, encoding="utf-8")
    out_dir = staging / "jstg"
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = staging / "obj"
    obj_dir.mkdir(parents=True, exist_ok=True)
    argv = [str(frontend), "--jstg-out", str(out_dir), "-O1", "-no-link",
            "-XHaskell2010", f"-i{src_dir}"]
    for flag in flags or []:
        if flag.startswith("-X") or flag.startswith("-D"):
            argv.append(flag)
    for idir in resolved_idirs:
        argv.append(f"-i{idir}")
    argv += ["-outputdir", str(obj_dir), str(src_dir / "Main.hs")]
    try:
        proc = _run_compiler(argv, timeout=FRONTEND_TIMEOUT)
    except subprocess.TimeoutExpired:
        return None, "frontend timeout"
    doc = out_dir / "Main.jstg.json"
    if doc.is_file():
        # rc=3 (a contained per-module lowering refusal) still yields a
        # usable Main doc; the link step names the missing module
        # precisely.
        if proc.returncode != 0:
            return doc, f"frontend rc={proc.returncode} (Main emitted): " \
                + proc.stderr[-500:]
        return doc, ""
    return None, f"frontend rc={proc.returncode}: " \
        + proc.stderr[-1500:]


class BatchDriver:
    """Persistent warm-JVM batch compiler (stdin/stdout JSON protocol)."""

    def __init__(self, build_root: Path) -> None:
        self.build_root = build_root
        self.proc: subprocess.Popen[str] | None = None
        self.info: dict[str, object] = {}

    def start(self) -> dict[str, object]:
        cp = (f"{self.build_root}/jvm/rts:{self.build_root}/jvm/compiler:"
              f"{self.build_root}/jvm/compiler-test")
        java_bin = _java_bin()
        try:
            self.proc = subprocess.Popen(
                # 6g: single Cabal-syntax docs (e.g. the license tables)
                # approach 9MB of JSON and the driver's DOM parser
                # materializes them; one slice driver at a time.
                [java_bin, "-Xmx6g", "-XX:ActiveProcessorCount=4",
                 f"-Djava.io.tmpdir={self.build_root}/tmp",
                 "-cp", cp, "ghcjvm.compiler.UpstreamTestsuiteBatchDriver"],
                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL, text=True, bufsize=1,
                start_new_session=True,
                env=_sanitized_process_env())
            line = self._readline(DRIVER_TIMEOUT)
            try:
                ready = json.loads(line)
            except ValueError:
                raise RuntimeError(
                    f"driver startup produced no READY line: {line[:200]}")
            if ready.get("event") != "ready":
                raise RuntimeError(f"driver fatal at startup: {ready}")
        except Exception:
            # A failed startup must never leak the 6-GB JVM process.
            self.stop()
            raise
        self.info = ready
        return ready

    def _readline(self, timeout: float) -> str:
        assert self.proc is not None and self.proc.stdout is not None
        holder: queue.Queue[str] = queue.Queue()
        threading.Thread(
            target=lambda: holder.put(self.proc.stdout.readline()),
            daemon=True).start()
        try:
            line = holder.get(timeout=timeout)
        except queue.Empty:
            raise RuntimeError("driver read timed out")
        if line == "":
            raise RuntimeError("driver exited (EOF on stdout)")
        return line

    def compile(self, slice_id: str, jstg: list[Path],
                out_jar: Path) -> dict[str, object]:
        """Compile one program; returns the driver's result object."""
        assert self.proc is not None and self.proc.stdin is not None
        req = json.dumps({"id": slice_id,
                          "jstg": [str(p) for p in jstg],
                          "out": str(out_jar)})
        self.proc.stdin.write(req + "\n")
        self.proc.stdin.flush()
        line = self._readline(DRIVER_TIMEOUT)
        try:
            res = json.loads(line)
        except ValueError:
            raise RuntimeError(f"driver bad response: {line[:200]}")
        if res.get("id") != slice_id:
            raise RuntimeError(
                f"driver id mismatch: want {slice_id} got {res.get('id')}")
        return res

    def stop(self) -> None:
        """Terminate the owned driver process group (cleanup only).

        ``start_new_session=True`` makes the group id equal the leader
        pid, so the group is reaped unconditionally: even when the
        leader already exited (failed ``READY`` banner, startup crash),
        a surviving descendant in the same group is signalled and
        reaped instead of leaking past ``stop()``.
        """
        proc, self.proc = self.proc, None
        if proc is None:
            return
        pgid = proc.pid
        try:
            if proc.stdin is not None:
                try:
                    proc.stdin.write(json.dumps({"cmd": "quit"}) + "\n")
                    proc.stdin.flush()
                except (OSError, ValueError):
                    pass
        except Exception:  # noqa: BLE001 -- best-effort cleanup
            pass
        try:
            proc.wait(timeout=2)
        except subprocess.TimeoutExpired:
            pass
        except Exception:  # noqa: BLE001 -- best-effort cleanup
            pass
        try:
            os.killpg(pgid, signal.SIGTERM)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        deadline = time.time() + 0.5
        alive = True
        while time.time() < deadline:
            try:
                os.killpg(pgid, 0)
            except (ProcessLookupError, PermissionError, OSError):
                alive = False
                break
            time.sleep(0.05)
        if alive:
            try:
                os.killpg(pgid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError, OSError):
                pass
        try:
            # Always reap: no zombie or child survives stop().
            if proc.poll() is None:
                proc.wait(timeout=5)
        except Exception:  # noqa: BLE001 -- never raise from cleanup
            pass
        for stream in (proc.stdin, proc.stdout, proc.stderr):
            try:
                if stream is not None:
                    stream.close()
            except Exception:  # noqa: BLE001 -- best-effort cleanup
                pass


def run_rts(java_bin: str, rts_jar: str, bc_jar: str, posi_lib: str,
            program_jar: Path, entry: str,
            rundir: Path) -> tuple[int, bytes, str]:
    """Run one compiled program under ``ghcjvm.rts.Main`` (argv, bounded)."""
    argv = [java_bin, "--enable-native-access=ALL-UNNAMED",
            f"-Dghcjvm.posi.lib={posi_lib}", "-Xmx1g",
            "-XX:ActiveProcessorCount=4",
            "-cp", f"{rts_jar}:{bc_jar}", "ghcjvm.rts.Main",
            "--profile", "native", "--io", str(program_jar), entry]
    try:
        proc = run_sandboxed_program(
            argv, cwd=rundir,
            extra_ro_paths=[str(program_jar), str(rts_jar), str(bc_jar),
                            str(posi_lib)],
            extra_rw_paths=[str(rundir)], timeout=RUNTIME_TIMEOUT)
    except subprocess.TimeoutExpired:
        return 124, b"", f"runtime timeout after {RUNTIME_TIMEOUT}s"
    err = proc.stderr
    err_text = (err.decode("utf-8", "replace") if isinstance(err, bytes)
                else str(err or ""))
    return proc.returncode, proc.stdout, err_text


def doc_module(doc: Path) -> str:
    """Module name for an emitted ``<Module>.jstg.json`` document."""
    name = doc.name
    if name.endswith(".jstg.json"):
        return name[:-len(".jstg.json")]
    return doc.stem


def eco_docs_for(units: list[str], workdir: Path) -> tuple[list[Path],
                                                          list[str]]:
    """Collect emitted eco docs for the named units; list absent units."""
    docs: list[Path] = []
    absent: list[str] = []
    for unit in units:
        unit_dir = workdir / "jstg" / unit
        found = sorted(unit_dir.glob("*.jstg.json")) if unit_dir.is_dir() \
            else []
        if not found:
            absent.append(unit)
        docs.extend(found)
    return docs, absent


def eco_docs_closure(main_hs: Path, units: list[str], workdir: Path,
                     idirs: list[str], flags: list[str]
                     ) -> tuple[list[Path], list[str], list[str]]:
    """Collect exactly the eco docs reachable from a slice Main.

    Runs the oracle downsweep (``ghc -M``) over the Main with the same
    -i path the batch used, then maps closure modules to emitted docs
    in the slice units' dirs. Returns (docs, missing_modules,
    closure_modules). A whole-unit glob would admit mutually
    inconsistent docs (e.g. install-batch Orphans compiled against the
    oracle Structured twin next to syntax-batch snapshot Structured)
    and multi-megabyte tables the driver cannot parse in budget.
    """
    import os
    import tempfile
    main_hs = Path(os.path.abspath(main_hs))
    idirs = [os.path.abspath(d) for d in idirs]
    dep_text = ""
    try:
        with tempfile.NamedTemporaryFile(prefix="eco-deps-",
                                         suffix=".mk",
                                         delete=False) as tmp:
            depfile = tmp.name
        proc = _run_compiler(
            [str(ORACLE_GHC),
             *(f for f in flags
               if f.startswith("-X") or f.startswith("-D")),
             *(f"-i{d}" for d in idirs),
             "-M", "-dep-makefile", depfile, str(main_hs)],
            timeout=120)
        if proc.returncode == 0:
            try:
                with open(depfile, encoding="utf-8") as fh:
                    dep_text = fh.read()
            except OSError:
                dep_text = ""
    except subprocess.TimeoutExpired:
        return [], [], []
    finally:
        try:
            os.unlink(depfile)
        except (OSError, NameError):
            pass
    if not dep_text:
        return [], [], []
    dep_paths: list[str] = []
    for line in dep_text.splitlines():
        line = line.strip()
        if line.startswith("#") or ":" not in line:
            continue
        _target, _, deps = line.partition(":")
        dep_paths.extend(d for d in deps.split() if d.endswith(".hs"))
    # Prerequisites print cwd-relative; resolve against this process'
    # cwd (the -M subprocess inherits it).
    dep_paths = [d if os.path.isabs(d) else os.path.abspath(d)
                 for d in dep_paths]
    closure: list[str] = []
    seen: set[str] = set()
    for dep in dep_paths:
        mod = None
        for idir in idirs:
            try:
                rel = Path(dep).relative_to(idir)
            except ValueError:
                continue
            if rel.suffix == ".hs" and rel.parts[0] != "..":
                mod = ".".join(rel.parts)[:-3]
                break
        if mod is None:
            stem = Path(dep).stem
            mod = stem
        if mod and mod not in seen:
            seen.add(mod)
            closure.append(mod)
    by_module: dict[str, Path] = {}
    for unit in units:
        unit_dir = workdir / "jstg" / unit
        if not unit_dir.is_dir():
            continue
        for doc in unit_dir.glob("*.jstg.json"):
            by_module.setdefault(doc_module(doc), doc)
    docs = [by_module[m] for m in closure if m in by_module]
    missing = [m for m in closure if m not in by_module
               and m != "Main"]
    return docs, missing, closure


def run_slice(frontend: Path, workdir: Path, name: str, main_src: str,
              units: list[str] | list[dict[str, object]],
              driver: BatchDriver | None,
              driver_error: str = "",
              unit_records: list[dict[str, object]] | None = None,
              provenance: dict[str, str] | None = None
              ) -> dict[str, object]:
    """Run one vertical slice end-to-end; return a JSON-serializable record.

    Verdicts: ``MATCH`` (JVM stdout byte-identical to the oracle),
    ``MISMATCH`` (both ran, outputs differ), ``JVM_FAIL`` (oracle ran,
    JVM side failed), ``ORACLE_FAIL`` (oracle itself failed),
    ``SKIPPED`` (missing toolchain, eco docs, or stale unit provenance).

    ``provenance`` is the current INV-COMP-003 record (probed from the
    run's ``frontend``/driver build root when omitted): every slice unit
    directory under ``workdir/jstg`` must carry a matching
    ``.provenance.json`` sidecar (see ``_unit_provenance_matches``)
    before any ``.jstg.json`` document is loaded, so a retooled
    toolchain can never validate against stale documents.
    """
    frontend = Path(frontend).resolve()
    workdir = Path(workdir).resolve()
    started = time.time()
    # Forgiving normalization: unit entries may be names or full build
    # records (a fresh ``all`` run hands the just-built records over
    # directly, so slices work even before results.json exists).
    unit_names: list[str] = []
    in_memory: list[dict[str, object]] = list(unit_records or [])
    for u in units or []:
        if isinstance(u, dict):
            in_memory.append(u)
            out = u.get("out_dir") or u.get("unit")
            if isinstance(out, str):
                unit_names.append(out)
        else:
            unit_names.append(str(u))
    units = unit_names
    rec: dict[str, object] = {"slice": name, "units": units}
    staging = workdir / "slices" / name
    if staging.exists():
        shutil.rmtree(staging)
    staging.mkdir(parents=True)

    def _known_unit_records() -> list[dict[str, object]]:
        """In-memory build records first, then results.json on disk."""
        seen: dict[str, dict[str, object]] = {}
        for u in in_memory:
            if isinstance(u, dict):
                seen.setdefault(str(u.get("out_dir") or u.get("unit")), u)
        try:
            built = json.loads((workdir / "results.json").read_text(
                encoding="utf-8"))
        except (OSError, ValueError):
            built = {}
        for u in (built.get("units", []) or []):
            if isinstance(u, dict):
                seen.setdefault(str(u.get("out_dir") or u.get("unit")), u)
        return list(seen.values())

    if isinstance(provenance, dict):
        prov = provenance
    elif driver is not None:
        prov = collect_provenance(frontend, driver.build_root)
    else:
        prov = collect_provenance(frontend)
    stale_units = sorted({u for u in units
                          if not _unit_provenance_matches(
                              workdir / "jstg" / u, prov)})
    if stale_units:
        # Refuse to load stale documents: a missing or mismatched
        # sidecar means these docs came from a different toolchain/ABI.
        return {"slice": name, "units": units,
                "oracle_ok": False, "verdict": "SKIPPED",
                "detail": "stale provenance for unit(s): "
                          f"{stale_units}; recompile first",
                "elapsed_s": round(time.time() - started, 1)}

    # Home sources for units the oracle does not install (recorded at
    # build time); installed units resolve via the oracle package db.
    oracle_idirs: list[str] = []
    oracle_flags: list[str] = []
    for u in _known_unit_records():
        if (u.get("out_dir") in units or u.get("unit") in units) \
                and u.get("needs_home_sources"):
            oracle_idirs.extend(str(d) for d in u.get("src_dirs", []))
            oracle_flags.extend(str(f) for f in u.get("flags", []))
    ok, expected, detail = native_oracle_output(
        main_src, staging / "native",
        idirs=sorted(set(oracle_idirs)),
        flags=sorted(set(oracle_flags)))
    rec["oracle_ok"] = ok
    if not ok:
        rec.update({"verdict": "ORACLE_FAIL", "detail": detail,
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    rec["oracle_stdout"] = expected.decode("utf-8", "replace")
    main_doc, detail = emit_main_doc(frontend, main_src, staging / "jvm",
                                     idirs=oracle_idirs, flags=oracle_flags)
    if main_doc is None:
        rec.update({"verdict": "JVM_FAIL", "detail": f"emit: {detail}",
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    if detail:
        rec["emit_note"] = detail
    home_units: list[str] = []
    for u in _known_unit_records():
        if (u.get("out_dir") in units or u.get("unit") in units) \
                and u.get("needs_home_sources"):
            home_units.append(str(u.get("out_dir")))
    glob_units = [u for u in units if u not in home_units]
    eco_docs, glob_absent = eco_docs_for(glob_units, workdir)
    if glob_absent:
        rec.update({"verdict": "SKIPPED",
                    "detail": f"missing eco docs for units: {glob_absent}",
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    if home_units:
        # Home-source units (solver, install): the emit above compiled
        # the whole home closure under unit ``main``; the program uses
        # those staging docs (single consistent unit tag) plus only the
        # globbed docs no staging doc shadows.
        try:
            staged = {doc_module(p): p for p in
                      (staging / "jvm" / "jstg").glob("*.jstg.json")
                      if doc_module(p) != "Main"}
        except OSError:
            staged = {}
        eco_docs = [d for d in eco_docs if doc_module(d) not in staged]
        eco_docs = list(eco_docs) + sorted(
            staged.values(), key=lambda p: p.name)
        rec["staged_home_docs"] = sorted(staged)
        # Diagnostic only: which closure modules lack any doc in the
        # program (globbed eco-unit docs plus the staged home docs
        # above). Anything remaining is absent from the program and
        # merely tolerated because the executed path never needs it
        # (e.g. the unemittable Internal module).
        _, missing_mods, closure_mods = eco_docs_closure(
            staging / "native" / "Main.hs", home_units, workdir,
            oracle_idirs, oracle_flags)
        rec["closure_modules"] = closure_mods
        rec["missing_docs"] = [m for m in missing_mods
                               if m not in staged]
    unit_dirs_absent = [u for u in units
                        if not (workdir / "jstg" / u).is_dir()]
    if unit_dirs_absent:
        rec.update({"verdict": "SKIPPED",
                    "detail": f"missing eco docs for units: "
                    f"{unit_dirs_absent}",
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    if driver is None:
        rec.update({"verdict": "SKIPPED",
                    "detail": f"no JVM toolchain: "
                    f"{driver_error or 'build root absent'}",
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    jar = staging / "jvm" / "program.jar"
    try:
        res = driver.compile(f"eco-{name}", [main_doc, *eco_docs], jar)
    except (RuntimeError, OSError) as exc:
        rec.update({"verdict": "JVM_FAIL", "detail": f"compile: {exc}",
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    rec["lower_status"] = res.get("status")
    rec["lower_refused"] = res.get("refused", [])
    rec["lower_modules"] = res.get("modules", [])
    if res.get("status") != "ok":
        rec.update({"verdict": "JVM_FAIL",
                    "detail": f"lower: {res.get('status')}: "
                    f"{str(res.get('message', ''))[:300]}",
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    info = driver.info
    java_bin = _java_bin()
    (staging / "run").mkdir(parents=True, exist_ok=True)
    rc, actual, err = run_rts(java_bin, str(info["rts_jar"]),
                              str(info["bc_jar"]), str(info["posi_lib"]),
                              jar, "Main.main", staging / "run")
    rec["jvm_rc"] = rc
    rec["jvm_stdout"] = actual.decode("utf-8", "replace")
    if rc != 0:
        rec.update({"verdict": "JVM_FAIL",
                    "detail": f"rts rc={rc}: {err[-300:]}",
                    "elapsed_s": round(time.time() - started, 1)})
        return rec
    if actual == expected:
        rec.update({"verdict": "MATCH", "detail": "byte-identical",
                    "elapsed_s": round(time.time() - started, 1)})
    else:
        rec.update({"verdict": "MISMATCH",
                    "detail": f"oracle={expected!r} jvm={actual!r}",
                    "elapsed_s": round(time.time() - started, 1)})
    return rec


def run_slices(frontend: Path, workdir: Path, build_root: Path | None,
               only: list[str] | None = None,
               units: list[dict[str, object]] | None = None,
               provenance: dict[str, str] | None = None
               ) -> list[dict[str, object]]:
    """Run every (selected) vertical slice; returns per-slice records.

    ``units`` carries the just-built unit records so a fresh ``all`` run
    finds home sources and flags even before results.json is written.
    ``provenance`` is the current INV-COMP-003 record (probed when
    omitted) and is enforced per slice: stale unit sidecars refuse the
    run before any document is loaded (see ``run_slice``).
    """
    frontend = Path(frontend).resolve()
    workdir = Path(workdir).resolve()
    if build_root is not None:
        build_root = Path(build_root).resolve()
    records: list[dict[str, object]] = []
    driver: BatchDriver | None = None
    driver_error = ""
    if build_root is not None:
        try:
            driver = BatchDriver(build_root)
            driver.start()
        except Exception as exc:  # Startup failure must never leak the JVM.
            driver_error = str(exc)
            print(f"[eco] JVM driver unavailable: {exc}", flush=True)
            driver = None
    else:
        driver_error = "no JVM build root found"
    if not isinstance(provenance, dict):
        provenance = collect_provenance(frontend, build_root)
    try:
        for name, (main_src, slice_units) in SLICES.items():
            if only and name not in only:
                continue
            print(f"[eco] slice {name} ...", flush=True)
            rec = run_slice(frontend, workdir, name, main_src, slice_units,
                            driver, driver_error, unit_records=units,
                            provenance=provenance)
            print(f"[eco]   verdict={rec['verdict']} "
                  f"detail={rec['detail']}", flush=True)
            records.append(rec)
    finally:
        if driver is not None:
            driver.stop()
    return records


# --------------------------------------------------------------------------
# Fast `--check` verification mode
# --------------------------------------------------------------------------
#
# ``python3 scripts/eco_cabal_install.py --check`` re-verifies the flagship
# sign-off contract in seconds without the heavyweight unit builds or the
# JVM toolchain: static driver consistency plus the native-oracle legs of
# the ``CHECK_SLICES`` subset (every unit installed in the pinned oracle),
# byte-compared against ``CHECK_EXPECTED`` pins. Exit status: 0 clean, 1 on
# any mismatch, 2 when the pinned oracle itself is absent.

#: ``--check`` contract version (bumped only for incompatible check changes).
CHECK_VERSION = 1

#: Slices fast enough for ``--check``: every unit is installed in the pinned
#: oracle package db, so the native leg needs no home sources and finishes
#: in seconds. The solver/install slices are excluded: their units
#: (``cabal-install-solver``, ``cabal-install``) are not oracle-installed
#: and stay covered by the full ``slices`` run.
CHECK_SLICES: tuple[str, ...] = (
    "pretty",
    "filepath",
    "parsec",
    "cabal-version",
    "cabal-versionrange",
)

#: Exact unit ids the pinned oracle installs (probed from the global
#: ``package.conf.d`` of ``ghc-jvm-native-oracle-9.14``).
CHECK_ORACLE_UNITS: frozenset[str] = frozenset({
    "pretty-1.1.3.6",
    "filepath-1.5.4.0",
    "os-string-2.0.8",
    "parsec-3.1.18.0",
    "Cabal-syntax-3.17.0.0",
})

#: Pinned native-oracle stdout per ``CHECK_SLICES`` entry, captured from the
#: pinned oracle ``ghc`` (``INV-TEST-001`` differential oracle). Any byte
#: change in slice behavior fails ``--check``.
CHECK_EXPECTED: dict[str, bytes] = {
    "pretty": b"hello cabal\n  pretty\n  1.1.3.6\n",
    "filepath": (b"usr/local/bin/cabal/../lib\nusr/local/bin\n"
                 b"cabal.exe\n.exe\n[\"usr/\",\"local/\",\"bin/\",\"cabal\"]\n"),
    "parsec": b"Right 33\nRight 15\n",
    "cabal-version": b"[3,17,0,0]\n3.17.0.0\nTrue\nTrue\n",
    "cabal-versionrange": (b"False\nFalse\nTrue\n"
                           b"(==3.17 || >=3.18) && ==3.17\n"
                           b"==3.17 || >=3.18\n"),
}


def check_static_problems() -> list[str]:
    """Static driver-consistency checks; no compiler or JVM needed."""
    problems: list[str] = []
    if set(CHECK_SLICES) - set(SLICES):
        problems.append(
            "CHECK_SLICES not subset of SLICES: "
            f"{sorted(set(CHECK_SLICES) - set(SLICES))}")
    for name in CHECK_SLICES:
        if name not in SLICES:
            continue
        _src, units = SLICES[name]
        for unit in units:
            if unit not in CHECK_ORACLE_UNITS:
                problems.append(
                    f"check slice {name}: unit {unit} not oracle-installed")
    try:
        known = {spec.unit_id for spec in all_specs()}
    except Exception as exc:  # .cabal parse failure fails closed
        return problems + [f"all_specs unreadable: {exc}"]
    for name, (_src, units) in SLICES.items():
        for unit in units:
            if unit not in known:
                problems.append(
                    f"slice {name}: unit {unit} has no UnitSpec")
    if not _TOOL_VERSION_RE.fullmatch(TOOL_VERSION):
        problems.append(f"TOOL_VERSION malformed: {TOOL_VERSION!r}")
    if not _INSTALL_VERSION_RE.fullmatch(INSTALL_VERSION):
        problems.append(f"INSTALL_VERSION malformed: {INSTALL_VERSION!r}")
    return problems


def run_check() -> int:
    """Fast sign-off verification: static checks + native-oracle legs."""
    if not ORACLE_GHC.is_file():
        print(f"[eco] --check: oracle ghc absent: {ORACLE_GHC}",
              flush=True)
        return 2
    try:
        proc = _run_compiler([str(ORACLE_GHC), "--version"], timeout=60)
    except subprocess.TimeoutExpired:
        print("[eco] --check: oracle --version timed out", flush=True)
        return 2
    version = (proc.stdout or "") + (proc.stderr or "")
    if "9.14" not in version:
        print(f"[eco] --check: unexpected oracle version: {version.strip()}",
              flush=True)
        return 1
    problems = check_static_problems()
    if problems:
        for problem in problems:
            print(f"[eco] --check problem: {problem}", flush=True)
        return 1
    failures = 0
    with tempfile.TemporaryDirectory(prefix="eco-cabal-check-") as tmp:
        staging = Path(tmp)
        for name in CHECK_SLICES:
            main_src, _units = SLICES[name]
            expected = CHECK_EXPECTED[name]
            ok, stdout, detail = native_oracle_output(
                main_src, staging / f"check-{name}")
            if not ok:
                print(f"[eco] --check {name}: ORACLE_FAIL {detail}",
                      flush=True)
                failures += 1
                continue
            if stdout != expected:
                print(f"[eco] --check {name}: MISMATCH "
                      f"({len(stdout)} vs {len(expected)} bytes)",
                      flush=True)
                failures += 1
                continue
            print(f"[eco] --check {name}: MATCH ({len(stdout)} bytes)",
                  flush=True)
    print(f"[eco] --check: {len(CHECK_SLICES) - failures}/"
          f"{len(CHECK_SLICES)} match (check v{CHECK_VERSION})",
          flush=True)
    return 1 if failures else 0


# --------------------------------------------------------------------------
# CLI
# --------------------------------------------------------------------------

def default_workdir() -> Path:
    """Work directory for emitted docs, slices, and results."""
    return ROOT / ".build/eco-cabal-install"


def write_results(workdir: Path,
                  units: list[dict[str, object]],
                  slices: list[dict[str, object]],
                  provenance: dict[str, str] | None = None) -> Path:
    """Write the machine-readable summary consumed by the report/tests.

    Merges with any existing results.json so ``build --only`` and
    ``slices`` runs never wipe records from other runs; entries are
    replaced by out dir / slice name -- except that a ``SKIPPED``
    record (toolchain unavailable, docs absent) never replaces an
    existing terminal verdict (MATCH/MISMATCH/JVM_FAIL/ORACLE_FAIL):
    a run that could not even attempt the slice carries no new
    evidence.

    The INV-COMP-003 ``provenance`` tuple is stamped into the summary.
    Previous records are only preserved when the existing results.json
    carries an identical provenance record; legacy files without one
    are never silently re-stamped, and records from a different
    toolchain/ABI are never reused -- stale slice verdicts in
    particular are dropped rather than re-reported.
    """
    workdir = Path(workdir).resolve()
    TERMINAL = {"MATCH", "MISMATCH", "JVM_FAIL", "ORACLE_FAIL"}
    if provenance is None:
        provenance = collect_provenance()

    def _matches(old_prov: object) -> bool:
        return isinstance(old_prov, dict) and old_prov == provenance
    merged_units = {str(u.get("out_dir")): u for u in units}
    merged_slices = {str(s.get("slice")): s for s in slices}
    skipped_slices = {k for k, s in merged_slices.items()
                      if s.get("verdict") == "SKIPPED"}
    path = workdir / "results.json"
    if path.is_file():
        try:
            old = json.loads(path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            old = {}
        if _matches(old.get("provenance")):
            for u in old.get("units", []) or []:
                merged_units.setdefault(str(u.get("out_dir")), u)
            for s in old.get("slices", []) or []:
                key = str(s.get("slice"))
                if key in skipped_slices and s.get("verdict") in TERMINAL:
                    # New run skipped; keep the previous terminal verdict.
                    merged_slices[key] = s
                else:
                    merged_slices.setdefault(key, s)
        # else: different toolchain/ABI -- keep only this run's records.
    units = [merged_units[k] for k in sorted(merged_units)]
    slices = [merged_slices[k] for k in sorted(merged_slices)]
    summary = {
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "provenance": provenance,
        "units": units,
        "slices": slices,
        "totals": {
            "units": len(units),
            "listed_modules": sum(
                int(u.get("listed_modules", 0)) for u in units),
            "emitted_docs": sum(len(u.get("emitted", []))
                                + len(u.get("extra_docs", []))
                                for u in units),
            "slices": len(slices),
            "slice_match": sum(
                1 for s in slices if s.get("verdict") == "MATCH"),
        },
    }
    path = workdir / "results.json"
    path.write_text(json.dumps(summary, indent=1, sort_keys=True) + "\n",
                    encoding="utf-8")
    return path


def main(argv: list[str] | None = None) -> int:
    """CLI: ``build`` units, ``slices`` vertical runs, ``all`` both."""
    parser = argparse.ArgumentParser(
        description="WT-3 cabal-install ecosystem builder & slice runner")
    parser.add_argument("command", nargs="?", default="all",
                        choices=["build", "slices", "all"],
                        help="what to run")
    parser.add_argument("--workdir", default=str(default_workdir()),
                        help="output directory")
    parser.add_argument("--frontend", default=None,
                        help="ghc-jvm-frontend binary path")
    parser.add_argument("--build-root", default=None,
                        help="built JVM toolchain dir (JVM slices only)")
    parser.add_argument("--only", default=None,
                        help="comma-separated unit ids or slice names")
    parser.add_argument("--rebuild", action="store_true",
                        help="force recompilation of up-to-date batches")
    parser.add_argument("--check", action="store_true",
                        help="fast sign-off verification: static checks + "
                        "native-oracle legs of CHECK_SLICES (no unit "
                        "builds, no JVM toolchain); exit 0 clean, 1 "
                        "mismatch, 2 missing oracle")
    args = parser.parse_args(argv)

    if args.check:
        return run_check()

    frontend = Path(resolve_frontend(args.frontend)).resolve()
    workdir = Path(args.workdir).resolve()
    workdir.mkdir(parents=True, exist_ok=True)
    only = args.only.split(",") if args.only else None
    build_root = resolve_build_root(args.build_root)
    if build_root is not None:
        build_root = Path(build_root).resolve()
    provenance = collect_provenance(frontend, build_root)

    unit_records: list[dict[str, object]] = []
    slice_records: list[dict[str, object]] = []
    if args.command in ("build", "all"):
        unit_records = build_all(frontend, workdir, only=only,
                                 rebuild=args.rebuild,
                                 provenance=provenance,
                                 build_root=build_root)
        if args.command == "all" and unit_records:
            # Persist before slices: run_slice reads home sources and
            # flags from results.json, and a fresh workdir has none yet.
            # (Records are also passed in memory; see below.)
            write_results(workdir, unit_records, [],
                          provenance=provenance)
    if args.command in ("slices", "all"):
        if build_root is None:
            print("[eco] no JVM toolchain dir: JVM slices skipped",
                  flush=True)
        # `--only` names slices and/or units: restrict the needed set
        # to the selected slices first, so an unselected slice never
        # forces a rebuild of all 11 units.
        selected_slices = {name: val for name, val in SLICES.items()
                           if only is None or name in only}
        needed = {u for _, (_, units) in selected_slices.items()
                  for u in units}
        # `--only` also accepts unit ids (see --help): a directly
        # named unit stays needed even when no slice bears its name.
        needed |= set(only or ()) & {
            u for _, (_, units) in SLICES.items() for u in units}
        existing = {str(u.get("unit")) for u in unit_records}
        jstg_root = workdir / "jstg"
        # Missing unit dirs and stale sidecars alike force a rebuild:
        # a unit whose .provenance.json is absent or disagrees with the
        # current run must recompile before any slice loads its docs.
        missing_units = sorted(
            u for u in needed
            if u not in existing
            and (args.rebuild
                 or not _unit_provenance_matches(jstg_root / u, provenance)))
        if not jstg_root.is_dir():
            print("[eco] no jstg tree: building slice units first",
                  flush=True)
        if missing_units:
            unit_records += build_all(frontend, workdir,
                                      only=set(missing_units),
                                      rebuild=args.rebuild,
                                      provenance=provenance,
                                      build_root=build_root)
        slice_records = run_slices(frontend, workdir, build_root,
                                   only=only, units=unit_records,
                                   provenance=provenance)
    results = write_results(workdir, unit_records, slice_records,
                            provenance=provenance)
    print(f"[eco] results: {results}", flush=True)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
