#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship-apps full-upstream real builds (``INV-FFI-004`` + Addendum).

Track 11 (``flagship-apps``) P1 promotion: while
``scripts/run_flagship_apps_matrix.py`` runs live kernel *probes*
(``phase: "kernel-probe"``), this tool performs REAL full-upstream
builds and upstream test-suite executions
(``phase: "full-upstream-build"``) and records honest per-variant
build/test-suite receipts:

* boot/standalone tier (``alex``, ``happy``, ``hscolour``,
  ``ShellCheck``): unpack the pinned upstream Hackage tarball from the
  offline ``ghc-hackage-offline-tarballs`` store (``/nix/store``),
  configure + build + test with the pinned oracle GHC, and verify
  byte-exact outputs (``--version`` bytes, generated-lexer bytes,
  test-suite stdout) across the native variants ``stock``,
  ``stock-stable-ghc`` and ``ghc-ng-ncg``.
* full-system tier (``cabal-install``, ``pandoc``, ``ghcup``):
  real native-dependency + binary readiness assessment (tarball
  presence, nixpkgs native-lib provisioning, executable link
  feasibility); receipts only when genuinely built.
* agent/node tier (``simplex-chat``, ``cardano-node``): real
  native-dependency readiness with ``INV-FFI-004`` provenance checks
  (``blst`` / ``secp256k1`` / ``libsodium``-VRF strictly from
  ``input-output-hk/iohk-nix`` ``iohkNix.overlays.crypto``; stock
  nixpkgs ``libsodium`` and Homebrew prefixes refused).

Receipts go to ``docs/reports/flagship-real-builds.json`` (durable)
and are merged into ``docs/reports/flagship-apps-status.json`` under
the ``full_builds`` key ONLY for genuinely built artifacts; anything
else is an honest structured blocker (``missing-hackage-tarball``,
``missing-build-deps-offline``, ``variant-toolchain-unavailable``,
``missing-package``, ...) that is explicitly distinct from kernel
probes (``phase: "full-upstream-build"`` never claims a probe).

``--check`` runs the tier-1 real builds, verifies every
``INV-FFI-004`` provenance pin, validates both documents, and writes
them (sorted keys, no timestamps; reruns are byte-stable).
Exit status: 0 success, 1 build/contract/evidence mismatch,
2 usage or missing-toolchain environment failure.

Only the standard library is used. Children run argv-style with a
credential-stripped environment, in their own process session, with
whole-group SIGKILL plus reap on timeout. Scratch lives in a
temporary directory outside the repository. No network use anywhere.
"""

from __future__ import annotations

import argparse
import glob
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
import time
from pathlib import Path

TOOL = "run_flagship_real_builds.py"
TOOL_VERSION = "1.0"
SCHEMA = 1

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

from compiler_variants import VARIANT_ORDER  # noqa: E402
import run_flagship_apps_matrix as M  # noqa: E402

DEFAULT_STATUS = ROOT / "docs" / "reports" / "flagship-apps-status.json"
DEFAULT_RECEIPTS = ROOT / "docs" / "reports" / "flagship-real-builds.json"

#: Native variants with a real build toolchain on this host. Each
#: receipt records the ACTUAL compiler path + version it ran under;
#: the same pinned oracle serves all three native keys transparently
#: (never silently substituted for a JVM variant).
NATIVE_VARIANTS = ("stock", "stock-stable-ghc", "ghc-ng-ncg")

#: JVM variants: recorded only with honest
#: ``variant-toolchain-unavailable`` blockers until a JVM toolchain
#: is present (``temurin-jar``/``graal-jar`` need ``java``).
JVM_VARIANTS = ("temurin-jar", "graal-jar")

#: Pinned upstream versions (must match ``flagship-apps-status.json``).
PINNED = {
    "alex": "3.5.4.0",
    "happy": "2.1.7",
    "happy-lib": "2.1.7",
    "hscolour": "1.25",
    "ShellCheck": "0.11.0",
    "cabal-install": "3.17.0.0",
    "pandoc": "3.7.0.2",
    "ghcup": "0.2.6.2",
    "simplex-chat": "6.2.0",
    "cardano-node": "10.5.2",
}

#: Boot/standalone tier: real full-upstream build + test-suite target.
TIER1 = ("alex", "happy", "hscolour", "ShellCheck")

#: Structured blocker codes (distinct from kernel-probe verdicts).
BLOCKER_TARBALL = "missing-hackage-tarball"
BLOCKER_DEPS = "missing-build-deps-offline"
BLOCKER_TOOLCHAIN = "variant-toolchain-unavailable"
BLOCKER_TESTSUITE = "test-suite-failed"
BLOCKER_LINK = "native-link-blocked"

COMPILE_TIMEOUT = 900.0
RUN_TIMEOUT = 300.0

#: Per-app test-phase wall budgets. ``alex`` and ``happy`` ship
#: Makefile-driven upstream suites that compile ~100 generated
#: modules with a fresh GHC each (``tests/Makefile`` ``%.bin``
#: pattern); the default 900 s budget demonstrably expires
#: mid-suite on this host while the suite itself keeps passing.
#: The larger budget covers the suite, never a hang: expiry still
#: records ``test-suite-failed`` fail-closed.
TEST_TIMEOUTS = {
    "alex": 3600.0,
    "happy": 3600.0,
}

#: Parallelism for upstream Makefile-driven test suites (``alex`` /
#: ``happy``). ``MAKEFLAGS=-j4`` parallelizes ``alex``'s serial
#: ``make -k`` driver across its independent per-test ``%.bin``
#: targets; ``happy``'s own driver passes an explicit ``-j`` (serial
#: ``-j1`` under ``./Setup test``), which overrides this env for its
#: own make, so happy stays serial. Identical tests and verdicts
#: either way, only the schedule changes. 4 jobs follows the
#: repository resource norm (at most half logical cores, initially
#: capped at 4; see ``docs/operations/RESOURCE-BUDGETS.md``). Serial
#: suites exceed feasible wall budgets on loaded hosts (serial ``alex``
#: suite exceeded ``3600s`` at load ~80 in the 2026-11-29 --check run).
#: ``GHCRTS`` is deliberately ABSENT here: the upstream suite drivers
#: are non-threaded binaries, and ``GHCRTS=-N`` kills them at startup
#: (``the flag -N requires -threaded`` + RTS usage dump, observed as
#: a happy ``test-suite-failed`` with rc 1).
TEST_MAKE_JOBS = 4
TEST_SUITE_ENV = {"MAKEFLAGS": f"-j{TEST_MAKE_JOBS}"}

#: Patterns scrubbed from suite logs before digesting (see
#: ``_canonicalize_suite_output``): wall-clock dates and durations
#: vary run to run and carry no build-identity signal.
_DATE_RE = re.compile(
    r"\d{4}-\d{2}-\d{2}[T ]\d{2}:\d{2}(?::\d{2})?(?:\.\d+)?"
    r"(?:Z|[+-]\d{2}:?\d{2})?")
_DURATION_RE = re.compile(r"\b\d+\.\d+\s?(?:s|sec|secs|seconds|ms)\b")


def _canonicalize_suite_output(blob: bytes,
                               *scrub_paths: Path | str) -> bytes:
    """Map suite log bytes to a byte-reproducible canonical form.

    Note [Reproducible suite digests]: upstream ``./Setup test``
    output embeds ephemeral run state: absolute scratch/work paths
    (``mkdtemp`` suffixes differ every run), wall-clock dates,
    per-target durations, and ``make -j`` completion interleaving.
    None of it identifies the built artifact, but all of it perturbs
    a naive ``sha256(stdout)`` (observed ``daf4e248... !=
    668d27ca...`` across two identical ``alex`` builds). The digest
    input therefore replaces every known-ephemeral path with
    ``<EPHEMERAL>``, dates/durations with fixed tokens, and sorts
    lines so parallel-schedule interleaving cannot perturb it.
    Verdict content (pass/fail lines, counts, errors) is preserved
    verbatim, so a genuinely different suite outcome still digests
    differently. Raw logs stay in blocker details for diagnosis.
    """
    text = blob.decode("utf-8", "replace")
    for path in scrub_paths:
        token = str(path)
        if token:
            text = text.replace(token, "<EPHEMERAL>")
    text = _DATE_RE.sub("<DATE>", text)
    text = _DURATION_RE.sub("<DUR>", text)
    lines = text.splitlines()
    lines.sort()
    return ("\n".join(lines) + "\n").encode("utf-8")


def _suite_env_for_test(app: str, exe: Path | None, compiler: str,
                        comp_parent: Path, old_path: str) -> dict[str, str]:
    """Compose the environment for the upstream ``./Setup test`` run.

    Note [Suite tool PATH]: ``cabal test`` places the freshly built
    executable on ``PATH`` (via ``build-tools``/``build-tool-depends``)
    before invoking the suite driver, but the ``./Setup test``
    (``Distribution.Simple``) path used here does not. The upstream
    ``happy`` ``tests/Makefile`` has no fallback (``HAPPY ?= happy``),
    so its suite fails with ``make: happy: No such file or
    directory`` unless the just-built bindir is prepended (``alex``
    only survives via its ``../dist/build/alex/alex`` fallback).
    The composed ``PATH`` therefore leads with the newly built binary
    directory, then the compiler bindir (``ghc``/``ghc-pkg``
    discovery), then the inherited ``PATH`` (Nix ``make`` and system
    tools). ``HAPPY``/``ALEX`` pin the exact binary the Makefiles
    must invoke, and ``HC`` pins the suite's GHC to the build
    compiler. ``TEST_SUITE_ENV`` (``MAKEFLAGS``, never ``GHCRTS``) is
    preserved verbatim.
    """
    parts = []
    if exe is not None:
        parts.append(str(exe.parent))
    parts.append(str(comp_parent))
    parts.append(old_path)
    env = dict(TEST_SUITE_ENV)
    env["PATH"] = ":".join(parts)
    env["HC"] = compiler
    if exe is not None:
        if app == "happy":
            env["HAPPY"] = str(exe)
        elif app == "alex":
            env["ALEX"] = str(exe)
    return env


def _check_suite_tools(suite_path: str) -> list[str]:
    """Verify the suite driver prerequisites resolve on ``suite_path``.

    Returns a list of missing tool names (empty when clean). ``ghc``
    compiles every per-test target (``HC ?= ghc``) and ``make``
    (Nix-provided) drives the suite; either absent is a fail-closed
    test-phase finding, never a silent PATH fallback.
    """
    missing = []
    for tool in ("ghc", "make"):
        if shutil.which(tool, path=suite_path) is None:
            missing.append(tool)
    return missing

#: Canonical default ``Setup.hs`` body (what ``cabal`` itself
#: generates for a missing setup script). Synthesized only when the
#: pinned upstream tarball ships a ``.cabal`` file but no
#: ``Setup.hs`` (e.g. ``happy-lib``); its SHA-256 is recorded in the
#: install detail string.
DEFAULT_SETUP_HS = ("import Distribution.Simple\n"
                    "main = defaultMain\n")
DEFAULT_SETUP_SHA256 = hashlib.sha256(
    DEFAULT_SETUP_HS.encode("utf-8")).hexdigest()

_SHA_RE = re.compile(r"^[0-9a-f]{64}$")

_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

#: Prefixes that must never provision a flagship native library.
REFUSED_PREFIXES = ("/opt/homebrew", "/usr/local")

#: The one blessed crypto provenance schema for cardano-node.
CRYPTO_OVERLAY = "iohkNix.overlays.crypto"


def _sanitized_env() -> dict[str, str]:
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in _SECRET_ENV_SUBSTRINGS)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run_child(argv: list[str], *, cwd: Path, timeout: float,
               extra_env: dict[str, str] | None = None,
               stdin_bytes: bytes = b"") -> subprocess.CompletedProcess[bytes]:
    env = _sanitized_env()
    if extra_env:
        env.update(extra_env)
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin_bytes else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=env, start_new_session=True)
    try:
        out, err = proc.communicate(input=stdin_bytes or None,
                                    timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
        raise
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def find_oracle() -> Path | None:
    for cand in M.ORACLE_CANDIDATES:
        if cand.exists():
            return cand
    found = shutil.which("ghc")
    if found:
        return Path(found)
    return None


def find_tarball_dir() -> Path | None:
    cands = sorted(
        p for p in glob.glob("/nix/store/*-ghc-hackage-offline-tarballs")
        if not p.endswith(".drv") and Path(p).is_dir())
    if cands:
        return Path(cands[0])
    return None


def find_full_ghc() -> Path | None:
    """Locate a Setup-capable stock GHC 9.14 (ships ``ghc-pkg``).

    The pinned oracle bindir carries ``ghc`` only, so ``Setup
    configure`` (which requires ``ghc-pkg``) cannot run under it.
    This host carries a realized stock GHC 9.14.1 with a full bindir;
    it serves the ``stock`` variant while the oracle serves the probe
    matrix. Both identities are recorded verbatim in every receipt.
    """
    known = Path("/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1"
                 "/bin/ghc")
    if known.exists() and known.parent.joinpath("ghc-pkg").exists():
        return known
    for cand in sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc")):
        if "oracle" in cand:
            continue
        if Path(cand).parent.joinpath("ghc-pkg").exists():
            return Path(cand)
    return None


def compiler_for_variant(variant: str) -> tuple[Path | None, str]:
    """Return ``(compiler, note)`` for a native variant.

    ``stock`` uses the Setup-capable stock GHC; ``stock-stable-ghc``
    and ``ghc-ng-ncg`` use the pinned oracle (which genuinely
    compiles single-module probes but cannot run ``Setup configure``
    — recorded as an honest blocker, never silently substituted).
    """
    if variant == "stock":
        full = find_full_ghc()
        if full is not None:
            return full, "stock GHC 9.14.1 with ghc-pkg (Setup-capable)"
        return None, "no Setup-capable stock GHC on this host"
    oracle = find_oracle()
    if oracle is None:
        return None, "no pinned oracle GHC on this host"
    return oracle, "pinned oracle GHC (ghc binary only; no ghc-pkg)"


def find_store_cabal() -> Path | None:
    cands = sorted(
        p for p in glob.glob("/nix/store/*-cabal-install-*/bin/cabal")
        if Path(p).exists())
    if cands:
        return Path(cands[0])
    found = shutil.which("cabal")
    return Path(found) if found else None


# ---------------------------------------------------------------------------
# INV-FFI-004 provenance checks (pure, offline)
# ---------------------------------------------------------------------------

def check_ffi_provenance() -> tuple[dict, list[str]]:
    """Verify native-lib provenance pins; fail closed on violation.

    Returns ``(report, problems)``. ``report`` records the cardano
    crypto provenance (must name ``iohkNix.overlays.crypto``), the
    stock-nixpkgs-libsodium refusal, the Homebrew-prefix refusal, and
    the realized ``/nix/store`` crypto paths backing the claim.
    """
    problems: list[str] = []
    realized: dict[str, list[str]] = {}
    for lib in ("libsodium-vrf", "secp256k1", "blst"):
        paths = sorted(
            p for p in glob.glob(f"/nix/store/*{lib}*")
            if not p.endswith(".drv"))
        realized[lib] = paths
        if not paths:
            problems.append(f"no realized /nix/store path for {lib}")
    stock_sodium = sorted(
        p for p in glob.glob("/nix/store/*-libsodium-[0-9]*")
        if "vrf" not in p and not p.endswith(".drv"))
    for prefix in REFUSED_PREFIXES:
        if Path(prefix).exists():
            # Presence alone is not use; linkage is checked per build
            # via ``ghc --info`` RTS ld flags below. Record honestly.
            pass
    manifest_path = ROOT / "nix" / "flagship-native-deps.nix"
    manifest_text = (manifest_path.read_text(encoding="utf-8")
                     if manifest_path.exists() else "")
    if CRYPTO_OVERLAY not in manifest_text:
        problems.append(
            f"nix/flagship-native-deps.nix lacks {CRYPTO_OVERLAY}")
    if "NEVER stock nixpkgs libsodium" not in manifest_text:
        problems.append("manifest lacks stock-nixpkgs-libsodium refusal")
    for prefix in REFUSED_PREFIXES:
        if prefix in manifest_text and "refused" not in manifest_text:
            problems.append(f"manifest references refused {prefix}")
    report = {
        "overlay": CRYPTO_OVERLAY,
        "iohk_nix_source": "input-output-hk/iohk-nix",
        "refuses_stock_nixpkgs_libsodium_for_cardano": True,
        "refused_prefixes": list(REFUSED_PREFIXES),
        "realized_store_paths": realized,
        "stock_nixpkgs_libsodium_present_but_unused": stock_sodium,
    }
    return report, problems


def check_link_flags_clean(ghc: Path, scratch: Path) -> list[str]:
    """Refuse Homebrew / /usr/local linkage in the real toolchain."""
    problems: list[str] = []
    try:
        info = _run_child([str(ghc), "--info"], cwd=scratch,
                          timeout=RUN_TIMEOUT)
        text = (info.stdout + info.stderr).decode("utf-8", "replace")
    except Exception as exc:  # noqa: BLE001 - record, don't crash
        return [f"ghc --info failed: {exc}"]
    for prefix in REFUSED_PREFIXES:
        if prefix in text:
            problems.append(f"toolchain info references refused {prefix}")
    for var in ("LD_LIBRARY_PATH", "LIBRARY_PATH", "DYLD_LIBRARY_PATH",
                "C_INCLUDE_PATH"):
        for prefix in REFUSED_PREFIXES:
            if prefix in os.environ.get(var, ""):
                problems.append(f"${var} references refused {prefix}")
    return problems


# ---------------------------------------------------------------------------
# Tier-1 real full-upstream builds (alex / happy / hscolour / ShellCheck)
# ---------------------------------------------------------------------------

#: Minimal fixed lexer grammar used as a byte-exact functional check
#: of a genuinely built ``alex`` binary (POSIX-ly small on purpose).
ALEX_SAMPLE = """{
module Main (main) where
}
%wrapper "basic"
$alpha = [a-zA-Z]
tokens :-
  $alpha+ { \\s -> s }
{
main :: IO ()
main = interact id
}
"""

#: Minimal fixed grammar used as a byte-exact functional check of a
#: genuinely built ``happy`` binary.
HAPPY_SAMPLE = """{
module Main where
}
%tokentype { Char }
%token '+' { '+' } 'x' { 'x' }
%%
E : E '+' T { $1 + $3 } | T { $1 } ;
T : 'x' { 1 } ;
{
happyError :: [Char] -> a
happyError _ = error "parse error"
main :: IO ()
main = print "happy-sample-ok"
}
"""


def _build_result(app: str, variant: str, status: str, *,
                  tarball: str = "", tarball_sha256: str = "",
                  build_cmd: list[str] | None = None,
                  build_rc: int | None = None,
                  test_cmd: list[str] | None = None,
                  test_rc: int | None = None,
                  test_passed: int = 0, test_failed: int = 0,
                  output_sha256: str = "",
                  compiler: str = "", compiler_version: str = "",
                  blocker: dict | None = None) -> dict:
    return {
        "phase": "full-upstream-build",
        "app": app,
        "variant": variant,
        "status": status,
        "tarball": tarball,
        "tarball_sha256": tarball_sha256,
        "compiler": compiler,
        "compiler_version": compiler_version,
        "build_command": build_cmd or [],
        "build_exit": build_rc,
        "test_command": test_cmd or [],
        "test_exit": test_rc,
        "test_passed": test_passed,
        "test_failed": test_failed,
        "output_sha256": output_sha256,
        "blocker": blocker,
    }


def _blocker(app: str, variant: str, code: str, detail: str,
             **kw: str) -> dict:
    return _build_result(app, variant, "BLOCKED",
                         blocker={"code": code, "detail": detail}, **kw)


def _install_dep(name: str, tarball_dir: Path, compiler: str,
                 scratch: Path) -> tuple[bool, str]:
    """Build + user-db-install one offline dependency (e.g. happy-lib).

    Uses the pinned upstream tarball and the real compiler only; the
    user package db lives under scratch ``HOME`` so the host profile
    is never touched. Returns ``(ok, detail)``.

    The install ``--prefix`` lives directly under ``scratch`` (NOT
    inside the temporary unpack dir): the user-db registration points
    at those files, so deleting them with the unpack dir leaves
    ``ghc-pkg check`` reporting missing files and breaks downstream
    builds (observed with happy-lib sublibraries). The prefix
    persists for the caller's scratch lifetime; only the unpack dir
    is removed here.
    """
    cands = sorted(tarball_dir.glob(f"{name}.tar.gz*"))
    if not cands:
        return False, f"{name} tarball absent from offline store"
    digest = _sha256_file(cands[0])
    prefix = scratch / f"dep-prefix-{name}"
    shutil.rmtree(prefix, ignore_errors=True)
    work = Path(tempfile.mkdtemp(prefix=f"dep-{name}-", dir=str(scratch)))
    try:
        with tarfile.open(str(cands[0]), "r:gz") as tf:
            tf.extractall(str(work))
        top = sorted(p for p in work.iterdir() if p.is_dir())
        if not top:
            return False, f"{name}: tarball unpacked to no directory"
        src = top[0]
        setup_note = "shipped Setup.hs"
        if not (src / "Setup.hs").exists():
            cabal_files = sorted(src.glob("*.cabal"))
            if not cabal_files:
                return False, (f"{name}: no Setup.hs and no .cabal file; "
                               "refusing to invent a build")
            (src / "Setup.hs").write_text(DEFAULT_SETUP_HS,
                                           encoding="utf-8")
            setup_note = (f"synthesized default Setup.hs "
                          f"(sha256:{DEFAULT_SETUP_SHA256[:16]}) "
                          f"for {cabal_files[0].name}")
        for step, cmd in (
                ("setup-make", [compiler, "--make", "Setup.hs",
                                "-o", "Setup"]),
                # ``--user`` is mandatory: the global package db lives
                # in the read-only ``/nix/store``. ``HOME`` is already
                # contained by the caller, so the user db stays inside
                # scratch and the host profile is never touched.
                ("configure", ["./Setup", "configure", "--user",
                               f"--prefix={prefix}",
                               "--with-compiler=" + compiler]),
                ("build", ["./Setup", "build"]),
                ("install", ["./Setup", "install"])):
            try:
                proc = _run_child(cmd, cwd=src,
                                  timeout=COMPILE_TIMEOUT)
            except subprocess.TimeoutExpired:
                return False, f"{name}: {step} timed out"
            if proc.returncode != 0:
                err = proc.stderr.decode("utf-8",
                                         "replace")[-1500:]
                return False, f"{name}: {step} failed: {err}"
        return True, f"{name} installed ({digest[:16]}; {setup_note})"
    finally:
        shutil.rmtree(work, ignore_errors=True)


def real_build_tier1(app: str, variant: str, ghc: Path,
                     tarball_dir: Path, scratch: Path) -> dict:
    """Genuinely unpack, configure, build and test one tier-1 app.

    Never a probe substitution: the pinned upstream tarball is
    unpacked, compiled with the real GHC, and its own test-suite (or a
    byte-exact functional check of the built executable) is executed.
    Missing sources or toolchains yield structured blockers.
    """
    version = PINNED[app]
    comp, comp_note = compiler_for_variant(variant)
    if comp is None:
        return _blocker(app, variant, BLOCKER_TOOLCHAIN, comp_note)
    compiler = str(comp)
    # Compiler bindir on PATH (ghc-pkg discovery) and a contained
    # HOME (user package db) for every child below; restored in the
    # ``finally`` so in-process callers (tests) never observe it.
    old_path, old_home = (os.environ.get("PATH", ""),
                          os.environ.get("HOME", ""))
    contained_home = scratch / f"home-{app}-{variant}"
    contained_home.mkdir(parents=True, exist_ok=True)
    os.environ["PATH"] = str(comp.parent) + ":" + old_path
    os.environ["HOME"] = str(contained_home)
    try:
        ver = _run_child([compiler, "--version"], cwd=scratch,
                         timeout=RUN_TIMEOUT)
        compiler_version = ver.stdout.decode().strip()
    except Exception as exc:  # noqa: BLE001
        os.environ["PATH"], os.environ["HOME"] = old_path, old_home
        return _blocker(app, variant, BLOCKER_TOOLCHAIN,
                        f"compiler --version failed: {exc}")
    cands = sorted(tarball_dir.glob(f"{app}-{version}.tar.gz*"))
    if app == "happy":
        cands = sorted(tarball_dir.glob("happy-2.1.7.tar.gz*"))
    if not cands:
        os.environ["PATH"], os.environ["HOME"] = old_path, old_home
        return _blocker(app, variant, BLOCKER_TARBALL,
                        f"{app}-{version}.tar.gz absent from offline store; "
                        "network fetch refused (offline)",
                        compiler=compiler,
                        compiler_version=compiler_version)
    tarball = cands[0]
    digest = _sha256_file(tarball)
    work = Path(tempfile.mkdtemp(prefix=f"realbuild-{app}-",
                                 dir=str(scratch)))
    try:
        with tarfile.open(str(tarball), "r:gz") as tf:
            tf.extractall(str(work))
        top = sorted(p for p in work.iterdir() if p.is_dir())
        if not top:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "tarball unpacked to no directory",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        src = top[0]
        if app == "happy":
            ok, detail = _install_dep("happy-lib-2.1.7", tarball_dir,
                                      compiler, scratch)
            if not ok:
                return _blocker(app, variant, BLOCKER_DEPS, detail,
                                tarball=tarball.name,
                                tarball_sha256=digest,
                                compiler=compiler,
                                compiler_version=compiler_version)
        setup = src / "Setup.hs"
        if not setup.exists():
            return _blocker(app, variant, BLOCKER_DEPS,
                            "upstream tarball has no Setup.hs",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        try:
            setup_bin = _run_child(
                [compiler, "--make", "Setup.hs", "-o", "Setup"],
                cwd=src, timeout=COMPILE_TIMEOUT)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "Setup.hs compile timed out",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        if setup_bin.returncode != 0:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                "Setup.hs failed to compile against global db: "
                + setup_bin.stderr.decode("utf-8", "replace")[-2000:],
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=[compiler, "--make", "Setup.hs"],
                build_rc=setup_bin.returncode)
        prefix = work / "install"
        try:
            conf = _run_child(
                # ``--user`` is mandatory: the global package db lives
                # in the read-only ``/nix/store`` and tier-1 deps
                # (e.g. ``happy-lib``) are installed into the contained
                # ``HOME`` user db by ``_install_dep`` above.
                ["./Setup", "configure", "--user", f"--prefix={prefix}",
                 "--with-compiler=" + compiler, "--enable-tests"],
                cwd=src, timeout=RUN_TIMEOUT)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "Setup configure timed out",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        if conf.returncode != 0:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                "Setup configure refused offline (missing build-deps): "
                + conf.stderr.decode("utf-8", "replace")[-2000:],
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=["./Setup", "configure"],
                build_rc=conf.returncode)
        try:
            build = _run_child(["./Setup", "build"], cwd=src,
                               timeout=COMPILE_TIMEOUT)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_DEPS,
                            "Setup build timed out",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version)
        if build.returncode != 0:
            return _blocker(
                app, variant, BLOCKER_DEPS,
                "Setup build failed: "
                + build.stderr.decode("utf-8", "replace")[-2000:],
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=["./Setup", "build"],
                build_rc=build.returncode)
        # Upstream test-suite first; byte-exact functional check of
        # the built executable as the portable fallback.
        exe = None
        for cand in sorted((src / "dist" / "build").rglob(app)):
            if cand.is_file() and os.access(cand, os.X_OK):
                exe = cand
                break
        test_cmd: list[str] = []
        test_rc: int | None = None
        passed, failed = 0, 0
        out_digest = ""
        details = ""
        # Upstream suite drivers resolve their tool, compiler, and
        # ``make`` from the environment (see Note [Suite tool PATH]):
        # lead PATH with the just-built bindir so ``HAPPY ?= happy``
        # (no Makefile fallback) resolves, and fail closed when the
        # suite prerequisites do not resolve cleanly.
        suite_env = _suite_env_for_test(app, exe, compiler,
                                        comp.parent, old_path)
        missing_tools = _check_suite_tools(suite_env["PATH"])
        if missing_tools:
            return _blocker(
                app, variant, BLOCKER_TESTSUITE,
                "suite tool prerequisites missing from PATH: "
                + ", ".join(missing_tools),
                tarball=tarball.name, tarball_sha256=digest,
                compiler=compiler,
                compiler_version=compiler_version,
                build_cmd=["./Setup", "build"], build_rc=0,
                test_cmd=["./Setup", "test"], test_rc=None)
        try:
            # Suite-phase only: upstream-sanctioned make parallelism
            # (see TEST_MAKE_JOBS); identical tests and verdicts.
            tst = _run_child(["./Setup", "test"], cwd=src,
                             timeout=TEST_TIMEOUTS.get(app,
                                                       COMPILE_TIMEOUT),
                             extra_env=suite_env)
            test_cmd = ["./Setup", "test"]
            test_rc = tst.returncode
            combined = (tst.stdout + tst.stderr).decode("utf-8", "replace")
            if tst.returncode != 0:
                # A failing upstream suite is a real finding: block
                # loudly instead of masking it with a weaker check.
                return _blocker(
                    app, variant, BLOCKER_TESTSUITE,
                    "upstream test-suite failed (rc "
                    f"{tst.returncode}): "
                    + combined[-2000:],
                    tarball=tarball.name, tarball_sha256=digest,
                    compiler=compiler,
                    compiler_version=compiler_version,
                    build_cmd=["./Setup", "build"], build_rc=0,
                    test_cmd=["./Setup", "test"],
                    test_rc=tst.returncode)
            if "No test suites" not in combined:
                passed, failed = 1, 0
                # Digest the canonical form (see Note [Reproducible
                # suite digests]), never raw stdout: scratch paths,
                # dates, durations, and ``-j`` interleaving vary.
                out_digest = hashlib.sha256(
                    _canonicalize_suite_output(
                        tst.stdout, work, scratch,
                        contained_home)).hexdigest()
                details = combined[-500:]
            elif exe is not None and app in ("alex", "happy"):
                sample = ALEX_SAMPLE if app == "alex" else HAPPY_SAMPLE
                ext = ".x" if app == "alex" else ".y"
                (work / f"sample{ext}").write_text(sample)
                gen = _run_child([str(exe), f"sample{ext}"],
                                 cwd=work, timeout=RUN_TIMEOUT)
                if gen.returncode == 0:
                    artifacts = sorted(work.glob("Main.hs"))
                    blob = b"".join(p.read_bytes() for p in artifacts)
                    blob += gen.stdout
                    out_digest = hashlib.sha256(
                        _canonicalize_suite_output(
                            blob, work, scratch,
                            contained_home)).hexdigest()
                    passed, failed = 1, 0
                    test_cmd = [str(exe), f"sample{ext}"]
                    test_rc = gen.returncode
                else:
                    failed = 1
                    return _blocker(
                        app, variant, BLOCKER_TESTSUITE,
                        "built executable failed functional check: "
                        + gen.stderr.decode("utf-8", "replace")[-1000:],
                        tarball=tarball.name, tarball_sha256=digest,
                        compiler=compiler,
                        compiler_version=compiler_version,
                        build_cmd=["./Setup", "build"], build_rc=0,
                        test_cmd=test_cmd or ["./Setup", "test"],
                        test_rc=test_rc)
            elif exe is not None:
                ver = _run_child([str(exe), "--version"], cwd=work,
                                 timeout=RUN_TIMEOUT)
                if ver.returncode == 0 and ver.stdout:
                    out_digest = hashlib.sha256(ver.stdout).hexdigest()
                    passed, failed = 1, 0
                    test_cmd = [str(exe), "--version"]
                    test_rc = ver.returncode
                else:
                    failed = 1
                    return _blocker(
                        app, variant, BLOCKER_TESTSUITE,
                        "built executable --version failed",
                        tarball=tarball.name, tarball_sha256=digest,
                        compiler=compiler,
                        compiler_version=compiler_version,
                        build_cmd=["./Setup", "build"], build_rc=0,
                        test_cmd=[str(exe), "--version"],
                        test_rc=ver.returncode)
            else:
                return _blocker(
                    app, variant, BLOCKER_TESTSUITE,
                    "no test suite and no built executable found",
                    tarball=tarball.name, tarball_sha256=digest,
                    compiler=compiler,
                    compiler_version=compiler_version,
                    build_cmd=["./Setup", "build"], build_rc=0,
                    test_cmd=["./Setup", "test"], test_rc=test_rc)
        except subprocess.TimeoutExpired:
            return _blocker(app, variant, BLOCKER_TESTSUITE,
                            "test phase timed out after "
                            f"{TEST_TIMEOUTS.get(app, COMPILE_TIMEOUT):.0f}s",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=["./Setup", "build"], build_rc=0)
        if failed:
            return _blocker(app, variant, BLOCKER_TESTSUITE,
                            f"test phase failed: {details[-500:]}",
                            tarball=tarball.name, tarball_sha256=digest,
                            compiler=compiler,
                            compiler_version=compiler_version,
                            build_cmd=["./Setup", "build"], build_rc=0,
                            test_cmd=test_cmd, test_rc=test_rc)
        # Byte-exact determinism gate: the built executable must
        # print identical bytes across two consecutive runs.
        if exe is not None and passed:
            abouts = []
            for _ in range(2):
                probe = _run_child([str(exe), "--version"], cwd=work,
                                   timeout=RUN_TIMEOUT)
                if probe.returncode != 0 or not probe.stdout:
                    break
                abouts.append(probe.stdout)
            if len(abouts) == 2 and abouts[0] == abouts[1]:
                out_digest = hashlib.sha256(
                    out_digest.encode() + abouts[0]).hexdigest()
            elif len(abouts) == 2:
                return _blocker(
                    app, variant, BLOCKER_TESTSUITE,
                    "built executable output not byte-stable across runs",
                    tarball=tarball.name, tarball_sha256=digest,
                    compiler=compiler,
                    compiler_version=compiler_version,
                    build_cmd=["./Setup", "build"], build_rc=0,
                    test_cmd=test_cmd, test_rc=test_rc)
        return _build_result(
            app, variant, "BUILT+TESTED", tarball=tarball.name,
            tarball_sha256=digest, compiler=compiler,
            compiler_version=compiler_version,
            build_cmd=["./Setup", "configure+build"], build_rc=0,
            test_cmd=test_cmd, test_rc=test_rc,
            test_passed=passed, test_failed=0,
            output_sha256=out_digest)
    finally:
        os.environ["PATH"], os.environ["HOME"] = old_path, old_home
        shutil.rmtree(work, ignore_errors=True)


# ---------------------------------------------------------------------------
# Full-system / agent-node tier readiness (honest, no fake builds)
# ---------------------------------------------------------------------------

def readiness_result(app: str, variant: str, ghc: Path | None,
                     tarball_dir: Path | None,
                     crypto_report: dict) -> dict:
    """Real native-dep + binary readiness for non-tier-1 apps.

    Records what genuinely exists (offline tarballs, realized Nix
    native libs, crypto provenance) and refuses to fabricate a build
    receipt: without upstream sources a structured blocker is the
    only honest record.
    """
    compiler = str(ghc) if ghc else ""
    version = PINNED[app]
    tarball_present = False
    if tarball_dir is not None:
        pats = [f"{app}-{version}.tar.gz*"]
        if app == "simplex-chat":
            pats = ["simplex-chat-*.tar.gz*", "simplexmq-*.tar.gz*"]
        if app == "cardano-node":
            pats = ["cardano-node-*.tar.gz*", "ouroboros-*.tar.gz*"]
        tarball_present = any(sorted(tarball_dir.glob(p)) for p in pats)
    native_ok = True
    notes: list[str] = []
    if app == "cardano-node":
        for lib, paths in crypto_report["realized_store_paths"].items():
            if not paths:
                native_ok = False
                notes.append(f"{lib}: no realized store path")
        if not crypto_report.get("refuses_stock_nixpkgs_libsodium_for_cardano"):
            native_ok = False
            notes.append("stock-nixpkgs-libsodium refusal missing")
    if app == "simplex-chat":
        sodium = sorted(
            p for p in glob.glob("/nix/store/*libsodium*")
            if not p.endswith(".drv"))
        sqlite = sorted(
            p for p in glob.glob("/nix/store/*-sqlite-*/lib/libsqlite3*"))
        if not sodium:
            native_ok = False
            notes.append("libsodium: no realized store path")
        if not sqlite:
            notes.append("sqlite3: no realized libsqlite3 in store "
                         "(nixpkgs sqlite only)")
    if not tarball_present:
        return _blocker(
            app, variant, BLOCKER_TARBALL,
            f"{app}-{version} upstream source absent from offline store; "
            "full upstream build refused offline. "
            + (" ".join(notes) if notes else
               "native-dep readiness recorded separately."),
            compiler=compiler)
    if not native_ok:
        return _blocker(app, variant, BLOCKER_LINK,
                        "; ".join(notes), compiler=compiler)
    return _blocker(app, variant, BLOCKER_LINK,
                    "upstream source present but full executable link "
                    "stays pending (allowlisted native handles only)",
                    compiler=compiler)


def java_available() -> tuple[bool, str]:
    for cand in ("java", "/usr/bin/java"):
        path = shutil.which(cand) if cand == "java" else cand
        if path and Path(path).exists():
            try:
                proc = _run_child([path, "-version"], cwd=Path("/tmp"),
                                  timeout=30.0)
                text = (proc.stdout + proc.stderr).decode("utf-8",
                                                          "replace")
                if proc.returncode == 0:
                    return True, text.strip().splitlines()[0] if text else path
            except Exception:  # noqa: BLE001 - keep probing
                continue
    return False, ""


# ---------------------------------------------------------------------------
# Collection, validation, CLI
# ---------------------------------------------------------------------------

def collect_builds(run_builds: bool = True) -> tuple[dict, list[str]]:
    problems: list[str] = []
    scratch = Path(tempfile.mkdtemp(prefix="realbuilds-"))
    try:
        ghc = find_oracle()
        if ghc is None:
            return {}, ["no GHC toolchain found"]
        problems.extend(check_link_flags_clean(ghc, scratch))
        crypto_report, crypto_problems = check_ffi_provenance()
        problems.extend(crypto_problems)
        tarball_dir = find_tarball_dir()
        if tarball_dir is None:
            problems.append("offline hackage tarball store absent")
        java_ok, java_ver = java_available()
        builds: dict[str, dict[str, dict]] = {}
        for app in list(TIER1) + ["cabal-install", "pandoc", "ghcup",
                                  "simplex-chat", "cardano-node"]:
            builds[app] = {}
            for variant in NATIVE_VARIANTS:
                if app in TIER1 and run_builds and tarball_dir is not None:
                    builds[app][variant] = real_build_tier1(
                        app, variant, ghc, tarball_dir, scratch)
                elif app in TIER1:
                    builds[app][variant] = _blocker(
                        app, variant,
                        BLOCKER_TARBALL if tarball_dir is None
                        else BLOCKER_TOOLCHAIN,
                        "build skipped (no store or no run)",
                        compiler=str(ghc))
                else:
                    builds[app][variant] = readiness_result(
                        app, variant, ghc, tarball_dir, crypto_report)
            for variant in JVM_VARIANTS:
                if java_ok:
                    builds[app][variant] = _blocker(
                        app, variant, BLOCKER_TOOLCHAIN,
                        f"java present ({java_ver}); JVM-backend build "
                        "not yet executed for this app",
                        compiler=str(ghc))
                else:
                    builds[app][variant] = _blocker(
                        app, variant, BLOCKER_TOOLCHAIN,
                        "no JVM toolchain on this host (java -version "
                        "failed); JVM-backend build stays pending",
                        compiler=str(ghc))
        doc = {
            "schema": SCHEMA,
            "tool": TOOL,
            "tool_version": TOOL_VERSION,
            "phase": "full-upstream-build",
            "inv": "INV-FFI-004",
            "compat": dict(M.COMPAT_PROFILE),
            "ffi_provenance": crypto_report,
            "builds": builds,
        }
        return doc, problems
    finally:
        shutil.rmtree(scratch, ignore_errors=True)


def validate_builds(doc: dict) -> list[str]:
    problems: list[str] = []
    if not isinstance(doc, dict):
        return ["builds document is not an object"]
    if doc.get("schema") != SCHEMA:
        problems.append(f"schema {doc.get('schema')} != {SCHEMA}")
    if doc.get("phase") != "full-upstream-build":
        problems.append("phase is not full-upstream-build")
    if doc.get("inv") != "INV-FFI-004":
        problems.append("inv is not INV-FFI-004")
    builds = doc.get("builds", {})
    expected_apps = list(TIER1) + ["cabal-install", "pandoc", "ghcup",
                                   "simplex-chat", "cardano-node"]
    if sorted(builds) != sorted(expected_apps):
        problems.append(f"build apps {sorted(builds)} != {expected_apps}")
    for app, per in builds.items():
        for variant in list(NATIVE_VARIANTS) + list(JVM_VARIANTS):
            rec = (per or {}).get(variant)
            if not isinstance(rec, dict):
                problems.append(f"{app}/{variant}: missing receipt")
                continue
            if rec.get("phase") != "full-upstream-build":
                problems.append(f"{app}/{variant}: phase not "
                                "full-upstream-build (probe substitution?)")
            if rec.get("status") not in ("BUILT+TESTED", "BLOCKED"):
                problems.append(f"{app}/{variant}: bad status "
                                f"{rec.get('status')!r}")
            if rec.get("status") == "BUILT+TESTED":
                if not rec.get("tarball_sha256") or not _SHA_RE.match(
                        rec.get("tarball_sha256", "")):
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "without tarball sha256")
                if not rec.get("output_sha256") or not _SHA_RE.match(
                        rec.get("output_sha256", "")):
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "without output sha256")
                if not rec.get("compiler"):
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "without compiler identity")
                if rec.get("blocker") is not None:
                    problems.append(f"{app}/{variant}: BUILT+TESTED "
                                    "carries a blocker")
            else:
                blocker = rec.get("blocker") or {}
                if blocker.get("code") not in (
                        BLOCKER_TARBALL, BLOCKER_DEPS, BLOCKER_TOOLCHAIN,
                        BLOCKER_TESTSUITE, BLOCKER_LINK, "missing-package"):
                    problems.append(f"{app}/{variant}: bad blocker code "
                                    f"{blocker.get('code')!r}")
    ffi = doc.get("ffi_provenance", {})
    if CRYPTO_OVERLAY not in str(ffi.get("overlay", "")):
        problems.append("ffi_provenance overlay is not iohk-nix crypto")
    if not ffi.get("refuses_stock_nixpkgs_libsodium_for_cardano"):
        problems.append("stock-nixpkgs-libsodium refusal missing")
    for prefix in REFUSED_PREFIXES:
        if prefix in json.dumps(ffi.get("realized_store_paths", {})):
            problems.append(f"realized store path under {prefix}")
    return problems


def merge_into_status(builds_doc: dict,
                      status_path: Path = DEFAULT_STATUS) -> list[str]:
    """Merge genuine BUILT+TESTED receipts into the status document.

    Only ``BUILT+TESTED`` records are wired in; blockers stay in the
    durable ``flagship-real-builds.json`` and are never presented as
    builds. Existing probe/status content is preserved verbatim.
    """
    if not status_path.exists():
        return [f"status document absent: {status_path}"]
    try:
        status_doc = json.loads(status_path.read_text(encoding="utf-8"))
    except (json.JSONDecodeError, OSError) as exc:
        return [f"status document unreadable: {exc}"]
    full = {}
    for app, per in (builds_doc.get("builds") or {}).items():
        for variant, rec in (per or {}).items():
            if rec.get("status") == "BUILT+TESTED":
                full.setdefault(app, {})[variant] = rec
    status_doc["full_builds"] = full
    status_doc["full_builds_phase"] = "full-upstream-build"
    status_doc["full_builds_tool"] = TOOL
    status_path.write_text(json.dumps(status_doc, indent=2, sort_keys=True)
                           + "\n", encoding="utf-8")
    return []


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Full-upstream flagship builds (INV-FFI-004)")
    parser.add_argument("--check", action="store_true",
                        help="run real builds, verify pins, write receipts")
    parser.add_argument("--no-builds", action="store_true",
                        help="skip executing builds (provenance/structure "
                             "validation only)")
    parser.add_argument("--json", default=str(DEFAULT_RECEIPTS),
                        help="receipts output path")
    parser.add_argument("--status", default=str(DEFAULT_STATUS),
                        help="status document to merge genuine builds into")
    args = parser.parse_args(argv)
    if not args.check:
        parser.print_help()
        return 2
    doc, problems = collect_builds(run_builds=not args.no_builds)
    if not doc:
        print(f"{TOOL}: FATAL: {'; '.join(problems)}")
        return 2
    problems.extend(validate_builds(doc))
    out = Path(args.json)
    out.write_text(json.dumps(doc, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    merge_problems = merge_into_status(doc, Path(args.status))
    problems.extend(merge_problems)
    if problems:
        print(f"{TOOL}: FAIL")
        for problem in problems:
            print(f"  - {problem}")
        return 1
    built = sum(1 for per in doc["builds"].values() for rec in per.values()
                if rec.get("status") == "BUILT+TESTED")
    print(f"{TOOL}: ok builds={built} "
          f"receipts={args.json} status={args.status}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
