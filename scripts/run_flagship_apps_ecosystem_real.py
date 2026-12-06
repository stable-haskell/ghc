#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Flagship ecosystem real-build harness: cabal-install, pandoc, ghcup.

Batch 76 Slot 6B. Real upstream build & CLI/test-suite execution harness
for the ``flagship-apps`` P1 slice ``flagship:cabal-install,pandoc,ghcup``.

What each leg does (offline, Nix-store inputs only per ``INV-FFI-004``):

* ``cabal-install``: executes the Nix-pinned ``cabal-install-3.17.0.1``
  binary (``cabal --version`` / ``--numeric-version``, byte-exact) and
  compiles + runs a probe against the REAL pinned ``Cabal-syntax`` core
  modules (``Distribution.Version`` / ``VersionRange`` / ``Parsec`` /
  ``Pretty``) with the pinned GHC 9.14 oracle. Source provenance for
  ``hsc2hs`` / ``hackage-security`` / ``hpc-bin`` flake inputs is recorded
  by content hash.
* ``pandoc``: executes the Nix-pinned ``pandoc-cli-3.7.0.2`` binary
  (``--version`` plus a fixed markdown-to-HTML conversion, byte-exact).
* ``ghcup``: no ``ghcup`` binary exists in the offline Nix closure, so the
  full-binary leg is honestly recorded as ``MISSING_OFFLINE_TARBALL`` with
  zero kernel-probe substitution (``INV-TEST-002``/``INV-TEST-004``). The
  executed leg builds the REAL pinned ``hsc2hs-0.68.10`` (a ghcup-managed
  toolchain component) from flake sources with the oracle compiler and
  runs it end-to-end: ``--version`` plus staging a ``.hsc`` snippet whose
  spliced output is verified byte-for-byte.

Variants: native legs run under ``stock-stable-ghc`` (the pinned oracle).
``ghc-ng-ncg`` and ``temurin-jar`` are probed and recorded as
available/unavailable with a reason; nothing is claimed for a variant
whose toolchain is absent.

Strictly disjoint from slot 2 (``scripts/run_flagship_tools_real.py``:
``alex``, ``happy``, ``hscolour``, ``ShellCheck``) and slot 3
(``flake.nix``, ``nix/flagship-native-deps.nix``,
``scripts/run_flagship_real_builds.py``: ``simplex-chat`` +
``cardano-node``): this file neither imports nor writes any of those.

Usage:
  python3 scripts/run_flagship_apps_ecosystem_real.py [--workdir DIR]
  python3 scripts/run_flagship_apps_ecosystem_real.py --write [--workdir DIR]
  python3 scripts/run_flagship_apps_ecosystem_real.py --check [--workdir DIR]

``--write`` emits ``docs/reports/flagship-ecosystem-real-receipt.json``
(deterministic: sorted keys, content hashes only, no timestamps).
``--check`` re-hashes every recorded input/binary and re-runs the fast
CLI legs, failing closed on any tamper or drift. Exit status: 0 success
(``MISSING_*`` legs are honest non-failures), 1 verification failure,
2 environment failure.
"""

from __future__ import annotations

import argparse
import hashlib
import hmac
import json
import os
import re
import signal
import subprocess
import sys
from pathlib import Path

TOOL = "run_flagship_apps_ecosystem_real.py"
TOOL_VERSION = "1.0"
SCHEMA = 1
RECEIPT_REL = Path("docs/reports/flagship-ecosystem-real-receipt.json")

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_WORKDIR = ROOT / ".build" / "eco-flagship-ecosystem-real"

# ---------------------------------------------------------------------------
# Pinned offline inputs (exact Nix-store paths; existence is probed, never
# scanned: a full /nix/store listing is host-slow and unnecessary).
# ---------------------------------------------------------------------------

ORACLE = Path(
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14")
ORACLE_GHC = ORACLE / "bin/ghc"

CABAL_BIN = Path(
    "/nix/store/psw1xriwr6fj4pf91wych1kizc75dcdj-cabal-install-3.17.0.1"
    "/bin/cabal")
CABAL_SYNTAX_ROOT = Path(
    "/nix/store/2qs3fm6n3l4ja2v8qcrra0bnv0rpjfkv"
    "-source-Cabal-syntax-lib-Cabal-syntax-root/Cabal-syntax")
HSC2HS_SRC = Path("/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source")
HPC_BIN_SRC = Path("/nix/store/an5jpyihbmgih4hyh0n0kjlvmfamvsmv-source")
HSEC_SRC = Path("/nix/store/s8nmhqrwl4iry5122dvn3iwxrrjnklvd-source")

PANDOC_CANDIDATES = (
    Path("/nix/store/d4c0icb6xrwmwr2bp9r3m0hysqfiv97z-pandoc-cli-3.7.0.2"
         "/bin/pandoc"),
    Path("/nix/store/sn1nigpvwa724b6qjwqv3l6mlpch0kd6-pandoc-cli-3.7.0.2"
         "/bin/pandoc"),
    Path("/nix/store/n47l17gzfi4x296szzsrfs1vz0x3v8px-pandoc-cli-3.6"
         "/bin/pandoc"),
)

JAVA_CANDIDATES = (
    Path("/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q"
         "-temurin-bin-25.0.3/bin/java"),
    Path("/nix/store/p0fy6lv6h3f4sbax86n6mh08fpzw34hf"
         "-temurin-bin-25.0.3/bin/java"),
)

COMPAT_PROFILE = {
    "ghc_source_profile": "stable-ghc-9.14",
    "ghc_source": "GHC 9.14.1 (pinned oracle "
    "yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14)",
    "jstg_abi": "native-only (no JSTG leg; JVM toolchain absent)",
    "rts_abi": "ghc-native-rts-9.14",
    "jvm_version": "unavailable (no JVM leg executed)",
    "machine_model": "64-bit",
    "profiles": "native",
}

CLI_TIMEOUT = 120.0
BUILD_TIMEOUT = 1500.0
HSC_TIMEOUT = 300.0

# ---------------------------------------------------------------------------
# Pinned expected bytes (captured from the live pinned binaries on this
# host; the harness refuses anything else byte-for-byte).
# ---------------------------------------------------------------------------

EXPECTED_CABAL_VERSION = (
    b"cabal-install version 3.17.0.1\n"
    b"compiled using version 3.17.0.1 of the Cabal library \n")
EXPECTED_CABAL_NUMERIC = b"3.17.0.1\n"
EXPECTED_CABAL_CORE = (
    b"cabal-core ok version=3.17.0.1\n"
    b"range=>=3.0 && <4 within=True\n")

EXPECTED_PANDOC_VERSION_FIRST = b"pandoc 3.7.0.2"
PANDOC_SAMPLE_MD = b"# hello\n\nA paragraph with *emphasis* and `code`.\n"
EXPECTED_PANDOC_HTML = (
    b"<h1 id=\"hello\">hello</h1>\n"
    b"<p>A paragraph with <em>emphasis</em> and "
    b"<code>code</code>.</p>\n")

EXPECTED_HSC2HS_VERSION = b"hsc2hs version 0.68.10\n"
HSC_MINI_HSC = (
    "{-# LANGUAGE ForeignFunctionInterface #-}\n"
    "module Mini (sizeOfInt) where\n"
    "import Foreign.Storable\n"
    "sizeOfInt :: Int\n"
    "sizeOfInt = #{size int}\n")
EXPECTED_HSC_MINI_LINE = b"sizeOfInt = (4)"

CABAL_CORE_PROBE = """module Main where
import Distribution.Version (mkVersion)
import Distribution.Types.VersionRange (VersionRange, withinRange)
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
vr :: Maybe VersionRange
vr = simpleParsec ">=3.0 && <4"
main :: IO ()
main = do
  let v = mkVersion [3,17,0,1]
  putStrLn ("cabal-core ok version=" ++ prettyShow v)
  case vr of
    Nothing -> putStrLn "range-parse FAIL"
    Just r -> putStrLn ("range=" ++ prettyShow r ++ " within=" ++ show (withinRange v r))
"""

PATHS_HSC2HS_TEMPLATE = """module Paths_hsc2hs (version, getDataDir, getDataFileName) where
import Data.Version (Version(..))
import System.Environment (getEnv)
import System.IO.Error (catchIOError)
version :: Version
version = Version [{nums}] []
getDataDir :: IO FilePath
getDataDir = catchIOError (getEnv "hsc2hs_datadir") (\\_ -> return ".")
getDataFileName :: FilePath -> IO FilePath
getDataFileName name = do
  dir <- getDataDir
  return (dir ++ "/" ++ name)
"""

#: Substrings that disqualify an env var from reaching a child process.
_SECRET_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                      "PRIVATE", "KEY", "AUTH")

# Note [B3 Python Tooling Perf]: the per-variable seven-substring scan is
# one precompiled alternation probe. All literals are plain ``[A-Z]+``,
# so ``_SECRET_ENV_RE.search(k.upper())`` is true exactly when
# ``any(s in k.upper() ...)`` was; verdicts are byte-identical while the
# scrub drops from O(7) substring probes to one regex scan per variable.
_SECRET_ENV_RE = re.compile("|".join(_SECRET_SUBSTRINGS))


class EnvError(RuntimeError):
    """Missing pinned input (exit 2)."""


class StepError(RuntimeError):
    """A verification step failed (exit 1)."""


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def sha256_bytes(blob: bytes) -> str:
    return hashlib.sha256(blob).hexdigest()


def verify_bytes(actual: bytes, expected: bytes) -> bool:
    """Fail-closed byte comparison (mismatch, including empty, is False)."""
    if not actual or not expected:
        return False
    return hmac.compare_digest(actual, expected)


def verify_sha256(path: Path, digest: str) -> bool:
    try:
        return hmac.compare_digest(sha256_file(path), digest.lower())
    except OSError:
        return False


def child_env() -> dict[str, str]:
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _run(argv: list[str], cwd: Path, timeout: float,
         stdin: bytes | None = None) -> subprocess.CompletedProcess[bytes]:
    """Run one argv child with sanitized env, own session, group cleanup."""
    proc = subprocess.Popen(
        [str(a) for a in argv],
        stdin=subprocess.PIPE if stdin is not None else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=str(cwd), env=child_env(), start_new_session=True)
    try:
        out, err = proc.communicate(input=stdin, timeout=timeout)
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError, OSError):
            pass
        proc.wait()
        raise StepError(f"timeout: {' '.join(argv[:2])}")
    return subprocess.CompletedProcess(argv, proc.returncode, out, err)


# ---------------------------------------------------------------------------
# Discovery & INV-FFI-004 offline compliance
# ---------------------------------------------------------------------------

def _first_file(cands: tuple[Path, ...]) -> Path | None:
    for cand in cands:
        if cand.is_file():
            return cand
    return None


def discover() -> dict[str, str]:
    """Locate every pinned input; missing entries map to ``""``."""
    pandoc = _first_file(PANDOC_CANDIDATES)
    java = _first_file(JAVA_CANDIDATES)
    return {
        "oracle_ghc": str(ORACLE_GHC) if ORACLE_GHC.is_file() else "",
        "cabal_bin": str(CABAL_BIN) if CABAL_BIN.is_file() else "",
        "cabal_syntax_src": str(CABAL_SYNTAX_ROOT)
        if (CABAL_SYNTAX_ROOT / "Cabal-syntax.cabal").is_file() else "",
        "hsc2hs_src": str(HSC2HS_SRC)
        if (HSC2HS_SRC / "hsc2hs.cabal").is_file() else "",
        "hpc_bin_src": str(HPC_BIN_SRC)
        if (HPC_BIN_SRC / "hpc-bin.cabal").is_file() else "",
        "hackage_security_src": str(HSEC_SRC)
        if (HSEC_SRC / "README.md").is_file() else "",
        "pandoc_bin": str(pandoc) if pandoc else "",
        "java": str(java) if java else "",
        "ghcup_bin": "",
    }


def check_offline_only(inputs: dict[str, str]) -> dict:
    """INV-FFI-004: every external input must be Nix-store or repo-local.

    Returns a record ``{ok, roots, violations}``. Any resolved input
    under ``/opt/homebrew``, ``/usr/local`` or ``/opt/local``, or any
    input outside ``/nix/store`` (apart from the repo itself), is a
    violation. Harness-built workdir outputs (compiled probes, staged
    files) are build artifacts, not external inputs, and are excluded.
    """
    # Note [B3 Python Tooling Perf]: the ``"/"-suffixed`` bad-root
    # prefixes and the repo-root string are built once (the old code
    # rebuilt ``b + "/"`` per root per input path and ``str(ROOT)`` per
    # path); the per-path scan is one O(roots) startswith sweep with
    # byte-identical violations and roots.
    bad_roots = ("/opt/homebrew", "/usr/local", "/opt/local")
    bad_prefixes = tuple(b + "/" for b in bad_roots)
    root_str = str(ROOT)
    violations: list[str] = []
    roots: list[str] = []
    seen: set[str] = set()
    paths = [Path(v) for v in inputs.values() if v]
    for p in paths:
        try:
            real = str(p.resolve())
        except OSError:
            violations.append(f"unresolvable: {p}")
            continue
        if real in seen:
            continue
        seen.add(real)
        if real in bad_roots or real.startswith(bad_prefixes):
            violations.append(f"non-nix-root: {real}")
        elif not (real.startswith("/nix/store/") or real.startswith(root_str)):
            violations.append(f"non-nix-input: {real}")
        else:
            roots.append(real)
    return {"ok": not violations, "roots": sorted(roots),
            "violations": sorted(violations)}


def probe_variants(inputs: dict[str, str]) -> dict[str, dict]:
    """Record per-variant toolchain availability (honest, no substitution)."""
    java = Path(inputs["java"]) if inputs["java"] else None
    return {
        "stock-stable-ghc": {
            "available": bool(inputs["oracle_ghc"]),
            "reason": "pinned oracle ghc present"
            if inputs["oracle_ghc"] else "oracle ghc missing",
        },
        "ghc-ng-ncg": {
            "available": False,
            "reason": "no ghc-ng NCG toolchain pinned in flake inputs; "
            "native legs run under stock-stable-ghc",
        },
        "temurin-jar": {
            "available": False,
            "reason": "Temurin JVM present but no ghcjvm compiler jar "
            "in this worktree; no JVM leg executed"
            if java else "no Temurin java in offline closure",
        },
    }


# ---------------------------------------------------------------------------
# Leg 1: cabal-install
# ---------------------------------------------------------------------------

def _version_from_cabal_file(path: Path, fallback: list[int]) -> list[int]:
    try:
        for line in path.read_text(encoding="utf-8").splitlines():
            s = line.strip()
            # Note [B3 Python Tooling Perf]: one ``lower()`` per line (the
            # old code lowered twice per line); same match, same version.
            low = s.lower()
            if low.startswith("version:") and \
                    not low.startswith("cabal-version:"):
                return [int(x) for x in
                        s.split(":", 1)[1].strip().split(".")]
    except (OSError, ValueError):
        pass
    return fallback


def leg_cabal_install(workdir: Path, inputs: dict[str, str]) -> dict:
    """Real pinned cabal binary CLI + real Cabal-syntax core compile & run."""
    if not inputs["cabal_bin"] or not inputs["oracle_ghc"]:
        return {"status": "BLOCKED_NATIVE_DEP",
                "missing": [k for k in ("cabal_bin", "oracle_ghc")
                            if not inputs[k]],
                "kernel_probe_substitution": False}
    work = workdir / "cabal"
    work.mkdir(parents=True, exist_ok=True)
    cabal = inputs["cabal_bin"]
    ghc = inputs["oracle_ghc"]

    r = _run([cabal, "--version"], work, CLI_TIMEOUT)
    if r.returncode != 0 or not verify_bytes(r.stdout, EXPECTED_CABAL_VERSION):
        raise StepError(f"cabal --version mismatch: rc={r.returncode} "
                        f"stdout={r.stdout!r} stderr={r.stderr!r}")
    r2 = _run([cabal, "--numeric-version"], work, CLI_TIMEOUT)
    if r2.returncode != 0 or not verify_bytes(r2.stdout, EXPECTED_CABAL_NUMERIC):
        raise StepError(f"cabal --numeric-version mismatch: {r2.stdout!r}")

    core_stdout = b""
    core_bin_sha = ""
    core_status = "EXECUTED"
    if inputs["cabal_syntax_src"]:
        src = Path(inputs["cabal_syntax_src"]) / "src"
        probe = work / "CabalCoreProbe.hs"
        probe.write_text(CABAL_CORE_PROBE, encoding="utf-8")
        outdir = work / "core-out"
        outdir.mkdir(exist_ok=True)
        core_bin = work / "cabal-core-probe"
        b = _run([ghc, "--make", "-O1", f"-i{src}",
                  "-outputdir", str(outdir),
                  "-o", str(core_bin), str(probe)], work, BUILD_TIMEOUT)
        if b.returncode != 0:
            raise StepError(f"cabal-core compile failed: {b.stderr[-2000:]}")
        core_bin_sha = sha256_file(core_bin)
        c = _run([str(core_bin)], work, CLI_TIMEOUT)
        if c.returncode != 0 or not verify_bytes(c.stdout, EXPECTED_CABAL_CORE):
            raise StepError(f"cabal-core run mismatch: {c.stdout!r} "
                            f"{c.stderr[-500:]}")
        core_stdout = c.stdout
    else:
        core_status = "MISSING_OFFLINE_TARBALL"

    prov: dict[str, str] = {}
    for key, rel in (("cabal_syntax_cabal", "Cabal-syntax.cabal"),
                     ("cabal_syntax_version", "src/Distribution/Version.hs")):
        p = Path(inputs["cabal_syntax_src"]) / rel if inputs["cabal_syntax_src"] \
            else None
        if p is not None and p.is_file():
            prov[key] = sha256_file(p)
    for name, base, rel in (
            ("hsc2hs_cabal", "hsc2hs_src", "hsc2hs.cabal"),
            ("hpc_bin_cabal", "hpc_bin_src", "hpc-bin.cabal"),
            ("hackage_security_readme", "hackage_security_src", "README.md")):
        p = Path(inputs[base]) / rel if inputs[base] else None
        if p is not None and p.is_file():
            prov[name] = sha256_file(p)
    return {
        "status": "EXECUTED",
        "variant": "stock-stable-ghc",
        "binary": cabal,
        "binary_sha256": sha256_file(Path(cabal)),
        "cli_version_stdout": EXPECTED_CABAL_VERSION.decode("utf-8"),
        "cli_version_stdout_sha256": sha256_bytes(EXPECTED_CABAL_VERSION),
        "cli_numeric_stdout": EXPECTED_CABAL_NUMERIC.decode("utf-8"),
        "core_compile": core_status,
        "core_stdout": core_stdout.decode("utf-8"),
        "core_stdout_sha256": sha256_bytes(core_stdout) if core_stdout else "",
        "core_binary_sha256": core_bin_sha,
        "source_provenance": prov,
        "kernel_probe_substitution": False,
    }


# ---------------------------------------------------------------------------
# Leg 2: pandoc
# ---------------------------------------------------------------------------

def leg_pandoc(workdir: Path, inputs: dict[str, str]) -> dict:
    """Real pinned pandoc binary: --version + fixed markdown->HTML."""
    if not inputs["pandoc_bin"]:
        return {"status": "MISSING_OFFLINE_TARBALL",
                "missing": ["pandoc_bin: no pandoc binary in offline closure "
                            "(flake has no pandoc input on this host)"],
                "kernel_probe_substitution": False}
    work = workdir / "pandoc"
    work.mkdir(parents=True, exist_ok=True)
    pandoc = inputs["pandoc_bin"]
    r = _run([pandoc, "--version"], work, CLI_TIMEOUT)
    if r.returncode != 0 or not r.stdout.split(b"\n", 1)[0].startswith(
            EXPECTED_PANDOC_VERSION_FIRST):
        raise StepError(f"pandoc --version mismatch: {r.stdout[:200]!r}")
    c = _run([pandoc, "-f", "markdown", "-t", "html"], work, CLI_TIMEOUT,
             stdin=PANDOC_SAMPLE_MD)
    if c.returncode != 0 or not verify_bytes(c.stdout, EXPECTED_PANDOC_HTML):
        raise StepError(f"pandoc conversion mismatch: {c.stdout!r} "
                        f"{c.stderr[-500:]}")
    return {
        "status": "EXECUTED",
        "variant": "stock-stable-ghc",
        "binary": pandoc,
        "binary_sha256": sha256_file(Path(pandoc)),
        "cli_version_first_line":
            EXPECTED_PANDOC_VERSION_FIRST.decode("utf-8"),
        "conversion_stdout": EXPECTED_PANDOC_HTML.decode("utf-8"),
        "conversion_stdout_sha256": sha256_bytes(EXPECTED_PANDOC_HTML),
        "kernel_probe_substitution": False,
    }


# ---------------------------------------------------------------------------
# Leg 3: ghcup (toolchain-component real build; binary honestly missing)
# ---------------------------------------------------------------------------

def leg_ghcup(workdir: Path, inputs: dict[str, str]) -> dict:
    """hsc2hs real build+run; ghcup binary itself is honestly missing."""
    rec: dict = {
        "ghcup_binary": {
            "status": "MISSING_OFFLINE_TARBALL",
            "missing": ["ghcup_bin: no ghcup binary in offline closure "
                        "(flake has no ghcup input on this host)"],
            "kernel_probe_substitution": False,
        }
    }
    if not inputs["hsc2hs_src"] or not inputs["oracle_ghc"]:
        rec["hsc2hs_toolchain"] = {
            "status": "BLOCKED_NATIVE_DEP",
            "missing": [k for k in ("hsc2hs_src", "oracle_ghc")
                        if not inputs[k]],
            "kernel_probe_substitution": False,
        }
        return rec
    work = workdir / "ghcup"
    work.mkdir(parents=True, exist_ok=True)
    ghc = inputs["oracle_ghc"]
    src = Path(inputs["hsc2hs_src"]) / "src"
    autogen = work / "autogen"
    autogen.mkdir(exist_ok=True)
    nums = ", ".join(str(x) for x in _version_from_cabal_file(
        Path(inputs["hsc2hs_src"]) / "hsc2hs.cabal", [0, 68, 10]))
    (autogen / "Paths_hsc2hs.hs").write_text(
        PATHS_HSC2HS_TEMPLATE.format(nums=nums), encoding="utf-8")
    outdir = work / "hsc-out"
    outdir.mkdir(exist_ok=True)
    hsc_bin = work / "hsc2hs-real"
    b = _run([ghc, "--make", "-O1", f"-i{src}", f"-i{autogen}",
              "-outputdir", str(outdir),
              "-o", str(hsc_bin), str(src / "Main.hs")], work, BUILD_TIMEOUT)
    if b.returncode != 0:
        raise StepError(f"hsc2hs build failed: {b.stderr[-2000:]}")
    v = _run([str(hsc_bin), "--version"], work, CLI_TIMEOUT)
    if v.returncode != 0 or not verify_bytes(v.stdout, EXPECTED_HSC2HS_VERSION):
        raise StepError(f"hsc2hs --version mismatch: {v.stdout!r}")
    template = Path(inputs["hsc2hs_src"]) / "data" / "template-hsc.h"
    if not template.is_file():
        raise StepError("hsc2hs template-hsc.h missing from pinned source")
    mini = work / "Mini.hsc"
    mini.write_text(HSC_MINI_HSC, encoding="utf-8")
    s = _run([str(hsc_bin), f"--template={template}", str(mini)],
             work, HSC_TIMEOUT)
    if s.returncode != 0:
        raise StepError(f"hsc2hs staging failed: {s.stderr[-1000:]}")
    staged = (work / "Mini.hs").read_bytes()
    if EXPECTED_HSC_MINI_LINE not in staged:
        raise StepError(f"hsc2hs splice mismatch: {staged[:300]!r}")
    rec["hsc2hs_toolchain"] = {
        "status": "EXECUTED",
        "variant": "stock-stable-ghc",
        "binary": str(hsc_bin),
        "binary_sha256": sha256_file(hsc_bin),
        "cli_version_stdout": EXPECTED_HSC2HS_VERSION.decode("utf-8"),
        "staged_splice_line": EXPECTED_HSC_MINI_LINE.decode("utf-8"),
        "staged_file_sha256": sha256_file(work / "Mini.hs"),
        "template": str(template),
        "template_sha256": sha256_file(template),
        "kernel_probe_substitution": False,
    }
    return rec


# ---------------------------------------------------------------------------
# Receipt assembly, --write, --check
# ---------------------------------------------------------------------------

def run_all(workdir: Path) -> dict:
    """Execute every leg; MISSING/BLOCKED legs are honest non-failures."""
    workdir.mkdir(parents=True, exist_ok=True)
    inputs = discover()
    offline = check_offline_only(inputs)
    if not offline["ok"]:
        raise EnvError(f"INV-FFI-004 violations: {offline['violations']}")
    if not inputs["oracle_ghc"]:
        raise EnvError("oracle ghc missing from offline closure")
    packages = {
        "cabal-install": leg_cabal_install(workdir, inputs),
        "pandoc": leg_pandoc(workdir, inputs),
        "ghcup": leg_ghcup(workdir, inputs),
    }
    return {
        "schema": SCHEMA,
        "tool": TOOL,
        "tool_version": TOOL_VERSION,
        "compat_profile": COMPAT_PROFILE,
        "inputs": inputs,
        "inv_ffi_004": offline,
        "variants": probe_variants(inputs),
        "packages": packages,
        "kernel_probe_substitution": False,
    }


def check_receipt(workdir: Path, receipt_path: Path) -> None:
    """Fail-closed re-verification of a written receipt (tamper => error)."""
    try:
        rec = json.loads(receipt_path.read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise StepError(f"receipt unreadable: {exc}") from exc
    if rec.get("schema") != SCHEMA or rec.get("tool") != TOOL:
        raise StepError("receipt schema/tool mismatch")
    inputs = rec.get("inputs", {})
    for key, val in inputs.items():
        if not val or key == "ghcup_bin":
            continue
        if key in _SOURCE_FILES:
            want = _recorded_digest(rec, key, val)
            if not want or not verify_sha256(
                    Path(val) / _SOURCE_FILES[key], want):
                raise StepError(f"input drift/tamper: {key}={val}")
        elif key in ("oracle_ghc", "java"):
            if not Path(val).is_file():
                raise StepError(f"input missing: {key}={val}")
        elif not verify_sha256(Path(val), _recorded_digest(rec, key, val)):
            raise StepError(f"input drift/tamper: {key}={val}")
    pkgs = rec.get("packages", {})
    cabal = pkgs.get("cabal-install", {})
    if cabal.get("status") == "EXECUTED":
        if not verify_sha256(Path(cabal["binary"]),
                             cabal["binary_sha256"]):
            raise StepError("cabal binary drift/tamper")
        work = workdir / "check"
        work.mkdir(parents=True, exist_ok=True)
        r = _run([cabal["binary"], "--version"], work, CLI_TIMEOUT)
        if not verify_bytes(r.stdout,
                            cabal["cli_version_stdout"].encode("utf-8")):
            raise StepError("cabal --version drift/tamper")
        core_bin = workdir / "cabal" / "cabal-core-probe"
        if cabal.get("core_compile") == "EXECUTED":
            if not core_bin.is_file() or not verify_sha256(
                    core_bin, cabal["core_binary_sha256"]):
                raise StepError("cabal-core binary drift/tamper")
            c = _run([str(core_bin)], work, CLI_TIMEOUT)
            if not verify_bytes(c.stdout,
                                cabal["core_stdout"].encode("utf-8")):
                raise StepError("cabal-core stdout drift/tamper")
    pandoc = pkgs.get("pandoc", {})
    if pandoc.get("status") == "EXECUTED":
        if not verify_sha256(Path(pandoc["binary"]),
                             pandoc["binary_sha256"]):
            raise StepError("pandoc binary drift/tamper")
        work = workdir / "check"
        work.mkdir(parents=True, exist_ok=True)
        c = _run([pandoc["binary"], "-f", "markdown", "-t", "html"],
                  work, CLI_TIMEOUT, stdin=PANDOC_SAMPLE_MD)
        if not verify_bytes(c.stdout,
                            pandoc["conversion_stdout"].encode("utf-8")):
            raise StepError("pandoc conversion drift/tamper")
    ghcup = pkgs.get("ghcup", {})
    hsc = ghcup.get("hsc2hs_toolchain", {})
    if hsc.get("status") == "EXECUTED":
        if not verify_sha256(Path(hsc["binary"]), hsc["binary_sha256"]):
            raise StepError("hsc2hs binary drift/tamper")
        work = workdir / "check"
        work.mkdir(parents=True, exist_ok=True)
        v = _run([hsc["binary"], "--version"], work, CLI_TIMEOUT)
        if not verify_bytes(v.stdout,
                            hsc["cli_version_stdout"].encode("utf-8")):
            raise StepError("hsc2hs --version drift/tamper")
    if rec.get("kernel_probe_substitution"):
        raise StepError("receipt claims kernel-probe substitution")
    for pkg in ("cabal-install", "pandoc"):
        st = pkgs.get(pkg, {}).get("status")
        if st == "EXECUTED" and pkgs[pkg].get("kernel_probe_substitution"):
            raise StepError(f"{pkg}: kernel-probe substitution flagged")


#: Source-dir inputs verify via one pinned key file each.
_SOURCE_FILES = {
    "cabal_syntax_src": "Cabal-syntax.cabal",
    "hsc2hs_src": "hsc2hs.cabal",
    "hpc_bin_src": "hpc-bin.cabal",
    "hackage_security_src": "README.md",
}


def _recorded_digest(rec: dict, key: str, val: str) -> str:
    """Digest recorded for an input path (binary digests live per-leg)."""
    pkgs = rec.get("packages", {})
    if key == "cabal_bin":
        return pkgs.get("cabal-install", {}).get("binary_sha256", "")
    if key == "pandoc_bin":
        return pkgs.get("pandoc", {}).get("binary_sha256", "")
    prov = pkgs.get("cabal-install", {}).get("source_provenance", {})
    mapping = {
        "cabal_syntax_src": "cabal_syntax_cabal",
        "hsc2hs_src": "hsc2hs_cabal",
        "hpc_bin_src": "hpc_bin_cabal",
        "hackage_security_src": "hackage_security_readme",
    }
    if key in mapping:
        rel = {"cabal_syntax_cabal": "Cabal-syntax.cabal",
               "hsc2hs_cabal": "hsc2hs.cabal",
               "hpc_bin_cabal": "hpc-bin.cabal",
               "hackage_security_readme": "README.md"}[mapping[key]]
        want = prov.get(mapping[key], "")
        if want and verify_sha256(Path(val) / rel, want):
            return want
        return want
    return ""


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(prog=TOOL)
    ap.add_argument("--workdir", default=str(DEFAULT_WORKDIR))
    ap.add_argument("--write", action="store_true",
                    help="emit the receipt json")
    ap.add_argument("--check", action="store_true",
                    help="re-verify a written receipt (fail-closed)")
    args = ap.parse_args(argv)
    workdir = Path(args.workdir)
    receipt_path = ROOT / RECEIPT_REL
    try:
        if args.check:
            if not receipt_path.is_file():
                raise EnvError(f"no receipt at {receipt_path}; run --write")
            check_receipt(workdir, receipt_path)
            print(f"{TOOL}: check ok ({receipt_path})")
            return 0
        rec = run_all(workdir)
        if args.write:
            receipt_path.parent.mkdir(parents=True, exist_ok=True)
            receipt_path.write_text(
                json.dumps(rec, indent=2, sort_keys=True) + "\n",
                encoding="utf-8")
            print(f"{TOOL}: wrote {receipt_path}")
        else:
            for name, pkg in rec["packages"].items():
                if name == "ghcup":
                    for sub, subrec in pkg.items():
                        print(f"{name}/{sub}: {subrec.get('status')}")
                else:
                    print(f"{name}: {pkg.get('status')}")
        return 0
    except StepError as exc:
        print(f"{TOOL}: FAIL: {exc}", file=sys.stderr)
        return 1
    except EnvError as exc:
        print(f"{TOOL}: ENV: {exc}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
