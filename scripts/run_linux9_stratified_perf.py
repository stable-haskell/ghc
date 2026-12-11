#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Full-matrix stratified Linux perf runner for ``x86_64-linux-9`` (Wave 257).

Sweeps the full variant matrix (``stock``, ``ghc-ng-ncg``,
``ghc-ng-llvm``, ``temurin-jar``, ``graal-jar``) across stratified
benchmark tiers (``tier1`` smoke, ``tier2`` real, ``tier3``
spectral/shootout) on the ``x86_64-linux`` canonical platform.

INV-TEST-004 same-source provenance is structural, not asserted:
every cell compiles the EXACT SAME canonical ``.hs`` bytes on both
sides (verified by SHA-256 via
``run_canonical_multibackend.check_source_pairing``), asserts
byte-identical stdout on two distinct seeds (``verify_seeded_canary``,
which additionally refuses constant stdout as prebaked-output
cheating), pins per-side stdout SHA-256 digests plus the two canary
seeds on every executed cell, and records both timings plus a ratio.
Hand-emitted benchmark kernels are prohibited: any program a variant
cannot build is recorded honestly as ``unsupported-canonical-gap`` --
never substituted, never paired across mismatched denominators.

A pinned ``--libdir`` is forwarded cleanly to
``canonical-multibackend-compile`` (appended as ``--libdir <dir>``
when the jar-compile hook names that binary, or substituted into a
``{libdir}`` hook placeholder); the default omits the flag so the
compiler uses its own pinned matching GHC libdir (INV-COMP-001).
Other jar hooks never receive surprise flags.

Platform is normalized with ``ingest_wave_results.normalize_platform``
from ``--platform`` (default: derived from ``--host`` or the local
machine, so ``--host x86_64-linux-9`` lands on ``x86_64-linux``
seamlessly); running anywhere else requires
``--allow-foreign-platform`` and is recorded honestly in the receipt.
This script never touches ``perf-history.json`` or any
``*-summary.json``; it writes one NEW receipt file (``--out``).
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import json
import math
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

DRIVER_DIR = Path(__file__).resolve().parent
if str(DRIVER_DIR) not in sys.path:
    sys.path.insert(0, str(DRIVER_DIR))

import compiler_variants as cv  # noqa: E402
import run_canonical_multibackend as cmb  # noqa: E402
import ingest_wave_results as ingest  # noqa: E402

RECEIPT_SCHEMA = "ghcjvm-linux9-stratified-perf-receipt-v1"
CANONICAL_PLATFORM = "x86_64-linux"

# Full stratified matrix (Wave 254, Item 4): every variant sweeps
# every tier; backends that cannot lower a construct yet report an
# honest per-cell gap instead of skipping the tier. Spellings and
# order come from the canonical registry (``compiler_variants`` /
# COMPILER-VARIANTS.md) -- never ad-hoc variant strings.
_MATRIX_SUPPORTED = frozenset(
    ("stock", "ghc-ng-ncg", "ghc-ng-llvm", "temurin-jar", "graal-jar"))
MATRIX_VARIANTS = tuple(k for k in cv.VARIANT_ORDER
                        if k in _MATRIX_SUPPORTED)
if set(MATRIX_VARIANTS) != _MATRIX_SUPPORTED:  # registry drift, fail fast
    raise ValueError(f"canonical registry lost matrix variants: "
                     f"{sorted(_MATRIX_SUPPORTED - set(MATRIX_VARIANTS))}")

# Stratified tiers mirror the canonical campaign tiers: tier1 is the
# fast smoke set, tier2 the real set, tier3 spectral + shootout.
STRATIFIED_TIERS = ("tier1", "tier2", "tier3")

# Native GHC variants compile the canonical .hs directly; jar
# variants need the JVM build chain (hook below) or report an
# honest gap when it is absent.
_GHC_NATIVE_VARIANTS = ("stock", "stock-stable-ghc", "ghc-ng-ncg",
                        "ghc-ng-llvm", "temurin-ncg", "temurin-llvm")
_LLVM_VARIANTS = ("ghc-ng-llvm", "temurin-llvm")

_VARIANT_BACKEND_FLAGS: dict[str, tuple[str, ...]] = {
    "stock": (),
    "stock-stable-ghc": (),
    "ghc-ng-ncg": ("-fasm",),
    "ghc-ng-llvm": ("-fllvm",),
    "temurin-ncg": ("-fasm",),
    "temurin-llvm": ("-fllvm",),
}

# Every exact key in COMPILER-VARIANTS.md (registry order). Aliases
# (``jvm``, ``temurin``, ``graal``, ``hotspot``, ``ghc-ng``, source-tree
# names, case/whitespace variants) are NEVER normalized into keys.
CANONICAL_VARIANTS: tuple[str, ...] = cv.VARIANT_ORDER


def require_canonical_variant(variant: str) -> str:
    """Return *variant* iff it is an exact canonical registry key."""
    if not isinstance(variant, str) or variant not in CANONICAL_VARIANTS:
        raise ValueError(
            f"unknown variant {variant!r}: want exact canonical "
            f"key (one of {', '.join(CANONICAL_VARIANTS)}); "
            "aliases are not accepted")
    return variant


def parse_variants(spec: str) -> list[str]:
    """Parse a comma-separated variant spec, failing closed.

    Rejects empty specs, empty segments, whitespace-padded segments,
    duplicates, and any non-canonical alias (no silent dropping).
    """
    if not isinstance(spec, str) or not spec:
        raise ValueError(f"empty variant spec: {spec!r}")
    parts = spec.split(",")
    if any(not p or p != p.strip() for p in parts):
        raise ValueError(f"malformed variant spec {spec!r}: empty or "
                         "whitespace-padded segment")
    if len(set(parts)) != len(parts):
        raise ValueError(f"duplicate variant in spec {spec!r}")
    return [require_canonical_variant(p) for p in parts]

# Optional external jar-compile hook: argv template naming
# ``{src}`` and ``{out}``. Unset (the default) means jar variants
# honestly report ``unsupported-canonical-gap`` -- no silent stub.
# A ``{libdir}`` placeholder is substituted with the pinned
# ``--libdir`` when one is configured (dropped when it is not).
JAR_COMPILE_ENV = "LINUX9_JAR_COMPILE"

# Basename of the in-tree pipeline compiler: the only jar hook that
# ever receives an appended ``--libdir`` flag (INV-COMP-001 -- the
# default omits it so the binary uses its own pinned matching GHC
# libdir). Foreign hooks never get surprise flags.
CMC_BINARY = "canonical-multibackend-compile"

# Explicit canonical compiler override (``--compiler`` wins, then this
# env, then the in-tree ``.build/native-cli`` build, then PATH).
COMPILER_ENV = "LINUX9_COMPILER"

# Default GHC resolution when --ghc is omitted: the linux9 shim
# (/build/linux9-shims/ghc) and any GHC 9.14 binary win over an
# older ambient ``ghc`` (9.8.4 on linux9). Explicit --ghc /
# LINUX9_GHC still wins; ambient ``ghc`` is the last-resort fallback.
LINUX9_SHIMS_GHC = Path("/build/linux9-shims/ghc")
LINUX9_NATIVE_GHC = Path("/build/linux9-native-ghc/bin/ghc")
GHC_ENV = "LINUX9_GHC"
_GHC_914_NAMES = ("ghc-9.14.1", "ghc-9.14.2", "ghc-9.14")
REPO_ROOT = DRIVER_DIR.parent

# Real ghc-style JAR compiler (``.hs -> .jar``): ``--jar-compiler``
# wins, then this env, then in-tree install/native-cli builds, then
# PATH. Set-but-unresolvable fails closed (ValueError -> exit 2).
JAR_COMPILER_ENV = "LINUX9_JAR_COMPILER"
JAR_COMPILER_BINARY = "jvm-unknown-java25-ghc"

# In-tree JAR driver locations, in precedence order (relative to the
# repo root): installed prefix first, then the native-cli builds.
JAR_COMPILER_CANDIDATES = (
    Path(".build") / "install" / "bin" / JAR_COMPILER_BINARY,
    Path(".build") / "native-cli" / "bin" / JAR_COMPILER_BINARY,
    Path(".build") / "native-cli" / "bin" / (JAR_COMPILER_BINARY
                                             + "-native"),
)

# Targets ``canonical-multibackend-compile`` actually supports. It
# has NO ``jvm`` target (job-1710 emitted 78 spurious ``unknown
# --target: jvm`` compile errors by invoking it for jar variants);
# it must never be fed to a jar cell. Kept for honest diagnostics.
CANONICAL_MULTIBACKEND_TARGETS = ("clr", "wasmgc", "llvm-pb")

_FORBIDDEN_OUT = ("perf-history.json",)


def assess_quiet_host(loadavg: tuple[float, ...], cpu_count: int,
                      max_load_per_core: float = 1.0) -> dict:
    """Pure quiet-host verdict: 1m load per core vs a strict threshold.

    Raises ``ValueError`` on any invalid input (no/non-finite/negative
    load, ``cpu_count < 1``, threshold ``<= 0``) so a bogus check can
    never silently read as quiet.
    """
    if not isinstance(cpu_count, int) or isinstance(cpu_count, bool) \
            or cpu_count < 1:
        raise ValueError(f"cpu_count must be >= 1: {cpu_count!r}")
    if not (isinstance(max_load_per_core, (int, float))
            and not isinstance(max_load_per_core, bool)
            and math.isfinite(max_load_per_core) and max_load_per_core > 0):
        raise ValueError(f"max_load_per_core must be > 0 finite: "
                         f"{max_load_per_core!r}")
    loads = tuple(loadavg)
    if not loads or any(not isinstance(v, (int, float))
                        or isinstance(v, bool) or not math.isfinite(v)
                        or v < 0 for v in loads):
        raise ValueError(f"loadavg must be non-empty finite >= 0: {loads!r}")
    per_core = float(loads[0]) / cpu_count
    return {"loadavg_1m": float(loads[0]), "cpu_count": cpu_count,
            "load_per_core": per_core,
            "max_load_per_core": float(max_load_per_core),
            "quiet": per_core <= float(max_load_per_core)}


def quiet_host_snapshot(max_load_per_core: float = 1.0) -> dict:
    """Live quiet-host snapshot (``os.getloadavg`` / ``/proc/loadavg``)."""
    cpu_count = os.cpu_count() or 1
    loads: tuple[float, ...]
    getloadavg = getattr(os, "getloadavg", None)
    if getloadavg is not None:
        loads = tuple(float(v) for v in getloadavg())
    else:
        text = Path("/proc/loadavg").read_text(encoding="utf-8")
        loads = tuple(float(tok) for tok in text.split()[:3])
    return assess_quiet_host(loads, cpu_count, max_load_per_core)


def variant_kind(variant: str) -> str:
    """``"ghc-native"``, ``"jar"``, or ``"unsupported"``.

    Raises ``ValueError`` on any non-canonical alias. Canonical but
    not executable here (``ghc-ng-wasmgc``/``ghc-ng-clr``) yields
    ``"unsupported"`` so cells gap honestly instead of raising.
    """
    require_canonical_variant(variant)
    if variant in _GHC_NATIVE_VARIANTS:
        return "ghc-native"
    if variant in ("temurin-jar", "graal-jar"):
        return "jar"
    return "unsupported"


def plan_matrix(variants: list[str], tiers: list[str]) -> list[dict[str, str]]:
    """Full cross product of variants x tiers (stratified matrix)."""
    for variant in variants:
        require_canonical_variant(variant)
    if len(set(variants)) != len(variants):
        raise ValueError(f"duplicate variant in matrix: {variants!r}")
    for tier in tiers:
        if tier not in STRATIFIED_TIERS:
            raise ValueError(
                f"unknown tier {tier!r}: want one of "
                f"{', '.join(STRATIFIED_TIERS)}")
    if not variants or not tiers:
        raise ValueError("stratified matrix needs >=1 variant and >=1 tier")
    return [{"variant": v, "tier": t} for v in variants for t in tiers]


def verify_same_source(native_src: Path, target_src: Path) -> str:
    """SHA-256 of the canonical bytes, or raise on any divergence.

    Both paths must name the same digest: the runner always passes
    the identical file twice, so any mismatch is a harness bug or
    tampering (INV-TEST-003/004 fail-closed).
    """
    native_hash = cmb.sha256_file(native_src)
    target_hash = cmb.sha256_file(target_src)
    cmb.check_source_pairing(native_hash, target_hash)
    committed = cmb.sha256_file(native_src)
    cmb.check_source_pairing(committed, native_hash)
    return native_hash


def _tool_version(argv: list[str], timeout: int) -> str:
    try:
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return "unavailable"
    line = (proc.stdout or "").strip().splitlines()
    return line[0].strip() if proc.returncode == 0 and line else "unavailable"


def _llvm_assembler_override(variant: str, ghc: str,
                             libdir: str | None) -> list[str]:
    """Return ``-pgmlas <cc>`` when GHC settings still pin ``llvm-as``.

    job-1714 on x86_64-linux-9 showed GHC 9.14 -fllvm passing clang/gcc
    flags (-fPIC -x assembler -c) to settings['LLVM llvm-as command'];
    when settings records bare 'llvm-as' (no clang), gcc assembles it.
    """
    if variant not in _LLVM_VARIANTS:
        return []
    effective = _ghc_libdir(ghc, libdir)
    if effective is None:
        return []
    settings_path = Path(effective) / "settings"
    try:
        text = settings_path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []
    if '("LLVM llvm-as command","llvm-as")' not in text and \
       '("LLVM llvm-as command", "llvm-as")' not in text:
        return []
    for cc in ("clang", "gcc"):
        if shutil.which(cc) is not None:
            return ["-pgmlas", cc]
    return []


def resolve_ghc_native_cmd(variant: str, ghc: str, src: Path,
                           out: Path, *,
                           harness_dir: Path | None = None,
                           companions: list[Path] | None = None,
                           objdir: Path | None = None,
                           libdir: str | None = None) -> list[str]:
    """Compile argv for a GHC-native variant (baseline or backend).

    Canonical ``benchmarks/suite/**`` programs import
    ``BenchmarkHarness`` and may ship C companions: omitting
    ``-i<harness>`` / ``-i<bench>`` / the companions made EVERY real
    cell fail native compile (``paired=0`` with zero gaps -- the
    failure fired before the target leg). Mirrors
    ``run_canonical_multibackend``'s native leg exactly.
    """
    if variant_kind(variant) != "ghc-native":
        raise ValueError(
            f"variant {variant!r} is not a ghc-native variant; "
            "resolve_ghc_native_cmd accepts only exact native keys")
    argv = [ghc, "-O2", *_VARIANT_BACKEND_FLAGS[variant],
            *_llvm_assembler_override(variant, ghc, libdir), str(src)]
    argv += [str(p) for p in (companions or [])]
    if harness_dir is not None:
        argv.append("-i" + str(harness_dir))
    argv += ["-i" + str(src.parent), "-I" + str(src.parent)]
    if objdir is not None:
        objdir.mkdir(parents=True, exist_ok=True)
        argv += ["-odir", str(objdir), "-hidir", str(objdir)]
    argv += ["-o", str(out)]
    return argv


def is_harness_cell(cell: dict) -> bool:
    """True when the canonical source drives ``BenchmarkHarness``.

    Data-driven (source import), never benchmark-named: harness cells
    take the canonical ``--warmup/--iterations/--seed/--<param>`` argv
    plus a ``--metrics-out`` sidecar; standalone programs keep the
    legacy bare-seed argv.
    """
    try:
        text = Path(cell["source"]).read_text(encoding="utf-8",
                                               errors="replace")
    except OSError:
        return False
    return "BenchmarkHarness" in text


def git_head_commit(cwd: Path | str | None = None,
                    timeout: int = 10) -> str | None:
    """``git rev-parse HEAD`` in *cwd* (repo root by default).

    Returns the full hex SHA, or ``None`` when git is unavailable,
    the tree is not a repo, or HEAD is unborn -- callers must fail
    closed rather than stamp ``unknown`` (INV-TEST-004).
    """
    root = Path(cwd) if cwd is not None else REPO_ROOT
    try:
        proc = subprocess.run(["git", "-C", str(root), "rev-parse", "HEAD"],
                              capture_output=True, text=True, timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return None
    sha = (proc.stdout or "").strip()
    if proc.returncode != 0 or not re.fullmatch(r"[0-9a-f]{40,64}", sha):
        return None
    return sha


current_git_commit = git_head_commit


def git_dirty_paths(cwd: Path | str | None = None,
                    timeout: int = 10) -> list[str]:
    """Tracked-dirty paths in *cwd* (repo root by default).

    Mirrors ``entry_check_git_rev``: ``--untracked-files=no`` so
    untracked scratch/output never blocks a wave. Returns ``[]`` on
    a clean tree and when git/HEAD is unavailable (callers that
    must stamp a commit fail closed separately on ``None`` HEAD).
    """
    root = Path(cwd) if cwd is not None else REPO_ROOT
    try:
        proc = subprocess.run(
            ["git", "-C", str(root), "status", "--porcelain",
             "--untracked-files=no"],
            capture_output=True, text=True, timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return []
    if proc.returncode != 0:
        return []
    return [line[3:].strip() for line in (proc.stdout or "").splitlines()
            if len(line) > 3 and line[3:].strip()]


def resolve_java(explicit: str | None = None,
                 env: dict[str, str] | None = None) -> str:
    """Resolve the ``java`` launcher, honouring a Nix-store JAVA_HOME.

    Explicit ``--java`` wins verbatim. Otherwise a set ``JAVA_HOME``
    (e.g. ``/nix/store/<hash>-temurin-bin-25.0.3`` on remote perf
    hosts) must name an executable ``bin/java`` -- a broken explicit
    setting fails closed (``ValueError``) instead of silently
    falling back to an ambient JDK of the wrong major. Unset
    ``JAVA_HOME`` falls back to ``"java"`` on PATH.
    """
    if explicit:
        return explicit
    environ = os.environ if env is None else env
    java_home = environ.get("JAVA_HOME", "")
    if java_home:
        candidate = Path(java_home) / "bin" / "java"
        if candidate.is_file() and os.access(candidate, os.X_OK):
            return str(candidate)
        raise ValueError(
            f"JAVA_HOME={java_home!r} has no executable bin/java "
            "(set JAVA_HOME to a valid JDK, e.g. a Nix-store "
            "temurin/graalvm 25 tree, or unset it)")
    return "java"


def _ghc_version(ghc: str, timeout: int = 10) -> tuple[int, int]:
    """(major, minor) from ``ghc --version``; ``(0, 0)`` if unknown."""
    try:
        proc = subprocess.run([ghc, "--version"], capture_output=True,
                              text=True, timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return (0, 0)
    match = re.search(r"(\d+)\.(\d+)", proc.stdout or "")
    return (int(match[1]), int(match[2])) if match else (0, 0)


def discover_ghc(explicit: str | None = None, *,
                 candidates: tuple[Path | str, ...] | None = None) -> str:
    """Resolve the baseline GHC when ``--ghc`` is omitted.

    Precedence: explicit ``--ghc`` > ``LINUX9_GHC`` env >
    ``/build/linux9-shims/ghc`` (then ``/build/linux9-native-ghc``)
    > any ``ghc-9.14*`` on PATH or in ``~/.ghcup/bin`` > ambient
    ``ghc``. The shim/9.14 steps keep an old ambient GHC 9.8.4
    from silently becoming the INV-TEST-004 oracle denominator.
    """
    if explicit:
        return explicit
    env = os.environ.get(GHC_ENV)
    if env:
        return env
    pool = (LINUX9_SHIMS_GHC, LINUX9_NATIVE_GHC) \
        if candidates is None else candidates
    for cand in pool:
        path = Path(cand)
        if path.is_file() and os.access(path, os.X_OK):
            return str(path)
    for name in _GHC_914_NAMES:
        found = shutil.which(name)
        if found:
            return found
    for base in (Path(p) for p in
                 os.environ.get("PATH", "").split(os.pathsep) if p):
        try:
            hits = sorted((p for p in base.glob("ghc-9.14*")
                           if p.is_file() and os.access(p, os.X_OK)),
                          reverse=True)
        except OSError:
            continue
        if hits:
            return str(hits[0])
    ambient = shutil.which("ghc") or "ghc"
    if _ghc_version(ambient) >= (9, 14):
        return ambient
    ghcup = Path.home() / ".ghcup" / "bin"
    try:
        hits = sorted((p for p in ghcup.glob("ghc-9.14*")
                       if p.is_file() and os.access(p, os.X_OK)),
                      reverse=True)
    except OSError:
        hits = []
    return str(hits[0]) if hits else ambient


resolve_ghc = discover_ghc


def discover_compiler(explicit: str | None = None) -> str | None:
    """Resolve ``canonical-multibackend-compile`` or ``None``.

    Precedence: ``--compiler`` > ``LINUX9_COMPILER`` env > in-tree
    ``.build/native-cli/bin/`` build > PATH. A resolved-but-missing
    explicit path fails closed (``None`` with the path recorded by
    the caller is worse than silently falling through -- so an
    explicit/env value that does not resolve returns ``None`` only
    when unset; set-but-unresolvable raises ``ValueError``).
    """
    candidate = explicit or os.environ.get(COMPILER_ENV)
    if candidate:
        resolved = shutil.which(candidate) or (
            candidate if Path(candidate).is_file() else None)
        if resolved is None:
            raise ValueError(
                f"target compiler {candidate!r} does not resolve "
                f"(want --compiler / {COMPILER_ENV} naming an "
                "executable canonical-multibackend-compile)")
        return resolved
    in_tree = (DRIVER_DIR.parent / ".build" / "native-cli" / "bin"
               / CMC_BINARY)
    if in_tree.is_file() and os.access(in_tree, os.X_OK):
        return str(in_tree)
    return shutil.which(CMC_BINARY)


def resolve_target_run_cmd(binary: Path, argv: list[str],
                           java: str = "java") -> list[str]:
    """Execution argv for a produced target artifact.

    A ``.jar`` artifact runs under ``java -jar``; anything else is
    executed directly. (Previously a jar produced by a hook was
    exec'd as a native binary and always failed.)
    """
    if binary.suffix == ".jar":
        return [java, "-jar", str(binary), *argv]
    return [str(binary), *argv]


def discover_jar_compiler(explicit: str | None = None) -> str | None:
    """Resolve a ghc-style JAR compiler or ``None`` (honest gap).

    Precedence: ``--jar-compiler`` > ``LINUX9_JAR_COMPILER`` env >
    in-tree ``.build/install/bin/jvm-unknown-java25-ghc`` >
    ``.build/native-cli/bin/jvm-unknown-java25-ghc[-native]`` >
    PATH. An explicit/env value that does not resolve raises
    ``ValueError`` (fail-closed, mirrors ``discover_compiler``).
    ``canonical-multibackend-compile`` is NEVER a candidate: it
    supports only ``clr|wasmgc|llvm-pb``, not ``jvm`` (job-1710).
    """
    candidate = explicit or os.environ.get(JAR_COMPILER_ENV)
    if candidate:
        resolved = shutil.which(candidate) or (
            candidate if Path(candidate).is_file() else None)
        if resolved is None:
            raise ValueError(
                f"jar compiler {candidate!r} does not resolve "
                f"(want --jar-compiler / {JAR_COMPILER_ENV} naming a "
                f"ghc-style {JAR_COMPILER_BINARY} driver)")
        return resolved
    root = DRIVER_DIR.parent
    for rel in JAR_COMPILER_CANDIDATES:
        in_tree = root / rel
        if in_tree.is_file() and os.access(in_tree, os.X_OK):
            return str(in_tree)
    return shutil.which(JAR_COMPILER_BINARY)


def _ghc_style_jar_cmd(compiler: str, src: Path, out: Path, *,
                       harness_dir: Path | None,
                       companions: list[Path] | None) -> list[str]:
    """Ghc-style ``.hs -> .jar`` invocation for the JVM driver:
    ``<driver> -O2 <src> [companions] -i<harness> -i<srcdir> -o
    <out>.jar`` (mirrors the native leg; no ``--target`` flag --
    the JVM driver does not speak canonical-multibackend syntax).
    """
    argv = [compiler, "-O2", str(src)]
    argv += [str(p) for p in (companions or [])]
    if harness_dir is not None:
        argv.append("-i" + str(harness_dir))
    argv += ["-i" + str(src.parent), "-o", str(out)]
    return argv


_LIBDIR_CACHE: dict[str, str] = {}


def _ghc_libdir(ghc: str, libdir: str | None, *,
                timeout: int = 30) -> str | None:
    """Effective GHC libdir: pinned ``libdir``, else ``ghc
    --print-libdir`` (cached per ghc), else ``None`` (undetermined
    -- callers must not fabricate a gap from an unknown libdir).
    """
    if libdir:
        return libdir
    if ghc in _LIBDIR_CACHE:
        return _LIBDIR_CACHE[ghc] or None
    try:
        proc = subprocess.run([ghc, "--print-libdir"],
                              capture_output=True, text=True,
                              timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return None
    value = (proc.stdout or "").strip() if proc.returncode == 0 else ""
    _LIBDIR_CACHE[ghc] = value
    return value or None


def llvm_toolchain_gap(variant: str, ghc: str,
                       libdir: str | None) -> str | None:
    """Honest gap note when the ``-fllvm`` toolchain is incomplete.

    Only ``ghc-ng-llvm`` needs it: GHC reads ``<libdir>/llvm-
    targets`` at compile time (job-1710: oracle shipped without it)
    and discovers ``llc``/``opt`` on PATH. Returns ``None`` when
    ready (or the variant needs no LLVM backend); otherwise a
    note naming the first missing piece. An undeterminable libdir
    (no ``--print-libdir``) is NOT a gap -- ghc itself will judge.
    """
    require_canonical_variant(variant)
    if variant not in _LLVM_VARIANTS:
        return None
    effective = _ghc_libdir(ghc, libdir)
    if effective is not None and not (Path(effective)
                                      / "llvm-targets").is_file():
        return (f"unsupported-canonical-gap: {variant} toolchain "
                f"incomplete (missing {effective}/llvm-targets; "
                "the native-ghc oracle must install llvm-targets "
                "alongside settings into $out/lib); "
                "no compile attempted, no ratio recorded")
    for tool in ("llc", "opt"):
        if shutil.which(tool) is None:
            return (f"unsupported-canonical-gap: {variant} "
                    f"toolchain incomplete (missing {tool} on PATH; "
                    "GHC -fllvm discovers llc/opt via PATH); "
                    "no compile attempted, no ratio recorded")
    return None


def resolve_jar_cmd(variant: str, src: Path, out: Path,
                    *, libdir: str | None = None,
                    compiler: str | None = None,
                    jar_compiler: str | None = None,
                    harness_dir: Path | None = None,
                    workdir: Path | None = None,
                    companions: list[Path] | None = None) -> list[str] | None:
    """Compile argv for a jar variant, or ``None`` when honestly gapped.

    Resolution precedence: (1) the ``LINUX9_JAR_COMPILE`` argv-template
    hook (``{src}``/``{out}``, plus ``{libdir}``/``{harness}``/
    ``{workdir}``/``{target}``/``{variant}`` placeholders), returned
    verbatim -- except a bare ``canonical-multibackend-compile`` hook
    without ``--source``, which would expand to the unsupported
    ``--target jvm`` invocation and therefore gaps (``None``).
    (2) A resolved ghc-style JAR compiler (``jar_compiler``, e.g.
    ``--jar-compiler``/``LINUX9_JAR_COMPILER``/in-tree/PATH via
    ``discover_jar_compiler``), invoked ghc-style (``-O2``,
    ``-i<harness>``, ``-o <out>.jar``). The legacy ``compiler``
    parameter is accepted as a ghc-style jar driver only when it is
    NOT ``canonical-multibackend-compile`` (which supports only
    ``clr|wasmgc|llvm-pb`` -- never ``jvm``; job-1710). Absent both,
    the cell reports ``unsupported-canonical-gap``.

    A pinned ``libdir`` reaches an explicit CMC hook only
    (placeholder substitution or appended ``--libdir``); foreign
    hooks and ghc-style drivers are returned untouched. The default
    (``libdir=None``) omits the flag everywhere (INV-COMP-001).
    """
    if variant_kind(variant) != "jar":
        raise ValueError(
            f"variant {variant!r} is not a jar variant; "
            "resolve_jar_cmd accepts only temurin-jar/graal-jar")
    template = os.environ.get(JAR_COMPILE_ENV)
    if template:
        argv: list[str] = []
        for part in template.split():
            if "{libdir}" in part and libdir is None:
                continue
            argv.append(
                part.replace("{src}", str(src))
                    .replace("{out}", str(out))
                    .replace("{libdir}", libdir or "")
                    .replace("{harness}", str(harness_dir or ""))
                    .replace("{workdir}", str(workdir or ""))
                    .replace("{target}", "jar")
                    .replace("{variant}", variant))
        if not argv:
            return None
        if Path(argv[0]).name == CMC_BINARY and "--source" not in argv:
            return None
        if (libdir is not None and "{libdir}" not in template
                and Path(argv[0]).name == CMC_BINARY
                and "--libdir" not in argv):
            argv += ["--libdir", libdir]
        return argv
    effective = jar_compiler
    if effective is None and compiler \
            and Path(compiler).name != CMC_BINARY:
        effective = compiler
    if effective:
        return _ghc_style_jar_cmd(effective, src, out,
                                  harness_dir=harness_dir,
                                  companions=companions)
    return None


def stdout_digest(outputs: list[bytes]) -> str:
    """SHA-256 over per-seed stdout bytes in seed order (INV-TEST-004).

    A ``\\x00`` separator keeps concatenations unambiguous; both sides
    hash the same seed order, so paired cells pin identical digests
    and any stdout divergence is machine-visible in the receipt.
    """
    hasher = hashlib.sha256()
    for chunk in outputs:
        hasher.update(chunk)
        hasher.update(b"\x00")
    return hasher.hexdigest()


def _run_binary(binary: Path, argv: list[str], timeout: int,
                *, java: str = "java",
                is_target: bool = False) -> bytes | None:
    """Run *binary* (or ``java -jar``) with *argv*; stdout or ``None``."""
    cmd = (resolve_target_run_cmd(binary, argv, java) if is_target
           else [str(binary), *argv])
    try:
        proc = subprocess.run(cmd, capture_output=True, timeout=timeout)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout


def cell_argv(cell: dict, args: argparse.Namespace, seed: int,
              *, harness: bool) -> list[str]:
    """Identical CLI argv for native and target on one seed.

    Harness cells take ``cmb.build_argv`` (warmup/iterations/seed +
    every ``bench.json`` parameter); standalone cells keep the legacy
    bare-seed positional argv.
    """
    if harness:
        return cmb.build_argv(cell.get("parameters", {}),
                              getattr(args, "iterations", 3),
                              getattr(args, "warmup", 1), seed)
    return [str(seed)]


def run_cell(cell: dict, variant: str, args: argparse.Namespace,
             work: Path) -> dict:
    """Compile + run one (benchmark, variant) cell with full provenance."""
    source = Path(cell["source"])
    name = cell["benchmark"]
    kind = variant_kind(variant)
    record: dict = {
        "benchmark": name,
        "tier": cell["tier"],
        "variant": variant,
        "canonical_source_sha256": None,
        "seeded_canary_passed": False,
        "seeded_canary_seeds": None,
        "native_stdout_sha256": None,
        "target_stdout_sha256": None,
        "native_ms": None,
        "target_ms": None,
        "ratio_target_over_native": None,
        "status": None,
    }
    try:
        src_hash = verify_same_source(source, source)
    except (OSError, ValueError) as exc:
        record["status"] = cmb.STATUS_MISMATCH
        record["note"] = f"INV-TEST-003/004: same-source check failed: {exc}"
        return record
    record["canonical_source_sha256"] = src_hash
    if kind == "unsupported":
        record["status"] = cmb.STATUS_GAP
        record["note"] = (
            f"unsupported-canonical-gap: {variant} is a canonical "
            "COMPILER-VARIANTS key but is not executable by this "
            "stratified runner (no ghc-native/jar leg); "
            "no compile attempted, no ratio recorded")
        return record

    harness = is_harness_cell(cell)
    harness_dir = Path(getattr(args, "harness_dir", "benchmarks/harness"))
    record["harness_cell"] = harness
    record["argv"] = cell_argv(cell, args, args.seed, harness=harness)
    bench_variant = str(cell.get("variant", "default"))
    stem = f"{name}-{bench_variant}-{variant.replace('/', '-')}"
    companions = cmb.c_companion_sources(cell)
    record["c_companions"] = [str(p) for p in companions]

    native_out = work / f"{stem}-native"
    native_cmd = resolve_ghc_native_cmd(
        "stock", args.ghc, source, native_out,
        harness_dir=harness_dir, companions=companions,
        objdir=work / f"{stem}-native-obj")
    try:
        proc = subprocess.run(native_cmd, capture_output=True, text=True,
                              timeout=args.timeout)
    except subprocess.TimeoutExpired:
        record["status"] = cmb.STATUS_TIMEOUT
        record["note"] = "native ghc -O2 compile timed out"
        return record
    except OSError as exc:
        record["status"] = cmb.STATUS_NATIVE_FAILED
        record["note"] = f"native compile failed to start: {exc}"
        return record
    if proc.returncode != 0 or not native_out.exists():
        record["status"] = cmb.STATUS_NATIVE_FAILED
        record["note"] = (proc.stderr or "")[-2000:]
        return record

    if kind == "jar":
        # Jar artifacts carry the .jar suffix so execution resolves
        # to `java -jar` (see resolve_target_run_cmd) and hooks /
        # ghc-style drivers receive `-o <out>.jar`.
        target_out = work / f"{stem}-target.jar"
    else:
        target_out = work / f"{stem}-target"
    if kind == "ghc-native":
        gap_note = llvm_toolchain_gap(variant, args.ghc, args.libdir)
        if gap_note is not None:
            record["status"] = cmb.STATUS_GAP
            record["note"] = gap_note
            return record
        target_cmd: list[str] | None = resolve_ghc_native_cmd(
            variant, args.ghc, source, target_out,
            harness_dir=harness_dir, companions=companions,
            objdir=work / f"{stem}-target-obj",
            libdir=getattr(args, "libdir", None))
    else:
        target_cmd = resolve_jar_cmd(
            variant, source, target_out, libdir=args.libdir,
            jar_compiler=getattr(args, "jar_compiler_resolved", None),
            harness_dir=harness_dir,
            workdir=work / f"{stem}-target-work",
            companions=companions)
    if target_cmd is None:
        record["status"] = cmb.STATUS_GAP
        record["note"] = (
            f"unsupported-canonical-gap: {variant} toolchain unavailable "
            f"(no {JAR_COMPILE_ENV} hook, no resolved ghc-style "
            f"{JAR_COMPILER_BINARY} via --jar-compiler/"
            f"{JAR_COMPILER_ENV}/in-tree/PATH; {CMC_BINARY} supports "
            f"only {'|'.join(CANONICAL_MULTIBACKEND_TARGETS)}, "
            "not jvm); no mini-kernel substituted")
        return record
    record["target_cmd"] = target_cmd
    try:
        proc = subprocess.run(target_cmd, capture_output=True, text=True,
                              timeout=args.timeout)
    except subprocess.TimeoutExpired:
        record["status"] = cmb.STATUS_TIMEOUT
        record["note"] = "target compile timed out"
        return record
    except OSError as exc:
        record["status"] = cmb.STATUS_TARGET_EXEC_FAILED
        record["note"] = f"target compile failed to start: {exc}"
        return record
    if kind == "jar" and (proc.returncode == 3
                          or "CANONICAL_COMPILE_UNSUPPORTED"
                          in (proc.stdout or "")
                          or "unknown --target"
                          in ((proc.stdout or "") + (proc.stderr or ""))):
        record["status"] = cmb.STATUS_GAP
        record["note"] = (proc.stdout or "").strip().splitlines()[0] \
            if (proc.stdout or "").strip() else \
            "unsupported-canonical-gap: target compiler refused"
        return record
    if proc.returncode != 0 or not target_out.exists():
        record["status"] = cmb.STATUS_TARGET_EXEC_FAILED
        record["note"] = ((proc.stderr or "")[-2000:]
                          or "target compile produced no binary")
        return record

    seed2 = cmb.canary_seed(args.seed)
    native_by_seed: dict[int, bytes | None] = {}
    target_by_seed: dict[int, bytes | None] = {}
    native_ms: dict[int, float] = {}
    target_ms: dict[int, float] = {}
    wall_native_ms: dict[int, float] = {}
    wall_target_ms: dict[int, float] = {}
    java = getattr(args, "java", "java")
    for seed in (args.seed, seed2):
        base_argv = cell_argv(cell, args, seed, harness=harness)
        if harness:
            native_argv = base_argv + [
                f"--metrics-out={work / f'{stem}-native-{seed}.txt'}"]
            target_argv = base_argv + [
                f"--metrics-out={work / f'{stem}-target-{seed}.txt'}"]
        else:
            native_argv = target_argv = base_argv
        start = time.perf_counter()
        native_by_seed[seed] = _run_binary(native_out, native_argv,
                                           args.timeout)
        native_ms[seed] = (time.perf_counter() - start) * 1000.0
        start = time.perf_counter()
        target_by_seed[seed] = _run_binary(target_out, target_argv,
                                           args.timeout, java=java,
                                           is_target=True)
        target_ms[seed] = (time.perf_counter() - start) * 1000.0
        wall_native_ms[seed] = native_ms[seed]
        wall_target_ms[seed] = target_ms[seed]
        if harness:
            # Sidecar timing (canonical): wall time of the whole
            # process is not the kernel timing the harness reports.
            try:
                n_samples = cmb.parse_metrics_sidecar(
                    work / f"{stem}-native-{seed}.txt")
                t_samples = cmb.parse_metrics_sidecar(
                    work / f"{stem}-target-{seed}.txt")
            except OSError:
                n_samples, t_samples = [], []
            if n_samples:
                native_ms[seed] = sum(n_samples) / len(n_samples)
            if t_samples:
                target_ms[seed] = sum(t_samples) / len(t_samples)
            record.setdefault("native_samples", []).extend(n_samples)
            record.setdefault("target_samples", []).extend(t_samples)
    if any(v is None for v in (*native_by_seed.values(),
                               *target_by_seed.values())):
        record["status"] = cmb.STATUS_TIMEOUT
        record["note"] = "execute-timeout: a seed run failed or timed out"
        return record
    if harness and (not record.get("native_samples")
                    or not record.get("target_samples")):
        record["status"] = cmb.STATUS_TARGET_EXEC_FAILED
        record["note"] = ("empty metrics sidecar(s); no ratio recorded "
                          "(harness --metrics-out required)")
        return record
    seeds_ordered = [args.seed, seed2]
    record["seeded_canary_seeds"] = seeds_ordered
    record["native_stdout_sha256"] = stdout_digest(
        [native_by_seed[s] for s in seeds_ordered])  # type: ignore[list-item]
    record["target_stdout_sha256"] = stdout_digest(
        [target_by_seed[s] for s in seeds_ordered])  # type: ignore[list-item]
    passed, reason = cmb.verify_seeded_canary(native_by_seed, target_by_seed)
    record["seeded_canary_passed"] = passed
    record["note"] = reason
    if not passed:
        record["status"] = cmb.STATUS_MISMATCH
        return record
    # Warm/cold separation: the first-seed wall time is the cold run
    # (process start / JIT); it is recorded but never mixed into the
    # headline warm timing. Harness cells already exclude warmup via
    # sidecar samples; standalone cells use the second seed's wall time.
    record["native_cold_ms"] = wall_native_ms[args.seed]
    record["target_cold_ms"] = wall_target_ms[args.seed]
    if harness:
        record["native_warm_ms"] = sum(native_ms.values()) / len(native_ms)
        record["target_warm_ms"] = sum(target_ms.values()) / len(target_ms)
        record["timing_class"] = "warm-harness-samples"
        record["warmup_iterations"] = getattr(args, "warmup", 1)
        record["iterations"] = getattr(args, "iterations", 3)
    else:
        record["native_warm_ms"] = wall_native_ms[seed2]
        record["target_warm_ms"] = wall_target_ms[seed2]
        record["timing_class"] = "warm-second-seed-wall"
    record["cold_first_run_excluded_from_headline"] = True
    record["native_ms"] = record["native_warm_ms"]
    record["target_ms"] = record["target_warm_ms"]
    if record["native_ms"] > 0:
        record["ratio_target_over_native"] = (
            record["target_ms"] / record["native_ms"])
    # INV-TEST-004 machine-checkable provenance (mirrors the canonical
    # runner): identical argv and byte-identical stdout hold by
    # construction on every paired cell.
    record["provenance_mode"] = cmb.PROVENANCE_MODE_CANONICAL
    record["same_argv"] = True
    record["stdout_byte_identical"] = (
        record["native_stdout_sha256"] == record["target_stdout_sha256"])
    record["status"] = cmb.STATUS_PAIRED
    return record


def discover_cells(suite_root: Path, tiers: list[str]) -> list[dict]:
    """Load canonical cells for the stratified tiers (INV-TEST-004)."""
    if not suite_root.is_dir():
        raise FileNotFoundError(f"benchmark suite not found: {suite_root}")
    cells = cmb.load_cells(suite_root, tiers)
    if not cells:
        raise LookupError(
            f"no canonical cells in tiers {','.join(tiers)} "
            f"under {suite_root}")
    return cells


def write_receipt(results: list[dict], args: argparse.Namespace,
                  out_path: Path, platform: str) -> dict:
    """Write the stratified receipt; returns it for the stdout summary."""
    paired = sum(1 for r in results if r["status"] == cmb.STATUS_PAIRED)
    gaps = sum(1 for r in results if r["status"] == cmb.STATUS_GAP)
    verdict_counts = {
        "ok": sum(1 for r in results
                  if cmb.cell_verdict(r.get("status")) == cmb.VERDICT_OK),
        "unsupported": sum(
            1 for r in results
            if cmb.cell_verdict(r.get("status")) == cmb.VERDICT_UNSUPPORTED),
        "compile_error": sum(
            1 for r in results
            if cmb.cell_verdict(r.get("status")) == cmb.VERDICT_COMPILE_ERROR),
    }
    host_label = getattr(args, "host", None) or ""
    # INV-TEST-004: ingest_linux9_stratified_perf refuses any receipt
    # whose top-level commit is missing/unknown/unrecorded, so always
    # stamp the real git HEAD -- and refuse to write at all without one.
    commit = git_head_commit(getattr(args, "repo_root", None))
    if commit is None:
        raise ValueError(
            "refusing receipt without a git HEAD commit "
            "(git rev-parse HEAD failed); INV-TEST-004 receipts "
            "must pin a real commit")
    # Refuse dirty tracked trees cleanly (mirrors entry_check_git_rev
    # in _entrypoint_common.sh): a receipt stamped at HEAD must not
    # describe uncommitted sources. --allow-dirty opts out honestly.
    dirty = git_dirty_paths(getattr(args, "repo_root", None))
    if dirty and not getattr(args, "allow_dirty", False):
        raise ValueError(
            f"refusing receipt on dirty worktree (tracked "
            f"modifications: {', '.join(sorted(dirty))}); commit/"
            "stash or pass --allow-dirty")
    if not getattr(args, "ghc", None):
        args.ghc = discover_ghc(None)
    receipt = {
        "schema": RECEIPT_SCHEMA,
        "commit": commit,
        "dirty": bool(dirty),
        "timestamp": datetime.datetime.now(
            datetime.timezone.utc).isoformat(),
        "host": host_label or (os.uname().nodename
                               if hasattr(os, "uname") else "unknown"),
        "platform": platform,
        "toolchain": {
            "ghc": _tool_version([args.ghc, "--version"], args.timeout),
            "libdir": args.libdir or "pinned-default",
            "compiler": getattr(args, "compiler_resolved", None),
            "jar_compiler": getattr(args, "jar_compiler_resolved", None),
            "harness_dir": getattr(args, "harness_dir", None),
            "java": getattr(args, "java", None) or "java",
            "java_home": os.environ.get("JAVA_HOME") or None,
            "python": sys.executable,
        },
        "invocation": {
            "tiers": args.tiers.split(","),
            "variants": args.variants.split(",") if args.variants
            else [args.variant] if getattr(args, "variant", None)
            else list(MATRIX_VARIANTS),
            "seed": args.seed,
            "host": host_label or None,
            "libdir": args.libdir,
            "iterations": getattr(args, "iterations", 3),
            "warmup": getattr(args, "warmup", 1),
            "require_quiet_host": bool(
                getattr(args, "require_quiet_host", False)),
            "max_load_per_core": getattr(args, "max_load_per_core", 1.0),
        },
        "quiet_host": getattr(args, "quiet_host", None)
        or quiet_host_snapshot(getattr(args, "max_load_per_core", 1.0)),
        "counts": {
            "cells": len(results),
            "paired": paired,
            "unsupported_canonical_gap": gaps,
            "verdict_counts": verdict_counts,
        },
        "provenance": {
            "seeded_canary_passed": all(
                r.get("seeded_canary_passed") is True
                for r in results if r.get("status") == cmb.STATUS_PAIRED),
            "canonical_source_sha256": sorted({
                r["canonical_source_sha256"] for r in results
                if isinstance(r.get("canonical_source_sha256"), str)}),
            "seeded_canary_passed_cells": sum(
                1 for r in results if r.get("seeded_canary_passed") is True),
            "seeded_canary_failed_cells": sum(
                1 for r in results if r.get("status") == cmb.STATUS_PAIRED
                and r.get("seeded_canary_passed") is not True),
        },
        "note": ("Every paired cell compiled the EXACT SAME canonical "
                 ".hs for both sides and asserted byte-identical stdout "
                 "on two seeds. Gap cells name the missing toolchain; "
                 "no mini-kernel was substituted and no mismatched "
                 "denominator was paired."),
        "cells": results,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(receipt, indent=2) + "\n",
                        encoding="utf-8")
    return receipt


def _local_host_hint() -> str:
    """Best-effort local host label for platform derivation (never raises)."""
    try:
        import platform as _platform_mod
        machine = _platform_mod.machine().strip().lower()
    except Exception:  # noqa: BLE001 -- hint only, never fail-closed
        machine = ""
    system = sys.platform.strip().lower()
    if system == "darwin" and machine in ("arm64", "aarch64"):
        return "aarch64-darwin-local"
    if system.startswith("linux") and machine == "x86_64":
        return "x86_64-linux-local"
    return ""


def normalize_requested_platform(platform: str | None,
                                 host: str | None) -> str:
    """Derive the canonical platform from ``--platform``/``--host``.

    An explicit ``--platform`` wins; ``None`` derives from the
    ``--host`` label (or the local machine). The ``x86_64-linux-9``
    host label -- and an explicit ``x86_64-linux-9``/``linux-``-style
    platform spelling -- lands on ``x86_64-linux`` seamlessly; the
    receipt always records the canonical label. Anything else flows
    through ``ingest_wave_results.normalize_platform`` (unknown
    spellings raise ``ValueError`` and the caller refuses).
    """
    if platform is None:
        return ingest.normalize_platform(None, host or _local_host_hint())
    try:
        return ingest.normalize_platform(platform, host or "")
    except ValueError:
        alias = platform.strip().lower()
        if alias.startswith("x86_64-linux-") or alias.startswith("linux-"):
            return CANONICAL_PLATFORM
        raise


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(
        description="Full-matrix stratified Linux perf sweep "
                    "(x86_64-linux-9).")
    ap.add_argument("--suite", default="benchmarks/suite",
                    help="canonical benchmark suite root")
    ap.add_argument("--tiers", default=",".join(STRATIFIED_TIERS),
                    help="comma-separated subset of tier1,tier2,tier3")
    ap.add_argument("--variants", default=None,
                    help="comma-separated subset of the full matrix "
                         "(default: full matrix; --variant narrows to "
                         "one variant and conflicts with --variants)")
    ap.add_argument("--variant", default=None,
                    help="single-variant filter (e.g. ghc-ng-llvm); "
                         "refused when it conflicts with --variants")
    ap.add_argument("--compiler", default=None,
                    help=f"{CMC_BINARY} binary (recorded in the "
                         "receipt toolchain only; it supports only "
                         f"{'|'.join(CANONICAL_MULTIBACKEND_TARGETS)}, "
                         "never jvm, so it is NOT used for jar cells; "
                         f"default: {COMPILER_ENV} env, in-tree "
                         ".build/native-cli build, then PATH)")
    ap.add_argument("--jar-compiler", default=None,
                    help=f"ghc-style JAR compiler for jar variants "
                         f"(default: {JAR_COMPILER_ENV} env, in-tree "
                         f".build/install/bin/{JAR_COMPILER_BINARY}, "
                         ".build/native-cli builds, then PATH; "
                         "unresolved means jar cells gap honestly)")
    ap.add_argument("--harness-dir", default="benchmarks/harness",
                    help="BenchmarkHarness.hs directory added to the "
                         "native compile search path")
    ap.add_argument("--java", default=None,
                    help="java launcher for .jar target artifacts "
                         "(default: $JAVA_HOME/bin/java when set -- "
                         "e.g. a Nix-store JDK -- else PATH java)")
    ap.add_argument("--allow-dirty", action="store_true",
                    help="proceed on a dirty tracked worktree "
                         "(recorded as dirty in the receipt; "
                         "default refuses dirty trees cleanly)")
    ap.add_argument("--iterations", type=int, default=3,
                    help="harness measured iterations per run")
    ap.add_argument("--warmup", type=int, default=1,
                    help="harness warmup iterations per run")
    ap.add_argument("--require-quiet-host", action="store_true",
                    help="refuse (exit 2, before compiling) when the "
                         "1m load per core exceeds --max-load-per-core; "
                         "the snapshot is recorded in the receipt either way")
    ap.add_argument("--max-load-per-core", type=float, default=1.0,
                    help="quiet-host threshold: max 1m loadavg per CPU core")
    ap.add_argument("--matrix", action="store_true",
                    help="sweep the full 5-variant x all-tier matrix")
    ap.add_argument("--out", default="",
                    help="receipt output path (required unless --dry-run)")
    ap.add_argument("--dry-run", action="store_true",
                    help="print the planned matrix without compiling")
    ap.add_argument("--platform", default=None,
                    help="canonical platform label (default: derived "
                         "from --host or the local machine)")
    ap.add_argument("--host", default=None,
                    help="runner host label (e.g. x86_64-linux-9) used "
                         "to derive --platform and recorded in the "
                         "receipt")
    ap.add_argument("--allow-foreign-platform", action="store_true",
                    help="run off x86_64-linux (recorded honestly)")
    ap.add_argument("--ghc", default=None,
                    help="baseline GHC binary (default: "
                         f"{GHC_ENV} env, {LINUX9_SHIMS_GHC}, any "
                         "ghc-9.14 on PATH/ghcup, then ambient ghc)")
    ap.add_argument("--libdir", default=None,
                    help="explicit pinned GHC libdir forwarded to "
                         "canonical-multibackend-compile (default: "
                         "omit --libdir so the compiler uses its own "
                         "pinned matching GHC libdir)")
    ap.add_argument("--seed", type=int, default=7)
    ap.add_argument("--timeout", type=int, default=300)
    ap.add_argument("--keep-work", action="store_true")
    ap.add_argument("--benchmarks", default=None,
                    help="optional comma-separated benchmark filter")
    return ap


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    # Graceful Nix-store interpreter guard: a PYTHONPATH/site-packages
    # mismatch on a remote builder must fail cleanly here (exit 2),
    # not as a deep traceback mid-campaign. The shell entrypoints
    # probe this earlier (entry_python_ok); direct invocations get
    # the same refusal at the CLI boundary.
    try:
        import jsonschema  # noqa: F401
    except ImportError:
        print(f"refusing: {sys.executable} cannot import jsonschema "
              "(need the pinned Nix-store python with jsonschema; "
              "export PYTHON=<nix python3> or enter nix develop)",
              file=sys.stderr)
        return 2
    try:
        args.java = resolve_java(args.java)
    except ValueError as exc:
        print(f"refusing unresolved java: {exc}", file=sys.stderr)
        return 2
    args.ghc = discover_ghc(args.ghc)

    try:
        platform = normalize_requested_platform(args.platform, args.host)
    except ValueError as exc:
        print(f"refusing malformed platform: {exc}", file=sys.stderr)
        return 2
    if platform != CANONICAL_PLATFORM and not args.allow_foreign_platform:
        print(f"refusing platform {platform!r} without "
              "--allow-foreign-platform", file=sys.stderr)
        return 2
    if args.libdir is not None and not Path(args.libdir).is_dir():
        print(f"refusing unknown --libdir {args.libdir!r}: not a "
              "directory", file=sys.stderr)
        return 2

    try:
        if args.variant:
            require_canonical_variant(args.variant)
        parsed_variants = (parse_variants(args.variants)
                           if args.variants else None)
    except ValueError as exc:
        print(f"refusing unknown variant: {exc}", file=sys.stderr)
        return 2
    if args.variant and parsed_variants is not None:
        if parsed_variants != [args.variant]:
            print(f"refusing conflicting --variant {args.variant!r} "
                  f"with --variants {args.variants!r}", file=sys.stderr)
            return 2
    if args.variant:
        variants = [args.variant]
    elif parsed_variants is not None:
        variants = parsed_variants
    else:
        # --matrix (or the bare default) sweeps the full matrix.
        variants = list(MATRIX_VARIANTS)
    # Normalize for receipt/toolchain readers that expect the string.
    args.variants = ",".join(variants)
    try:
        args.compiler_resolved = discover_compiler(args.compiler)
    except ValueError as exc:
        print(f"refusing unresolved target compiler: {exc}",
              file=sys.stderr)
        return 2
    try:
        args.jar_compiler_resolved = discover_jar_compiler(
            args.jar_compiler)
    except ValueError as exc:
        print(f"refusing unresolved jar compiler: {exc}",
              file=sys.stderr)
        return 2
    if args.iterations <= 0 or args.warmup < 0:
        print("refusing --iterations <= 0 or --warmup < 0 "
              "(harness requires iterations > 0, warmup >= 0)",
              file=sys.stderr)
        return 2
    tiers = [t for t in args.tiers.split(",") if t]
    try:
        matrix = plan_matrix(variants, tiers)
    except ValueError as exc:
        print(f"refusing degenerate matrix: {exc}", file=sys.stderr)
        return 2

    out_path = Path(args.out) if args.out else None
    if out_path is not None:
        if out_path.name in _FORBIDDEN_OUT or out_path.name.endswith(
                "-summary.json"):
            print(f"refusing to write protected file: {out_path}",
                  file=sys.stderr)
            return 2

    # Exact-HEAD + clean-tree preflight (before any compile minute):
    # receipts must pin a real HEAD and never describe dirty sources.
    args.repo_root = REPO_ROOT
    if git_head_commit(REPO_ROOT) is None and not args.dry_run:
        print("refusing: no git HEAD commit (cannot stamp exact "
              "commit SHA); INV-TEST-004 receipts must pin a real "
              "commit", file=sys.stderr)
        return 2
    dirty = git_dirty_paths(REPO_ROOT)
    if dirty and not args.allow_dirty:
        print(f"refusing dirty worktree (tracked modifications: "
              f"{', '.join(sorted(dirty))}); commit/stash or pass "
              "--allow-dirty", file=sys.stderr)
        return 2

    if args.dry_run:
        for leg in matrix:
            print(f"{leg['variant']} x {leg['tier']}")
        host_shown = args.host or _local_host_hint() or "local"
        print(f"matrix={len(matrix)} platform={platform} host={host_shown}")
        try:
            snap = quiet_host_snapshot(args.max_load_per_core)
            print(f"quiet_host load_per_core={snap['load_per_core']:.3f} "
                  f"quiet={snap['quiet']}")
        except (OSError, ValueError):
            print("quiet_host load_per_core=unavailable quiet=False")
        return 0

    if out_path is None:
        print("missing --out (or pass --dry-run)", file=sys.stderr)
        return 2

    try:
        args.quiet_host = quiet_host_snapshot(args.max_load_per_core)
    except (OSError, ValueError) as exc:
        print(f"refusing unmeasurable quiet-host state: {exc}",
              file=sys.stderr)
        return 2
    if args.require_quiet_host and not args.quiet_host["quiet"]:
        print(f"refusing noisy host: load_per_core="
              f"{args.quiet_host['load_per_core']:.3f} > "
              f"max_load_per_core={args.quiet_host['max_load_per_core']} "
              f"(loadavg_1m={args.quiet_host['loadavg_1m']}, "
              f"cpu_count={args.quiet_host['cpu_count']}); pass "
              f"--require-quiet-host only on a quiet host",
              file=sys.stderr)
        return 2

    try:
        cells = discover_cells(Path(args.suite), tiers)
    except (FileNotFoundError, LookupError) as exc:
        print(f"{exc}", file=sys.stderr)
        return 2
    if args.benchmarks is not None:
        wanted = {b for b in args.benchmarks.split(",") if b}
        known = {c["benchmark"] for c in cells}
        unknown = sorted(wanted - known)
        if unknown:
            print(f"unknown benchmark(s): {','.join(unknown)}",
                  file=sys.stderr)
            return 2
        cells = [c for c in cells if c["benchmark"] in wanted]
        if not cells:
            print("no canonical cells found", file=sys.stderr)
            return 2

    work = Path(tempfile.mkdtemp(prefix="linux9-stratified-"))
    results: list[dict] = []
    try:
        for cell in cells:
            for variant in variants:
                results.append(run_cell(cell, variant, args, work))
    finally:
        if not args.keep_work:
            import shutil
            shutil.rmtree(work, ignore_errors=True)

    receipt = write_receipt(results, args, out_path, platform)
    counts = receipt["counts"]
    print(f"cells={counts['cells']} paired={counts['paired']} "
          f"unsupported-canonical-gap={counts['unsupported_canonical_gap']} "
          f"-> {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
