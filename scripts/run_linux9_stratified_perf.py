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
import os
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

DRIVER_DIR = Path(__file__).resolve().parent
if str(DRIVER_DIR) not in sys.path:
    sys.path.insert(0, str(DRIVER_DIR))

import run_canonical_multibackend as cmb  # noqa: E402
import ingest_wave_results as ingest  # noqa: E402

RECEIPT_SCHEMA = "ghcjvm-linux9-stratified-perf-receipt-v1"
CANONICAL_PLATFORM = "x86_64-linux"

# Full stratified matrix (Wave 254, Item 4): every variant sweeps
# every tier; backends that cannot lower a construct yet report an
# honest per-cell gap instead of skipping the tier.
MATRIX_VARIANTS = ("stock", "ghc-ng-ncg", "ghc-ng-llvm",
                   "temurin-jar", "graal-jar")

# Stratified tiers mirror the canonical campaign tiers: tier1 is the
# fast smoke set, tier2 the real set, tier3 spectral + shootout.
STRATIFIED_TIERS = ("tier1", "tier2", "tier3")

# Native GHC variants compile the canonical .hs directly; jar
# variants need the JVM build chain (hook below) or report an
# honest gap when it is absent.
_GHC_NATIVE_VARIANTS = ("stock", "ghc-ng-ncg", "ghc-ng-llvm")

_VARIANT_BACKEND_FLAGS: dict[str, tuple[str, ...]] = {
    "stock": (),
    "ghc-ng-ncg": ("-fasm",),
    "ghc-ng-llvm": ("-fllvm",),
}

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

# Canonical multibackend target spelling per jar variant. A compiler
# that refuses the target (exit 3 / CANONICAL_COMPILE_UNSUPPORTED)
# closes the cell as an honest gap -- never a fabricated pairing.
JAR_CANONICAL_TARGET = {"temurin-jar": "jvm", "graal-jar": "jvm"}

_FORBIDDEN_OUT = ("perf-history.json",)


def variant_kind(variant: str) -> str:
    """``"ghc-native"`` or ``"jar"``; raises on unknown variants."""
    if variant in _GHC_NATIVE_VARIANTS:
        return "ghc-native"
    if variant in ("temurin-jar", "graal-jar"):
        return "jar"
    raise ValueError(
        f"unknown variant {variant!r}: want one of "
        f"{', '.join(MATRIX_VARIANTS)}")


def plan_matrix(variants: list[str], tiers: list[str]) -> list[dict[str, str]]:
    """Full cross product of variants x tiers (stratified matrix)."""
    for variant in variants:
        variant_kind(variant)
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


def resolve_ghc_native_cmd(variant: str, ghc: str, src: Path,
                           out: Path, *,
                           harness_dir: Path | None = None,
                           companions: list[Path] | None = None,
                           objdir: Path | None = None) -> list[str]:
    """Compile argv for a GHC-native variant (baseline or backend).

    Canonical ``benchmarks/suite/**`` programs import
    ``BenchmarkHarness`` and may ship C companions: omitting
    ``-i<harness>`` / ``-i<bench>`` / the companions made EVERY real
    cell fail native compile (``paired=0`` with zero gaps -- the
    failure fired before the target leg). Mirrors
    ``run_canonical_multibackend``'s native leg exactly.
    """
    argv = [ghc, "-O2", *_VARIANT_BACKEND_FLAGS[variant], str(src)]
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


def _canonical_compiler_cmd(compiler: str, variant: str, src: Path,
                            out: Path, *, libdir: str | None,
                            harness_dir: Path | None,
                            workdir: Path | None) -> list[str]:
    """Canonical ``canonical-multibackend-compile`` invocation.

    Mirrors ``run_canonical_multibackend``: ``--target/--source/
    --harness-dir/--out/--workdir`` (+ ``--libdir`` only when pinned).
    """
    argv = [compiler, "--target",
            JAR_CANONICAL_TARGET.get(variant, variant),
            "--source", str(src)]
    if harness_dir is not None:
        argv += ["--harness-dir", str(harness_dir)]
    argv += ["--out", str(out)]
    if workdir is not None:
        argv += ["--workdir", str(workdir)]
    if libdir is not None:
        argv += ["--libdir", libdir]
    return argv


def resolve_jar_cmd(variant: str, src: Path, out: Path,
                    *, libdir: str | None = None,
                    compiler: str | None = None,
                    harness_dir: Path | None = None,
                    workdir: Path | None = None) -> list[str] | None:
    """Compile argv for a jar variant, or ``None`` when honestly gapped.

    Resolution precedence: (1) the ``LINUX9_JAR_COMPILE`` argv-template
    hook (``{src}``/``{out}``, plus ``{libdir}``/``{harness}``/
    ``{workdir}``/``{target}``/``{variant}`` placeholders); a bare
    hook naming ``canonical-multibackend-compile`` without
    ``--source`` expands to the canonical invocation. (2) A resolved
    canonical compiler (``--compiler``/``LINUX9_COMPILER``/in-tree/
    PATH) invoked canonically. Absent both, the cell reports
    ``unsupported-canonical-gap`` -- never a fabricated timing.

    A pinned ``libdir`` reaches ``canonical-multibackend-compile``
    only (placeholder substitution or appended ``--libdir``); foreign
    hooks are returned untouched. The default (``libdir=None``) omits
    the flag everywhere (INV-COMP-001).
    """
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
                    .replace("{target}",
                             JAR_CANONICAL_TARGET.get(variant, variant))
                    .replace("{variant}", variant))
        if not argv:
            return None
        if Path(argv[0]).name == CMC_BINARY and "--source" not in argv:
            argv = _canonical_compiler_cmd(argv[0], variant, src, out,
                                           libdir=libdir,
                                           harness_dir=harness_dir,
                                           workdir=workdir)
        elif (libdir is not None and "{libdir}" not in template
              and Path(argv[0]).name == CMC_BINARY
              and "--libdir" not in argv):
            argv += ["--libdir", libdir]
        return argv
    if compiler:
        return _canonical_compiler_cmd(compiler, variant, src, out,
                                       libdir=libdir,
                                       harness_dir=harness_dir,
                                       workdir=workdir)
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

    target_out = work / f"{stem}-target"
    if kind == "ghc-native":
        target_cmd: list[str] | None = resolve_ghc_native_cmd(
            variant, args.ghc, source, target_out,
            harness_dir=harness_dir, companions=companions,
            objdir=work / f"{stem}-target-obj")
    else:
        target_cmd = resolve_jar_cmd(
            variant, source, target_out, libdir=args.libdir,
            compiler=getattr(args, "compiler_resolved", None),
            harness_dir=harness_dir,
            workdir=work / f"{stem}-target-work")
    if target_cmd is None:
        record["status"] = cmb.STATUS_GAP
        record["note"] = (
            f"unsupported-canonical-gap: {variant} toolchain unavailable "
            f"(no {JAR_COMPILE_ENV} hook, no resolved "
            f"{CMC_BINARY} via --compiler/{COMPILER_ENV}); "
            "no mini-kernel substituted")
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
                          in (proc.stdout or "")):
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
    record["native_ms"] = sum(native_ms.values()) / len(native_ms)
    record["target_ms"] = sum(target_ms.values()) / len(target_ms)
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
    receipt = {
        "schema": RECEIPT_SCHEMA,
        "timestamp": datetime.datetime.now(
            datetime.timezone.utc).isoformat(),
        "host": host_label or (os.uname().nodename
                               if hasattr(os, "uname") else "unknown"),
        "platform": platform,
        "toolchain": {
            "ghc": _tool_version([args.ghc, "--version"], args.timeout),
            "libdir": args.libdir or "pinned-default",
            "compiler": getattr(args, "compiler_resolved", None),
            "harness_dir": getattr(args, "harness_dir", None),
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
        },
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
                    help=f"{CMC_BINARY} binary for jar variants "
                         f"(default: {COMPILER_ENV} env, in-tree "
                         ".build/native-cli build, then PATH; "
                         "unresolved means jar cells gap honestly)")
    ap.add_argument("--harness-dir", default="benchmarks/harness",
                    help="BenchmarkHarness.hs directory added to the "
                         "native compile search path")
    ap.add_argument("--java", default="java",
                    help="java launcher for .jar target artifacts")
    ap.add_argument("--iterations", type=int, default=3,
                    help="harness measured iterations per run")
    ap.add_argument("--warmup", type=int, default=1,
                    help="harness warmup iterations per run")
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
    ap.add_argument("--ghc", default="ghc", help="baseline GHC binary")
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

    if args.variant and args.variants:
        listed = [v for v in args.variants.split(",") if v]
        if listed != [args.variant]:
            print(f"refusing conflicting --variant {args.variant!r} "
                  f"with --variants {args.variants!r}", file=sys.stderr)
            return 2
    if args.variant:
        variants = [args.variant]
    elif args.variants:
        variants = [v for v in args.variants.split(",") if v]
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

    if args.dry_run:
        for leg in matrix:
            print(f"{leg['variant']} x {leg['tier']}")
        host_shown = args.host or _local_host_hint() or "local"
        print(f"matrix={len(matrix)} platform={platform} host={host_shown}")
        return 0

    if out_path is None:
        print("missing --out (or pass --dry-run)", file=sys.stderr)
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
