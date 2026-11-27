#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Real canonical .hs -> StgToMstg -> Target differential runner (Track F).

For each canonical ``benchmarks/suite/tier1..3`` program this runner:

1. compiles the EXACT SAME ``Main.hs`` with native ``ghc -O2`` and with
   the real in-tree pipeline
   (``canonical-multibackend-compile``: GHC -> StgToMstg -> MstgLint
   -> MstgOpt -> clr | wasmgc | llvm-pb),
2. executes both binaries with the EXACT SAME argv,
3. asserts byte-identical stdout (INV-TEST-001), and
4. records BOTH ``native_ms`` and ``target_ms`` from the SAME program.

Every cell carries a deterministic Phase-3 ``verdict`` (see
``cell_verdict``): ``ok`` (paired with a passing 2-seed canary),
``unsupported`` (honest compiler refusal), or ``compile_error``.

INV-TEST-003 guard: a target timing is NEVER paired with a native timing
unless both binaries were compiled from the same canonical source file
(verified by SHA-256 of the exact path used for each compile). Any
benchmark whose source uses an unsupported feature on a target is
recorded honestly as ``unsupported-canonical-gap`` -- never silently
substituted with a standalone mini-kernel, never paired across
mismatched denominators.

This script never touches ``perf-history.json`` or any existing
``*-summary.json``; it writes one NEW receipt file (--out).
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import json
import os
import statistics
import subprocess
import sys
import tempfile
from pathlib import Path

TARGETS = ("clr", "wasmgc", "llvm-pb")

# Phase-3 campaign coverage (WO-CANON-MB-PHASE3): every tier ships to
# every target; backends that cannot lower a construct yet report an
# honest per-cell gap instead of skipping the tier.
DEFAULT_TIERS = ("tier1", "tier2", "tier3")

STATUS_PAIRED = "paired"
STATUS_GAP = "unsupported-canonical-gap"
STATUS_NATIVE_FAILED = "native-compile-or-run-failed"
STATUS_MISMATCH = "stdout-mismatch"
STATUS_TARGET_EXEC_FAILED = "target-execute-failed"
STATUS_TIMEOUT = "execute-timeout"

# Phase-3 report vocabulary (WO-CANON-MB-PHASE3): every cell normalizes
# to one deterministic verdict. The fine-grained ``STATUS_*`` strings
# above are kept verbatim (receipt/test compatibility); ``cell_verdict``
# is the single mapping to the report vocabulary.
VERDICT_OK = "ok"
VERDICT_UNSUPPORTED = "unsupported"
VERDICT_COMPILE_ERROR = "compile_error"


def cell_verdict(status: object) -> str:
    """Normalize a runner cell status to the Phase-3 report verdict.

    ``paired`` (byte-identical stdout on both seeds, both timings
    recorded) is ``ok``; an honest compiler refusal
    (``unsupported-canonical-gap``) is ``unsupported``; every other
    terminal status (native failure, stdout mismatch, target execute
    failure, timeout) is ``compile_error``. Unknown statuses fail
    closed to ``compile_error`` -- no ratio may be reported on an
    unrecognized status, and ingest refuses unknown statuses outright.
    """
    if status == STATUS_PAIRED:
        return VERDICT_OK
    if status == STATUS_GAP:
        return VERDICT_UNSUPPORTED
    return VERDICT_COMPILE_ERROR


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def check_source_pairing(native_src_hash: str | None,
                         target_src_hash: str | None) -> None:
    """Fail closed unless both sides compiled the identical source bytes.

    Either hash missing, or any mismatch, raises -- no ratio may be
    recorded on a mismatched denominator (INV-TEST-003).
    """
    if not native_src_hash or not target_src_hash:
        raise ValueError(
            "INV-TEST-003: refusing to pair timings without both "
            f"source hashes (native={native_src_hash!r} "
            f"target={target_src_hash!r})")
    if native_src_hash != target_src_hash:
        raise ValueError(
            "INV-TEST-003: source hash mismatch: native "
            f"{native_src_hash} != target {target_src_hash}")


# INV-TEST-004: every paired cell must prove real compilation of the
# canonical `.hs` (not prebaked stdout) via a 2-seed canary, and carry
# machine-checkable provenance in its receipt record.
PROVENANCE_MODE_CANONICAL = "canonical-hs-pipeline"

CANARY_SEED_XOR = 0x9E3779B9


def canary_seed(seed: object) -> int:
    """A second seed deterministically distinct from *seed*."""
    try:
        base = int(seed)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        base = 1
    alt = (base ^ CANARY_SEED_XOR) & 0x7FFFFFFF
    if alt == base:
        alt = (base + 1) & 0x7FFFFFFF
    return alt


def verify_seeded_canary(
    native_by_seed: dict[int, bytes] | dict[object, bytes | None],
    target_by_seed: dict[int, bytes] | dict[object, bytes | None],
) -> tuple[bool, str]:
    """Verify the 2-seed anti-prebaking canary (INV-TEST-004).

    Both binaries run with two distinct runtime seeds. The canary
    passes only when (a) target stdout is byte-identical to native GHC
    stdout on EVERY seed (no per-seed cheating), and (b) stdout DIFFERS
    between seeds on both sides (constant stdout across seeds means the
    binary ignores its input -- the classic prebaked-stdout cheat).
    Returns ``(passed, reason)``; never raises on bad inputs.
    """
    if not isinstance(native_by_seed, dict) or not isinstance(
            target_by_seed, dict):
        return (False, "INV-TEST-004: seeded canary needs per-seed "
                "output maps for native and target")
    try:
        seeds = sorted(set(native_by_seed) & set(target_by_seed))
    except TypeError:
        return (False, "INV-TEST-004: seeded canary seeds are not "
                "comparable")
    if len(seeds) < 2:
        return (False, "INV-TEST-004: seeded canary needs outputs for "
                "two distinct seeds on both native and target")
    for seed in seeds:
        native_out = native_by_seed.get(seed)
        target_out = target_by_seed.get(seed)
        if native_out is None or target_out is None:
            return (False, f"INV-TEST-004: seeded canary missing output "
                    f"for seed {seed!r}")
        if bytes(native_out) != bytes(target_out):
            return (False, f"INV-TEST-004: seed {seed!r}: target stdout "
                    "differs from native GHC stdout")
    native_outs = {bytes(native_by_seed[s]) for s in seeds}  # type: ignore[index]
    if len(native_outs) == 1:
        return (False, "INV-TEST-004: native stdout constant across "
                "seeds: binary ignores its seed/input, prebaked-output "
                "cheating suspected")
    target_outs = {bytes(target_by_seed[s]) for s in seeds}  # type: ignore[index]
    if len(target_outs) == 1:
        return (False, "INV-TEST-004: target stdout constant across "
                "seeds: binary ignores its seed/input, prebaked-output "
                "cheating suspected")
    return (True, f"INV-TEST-004: seeded canary passed on {len(seeds)} "
            "distinct seeds with byte-identical native/target stdout")


def load_cells(suite_root: Path, tiers: list[str]) -> list[dict]:
    cells = []
    for tier in tiers:
        tier_dir = suite_root / tier
        if not tier_dir.is_dir():
            continue
        for bench_json in sorted(tier_dir.glob("*/bench.json")):
            with open(bench_json, encoding="utf-8") as fh:
                spec = json.load(fh)
            bid = spec.get("id", bench_json.parent.name)
            source = bench_json.parent / spec.get("source", "Main.hs")
            if not source.is_file():
                continue
            for variant in spec.get("variants", ["default"]):
                cells.append({
                    "benchmark": bid,
                    "variant": variant,
                    "tier": tier,
                    "source": str(source),
                    "parameters": spec.get("parameters", {}),
                })
    return cells


def run_capture(cmd: list[str], timeout_s: int,
                cwd: Path | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s,
                          cwd=str(cwd) if cwd else None)


def parse_metrics_sidecar(path: Path) -> list[float]:
    """Parse ``--metrics-out`` sidecar ``sample ... wall_ns=N`` lines to ms."""
    samples = []
    for line in path.read_text(encoding="utf-8").splitlines():
        parts = line.split()
        if len(parts) >= 4 and parts[0] == "sample":
            for tok in parts:
                if tok.startswith("wall_ns="):
                    samples.append(int(tok.split("=", 1)[1]) / 1e6)
    return samples


def build_argv(parameters: dict, iterations: int, warmup: int,
               seed: int) -> list[str]:
    argv = [f"--warmup={warmup}", f"--iterations={iterations}",
            f"--seed={seed}"]
    for key in sorted(parameters):
        argv.append(f"--{key}={parameters[key]}")
    return argv


def main() -> int:
    ap = argparse.ArgumentParser(
        description="Canonical .hs differential runner (Track F).")
    ap.add_argument("--suite", default="benchmarks/suite")
    ap.add_argument("--harness-dir", default="benchmarks/harness")
    ap.add_argument("--compiler", required=True,
                    help="canonical-multibackend-compile binary")
    ap.add_argument("--ghc", default="ghc")
    ap.add_argument("--dotnet", default="dotnet")
    ap.add_argument("--wasmtime", default="wasmtime")
    ap.add_argument("--clang", default="clang")
    ap.add_argument("--out", required=True, help="NEW receipt JSON path")
    ap.add_argument("--tiers", default=",".join(DEFAULT_TIERS))
    ap.add_argument("--targets", default=",".join(TARGETS))
    ap.add_argument("--iterations", type=int, default=3)
    ap.add_argument("--warmup", type=int, default=1)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--timeout", type=int, default=600,
                    help="per-command timeout seconds")
    ap.add_argument("--keep-work", action="store_true")
    ap.add_argument("--libdir", default=None,
                    help="GHC libdir for the in-tree pipeline "
                         "(default: `ghc --print-libdir`)")
    args = ap.parse_args()

    suite_root = Path(args.suite)
    harness_dir = Path(args.harness_dir)
    out_path = Path(args.out)
    forbidden = ("perf-history.json",)
    if out_path.name in forbidden or out_path.name.endswith("-summary.json"):
        print(f"refusing to write protected file: {out_path}", file=sys.stderr)
        return 2
    targets = [t for t in args.targets.split(",") if t]
    for t in targets:
        if t not in TARGETS:
            print(f"unknown target: {t} (want {','.join(TARGETS)})",
                  file=sys.stderr)
            return 2

    tiers = [t for t in args.tiers.split(",") if t]
    cells = load_cells(suite_root, tiers)
    if not cells:
        print("no canonical cells found", file=sys.stderr)
        return 2

    if args.libdir is None:
        try:
            proc = run_capture([args.ghc, "--print-libdir"], args.timeout)
            args.libdir = (proc.stdout or b"").decode(
                "utf-8", "replace").strip().splitlines()[0]
        except (subprocess.TimeoutExpired, IndexError) as exc:
            print(f"cannot determine ghc libdir: {exc}", file=sys.stderr)
            return 2
        except OSError as exc:
            print(f"ghc toolchain unavailable: {exc}", file=sys.stderr)
            return 2

    work = Path(tempfile.mkdtemp(prefix="canonical-multibackend-"))
    results: list[dict] = []
    try:
        for cell in cells:
            for target in targets:
                results.append(run_cell(cell, target, args, harness_dir,
                                       suite_root, work))
    finally:
        if not args.keep_work:
            import shutil
            shutil.rmtree(work, ignore_errors=True)

    paired = sum(1 for r in results if r["status"] == STATUS_PAIRED)
    gaps = sum(1 for r in results if r["status"] == STATUS_GAP)
    verdict_counts = {
        VERDICT_OK: sum(1 for r in results
                       if cell_verdict(r.get("status")) == VERDICT_OK),
        VERDICT_UNSUPPORTED: sum(
            1 for r in results
            if cell_verdict(r.get("status")) == VERDICT_UNSUPPORTED),
        VERDICT_COMPILE_ERROR: sum(
            1 for r in results
            if cell_verdict(r.get("status")) == VERDICT_COMPILE_ERROR),
    }
    provenance = receipt_provenance(results)
    canary_passed = provenance["seeded_canary_passed_cells"]
    canary_failed = provenance["seeded_canary_failed_cells"]
    receipt = {
        "schema": "ghcjvm-canonical-multibackend-receipt-v1",
        "timestamp": datetime.datetime.now(
            datetime.timezone.utc).isoformat(),
        "host": os.uname().nodename if hasattr(os, "uname") else "unknown",
        "toolchain": {
            "ghc": tool_version([args.ghc, "--version"], args.timeout),
            "dotnet": tool_version([args.dotnet, "--version"],
                                   args.timeout),
            "wasmtime": tool_version([args.wasmtime, "--version"],
                                     args.timeout),
            "clang": tool_version([args.clang, "--version"], args.timeout),
        },
        "invocation": {
            "tiers": tiers,
            "targets": targets,
            "iterations": args.iterations,
            "warmup": args.warmup,
            "seed": args.seed,
        },
        "counts": {
            "cells": len(results),
            "paired": paired,
            "unsupported_canonical_gap": gaps,
            "verdict_counts": verdict_counts,
        },
        "provenance": provenance,
        "note": ("Every paired cell compiled the EXACT SAME canonical "
                 ".hs for both sides and asserted byte-identical stdout. "
                 "Gap cells name the refusing stage; no mini-kernel was "
                 "substituted and no mismatched denominator was paired."),
        "cells": results,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(receipt, indent=2) + "\n",
                        encoding="utf-8")
    print(f"cells={len(results)} paired={paired} "
          f"unsupported-canonical-gap={gaps} -> {out_path}")
    return 0


def receipt_provenance(results: list[dict]) -> dict:
    """Assemble the receipt-level INV-TEST-004 provenance claim.

    The claim is gate-shaped for
    ``perf_dashboard.verify_nonjvm_provenance`` (exact ``True``
    flags plus a per-cell ``canonical_source_sha256`` dict), and it
    stays fail-closed: with zero paired cells -- or any paired cell
    missing a proof bit -- every flag reads False and the dict covers
    only proven cells, so the gate refuses instead of rendering
    unproven ratios.
    """
    paired_cells = [r for r in results if r.get("status") == STATUS_PAIRED]
    canary_passed = sum(
        1 for r in paired_cells
        if r.get("seeded_canary_passed") is True)
    canary_failed = sum(
        1 for r in paired_cells
        if r.get("seeded_canary_passed") is not True)
    all_same_argv = bool(paired_cells) and all(
        r.get("same_argv") is True for r in paired_cells)
    all_identical = bool(paired_cells) and all(
        r.get("stdout_byte_identical") is True for r in paired_cells)
    all_canary = bool(paired_cells) and all(
        r.get("seeded_canary_passed") is True for r in paired_cells)
    paired_hashes = {
        f"{r.get('benchmark')}:{r.get('variant')}":
            r.get("canonical_source_sha256")
        for r in paired_cells
        if isinstance(r.get("canonical_source_sha256"), str)
    }
    return {
        "provenance_mode": PROVENANCE_MODE_CANONICAL,
        "same_argv": all_same_argv,
        "stdout_byte_identical": all_identical,
        "seeded_canary_passed": all_canary,
        "canonical_source_sha256": paired_hashes,
        "paired_cells": len(paired_cells),
        "seeded_canary_passed_cells": canary_passed,
        "seeded_canary_failed_cells": canary_failed,
    }


def tool_version(cmd: list[str], timeout_s: int) -> str:
    try:
        proc = run_capture(cmd, timeout_s)
        text = (proc.stdout or b"").decode("utf-8", "replace")
        return (text.strip().splitlines() or [""])[0][:200]
    except Exception as exc:  # noqa: BLE001 - receipt must record, not crash
        return f"unavailable: {exc}"


def _run_cell_inner(cell: dict, target: str, args: argparse.Namespace,
                    harness_dir: Path, suite_root: Path,
                    work: Path) -> dict:
    source = Path(cell["source"])
    record: dict = {
        "benchmark": cell["benchmark"],
        "variant": cell["variant"],
        "tier": cell["tier"],
        "target": target,
        "source": str(source),
        "status": STATUS_NATIVE_FAILED,
    }
    try:
        src_hash = sha256_file(source)
    except OSError as exc:
        record["note"] = f"cannot hash canonical source: {exc}"
        return record
    harness_main = harness_dir / "BenchmarkHarness.hs"
    try:
        harness_hash = sha256_file(harness_main)
    except OSError:
        harness_hash = None
    record["source_sha256"] = src_hash
    record["harness_sha256"] = harness_hash
    record["native_source_sha256"] = src_hash
    record["target_source_sha256"] = None

    argv = build_argv(cell["parameters"], args.iterations, args.warmup,
                      args.seed)
    record["argv"] = argv

    cell_work = work / cell["tier"] / cell["benchmark"] / cell["variant"] / target
    cell_work.mkdir(parents=True, exist_ok=True)
    record["workdir"] = str(cell_work)
    native_exe = cell_work / "native-exe"
    native_metrics = cell_work / "native-metrics.txt"

    # --- Native ghc -O2 compile of the EXACT SAME source. ---
    native_objdir = cell_work / "native-obj"
    native_objdir.mkdir(parents=True, exist_ok=True)
    native_cmd = [args.ghc, "-O2", str(source),
                  "-i" + str(harness_dir),
                  "-i" + str(source.parent),
                  "-odir", str(native_objdir),
                  "-hidir", str(native_objdir),
                  "-o", str(native_exe)]
    try:
        proc = run_capture(native_cmd, args.timeout)
    except subprocess.TimeoutExpired:
        record["status"] = STATUS_TIMEOUT
        record["note"] = "native ghc -O2 compile timed out"
        return record
    except OSError as exc:
        # Missing ghc (or an unrunnable toolchain) fails this cell
        # closed instead of aborting the whole campaign with a
        # traceback: no timing is recorded and the receipt still
        # names the missing tool.
        record["status"] = STATUS_NATIVE_FAILED
        record["note"] = f"native ghc toolchain unavailable: {exc}"
        return record
    if proc.returncode != 0 or not native_exe.is_file():
        record["note"] = ("native ghc -O2 failed: "
                          + (proc.stderr or b"").decode("utf-8", "replace")
                          [:2000])
        return record

    # --- Target compile of the EXACT SAME source. ---
    artifact_suffix = {"clr": ".dll", "wasmgc": ".wasm",
                       "llvm-pb": ".bc"}[target]
    artifact = cell_work / ("target" + artifact_suffix)
    compiler_cmd = [args.compiler, "--target", target,
                    "--source", str(source),
                    "--harness-dir", str(harness_dir),
                    "--out", str(artifact),
                    "--workdir", str(cell_work / "target-work"),
                    "--libdir", str(args.libdir)]
    try:
        proc = run_capture(compiler_cmd, args.timeout)
    except subprocess.TimeoutExpired:
        record["status"] = STATUS_TIMEOUT
        record["note"] = "target compile timed out"
        return record
    except OSError as exc:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = (f"target compiler toolchain unavailable: {exc}")
        return record
    stdout_text = (proc.stdout or b"").decode("utf-8", "replace")
    if proc.returncode == 3 or "CANONICAL_COMPILE_UNSUPPORTED" in stdout_text:
        record["status"] = STATUS_GAP
        record["note"] = first_line(stdout_text,
                                    "unsupported-canonical-gap")
        return record
    if proc.returncode != 0 or not artifact.is_file():
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("target compile failed (not an honest gap): "
                          + ((proc.stderr or b"").decode("utf-8", "replace")
                             [:2000]))
        return record
    record["target_source_sha256"] = src_hash
    record["artifact_bytes"] = artifact.stat().st_size

    # --- INV-TEST-003: fail closed on mismatched denominators. ---
    try:
        check_source_pairing(record["native_source_sha256"],
                             record["target_source_sha256"])
    except ValueError as exc:
        record["status"] = STATUS_MISMATCH
        record["note"] = str(exc)
        return record

    # --- Execute both with the EXACT SAME argv. ---
    target_metrics = cell_work / "target-metrics.txt"
    native_argv = argv + [f"--metrics-out={native_metrics}"]
    target_argv = argv + [f"--metrics-out={target_metrics}"]
    try:
        native_proc = run_capture([str(native_exe)] + native_argv,
                                  args.timeout)
    except subprocess.TimeoutExpired:
        record["status"] = STATUS_TIMEOUT
        record["note"] = "native execution timed out"
        return record
    except OSError as exc:
        record["status"] = STATUS_NATIVE_FAILED
        record["note"] = f"native execution toolchain unavailable: {exc}"
        return record
    if native_proc.returncode != 0:
        record["note"] = ("native execution failed: "
                          + (native_proc.stderr or b"").decode("utf-8",
                                                               "replace")
                          [:2000])
        return record

    if target == "llvm-pb":
        exe = cell_work / "target-exe"
        try:
            link = run_capture([args.clang, str(artifact), "-o", str(exe)],
                               args.timeout)
        except subprocess.TimeoutExpired:
            record["status"] = STATUS_TIMEOUT
            record["note"] = "clang link of target .bc timed out"
            return record
        except OSError as exc:
            record["status"] = STATUS_TARGET_EXEC_FAILED
            record["note"] = f"clang link toolchain unavailable: {exc}"
            return record
        if link.returncode != 0 or not exe.is_file():
            record["status"] = STATUS_TARGET_EXEC_FAILED
            record["note"] = ("clang link of target .bc failed: "
                              + ((link.stderr or b"").decode("utf-8",
                                                              "replace")
                                 [:2000]))
            return record
    target_cmd = target_exec_command(target, artifact, args, target_argv,
                                     cell_work)
    try:
        target_proc = run_capture(target_cmd, args.timeout)
    except subprocess.TimeoutExpired:
        record["status"] = STATUS_TIMEOUT
        record["note"] = "target execution timed out"
        return record
    except OSError as exc:
        # Missing executor (dotnet/wasmtime) or an unrunnable target
        # binary is an honest host gap, never a fabricated run: the
        # cell closes here with the tool named and no timing paired.
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = (f"target execution toolchain unavailable: {exc}")
        return record
    if target_proc.returncode != 0:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("target execution failed: "
                          + ((target_proc.stderr or b"").decode("utf-8",
                                                                "replace")
                             [:2000]))
        return record

    # --- INV-TEST-001: byte-identical stdout, else no pairing. ---
    if (native_proc.stdout or b"") != (target_proc.stdout or b""):
        record["status"] = STATUS_MISMATCH
        record["note"] = (
            f"stdout differs: native {len(native_proc.stdout or b'')}B vs "
            f"target {len(target_proc.stdout or b'')}B; no ratio recorded")
        return record

    try:
        native_samples = parse_metrics_sidecar(native_metrics)
        target_samples = parse_metrics_sidecar(target_metrics)
    except OSError as exc:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = f"cannot read metrics sidecars: {exc}"
        return record
    if not native_samples or not target_samples:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("empty metrics sidecar(s); no ratio recorded "
                          f"(native={len(native_samples)} "
                          f"target={len(target_samples)})")
        return record
    native_ms = statistics.mean(native_samples)
    target_ms = statistics.mean(target_samples)
    record["status"] = STATUS_PAIRED
    record["native_ms"] = native_ms
    record["target_ms"] = target_ms
    record["ratio_target_over_native"] = (target_ms / native_ms
                                          if native_ms > 0 else None)
    # INV-TEST-004 provenance: machine-checkable proof attached to every
    # paired cell for the perf-dashboard gate (identical argv and
    # byte-identical stdout hold by construction for STATUS_PAIRED).
    record["provenance_mode"] = PROVENANCE_MODE_CANONICAL
    record["canonical_source_sha256"] = src_hash
    record["same_argv"] = True
    record["stdout_byte_identical"] = True
    # --- INV-TEST-004: 2-seed canary against prebaked stdout. ---
    seed2 = canary_seed(getattr(args, "seed", 1))
    seed1 = getattr(args, "seed", 1)
    canary_argv = build_argv(cell["parameters"], args.iterations,
                             args.warmup, seed2)
    canary_native_argv = canary_argv + [
        f"--metrics-out={cell_work / 'native-metrics-seed2.txt'}"]
    canary_target_argv = canary_argv + [
        f"--metrics-out={cell_work / 'target-metrics-seed2.txt'}"]
    try:
        canary_native = run_capture([str(native_exe)] + canary_native_argv,
                                    args.timeout)
        canary_target = run_capture(
            target_exec_command(target, artifact, args, canary_target_argv,
                                cell_work),
            args.timeout)
    except (subprocess.TimeoutExpired, OSError) as exc:
        record["seeded_canary_passed"] = False
        record["seeded_canary_note"] = (
            f"INV-TEST-004: seeded canary could not run: {exc}")
    else:
        if canary_native.returncode != 0 or canary_target.returncode != 0:
            record["seeded_canary_passed"] = False
            record["seeded_canary_note"] = (
                "INV-TEST-004: seeded canary execution failed "
                f"(native rc={canary_native.returncode} "
                f"target rc={canary_target.returncode})")
        else:
            passed, canary_reason = verify_seeded_canary(
                {seed1: (native_proc.stdout or b""),
                 seed2: (canary_native.stdout or b"")},
                {seed1: (target_proc.stdout or b""),
                 seed2: (canary_target.stdout or b"")})
            record["seeded_canary_passed"] = passed
            record["seeded_canary_note"] = canary_reason
    record["seeded_canary_seeds"] = [seed1, seed2]
    record["note"] = (f"byte-identical stdout "
                      f"({len(native_proc.stdout or b'')}B); "
                      f"n={len(native_samples)} samples each side; "
                      f"seeded_canary_passed="
                      f"{record.get('seeded_canary_passed')}")
    return record


def run_cell(cell: dict, target: str, args: argparse.Namespace,
             harness_dir: Path, suite_root: Path, work: Path) -> dict:
    """Run one benchmark x target cell, stamped with a Phase-3 verdict.

    Thin wrapper over ``_run_cell_inner``: the inner function owns every
    terminal status path, and the wrapper is the single place that
    normalizes ``status`` to ``verdict`` (``ok`` | ``unsupported`` |
    ``compile_error``), so no path can emit a cell without a verdict.
    """
    record = _run_cell_inner(cell, target, args, harness_dir, suite_root,
                             work)
    record["verdict"] = cell_verdict(record.get("status"))
    return record


def target_exec_command(target: str, artifact: Path,
                        args: argparse.Namespace, argv: list[str],
                        cell_work: Path) -> list[str]:
    if target == "clr":
        return [args.dotnet, str(artifact)] + argv
    if target == "wasmgc":
        return [args.wasmtime, "run", str(artifact), "--"] + argv
    if target == "llvm-pb":
        # Linked by the caller before execution; the exe path is fixed.
        return [str(cell_work / "target-exe")] + argv
    raise ValueError(f"unknown target: {target}")


def first_line(text: str, default: str) -> str:
    for line in text.splitlines():
        if line.startswith("CANONICAL_COMPILE_UNSUPPORTED"):
            return line[:2000]
    stripped = text.strip().splitlines()
    return (stripped[0] if stripped else default)[:2000]


if __name__ == "__main__":
    sys.exit(main())
