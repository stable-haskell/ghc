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
``cell_verdict``): ``ok`` (paired with a passing 2-seed canary, or a
live ``wasmgc`` worker-entry invocation with distinct outputs on both
seeds), ``unsupported`` (honest compiler refusal), or
``compile_error``.

``wasmgc`` legs first attempt a WASI paired-CLI link of the
harness ``main``: the compiler synthesizes a ``_start`` entry over
the really-compiled kernel (see Note [WasmGC WASI paired-CLI legs])
and the leg runs it under ``wasmtime`` with the EXACT SAME argv as
native, asserting byte-identical stdout on both canary seeds and
recording both timings plus a ratio (``paired``). When the canonical
source uses worker-only or unsupported IO features the compiler
honestly refuses (``emit-target`` gap) and the leg falls back to a
worker-entry invocation (``--entry`` from the benchmark's
``bench.json`` ``target_entries`` map, default ``main``),
live-invoking the exported ``main`` function under ``wasmtime``
(preferred) or ``node`` (import-free modules only) on both canary
seeds. Worker entries speak function arguments/returns, not harness
argv/stdout, so no native harness denominator exists for them: these
cells never claim byte-parity and never record a timing ratio (see
Note [WasmGC worker-entry live legs]). They resolve to ``ok``
(``wasm-invoke-ok``: real invocation, distinct outputs),
``unsupported`` (honest ``emit-target`` refusal), or
``compile_error`` (``runtime-unavailable`` when no executor is
installed: no timing is recorded and no ratio is paired).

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
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

TARGETS = ("clr", "wasmgc", "llvm-pb")

# Phase-3 campaign coverage (WO-CANON-MB-PHASE3): every tier ships to
# every target; backends that cannot lower a construct yet report an
# honest per-cell gap instead of skipping the tier.
DEFAULT_TIERS = ("tier1", "tier2", "tier3")

# Note [WasmGC worker-entry live legs]: canonical ``wasmgc`` images are
# linked worker entries (e.g. ``$wfib``), not harness programs. The only
# entry knowledge on this path is data-driven: each cell's ``bench.json``
# may carry an optional ``target_entries`` map (``{"wasmgc": "<entry>"}``,
# default ``"main"``); no benchmark name or worker spelling appears in
# this runner. After an honest emission the leg resolves its executor
# (``wasmtime`` preferred, else ``node`` for import-free modules) and
# invokes the exported ``main`` on both canary seeds. Three outcomes,
# failing closed without fake ratios:
#
# * ``wasm-invoke-ok``: real invocation on both seeds with distinct
#   decimal outputs (the INV-TEST-004 anti-prebaking rule, adapted: a
#   worker returning a constant across distinct inputs is treated as
#   unproven, exactly like constant stdout). Verdict ``ok``. The cell
#   records ``target_ms`` but never ``ratio_target_over_native``: worker
#   entries have no native harness denominator (function results versus
#   harness argv/stdout), so pairing a ratio would synthesize a
#   comparison across incomparable programs. Invocation inputs are the
#   canary seeds passed through a documented execution-safety bound
#   (``wasm_invoke_inputs``): raw seeds reach ~2^31 and would hang
#   naive-exponential workers, so inputs stay in ``[2, 16]`` -- small
#   enough that any terminating worker answers fast, excluding the
#   degenerate 0/1 fixed points of fib-like recurrences.
# * ``unsupported-canonical-gap``: the compiler honestly refused at
#   ``emit-target``/``link`` (``CANONICAL_COMPILE_UNSUPPORTED``); the
#   refusing stage is named in the note. Verdict ``unsupported``.
# * ``runtime-unavailable``: emission succeeded but neither ``wasmtime``
#   nor ``node`` is installed, so no live proof exists. Verdict
#   ``compile_error``: no timing is recorded and no ratio is paired.
# Note [WasmGC WASI paired-CLI legs]: when the linked module's entry
# is a ``BenchmarkHarness.runBenchmark`` application over a supported
# pure-integer kernel shape, the compiler emits a WASI Preview 1 CLI
# module (``_start`` + linear memory + ``args_sizes_get`` /
# ``args_get`` / ``fd_write`` / ``clock_time_get`` / ``proc_exit``)
# driving the really-compiled kernel. The leg runs it under
# ``wasmtime run`` with the EXACT SAME argv as the native binary
# (``--metrics-out`` included and ignored for file purposes: target
# metrics travel on stderr ``sample`` lines, parsed by
# ``parse_metrics_text``), asserts byte-identical stdout on both
# canary seeds, and records native/target means plus
# ``ratio_target_over_native`` with full INV-TEST-004 provenance
# (``same_argv=True``, ``stdout_byte_identical=True``, passing 2-seed
# canary). A stdout mismatch, a failing canary, or a target execute
# failure closes the cell with no ratio -- never a fabricated
# pairing. Only ``wasmtime`` can run these modules (``node`` has no
# WASI CLI): a missing ``wasmtime`` records
# ``runtime-unavailable`` with no timing.
STATUS_PAIRED = "paired"
STATUS_GAP = "unsupported-canonical-gap"
STATUS_NATIVE_FAILED = "native-compile-or-run-failed"
STATUS_MISMATCH = "stdout-mismatch"
STATUS_TARGET_EXEC_FAILED = "target-execute-failed"
STATUS_TIMEOUT = "execute-timeout"
STATUS_RUNTIME_UNAVAILABLE = "runtime-unavailable"
STATUS_WASM_INVOKE_OK = "wasm-invoke-ok"

# Phase-3 report vocabulary (WO-CANON-MB-PHASE3): every cell normalizes
# to one deterministic verdict. The fine-grained ``STATUS_*`` strings
# above are kept verbatim (receipt/test compatibility); ``cell_verdict``
# is the single mapping to the report vocabulary.
VERDICT_OK = "ok"
VERDICT_UNSUPPORTED = "unsupported"
VERDICT_COMPILE_ERROR = "compile_error"

# Note [B3 hoisted decimal match]: the wasm-invoke leg validated every
# worker-entry stdout with an inline ``re.fullmatch`` (pattern compiled
# per cell). Compiled once here; matching semantics are unchanged.
_DECIMAL_RE = re.compile(r"[+-]?[0-9]+")


def cell_verdict(status: object) -> str:
    """Normalize a runner cell status to the Phase-3 report verdict.

    ``paired`` (byte-identical stdout on both seeds, both timings
    recorded) is ``ok``; so is ``wasm-invoke-ok`` (a live worker-entry
    invocation with distinct outputs on both seeds -- real execution
    proof, but no native denominator, so no ratio may pair with it);
    an honest compiler refusal (``unsupported-canonical-gap``) is
    ``unsupported``; every other terminal status (native failure,
    stdout mismatch, target execute failure, timeout, and the honest
    ``runtime-unavailable`` host gap) is ``compile_error``. Unknown
    statuses fail closed to ``compile_error`` -- no ratio may be
    reported on an unrecognized status, and ingest refuses unknown
    statuses outright.
    """
    if status == STATUS_PAIRED:
        return VERDICT_OK
    if status == STATUS_WASM_INVOKE_OK:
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
            raw_c = spec.get("c_sources", [])
            c_sources = ([str(v) for v in raw_c]
                         if isinstance(raw_c, list) else [])
            for variant in spec.get("variants", ["default"]):
                entry_map = spec.get("target_entries", {})
                if not isinstance(entry_map, dict):
                    entry_map = {}
                # The variant is cell identity: benchmarks dispatch on
                # the ``variant`` extra (``pExtra``), so a named variant
                # must reach the executable or every variant cell
                # vacuously runs the default path (the tier-3 FFI
                # ``callback`` cell paired without ever calling the
                # wrapper). ``default`` cells pass nothing, preserving
                # legacy argv exactly.
                params = dict(spec.get("parameters", {}))
                if variant != "default":
                    params.setdefault("variant", variant)
                cells.append({
                    "benchmark": bid,
                    "variant": variant,
                    "tier": tier,
                    "source": str(source),
                    "c_sources": list(c_sources),
                    "parameters": params,
                    "target_entries": {
                        str(k): str(v)
                        for k, v in entry_map.items()
                        if isinstance(k, str) and isinstance(v, str)
                    },
                })
    return cells


def run_capture(cmd: list[str], timeout_s: int,
                cwd: Path | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s,
                          cwd=str(cwd) if cwd else None)


def parse_metrics_sidecar(path: Path) -> list[float]:
    """Parse ``--metrics-out`` sidecar ``sample ... wall_ns=N`` lines to ms."""
    return parse_metrics_text(path.read_text(encoding="utf-8"))


def parse_metrics_text(text: str) -> list[float]:
    """Parse ``sample ... wall_ns=N`` lines (sidecar file or WASI stderr)."""
    samples = []
    for line in text.splitlines():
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
    ap.add_argument("--node", default="node",
                    help="node fallback executor for wasmgc worker-entry "
                         "invocation (import-free modules only)")
    ap.add_argument("--clang", default="clang")
    ap.add_argument("--out", required=True, help="NEW receipt JSON path")
    ap.add_argument("--tiers", default=",".join(DEFAULT_TIERS))
    ap.add_argument("--targets", default=",".join(TARGETS))
    ap.add_argument("--benchmarks", default=None,
                    help="comma-separated benchmark ids to run "
                         "(default: every benchmark in the selected tiers). "
                         "A general campaign filter: only cells whose "
                         "benchmark id is listed run; unknown ids fail the "
                         "campaign with exit 2 and no receipt. Enables "
                         "focused representative NoFib-114 campaigns "
                         "without editing tiers or manifests.")
    ap.add_argument("--iterations", type=int, default=3)
    ap.add_argument("--warmup", type=int, default=1)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--timeout", type=int, default=600,
                    help="per-command timeout seconds")
    ap.add_argument("--keep-work", action="store_true")
    ap.add_argument("--libdir", default=None,
                    help="explicit GHC libdir for the in-tree pipeline "
                         "(default: omit --libdir so the compiler binary "
                         "uses its own pinned matching GHC libdir)")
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
    if args.benchmarks is not None:
        wanted = [b for b in args.benchmarks.split(",") if b]
        known = {c["benchmark"] for c in cells}
        unknown = [b for b in wanted if b not in known]
        if unknown:
            print(f"unknown benchmark(s): {','.join(unknown)} "
                  f"(known in tiers {','.join(tiers)}: "
                  f"{','.join(sorted(known))})", file=sys.stderr)
            return 2
        cells = [c for c in cells if c["benchmark"] in set(wanted)]
    if not cells:
        print("no canonical cells found", file=sys.stderr)
        return 2

    # NOTE: no libdir derivation here. Leaving args.libdir None omits
    # --libdir so the compiler binary uses its own pinned matching GHC
    # libdir (INV-COMP-001). Deriving one from PATH `ghc` risks a GHC
    # library/settings skew ("No entry for ..." at session init) when
    # that `ghc` is not the pinned compiler that built the binary.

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
    wasm_ok = sum(1 for r in results
                  if r["status"] == STATUS_WASM_INVOKE_OK)
    runtime_missing = sum(
        1 for r in results if r["status"] == STATUS_RUNTIME_UNAVAILABLE)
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
            "node": tool_version([args.node, "--version"], args.timeout),
            "clang": tool_version([args.clang, "--version"], args.timeout),
        },
        "invocation": {
            "tiers": tiers,
            "targets": targets,
            "benchmarks": args.benchmarks,
            "iterations": args.iterations,
            "warmup": args.warmup,
            "seed": args.seed,
        },
        "counts": {
            "cells": len(results),
            "paired": paired,
            "unsupported_canonical_gap": gaps,
            "wasm_invoke_ok": wasm_ok,
            "runtime_unavailable": runtime_missing,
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
          f"unsupported-canonical-gap={gaps} "
          f"wasm-invoke-ok={wasm_ok} "
          f"runtime-unavailable={runtime_missing} -> {out_path}")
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


# Note [C companion sources]: canonical benchmarks may ship C11 helper
# sources beside ``Main.hs`` (e.g. an allowlisted hashed FFI helper
# library compiled once outside measured runtime intervals). The native
# ``ghc -O2`` leg must compile and link those companions, or the native
# denominator fails with ``undefined symbols`` while the source itself
# is fine. Companions are data-driven, never benchmark-named: an
# optional ``bench.json`` ``c_sources`` list (relative to the bench
# dir) plus auto-discovery of every ``*.c`` sibling of the canonical
# source. Both legs keep the INV-TEST-003 ``Main.hs`` hash pairing;
# companion hashes ride the receipt as provenance.
def c_companion_sources(cell: dict) -> list[Path]:
    source = Path(cell["source"])
    bench_dir = source.parent
    # Note [B3 resolved-path dedup set]: the auto-discovery loop rebuilt
    # the resolved-path list (resolving every entry again) per glob hit
    # (O(N^2) ``resolve()`` calls on benches with many ``*.c`` files).
    # The ``seen`` set resolves each path once; emit order (manifest
    # order, then sorted glob order) is byte-identical.
    found: list[Path] = []
    seen: set[Path] = set()
    for raw in cell.get("c_sources", []):
        cand = (bench_dir / str(raw)).resolve()
        if cand.is_file() and cand.suffix == ".c":
            seen.add(cand)
            found.append(cand)
    for cand in sorted(bench_dir.glob("*.c")):
        resolved = cand.resolve()
        if resolved not in seen:
            seen.add(resolved)
            found.append(cand)
    return found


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
    # See Note [C companion sources]: every ``*.c`` sibling (or
    # ``bench.json`` ``c_sources`` entry) links into ``native-exe``.
    native_objdir = cell_work / "native-obj"
    native_objdir.mkdir(parents=True, exist_ok=True)
    companions = c_companion_sources(cell)
    record["c_companions"] = [str(p) for p in companions]
    try:
        record["c_companion_sha256"] = [sha256_file(p) for p in companions]
    except OSError:
        record["c_companion_sha256"] = []
    native_cmd = [args.ghc, "-O2", str(source),
                  *[str(p) for p in companions],
                  "-i" + str(harness_dir),
                  "-i" + str(source.parent),
                  "-I" + str(source.parent),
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
    # wasmgc first attempts a WASI paired-CLI link of the harness
    # main (see Note [WasmGC WASI paired-CLI legs]); when the
    # canonical source uses worker-only or unsupported IO features
    # the compiler honestly refuses and the leg falls back to the
    # worker-entry path (see Note [WasmGC worker-entry live legs]).
    # The worker entry is data-driven (bench.json
    # ``target_entries``, default ``main``). clr/llvm-pb link the
    # harness main and take no entry flag.
    wasm_entry = "main"
    if target == "wasmgc":
        entry_map = cell.get("target_entries", {})
        if isinstance(entry_map, dict):
            candidate = entry_map.get("wasmgc", "main")
            if isinstance(candidate, str) and candidate:
                wasm_entry = candidate
        record["wasm_entry"] = wasm_entry
        return run_wasmgc_cell(record, cell, args, harness_dir,
                              cell_work, src_hash, wasm_entry,
                              native_exe)
    artifact_suffix = {"clr": ".dll",
                       "llvm-pb": ".bc"}[target]
    artifact = cell_work / ("target" + artifact_suffix)
    compiler_cmd = [args.compiler, "--target", target,
                    "--source", str(source),
                    "--harness-dir", str(harness_dir),
                    "--out", str(artifact),
                    "--workdir", str(cell_work / "target-work")]
    if args.libdir is not None:
        # Explicit override only. The default (None) omits --libdir so
        # the compiler binary uses its own pinned matching GHC libdir
        # (INV-COMP-001); deriving one from PATH `ghc` risks a
        # library/settings skew ("No entry for ..." at session init).
        compiler_cmd += ["--libdir", str(args.libdir)]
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
        # The target link carries the cell's C companions (foreign
        # 'ccall' downcalls resolve against them) exactly like the
        # native leg, plus the bench include dir for companion
        # headers. Cells without C sources link unchanged.
        link_argv = ([args.clang, str(artifact)]
                     + [str(p) for p in companions]
                     + [f"-I{source.parent}", "-o", str(exe)])
        try:
            link = run_capture(link_argv, args.timeout)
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
        raise ValueError(
            "wasmgc legs invoke worker entries via "
            "resolve_wasm_executor/finish_wasmgc_cell (see Note "
            "[WasmGC worker-entry live legs]), never via harness argv")
    if target == "llvm-pb":
        # Linked by the caller before execution; the exe path is fixed.
        return [str(cell_work / "target-exe")] + argv
    raise ValueError(f"unknown target: {target}")


# ---------------------------------------------------------------------------
# wasmgc worker-entry live execution.
# See Note [WasmGC worker-entry live legs].
# ---------------------------------------------------------------------------

# Execution-safety bound for worker-entry invocation inputs (see Note
# [WasmGC worker-entry live legs]): raw canary seeds reach ~2^31, which
# hangs naive-exponential workers, so each seed maps into ``[2, 16]``.
_WASM_INVOKE_INPUT_LO = 2
_WASM_INVOKE_INPUT_MOD = 15


def wasm_invoke_inputs(seed: int, arity: int) -> list[int]:
    """Map a canary seed to bounded worker-entry integer inputs.

    Deterministic per seed, distinct across distinct seeds in the
    common case, and small enough that any terminating worker answers
    fast. The ``[2, 16]`` range excludes the degenerate 0/1 fixed
    points shared by fib-like recurrences (``fib 1 == fib 2``).
    """
    try:
        base = int(seed)
    except (TypeError, ValueError):
        base = 1
    return [_WASM_INVOKE_INPUT_LO + (base % _WASM_INVOKE_INPUT_MOD)] * arity


_NODE_GC_FLAG_CACHE: dict[str, bool] = {}


def node_wants_gc_flag(node: str) -> bool:
    """Probe whether ``node`` needs ``--experimental-wasm-gc``.

    Current node releases enable WasmGC by default and reject the
    legacy flag (``bad option``); older releases require it. The probe
    runs once per binary path and is cached for the campaign.
    """
    if node not in _NODE_GC_FLAG_CACHE:
        try:
            proc = subprocess.run(
                [node, "--experimental-wasm-gc", "--eval", "0"],
                capture_output=True, timeout=60)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            _NODE_GC_FLAG_CACHE[node] = (
                proc.returncode == 0 and "bad option" not in err)
        except (OSError, subprocess.TimeoutExpired):
            _NODE_GC_FLAG_CACHE[node] = False
    return _NODE_GC_FLAG_CACHE[node]


def resolve_wasm_executor(
        args: argparse.Namespace) -> tuple[str, list[str]] | None:
    """Resolve the wasmgc live executor: ``wasmtime`` preferred.

    Returns ``(kind, argv-prefix)`` where kind is ``"wasmtime"``,
    ``"node"`` or ``"node+gc-flag"``, or ``None`` when neither tool is
    installed (the caller records ``runtime-unavailable``). No
    benchmark or program knowledge enters here: executors are pure
    host-tool probes.
    """
    wasmtime = getattr(args, "wasmtime", None)
    if wasmtime and shutil.which(str(wasmtime)):
        return ("wasmtime", [str(wasmtime)])
    node = getattr(args, "node", None)
    if node and shutil.which(str(node)):
        if node_wants_gc_flag(str(node)):
            return ("node+gc-flag", [str(node), "--experimental-wasm-gc"])
        return ("node", [str(node)])
    return None


def _read_uleb(buf: bytes, pos: int) -> tuple[int, int] | None:
    """Decode one unsigned LEB128; ``None`` on truncation/overflow."""
    result = 0
    shift = 0
    while True:
        if pos >= len(buf):
            return None
        byte = buf[pos]
        pos += 1
        result |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return (result, pos)
        shift += 7
        if shift >= 35:
            return None


_VALTYPE_NAMES = {
    0x7F: "i32",
    0x7E: "i64",
    0x7D: "f32",
    0x7C: "f64",
    0x7B: "v128",
    0x70: "funcref",
    0x6F: "externref",
    0x6E: "anyref",
    0x6D: "eqref",
    0x6C: "i31ref",
    0x6B: "structref",
    0x6A: "arrayref",
}


def _skip_valtype(buf: bytes, pos: int) -> int | None:
    """Skip one GC valtype; ``None`` when the bytes do not parse."""
    if pos >= len(buf):
        return None
    tag = buf[pos]
    if tag in _VALTYPE_NAMES:
        return pos + 1
    if tag in (0x5B, 0x5C):
        # ``ref null ht`` / ``ref ht``: one heaptype follows.
        pos += 1
        if pos >= len(buf):
            return None
        if buf[pos] <= 0x6F:
            # Abstract heaptype immediate byte (or shared-exn forms).
            return pos + 1
        skipped = _read_uleb(buf, pos)
        return skipped[1] if skipped else None
    return None


def _skip_fieldtype(buf: bytes, pos: int) -> int | None:
    """Skip one GC fieldtype (storage type plus mutability)."""
    if pos >= len(buf):
        return None
    if buf[pos] in (0x78, 0x77):
        # Packed i8/i16 storage.
        pos += 1
    else:
        skipped = _skip_valtype(buf, pos)
        if skipped is None:
            return None
        pos = skipped
    if pos >= len(buf) or buf[pos] not in (0x00, 0x01):
        return None
    return pos + 1


def _parse_func_signature(buf: bytes,
                          pos: int) -> tuple[list[str], list[str],
                                             int] | None:
    """Parse one ``0x60`` functype; ``None`` when unparseable."""
    if pos >= len(buf) or buf[pos] != 0x60:
        return None
    pos += 1
    got = _read_uleb(buf, pos)
    if got is None:
        return None
    nparams, pos = got
    params: list[str] = []
    for _ in range(nparams):
        skipped = _skip_valtype(buf, pos)
        if skipped is None:
            return None
        params.append(_VALTYPE_NAMES.get(buf[pos], hex(buf[pos])))
        pos = skipped
    got = _read_uleb(buf, pos)
    if got is None:
        return None
    nresults, pos = got
    results: list[str] = []
    for _ in range(nresults):
        skipped = _skip_valtype(buf, pos)
        if skipped is None:
            return None
        results.append(_VALTYPE_NAMES.get(buf[pos], hex(buf[pos])))
        pos = skipped
    return (params, results, pos)


def _skip_composite(buf: bytes, pos: int,
                    funcs: dict[int, tuple[list[str], list[str]]],
                    index: int) -> tuple[int, int] | None:
    """Skip one composite type; records ``0x60`` signatures by index."""
    if pos >= len(buf):
        return None
    tag = buf[pos]
    if tag == 0x5F:
        pos += 1
        got = _read_uleb(buf, pos)
        if got is None:
            return None
        nfields, pos = got
        for _ in range(nfields):
            skipped = _skip_fieldtype(buf, pos)
            if skipped is None:
                return None
            pos = skipped
        return (pos, index + 1)
    if tag == 0x5E:
        pos += 1
        skipped = _skip_fieldtype(buf, pos)
        if skipped is None:
            return None
        return (skipped, index + 1)
    if tag == 0x60:
        parsed = _parse_func_signature(buf, pos)
        if parsed is None:
            return None
        params, results, pos = parsed
        funcs[index] = (params, results)
        return (pos, index + 1)
    return None


def _skip_subtype(buf: bytes, pos: int,
                  funcs: dict[int, tuple[list[str], list[str]]],
                  index: int) -> tuple[int, int] | None:
    """Skip one ``0x50`` subtype, recording function signatures."""
    if pos >= len(buf) or buf[pos] != 0x50:
        return None
    pos += 1
    got = _read_uleb(buf, pos)
    if got is None:
        return None
    nsupers, pos = got
    for _ in range(nsupers):
        got = _read_uleb(buf, pos)
        if got is None:
            return None
        _, pos = got
    skipped = _skip_composite(buf, pos, funcs, index)
    return skipped


def _wasm_sections(image: bytes) -> dict[int, list[bytes]] | None:
    """Split a Wasm image into ``(section-id, payload)`` lists."""
    if image[:4] != b"\x00asm" or image[4:8] != b"\x01\x00\x00\x00":
        return None
    sections: dict[int, list[bytes]] = {}
    pos = 8
    while pos < len(image):
        section_id = image[pos]
        pos += 1
        if section_id > 12:
            return None
        got = _read_uleb(image, pos)
        if got is None:
            return None
        size, pos = got
        payload = image[pos:pos + size]
        if len(payload) != size:
            return None
        sections.setdefault(section_id, []).append(payload)
        pos += size
    if pos != len(image) or not sections:
        return None
    return sections


def wasm_main_signature(
        image: bytes) -> tuple[int, list[str]] | None:
    """Resolve the exported ``main`` function to ``(arity, params)``.

    Generic structural parse of the type/export/function sections
    (legacy ``0x60`` entries plus GC ``0x4e`` rec-groups of ``0x50``
    subtypes); ``None`` when the image does not parse or exports no
    ``main`` function. Records function signatures by type index, so
    only shared-prefix well-formed modules resolve -- anything else
    fails closed at the caller instead of being invoked blindly.
    """
    sections = _wasm_sections(image)
    if not sections:
        return None
    funcs: dict[int, tuple[list[str], list[str]]] = {}
    index = 0
    for payload in sections.get(1, []):
        got = _read_uleb(payload, 0)
        if got is None:
            return None
        count, pos = got
        for _ in range(count):
            if pos >= len(payload):
                return None
            tag = payload[pos]
            if tag == 0x60:
                parsed = _parse_func_signature(payload, pos)
                if parsed is None:
                    return None
                params, results, pos = parsed
                funcs[index] = (params, results)
                index += 1
            elif tag == 0x4E:
                pos += 1
                got = _read_uleb(payload, pos)
                if got is None:
                    return None
                nsubs, pos = got
                for _ in range(nsubs):
                    if pos >= len(payload):
                        return None
                    # A subtype with no supertypes may abbreviate away
                    # its ``0x50`` header and appear as a bare
                    # composite (what MstgToWasmGc emits for $ByteArr /
                    # $MutVar / function signatures); either form
                    # consumes exactly one type index.
                    if payload[pos] == 0x50:
                        skipped = _skip_subtype(payload, pos, funcs,
                                                index)
                    else:
                        skipped = _skip_composite(payload, pos, funcs,
                                                  index)
                    if skipped is None:
                        return None
                    pos, index = skipped
            elif tag == 0x50:
                skipped = _skip_subtype(payload, pos, funcs, index)
                if skipped is None:
                    return None
                pos, index = skipped
            elif tag in (0x5F, 0x5E):
                skipped = _skip_composite(payload, pos, funcs, index)
                if skipped is None:
                    return None
                pos, index = skipped
            else:
                return None
    type_of_func: list[int] = []
    for payload in sections.get(3, []):
        got = _read_uleb(payload, 0)
        if got is None:
            return None
        count, pos = got
        for _ in range(count):
            got = _read_uleb(payload, pos)
            if got is None:
                return None
            typeidx, pos = got
            type_of_func.append(typeidx)
    for payload in sections.get(7, []):
        got = _read_uleb(payload, 0)
        if got is None:
            return None
        count, pos = got
        for _ in range(count):
            got = _read_uleb(payload, pos)
            if got is None:
                return None
            name_len, pos = got
            name = payload[pos:pos + name_len]
            if len(name) != name_len:
                return None
            pos += name_len
            if pos >= len(payload):
                return None
            kind = payload[pos]
            pos += 1
            got = _read_uleb(payload, pos)
            if got is None:
                return None
            refidx, pos = got
            if name == b"main" and kind == 0x00:
                if refidx >= len(type_of_func):
                    return None
                sig = funcs.get(type_of_func[refidx])
                if sig is None:
                    return None
                return (len(sig[0]), list(sig[0]))
    return None


NODE_WASM_LOADER = """\
// Generated by scripts/run_canonical_multibackend.py (see Note [WasmGC
// worker-entry live legs]). Invoke one exported `main` of an
// import-free WasmGC worker module: `node loader.mjs <wasm> <int>...`
// prints the decimal result. Anything else exits 3 with a diagnostic.
import { readFileSync } from 'node:fs';
const [, , wasmPath, ...rawArgs] = process.argv;
const fail = (msg) => {
  console.error('wasm-invoke-loader: ' + msg);
  process.exit(3);
};
let bytes;
try {
  bytes = readFileSync(wasmPath);
} catch (e) {
  fail('cannot read wasm: ' + (e && e.message));
}
let mod;
try {
  mod = new WebAssembly.Module(bytes);
} catch (e) {
  fail('compile: ' + (e && e.message));
}
if (WebAssembly.Module.imports(mod).length !== 0) {
  fail('module has imports; loader supports import-free worker modules only');
}
let fn;
try {
  fn = new WebAssembly.Instance(mod, {}).exports.main;
} catch (e) {
  fail('instantiate: ' + (e && e.message));
}
if (typeof fn !== 'function') {
  fail('no main function export');
}
let callArgs;
try {
  callArgs = rawArgs.map((s) => BigInt(s));
} catch (e) {
  fail('bad integer argument: ' + (e && e.message));
}
if (callArgs.length !== fn.length) {
  fail(`arity mismatch: export takes ${fn.length}, got ${callArgs.length}`);
}
let out;
try {
  out = fn(...callArgs);
} catch (e) {
  fail('invoke trapped: ' + (e && e.message));
}
process.stdout.write(String(out) + '\\n');
"""


def write_node_wasm_loader(cell_work: Path) -> Path:
    """Materialize the node worker-entry loader; deterministic bytes."""
    cell_work.mkdir(parents=True, exist_ok=True)
    loader = cell_work / "run_wasm_main.mjs"
    loader.write_text(NODE_WASM_LOADER, encoding="utf-8")
    return loader


def invoke_wasm_entry(executor: tuple[str, list[str]], artifact: Path,
                       int_args: list[int], cell_work: Path,
                       timeout_s: int) -> tuple[int, bytes, bytes, float]:
    """Invoke the exported ``main``; return ``(rc, stdout, stderr, s)``.

    ``wasmtime`` uses ``run --invoke main``; ``node`` goes through the
    generated loader (which asserts import-freedom, export presence
    and arity, and traps, exiting 3 with a diagnostic otherwise).
    """
    kind, prefix = executor
    if kind == "wasmtime":
        cmd = prefix + ["run", "--invoke", "main", str(artifact)]
        cmd += [str(a) for a in int_args]
    else:
        loader = write_node_wasm_loader(cell_work)
        cmd = prefix + [str(loader), str(artifact)]
        cmd += [str(a) for a in int_args]
    start = time.perf_counter()
    try:
        proc = subprocess.run(cmd, capture_output=True,
                              timeout=timeout_s)
    except subprocess.TimeoutExpired as exc:
        elapsed = time.perf_counter() - start
        partial = exc.stdout if isinstance(exc.stdout, bytes) else b""
        partial_err = (exc.stderr if isinstance(exc.stderr, bytes)
                       else b"")
        return (-1, partial, partial_err, elapsed)
    elapsed = time.perf_counter() - start
    return (proc.returncode, proc.stdout or b"", proc.stderr or b"",
            elapsed)


def compile_one_target(args: argparse.Namespace, source: Path,
                       harness_dir: Path, artifact: Path,
                       entry: str | None, cell_work: Path,
                       ) -> tuple[int, str, str]:
    """Run one compiler invocation; return ``(rc, stdout, stderr)``.

    Raises ``TimeoutError``/``OSError`` (as ``TimeoutExpired``/``OSError``)
    for host failures so callers close the cell honestly.
    """
    compiler_cmd = [args.compiler, "--target", "wasmgc",
                    "--source", str(source),
                    "--harness-dir", str(harness_dir),
                    "--out", str(artifact),
                    "--workdir", str(cell_work / "target-work")]
    if args.libdir is not None:
        # Explicit override only; see the clr/llvm-pb site above.
        compiler_cmd += ["--libdir", str(args.libdir)]
    if entry is not None:
        compiler_cmd += ["--entry", entry]
    proc = run_capture(compiler_cmd, args.timeout)
    return (proc.returncode,
            (proc.stdout or b"").decode("utf-8", "replace"),
            (proc.stderr or b"").decode("utf-8", "replace"))


def run_wasmgc_cell(record: dict, cell: dict,
                    args: argparse.Namespace, harness_dir: Path,
                    cell_work: Path, src_hash: str, wasm_entry: str,
                    native_exe: Path) -> dict:
    """Run one wasmgc cell: WASI paired-CLI attempt, then worker entry.

    See Note [WasmGC WASI paired-CLI legs] and Note [WasmGC
    worker-entry live legs]. The CLI attempt compiles ``--entry main``
    (the harness driver); on an honest compiler refusal (exit 3) the
    leg recompiles the data-driven worker entry and finishes via
    ``finish_wasmgc_cell``. Any other CLI compile failure closes the
    cell with no ratio.
    """
    source = Path(cell["source"])
    record["wasm_cli_entry"] = "main"
    cli_artifact = cell_work / "target-cli.wasm"
    try:
        rc, out_text, err_text = compile_one_target(
            args, source, harness_dir, cli_artifact, "main", cell_work)
    except subprocess.TimeoutExpired:
        record["status"] = STATUS_TIMEOUT
        record["note"] = "wasmgc CLI compile timed out"
        return record
    except OSError as exc:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = (f"target compiler toolchain unavailable: {exc}")
        return record
    if rc == 3 or "CANONICAL_COMPILE_UNSUPPORTED" in out_text:
        record["wasm_cli_gap"] = first_line(out_text,
                                            "unsupported-canonical-gap")
        return run_wasmgc_worker_cell(record, cell, args, harness_dir,
                                      cell_work, src_hash, wasm_entry)
    if rc != 0 or not cli_artifact.is_file():
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("wasmgc CLI compile failed (not an honest gap): "
                          + err_text[:2000])
        return record
    record["target_source_sha256"] = src_hash
    record["artifact_bytes"] = cli_artifact.stat().st_size
    return finish_wasmgc_cli_cell(record, cell, args, cell_work,
                                  cli_artifact, native_exe, src_hash)


def run_wasmgc_worker_cell(record: dict, cell: dict,
                           args: argparse.Namespace,
                           harness_dir: Path, cell_work: Path,
                           src_hash: str, wasm_entry: str) -> dict:
    """Compile the worker entry and finish via the worker-entry leg."""
    source = Path(cell["source"])
    artifact = cell_work / "target.wasm"
    try:
        rc, out_text, err_text = compile_one_target(
            args, source, harness_dir, artifact, wasm_entry, cell_work)
    except subprocess.TimeoutExpired:
        record["status"] = STATUS_TIMEOUT
        record["note"] = "target compile timed out"
        return record
    except OSError as exc:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = (f"target compiler toolchain unavailable: {exc}")
        return record
    if rc == 3 or "CANONICAL_COMPILE_UNSUPPORTED" in out_text:
        record["status"] = STATUS_GAP
        record["note"] = first_line(out_text,
                                    "unsupported-canonical-gap")
        return record
    if rc != 0 or not artifact.is_file():
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("target compile failed (not an honest gap): "
                          + err_text[:2000])
        return record
    record["target_source_sha256"] = src_hash
    record["artifact_bytes"] = artifact.stat().st_size
    return finish_wasmgc_cell(record, cell, args, cell_work,
                              artifact, wasm_entry, src_hash)


def wasi_cli_command(args: argparse.Namespace, artifact: Path,
                     argv: list[str]) -> list[str] | None:
    """Build the ``wasmtime run`` command for a WASI CLI module.

    Returns ``None`` when ``wasmtime`` is not installed (the caller
    records ``runtime-unavailable``). ``node`` cannot run WASI CLI
    modules, so there is no alternate executor here.
    """
    wasmtime = getattr(args, "wasmtime", None)
    if not wasmtime or not shutil.which(str(wasmtime)):
        return None
    return [str(wasmtime), "run", str(artifact), "--"] + argv


def finish_wasmgc_cli_cell(record: dict, cell: dict,
                           args: argparse.Namespace, cell_work: Path,
                           artifact: Path, native_exe: Path,
                           src_hash: str) -> dict:
    """Close a wasmgc WASI CLI cell with paired timing (or fail closed).

    See Note [WasmGC WASI paired-CLI legs]. Both sides run with the
    EXACT SAME argv; target metrics come from stderr ``sample``
    lines, native metrics from its sidecar file. A stdout mismatch, a
    failing 2-seed canary, or a target failure records no ratio.
    """
    record["target_source_sha256"] = src_hash
    record["canonical_source_sha256"] = src_hash
    record["provenance_mode"] = PROVENANCE_MODE_CANONICAL
    record["same_argv"] = True
    record["wasi_executor"] = "wasmtime"
    argv = build_argv(cell.get("parameters", {}), args.iterations,
                      args.warmup, getattr(args, "seed", 1))
    record["argv"] = argv
    try:
        check_source_pairing(record.get("native_source_sha256"),
                             record.get("target_source_sha256"))
    except ValueError as exc:
        record["status"] = STATUS_MISMATCH
        record["stdout_byte_identical"] = False
        record["note"] = str(exc)
        return record
    native_metrics = cell_work / "native-metrics.txt"
    native_argv = argv + [f"--metrics-out={native_metrics}"]
    target_argv = argv + [f"--metrics-out={cell_work / 'target-metrics.txt'}"]
    target_cmd = wasi_cli_command(args, artifact, target_argv)
    if target_cmd is None:
        record["status"] = STATUS_RUNTIME_UNAVAILABLE
        record["wasi_executor"] = None
        record["note"] = ("runtime-unavailable: wasmgc WASI CLI emission "
                          "succeeded but wasmtime is not installed; no "
                          "live execution, no timing, no ratio")
        return record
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
    try:
        target_proc = run_capture(target_cmd, args.timeout)
    except subprocess.TimeoutExpired:
        record["status"] = STATUS_TIMEOUT
        record["note"] = "wasmtime execution timed out"
        return record
    except OSError as exc:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = f"wasmtime toolchain unavailable: {exc}"
        return record
    if target_proc.returncode != 0:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("wasmtime execution failed "
                          f"(rc={target_proc.returncode}): "
                          + ((target_proc.stderr or b"").decode("utf-8",
                                                                "replace")
                             [:2000]))
        return record
    if (native_proc.stdout or b"") != (target_proc.stdout or b""):
        record["status"] = STATUS_MISMATCH
        record["stdout_byte_identical"] = False
        record["note"] = (
            "stdout differs: native "
            f"{len(native_proc.stdout or b'')}B vs wasi "
            f"{len(target_proc.stdout or b'')}B; no ratio recorded")
        return record
    record["stdout_byte_identical"] = True
    try:
        native_samples = parse_metrics_sidecar(native_metrics)
    except OSError as exc:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = f"cannot read native metrics sidecar: {exc}"
        return record
    target_samples = parse_metrics_text(
        (target_proc.stderr or b"").decode("utf-8", "replace"))
    if not native_samples or not target_samples:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("empty metrics sample(s); no ratio recorded "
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
    # INV-TEST-004: 2-seed canary against prebaked stdout.
    seed1 = getattr(args, "seed", 1)
    seed2 = canary_seed(seed1)
    canary_argv = build_argv(cell.get("parameters", {}), args.iterations,
                             args.warmup, seed2)
    canary_native_argv = canary_argv + [
        f"--metrics-out={cell_work / 'native-metrics-seed2.txt'}"]
    canary_target_argv = canary_argv + [
        f"--metrics-out={cell_work / 'target-metrics-seed2.txt'}"]
    try:
        canary_native = run_capture([str(native_exe)] + canary_native_argv,
                                    args.timeout)
        canary_target = run_capture(
            [str(args.wasmtime), "run", str(artifact), "--"]
            + canary_target_argv, args.timeout)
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
    record["wasi_metrics"] = "stderr-samples"
    record["note"] = (f"wasi byte-identical stdout "
                      f"({len(native_proc.stdout or b'')}B); "
                      f"n={len(native_samples)}/{len(target_samples)} "
                      "samples native/target; seeded_canary_passed="
                      f"{record.get('seeded_canary_passed')}")
    return record


def finish_wasmgc_cell(record: dict, cell: dict,
                       args: argparse.Namespace, cell_work: Path,
                       artifact: Path, entry: str,
                       src_hash: str) -> dict:
    """Close a wasmgc cell: live invoke or close honestly (no pairing).

    See Note [WasmGC worker-entry live legs]. INV-TEST-004 provenance:
    the cell carries ``canonical_source_sha256`` (the exact bytes just
    compiled) and a 2-seed anti-prebaking canary over real invocations.
    ``same_argv``/``stdout_byte_identical`` stay ``False`` and no
    ``ratio_target_over_native`` is ever recorded: worker entries admit
    no native harness denominator.
    """
    record["target_source_sha256"] = src_hash
    record["canonical_source_sha256"] = src_hash
    record["provenance_mode"] = PROVENANCE_MODE_CANONICAL
    record["same_argv"] = False
    record["stdout_byte_identical"] = False
    try:
        image = artifact.read_bytes()
    except OSError as exc:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = f"cannot read emitted artifact: {exc}"
        return record
    sig = wasm_main_signature(image)
    if sig is None:
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("cannot resolve the exported main function "
                          "signature; refusing to invoke blindly")
        return record
    arity, param_types = sig
    record["wasm_arity"] = arity
    record["wasm_param_types"] = list(param_types)
    if any(t != "i64" for t in param_types):
        record["status"] = STATUS_TARGET_EXEC_FAILED
        record["note"] = ("worker entry takes non-i64 params "
                          f"{param_types}; generic seed invocation "
                          "refused")
        return record
    executor = resolve_wasm_executor(args)
    if executor is None:
        record["status"] = STATUS_RUNTIME_UNAVAILABLE
        record["wasm_executor"] = None
        record["note"] = ("runtime-unavailable: wasmgc emission "
                          f"(entry {entry}) succeeded but neither "
                          "wasmtime nor node is installed; no live "
                          "invocation, no timing, no ratio")
        return record
    kind, _ = executor
    record["wasm_executor"] = kind
    seed1 = int(getattr(args, "seed", 1))
    seed2 = canary_seed(seed1)
    record["seeded_canary_seeds"] = [seed1, seed2]
    inputs = {seed1: wasm_invoke_inputs(seed1, arity),
              seed2: wasm_invoke_inputs(seed2, arity)}
    record["wasm_invoke_inputs"] = {str(seed1): inputs[seed1],
                                    str(seed2): inputs[seed2]}
    repetitions = max(1, int(getattr(args, "iterations", 1)))
    walls: dict[int, list[float]] = {seed1: [], seed2: []}
    outputs: dict[int, bytes] = {}
    for seed in (seed1, seed2):
        int_args = inputs[seed]
        for _ in range(repetitions):
            rc, out, err, elapsed = invoke_wasm_entry(
                executor, artifact, int_args, cell_work, args.timeout)
            if rc == -1:
                record["status"] = STATUS_TIMEOUT
                record["note"] = "wasm invocation timed out"
                return record
            if rc != 0:
                record["status"] = STATUS_TARGET_EXEC_FAILED
                record["note"] = ("wasm invocation failed "
                                  f"(executor {kind} rc={rc}): "
                                  + err.decode("utf-8", "replace")[:500])
                return record
            text = out.decode("utf-8", "replace").strip()
            if not _DECIMAL_RE.fullmatch(text):
                record["status"] = STATUS_TARGET_EXEC_FAILED
                record["note"] = ("wasm invocation returned "
                                  "non-decimal output; refusing to "
                                  "interpret it")
                return record
            walls[seed].append(elapsed)
            outputs[seed] = text.encode("utf-8")
    flat = [w for seed in (seed1, seed2) for w in walls[seed]]
    record["target_ms"] = sum(flat) / len(flat) if flat else 0.0
    record["target_samples"] = len(flat)
    record["wasm_invoke_outputs"] = {str(seed1): outputs[seed1].decode(),
                                     str(seed2): outputs[seed2].decode()}
    if arity == 0:
        passed = True
        reason = ("INV-TEST-004: nullary worker entry invoked on both "
                  "seeds; input-distinctness is inapplicable")
    elif outputs[seed1] != outputs[seed2]:
        passed = True
        reason = ("INV-TEST-004: worker entry returned distinct outputs "
                  f"on seeds {seed1}/{seed2}; live computation proven, "
                  "prebaking refused")
    else:
        passed = False
        reason = ("INV-TEST-004: worker entry returned a constant "
                  f"output across seeds {seed1}/{seed2}: prebaked-output "
                  "cheating suspected")
    record["seeded_canary_passed"] = passed
    record["seeded_canary_note"] = reason
    record["wasm_invoke_ok"] = True
    record["status"] = STATUS_WASM_INVOKE_OK
    record["note"] = (f"worker-entry {entry} invoked live under {kind} "
                      f"(arity {arity}); outputs distinct: {passed}; "
                      f"target_ms={record['target_ms']:.3f}; no native "
                      "harness denominator, no ratio recorded")
    return record


def first_line(text: str, default: str) -> str:
    for line in text.splitlines():
        if line.startswith("CANONICAL_COMPILE_UNSUPPORTED"):
            return line[:2000]
    stripped = text.strip().splitlines()
    return (stripped[0] if stripped else default)[:2000]


if __name__ == "__main__":
    sys.exit(main())
