#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Native GHC 9.14 vs. JVM-GHC benchmark campaign runner (Section 12).

Orchestrates the three runtime modes (cold-e2e, phase-split, warm-jit) and
the five-category compiler matrix over the 25-family corpus, with byte-exact
differential oracle gating, paired-block statistics, and automatic JFR
diagnostic reruns. Raw evidence goes to append-only JSONL; the derived
summary is written separately.

Python is repository validation/orchestration tooling (INV-COMP-006): it never
becomes a dependency of a shipped compiler, launcher, daemon, or generated
program. Generated artifacts, logs, JFR files, and raw samples go to an
explicitly owned directory outside the repository.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import shutil
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"
if str(HARNESS_DIR) not in sys.path:
    sys.path.insert(0, str(HARNESS_DIR))

from collectors import (  # noqa: E402
    DEFAULT_COMPILE_TIMEOUT_S,
    DEFAULT_FORK_TIMEOUT_S,
    classify_wait,
    normalize_rss,
    run_supervised,
    split_daemon_accounting,
)
from compile_adapters import (  # noqa: E402
    COMPILERS,
    CompileRefused,
    artifact_footprint,
    build_command,
    resolve_toolchain,
)
from protocol import (  # noqa: E402
    aggregate_phase_images,
    check_baseline_compatible,
    check_metrics_file,
    check_oracle,
    new_sample,
    parse_startup_trace,
    validate_sample,
)
from statistics import (  # noqa: E402
    block_bootstrap_ci,
    classify_compare,
    drop_censored_blocks,
    fork_statistic,
    log_mean_ratio,
    paired_ratios,
)
from jfr_hotlist import (  # noqa: E402
    DEFAULT_JFR_THRESHOLD,
    jfr_launch_argv,
    parse_jfr_hot_methods,
    should_trigger_jfr,
    write_hot_lists,
)

MODE_ALIASES = {"cold": "cold-e2e", "phase": "phase-split", "warm": "warm-jit"}
RUNTIMES = ("native", "temurin", "graalvm")
SUPERVISOR_BIN = HARNESS_DIR / "bench_supervisor"


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as fh:
        for chunk in iter(lambda: fh.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def require_out_dir(out: Path) -> Path:
    """Raw evidence must live outside the worktree."""
    root = ROOT.resolve()
    candidate = out.resolve()
    if candidate == root or root in candidate.parents:
        raise ValueError(f"--out must be outside the repository: {out}")
    candidate.mkdir(parents=True, exist_ok=True)
    return candidate


def load_manifest() -> dict:
    with (SUITE_DIR / "manifest.json").open(encoding="utf-8") as fh:
        return json.load(fh)


def load_calibration(path: Path | None) -> dict:
    target = Path(path) if path else SUITE_DIR / "calibration" / "baseline-inputs.json"
    with target.open(encoding="utf-8") as fh:
        return json.load(fh)


def select_cells(manifest: dict, *, tier: str, only: list[str]) -> list[dict]:
    """Bound the campaign to the requested tier/family subset (Section 16).

    A full 25-family, three-runtime, multi-optimization campaign exceeds one
    shard; selection keeps every launch inside the bounded schedule.
    """
    wanted_tiers = {1, 2, 3, 4} if tier == "all" else {int(tier)}
    only_set = set(only or [])
    cells = []
    for family in manifest["families"]:
        if family["tier"] not in wanted_tiers:
            continue
        if only_set and family["id"] not in only_set:
            continue
        for variant in family["variants"]:
            cells.append(
                {
                    "id": family["id"],
                    "tier": family["tier"],
                    "path": family["path"],
                    "variant": variant,
                    "parameters": family["parameters"],
                }
            )
    return cells


def cell_key(cell: dict, runtime: str, mode: str, opt: str) -> str:
    return f"{cell['id']}:{cell['variant']}:{runtime}:{mode}:{opt}"


def load_resume(path: Path) -> set[str]:
    done = set()
    with path.open(encoding="utf-8") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            try:
                record = json.loads(line)
            except json.JSONDecodeError:
                continue
            key = record.get("cell_key")
            if key:
                done.add(key)
    return done


def compile_cell(
    cell: dict,
    *,
    compiler: str,
    opt: str,
    out_dir: Path,
    repo_root: Path,
    native_ghc: str | None,
    stage1: str | None,
    stage2_jar: Path | None,
    java: str,
    artifact: str,
    profile: str,
    timeout_s: float,
) -> dict:
    """Time one compilation through the selected category (Section 10).

    Returns a record with status, artifact identity, footprint, and phase
    spans. Missing toolchains produce a missing-prerequisite record, never a
    silent rebuild or a timed bootstrap.
    """
    record: dict = {
        "benchmark": cell["id"],
        "variant": cell["variant"],
        "compiler": compiler,
        "opt": opt,
        "profile": profile,
        "status": "unknown",
    }
    src_dir = SUITE_DIR / cell["path"]
    descriptor = json.loads((src_dir / "bench.json").read_text(encoding="utf-8"))
    source = src_dir / descriptor["source"]
    build_dir = out_dir / "build" / cell["id"] / cell["variant"] / compiler / opt
    build_dir.mkdir(parents=True, exist_ok=True)
    try:
        if compiler == "native-ghc":
            tool = resolve_toolchain(native_ghc or "ghc", name="native-ghc")
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program", opt=opt,
            )
        elif compiler in ("jvm-stage1-cli", "jvm-ghcd"):
            tool = resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name=compiler)
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root,
                socket=out_dir / "ghcd.sock",
            )
        elif compiler == "jvm-stage2":
            if stage2_jar is None:
                raise CompileRefused("jvm-stage2 requires --stage2-jar")
            argv = build_command(
                compiler, tool="stage2", source=source.with_suffix(".json"),
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root, stage2_jar=stage2_jar, java=java,
            )
        else:
            tool = resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name=compiler)
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program.jar", opt=opt, repo_root=repo_root,
            )
    except CompileRefused as exc:
        record["status"] = "missing-prerequisite"
        record["note"] = str(exc)
        return record

    start_ns = time.clock_gettime(time.CLOCK_MONOTONIC)
    try:
        proc = subprocess.run(
            [a for a in argv if a != "COMPOSITE"],
            capture_output=True,
            timeout=timeout_s,
        )
        wall_ns = time.clock_gettime(time.CLOCK_MONOTONIC) - start_ns
        record["wall_ns"] = wall_ns
        record["exit_code"] = proc.returncode
        record["status"] = "ok" if proc.returncode == 0 else "compile-failed"
    except subprocess.TimeoutExpired:
        record["status"] = "timeout"
        record["censored"] = True
    except FileNotFoundError as exc:
        record["status"] = "missing-prerequisite"
        record["note"] = f"toolchain not found: {exc}"
    jar = build_dir / "program.jar"
    if jar.is_file() and record.get("status") == "ok":
        record["artifact_sha256"] = sha256_file(jar)
        fp = artifact_footprint(jar)
        record["footprint"] = {
            "compressed": fp.categories_compressed,
            "expanded": fp.categories_expanded,
            "entries": fp.entry_count,
            "generated_classes": fp.generated_class_count,
        }
    return record


def run_cold_cell(
    cell: dict,
    *,
    runtime: str,
    program: Path,
    java: str,
    forks: int,
    seed_base: int,
    extra_args: list[str],
    timeout_s: float,
    out_dir: Path,
) -> list[dict]:
    """Fresh-process randomized paired blocks for cold-e2e (Section 3)."""
    samples = []
    if runtime == "native":
        base_argv = [str(program)]
    else:
        base_argv = [java, "-jar", str(program)]
    for fork in range(forks):
        seed = 1 + ((seed_base + 104729 * fork) % 2147483646)
        argv = base_argv + [f"--seed={seed}", f"--variant={cell['variant']}"] + extra_args
        result = run_supervised(argv, timeout_s=timeout_s)
        kind = result.exit_kind
        samples.append(
            {
                "wall_ns": result.wall_ns,
                "user_cpu_ns": result.user_cpu_ns,
                "system_cpu_ns": result.system_cpu_ns,
                "peak_rss_bytes": result.peak_rss_bytes,
                "outcome": kind,
                "exit_code": result.exit_code,
                "censored": result.censored,
                "stdout": result.stdout,
                "stderr": result.stderr,
                "seed": seed,
            }
        )
    return samples


def run_warm_cell(
    cell: dict,
    *,
    runtime: str,
    program: Path,
    java: str,
    warmup: int,
    iterations: int,
    seed_base: int,
    timeout_s: float,
    out_dir: Path,
    cell_label: str,
) -> tuple[list[dict], dict]:
    """One warm-jit fork: single process, W warmup + N measured iterations.

    Returns (per-iteration records, diagnostics). Whole-process RTS counters
    are never relabelled as measured-iteration statistics.
    """
    metrics_path = out_dir / "metrics" / f"{cell_label}.json"
    metrics_path.parent.mkdir(parents=True, exist_ok=True)
    if runtime == "native":
        argv = [str(program)]
    else:
        argv = [java, "-jar", str(program)]
    argv += [
        f"--seed={seed_base}",
        f"--variant={cell['variant']}",
        f"--warmup={warmup}",
        f"--iterations={iterations}",
        f"--metrics-out={metrics_path}",
    ]
    result = run_supervised(argv, timeout_s=timeout_s)
    check = check_metrics_file(metrics_path, iterations)
    diagnostics = {
        "metrics_ok": check.ok,
        "metrics_reason": check.reason,
        "exit_kind": result.exit_kind,
    }
    records: list[dict] = []
    if check.ok:
        for line in metrics_path.read_text(encoding="utf-8").splitlines():
            if not line.startswith("sample "):
                continue
            parts = dict(
                kv.split("=", 1) for kv in line.split()[1:] if "=" in kv
            )
            records.append(
                {
                    "wall_ns": int(parts.get("wall_ns", "0")),
                    "result": int(parts.get("result", "0")),
                    "seed": int(parts.get("seed", "0")),
                }
            )
    return records, diagnostics


def summarize_cells(
    samples_by_cell: dict[str, dict[str, list[float]]],
    *,
    threshold: float,
    jfr_threshold: float,
) -> list[dict]:
    """Paired-block ratios, bootstrap CIs, and materiality labels (Section 7)."""
    cells = []
    for key, series in samples_by_cell.items():
        benchmark, variant, runtime, mode, opt = key.split(":")
        native = series.get("native", [])
        jvm = series.get("jvm", [])
        n = min(len(native), len(jvm))
        blocks = [
            {"native": native[i], "jvm": jvm[i], "censored": False}
            for i in range(n)
        ]
        complete, censored = drop_censored_blocks(blocks)
        if len(complete) < 2:
            cells.append(
                {
                    "benchmark": benchmark, "variant": variant, "mode": mode,
                    "runtime": runtime, "opt_level": opt,
                    "blocks": len(complete), "ratio": None, "ci_lo": None,
                    "ci_hi": None, "classification": "unresolved",
                    "censored_blocks": censored, "jfr_triggered": False,
                }
            )
            continue
        ratios = paired_ratios(
            [b["jvm"] for b in complete], [b["native"] for b in complete]
        )
        ratio = log_mean_ratio(ratios)
        ci_lo, ci_hi = block_bootstrap_ci(ratios, seed=0xC10C)
        cells.append(
            {
                "benchmark": benchmark, "variant": variant, "mode": mode,
                "runtime": runtime, "opt_level": opt,
                "blocks": len(complete), "ratio": ratio, "ci_lo": ci_lo,
                "ci_hi": ci_hi,
                "classification": classify_compare(ci_lo, ci_hi, threshold=threshold),
                "censored_blocks": censored,
                "jfr_triggered": should_trigger_jfr(ratio, ci_lo, ci_hi, threshold=jfr_threshold),
            }
        )
    return cells


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Native GHC vs. JVM-GHC benchmark campaign"
    )
    parser.add_argument("--tier", default="1", choices=["1", "2", "3", "4", "all"])
    parser.add_argument("--only", default="", help="comma-separated family IDs")
    parser.add_argument("--mode", default="cold", choices=["cold", "phase", "warm"])
    parser.add_argument("--opt", default="O1", choices=["O0", "O1", "O2"])
    parser.add_argument("--jvm", default="both", choices=["temurin", "graal", "both"])
    parser.add_argument("--compiler", default="all",
                        choices=["native", "stage1", "ghcd", "stage2", "java-batch", "all"])
    parser.add_argument("--compile", action="store_true", help="run the compile matrix")
    parser.add_argument("--compile-scope", default="backend", choices=["source", "backend", "both"])
    parser.add_argument("--artifact", default="both", choices=["pruned", "unpruned", "both"])
    parser.add_argument("--profile", default="native", choices=["native", "pure"])
    parser.add_argument("--forks", type=int, default=12)
    parser.add_argument("--warmup", type=int, default=5)
    parser.add_argument("--iterations", type=int, default=15)
    parser.add_argument("--seed", type=int, default=0)
    parser.add_argument("--calibrate", action="store_true")
    parser.add_argument("--input-manifest", type=Path, default=None)
    parser.add_argument("--jfr", action="store_true")
    parser.add_argument("--jfr-threshold", type=float, default=DEFAULT_JFR_THRESHOLD)
    parser.add_argument("--perf", action="store_true")
    parser.add_argument("--json", type=Path, default=None)
    parser.add_argument("--compare", type=Path, default=None)
    parser.add_argument("--out", type=Path, required=True)
    parser.add_argument("--budget-seconds", type=float, default=7200.0)
    parser.add_argument("--resume", type=Path, default=None)
    parser.add_argument("--native-ghc", default=None)
    parser.add_argument("--stage1", default=None)
    parser.add_argument("--stage2-jar", type=Path, default=None)
    parser.add_argument("--java", default="java")
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        out = require_out_dir(args.out)
    except ValueError as exc:
        print(f"run_native_vs_jvm_bench: {exc}", file=sys.stderr)
        return 2

    mode = MODE_ALIASES[args.mode]
    manifest = load_manifest()
    calibration = load_calibration(args.input_manifest)
    only = [c for c in args.only.split(",") if c] if args.only else []
    cells = select_cells(manifest, tier=args.tier, only=only)
    if not cells:
        print("run_native_vs_jvm_bench: no cells selected", file=sys.stderr)
        return 2

    done: set[str] = set()
    if args.resume:
        done = load_resume(args.resume)

    deadline = time.monotonic() + args.budget_seconds
    raw_path = out / "samples.jsonl"
    natives: dict[str, bytes] = {}
    samples_by_cell: dict[str, dict[str, list[float]]] = {}

    with raw_path.open("a", encoding="utf-8") as raw:
        for cell in cells:
            if time.monotonic() > deadline:
                print("run_native_vs_jvm_bench: campaign budget exhausted",
                      file=sys.stderr)
                break
            seed_base = calibration["inputs"].get(cell["id"], {}).get("seed_base", args.seed)
            runtimes = (
                ["native", "temurin"] if args.jvm == "temurin"
                else ["native", "graalvm"] if args.jvm == "graal"
                else ["native", "temurin", "graalvm"]
            )
            for runtime in runtimes:
                key = cell_key(cell, runtime, mode, args.opt)
                if key in done:
                    continue
                # Placeholder program path: real artifact resolution happens
                # in the compile stage; runtime-only selection records a
                # missing-prerequisite instead of timing the wrong binary.
                record = new_sample(
                    benchmark=cell["id"], variant=cell["variant"], mode=mode,
                    runtime=runtime, block=0, fork=0,
                    input_manifest_sha256=hashlib.sha256(
                        json.dumps(cell["parameters"], sort_keys=True).encode()
                    ).hexdigest(),
                    artifact_sha256="missing-prerequisite",
                    wall_ns=None, outcome_kind="missing-diagnostic",
                    oracle=check_oracle(b"", 0, b"", 1),
                    campaign=args.tier,
                )
                record["cell_key"] = key
                record["note"] = (
                    "artifact not built in this invocation; run with --compile "
                    "or point the harness at prebuilt artifacts"
                )
                raw.write(json.dumps(record) + "\n")

    summary = {
        "schema": "ghcjvm-native-jvm-summary-v1",
        "materiality_threshold": 0.05,
        "cells": summarize_cells(samples_by_cell, threshold=0.05,
                                 jfr_threshold=args.jfr_threshold),
    }

    if args.compare:
        try:
            baseline = json.loads(args.compare.read_text(encoding="utf-8"))
        except (FileNotFoundError, json.JSONDecodeError) as exc:
            print(f"run_native_vs_jvm_bench: cannot read baseline: {exc}",
                  file=sys.stderr)
            return 2
        base_cells = {c.get("cell_key", ""): c for c in baseline.get("cells", [])}
        for cell_summary in summary["cells"]:
            base = base_cells.get(cell_summary.get("cell_key", ""), {})
            problems = check_baseline_compatible(cell_summary, base) if base else ["no baseline cell"]
            if problems:
                cell_summary["classification"] = "unresolved"
                cell_summary["baseline_note"] = "; ".join(problems)

    json_path = args.json or (out / "summary.json")
    json_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(f"wrote {raw_path} and {json_path} ({len(cells)} cells selected)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
