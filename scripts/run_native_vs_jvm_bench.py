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
import platform as platform_mod
import shutil
import socket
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
    ensure_supervisor_binary,
    normalize_rss,
    run_supervised,
    split_daemon_accounting,
)
from compile_adapters import (  # noqa: E402
    COMPILERS,
    CompileRefused,
    artifact_footprint,
    build_command,
    build_composite_steps,
    jvm_profile_defines,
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
            params = dict(family.get("parameters", {}))
            params.update(
                family.get("variant_parameters", {}).get(variant, {})
            )
            cells.append(
                {
                    "id": family["id"],
                    "tier": family["tier"],
                    "path": family["path"],
                    "variant": variant,
                    "parameters": params,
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


def materialize_module_graph(cell: dict, build_dir: Path) -> Path:
    """Freeze the 16-module Haskell graph into the staging directory.

    Runs generate_modules.py (never passed to GHC as a source) and returns
    the generated Main.hs that the compiler actually consumes.
    """
    params = cell.get("parameters", {})
    modules = int(params.get("modules", 16))
    functions = int(params.get("functions_per_module", 32))
    srcgen = build_dir / "srcgen"
    main_hs = srcgen / "Main.hs"
    if main_hs.is_file():
        return main_hs
    srcgen.mkdir(parents=True, exist_ok=True)
    generator = SUITE_DIR / "tier4" / "compile-module-graph" / "generate_modules.py"
    try:
        proc = subprocess.run(
            [sys.executable, str(generator),
             "--modules", str(modules),
             "--functions", str(functions),
             "--seed", "0",
             "--out", str(srcgen)],
            capture_output=True,
            timeout=120.0,
        )
    except (OSError, subprocess.TimeoutExpired) as exc:
        raise CompileRefused(f"module-graph generation failed: {exc}")
    if proc.returncode != 0 or not main_hs.is_file():
        raise CompileRefused(
            "module-graph generation failed: "
            + proc.stderr.decode("utf-8", "replace")[-500:]
        )
    return main_hs


def resolve_cell_source(cell: dict, build_dir: Path) -> Path:
    """Map a family descriptor to the compilable source file.

    The compile-module-graph family materializes its generated Main.hs in
    the staging directory; generate_modules.py itself is never compiler
    input.
    """
    if cell["id"] == "compile-module-graph":
        return materialize_module_graph(cell, build_dir)
    src_dir = SUITE_DIR / cell["path"]
    descriptor = json.loads((src_dir / "bench.json").read_text(encoding="utf-8"))
    source = src_dir / descriptor["source"]
    if source.name == "generate_modules.py":
        return materialize_module_graph(cell, build_dir)
    return source


def harness_include_dirs(cell: dict) -> list[Path]:
    """Extra GHC -i roots: harness always, jstg-reader for json-parse-render."""
    dirs = [HARNESS_DIR]
    if cell["id"] == "json-parse-render":
        dirs.append(ROOT / "native-hs" / "jstg-reader")
    return dirs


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
    scope: str = "backend",
    prune: str = "host-assisted",
) -> dict:
    """Time one compilation through the selected category (Section 10).

    Returns a record with status, artifact identity, footprint, and phase
    spans. Missing toolchains produce a missing-prerequisite record, never a
    silent rebuild or a timed bootstrap. The source_composite scope executes
    two real sequential steps (pinned native frontend to JSTG, then Stage 2
    JSTG to JAR), never a COMPOSITE pseudo-executable.
    """
    record: dict = {
        "benchmark": cell["id"],
        "variant": cell["variant"],
        "compiler": compiler,
        "opt": opt,
        "profile": profile,
        "scope": scope,
        "prune": prune,
        "status": "unknown",
    }
    build_dir = out_dir / "build" / cell["id"] / cell["variant"] / compiler / opt
    build_dir.mkdir(parents=True, exist_ok=True)
    try:
        source = resolve_cell_source(cell, build_dir)
    except CompileRefused as exc:
        record["status"] = "missing-prerequisite"
        record["note"] = str(exc)
        return record
    if cell["id"] == "self-compile-hello" and compiler == "jvm-stage2":
        if cell["variant"] == "backend":
            frozen = source.parent / "Hello.jstg.json"
            if frozen.is_file():
                source = frozen
            else:
                record["status"] = "missing-prerequisite"
                record["note"] = (
                    "stage2.backend requires the frozen Hello.jstg.json fixture"
                )
                return record
        elif cell["variant"] == "source_composite":
            scope = "source_composite"
            record["scope"] = scope

    def _timed(argv: list[str]) -> dict:
        start_ns = time.clock_gettime(time.CLOCK_MONOTONIC)
        try:
            proc = subprocess.run(argv, capture_output=True, timeout=timeout_s)
            wall_ns = time.clock_gettime(time.CLOCK_MONOTONIC) - start_ns
            return {
                "wall_ns": wall_ns,
                "exit_code": proc.returncode,
                "status": "ok" if proc.returncode == 0 else "compile-failed",
                "stderr_tail": proc.stderr.decode("utf-8", "replace")[-500:],
            }
        except subprocess.TimeoutExpired:
            return {"status": "timeout", "censored": True}
        except FileNotFoundError as exc:
            return {
                "status": "missing-prerequisite",
                "note": f"toolchain not found: {exc}",
            }

    try:
        if compiler == "native-ghc":
            tool = resolve_toolchain(native_ghc or "ghc", name="native-ghc")
            includes = harness_include_dirs(cell)
            if cell["id"] == "compile-module-graph":
                # Sibling generated modules live next to Main.hs.
                includes = includes + [source.parent]
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program", opt=opt,
                include_dirs=includes, profile=profile,
            )
            outcome = _timed(argv)
        elif compiler in ("jvm-stage1-cli", "jvm-ghcd"):
            tool = resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name=compiler)
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root,
                socket=out_dir / "ghcd.sock", profile=profile,
            )
            outcome = _timed(argv)
        elif compiler == "jvm-stage2" and scope == "source_composite":
            if stage2_jar is None:
                raise CompileRefused("jvm-stage2 requires --stage2-jar")
            tool = resolve_toolchain(
                stage1 or "jvm-unknown-java25-ghc", name="jvm-stage1-cli"
            )
            step1, jstg_path, step2 = build_composite_steps(
                stage1_tool=tool, stage2_jar=stage2_jar, source=source,
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root, java=java, prune=prune,
                profile=profile,
            )
            jstg_path.parent.mkdir(parents=True, exist_ok=True)
            first = _timed(step1)
            if first.get("status") != "ok" or not jstg_path.is_file():
                outcome = first
                if outcome.get("status") == "ok":
                    outcome = {
                        "status": "compile-failed",
                        "note": "frontend step produced no JSTG document",
                    }
            else:
                outcome = _timed(step2)
                for key in ("step1_wall_ns",):
                    outcome[key] = first.get("wall_ns")
        elif compiler == "jvm-stage2":
            if stage2_jar is None:
                raise CompileRefused("jvm-stage2 requires --stage2-jar")
            if source.suffix != ".json":
                raise CompileRefused(
                    "stage2.backend accepts frozen JSTG JSON only, "
                    f"not {source.suffix}"
                )
            argv = build_command(
                compiler, tool="stage2", source=source,
                output=build_dir / "program.jar", opt=opt,
                repo_root=repo_root, stage2_jar=stage2_jar, java=java,
                scope="backend", prune=prune, profile=profile,
            )
            outcome = _timed(argv)
        else:
            tool = resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name=compiler)
            argv = build_command(
                compiler, tool=tool, source=source,
                output=build_dir / "program.jar", opt=opt, repo_root=repo_root,
                profile=profile,
            )
            outcome = _timed(argv)
    except CompileRefused as exc:
        record["status"] = "missing-prerequisite"
        record["note"] = str(exc)
        return record

    record.update({k: v for k, v in outcome.items() if k != "stderr_tail"})
    if outcome.get("status") not in ("ok",):
        if "note" not in record and outcome.get("stderr_tail"):
            record["note"] = outcome["stderr_tail"]
        return record
    for artifact_path in (build_dir / "program", build_dir / "program.jar"):
        if artifact_path.is_file():
            record["artifact_sha256"] = sha256_file(artifact_path)
            break
    jar = build_dir / "program.jar"
    if jar.is_file() and record.get("status") == "ok":
        fp = artifact_footprint(jar)
        record["footprint"] = {
            "compressed": fp.categories_compressed,
            "expanded": fp.categories_expanded,
            "entries": fp.entry_count,
            "generated_classes": fp.generated_class_count,
        }
    return record


def jvm_runtime_argv(java: str, program: Path, profile: str) -> list[str]:
    """Launch argv for a JVM program JAR under the campaign profile."""
    return [java, *jvm_profile_defines(profile), "-jar", str(program)]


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
    profile: str = "native",
) -> list[dict]:
    """Fresh-process randomized paired blocks for cold-e2e (Section 3)."""
    samples = []
    if runtime == "native":
        base_argv = [str(program)]
    else:
        base_argv = jvm_runtime_argv(java, program, profile)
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
    extra_args: list[str] | None = None,
    profile: str = "native",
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
        argv = jvm_runtime_argv(java, program, profile)
    argv += [
        f"--seed={seed_base}",
        f"--variant={cell['variant']}",
        f"--warmup={warmup}",
        f"--iterations={iterations}",
        f"--metrics-out={metrics_path}",
    ]
    argv += list(extra_args or [])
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


JVM_RUNTIMES = ("temurin", "graalvm")


def summarize_cells(
    samples_by_cell: dict[str, dict[str, list[float]]],
    cell_meta: dict[str, dict],
    *,
    threshold: float,
    jfr_threshold: float,
) -> list[dict]:
    """Paired-block ratios, bootstrap CIs, and materiality labels (Section 7).

    samples_by_cell maps campaign keys ``benchmark:variant:mode:opt`` to
    per-runtime fork-statistic lists. One summary cell is emitted per JVM
    runtime pairing native against that runtime; every cell carries its full
    cell_key so --compare matches accurately. Unpaired sides yield real
    per-runtime statistics with an unresolved classification and a note,
    never invented ratios.
    """
    cells = []
    for key, series in samples_by_cell.items():
        benchmark, variant, mode, opt = key.split(":")
        meta = cell_meta.get(key, {})
        for jvm_runtime in JVM_RUNTIMES:
            native = series.get("native", [])
            jvm = series.get(jvm_runtime, [])
            n = min(len(native), len(jvm))
            blocks = [
                {"native": native[i], "jvm": jvm[i], "censored": False}
                for i in range(n)
            ]
            complete, censored = drop_censored_blocks(blocks)
            cell: dict = {
                "benchmark": benchmark, "variant": variant, "mode": mode,
                "runtime": jvm_runtime, "opt_level": opt,
                "cell_key": cell_key(
                    {"id": benchmark, "variant": variant}, jvm_runtime,
                    mode, opt,
                ),
                "input_manifest_sha256": meta.get("input_manifest_sha256"),
                "artifact_packaging": meta.get("artifact_packaging"),
                "compiler": meta.get("compiler"),
                "jdk_version": meta.get("jdk_version"),
                "platform": meta.get("platform"),
                "blocks": len(complete),
                "censored_blocks": censored,
                "native_blocks": len(native),
                "jvm_blocks": len(jvm),
                "native_mean_ns": (
                    sum(native) / len(native) if native else None
                ),
                "jvm_mean_ns": sum(jvm) / len(jvm) if jvm else None,
            }
            if len(complete) < 2:
                missing = (
                    "native" if len(native) < 2
                    else jvm_runtime
                )
                cell.update(
                    ratio=None, ci_lo=None, ci_hi=None,
                    classification="unresolved",
                    note=f"unpaired: {missing} side has <2 blocks",
                    jfr_triggered=False,
                )
            else:
                ratios = paired_ratios(
                    [b["jvm"] for b in complete],
                    [b["native"] for b in complete],
                )
                ratio = log_mean_ratio(ratios)
                ci_lo, ci_hi = block_bootstrap_ci(ratios, seed=0xC10C)
                cell.update(
                    ratio=ratio, ci_lo=ci_lo, ci_hi=ci_hi,
                    classification=classify_compare(
                        ci_lo, ci_hi, threshold=threshold
                    ),
                    jfr_triggered=should_trigger_jfr(
                        ratio, ci_lo, ci_hi, threshold=jfr_threshold
                    ),
                )
            cells.append(cell)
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


COMPILER_FOR_FLAG = {
    "native": ["native-ghc"],
    "stage1": ["jvm-stage1-cli"],
    "ghcd": ["jvm-ghcd"],
    "stage2": ["jvm-stage2"],
    "java-batch": ["jvm-java-batch"],
    "all": list(COMPILERS),
}

SCOPE_FOR_FLAG = {
    "backend": ["backend"],
    "source": ["source_composite"],
    "both": ["backend", "source_composite"],
}

PRUNE_FOR_ARTIFACT = {
    "pruned": ["host-assisted"],
    "unpruned": ["pure-haskell"],
    "both": ["host-assisted", "pure-haskell"],
}


def capture_environment(java: str) -> tuple[str | None, str, str]:
    """Record the JDK version, platform, and host once per campaign."""
    jdk_version: str | None = None
    try:
        proc = subprocess.run(
            [java, "-version"], capture_output=True, timeout=30.0
        )
        blob = (proc.stderr or b"") + (proc.stdout or b"")
        text = blob.decode("utf-8", "replace")
        first = text.splitlines()[0].strip() if text.splitlines() else ""
        jdk_version = first or None
    except (OSError, subprocess.TimeoutExpired):
        jdk_version = None
    try:
        host = socket.gethostname()
    except OSError:
        host = "unknown"
    plat = f"{sys.platform}-{platform_mod.machine()}"
    return jdk_version, plat, host


def json_fixture_path() -> Path:
    """Absolute 1 MiB json-parse-render fixture (generated if stale)."""
    path = SUITE_DIR / "fixtures" / "jstg-sample.json"
    try:
        if path.is_file() and path.stat().st_size == 1048576:
            return path.resolve()
    except OSError:
        pass
    generator = SUITE_DIR / "fixtures" / "generate_json_fixture.py"
    subprocess.run(
        [sys.executable, str(generator), "--out", str(path)],
        check=True, timeout=300.0,
    )
    return path.resolve()


def cell_param_args(cell: dict) -> list[str]:
    """Manifest family parameters as --key=value kernel arguments."""
    args = []
    for key in sorted(cell.get("parameters", {})):
        if key == "seed":
            continue
        args.append(f"--{key}={cell['parameters'][key]}")
    return args


# Bounded calibration pilot (Section 4): scale one linear repetition
# parameter toward the 50-500ms single-fork window. At most
# CALIBRATE_MAX_ADJUSTMENTS adjustments per cell; the pilot never runs
# measured forks itself.
CALIBRATE_MIN_NS = 50_000_000
CALIBRATE_MAX_NS = 500_000_000
CALIBRATE_TARGET_NS = 150_000_000
CALIBRATE_MAX_ADJUSTMENTS = 8
CALIBRATE_SEED_OFFSET = 104729 * 100003

LINEAR_PARAM_EXCLUDE = ("seed", "seed_base")


def select_linear_param(params: dict) -> str | None:
    """Pick the cell's linear repetition parameter, if any.

    Heuristic: the first sorted numeric parameter outside the seed
    schedule. Families expose one scale knob each (n, starts, items,
    board, keys, ...); non-numeric-only cells report None and skip.
    """
    for key in sorted(params):
        if key in LINEAR_PARAM_EXCLUDE:
            continue
        value = params[key]
        if isinstance(value, bool):
            continue
        if isinstance(value, (int, float)) and value > 0:
            return key
    return None


def scale_linear_param(
    current: int | float,
    measured_ns: int | None,
    *,
    target_ns: int = CALIBRATE_TARGET_NS,
) -> int | float | None:
    """Scale one repetition parameter toward the target runtime.

    Returns the adjusted value, or None when no adjustment applies
    (unmeasurable sample or already proportional). The per-step factor is
    clamped to [0.1, 10] so one noisy probe cannot explode the workload.
    """
    if measured_ns is None or measured_ns <= 0:
        return None
    if isinstance(current, bool) or not isinstance(current, (int, float)):
        return None
    if current <= 0:
        return None
    factor = target_ns / measured_ns
    factor = min(10.0, max(0.1, factor))
    if isinstance(current, int):
        return max(1, round(current * factor))
    return max(1e-9, current * factor)


def pilot_calibrate(
    initial: int | float,
    measure_ns,
    *,
    max_adjustments: int = CALIBRATE_MAX_ADJUSTMENTS,
    target_ns: int = CALIBRATE_TARGET_NS,
    min_ns: int = CALIBRATE_MIN_NS,
    max_ns: int = CALIBRATE_MAX_NS,
) -> tuple[int | float, list[dict]]:
    """Bounded pilot loop over a measurement callable (pure; unit-testable).

    measure_ns(value) returns single-fork wall_ns or None when the probe
    failed. Probes at most max_adjustments + 1 times and adjusts at most
    max_adjustments times; returns (final_value, adjustment_log).
    """
    current = initial
    log: list[dict] = []
    for step in range(max_adjustments + 1):
        measured = measure_ns(current)
        entry: dict = {"value": current, "measured_ns": measured}
        if measured is None or measured <= 0:
            entry["action"] = "stop-unmeasurable"
            log.append(entry)
            break
        if min_ns <= measured <= max_ns:
            entry["action"] = "in-window"
            log.append(entry)
            break
        if step >= max_adjustments:
            entry["action"] = "budget-exhausted"
            log.append(entry)
            break
        scaled = scale_linear_param(current, measured, target_ns=target_ns)
        if scaled is None or scaled == current:
            entry["action"] = "stable"
            log.append(entry)
            break
        entry["action"] = "adjust"
        entry["next"] = scaled
        log.append(entry)
        current = scaled
    return current, log


def write_calibration(out_dir: Path, calibrated: dict[str, dict]) -> Path:
    """Persist the calibrated input record for the campaign."""
    path = out_dir / "calibration.json"
    payload = {"schema": "ghcjvm-calibration-v1", "cells": calibrated}
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return path


def calibrate_cell(
    cell: dict,
    *,
    runtime: str,
    program: Path,
    java: str,
    seed_base: int,
    timeout_s: float,
    profile: str = "native",
    max_adjustments: int = CALIBRATE_MAX_ADJUSTMENTS,
) -> dict:
    """Run the bounded pilot for one cell and fix its input parameters.

    Times single pilot forks (on a fixed off-schedule seed so the measured
    seed schedule is untouched), scales the linear repetition parameter,
    and writes the result back into ``cell["parameters"]`` in place.
    Returns the calibration record for calibration.json.
    """
    params = dict(cell.get("parameters", {}))
    key = select_linear_param(params)
    record: dict = {
        "benchmark": cell["id"],
        "variant": cell["variant"],
        "parameter": key,
        "target_window_ns": [CALIBRATE_MIN_NS, CALIBRATE_MAX_NS],
        "max_adjustments": max_adjustments,
    }
    if key is None:
        record["status"] = "skipped-no-linear-param"
        record["parameters"] = params
        return record
    pilot_seed = 1 + ((seed_base + CALIBRATE_SEED_OFFSET) % 2147483646)
    if program.suffix == ".jar":
        base = jvm_runtime_argv(java, program, profile)
    else:
        base = [str(program)]

    def measure(value: int | float) -> int | None:
        trial = dict(params)
        trial[key] = value
        extra = [
            f"--{k}={trial[k]}" for k in sorted(trial) if k != "seed"
        ]
        if cell["id"] == "json-parse-render":
            extra.append(f"--fixture={json_fixture_path()}")
        argv = (
            base + [f"--seed={pilot_seed}",
                    f"--variant={cell['variant']}"] + extra
        )
        try:
            result = run_supervised(argv, timeout_s=timeout_s)
        except Exception:
            return None
        if result.censored or result.exit_kind != "exit":
            return None
        if (result.exit_code or 0) != 0 or result.wall_ns <= 0:
            return None
        return result.wall_ns

    initial = params[key]
    final, log = pilot_calibrate(
        initial, measure, max_adjustments=max_adjustments
    )
    params[key] = final
    cell["parameters"] = params
    record.update(
        status="calibrated",
        initial=initial,
        final=final,
        parameters=params,
        adjustments=log,
        pilot_seed=pilot_seed,
        in_window=any(e.get("action") == "in-window" for e in log),
    )
    return record


def maybe_perf_rerun(
    *,
    cell_summary: dict,
    base_argv: list[str] | None,
    program: Path | None,
    benchmark_argv: list[str],
    out_dir: Path,
    timeout_s: float,
) -> None:
    """Bounded diagnostic perf/time probe for a threshold-exceeding cell.

    Runs one single-seed probe (plus ``perf stat`` hardware counters when
    the tool exists) and records a structured native-perf diagnostic
    summary under <out>/perf/. Diagnostic probes are excluded from headline
    timing. A missing program or absent perf tool yields an explicit
    skipped/absent record, never silence.
    """
    dest = (
        out_dir / "perf"
        / f"{cell_summary['benchmark']}-{cell_summary['variant']}"
        f"-{cell_summary.get('runtime', 'unknown')}"
    )
    dest.mkdir(parents=True, exist_ok=True)
    summary: dict = {
        "benchmark": cell_summary["benchmark"],
        "variant": cell_summary["variant"],
        "runtime": cell_summary.get("runtime"),
        "program": str(program) if program is not None else None,
        "benchmark_argv": list(benchmark_argv),
    }
    if base_argv is None or program is None or not program.is_file():
        summary["status"] = "skipped-no-program"
        (dest / "perf-summary.json").write_text(
            json.dumps(summary, indent=2) + "\n", encoding="utf-8"
        )
        cell_summary["perf_note"] = "perf skipped: no program artifact"
        return
    try:
        result = run_supervised(
            base_argv + benchmark_argv, timeout_s=timeout_s
        )
        summary["probe"] = {
            "wall_ns": result.wall_ns,
            "exit_code": result.exit_code,
            "exit_kind": result.exit_kind,
            "censored": result.censored,
        }
    except Exception as exc:
        summary["probe_error"] = str(exc)
    perf = shutil.which("perf")
    if perf is None:
        summary["tool"] = "perf-absent"
        summary["status"] = (
            "summary-without-perf-counters"
            if "probe" in summary else "probe-failed-no-perf"
        )
    else:
        argv = [
            perf, "stat", "-x,", "-e",
            "cycles,instructions,cache-misses",
            "--", *base_argv, *benchmark_argv,
        ]
        try:
            proc = subprocess.run(argv, capture_output=True, timeout=timeout_s)
            summary["tool"] = "perf-stat"
            summary["returncode"] = proc.returncode
            summary["stderr_tail"] = proc.stderr.decode(
                "utf-8", "replace"
            )[-2000:]
            summary["status"] = (
                "ok" if proc.returncode == 0 else "perf-failed"
            )
        except (OSError, subprocess.TimeoutExpired) as exc:
            summary["tool"] = "perf-stat"
            summary["status"] = f"perf-failed: {exc}"
    (dest / "perf-summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8"
    )
    cell_summary["perf_note"] = (
        f"perf diagnostic written ({summary['status']})"
    )


def run_perf_diagnostics(
    summary: dict,
    programs: dict[str, Path],
    *,
    java: str,
    profile: str,
    mode: str,
    opt: str,
    out_dir: Path,
    timeout_s: float,
) -> None:
    """Probe every threshold-exceeding cell once --perf is passed.

    Prefers the native reference binary for the diagnostic probe (a
    native-perf diagnostic); falls back to the cell's JVM program with
    the campaign profile flags. Untriggered cells are left alone.
    """
    for cell_summary in summary["cells"]:
        if not cell_summary.get("jfr_triggered"):
            continue
        benchmark = cell_summary["benchmark"]
        variant = cell_summary["variant"]
        native_key = f"{benchmark}:{variant}:native:{mode}:{opt}"
        native_program = programs.get(native_key)
        if native_program is not None and native_program.is_file():
            # Native diagnostic probe: the reference binary itself.
            base_argv: list[str] | None = [str(native_program)]
            probe_program: Path | None = native_program
        else:
            jvm_program = programs.get(cell_summary["cell_key"])
            if jvm_program is not None and jvm_program.is_file():
                base_argv = jvm_runtime_argv(java, jvm_program, profile)
            else:
                base_argv = None
            probe_program = jvm_program
        maybe_perf_rerun(
            cell_summary=cell_summary, base_argv=base_argv,
            program=probe_program,
            benchmark_argv=[
                f"--variant={variant}",
                "--seed=1",
            ],
            out_dir=out_dir, timeout_s=timeout_s,
        )


def ensure_runtime_program(
    cell: dict,
    *,
    runtime: str,
    out_dir: Path,
    repo_root: Path,
    native_ghc: str | None,
    stage1: str | None,
    stage2_jar: Path | None,
    java: str,
    opt: str,
    profile: str,
    prune: str,
    compile_timeout_s: float,
) -> tuple[Path | None, str, str | None]:
    """Build (or reuse) the executable program for one runtime.

    Returns (program_path or None, builder_label, missing_reason or None).
    Only the runtime/compiler whose binary or jar is actually missing yields
    a missing-prerequisite; available toolchains are executed.
    """
    if runtime == "native":
        rec = compile_cell(
            cell, compiler="native-ghc", opt=opt, out_dir=out_dir,
            repo_root=repo_root, native_ghc=native_ghc, stage1=stage1,
            stage2_jar=stage2_jar, java=java, artifact="pruned",
            profile=profile, timeout_s=compile_timeout_s,
        )
        program = (
            out_dir / "build" / cell["id"] / cell["variant"]
            / "native-ghc" / opt / "program"
        )
        if rec.get("status") == "ok" and program.is_file():
            return program, "native-ghc", None
        return None, "native-ghc", str(
            rec.get("note", rec.get("status", "unknown"))
        )
    if stage2_jar is not None and stage2_jar.is_file():
        frozen = SUITE_DIR / cell["path"] / "Hello.jstg.json"
        if cell["id"] == "self-compile-hello" and frozen.is_file():
            scope = (
                "source_composite" if cell["variant"] == "source_composite"
                else "backend"
            )
        else:
            scope = "source_composite"
        rec = compile_cell(
            cell, compiler="jvm-stage2", opt=opt, out_dir=out_dir,
            repo_root=repo_root, native_ghc=native_ghc, stage1=stage1,
            stage2_jar=stage2_jar, java=java, artifact="pruned",
            profile=profile, timeout_s=compile_timeout_s, scope=scope,
            prune=prune,
        )
        program = (
            out_dir / "build" / cell["id"] / cell["variant"]
            / "jvm-stage2" / opt / "program.jar"
        )
        if rec.get("status") == "ok" and program.is_file():
            return program, "jvm-stage2", None
        return None, "jvm-stage2", str(
            rec.get("note", rec.get("status", "unknown"))
        )
    try:
        resolve_toolchain(stage1 or "jvm-unknown-java25-ghc", name="jvm-stage1-cli")
    except CompileRefused as exc:
        return None, "jvm-stage1-cli", str(exc)
    rec = compile_cell(
        cell, compiler="jvm-stage1-cli", opt=opt, out_dir=out_dir,
        repo_root=repo_root, native_ghc=native_ghc, stage1=stage1,
        stage2_jar=stage2_jar, java=java, artifact="pruned",
        profile=profile, timeout_s=compile_timeout_s,
    )
    program = (
        out_dir / "build" / cell["id"] / cell["variant"]
        / "jvm-stage1-cli" / opt / "program.jar"
    )
    if rec.get("status") == "ok" and program.is_file():
        return program, "jvm-stage1-cli", None
    return None, "jvm-stage1-cli", str(
        rec.get("note", rec.get("status", "unknown"))
    )


def maybe_jfr_rerun(
    *,
    cell_summary: dict,
    program: Path | None,
    benchmark_argv: list[str],
    java: str,
    out_dir: Path,
    jfr_threshold: float,
    profile: str = "native",
) -> None:
    """Best-effort JFR diagnostic rerun for a triggered cell (Section 15)."""
    if program is None or program.suffix != ".jar":
        cell_summary["jfr_note"] = "jfr skipped: no JVM program artifact"
        return
    settings = HARNESS_DIR / "jfr" / "benchmark.jfc"
    if not settings.is_file():
        cell_summary["jfr_note"] = "jfr skipped: settings file absent"
        return
    if shutil.which("jfr") is None:
        cell_summary["jfr_note"] = "jfr skipped: jfr tool absent"
        return
    recording = (
        out_dir / "jfr"
        / f"{cell_summary['benchmark']}-{cell_summary['variant']}"
        / "recording.jfr"
    )
    recording.parent.mkdir(parents=True, exist_ok=True)
    prefix = jfr_launch_argv(
        java=java, settings=settings, recording_path=recording
    )
    prefix[1:1] = jvm_profile_defines(profile)
    argv = prefix + ["-jar", str(program)] + benchmark_argv
    try:
        proc = subprocess.run(argv, capture_output=True, timeout=600.0)
        if proc.returncode != 0 or not recording.is_file():
            cell_summary["jfr_note"] = "jfr rerun failed"
            return
        dump = subprocess.run(
            ["jfr", "print", "--json", str(recording)],
            capture_output=True, timeout=300.0,
        )
        payload = json.loads(dump.stdout.decode("utf-8"))
    except (OSError, subprocess.TimeoutExpired, ValueError) as exc:
        cell_summary["jfr_note"] = f"jfr rerun failed: {exc}"
        return
    hot = parse_jfr_hot_methods(payload)
    total = sum(h.samples for h in hot) or None
    write_hot_lists(recording.parent, hot, total_samples=total, jfr_json=payload)
    cell_summary["jfr_note"] = f"jfr hot list written ({len(hot)} methods)"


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

    jdk_version, plat, host = capture_environment(args.java)
    ensure_supervisor_binary(out)
    prune_default = PRUNE_FOR_ARTIFACT[args.artifact][0]

    deadline = time.monotonic() + args.budget_seconds
    raw_path = out / "samples.jsonl"
    samples_by_cell: dict[str, dict[str, list[dict]]] = {}
    cell_meta: dict[str, dict] = {}
    programs: dict[str, Path] = {}
    calibrated: dict[str, dict] = {}

    with raw_path.open("a", encoding="utf-8") as raw:
        if args.compile:
            scopes = SCOPE_FOR_FLAG[args.compile_scope]
            for cell in cells:
                for compiler in COMPILER_FOR_FLAG[args.compiler]:
                    for scope in scopes:
                        if compiler != "jvm-stage2" and scope != "backend":
                            continue
                        for prune in PRUNE_FOR_ARTIFACT[args.artifact]:
                            rec = compile_cell(
                                cell, compiler=compiler, opt=args.opt,
                                out_dir=out, repo_root=ROOT,
                                native_ghc=args.native_ghc,
                                stage1=args.stage1,
                                stage2_jar=args.stage2_jar, java=args.java,
                                artifact=args.artifact, profile=args.profile,
                                timeout_s=DEFAULT_COMPILE_TIMEOUT_S,
                                scope=scope, prune=prune,
                            )
                            rec["type"] = "compile"
                            raw.write(json.dumps(rec) + "\n")
        for cell in cells:
            if time.monotonic() > deadline:
                print("run_native_vs_jvm_bench: campaign budget exhausted",
                      file=sys.stderr)
                break
            seed_base = calibration["inputs"].get(cell["id"], {}).get(
                "seed_base", args.seed
            )
            input_sha = hashlib.sha256(
                json.dumps(cell["parameters"], sort_keys=True).encode()
            ).hexdigest()
            ck = f"{cell['id']}:{cell['variant']}:{mode}:{args.opt}"
            cell_meta[ck] = {
                "input_manifest_sha256": input_sha,
                "artifact_packaging": args.artifact,
                "compiler": None,
                "jdk_version": jdk_version,
                "platform": plat,
            }
            samples_by_cell.setdefault(ck, {})
            runtimes = (
                ["native", "temurin"] if args.jvm == "temurin"
                else ["native", "graalvm"] if args.jvm == "graal"
                else ["native", "temurin", "graalvm"]
            )
            reference: dict[int, tuple[bytes, int | None]] = {}
            for runtime in runtimes:
                key = cell_key(cell, runtime, mode, args.opt)
                if key in done:
                    continue
                program, builder, missing = ensure_runtime_program(
                    cell, runtime=runtime, out_dir=out, repo_root=ROOT,
                    native_ghc=args.native_ghc, stage1=args.stage1,
                    stage2_jar=args.stage2_jar, java=args.java, opt=args.opt,
                    profile=args.profile, prune=prune_default,
                    compile_timeout_s=DEFAULT_COMPILE_TIMEOUT_S,
                )
                if runtime == "native" and cell_meta[ck]["compiler"] is None:
                    cell_meta[ck]["compiler"] = builder
                if program is None:
                    record = new_sample(
                        benchmark=cell["id"], variant=cell["variant"],
                        mode=mode, runtime=runtime, block=0, fork=0,
                        input_manifest_sha256=input_sha,
                        artifact_sha256="missing-prerequisite",
                        wall_ns=None, outcome_kind="missing-prerequisite",
                        oracle=check_oracle(b"", 0, b"", 1),
                        campaign=args.tier, cell_key=key,
                        opt_level=args.opt,
                        artifact_packaging=args.artifact, compiler=builder,
                        jdk_version=jdk_version, platform=plat,
                        argv=[builder], host=host, clock="CLOCK_MONOTONIC",
                    )
                    record["note"] = (
                        f"missing prerequisite for {runtime}: {missing}"
                    )
                    raw.write(json.dumps(record) + "\n")
                    continue
                programs[key] = program
                if runtime != "native" and cell_meta[ck]["compiler"] in (
                    None, "native-ghc",
                ):
                    cell_meta[ck]["compiler"] = builder
                cal_key = f"{cell['id']}:{cell['variant']}"
                if args.calibrate and cal_key not in calibrated:
                    calibrated[cal_key] = calibrate_cell(
                        cell, runtime=runtime, program=program,
                        java=args.java, seed_base=seed_base,
                        timeout_s=DEFAULT_FORK_TIMEOUT_S,
                        profile=args.profile,
                    )
                    write_calibration(out, calibrated)
                extra = cell_param_args(cell)
                if cell["id"] == "json-parse-render":
                    extra.append(f"--fixture={json_fixture_path()}")
                label = f"{cell['id']}-{cell['variant']}-{runtime}-{mode}"
                fork_samples: list[dict] = []
                if mode == "warm-jit":
                    records, diagnostics = run_warm_cell(
                        cell, runtime=runtime, program=program, java=args.java,
                        warmup=args.warmup, iterations=args.iterations,
                        seed_base=seed_base,
                        timeout_s=DEFAULT_FORK_TIMEOUT_S, out_dir=out,
                        cell_label=label, extra_args=extra,
                        profile=args.profile,
                    )
                    if not diagnostics.get("metrics_ok"):
                        record = new_sample(
                            benchmark=cell["id"], variant=cell["variant"],
                            mode=mode, runtime=runtime, block=0, fork=0,
                            input_manifest_sha256=input_sha,
                            artifact_sha256=sha256_file(program)
                            if program.is_file() else "unknown",
                            wall_ns=None, outcome_kind="missing-diagnostic",
                            oracle=check_oracle(b"", 0, b"", 1),
                            campaign=args.tier, cell_key=key,
                            opt_level=args.opt,
                            artifact_packaging=args.artifact,
                            compiler=builder, jdk_version=jdk_version,
                            platform=plat, host=host, clock="CLOCK_MONOTONIC",
                        )
                        record["note"] = (
                            "warm metrics invalid: "
                            + str(diagnostics.get("metrics_reason"))
                        )
                        raw.write(json.dumps(record) + "\n")
                        continue
                    result_blob = "\n".join(
                        f"{r['seed']}={r['result']}" for r in records
                    ).encode()
                    if runtime == "native":
                        reference[-1] = (result_blob, 0)
                        oracle = check_oracle(result_blob, 0, result_blob, 0)
                    else:
                        native_blob = reference.get(-1, (b"", 1))[0]
                        oracle = check_oracle(
                            native_blob, 0, result_blob,
                            0 if native_blob == result_blob else 1,
                        )
                    eligible = oracle.measurement_eligible
                    for i, rec in enumerate(records):
                        sample = new_sample(
                            benchmark=cell["id"], variant=cell["variant"],
                            mode=mode, runtime=runtime, block=0, fork=0,
                            input_manifest_sha256=input_sha,
                            artifact_sha256=sha256_file(program),
                            wall_ns=rec["wall_ns"],
                            outcome_kind="exit", oracle=oracle,
                            campaign=args.tier, cell_key=key,
                            opt_level=args.opt,
                            artifact_packaging=args.artifact,
                            compiler=builder, jdk_version=jdk_version,
                            platform=plat, host=host, clock="CLOCK_MONOTONIC",
                        )
                        sample["iteration"] = i
                        sample["seed"] = rec["seed"]
                        raw.write(json.dumps(sample) + "\n")
                    fork_stat = (
                        sum(r["wall_ns"] for r in records) / len(records)
                        if records and eligible else None
                    )
                    fork_samples.append(
                        {"value": fork_stat, "censored": False,
                         "eligible": eligible and fork_stat is not None}
                    )
                else:
                    cold = run_cold_cell(
                        cell, runtime=runtime, program=program, java=args.java,
                        forks=args.forks,
                        seed_base=seed_base, extra_args=extra,
                        timeout_s=DEFAULT_FORK_TIMEOUT_S, out_dir=out,
                        profile=args.profile,
                    )
                    for i, sample_rec in enumerate(cold):
                        seed = sample_rec["seed"]
                        if runtime == "native":
                            reference[seed] = (
                                sample_rec["stdout"],
                                sample_rec["exit_code"],
                            )
                            oracle = check_oracle(
                                sample_rec["stdout"],
                                sample_rec["exit_code"] or 0,
                                sample_rec["stdout"],
                                sample_rec["exit_code"] or 0,
                            )
                        else:
                            native_out = reference.get(seed)
                            if native_out is None:
                                oracle = check_oracle(b"", 0, b"", 1)
                            else:
                                oracle = check_oracle(
                                    native_out[0], native_out[1] or 0,
                                    sample_rec["stdout"],
                                    sample_rec["exit_code"] or 0,
                                )
                        eligible = (
                            oracle.measurement_eligible
                            and not sample_rec["censored"]
                        )
                        record = new_sample(
                            benchmark=cell["id"], variant=cell["variant"],
                            mode=mode, runtime=runtime, block=i, fork=i,
                            input_manifest_sha256=input_sha,
                            artifact_sha256=sha256_file(program),
                            wall_ns=sample_rec["wall_ns"],
                            outcome_kind=sample_rec["outcome"],
                            oracle=oracle, campaign=args.tier, cell_key=key,
                            opt_level=args.opt,
                            artifact_packaging=args.artifact,
                            compiler=builder, jdk_version=jdk_version,
                            platform=plat, host=host, clock="CLOCK_MONOTONIC",
                        )
                        record["user_cpu_ns"] = sample_rec["user_cpu_ns"]
                        record["system_cpu_ns"] = sample_rec["system_cpu_ns"]
                        record["peak_rss_bytes"] = sample_rec["peak_rss_bytes"]
                        if mode == "phase-split":
                            record["phases"] = []
                        raw.write(json.dumps(record) + "\n")
                        if eligible:
                            fork_samples.append(
                                {"value": float(sample_rec["wall_ns"]),
                                 "censored": False, "eligible": True}
                            )
                        elif sample_rec["censored"]:
                            fork_samples.append(
                                {"value": None, "censored": True,
                                 "eligible": False}
                            )
                series = samples_by_cell[ck].setdefault(runtime, [])
                series.extend(fork_samples)
            if args.calibrate:
                missing_key = f"{cell['id']}:{cell['variant']}"
                if missing_key not in calibrated:
                    calibrated[missing_key] = {
                        "benchmark": cell["id"],
                        "variant": cell["variant"],
                        "status": "skipped-no-program",
                    }
                    write_calibration(out, calibrated)

    flat: dict[str, dict[str, list[float]]] = {}
    for ck, series in samples_by_cell.items():
        flat[ck] = {
            runtime: [s["value"] for s in samples if s.get("eligible")]
            for runtime, samples in series.items()
        }
    summary = {
        "schema": "ghcjvm-native-jvm-summary-v1",
        "materiality_threshold": 0.05,
        "mode": mode,
        "opt": args.opt,
        "tier": args.tier,
        "environment": {
            "jdk_version": jdk_version,
            "platform": plat,
            "host": host,
        },
        "cells": summarize_cells(flat, cell_meta, threshold=0.05,
                                 jfr_threshold=args.jfr_threshold),
    }

    if args.compare:
        try:
            baseline = json.loads(args.compare.read_text(encoding="utf-8"))
        except (FileNotFoundError, json.JSONDecodeError) as exc:
            print(f"run_native_vs_jvm_bench: cannot read baseline: {exc}",
                  file=sys.stderr)
            return 2
        base_cells = {
            c.get("cell_key", ""): c for c in baseline.get("cells", [])
        }
        for cell_summary in summary["cells"]:
            base = base_cells.get(cell_summary.get("cell_key", ""))
            if base is None:
                cell_summary["classification"] = "unresolved"
                cell_summary["baseline_note"] = "no baseline cell"
                continue
            problems = check_baseline_compatible(cell_summary, base)
            if problems:
                cell_summary["classification"] = "unresolved"
                cell_summary["baseline_note"] = "; ".join(problems)
                continue
            candidate_ratio = cell_summary.get("ratio")
            baseline_ratio = base.get("ratio")
            if candidate_ratio is None or not baseline_ratio:
                cell_summary["classification"] = "unresolved"
                cell_summary["baseline_note"] = (
                    "missing ratio for candidate/baseline comparison"
                )
                continue
            relative = candidate_ratio / baseline_ratio
            cell_summary["baseline_ratio"] = baseline_ratio
            cell_summary["baseline_relative"] = relative
            if relative > 1 + 0.05:
                cell_summary["classification"] = "regression"
            elif relative < 1 - 0.05:
                cell_summary["classification"] = "improvement"
            else:
                cell_summary["classification"] = "inconclusive"

    if args.jfr:
        for cell_summary in summary["cells"]:
            if not cell_summary.get("jfr_triggered"):
                continue
            program = programs.get(cell_summary["cell_key"])
            maybe_jfr_rerun(
                cell_summary=cell_summary, program=program,
                benchmark_argv=[
                    f"--variant={cell_summary['variant']}",
                    f"--warmup={args.warmup}",
                    f"--iterations={args.iterations}",
                ],
                java=args.java, out_dir=out,
                jfr_threshold=args.jfr_threshold,
                profile=args.profile,
            )

    if args.perf:
        run_perf_diagnostics(
            summary, programs, java=args.java, profile=args.profile,
            mode=mode, opt=args.opt, out_dir=out,
            timeout_s=DEFAULT_FORK_TIMEOUT_S,
        )

    json_path = args.json or (out / "summary.json")
    json_path.write_text(json.dumps(summary, indent=2) + "\n", encoding="utf-8")
    print(f"wrote {raw_path} and {json_path} ({len(cells)} cells selected)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
