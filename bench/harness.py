# SPDX-License-Identifier: Apache-2.0
"""Compile and run the measurement-only BenchProbe outside the worktree."""
from __future__ import annotations

import json
import os
import shutil
import subprocess
import tempfile
import time
from pathlib import Path
from typing import Any

from bench.phase_timers import PhaseTimer, phases_enabled
from bench.samples import new_sample

PROBE_SRC = Path(__file__).resolve().parent / "probe" / "BenchProbe.java"


def _java_home() -> str | None:
    return os.environ.get("JAVA_HOME")


def _tool(name: str) -> str:
    home = _java_home()
    if home:
        return str(Path(home) / "bin" / name)
    return name


def compile_probe(class_dir: Path) -> list[str]:
    """javac BenchProbe.java -d class_dir. Returns the argv used."""
    class_dir.mkdir(parents=True, exist_ok=True)
    argv = [_tool("javac"), "-d", str(class_dir), str(PROBE_SRC)]
    proc = subprocess.run(argv, capture_output=True, text=True, check=False)
    if proc.returncode != 0:
        raise RuntimeError(
            "javac failed:\n" + (proc.stderr or proc.stdout or "(no output)")
        )
    return argv


def run_probe(class_dir: Path, mode: str, *, jvm_opts: list[str] | None = None) -> dict[str, Any]:
    """Run BenchProbe and return exit, stdout, stderr, wall_ns."""
    argv = [_tool("java"), *(jvm_opts or []), "-cp", str(class_dir), "BenchProbe", mode]
    t0 = time.perf_counter_ns()
    proc = subprocess.run(argv, capture_output=True, text=True, check=False)
    t1 = time.perf_counter_ns()
    return {
        "argv": argv,
        "exit_code": proc.returncode,
        "stdout": proc.stdout,
        "stderr": proc.stderr,
        "wall_ns": t1 - t0,
    }


def measure_startup(*, class_dir: Path | None = None, reps: int = 3) -> dict[str, Any]:
    """Cold-ish JVM starts of BenchProbe startup; keep every raw wall_ns."""
    timer = PhaseTimer()
    own_tmpdir = None
    if class_dir is None:
        own_tmpdir = tempfile.mkdtemp(prefix="ghc-jvm-bench-")
        class_dir = Path(own_tmpdir)
    try:
        with timer.phase("compile_probe"):
            compile_argv = compile_probe(class_dir)
        walls: list[int] = []
        stdouts: list[str] = []
        exits: list[int] = []
        last_argv: list[str] = []
        for i in range(reps):
            with timer.phase(f"startup_rep_{i}"):
                result = run_probe(class_dir, "startup")
            walls.append(int(result["wall_ns"]))
            stdouts.append(result["stdout"])
            exits.append(int(result["exit_code"]))
            last_argv = list(result["argv"])
        sample = new_sample(
            kind="startup",
            phases_enabled=timer.enabled,
            argv=last_argv,
            raw={
                "reps": reps,
                "wall_ns": walls,
                "exit_codes": exits,
                # Functional identity strings for smoke comparison (not timings).
                "stdout_text": stdouts,
                "compile_argv": compile_argv,
                "phases": timer.raw_phases(),
            },
            notes="raw wall_ns per rep; no warmup discard; no threshold",
        )
        return sample
    finally:
        if own_tmpdir is not None:
            shutil.rmtree(own_tmpdir, ignore_errors=True)


def measure_metaspace(*, class_dir: Path | None = None) -> dict[str, Any]:
    """One metaspace probe run; keep the MXBean dump and wall_ns."""
    timer = PhaseTimer()
    own_tmpdir = None
    if class_dir is None:
        own_tmpdir = tempfile.mkdtemp(prefix="ghc-jvm-bench-")
        class_dir = Path(own_tmpdir)
    try:
        with timer.phase("compile_probe"):
            compile_argv = compile_probe(class_dir)
        with timer.phase("metaspace_run"):
            result = run_probe(class_dir, "metaspace")
        probe_json: dict[str, Any] | None = None
        parse_error = None
        try:
            probe_json = json.loads(result["stdout"])
        except json.JSONDecodeError as exc:
            parse_error = str(exc)
        sample = new_sample(
            kind="metaspace",
            phases_enabled=timer.enabled,
            argv=list(result["argv"]),
            raw={
                "wall_ns": int(result["wall_ns"]),
                "exit_code": int(result["exit_code"]),
                "stdout_text": result["stdout"],
                "stderr_text": result["stderr"],
                "probe": probe_json,
                "parse_error": parse_error,
                "compile_argv": compile_argv,
                "phases": timer.raw_phases(),
            },
            notes="non-heap MXBean dump from BenchProbe; raw only",
        )
        return sample
    finally:
        if own_tmpdir is not None:
            shutil.rmtree(own_tmpdir, ignore_errors=True)


def measure_phases_demo() -> dict[str, Any]:
    """Exercise the phase timer alone (no JVM). Useful for flag-on smoke."""
    timer = PhaseTimer()
    with timer.phase("demo_a"):
        time.sleep(0.001)
    with timer.phase("demo_b"):
        time.sleep(0.001)
    return new_sample(
        kind="phase",
        phases_enabled=timer.enabled,
        argv=["bench.harness.measure_phases_demo"],
        raw={"phases": timer.raw_phases()},
        notes="harness-internal phase demo; no JVM",
    )


# Re-export for callers that only need the flag predicate.
__all__ = [
    "compile_probe",
    "measure_metaspace",
    "measure_phases_demo",
    "measure_startup",
    "phases_enabled",
    "run_probe",
]
