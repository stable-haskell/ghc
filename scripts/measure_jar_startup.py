#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Retain bounded, sandboxed evidence for repeated packaged ``java -jar`` runs.

The driver records outer wall time across the genuine same-PID exec and local
phase records from each JVM image. It never compares nanoTime values across
images or claims a cold cache. Failed runs remain in the evidence directory.
Each completed launch prints one flushed progress line; nothing is printed
while a child is still running.
"""
from __future__ import annotations

import argparse
import hashlib
import json
import os
import platform
import resource
import shutil
import signal
import subprocess
import sys
import time
import threading
import zipfile
from pathlib import Path

import jvm_sandbox

PHASES = {
    "jar_read", "metadata_parse", "reachability_linking",
    "generated_class_load_init", "rts_init", "haskell_run_main_io", "shutdown",
}
OUTPUT_CAP = jvm_sandbox.OUTPUT_CAP


def digest(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as src:
        for block in iter(lambda: src.read(1024 * 1024), b""):
            h.update(block)
    return h.hexdigest()


# Note [B3 hoisted size multipliers]: the unit table used to be rebuilt
# as a fresh dict on every ``cap_bytes`` call. The module-level map is
# consulted identically with no per-call allocation.
_SIZE_MULTIPLIERS = {"k": 1024, "m": 1024**2, "g": 1024**3, "t": 1024**4}


def cap_bytes(value: str) -> int:
    value = value.strip()
    suffix = value[-1:].lower()
    return int(value[:-1]) * _SIZE_MULTIPLIERS[suffix] if suffix in _SIZE_MULTIPLIERS else int(value)


def effective_cpu_limits(requested_seconds: int,
                         inherited: tuple[int, int]) -> tuple[int, int]:
    """Bound child soft/hard CPU limits without raising either inherited cap."""
    inherited_soft, inherited_hard = inherited
    infinity = resource.RLIM_INFINITY

    def bounded(value: int) -> int:
        return requested_seconds if value == infinity else min(requested_seconds, value)

    soft = bounded(inherited_soft)
    hard = bounded(inherited_hard)
    # A valid inherited pair has soft <= hard; applying the same requested cap
    # preserves that ordering.
    if soft > hard:
        raise ValueError("inherited CPU soft limit exceeds inherited hard limit")
    return soft, hard


def clean_environment(home: Path, tmp: Path) -> dict[str, str]:
    # Deliberately no inherited Java option variables or unrelated task env.
    return {"PATH": "/usr/bin:/bin", "LC_ALL": "C", "HOME": str(home),
            "TMPDIR": str(tmp), "TMP": str(tmp), "TEMP": str(tmp)}


def kill_owned_group(proc: subprocess.Popen[bytes]) -> None:
    if proc.poll() is None:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
    try:
        proc.wait(timeout=5)
    except subprocess.TimeoutExpired:
        # The group signal is scoped to this Popen's new session.
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        proc.wait(timeout=5)
    if proc.stdout is not None:
        proc.stdout.close()
    if proc.stderr is not None:
        proc.stderr.close()


def group_verdict(pgid: int) -> str:
    try:
        os.killpg(pgid, 0)
    except ProcessLookupError:
        return "clean"
    except PermissionError:
        return "unknown"
    return "survived"


def sample_rss(proc: subprocess.Popen[bytes], cap_bytes: int,
               stop: threading.Event, result: dict[str, object]) -> None:
    peak = 0
    samples = 0
    while proc.poll() is None and not stop.is_set():
        try:
            sample = subprocess.run(["/bin/ps", "-o", "rss=", "-p", str(proc.pid)],
                                    capture_output=True, text=True, timeout=2, check=False)
            output = sample.stdout.strip()
            if sample.returncode != 0 or not output:
                # ps can lose a race with process exit. Preserve that benign
                # case; a live process without a sample cannot be left running
                # without the configured RSS bound.
                if proc.poll() is None and not stop.is_set():
                    result["rss_sampling_error"] = (
                        f"ps returned {sample.returncode} without an RSS sample")
                    try:
                        os.killpg(proc.pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                break
            value = int(output) * 1024
            samples += 1
            peak = max(peak, value)
            if value >= cap_bytes:
                result["rss_cap_exceeded"] = True
                try:
                    os.killpg(proc.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                break
        except (OSError, ValueError, subprocess.TimeoutExpired) as exc:
            if proc.poll() is None and not stop.is_set():
                result["rss_sampling_error"] = str(exc)
                try:
                    os.killpg(proc.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
            break
        if stop.wait(0.1):
            break
    result["observed_peak_rss_bytes"] = peak or None
    result["rss_sample_count"] = samples
    result["rss_sampling_unknown"] = samples == 0 or result.get("rss_sampling_error") is not None


def read_trace(path: Path) -> list[dict[str, object]]:
    if not path.is_file():
        return []
    records: list[dict[str, object]] = []
    for line in path.read_text(encoding="utf-8").splitlines():
        record = json.loads(line)
        if not isinstance(record, dict):
            raise ValueError("trace record is not a JSON object")
        records.append(record)
    return records


def driver_lifecycle_stages(start_ns: int, marks: dict[str, int]) -> dict[str, object]:
    """Summarize optional parent-clock checkpoints around one child run.

    These intervals explain driver-side accounting. ``child_and_stream_drain``
    still includes JVM startup, both process images, and stream collection; it
    must not be interpreted as a Java-only phase or compared as an exact clock
    boundary with the image-local trace.
    """
    boundaries = ["spawn_return", "streams_drained", "sampler_joined",
                  "cleanup_done", "orphan_check_done"]
    previous = start_ns
    stages: dict[str, int] = {}
    names = ["spawn_call", "child_and_stream_drain", "sampler_stop_and_join",
             "owned_process_cleanup", "orphan_check"]
    for name, boundary in zip(names, boundaries):
        current = marks[boundary]
        if current < previous:
            raise ValueError(f"driver lifecycle clock moved backwards at {boundary}")
        stages[name] = current - previous
        previous = current
    return {
        "clock": "parent_time.perf_counter_ns",
        "stages_ns": stages,
        "elapsed_ns": previous - start_ns,
        "meaning": (
            "driver lifecycle intervals; child_and_stream_drain includes JVM startup, "
            "process images, and stream collection; not Java-only time"),
    }


def run_one(java: Path, jdk: Path, jar: Path, outdir: Path, index: int,
            timeout: float, heap_cap: str, cpu_cap: int, rss_cap_bytes: int,
            args: list[str], driver_lifecycle_timings: bool = False) -> dict[str, object]:
    run_dir = outdir / f"launch-{index:02d}"
    run_dir.mkdir()
    work = run_dir / "work"
    cwd = work / "cwd"
    home = work / "home"
    tmp = work / "tmp"
    inputs = run_dir / "inputs"
    for directory in (work, cwd, home, tmp, inputs):
        directory.mkdir(parents=True)
    jar_copy = inputs / "program.jar"
    shutil.copyfile(jar, jar_copy)
    jar_copy.chmod(0o444)
    trace = work / "startup-trace.jsonl"
    stdout_path, stderr_path = run_dir / "stdout.bin", run_dir / "stderr.bin"
    cmd = [str(java), f"-Xmx{heap_cap}", f"-XX:ActiveProcessorCount={cpu_cap}",
           "-XX:ReservedCodeCacheSize=64m", "-XX:-UsePerfData",
           f"-Duser.home={home}", f"-Djava.io.tmpdir={tmp}",
           f"-Dghcjvm.startup.trace={trace}", "-jar", str(jar_copy), *args]
    profile = jvm_sandbox.profile(work.resolve(), java.resolve(), [jar_copy.resolve()], jdk.resolve())
    profile_path = run_dir / "profile.sb"
    profile_path.write_text(profile, encoding="utf-8")
    launch = [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile_path), *cmd]

    def limits() -> None:
        requested = max(1, int(timeout) + 1)
        inherited = resource.getrlimit(resource.RLIMIT_CPU)
        resource.setrlimit(resource.RLIMIT_CPU, effective_cpu_limits(requested, inherited))

    before = resource.getrusage(resource.RUSAGE_CHILDREN)
    start = time.perf_counter_ns()
    marks: dict[str, int] = {}
    proc = subprocess.Popen(launch, cwd=cwd, env=clean_environment(home, tmp),
                            stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE, start_new_session=True, preexec_fn=limits)
    if driver_lifecycle_timings:
        marks["spawn_return"] = time.perf_counter_ns()
    timed_out = False
    ended: str | None = None
    stdout_bytes = stderr_bytes = b""
    pgid = proc.pid
    sampler_stop = threading.Event()
    sampled: dict[str, object] = {"observed_peak_rss_bytes": None, "rss_cap_exceeded": False}
    sampler = threading.Thread(target=sample_rss, args=(proc, rss_cap_bytes, sampler_stop, sampled),
                               name=f"startup-rss-{index}", daemon=True)
    sampler.start()
    try:
        stdout_bytes, stderr_bytes, ended = jvm_sandbox._read(
            proc, time.monotonic() + timeout, OUTPUT_CAP)
        if driver_lifecycle_timings:
            marks["streams_drained"] = time.perf_counter_ns()
        timed_out = ended == "timeout"
    except BaseException:
        kill_owned_group(proc)
        raise
    finally:
        sampler_stop.set()
        sampler.join(timeout=3)
        if driver_lifecycle_timings:
            marks["sampler_joined"] = time.perf_counter_ns()
        kill_owned_group(proc)
        if driver_lifecycle_timings:
            marks["cleanup_done"] = time.perf_counter_ns()
    rc = proc.returncode
    orphan_verdict = group_verdict(pgid)
    if driver_lifecycle_timings:
        marks["orphan_check_done"] = time.perf_counter_ns()
    wall_ns = time.perf_counter_ns() - start
    stdout_path.write_bytes(stdout_bytes)
    stderr_path.write_bytes(stderr_bytes)
    after = resource.getrusage(resource.RUSAGE_CHILDREN)
    try:
        trace_records = read_trace(trace)
        trace_error = None
    except (OSError, UnicodeError, ValueError) as exc:
        trace_records, trace_error = [], str(exc)
    phase_rows = [phase for record in trace_records if isinstance(record.get("phases"), list)
                  for phase in record["phases"] if isinstance(phase, dict)]
    phase_names = {phase.get("name") for phase in phase_rows}
    valid_phase_values = all(
        isinstance(phase.get("count"), int) and phase["count"] > 0
        and isinstance(phase.get("inclusive_ns"), int) and phase["inclusive_ns"] >= 0
        and isinstance(phase.get("exclusive_ns"), int)
        and 0 <= phase["exclusive_ns"] <= phase["inclusive_ns"]
        for phase in phase_rows)
    ids = [record.get("image_id") for record in trace_records]
    pids = [record.get("pid") for record in trace_records]
    reported_flags = trace_records[-1].get("safe_vm_flags", []) if trace_records else []
    valid_trace = (
        len(trace_records) == 2
        and [record.get("boundary") for record in trace_records] == ["before_exec", "image_exit"]
        and all(record.get("clock") == "local_System.nanoTime" for record in trace_records)
        and all(isinstance(image_id, str) and image_id for image_id in ids)
        and len(set(ids)) == 2
        and all(isinstance(pid, int) and pid > 0 for pid in pids)
        and len(set(pids)) == 1 and pids[0] == pgid
        and phase_names == PHASES and len(phase_rows) == len(PHASES) and valid_phase_values
        and trace_records[0].get("exit_status") is None
        and trace_records[-1].get("exit_status") == 0
        and trace_records[-1].get("trace_configured") is True
        and "other untimed launcher/runtime work" in str(trace_records[-1].get("unattributed"))
        and isinstance(reported_flags, list)
        and all(isinstance(flag, str) for flag in reported_flags)
        and set(reported_flags) == {
            f"-Xmx{heap_cap}", f"-XX:ActiveProcessorCount={cpu_cap}",
            "-XX:ReservedCodeCacheSize=64m", "-XX:-UsePerfData", "-Xrs",
            "-Dghcjvm.reexec.xrs=true"}
    )
    result: dict[str, object] = {
        "launch_index": index,
        "launch_class": "first_launch" if index == 1 else "subsequent_launch",
        "status": rc, "timed_out": timed_out, "ended": ended,
        "orphan_verdict": orphan_verdict, "accepted_trace": valid_trace,
        "trace_error": trace_error, "wall_ns": wall_ns,
        "rusage_children_user_cpu_ns_delta": round((after.ru_utime - before.ru_utime) * 1e9),
        "rusage_children_system_cpu_ns_delta": round((after.ru_stime - before.ru_stime) * 1e9),
        "heap_cap_bytes": cap_bytes(heap_cap), "observed_peak_heap_bytes": None,
        "observed_peak_rss_bytes": sampled.get("observed_peak_rss_bytes"),
        "rss_cap_bytes": rss_cap_bytes,
        "rss_cap_exceeded": sampled.get("rss_cap_exceeded", False),
        "rss_sampling_error": sampled.get("rss_sampling_error"),
        "rss_sample_count": sampled.get("rss_sample_count", 0),
        "rss_sampling_unknown": sampled.get("rss_sampling_unknown", True),
        "peak_memory_note": "ps sampled every 100 ms; transient peaks may be missed. Xmx is a cap, not measured peak heap.",
        "program_argument_count": len(args), "vm_flags": cmd[1:8],
        "trace_records": trace_records, "trace_present": trace.is_file(),
        "stdout_file": stdout_path.name, "stdout_bytes": len(stdout_bytes),
        "stdout_sha256": digest(stdout_path), "stderr_file": stderr_path.name,
        "stderr_bytes": len(stderr_bytes), "stderr_sha256": digest(stderr_path),
        "owned_java_tmp_entries": sorted(p.relative_to(tmp).as_posix() for p in tmp.rglob("*")),
    }
    if driver_lifecycle_timings:
        result["driver_lifecycle"] = driver_lifecycle_stages(start, marks)
    accepted = (rc == 0 and ended is None and orphan_verdict == "clean" and valid_trace
                and not sampled.get("rss_cap_exceeded") and sampled.get("rss_sampling_error") is None
                and sampled.get("rss_sample_count", 0) > 0
                and not sampled.get("rss_sampling_unknown", True)
                and stdout_bytes == b"Hello JVM!\n" and stderr_bytes == b"")
    result["accepted"] = accepted
    (run_dir / "run.json").write_text(json.dumps(result, indent=2, sort_keys=True) + "\n")
    return result


def java_version(java: Path, env: dict[str, str]) -> str:
    proc = subprocess.run([str(java), "-version"], stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, env=env, timeout=15, check=False)
    return (proc.stderr + proc.stdout).decode("utf-8", "replace")


def source_binding() -> tuple[str, bool]:
    root = Path(__file__).resolve().parents[1]
    revision = subprocess.run(["git", "-C", str(root), "rev-parse", "HEAD"],
                              capture_output=True, check=True, text=True).stdout.strip()
    dirty = bool(subprocess.run(
        ["git", "-C", str(root), "status", "--porcelain", "--untracked-files=no"],
        capture_output=True, check=True, text=True).stdout.strip())
    return revision, dirty


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--jar", required=True, type=Path)
    parser.add_argument("--output", required=True, type=Path)
    parser.add_argument("--runs", type=int, default=5)
    parser.add_argument("--timeout", type=float, default=120.0)
    parser.add_argument("--heap-cap", default="1g")
    parser.add_argument("--cpu-cap", type=int, default=4)
    parser.add_argument("--rss-cap-mib", type=int, default=4096)
    parser.add_argument(
        "--driver-lifecycle-timings", action="store_true",
        help="record optional parent-clock spawn, drain, and cleanup intervals")
    parser.add_argument("--java")
    parser.add_argument("args", nargs=argparse.REMAINDER)
    opts = parser.parse_args(argv)
    args = opts.args[1:] if opts.args[:1] == ["--"] else opts.args
    jar = opts.jar.resolve()
    opts.output = opts.output.resolve()
    if not jar.is_file() or not zipfile.is_zipfile(jar):
        parser.error(f"--jar is not a readable JAR: {jar}")
    if not 1 <= opts.runs <= 20 or opts.timeout <= 0 or opts.cpu_cap < 1 or opts.rss_cap_mib < 1:
        parser.error("runs must be 1..20; timeout, cpu-cap and rss-cap-mib must be positive")
    if opts.output.exists() and any(opts.output.iterdir()):
        parser.error(f"--output directory must be empty: {opts.output}")
    opts.output.mkdir(parents=True, exist_ok=True)
    java_value = opts.java or (str(Path(os.environ["JAVA_HOME"]) / "bin" / "java")
                               if os.environ.get("JAVA_HOME") else shutil.which("java"))
    if not java_value:
        parser.error("cannot find java; pass --java or set JAVA_HOME")
    java = Path(java_value).resolve()
    jdk = Path(os.environ.get("JAVA_HOME", java.parent.parent)).resolve()
    revision, dirty = source_binding()
    if dirty:
        parser.error("tracked source is dirty; commit or restore it before measurement")
    env = {"PATH": "/usr/bin:/bin", "LC_ALL": "C", "HOME": str(opts.output.resolve())}
    requested_cpu_seconds = max(1, int(opts.timeout) + 1)
    effective_cpu_seconds = effective_cpu_limits(
        requested_cpu_seconds, resource.getrlimit(resource.RLIMIT_CPU))[0]
    summary: dict[str, object] = {
        "schema": 2, "jar": str(jar), "jar_bytes": jar.stat().st_size,
        "jar_sha256": digest(jar), "source_revision": revision,
        "source_tracked_tree_dirty": dirty, "java": str(java),
        "java_version": java_version(java, env),
        "host": {"system": platform.platform(), "machine": platform.machine(),
                 "cpu_count": os.cpu_count()},
        "resource_caps": {"wall_seconds": opts.timeout,
                          "cpu_seconds": effective_cpu_seconds,
                          "requested_cpu_seconds": requested_cpu_seconds,
                          "effective_cpu_seconds": effective_cpu_seconds,
                          "observed_rss_cap_bytes": opts.rss_cap_mib * 1024**2,
                          "output_bytes_per_stream": OUTPUT_CAP,
                          "heap_cap_bytes": cap_bytes(opts.heap_cap),
                          "active_processor_count": opts.cpu_cap},
        "selected_vm_flags": [f"-Xmx{opts.heap_cap}", f"-XX:ActiveProcessorCount={opts.cpu_cap}",
                              "-XX:ReservedCodeCacheSize=64m", "-XX:-UsePerfData",
                              "-Duser.home=<owned per-launch directory>",
                              "-Djava.io.tmpdir=<owned per-launch directory>",
                              "-Dghcjvm.startup.trace=<owned per-launch file>",
                              "-Xrs (post-exec)", "-Dghcjvm.reexec.xrs=true (post-exec)"],
        "environment_policy": "fixed allowlist; owned HOME/TMP/cwd; no inherited Java option variables",
        "sandbox_policy": "existing jvm_sandbox profile; network/fork denied; JDK and copied JAR readable",
        "cache_policy": "no cache flush; first launch separated from subsequent launches",
        "outer_wall_time": "driver monotonic wall time across complete java process and genuine exec",
        "phase_clock_policy": "each JVM image has local nanoTime; JVM startup/exec and other launcher/runtime work are not separately attributed",
        "cpu_measurement_scope": "RUSAGE_CHILDREN cumulative child usage delta includes completed ps samplers and wrapper children where collected; not Java-only CPU",
        "requested_launch_count": opts.runs,
        "runs": [],
    }
    runs = []
    for i in range(1, opts.runs + 1):
        run = run_one(java, jdk, jar, opts.output, i, opts.timeout, opts.heap_cap,
                      opts.cpu_cap, opts.rss_cap_mib * 1024**2, args,
                      driver_lifecycle_timings=opts.driver_lifecycle_timings)
        runs.append(run)
        # Genuine completed-launch progress only: emitted strictly after
        # run_one returns, so a stalled child produces no further lines.
        # run.json/summary.json content, caps, and acceptance are unchanged.
        print(f"measure_jar_startup: launch {i} complete accepted={run.get('accepted')} "
              f"wall_ns={run.get('wall_ns')}", flush=True)
        if not run["accepted"]:
            summary["stopped_after_rejection"] = True
            break
    summary["runs"] = runs
    (opts.output / "summary.json").write_text(json.dumps(summary, indent=2, sort_keys=True) + "\n")
    print(f"measure_jar_startup: {len(runs)} launches recorded; evidence={opts.output}")
    rejected = [run["launch_index"] for run in runs if not run["accepted"]]
    if rejected:
        print(f"measure_jar_startup: rejected launches {rejected}; raw evidence retained", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
