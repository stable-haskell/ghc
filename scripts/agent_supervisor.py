#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervise a child process tree with wall, silence, process, and log caps."""
from __future__ import annotations

import os
import signal
import subprocess
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Mapping, Sequence

ALLOWED_PROCESS_CAP_METRICS = frozenset({"client_pgid_only", "complete_tree"})


class SupervisorStop(RuntimeError):
    def __init__(self, code: str, message: str):
        super().__init__(message)
        self.code = code


@dataclass(frozen=True)
class ProcessCapSample:
    count: int
    stop_reason: str | None = None


ProcessCapObserver = Callable[[int], ProcessCapSample]


@dataclass
class SupervisorResult:
    exit_code: int | None
    wall_seconds: float
    log_bytes: int
    max_processes: int
    stop_reason: str | None
    stdout_path: Path
    stderr_path: Path
    child_pid: int | None = None


def _descendant_count(pid: int) -> int:
    try:
        out = subprocess.check_output(["ps", "-o", "pid=", "-g", str(pid)], text=True)
    except (subprocess.CalledProcessError, FileNotFoundError):
        return 1
    pids = [line.strip() for line in out.splitlines() if line.strip()]
    return max(1, len(pids))


def _kill_one(pid: int, sig: int) -> None:
    for killer in (os.killpg, os.kill):
        try:
            killer(pid, sig)
            return
        except (ProcessLookupError, PermissionError, OSError):
            continue


def _kill_group(pid: int) -> None:
    _kill_one(pid, signal.SIGTERM)
    time.sleep(0.2)
    _kill_one(pid, signal.SIGKILL)


def terminate_process_group(pid: int) -> None:
    """Terminate a child session/process group (for caps and signal handlers)."""
    _kill_group(pid)


def process_group_alive(pid: int) -> bool:
    if pid <= 0:
        return False
    try:
        out = subprocess.check_output(
            ["ps", "-p", str(pid), "-o", "pid="],
            stderr=subprocess.DEVNULL,
            text=True,
        )
    except (subprocess.CalledProcessError, FileNotFoundError):
        return False
    return bool(out.strip())


def wait_process_group_gone(pid: int, timeout: float = 5.0) -> bool:
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if not process_group_alive(pid):
            return True
        time.sleep(0.1)
    return not process_group_alive(pid)


def _validate_process_cap_metric(process_cap_metric: str) -> None:
    if process_cap_metric not in ALLOWED_PROCESS_CAP_METRICS:
        raise ValueError(
            f"unknown process_cap_metric {process_cap_metric!r}; "
            f"expected one of {sorted(ALLOWED_PROCESS_CAP_METRICS)}"
        )


def _normalize_complete_tree_sample(
    sample: object,
    *,
    fallback_count: int,
) -> ProcessCapSample:
    if not isinstance(sample, ProcessCapSample):
        return ProcessCapSample(
            count=fallback_count,
            stop_reason="attribution-error",
        )
    if sample.stop_reason:
        return sample
    if not isinstance(sample.count, int) or isinstance(sample.count, bool):
        return ProcessCapSample(
            count=fallback_count,
            stop_reason="attribution-error",
        )
    if sample.count < 1:
        return ProcessCapSample(
            count=fallback_count,
            stop_reason="attribution-error",
        )
    return sample


def _sample_complete_tree(
    process_cap_observer: ProcessCapObserver | None,
    client_pid: int,
    fallback_count: int,
) -> ProcessCapSample:
    if process_cap_observer is None:
        return ProcessCapSample(
            count=fallback_count,
            stop_reason="attribution-unavailable",
        )
    try:
        raw = process_cap_observer(client_pid)
    except Exception:
        return ProcessCapSample(
            count=fallback_count,
            stop_reason="attribution-error",
        )
    return _normalize_complete_tree_sample(raw, fallback_count=fallback_count)


def run_supervised(
    argv: Sequence[str],
    cwd: Path,
    env: Mapping[str, str],
    stdout_path: Path,
    stderr_path: Path,
    wall_seconds: int,
    no_output_seconds: int,
    max_processes: int,
    max_log_bytes: int,
    poll_seconds: float = 0.2,
    on_child_started: Callable[[int], None] | None = None,
    process_cap_metric: str = "client_pgid_only",
    process_cap_observer: ProcessCapObserver | None = None,
) -> SupervisorResult:
    _validate_process_cap_metric(process_cap_metric)
    stdout_path.parent.mkdir(parents=True, exist_ok=True)
    started = time.monotonic()
    last_output = started
    last_size = 0
    max_seen = 1
    with stdout_path.open("wb") as out_f, stderr_path.open("wb") as err_f:
        proc = subprocess.Popen(
            list(argv),
            cwd=str(cwd),
            env=dict(env),
            stdout=out_f,
            stderr=err_f,
            start_new_session=True,
        )
        if on_child_started is not None:
            on_child_started(proc.pid)
        stop_reason = None
        try:
            while True:
                rc = proc.poll()
                if rc is not None:
                    break
                now = time.monotonic()
                wall = now - started
                size = stdout_path.stat().st_size + stderr_path.stat().st_size
                if size > last_size:
                    last_output = now
                    last_size = size
                if process_cap_metric == "complete_tree":
                    sample = _sample_complete_tree(
                        process_cap_observer,
                        proc.pid,
                        max_seen,
                    )
                    if sample.stop_reason:
                        stop_reason = sample.stop_reason
                        terminate_process_group(proc.pid)
                        break
                    max_seen = max(max_seen, sample.count)
                else:
                    max_seen = max(max_seen, _descendant_count(proc.pid))
                if size > max_log_bytes:
                    stop_reason = "log-cap"
                    terminate_process_group(proc.pid)
                    break
                if max_seen > max_processes:
                    stop_reason = "process-cap"
                    terminate_process_group(proc.pid)
                    break
                if wall > wall_seconds:
                    stop_reason = "timeout"
                    terminate_process_group(proc.pid)
                    break
                if (now - last_output) > no_output_seconds:
                    stop_reason = "no-output"
                    terminate_process_group(proc.pid)
                    break
                time.sleep(poll_seconds)
            if proc.poll() is None:
                try:
                    proc.wait(timeout=2)
                except subprocess.TimeoutExpired:
                    terminate_process_group(proc.pid)
        finally:
            if proc.poll() is None:
                terminate_process_group(proc.pid)
            wait_process_group_gone(proc.pid)
    wall = time.monotonic() - started
    log_bytes = stdout_path.stat().st_size + stderr_path.stat().st_size
    return SupervisorResult(
        exit_code=proc.returncode,
        wall_seconds=wall,
        log_bytes=log_bytes,
        max_processes=max_seen,
        stop_reason=stop_reason,
        stdout_path=stdout_path,
        stderr_path=stderr_path,
        child_pid=proc.pid,
    )
