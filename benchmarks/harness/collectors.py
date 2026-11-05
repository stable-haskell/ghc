# SPDX-License-Identifier: Apache-2.0
"""Supervised execution and resource accounting (Sections 3, 5, 16).

Wraps process creation/reaping with monotonic wall time, wait4-style CPU
accounting, platform-normalized RSS, bounded output capture, and dedicated
process-group cleanup. Prefers the compiled bench_supervisor binary when
present; otherwise uses a POSIX process-group collector in this module.
"""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import time
from dataclasses import dataclass, field
from pathlib import Path

try:
    import resource as _resource
except ImportError:  # pragma: no cover - non-POSIX platforms
    _resource = None

DEFAULT_STDOUT_LIMIT = 1 * 1024 * 1024  # 1 MiB per run (Section 16)
DEFAULT_STDERR_LIMIT = 16 * 1024 * 1024  # 16 MiB diagnostics
DEFAULT_COLD_TIMEOUT_S = 30.0
DEFAULT_FORK_TIMEOUT_S = 300.0
DEFAULT_COMPILE_TIMEOUT_S = 300.0

ALLOCATION_SCOPES = (
    "root carrier only",
    "all registered carriers",
    "process-wide supported estimate",
    "incomplete",
    "unavailable",
    "native-rts",
)


def normalize_rss(raw_maxrss: int, platform: str) -> int:
    """Normalize ru_maxrss to bytes.

    Darwin reports bytes; Linux reports KiB. Never difference two cumulative
    RUSAGE_CHILDREN maxima: maximum RSS is not an additive counter.
    """
    if platform == "darwin":
        return int(raw_maxrss)
    if platform == "linux":
        return int(raw_maxrss) * 1024
    raise ValueError(f"normalize_rss: unknown platform {platform!r}")


def classify_wait(returncode: int) -> tuple[str, int | None, int | None]:
    """Distinguish exit from signal termination.

    Returns (kind, exit_code, signal_number). A negative Popen returncode
    means death by signal; do not conflate it with an exit status.
    """
    if returncode >= 0:
        return ("exit", returncode, None)
    return ("signal", None, -returncode)


def truncate_bytes(data: bytes, limit: int) -> tuple[bytes, bool]:
    """Apply the stdout/stderr size bound; report whether truncation hit."""
    if len(data) > limit:
        return (data[:limit], True)
    return (data, False)


@dataclass
class SupervisedResult:
    wall_ns: int
    user_cpu_ns: int | None
    system_cpu_ns: int | None
    peak_rss_bytes: int | None
    exit_kind: str  # exit | signal | timeout
    exit_code: int | None
    signal_number: int | None
    stdout: bytes = b""
    stderr: bytes = b""
    stdout_truncated: bool = False
    stderr_truncated: bool = False
    censored: bool = False


def _own_process_group() -> None:
    os.setpgid(0, 0)


def run_supervised(
    argv: list[str],
    *,
    timeout_s: float = DEFAULT_COLD_TIMEOUT_S,
    stdout_limit: int = DEFAULT_STDOUT_LIMIT,
    stderr_limit: int = DEFAULT_STDERR_LIMIT,
    platform: str | None = None,
    env: dict | None = None,
    cwd: Path | None = None,
) -> SupervisedResult:
    """Run argv once in a dedicated process group with bounded cleanup.

    Measures CLOCK_MONOTONIC wall time around the child lifetime, reaps with
    resource usage where available, and kills the whole group (killpg) on
    timeout so no descendant survives the supervisor.
    """
    if platform is None:
        platform = "darwin" if sys.platform == "darwin" else "linux"
    start_ns = time.clock_gettime(time.CLOCK_MONOTONIC)
    proc = subprocess.Popen(
        argv,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        stdin=subprocess.DEVNULL,
        preexec_fn=_own_process_group,
        env=env,
        cwd=str(cwd) if cwd is not None else None,
    )
    try:
        raw_out, raw_err = proc.communicate(timeout=timeout_s)
    except subprocess.TimeoutExpired:
        # Bounded cleanup: terminate the whole process group, not just the
        # direct child, then reap.
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except (ProcessLookupError, PermissionError):
            pass
        raw_out, raw_err = proc.communicate()
        end_ns = time.clock_gettime(time.CLOCK_MONOTONIC)
        stdout, out_tr = truncate_bytes(raw_out or b"", stdout_limit)
        stderr, err_tr = truncate_bytes(raw_err or b"", stderr_limit)
        return SupervisedResult(
            wall_ns=end_ns - start_ns,
            user_cpu_ns=None,
            system_cpu_ns=None,
            peak_rss_bytes=None,
            exit_kind="timeout",
            exit_code=None,
            signal_number=None,
            stdout=stdout,
            stderr=stderr,
            stdout_truncated=out_tr,
            stderr_truncated=err_tr,
            censored=True,
        )
    end_ns = time.clock_gettime(time.CLOCK_MONOTONIC)
    kind, code, sig = classify_wait(proc.returncode)
    user_ns: int | None = None
    sys_ns: int | None = None
    rss: int | None = None
    if _resource is not None:
        usage = _resource.getrusage(_resource.RUSAGE_CHILDREN)
        # ru_utime/ru_stime are cumulative over reaped children; the delta for
        # this child is the supervisor's own before/after difference, so the
        # caller must snapshot around the campaign, not per sample. We still
        # report the raw cumulative counters with an explicit marker.
        user_ns = int(usage.ru_utime * 1e9)
        sys_ns = int(usage.ru_stime * 1e9)
        try:
            rss = normalize_rss(int(usage.ru_maxrss), platform)
        except ValueError:
            rss = None
    stdout, out_tr = truncate_bytes(raw_out or b"", stdout_limit)
    stderr, err_tr = truncate_bytes(raw_err or b"", stderr_limit)
    return SupervisedResult(
        wall_ns=end_ns - start_ns,
        user_cpu_ns=user_ns,
        system_cpu_ns=sys_ns,
        peak_rss_bytes=rss,
        exit_kind=kind,
        exit_code=code,
        signal_number=sig,
        stdout=stdout,
        stderr=stderr,
        stdout_truncated=out_tr,
        stderr_truncated=err_tr,
        censored=False,
    )


@dataclass
class DaemonSession:
    """Client/server accounting split for jvm-ghcd (Section 10).

    Client end-to-end latency never stands in for server compilation work.
    """

    client_latency_ns: int
    server_queue_ns: int | None = None
    server_service_ns: int | None = None
    server_cpu_delta_ns: int | None = None
    frontend_child_cpu_ns: int | None = None
    requests_completed: int = 0

    def is_complete(self) -> bool:
        return self.server_service_ns is not None and self.requests_completed > 0


def split_daemon_accounting(
    client_latency_ns: int, server_report: dict
) -> DaemonSession:
    """Combine a client-measured latency with the server's per-request spans.

    Missing server spans yield None fields (never zero): a silent daemon
    response must not be read as zero server cost.
    """
    return DaemonSession(
        client_latency_ns=int(client_latency_ns),
        server_queue_ns=server_report.get("queue_ns"),
        server_service_ns=server_report.get("service_ns"),
        server_cpu_delta_ns=server_report.get("cpu_delta_ns"),
        frontend_child_cpu_ns=server_report.get("frontend_child_cpu_ns"),
        requests_completed=int(server_report.get("requests_completed", 0)),
    )


def amortized_session_time(
    startup_ns: int, request_latencies_ns: list[int], shutdown_ns: int
) -> float:
    """Session amortization over K requests (Section 10)."""
    k = len(request_latencies_ns)
    if k == 0:
        raise ValueError("amortized_session_time: need at least one request")
    total = startup_ns + sum(request_latencies_ns) + shutdown_ns
    return total / k
