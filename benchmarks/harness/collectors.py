# SPDX-License-Identifier: Apache-2.0
"""Supervised execution and resource accounting (Sections 3, 5, 16).

Wraps process creation/reaping with monotonic wall time, wait4-style CPU
accounting, platform-normalized RSS, bounded output capture, and dedicated
process-group cleanup. Prefers the compiled bench_supervisor binary when
present; otherwise uses a POSIX process-group collector in this module.
"""
from __future__ import annotations

import contextlib
import json
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import threading
import time
from dataclasses import dataclass, field
from pathlib import Path

SUPERVISOR_SRC = Path(__file__).with_name("bench_supervisor.c")
SUPERVISOR_CACHE = Path("/private/tmp/ghc-jvm-bench-supervisor")


def _validated_supervisor(candidate: Path | None) -> Path | None:
    if candidate is None:
        return None
    try:
        if (
            candidate.is_file()
            and candidate.stat().st_mtime >= SUPERVISOR_SRC.stat().st_mtime
            and os.access(candidate, os.X_OK)
        ):
            return Path(candidate)
    except OSError:
        pass
    return None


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


_ACTIVE_PGIDS: dict[int, bool] = {}
_PREV_SIGNAL_HANDLERS: dict[int, object] = {}


def _terminate_pgid(pgid: int, *, graceful_sigterm: bool) -> None:
    if graceful_sigterm:
        try:
            os.kill(pgid, 0)
        except ProcessLookupError:
            return
        except PermissionError:
            pass
        try:
            os.killpg(pgid, signal.SIGTERM)
        except (ProcessLookupError, PermissionError, ChildProcessError):
            return
        deadline = time.monotonic() + 0.5
        while time.monotonic() < deadline:
            try:
                wpid, _ = os.waitpid(pgid, os.WNOHANG)
                if wpid == pgid:
                    return
            except ChildProcessError:
                return
            except OSError:
                pass
            try:
                os.kill(pgid, 0)
            except ProcessLookupError:
                return
            time.sleep(0.01)
    try:
        os.killpg(pgid, signal.SIGKILL)
    except (ProcessLookupError, PermissionError, ChildProcessError):
        pass


def _kill_active_pgids() -> None:
    for pgid, graceful in list(_ACTIVE_PGIDS.items()):
        _terminate_pgid(pgid, graceful_sigterm=graceful)


def _fatal_signal_handler(signum: int, frame: object) -> None:
    _kill_active_pgids()
    prev = _PREV_SIGNAL_HANDLERS.get(signum, signal.SIG_DFL)
    signal.signal(
        signum,
        prev if callable(prev) or prev in (signal.SIG_DFL, signal.SIG_IGN) else signal.SIG_DFL,
    )
    if callable(prev):
        prev(signum, frame)
        return
    raise SystemExit(128 + signum)


@contextlib.contextmanager
def track_child_pgid(pgid: int, *, graceful_sigterm: bool = False):
    """Register a child process group so outer SIGTERM/SIGHUP/exit kills it."""
    if threading.current_thread() is threading.main_thread():
        for sig in (signal.SIGTERM, signal.SIGHUP):
            if sig not in _PREV_SIGNAL_HANDLERS:
                prev = signal.getsignal(sig)
                _PREV_SIGNAL_HANDLERS[sig] = prev
                if prev != signal.SIG_IGN:
                    signal.signal(sig, _fatal_signal_handler)
    _ACTIVE_PGIDS[pgid] = graceful_sigterm
    try:
        yield
    finally:
        _ACTIVE_PGIDS.pop(pgid, None)
        _terminate_pgid(pgid, graceful_sigterm=graceful_sigterm)


def ensure_supervisor_binary(cache_dir: Path | None = None) -> Path | None:
    """Compile bench_supervisor.c once and cache the binary.

    Prefers the shared ``/private/tmp/ghc-jvm-bench-supervisor`` cache and
    falls back to ``cache_dir`` (typically the campaign output directory)
    when the shared location is not writable. Returns the binary path, or
    None when no C toolchain is available (the Python wait4 fallback is
    used instead). Selection is per call: callers that need a campaign
    private binary must pass ``cache_dir``/``supervisor_dir`` each time.
    """
    candidates = [SUPERVISOR_CACHE]
    if cache_dir is not None:
        candidates.append(Path(cache_dir) / "bench_supervisor")
    for candidate in candidates:
        validated = _validated_supervisor(candidate)
        if validated is not None:
            return validated
    cc = shutil.which("cc") or shutil.which("gcc") or shutil.which("clang")
    if cc is None or not SUPERVISOR_SRC.is_file():
        return None
    defines = (
        ["-DPLATFORM_RSS_KB=1"]
        if sys.platform != "darwin"
        else []
    )
    for candidate in candidates:
        try:
            candidate.parent.mkdir(parents=True, exist_ok=True)
            proc = subprocess.run(
                [cc, "-O2", "-std=c11", *defines,
                 str(SUPERVISOR_SRC), "-o", str(candidate)],
                capture_output=True,
                timeout=120.0,
            )
            if proc.returncode == 0 and candidate.is_file():
                candidate.chmod(0o755)
                return candidate
        except (OSError, subprocess.TimeoutExpired):
            continue
    return None


def _run_via_supervisor(
    supervisor: Path,
    argv: list[str],
    *,
    timeout_s: float,
    stdout_limit: int,
    stderr_limit: int,
    platform: str,
    env: dict | None,
    cwd: Path | None,
) -> SupervisedResult | None:
    """Invoke the compiled supervisor; None when it cannot run."""
    tmp: Path | None = None
    try:
        tmp = Path(tempfile.mkdtemp(prefix="ghc-jvm-supervisor-"))
        cmd = [
            str(supervisor),
            "--out", str(tmp),
            "--stdout-limit", str(stdout_limit),
            "--stderr-limit", str(stderr_limit),
            "--timeout-ms", str(int(timeout_s * 1000)),
            "--",
            *argv,
        ]
        start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
        # A supervisor that cannot launch fails loudly (OSError propagates)
        # instead of silently degrading to the Python fallback.
        proc = subprocess.Popen(
            cmd,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            stdin=subprocess.DEVNULL,
            start_new_session=True,
            env=env,
            cwd=str(cwd) if cwd is not None else None,
        )
        with track_child_pgid(proc.pid, graceful_sigterm=True):
            try:
                stdout_b, _ = proc.communicate(timeout=timeout_s + 30.0)
            except (OSError, subprocess.TimeoutExpired):
                _terminate_pgid(proc.pid, graceful_sigterm=True)
                try:
                    proc.wait(timeout=5.0)
                except (OSError, subprocess.TimeoutExpired):
                    pass
                return None
        wall_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC) - start_ns
        try:
            report = json.loads(stdout_b.decode("utf-8").splitlines()[-1])
        except (IndexError, ValueError, UnicodeDecodeError):
            return None
        kind = str(report.get("exit_kind", "exit"))
        if kind not in ("exit", "signal", "timeout"):
            return None
        stdout = _read_bounded(tmp / "stdout.bin", stdout_limit)
        stderr = _read_bounded(tmp / "stderr.bin", stderr_limit)
        return SupervisedResult(
            wall_ns=int(report.get("wall_ns", wall_ns)),
            user_cpu_ns=_as_ns(report.get("user_cpu_ns")),
            system_cpu_ns=_as_ns(report.get("system_cpu_ns")),
            peak_rss_bytes=_as_int(report.get("peak_rss_bytes")),
            exit_kind=kind,
            exit_code=_as_int(report.get("exit_code"))
            if kind == "exit" else None,
            signal_number=_as_int(report.get("signal"))
            if kind == "signal" else None,
            stdout=stdout[0],
            stderr=stderr[0],
            stdout_truncated=bool(report.get("stdout_truncated", stdout[1])),
            stderr_truncated=bool(report.get("stderr_truncated", stderr[1])),
            censored=kind == "timeout",
        )
    finally:
        if tmp is not None:
            shutil.rmtree(tmp, ignore_errors=True)


def _read_bounded(path: Path, limit: int) -> tuple[bytes, bool]:
    try:
        data = path.read_bytes()
    except OSError:
        return (b"", False)
    return truncate_bytes(data, limit)


def _as_int(value: object) -> int | None:
    try:
        return int(value)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return None


def _as_ns(value: object) -> int | None:
    ivalue = _as_int(value)
    if ivalue is None or ivalue < 0:
        return None
    return ivalue


def _wait4_reap(
    pid: int,
    *,
    timeout_s: float,
) -> tuple[str, int, object | None]:
    """Reap one child PID with wait4 and a monotonic deadline.

    Returns (kind, status, rusage-or-None). On expiry the whole process
    group is killed and the reap is retried synchronously; the caller
    classifies the outcome as a timeout.
    """
    deadline = time.clock_gettime(time.CLOCK_MONOTONIC) + timeout_s
    while True:
        try:
            wpid, status, ru = os.wait4(pid, os.WNOHANG)
        except InterruptedError:
            continue
        except ChildProcessError:
            return ("gone", 0, None)
        if wpid == pid:
            return ("reaped", status, ru)
        if time.clock_gettime(time.CLOCK_MONOTONIC) >= deadline:
            try:
                os.killpg(pid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError):
                pass
            try:
                _, status, ru = os.wait4(pid, 0)
            except (InterruptedError, ChildProcessError):
                return ("timeout", 0, None)
            return ("timeout", status, ru)
        time.sleep(0.005)


def run_supervised(
    argv: list[str],
    *,
    timeout_s: float = DEFAULT_COLD_TIMEOUT_S,
    stdout_limit: int = DEFAULT_STDOUT_LIMIT,
    stderr_limit: int = DEFAULT_STDERR_LIMIT,
    platform: str | None = None,
    env: dict | None = None,
    cwd: Path | None = None,
    supervisor: Path | str | None = None,
    supervisor_dir: Path | str | None = None,
) -> SupervisedResult:
    """Run argv once in a dedicated process group with bounded cleanup.

    Measures CLOCK_MONOTONIC wall time around the child lifetime, reaps the
    child PID directly with wait4-style per-child ru_utime/ru_stime/ru_maxrss
    (never cumulative RUSAGE_CHILDREN counters), and kills the whole group
    (killpg) on timeout and after a clean reap so no descendant survives.
    Prefers the compiled bench_supervisor binary; the Python path below is
    an equivalent fallback using os.wait4 on the child PID.
    """
    if platform is None:
        platform = "darwin" if sys.platform == "darwin" else "linux"
    if supervisor is None:
        supervisor = ensure_supervisor_binary(
            Path(supervisor_dir) if supervisor_dir is not None else None
        )
    if supervisor is not None:
        via = _run_via_supervisor(
            Path(supervisor),
            list(argv),
            timeout_s=timeout_s,
            stdout_limit=stdout_limit,
            stderr_limit=stderr_limit,
            platform=platform,
            env=env,
            cwd=cwd,
        )
        if via is not None:
            return via
    # Python fallback: file-backed child output plus os.wait4 on the child
    # PID for genuine per-child CPU/RSS accounting. Elapsed wall time is
    # clock_gettime_ns so wall_ns is nanoseconds, never seconds.
    start_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
    out_tmp = tempfile.TemporaryFile(prefix="ghc-jvm-bench-out-")
    err_tmp = tempfile.TemporaryFile(prefix="ghc-jvm-bench-err-")
    try:
        try:
            proc = subprocess.Popen(
                argv,
                stdout=out_tmp,
                stderr=err_tmp,
                stdin=subprocess.DEVNULL,
                preexec_fn=_own_process_group,
                env=env,
                cwd=str(cwd) if cwd is not None else None,
            )
        except FileNotFoundError:
            raise
        except OSError as exc:
            end_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
            return SupervisedResult(
                wall_ns=end_ns - start_ns,
                user_cpu_ns=None,
                system_cpu_ns=None,
                peak_rss_bytes=None,
                exit_kind="error",
                exit_code=None,
                signal_number=None,
                stdout=b"",
                stderr=str(exc).encode("utf-8", "replace"),
                stdout_truncated=False,
                stderr_truncated=False,
                censored=True,
            )
        with track_child_pgid(proc.pid):
            outcome, status, ru = _wait4_reap(proc.pid, timeout_s=timeout_s)
        end_ns = time.clock_gettime_ns(time.CLOCK_MONOTONIC)
        raw_out = _read_temp(out_tmp, stdout_limit)
        raw_err = _read_temp(err_tmp, stderr_limit)
        if outcome == "timeout":
            return SupervisedResult(
                wall_ns=end_ns - start_ns,
                user_cpu_ns=None,
                system_cpu_ns=None,
                peak_rss_bytes=None,
                exit_kind="timeout",
                exit_code=None,
                signal_number=None,
                stdout=raw_out[0],
                stderr=raw_err[0],
                stdout_truncated=raw_out[1],
                stderr_truncated=raw_err[1],
                censored=True,
            )
        user_ns: int | None = None
        sys_ns: int | None = None
        rss: int | None = None
        if ru is not None:
            try:
                user_ns = int(ru.ru_utime * 1e9)
                sys_ns = int(ru.ru_stime * 1e9)
                rss = normalize_rss(int(ru.ru_maxrss), platform)
            except (AttributeError, ValueError):
                user_ns, sys_ns, rss = None, None, None
        if os.WIFEXITED(status):
            kind, code, sig = "exit", os.WEXITSTATUS(status), None
        elif os.WIFSIGNALED(status):
            kind, code, sig = "signal", None, os.WTERMSIG(status)
        else:
            kind, code, sig = classify_wait(-1)
        return SupervisedResult(
            wall_ns=end_ns - start_ns,
            user_cpu_ns=user_ns,
            system_cpu_ns=sys_ns,
            peak_rss_bytes=rss,
            exit_kind=kind,
            exit_code=code,
            signal_number=sig,
            stdout=raw_out[0],
            stderr=raw_err[0],
            stdout_truncated=raw_out[1],
            stderr_truncated=raw_err[1],
            censored=False,
        )
    finally:
        out_tmp.close()
        err_tmp.close()


def _read_temp(tmp: object, limit: int) -> tuple[bytes, bool]:
    try:
        tmp.seek(0)  # type: ignore[union-attr]
        data = tmp.read()  # type: ignore[union-attr]
    except OSError:
        return (b"", False)
    if not isinstance(data, bytes):
        data = bytes(data)
    return truncate_bytes(data, limit)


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
