#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervise a child process tree with wall, silence, process, and log caps."""
from __future__ import annotations

import hashlib
import math
import os
import signal
import stat
import subprocess
import time
from contextlib import contextmanager
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Mapping, Sequence

ALLOWED_PROCESS_CAP_METRICS = frozenset({"client_pgid_only", "complete_tree"})

# Note [Single-pass census diagnostics]: error-name prefixes are bound once
# at import so the per-query failure classifier stays O(N) in the error
# text instead of rebuilding the candidate list on every callback.
_CENSUS_ERROR_NAMES = (
    "TimeoutExpired",
    "CalledProcessError",
    "FileNotFoundError",
    "PermissionError",
    "OSError",
    "KeyboardInterrupt",
    "SystemExit",
)
STABLE_OWNED_CLIENT_CLEANUP_POLICY = "stable_owned_client"
CLIENT_PGID_ONLY_CLEANUP_POLICY = "client_pgid_only"
ALLOWED_SUPERVISION_CLEANUP_POLICIES = frozenset(
    {
        STABLE_OWNED_CLIENT_CLEANUP_POLICY,
        CLIENT_PGID_ONLY_CLEANUP_POLICY,
    }
)


class SupervisorStop(RuntimeError):
    def __init__(self, code: str, message: str):
        super().__init__(message)
        self.code = code


@dataclass(frozen=True)
class ProcessCapSample:
    count: int
    stop_reason: str | None = None


ProcessCapObserver = Callable[[int], ProcessCapSample]


def fail_closed_complete_tree_process_cap_observer(_client_pid: int) -> ProcessCapSample:
    """Fail-closed complete-tree cap when no bounded observer can be constructed."""
    return ProcessCapSample(count=1, stop_reason="attribution-unavailable")


def _resolve_complete_tree_process_cap_observer(
    process_cap_observer: ProcessCapObserver | None,
) -> ProcessCapObserver:
    if process_cap_observer is not None:
        return process_cap_observer
    return fail_closed_complete_tree_process_cap_observer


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
    client_cleanup: bool | None = None
    owned_pgid: int | None = None
    group_probe_status: str | None = None
    launch_started_monotonic: float | None = None
    cleanup_telemetry: dict[str, object] | None = None
    # H1, Goal 0021 review. True when the child's process GROUP was observed
    # empty before this result was returned; False when members survived or
    # the census could not be taken. None only where no group was supervised.
    group_cleanup_proven: bool | None = None


PROCESS_CENSUS_ARGV = ("/bin/ps", "-axo", "pid=,ppid=,pgid=,rss=,lstart=")
FULL_PROCESS_CENSUS_ARGV = (
    "/bin/ps", "-ww", "-eo", "pid=,ppid=,pgid=,rss=,lstart=,command=",
)


@dataclass(frozen=True)
class CensusQueryDiagnostic:
    pid: int | None
    elapsed_seconds: float
    returncode: int | None
    stdout: bytes
    stderr: bytes
    # False after interruption, even when cleanup drains the remaining bytes:
    # the interrupted query cannot prove a complete process-table snapshot.
    output_complete: bool
    reaped: bool
    handles_closed: bool
    error: str | None
    cleanup_errors: tuple[str, ...]


@dataclass(frozen=True)
class CensusPhaseDiagnostic:
    """Opt-in durations and lifecycle facts; no arguments or output fragments.

    None means a phase was not attempted. Total ends after the existing
    diagnostic callback and before this observation's callback runs.
    """

    query: str
    pid: int | None
    returncode: int | None
    popen_seconds: float | None
    communicate_seconds: float | None
    kill_seconds: float | None
    drain_seconds: float | None
    reap_seconds: float | None
    close_seconds: float | None
    diagnostic_seconds: float | None
    total_seconds: float
    reaped: bool
    handles_closed: bool
    error_type: str | None
    cleanup_steps_failed: tuple[str, ...]


def _query_process_census(
    argv: tuple[str, ...],
    *, diagnostic_callback: Callable[[CensusQueryDiagnostic], None] | None = None,
    phase_callback: Callable[[CensusPhaseDiagnostic], None] | None = None,
    _full_deadline_monotonic: float | None = None,
    _timeout_selected: Callable[[float], None] | None = None,
) -> bytes:
    """Return one complete fixed query; default communicate cap is two seconds.

    Additive opt-in helper; existing supervision callers are unchanged. Never
    retry or return partial/cached rows. On any failure, kill only this owned
    child, allow at most one second total to drain/reap it, and close every
    parent pipe. Cleanup failures remain explicit diagnostics/exception notes;
    they never replace the original query failure. An unreapable child is
    reported as such, not asserted absent. No process group is signalled.
    Queries use the C locale and system timezone, without ambient TZ overrides.
    Callers recording lstart separately must use the same locale and timezone.
    """
    if argv not in (PROCESS_CENSUS_ARGV, FULL_PROCESS_CENSUS_ARGV):
        raise ValueError("only the two fixed census queries are permitted")
    if (_full_deadline_monotonic is None) != (_timeout_selected is None):
        raise ValueError("full-query deadline and selection telemetry must be paired")
    if _full_deadline_monotonic is not None and argv != FULL_PROCESS_CENSUS_ARGV:
        raise ValueError("only the full query may opt into a different deadline")
    started = time.monotonic()
    proc: subprocess.Popen[bytes] | None = None
    stdout, stderr = b"", b""
    complete = False
    failure: BaseException | None = None
    cleanup_errors: list[str] = []
    handles_closed = True
    durations = dict.fromkeys((
        "popen_seconds", "communicate_seconds", "kill_seconds", "drain_seconds",
        "reap_seconds", "close_seconds", "diagnostic_seconds",
    ))

    @contextmanager
    def phase(name):
        # Default-off adds no phase clock reads. Observers never run here:
        # even a failing observation sink is deferred until handles close.
        if phase_callback is None:
            yield
            return
        before = time.monotonic()
        try:
            yield
        finally:
            durations[name] = time.monotonic() - before

    def partial(error: BaseException) -> None:
        nonlocal stdout, stderr
        if isinstance(error, subprocess.TimeoutExpired):
            if error.output is not None:
                stdout = error.output
            if error.stderr is not None:
                stderr = error.stderr

    try:
        if _full_deadline_monotonic is not None and time.monotonic() >= _full_deadline_monotonic:
            raise subprocess.TimeoutExpired(list(argv), 0.0)
        with phase("popen_seconds"):
            proc = subprocess.Popen(
                list(argv), stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                # Both queries use absolute ps paths. Keep credentials and
                # ambient locale settings out of this observation-only child.
                env={"LC_ALL": "C"},
            )
        with phase("communicate_seconds"):
            if _full_deadline_monotonic is None:
                stdout, stderr = proc.communicate(timeout=2.0)
            else:
                # Charge spawn latency to the caller's absolute query/job cut.
                # The independent whole-job supervisor still owns that cutoff.
                remaining = max(0.0, min(5.0, _full_deadline_monotonic - time.monotonic()))
                _timeout_selected(remaining)
                if remaining == 0.0:
                    raise subprocess.TimeoutExpired(list(argv), 0.0)
                stdout, stderr = proc.communicate(timeout=remaining)
                if time.monotonic() > _full_deadline_monotonic:
                    # A delayed wakeup delivering exit 0 cannot extend the cut.
                    raise subprocess.TimeoutExpired(list(argv), remaining,
                                                    output=stdout, stderr=stderr)
        complete = True
        if proc.returncode != 0:
            raise subprocess.CalledProcessError(
                proc.returncode, list(argv), output=stdout, stderr=stderr,
            )
    except BaseException as error:
        failure = error
        partial(error)
    finally:
        if proc is not None:
            if proc.returncode is None:
                deadline = time.monotonic() + 1.0
                try:
                    with phase("kill_seconds"):
                        proc.kill()  # Popen owns this PID; never signal the caller's group.
                except BaseException as error:
                    cleanup_errors.append("kill: " + repr(error))
                try:
                    with phase("drain_seconds"):
                        stdout, stderr = proc.communicate(timeout=max(0.0, deadline - time.monotonic()))
                except BaseException as error:
                    partial(error)
                    cleanup_errors.append("drain/reap: " + repr(error))
                if proc.returncode is None:
                    try:
                        with phase("reap_seconds"):
                            proc.wait(timeout=max(0.0, deadline - time.monotonic()))
                    except BaseException as error:
                        cleanup_errors.append("reap: " + repr(error))
            with phase("close_seconds"):
                for name in ("stdin", "stdout", "stderr"):
                    stream = getattr(proc, name)
                    if stream is not None:
                        try:
                            stream.close()
                        except BaseException as error:
                            handles_closed = False
                            cleanup_errors.append(name + ".close: " + repr(error))
                            if failure is None:
                                failure = error
        if diagnostic_callback is not None:
            try:
                with phase("diagnostic_seconds"):
                    diagnostic_callback(CensusQueryDiagnostic(
                        pid=proc.pid if proc is not None else None,
                        elapsed_seconds=time.monotonic() - started,
                        returncode=proc.returncode if proc is not None else None,
                        stdout=stdout, stderr=stderr, output_complete=complete,
                        reaped=proc is not None and proc.returncode is not None,
                        handles_closed=handles_closed,
                        error=repr(failure) if failure is not None else None,
                        cleanup_errors=tuple(cleanup_errors),
                    ))
            except BaseException as error:
                if failure is None:
                    failure = error
                else:
                    if hasattr(failure, "add_note"):
                        failure.add_note("census diagnostic callback failed: " + repr(error))
        if phase_callback is not None:
            try:
                phase_callback(CensusPhaseDiagnostic(
                    query="numeric" if argv == PROCESS_CENSUS_ARGV else "full",
                    pid=proc.pid if proc is not None else None,
                    returncode=proc.returncode if proc is not None else None,
                    **durations, total_seconds=time.monotonic() - started,
                    reaped=proc is not None and proc.returncode is not None,
                    handles_closed=handles_closed,
                    error_type=type(failure).__name__ if failure is not None else None,
                    cleanup_steps_failed=tuple(detail.split(":", 1)[0] for detail in cleanup_errors),
                ))
            except BaseException as error:
                if failure is None:
                    failure = error
                else:
                    if hasattr(failure, "add_note"):
                        failure.add_note("census phase diagnostic callback failed: " + type(error).__name__)
        if failure is not None:
            for detail in cleanup_errors:
                if hasattr(failure, "add_note"):
                    failure.add_note("census cleanup failed: " + detail)
            raise failure
    return stdout


def query_process_census(
    *, diagnostic_callback: Callable[[CensusQueryDiagnostic], None] | None = None,
    phase_callback: Callable[[CensusPhaseDiagnostic], None] | None = None,
) -> bytes:
    """Return the fixed numeric query; optional phase metadata follows cleanup."""
    return _query_process_census(PROCESS_CENSUS_ARGV, diagnostic_callback=diagnostic_callback,
                                 phase_callback=phase_callback)


@dataclass(frozen=True)
class FullCensusQueryDiagnostic:
    """Metadata only: neither process arguments nor output fragments escape here."""

    pid: int | None
    elapsed_seconds: float
    returncode: int | None
    stdout_bytes: int
    stderr_bytes: int
    stdout_sha256: str
    stderr_sha256: str
    rows: int
    numeric_rows: int
    last_numeric_pid: int | None
    numeric_rows_complete: bool
    output_complete: bool
    reaped: bool
    handles_closed: bool
    error: str | None
    cleanup_errors: tuple[str, ...]


@dataclass(frozen=True)
class FullCensusDeadlineQueryDiagnostic(FullCensusQueryDiagnostic):
    """Opt-in-only fields; the legacy/default diagnostic shape stays unchanged."""

    requested_timeout_seconds: float
    effective_timeout_seconds: float | None  # None if spawn was never completed.
    query_deadline_monotonic: float
    job_deadline_monotonic: float


def query_full_process_census(
    *, diagnostic_callback: Callable[[FullCensusQueryDiagnostic], None] | None = None,
    phase_callback: Callable[[CensusPhaseDiagnostic], None] | None = None,
    timeout_seconds: float | None = None,
    deadline_monotonic: float | None = None,
) -> bytes:
    """Run the exact old full query for per-poll argument/path discovery.

    Uses the numeric query's owned Popen, two-second communicate and one-second
    cleanup deadline. No retry, cached/partial result, alternate query, or group
    signal. Returned bytes are transient input for the caller's ownership
    selection; do not persist unrelated arguments. Optional diagnostics contain
    only counts/hashes and lifecycle metadata, including on partial failure.
    Original exceptions are preserved; their output attributes must not be logged.
    This entry point does not adopt a different observer or change the numeric API.
    Optional phase metadata is default-off and emitted after cleanup and the
    existing diagnostic callback; its total excludes the phase callback itself.

    A caller may explicitly select timeout_seconds=5.0 with an absolute
    monotonic job cutoff and a diagnostic sink. Only that path emits the
    additive deadline diagnostic. Its query cut is min(now+5, job cutoff);
    spawn time consumes that budget. A timeout still stops, with the SAME
    separate one-second owned-child cleanup. The caller must keep its outer
    hard deadline/cleanup reserve effective; this helper does not supervise it.
    """
    query_deadline = None
    effective_timeout = None
    if timeout_seconds is None:
        if deadline_monotonic is not None:
            raise ValueError("a job cutoff requires an explicit full-query opt-in")
    else:
        if type(timeout_seconds) not in (int, float) or timeout_seconds != 5.0:
            raise ValueError("the only full-query opt-in budget is 5 seconds")
        if type(deadline_monotonic) not in (int, float) or not callable(diagnostic_callback):
            raise ValueError("full-query opt-in requires a finite job cutoff and diagnostic sink")
        try:
            deadline_monotonic = float(deadline_monotonic)
        except OverflowError as error:
            raise ValueError("job cutoff must be finite") from error
        if not math.isfinite(deadline_monotonic):
            raise ValueError("job cutoff must be finite")
        selected_at = time.monotonic()
        if deadline_monotonic <= selected_at:
            raise ValueError("job cutoff has already expired")
        query_deadline = min(selected_at + 5.0, deadline_monotonic)

    def selected(seconds: float) -> None:
        nonlocal effective_timeout
        effective_timeout = seconds

    def completed(record: CensusQueryDiagnostic) -> None:
        rows = record.stdout.splitlines()
        numeric_rows = 0
        last_pid = None
        for row in rows:
            fields = row.split(None, 9)
            if len(fields) != 10:
                continue
            try:
                pid, ppid, pgid, rss = map(int, fields[:4])
            except ValueError:
                continue
            if pid > 0 and min(ppid, pgid, rss) >= 0:
                numeric_rows += 1
                last_pid = pid
        valid_rows = bool(rows) and numeric_rows == len(rows)
        row_failure = (
            SupervisorStop("census-malformed-rows", "full census numeric row prefix incomplete")
            if record.error is None and record.returncode == 0 and not valid_rows
            else None
        )
        if diagnostic_callback is not None:
            # Error text can contain external bytes. Report its category only;
            # the private core still raises the original exception unchanged.
            error = None
            if record.error is not None:
                # See Note [Single-pass census diagnostics].
                error = next(
                    (name for name in _CENSUS_ERROR_NAMES
                     if record.error.startswith(name + "(")),
                    "query-failure",
                )
            elif row_failure is not None:
                error = row_failure.code
            diagnostic = FullCensusQueryDiagnostic(
                pid=record.pid, elapsed_seconds=record.elapsed_seconds,
                returncode=record.returncode,
                stdout_bytes=len(record.stdout), stderr_bytes=len(record.stderr),
                stdout_sha256=hashlib.sha256(record.stdout).hexdigest(),
                stderr_sha256=hashlib.sha256(record.stderr).hexdigest(),
                rows=len(rows), numeric_rows=numeric_rows, last_numeric_pid=last_pid,
                numeric_rows_complete=(valid_rows and record.output_complete and record.returncode == 0),
                output_complete=record.output_complete, reaped=record.reaped,
                handles_closed=record.handles_closed, error=error,
                cleanup_errors=tuple(detail.split(":", 1)[0] for detail in record.cleanup_errors),
            )
            if query_deadline is not None:
                diagnostic = FullCensusDeadlineQueryDiagnostic(
                    **vars(diagnostic), requested_timeout_seconds=5.0,
                    effective_timeout_seconds=effective_timeout,
                    query_deadline_monotonic=query_deadline,
                    job_deadline_monotonic=deadline_monotonic,
                )
            try:
                diagnostic_callback(diagnostic)
            except BaseException as failure:
                if row_failure is None:
                    raise
                row_failure.add_note("census diagnostic callback failed: " + type(failure).__name__)
        if row_failure is not None:
            raise row_failure

    if query_deadline is None:
        return _query_process_census(FULL_PROCESS_CENSUS_ARGV, diagnostic_callback=completed,
                                     phase_callback=phase_callback)
    return _query_process_census(
        FULL_PROCESS_CENSUS_ARGV, diagnostic_callback=completed, phase_callback=phase_callback,
        _full_deadline_monotonic=query_deadline, _timeout_selected=selected,
    )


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


def process_group_members(pgid: int) -> list[int]:
    """Every pid in `pgid`, or [] if none. Raises nothing; see the caller."""
    if pgid <= 0:
        return []
    try:
        out = subprocess.check_output(
            ["ps", "-eo", "pid=,pgid=,state="],
            stderr=subprocess.DEVNULL,
            text=True,
        )
    except (subprocess.CalledProcessError, FileNotFoundError):
        # R01: a census that cannot be taken is NOT an empty census. The caller
        # decides; this function does not answer "absent" for "unknown".
        raise


    members = []
    for row in out.splitlines():
        # `state` can come back EMPTY for a process mid-transition -- measured on
        # a reparented orphan, which printed "29707 29692      /nix/store/...".
        # Splitting into three fields then requiring three silently DROPPED that
        # member, so the census missed the exact runaway this function exists to
        # find. Parse the two fields that are always present, and treat a missing
        # state as live: unknown must fail toward alive, never toward gone.
        parts = row.split(maxsplit=2)
        if len(parts) < 2:
            continue
        try:
            member_pid, member_pgid = int(parts[0]), int(parts[1])
        except ValueError:
            continue
        state = parts[2].strip() if len(parts) > 2 else ""
        # A ZOMBIE is not a runaway. It holds no file handle, consumes no CPU and
        # cannot mutate a worktree; it is a status waiting to be collected, and it
        # vanishes the moment its parent reaps it. Counting one as a live member
        # made cleanup unprovable for every ordinary exit -- measured as two
        # consecutive five-second waits, which is a supervisor that hangs on
        # success.
        if state.upper().startswith("Z"):
            continue
        if member_pgid == pgid:
            members.append(member_pid)
    return members


def process_group_alive(pid: int) -> bool:
    """True while ANY process remains in the group `pid` leads.

    R01, Goal 0021. This was `ps -p <pid>`, which queries a single process id.
    The function's NAME states a property about a process group; `ps -p` is a
    proxy for that group's leader, and a leader can exit while its group keeps
    running. A child that forked a same-group sleeper and exited zero therefore
    produced exit_code=0, stop_reason=None and a report that the group was
    absent, while `ps` still listed the sleeper in it -- which is how a runaway
    survives a successful agent completion and consumes resources outside
    accounting.

    Callers create the child with `start_new_session=True`, so the leader's pid
    IS the pgid, and it stays the pgid after the leader is reaped -- which is
    exactly when this question matters and when `os.getpgid` can no longer
    answer it.

    A census that cannot be taken is reported as ALIVE, not absent: failing
    toward "still running" costs a wait, while failing toward "gone" is what
    this finding is about.
    """
    if pid <= 0:
        return False
    try:
        return bool(process_group_members(pid))
    except (subprocess.CalledProcessError, FileNotFoundError):
        return True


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


def _validate_supervision_cleanup_policy(
    cleanup_policy: str | None,
    *,
    process_cap_metric: str,
) -> str:
    if cleanup_policy is not None and cleanup_policy not in ALLOWED_SUPERVISION_CLEANUP_POLICIES:
        raise ValueError(
            f"unknown supervision cleanup policy {cleanup_policy!r}; "
            f"expected one of {sorted(ALLOWED_SUPERVISION_CLEANUP_POLICIES)}"
        )
    if cleanup_policy == STABLE_OWNED_CLIENT_CLEANUP_POLICY:
        if process_cap_metric != "complete_tree":
            raise ValueError(
                "stable_owned_client cleanup policy requires complete_tree process_cap_metric"
            )
        return cleanup_policy
    if cleanup_policy is None:
        return CLIENT_PGID_ONLY_CLEANUP_POLICY
    return cleanup_policy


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


def _progress_output_stat(path: Path) -> os.stat_result:
    try:
        info = path.lstat()
        if (not path.is_absolute() or path.resolve(strict=True) != path
                or not stat.S_ISREG(info.st_mode)):
            raise ValueError("expected a canonical regular output file")
        return info
    except (OSError, RuntimeError, ValueError) as error:
        raise SupervisorStop("output-path-error", str(error)) from error


class _ProgressOutputs:
    """Stat only explicitly bound, precreated tool sinks; never read their data."""

    def __init__(self, paths: Sequence[Path], outer_paths: Sequence[Path]):
        if not paths:
            raise SupervisorStop("output-path-error", "empty progress output paths")
        identities = set()
        for path in outer_paths:
            try:
                info = path.lstat()
            except FileNotFoundError:
                continue
            except OSError as error:
                raise SupervisorStop("output-path-error", str(error)) from error
            if not stat.S_ISREG(info.st_mode):
                raise SupervisorStop("output-path-error", "nonregular outer output")
            identities.add((info.st_dev, info.st_ino))
        self.files = []
        for path in paths:
            info = _progress_output_stat(path)
            identity = (info.st_dev, info.st_ino)
            if identity in identities:
                raise SupervisorStop("output-path-error", "aliased output files")
            identities.add(identity)
            self.files.append((path, identity, info.st_size))

    def sample(self) -> tuple[int, bool]:
        updated = []
        grew = False
        for path, identity, previous_size in self.files:
            info = _progress_output_stat(path)
            if (info.st_dev, info.st_ino) != identity or info.st_size < previous_size:
                raise SupervisorStop("output-path-error", "output replaced or shrank")
            grew = grew or info.st_size > previous_size
            updated.append((path, identity, info.st_size))
        self.files = updated
        return sum(size for _, _, size in updated), grew


def _run_supervised_client_pgid_only(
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
    progress_output_paths: Sequence[Path] | None = None,
) -> SupervisorResult:
    stdout_path.parent.mkdir(parents=True, exist_ok=True)
    # Bind before opening outer streams: an invalid alias must not truncate raw.
    progress = (_ProgressOutputs(progress_output_paths, (stdout_path, stderr_path))
                if progress_output_paths is not None else None)
    started = time.monotonic()
    last_output = started
    last_size = 0
    max_seen = 1
    with stdout_path.open("wb") as out_f, stderr_path.open("wb") as err_f:
        if progress is not None:
            last_size, _ = progress.sample()
            if last_size > max_log_bytes:
                raise SupervisorStop("log-cap", "preexisting output exceeds log cap")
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
                if progress is None:
                    if size > last_size:
                        last_output = now
                        last_size = size
                else:
                    try:
                        raw_size, grew = progress.sample()
                    except SupervisorStop as error:
                        stop_reason = error.code
                        terminate_process_group(proc.pid)
                        break
                    size += raw_size
                    last_size = size
                    if grew:
                        last_output = now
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
            # H1, Goal 0021 review. This read `if proc.poll() is None:` -- it
            # terminated only a still-running LEADER. A child that forked a
            # same-group sleeper and exited 0 made poll() return 0, so nothing
            # was signalled, and wait_process_group_gone's answer was DISCARDED.
            # run_supervised then returned exit_code=0, stop_reason=None, with
            # the orphan alive: the sentence R01 is named by. Repairing
            # process_group_alive alone only made the wait accurate, not the
            # cleanup -- it bought a silent five-second pause before returning
            # the same wrong answer.
            #
            # Terminate the group whenever any member remains, whether or not
            # the leader is one of them, then PROVE absence and record the
            # proof. Cleanup that cannot be proven is reported, not assumed.
            #
            # A census that cannot be taken does NOT authorise a signal. This
            # repository has already graded "a kill authorised by resemblance"
            # a HIGH; signalling a pgid whose membership is unverified is the
            # same mistake. Unknown is reported, never acted on.
            # M-A, review round 2. This reaped FIRST and signalled afterwards.
            # `_kill_one` falls back to `os.kill(pid, ...)` when `killpg` gets
            # ESRCH, so once the leader was reaped that fallback aimed a SIGKILL
            # at a pid the kernel had already freed for reuse. This repository
            # graded "a kill authorised by resemblance" a HIGH; signalling a
            # freed pid is the same mistake with a smaller window.
            #
            # Census and signal BEFORE the reap, so every signal is aimed at a
            # pid that is still allocated. The zombie filter already excludes an
            # exited-but-unreaped leader from the census, which is what made the
            # reap look necessary in the first place.
            try:
                members = process_group_members(proc.pid)
            except Exception:                     # noqa: BLE001 - see above
                members = None
            if members:
                terminate_process_group(proc.pid)
                group_cleanup_proven = wait_process_group_gone(proc.pid)
            elif members is None:
                group_cleanup_proven = False      # census failed: not proven
            else:
                group_cleanup_proven = True       # observed empty
            # Reap last. Dropping this entirely is what left the leader a zombie
            # and made cleanup look unprovable on every ordinary exit.
            proc.poll()
    wall = time.monotonic() - started
    log_bytes = stdout_path.stat().st_size + stderr_path.stat().st_size
    if progress is not None:
        try:
            raw_size, _ = progress.sample()
            log_bytes += raw_size
            if log_bytes > max_log_bytes and stop_reason is None:
                stop_reason = "log-cap"
        except SupervisorStop as error:
            # Keep the first stop and the last complete byte count; never accept
            # a terminal identity/stat failure as successful output capture.
            stop_reason = stop_reason or error.code
            log_bytes = last_size
    return SupervisorResult(
        group_cleanup_proven=group_cleanup_proven,
        exit_code=proc.returncode,
        wall_seconds=wall,
        log_bytes=log_bytes,
        max_processes=max_seen,
        stop_reason=stop_reason,
        stdout_path=stdout_path,
        stderr_path=stderr_path,
        child_pid=proc.pid,
    )


def _sample_complete_tree(
    process_cap_observer: ProcessCapObserver | None,
    client_pid: int,
    fallback_count: int,
    *,
    fail_closed_without_observer: bool = True,
) -> ProcessCapSample:
    if process_cap_observer is None:
        if fail_closed_without_observer:
            return ProcessCapSample(
                count=fallback_count,
                stop_reason="attribution-unavailable",
            )
        return ProcessCapSample(count=fallback_count)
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
    *,
    cleanup_policy: str | None = None,
    process_cap_metric: str = "client_pgid_only",
    process_cap_observer: ProcessCapObserver | None = None,
    launch_started_monotonic: float | None = None,
    supervision_timeline: object | None = None,
    monotonic_now: Callable[[], float] | None = None,
    session_identity_verifier: object | None = None,
    progress_output_paths: Sequence[Path] | None = None,
) -> SupervisorResult:
    """Bound a tool job, optionally watching exact precreated raw output sinks.

    None preserves the existing stdout/stderr inactivity clock. Explicit paths
    replace those streams as progress evidence, so controller status/heartbeats
    cannot keep a silent tool alive. The caller must own and precreate canonical
    regular sinks before launch, then append without replacing/truncating them.
    Initial bytes are budgeted but are not new progress. Every sample checks
    identity and nondecreasing size; missing, changed or unreadable paths refuse.
    No glob, dynamic path discovery, data reads or progress callbacks are used.

    The log cap includes outer streams plus each distinct raw sink once. If the
    controller copies tool bytes into its outer streams, both physical copies
    count conservatively. Separate controller diagnostic logs are not progress;
    callers that create them must include them in their existing overall cap.
    This option applies only to the client-pgid cleanup implementation.
    """
    _validate_process_cap_metric(process_cap_metric)
    resolved_policy = _validate_supervision_cleanup_policy(
        cleanup_policy,
        process_cap_metric=process_cap_metric,
    )
    if resolved_policy == STABLE_OWNED_CLIENT_CLEANUP_POLICY:
        if progress_output_paths is not None:
            raise SupervisorStop("output-path-error", "raw progress unsupported for stable policy")
        resolved_observer = _resolve_complete_tree_process_cap_observer(
            process_cap_observer
        )
        return run_supervised_d9c_stable(
            argv=argv,
            cwd=cwd,
            env=env,
            stdout_path=stdout_path,
            stderr_path=stderr_path,
            wall_seconds=wall_seconds,
            no_output_seconds=no_output_seconds,
            max_processes=max_processes,
            max_log_bytes=max_log_bytes,
            poll_seconds=poll_seconds,
            on_child_started=on_child_started,
            process_cap_observer=resolved_observer,
            launch_started_monotonic=launch_started_monotonic,
            supervision_timeline=supervision_timeline,
            monotonic_now=monotonic_now or time.monotonic,
            session_identity_verifier=session_identity_verifier,
        )
    return _run_supervised_client_pgid_only(
        argv,
        cwd,
        env,
        stdout_path,
        stderr_path,
        wall_seconds,
        no_output_seconds,
        max_processes,
        max_log_bytes,
        poll_seconds=poll_seconds,
        on_child_started=on_child_started,
        process_cap_metric=process_cap_metric,
        process_cap_observer=process_cap_observer,
        progress_output_paths=progress_output_paths,
    )


def _resolve_d9c_sleeper(
    monotonic_now: Callable[[], float],
    sleeper: Callable[[float], None] | None,
) -> Callable[[float], None]:
    from d9c_subprocess_budget import _resolve_sleeper

    return _resolve_sleeper(monotonic_now, sleeper)


def bind_external_builders_from_observer(
    lease: object,
    process_cap_observer: object,
) -> None:
    """Bind daemon-disappearance cancel plan onto lease before finalize (P0-03).

    Always attempts bind (including unbound None). Must run before lease.finalize.
    """
    binding = None
    getter = getattr(process_cap_observer, "daemon_disappearance_binding", None)
    if callable(getter):
        try:
            binding = getter()
        except BaseException:
            binding = None
    recorder = getattr(lease, "record_external_builders_from_cancel_plan", None)
    if callable(recorder):
        recorder(binding)


def bind_daemon_tree_from_observer(
    lease: object,
    process_cap_observer: object,
) -> None:
    """Bind full daemon-owned process-tree proof set onto lease before finalize.

    Distinct from builder-set binding. Always attempts bind (including unbound
    None). Must run before lease.finalize.
    """
    binding = None
    getter = getattr(process_cap_observer, "daemon_tree_disappearance_binding", None)
    if callable(getter):
        try:
            binding = getter()
        except BaseException:
            binding = None
    recorder = getattr(lease, "record_daemon_tree_from_binding", None)
    if callable(recorder):
        recorder(binding)


def run_supervised_d9c_stable(
    argv: Sequence[str],
    cwd: Path,
    env: Mapping[str, str],
    stdout_path: Path,
    stderr_path: Path,
    *,
    wall_seconds: int,
    no_output_seconds: int,
    max_processes: int,
    max_log_bytes: int,
    poll_seconds: float = 0.2,
    on_child_started: Callable[[int], None] | None = None,
    process_cap_observer: ProcessCapObserver | None = None,
    launch_started_monotonic: float | None = None,
    supervision_timeline: object | None = None,
    monotonic_now: Callable[[], float] = time.monotonic,
    sleeper: Callable[[float], None] | None = None,
    session_identity_verifier: object | None = None,
) -> SupervisorResult:
    """D9c stable owned-client supervision with group-wide completion proof."""
    from d9c_subprocess_budget import OwnedClientCleanupIncomplete, uses_real_monotonic
    from d9c_supervision_timeline import D9cSupervisionTimeline
    from owned_process_group_lease import OwnedProcessGroupLease

    _validate_process_cap_metric("complete_tree")
    if process_cap_observer is None:
        stdout_path.parent.mkdir(parents=True, exist_ok=True)
        stderr_path.parent.mkdir(parents=True, exist_ok=True)
        return SupervisorResult(
            exit_code=None,
            wall_seconds=0.0,
            log_bytes=0,
            max_processes=1,
            stop_reason="attribution-unavailable",
            stdout_path=stdout_path,
            stderr_path=stderr_path,
            child_pid=None,
            client_cleanup=None,
        )
    sleep_fn = _resolve_d9c_sleeper(monotonic_now, sleeper)
    t0 = launch_started_monotonic if launch_started_monotonic is not None else monotonic_now()
    if supervision_timeline is None:
        timeline = D9cSupervisionTimeline.from_t0(t0)
    else:
        timeline = supervision_timeline
    stdout_path.parent.mkdir(parents=True, exist_ok=True)
    started = monotonic_now()
    last_output = started
    last_size = 0
    max_seen = 1
    proc: subprocess.Popen[bytes] | None = None
    lease: OwnedProcessGroupLease | None = None
    stop_reason: str | None = None
    original_exception: BaseException | None = None
    cleanup_hold: OwnedClientCleanupIncomplete | None = None
    cleanup_entry = t0
    external_cancel_signum: int | None = None
    external_signal_log: list[int] = []
    previous_handlers: dict[int, object] = {}
    blocked_signals: tuple[int, ...] = (signal.SIGTERM, signal.SIGINT)
    handler_stage_errors: list[dict[str, str]] = []

    def _restore_production_cancellation_handlers(self_errors: list[dict[str, str]]) -> None:
        # Aggregate every restore attempt; never leave a later signum unrestored
        # because an earlier signal.signal raised.
        remaining = dict(previous_handlers)
        previous_handlers.clear()
        for signum, previous in remaining.items():
            try:
                signal.signal(signum, previous)
            except BaseException as restore_exc:
                self_errors.append(
                    {
                        "stage": "handler_restore",
                        "signum": str(signum),
                        "error": type(restore_exc).__name__,
                        "error_message": str(restore_exc),
                    }
                )

    def _install_production_cancellation_handlers() -> None:
        def _handler(signum: int, _frame: object) -> None:
            nonlocal external_cancel_signum
            external_cancel_signum = signum
            external_signal_log.append(signum)

        installed: list[int] = []
        try:
            for signum in blocked_signals:
                previous_handlers[signum] = signal.signal(signum, _handler)
                installed.append(signum)
        except BaseException:
            # Restore any handlers already replaced before re-raising.
            for signum in installed:
                previous = previous_handlers.pop(signum, None)
                if previous is not None:
                    try:
                        signal.signal(signum, previous)
                    except BaseException as restore_exc:
                        handler_stage_errors.append(
                            {
                                "stage": "handler_install_rollback",
                                "signum": str(signum),
                                "error": type(restore_exc).__name__,
                                "error_message": str(restore_exc),
                            }
                        )
            raise

    def _merge_escape_telemetry(exc: BaseException) -> None:
        """Attach/merge cleanup + handler-restore telemetry onto the escape exception."""
        existing = getattr(exc, "supervisor_cleanup_telemetry", None)
        if isinstance(existing, dict):
            telemetry = dict(existing)
        elif lease is not None:
            telemetry = dict(lease.telemetry())
        else:
            telemetry = {}
        if external_signal_log:
            telemetry["external_signal_safety_verified"] = True
            telemetry["external_signal_log"] = list(external_signal_log)
            telemetry["external_cancel_signum"] = external_signal_log[-1]
        if handler_stage_errors:
            telemetry["handler_stage_errors"] = list(handler_stage_errors)
        if telemetry:
            setattr(exc, "supervisor_cleanup_telemetry", telemetry)

    def _raise_after_handler_restore(exc: BaseException) -> None:
        _merge_escape_telemetry(exc)
        raise exc

    handlers_installed = False
    try:
        try:
            _install_production_cancellation_handlers()
            handlers_installed = True
        except BaseException as install_exc:
            handler_stage_errors.append(
                {"stage": "handler_install", "error": type(install_exc).__name__}
            )
            raise
        with stdout_path.open("wb") as out_f, stderr_path.open("wb") as err_f:
            lease = OwnedProcessGroupLease.launch(
                argv,
                cwd,
                env,
                out_f,
                err_f,
                timeline=timeline,
                monotonic_now=monotonic_now,
                sleeper=sleep_fn,
                admission_deadline_monotonic=timeline.hard_end,
                on_child_started=on_child_started,
                session_identity_verifier=session_identity_verifier,
            )
            proc = lease.proc
            abnormal = False
            leader_pid = proc.pid
            try:
                while True:
                    if external_cancel_signum is not None:
                        stop_reason = "external-signal"
                        abnormal = True
                        break
                    if lease.poll_leader_exit():
                        break
                    now = monotonic_now()
                    if now >= timeline.work_end:
                        stop_reason = "work-deadline"
                        abnormal = True
                        break
                    if now >= timeline.hard_end:
                        stop_reason = "timeout"
                        abnormal = True
                        break
                    size = stdout_path.stat().st_size + stderr_path.stat().st_size
                    if size > last_size:
                        last_output = now
                        last_size = size
                    sample = _sample_complete_tree(
                        process_cap_observer,
                        leader_pid,
                        max_seen,
                    )
                    if sample.stop_reason:
                        stop_reason = sample.stop_reason
                        abnormal = True
                        break
                    max_seen = max(max_seen, sample.count)
                    if size > max_log_bytes:
                        stop_reason = "log-cap"
                        abnormal = True
                        break
                    if max_seen > max_processes:
                        stop_reason = "process-cap"
                        abnormal = True
                        break
                    if wall_seconds > 0 and (now - t0) > wall_seconds:
                        stop_reason = "timeout"
                        abnormal = True
                        break
                    if (now - last_output) > no_output_seconds:
                        stop_reason = "no-output"
                        abnormal = True
                        break
                    if not uses_real_monotonic(monotonic_now):
                        before = monotonic_now()
                        sleep_fn(poll_seconds)
                        after = monotonic_now()
                        if after <= before:
                            stop_reason = "clock-not-progressing"
                            abnormal = True
                            break
                    else:
                        sleep_fn(poll_seconds)
                cleanup_entry = monotonic_now()
            except BaseException as exc:
                original_exception = exc
                cleanup_entry = monotonic_now()
                abnormal = True
            finally:
                assert lease is not None and proc is not None
                bind_external_builders_from_observer(lease, process_cap_observer)
                bind_daemon_tree_from_observer(lease, process_cap_observer)
                if not lease.cleanup_invoked:
                    try:
                        lease.finalize(
                            abnormal=abnormal,
                            entry_monotonic=cleanup_entry,
                            max_processes_seen=max_seen,
                        )
                    except OwnedClientCleanupIncomplete as hold:
                        cleanup_hold = hold
                        if original_exception is None:
                            original_exception = hold
    except BaseException as exc:
        # Stash only. Every escape must wait until after handler restore.
        if original_exception is None:
            original_exception = exc
    finally:
        if handlers_installed:
            _restore_production_cancellation_handlers(handler_stage_errors)

    # Single aggregate escape path after every signal-handler restore attempt.
    if (
        external_cancel_signum is not None
        and lease is not None
        and lease.client_cleanup is True
    ):
        _raise_after_handler_restore(SystemExit(128 + external_cancel_signum))

    if cleanup_hold is not None and lease is not None and lease.client_cleanup is not True:
        if external_signal_log:
            cleanup_hold.telemetry = dict(cleanup_hold.telemetry)
            cleanup_hold.telemetry["external_signal_safety_verified"] = True
            cleanup_hold.telemetry["external_signal_log"] = list(external_signal_log)
            cleanup_hold.telemetry["external_cancel_signum"] = external_signal_log[-1]
        if handler_stage_errors:
            cleanup_hold.telemetry = dict(cleanup_hold.telemetry)
            cleanup_hold.telemetry["handler_stage_errors"] = list(handler_stage_errors)
        if original_exception is cleanup_hold or original_exception is None:
            _raise_after_handler_restore(cleanup_hold)
        _raise_after_handler_restore(original_exception)

    if original_exception is not None:
        _raise_after_handler_restore(original_exception)

    restore_failures = [
        err for err in handler_stage_errors if err.get("stage") == "handler_restore"
    ]
    if restore_failures:
        _raise_after_handler_restore(
            RuntimeError(
                "signal handler restore failed: "
                + ",".join(err.get("error", "?") for err in restore_failures)
            )
        )

    assert proc is not None and lease is not None
    wall = monotonic_now() - t0
    log_bytes = stdout_path.stat().st_size + stderr_path.stat().st_size
    cleanup_telemetry = lease.telemetry()
    if external_signal_log:
        cleanup_telemetry = dict(cleanup_telemetry)
        cleanup_telemetry["external_signal_safety_verified"] = True
        cleanup_telemetry["external_signal_log"] = list(external_signal_log)
        cleanup_telemetry["external_cancel_signum"] = external_signal_log[-1]
    if handler_stage_errors:
        cleanup_telemetry = dict(cleanup_telemetry)
        cleanup_telemetry["handler_stage_errors"] = list(handler_stage_errors)
    return SupervisorResult(
        exit_code=lease.returncode,
        wall_seconds=wall,
        log_bytes=log_bytes,
        max_processes=max_seen,
        stop_reason=stop_reason,
        stdout_path=stdout_path,
        stderr_path=stderr_path,
        child_pid=proc.pid,
        client_cleanup=lease.client_cleanup,
        owned_pgid=lease.owned_pgid,
        group_probe_status=lease.group_probe_status,
        launch_started_monotonic=t0,
        cleanup_telemetry=cleanup_telemetry,
    )
