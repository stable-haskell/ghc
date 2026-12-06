#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Shared monotonic subprocess budgets for D9c observer and preflight paths."""
from __future__ import annotations

import errno
import fcntl
import os
import select
import selectors
import signal
import subprocess
import sys
import threading
import time
from contextlib import suppress
from dataclasses import dataclass, field
from enum import Enum
from pathlib import Path
from typing import Callable, Mapping, Optional, Sequence

MAX_PS_OUTPUT_BYTES = 256 * 1024
MAX_PS_OUTPUT_ROWS = 4096
DEFAULT_SUBPROCESS_CAPTURE_BYTES = 64 * 1024 * 1024
READ_CHUNK_BYTES = 65536
DEFAULT_SUBPROCESS_CLEANUP_RESERVE_SECONDS = 0.05
_MAX_REAPER_SLOTS = 8
_PENDING_KQUEUE_MAX_CLOSE_ATTEMPTS = 128
_REAL_SUBPROCESS_POPEN = subprocess.Popen

# Darwin kqueue process-exit filter (EVFILT_PROC / NOTE_EXIT).
_EVFILT_PROC = -5
_NOTE_EXIT = 0x80000000
_ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR = "_d9c_anchor_registration_stage_errors"


class ObserverBudgetExceeded(Exception):
    """Observer poll budget exhausted during parsing or subprocess."""


class BoundedSubprocessOverflow(Exception):
    """Subprocess stream capture exceeded byte limit."""

    def __init__(self, cmd: Sequence[str], max_bytes: int) -> None:
        self.cmd = list(cmd)
        self.max_bytes = max_bytes
        super().__init__(f"subprocess capture overflow after {max_bytes} bytes: {list(cmd)!r}")


class ExecutorAdmissionRejected(subprocess.SubprocessError):
    """Bounded executor rejected launch before Popen because reaper slots are full."""


class OwnedClientCleanupIncomplete(subprocess.SubprocessError):
    """Structured HOLD when owned-client cleanup cannot complete safely."""

    stage_errors: list[dict[str, str]]
    telemetry: dict[str, object]

    def __init__(self, message: str) -> None:
        super().__init__(message)
        self.stage_errors = []
        self.telemetry = {}


class StreamReadStatus(Enum):
    DATA = "data"
    EOF = "eof"
    EAGAIN = "eagain"
    ERROR = "error"


@dataclass
class BoundedSubprocessResult:
    """CompletedProcess-compatible result with bounded executor telemetry."""

    args: list[str]
    returncode: int | None
    stdout: str | bytes | None
    stderr: str | bytes | None
    timeout: bool = False
    overflow: bool = False
    stop_reason: str | None = None
    child_pid: int | None = None
    owned_pgid: int | None = None
    signal_action: str | None = None
    owned_process_group_gone: bool | None = None
    group_probe_status: str | None = None
    stdout_pipe_closed: bool = False
    stderr_pipe_closed: bool = False
    reaped: bool = False
    retained_in_reaper: bool = False
    deadline_monotonic: float | None = None
    work_deadline_monotonic: float | None = None
    hard_deadline_monotonic: float | None = None
    original_exception_type: str | None = None
    original_exception_message: str | None = None
    cleanup_exception_type: str | None = None
    cleanup_exception_message: str | None = None
    cleanup_stage_errors: list[dict[str, str]] = field(default_factory=list)

    def executor_telemetry(self) -> dict[str, object]:
        return {
            "argv": list(self.args),
            "deadline_monotonic": self.deadline_monotonic,
            "work_deadline_monotonic": self.work_deadline_monotonic,
            "hard_deadline_monotonic": self.hard_deadline_monotonic,
            "child_pid": self.child_pid,
            "owned_pgid": self.owned_pgid,
            "stop_reason": self.stop_reason,
            "signal_action": self.signal_action,
            "owned_process_group_gone": self.owned_process_group_gone,
            "group_probe_status": self.group_probe_status,
            "stdout_pipe_closed": self.stdout_pipe_closed,
            "stderr_pipe_closed": self.stderr_pipe_closed,
            "direct_child_reaped": self.reaped,
            "retained_in_reaper": self.retained_in_reaper,
            "returncode": self.returncode,
            "timeout": self.timeout,
            "overflow": self.overflow,
            "original_exception_type": self.original_exception_type,
            "original_exception_message": self.original_exception_message,
            "cleanup_exception_type": self.cleanup_exception_type,
            "cleanup_exception_message": self.cleanup_exception_message,
            "cleanup_stage_errors": list(self.cleanup_stage_errors),
        }


class PreflightDeadlineExceeded(Exception):
    """Preflight subprocess budget exhausted before launch."""

    executor_result: BoundedSubprocessResult | None = None


@dataclass(frozen=True)
class ObserverSession:
    """Shared launch anchor for cross-poll observer deadline clamping."""

    launch_started_monotonic: float

    @classmethod
    def start(
        cls,
        *,
        started_monotonic: float | None = None,
        monotonic_now: Callable[[], float] = time.monotonic,
    ) -> ObserverSession:
        return cls(
            launch_started_monotonic=(
                started_monotonic if started_monotonic is not None else monotonic_now()
            )
        )


@dataclass
class ObserverCommandBudget:
    """Per-poll observer subprocess budget with absolute monotonic deadline."""

    started_monotonic: float
    launch_started_monotonic: float
    call_budget_seconds: float
    deadline_monotonic: float
    normal_work_deadline_monotonic: float
    per_command_budget_seconds: float
    max_ps_commands: int
    max_nix_candidates: int
    ps_commands_used: int = 0
    stopped_early: bool = False
    stop_reason: str | None = None
    telemetry: dict[str, object] = field(default_factory=dict)

    @classmethod
    def from_deadlines(
        cls,
        deadlines: object,
        *,
        session: ObserverSession | None = None,
        started_monotonic: float | None = None,
        monotonic_now: Callable[[], float] = time.monotonic,
    ) -> ObserverCommandBudget:
        now = monotonic_now()
        poll_start = started_monotonic if started_monotonic is not None else now
        launch_started = (
            session.launch_started_monotonic if session is not None else poll_start
        )
        call_budget = float(deadlines.observer_call_budget_seconds)
        normal_work_deadline = launch_started + float(
            deadlines.normal_work_deadline_seconds
        )
        poll_deadline = poll_start + call_budget
        return cls(
            started_monotonic=poll_start,
            launch_started_monotonic=launch_started,
            call_budget_seconds=call_budget,
            deadline_monotonic=min(poll_deadline, normal_work_deadline),
            normal_work_deadline_monotonic=normal_work_deadline,
            per_command_budget_seconds=float(deadlines.individual_ps_budget_seconds),
            max_ps_commands=int(deadlines.max_ps_commands_per_poll),
            max_nix_candidates=int(deadlines.max_nix_candidates),
        )

    def remaining_call_seconds(self, now: float | None = None) -> float:
        current = time.monotonic() if now is None else now
        return max(0.0, self.deadline_monotonic - current)

    def command_timeout(self, now: float | None = None) -> float:
        return min(self.per_command_budget_seconds, self.remaining_call_seconds(now))

    def command_deadline(self, now: float | None = None) -> float:
        current = time.monotonic() if now is None else now
        return min(
            self.deadline_monotonic,
            current + self.per_command_budget_seconds,
        )

    def can_run_ps(self, now: float | None = None) -> bool:
        if self.stopped_early:
            return False
        if self.ps_commands_used >= self.max_ps_commands:
            return False
        return self.remaining_call_seconds(now) > 0.0

    def check_parse_budget(self, now: float | None = None) -> None:
        if self.remaining_call_seconds(now) <= 0.0:
            self.stop("observer_call_deadline_exceeded")
            raise ObserverBudgetExceeded(self.stop_reason or "observer_call_deadline_exceeded")

    def record_ps(self, *, argv: Sequence[str] | None = None) -> None:
        self.ps_commands_used += 1
        self.telemetry["ps_commands_used"] = self.ps_commands_used
        if argv is not None:
            commands = self.telemetry.setdefault("ps_commands", [])
            if isinstance(commands, list):
                commands.append(list(argv))

    def record_ps_command_result(self, result: Mapping[str, object]) -> None:
        entries = self.telemetry.setdefault("ps_command_results", [])
        if isinstance(entries, list):
            entries.append(dict(result))

    def stop(self, reason: str) -> None:
        self.stopped_early = True
        self.stop_reason = reason
        self.telemetry["budget_stop"] = reason

    def as_telemetry(
        self,
        *,
        monotonic_now: Callable[[], float] = time.monotonic,
    ) -> dict[str, object]:
        payload = dict(self.telemetry)
        payload.update(
            {
                "ps_commands_used": self.ps_commands_used,
                "max_ps_commands": self.max_ps_commands,
                "remaining_call_seconds": self.remaining_call_seconds(monotonic_now()),
                "deadline_monotonic": self.deadline_monotonic,
                "normal_work_deadline_monotonic": self.normal_work_deadline_monotonic,
                "stopped_early": self.stopped_early,
                "stop_reason": self.stop_reason,
            }
        )
        return payload


def bounded_ps_output(
    output: str,
    budget: ObserverCommandBudget | None,
    *,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> str:
    if len(output.encode("utf-8", errors="replace")) > MAX_PS_OUTPUT_BYTES:
        if budget is not None:
            budget.stop("ps_output_bytes_exceeded")
        raise ObserverBudgetExceeded("ps output bytes exceeded")
    rows = 0
    for line in output.splitlines():
        if line.strip():
            rows += 1
        if rows > MAX_PS_OUTPUT_ROWS:
            if budget is not None:
                budget.stop("ps_output_rows_exceeded")
            raise ObserverBudgetExceeded("ps output rows exceeded")
        if budget is not None:
            budget.check_parse_budget(monotonic_now())
    return output


@dataclass(frozen=True)
class PreflightDeadline:
    """Shared absolute monotonic deadline for all D9c preflight subprocesses."""

    deadline_monotonic: float

    @classmethod
    def from_deadlines(
        cls,
        deadlines: object,
        *,
        started_monotonic: float | None = None,
        monotonic_now: Callable[[], float] = time.monotonic,
    ) -> PreflightDeadline:
        start = started_monotonic if started_monotonic is not None else monotonic_now()
        return cls(
            deadline_monotonic=start + float(deadlines.preflight_total_deadline_seconds)
        )

    def remaining(self, now: float | None = None) -> float:
        current = time.monotonic() if now is None else now
        return max(0.0, self.deadline_monotonic - current)

    def expired(self, now: float | None = None) -> bool:
        return self.remaining(now) <= 0.0


_DRAIN_ONCE_WORK_BUDGET_SECONDS = 0.25


@dataclass
class _ReaperSlot:
    """Persistent admission reservation; enriched with proc/pgid/anchor after Popen."""

    proc: subprocess.Popen[bytes] | None = None
    owned_pgid: int | None = None
    anchor: _DarwinProcessExitAnchor | None = None
    sole_wait_claimed: bool = False
    wait_invoked: bool = False
    anchor_closed: bool = False
    anchor_close_claimed: bool = False
    lease_cleanup_active: bool = False
    signal_claim_owner: str | None = None
    signal_claim_token: int | None = None
    identity_proven: bool = False
    incomplete: bool = False
    generation: int = 0
    pending_kqueue_close: _PendingKqueueClose | None = None
    launch_bind_pending: bool = False
    launch_in_progress: bool = False
    launch_nonce: int = 0

    @property
    def signal_claimed(self) -> bool:
        return self.signal_claim_token is not None


def _proc_exited_unwaited(proc: subprocess.Popen[bytes]) -> bool:
    """True when the child has exited but Popen.returncode was not set via wait/poll."""
    if proc.returncode is not None:
        return True
    if not isinstance(proc, _REAL_SUBPROCESS_POPEN):
        return False
    try:
        pid, _status = os.waitpid(proc.pid, os.WNOHANG)
    except ChildProcessError:
        return True
    except ProcessLookupError:
        return False
    return pid != 0


def _anchor_bound_to_proc(slot: _ReaperSlot) -> bool:
    """Anchor gates drain/close only when its child_pid matches the slot proc."""
    anchor = slot.anchor
    proc = slot.proc
    if anchor is None or proc is None:
        return False
    return anchor.child_pid == proc.pid


class LaunchBindingError(RuntimeError):
    """Reserved slot launch/bind refused (exited proc, foreign slot, or double bind)."""


class _AutonomousReaper:
    """Locked pre-launch admission; wait/observe outside lock; finalize atomically."""

    def __init__(self, *, start_daemon: bool = True) -> None:
        self._lock = threading.Lock()
        # Note [Slot identity index]:
        # `_slots` keeps insertion order for draining, while `_slot_ids` is an
        # O(1) identity index over the same registrations. Identity (`id`) is
        # interchangeable with `slot in self._slots` (dataclass `==`) here
        # because every slot carries a unique `launch_nonce`, so distinct slots
        # never compare equal. All mutations happen under `self._lock`, and
        # removals stay in-place (`list.remove`) because `_REAPER_REGISTRY`
        # aliases the live `_slots` list object.
        self._slots: list[_ReaperSlot] = []
        self._slot_ids: set[int] = set()
        self._generation = 0
        self._stop = threading.Event()
        self._thread: threading.Thread | None = None
        self._before_drain_removal: Callable[[], None] | None = None
        self._before_try_finalize_completion: Callable[[], None] | None = None
        self._before_daemon_sole_wait: Callable[[], None] | None = None
        self._before_lease_sole_wait: Callable[[], None] | None = None
        self._before_lease_activation: Callable[[], None] | None = None
        self._before_lease_killpg: Callable[[], None] | None = None
        self._before_daemon_killpg: Callable[[], None] | None = None
        self._after_popen_before_bind: Callable[[], None] | None = None
        self._next_launch_nonce = 1
        if start_daemon:
            self._start_daemon()

    def _start_daemon(self) -> None:
        if self._thread is not None and self._thread.is_alive():
            return
        self._stop.clear()
        self._thread = threading.Thread(
            target=self._drain_loop, daemon=True, name="d9c-reaper"
        )
        self._thread.start()

    def shutdown(self, *, join_timeout: float = 2.0) -> bool:
        self._stop.set()
        if self._thread is not None:
            self._thread.join(timeout=join_timeout)
            return not self._thread.is_alive()
        return True

    def active_slot_count(self) -> int:
        with self._lock:
            return len(self._slots)

    def incomplete_slot_count(self) -> int:
        with self._lock:
            return sum(1 for slot in self._slots if slot.incomplete)

    def _slot_ready_for_launch(self, slot: _ReaperSlot) -> bool:
        if slot.launch_in_progress:
            return False
        if slot.pending_kqueue_close is not None:
            return False
        if slot.proc is not None:
            return False
        if slot.incomplete:
            return False
        if slot.lease_cleanup_active:
            return False
        if self._slot_has_active_claims(slot):
            return False
        return True

    def _retain_and_reap_exact_proc_after_bind_failure(
        self,
        slot: _ReaperSlot,
        proc: subprocess.Popen[bytes],
        *,
        monotonic_now: Callable[[], float] | None = None,
    ) -> None:
        """Retain the exact launched child when post-Popen binding fails; then reap."""
        clock = monotonic_now or time.monotonic
        with self._lock:
            if self._slot_registered_here(slot) and slot.proc is None:
                self._enrich_slot_after_launch_locked(
                    slot,
                    proc,
                    owned_pgid=None,
                    identity_proven=False,
                )
                slot.incomplete = True
        deadline = clock() + 2.0
        try:
            if proc.returncode is None and not _proc_exited_unwaited(proc):
                with suppress(ProcessLookupError, PermissionError):
                    os.killpg(proc.pid, signal.SIGTERM)
            _wait_proc_clamped(
                proc,
                deadline_monotonic=deadline,
                monotonic_now=clock,
            )
        except BaseException:
            if proc.returncode is None:
                with suppress(BaseException):
                    if _proc_exited_unwaited(proc):
                        os.waitpid(proc.pid, 0)
                    else:
                        proc.terminate()
                        proc.wait(timeout=1.0)

    def bind_proc_to_reserved_slot(
        self,
        slot: _ReaperSlot,
        proc: subprocess.Popen[bytes],
    ) -> None:
        """Explicit harness bind of an external Popen to a pristine reservation."""
        if _proc_exited_unwaited(proc):
            raise LaunchBindingError(
                "exited-but-unwaited child cannot bind to reserved slot"
            )
        with self._lock:
            if not self._slot_registered_here(slot):
                raise LaunchBindingError("slot not registered")
            if slot.launch_in_progress:
                raise LaunchBindingError("slot launch in progress")
            if not self._slot_ready_for_launch(slot):
                raise LaunchBindingError("slot not launch-ready")
            slot.launch_bind_pending = False
            self._enrich_slot_after_launch_locked(
                slot,
                proc,
                owned_pgid=None,
                identity_proven=False,
            )

    def launch_on_reserved_slot(
        self,
        slot: _ReaperSlot,
        args: Sequence[str | bytes],
        *,
        popen_kwargs: Mapping[str, object] | None = None,
        monotonic_now: Callable[[], float] | None = None,
        **kwargs: object,
    ) -> subprocess.Popen[bytes]:
        """Atomically Popen and enrich the exact proc on a reserved slot."""
        merged: dict[str, object] = {}
        if popen_kwargs is not None:
            merged.update(popen_kwargs)
        merged.update(kwargs)
        with self._lock:
            if not self._slot_registered_here(slot):
                raise LaunchBindingError("slot not registered")
            if not self._slot_ready_for_launch(slot):
                raise LaunchBindingError("slot not launch-ready")
            slot.launch_in_progress = True
        proc: subprocess.Popen[bytes] | None = None
        try:
            proc = subprocess.Popen(list(args), **merged)  # type: ignore[arg-type]
            after_popen = self._after_popen_before_bind
            if after_popen is not None:
                after_popen()
            with self._lock:
                if not self._slot_registered_here(slot):
                    raise LaunchBindingError("slot removed during launch")
                if slot.proc is not None:
                    raise LaunchBindingError("slot bound during launch")
                # Own child from this Popen may already have exited (fast preflight
                # cmds such as vm_stat) and remain an unreaped zombie. Bind the exact
                # Popen without poll/reap so identity verification can still observe
                # the unreaped child; the sole wait path reaps later.
                # Foreign/exited-unwaited binds remain refused in bind_proc_to_reserved_slot.
                slot.launch_bind_pending = False
                self._enrich_slot_after_launch_locked(
                    slot,
                    proc,
                    owned_pgid=None,
                    identity_proven=False,
                )
                # Clear only after successful bind; retain path keeps the claim.
                slot.launch_in_progress = False
        except BaseException:
            # Any post-Popen failure (bind try or outside it) must retain+reap
            # the exact child before clearing the launch claim.
            if proc is not None:
                try:
                    self._retain_and_reap_exact_proc_after_bind_failure(
                        slot,
                        proc,
                        monotonic_now=monotonic_now,
                    )
                finally:
                    with self._lock:
                        slot.launch_in_progress = False
            else:
                with self._lock:
                    slot.launch_in_progress = False
            raise
        return proc

    def update_slot_identity_after_launch(
        self,
        slot: _ReaperSlot,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        anchor: _DarwinProcessExitAnchor | None = None,
        identity_proven: bool = False,
    ) -> None:
        """Post-launch identity/anchor update; proc must already be bound on the slot."""
        with self._lock:
            if slot.launch_in_progress:
                raise LaunchBindingError("slot launch in progress")
            if not self._require_exact_slot_proc(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=identity_proven,
            ):
                raise LaunchBindingError("identity update requires exact bound proc")
            slot.owned_pgid = owned_pgid
            slot.anchor = anchor
            slot.identity_proven = identity_proven
            self._generation += 1
            slot.generation = self._generation

    def reserve_slot(
        self,
        *,
        admission_deadline_monotonic: float,
        monotonic_now: Callable[[], float],
        launch_bind: bool = True,
    ) -> _ReaperSlot:
        remaining = admission_deadline_monotonic - monotonic_now()
        if remaining <= 0:
            raise ExecutorAdmissionRejected(
                "executor admission deadline exceeded before Popen"
            )
        acquired = self._lock.acquire(timeout=remaining)
        if not acquired:
            raise ExecutorAdmissionRejected(
                "executor admission lock acquisition deadline exceeded"
            )
        try:
            if monotonic_now() >= admission_deadline_monotonic:
                raise ExecutorAdmissionRejected(
                    "executor admission deadline exceeded before Popen"
                )
            if len(self._slots) >= _MAX_REAPER_SLOTS:
                raise ExecutorAdmissionRejected(
                    f"executor admission rejected: {_MAX_REAPER_SLOTS} slots in use"
                )
            slot = _ReaperSlot(
                launch_bind_pending=launch_bind,
                launch_nonce=self._next_launch_nonce,
            )
            self._next_launch_nonce += 1
            self._slots.append(slot)
            self._slot_ids.add(id(slot))
            return slot
        finally:
            self._lock.release()

    def _slot_pristine_for_release(self, slot: _ReaperSlot) -> bool:
        """True only for empty pre-launch admission reservations."""
        if slot.launch_in_progress:
            return False
        if slot.pending_kqueue_close is not None:
            return False
        if slot.proc is not None:
            return False
        if slot.owned_pgid is not None:
            return False
        if slot.anchor is not None:
            return False
        if slot.identity_proven:
            return False
        if slot.incomplete:
            return False
        if slot.lease_cleanup_active:
            return False
        if slot.signal_claimed:
            return False
        if self._slot_has_active_claims(slot):
            return False
        return True

    def release_slot(self, slot: _ReaperSlot) -> bool:
        with self._lock:
            # See Note [Slot identity index].
            if id(slot) not in self._slot_ids:
                return False
            if not self._slot_pristine_for_release(slot):
                return False
            self._slots.remove(slot)
            self._slot_ids.discard(id(slot))
            return True

    def _enrich_slot_after_launch_locked(
        self,
        slot: _ReaperSlot,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        anchor: _DarwinProcessExitAnchor | None = None,
        identity_proven: bool = False,
    ) -> None:
        """Caller must hold ``self._lock``."""
        slot.proc = proc
        slot.owned_pgid = owned_pgid
        slot.anchor = anchor
        slot.identity_proven = identity_proven
        self._generation += 1
        slot.generation = self._generation

    def enrich_slot_after_launch(
        self,
        slot: _ReaperSlot,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        anchor: _DarwinProcessExitAnchor | None = None,
        identity_proven: bool = False,
    ) -> None:
        """First-bind only. Post-bind identity updates must use update_slot_identity_after_launch."""
        with self._lock:
            if not self._slot_registered_here(slot):
                raise LaunchBindingError("slot not registered")
            if slot.proc is not None:
                raise LaunchBindingError(
                    "slot already bound; use update_slot_identity_after_launch"
                )
            if slot.launch_in_progress:
                raise LaunchBindingError(
                    "slot launch in progress; refuse foreign enrich bind"
                )
            # Harness/tests may bind an already-exited child via enrich_slot_after_launch.
            # bind_proc_to_reserved_slot still refuses exited-unwaited foreign binds.
            # launch_on_reserved_slot binds its own Popen child even if already exited.
            slot.launch_bind_pending = False
            self._enrich_slot_after_launch_locked(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=identity_proven,
            )

    def _slot_complete(
        self,
        slot: _ReaperSlot,
        *,
        monotonic_now: Callable[[], float],
    ) -> bool:
        del monotonic_now
        pending = slot.pending_kqueue_close
        if pending is not None and not pending.closed:
            return False
        proc = slot.proc
        if proc is None:
            return not slot.incomplete
        if proc.returncode is None:
            return False
        if _anchor_bound_to_proc(slot) and not slot.anchor_closed:
            return False
        if slot.owned_pgid is None:
            return True
        gone, _status = _owned_process_group_gone(slot.owned_pgid)
        return gone is True

    def _attempt_pending_kqueue_close(
        self,
        slot: _ReaperSlot,
        *,
        work_deadline_monotonic: float,
        monotonic_now: Callable[[], float],
    ) -> None:
        pending = slot.pending_kqueue_close
        if pending is None or pending.closed:
            return
        self.close_pending_kqueue_until(
            slot,
            deadline_monotonic=work_deadline_monotonic,
            monotonic_now=monotonic_now,
        )

    def try_claim_sole_wait(self, slot: _ReaperSlot, *, owner: str) -> bool:
        with self._lock:
            if slot.signal_claimed:
                return False
            if owner == "daemon":
                if slot.lease_cleanup_active:
                    return False
            elif owner == "lease":
                if not slot.lease_cleanup_active:
                    return False
            else:
                raise ValueError(f"unknown sole-wait owner: {owner}")
            if slot.wait_invoked or slot.sole_wait_claimed:
                return False
            slot.sole_wait_claimed = True
            return True

    def sole_wait_completed(self, slot: _ReaperSlot) -> bool:
        with self._lock:
            return slot.wait_invoked

    def release_sole_wait_claim(self, slot: _ReaperSlot) -> None:
        with self._lock:
            if not slot.wait_invoked:
                slot.sole_wait_claimed = False

    def mark_sole_wait_completed(self, slot: _ReaperSlot) -> None:
        with self._lock:
            slot.wait_invoked = True
            slot.sole_wait_claimed = True

    def try_claim_anchor_close(
        self, slot: _ReaperSlot, *, owner: str
    ) -> _DarwinProcessExitAnchor | None:
        with self._lock:
            if slot.signal_claimed:
                return None
            if owner == "daemon":
                if slot.lease_cleanup_active:
                    return None
            elif owner == "lease":
                if not slot.lease_cleanup_active:
                    return None
            else:
                raise ValueError(f"unknown anchor-close owner: {owner}")
            proc = slot.proc
            if (
                slot.anchor_closed
                or slot.anchor_close_claimed
                or slot.anchor is None
                or not _anchor_bound_to_proc(slot)
            ):
                return None
            if proc is not None and proc.returncode is None and not slot.wait_invoked:
                return None
            slot.anchor_close_claimed = True
            return slot.anchor

    def try_activate_lease_cleanup(self, slot: _ReaperSlot) -> bool:
        before_activation = self._before_lease_activation
        if before_activation is not None:
            before_activation()
        with self._lock:
            if slot.lease_cleanup_active:
                return False
            if (
                slot.signal_claimed
                or slot.sole_wait_claimed
                or slot.wait_invoked
                or slot.anchor_close_claimed
                or slot.anchor_closed
            ):
                return False
            slot.lease_cleanup_active = True
            slot.incomplete = True
            self._generation += 1
            slot.generation = self._generation
            return True

    def mark_lease_cleanup_active(self, slot: _ReaperSlot) -> None:
        if not self.try_activate_lease_cleanup(slot):
            raise RuntimeError("lease cleanup activation refused: daemon wait/close claimed")

    def clear_lease_cleanup_active(self, slot: _ReaperSlot) -> bool:
        """Clear lease ownership only while the exact slot remains registered here."""
        with self._lock:
            # See Note [Slot identity index].
            if id(slot) not in self._slot_ids:
                return False
            slot.lease_cleanup_active = False
            if slot.proc is None and not slot.identity_proven:
                slot.incomplete = False
            return True

    @staticmethod
    def _slot_has_active_claims(slot: _ReaperSlot) -> bool:
        if slot.signal_claimed:
            return True
        if slot.sole_wait_claimed and not slot.wait_invoked:
            return True
        if slot.anchor_close_claimed and not slot.anchor_closed:
            return True
        return False

    def _slot_registered_here(self, slot: _ReaperSlot) -> bool:
        # See Note [Slot identity index].
        return id(slot) in self._slot_ids

    def _slot_proc_matches(
        self, slot: _ReaperSlot, proc: subprocess.Popen[bytes]
    ) -> bool:
        return slot.proc is proc

    def _require_exact_slot_proc(
        self,
        slot: _ReaperSlot,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        anchor: _DarwinProcessExitAnchor | None,
        identity_proven: bool,
    ) -> bool:
        """Atomic transitions require prior post-Popen enrichment; caller holds lock."""
        del owned_pgid, anchor, identity_proven
        return self._slot_proc_matches(slot, proc)

    def transfer_pending_kqueue_close(
        self,
        slot: _ReaperSlot,
        pending: _PendingKqueueClose,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        identity_proven: bool,
    ) -> None:
        """Move registration-failure kqueue to persistent reaper before launch raises."""
        with self._lock:
            if not self._slot_registered_here(slot):
                raise RuntimeError(
                    "pending kqueue transfer refused: slot not registered"
                )
            slot.proc = proc
            slot.owned_pgid = owned_pgid
            slot.identity_proven = identity_proven
            slot.pending_kqueue_close = pending
            slot.incomplete = True
            self._generation += 1
            slot.generation = self._generation

    def close_pending_kqueue_until(
        self,
        slot: _ReaperSlot,
        *,
        deadline_monotonic: float,
        monotonic_now: Callable[[], float],
        sleeper: Callable[[float], None] | None = None,
    ) -> tuple[bool, list[dict[str, str]]]:
        """Retry pending registration kqueue close until deadline or success."""
        with self._lock:
            pending = slot.pending_kqueue_close
        if pending is None or pending.closed:
            return True, []
        closed, stage_errors = close_pending_kqueue_bounded(
            pending,
            deadline_monotonic=deadline_monotonic,
            monotonic_now=monotonic_now,
            sleeper=sleeper,
        )
        if closed:
            with self._lock:
                if slot.pending_kqueue_close is pending:
                    slot.pending_kqueue_close = None
            return True, stage_errors
        if not pending.closed:
            with self._lock:
                if slot.pending_kqueue_close is pending:
                    slot.incomplete = True
        return False, stage_errors

    def complete_lease_cleanup_transition(
        self,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        slot: _ReaperSlot,
        monotonic_now: Callable[[], float],
        anchor: _DarwinProcessExitAnchor | None = None,
        wait_invoked: bool = False,
        anchor_closed: bool = False,
        identity_proven: bool = False,
        finalize_if_complete: bool,
    ) -> str:
        """One locked transition: lease ownership → finalize or retain incomplete."""
        with self._lock:
            if not self._slot_registered_here(slot):
                return "refused"
            if slot.launch_in_progress:
                return "refused"
            if not self._require_exact_slot_proc(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=identity_proven,
            ):
                return "refused"
            if not slot.lease_cleanup_active:
                return "refused"
            if self._slot_has_active_claims(slot):
                return "refused"
            slot.lease_cleanup_active = False
            slot.proc = proc
            slot.owned_pgid = owned_pgid
            slot.anchor = anchor
            if wait_invoked or proc.returncode is not None:
                slot.wait_invoked = True
                slot.sole_wait_claimed = True
            slot.anchor_closed = anchor_closed
            slot.identity_proven = identity_proven
            if finalize_if_complete and self._slot_complete(
                slot, monotonic_now=monotonic_now
            ):
                slot.incomplete = False
                self._slots.remove(slot)
                self._slot_ids.discard(id(slot))
                return "finalized"
            slot.incomplete = True
            self._generation += 1
            slot.generation = self._generation
            return "retained"

    def slot_state_snapshot(self, slot: _ReaperSlot) -> dict[str, object]:
        with self._lock:
            proc = slot.proc
            return {
                "lease_cleanup_active": slot.lease_cleanup_active,
                "wait_invoked": slot.wait_invoked,
                "sole_wait_claimed": slot.sole_wait_claimed,
                "signal_claimed": slot.signal_claimed,
                "anchor_closed": slot.anchor_closed,
                "anchor_close_claimed": slot.anchor_close_claimed,
                "returncode": proc.returncode if proc is not None else None,
            }

    def try_claim_killpg(self, slot: _ReaperSlot, *, owner: str) -> int | None:
        """Durable locked signal claim; returns claim token or None."""
        before_killpg: Callable[[], None] | None = None
        token: int | None = None
        with self._lock:
            if owner == "daemon":
                if slot.lease_cleanup_active:
                    return None
                before_killpg = self._before_daemon_killpg
            elif owner == "lease":
                if not slot.lease_cleanup_active:
                    return None
                before_killpg = self._before_lease_killpg
            else:
                raise ValueError(f"unknown killpg owner: {owner}")
            if (
                slot.signal_claimed
                or slot.wait_invoked
                or slot.sole_wait_claimed
                or slot.anchor_close_claimed
                or slot.anchor_closed
            ):
                return None
            if slot.owned_pgid is None or not slot.identity_proven:
                return None
            if not _anchor_bound_to_proc(slot):
                return None
            if slot.anchor is None:
                return None
            self._generation += 1
            token = self._generation
            slot.signal_claim_owner = owner
            slot.signal_claim_token = token
        if before_killpg is not None:
            try:
                before_killpg()
            except BaseException:
                # Barrier runs after claim but before caller finally; release or leak.
                assert token is not None
                self.release_killpg_claim(slot, owner=owner, token=token)
                raise
        return token

    def release_killpg_claim(
        self, slot: _ReaperSlot, *, owner: str, token: int
    ) -> None:
        with self._lock:
            if (
                slot.signal_claim_owner != owner
                or slot.signal_claim_token != token
            ):
                raise RuntimeError(
                    "killpg claim release refused: owner/token mismatch"
                )
            slot.signal_claim_owner = None
            slot.signal_claim_token = None

    def try_permit_killpg(self, slot: _ReaperSlot, *, owner: str) -> int | None:
        """Backward-compatible name: durable claim (caller must release via finally)."""
        return self.try_claim_killpg(slot, owner=owner)

    def _slot_skipped_for_lease_cleanup(self, slot: _ReaperSlot) -> bool:
        with self._lock:
            return slot.lease_cleanup_active

    def _signal_slot_group_if_permitted(self, slot: _ReaperSlot) -> str | None:
        token = self.try_claim_killpg(slot, owner="daemon")
        if token is None:
            return None
        try:
            with self._lock:
                owned_pgid = slot.owned_pgid
            if owned_pgid is None:
                return None
            gone, _status = _owned_process_group_gone(owned_pgid)
            if gone is True:
                return None
            return _signal_owned_process_group(owned_pgid)
        finally:
            self.release_killpg_claim(slot, owner="daemon", token=token)

    def sync_slot_completion(
        self,
        slot: _ReaperSlot,
        *,
        wait_invoked: bool,
        anchor_closed: bool,
    ) -> None:
        with self._lock:
            if wait_invoked:
                slot.wait_invoked = True
                slot.sole_wait_claimed = True
            slot.anchor_closed = anchor_closed

    def retain_incomplete(
        self,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        slot: _ReaperSlot,
        monotonic_now: Callable[[], float],
        anchor: _DarwinProcessExitAnchor | None = None,
        wait_invoked: bool = False,
        anchor_closed: bool = False,
        identity_proven: bool = False,
    ) -> bool:
        del monotonic_now
        with self._lock:
            if not self._slot_registered_here(slot):
                return False
            if slot.launch_in_progress:
                return False
            if slot.proc is None:
                if owned_pgid is None or not slot.launch_bind_pending:
                    return False
                if _proc_exited_unwaited(proc):
                    return False
                if not self._slot_ready_for_launch(slot):
                    return False
                slot.launch_bind_pending = False
                self._enrich_slot_after_launch_locked(
                    slot,
                    proc,
                    owned_pgid=owned_pgid,
                    anchor=anchor,
                    identity_proven=identity_proven,
                )
            elif not self._require_exact_slot_proc(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=identity_proven,
            ):
                return False
            if slot.lease_cleanup_active:
                return False
            if self._slot_has_active_claims(slot):
                return False
            slot.proc = proc
            slot.owned_pgid = owned_pgid
            slot.anchor = anchor
            if wait_invoked or proc.returncode is not None:
                slot.wait_invoked = True
                slot.sole_wait_claimed = True
            slot.anchor_closed = anchor_closed
            slot.identity_proven = identity_proven
            slot.incomplete = True
            self._generation += 1
            slot.generation = self._generation
            return True

    def _attempt_sole_wait(
        self,
        slot: _ReaperSlot,
        proc: subprocess.Popen[bytes],
        *,
        owner: str,
        deadline_monotonic: float,
        monotonic_now: Callable[[], float],
    ) -> int | None:
        if not self.try_claim_sole_wait(slot, owner=owner):
            with self._lock:
                if proc.returncode is not None:
                    if not slot.wait_invoked:
                        slot.wait_invoked = True
                        slot.sole_wait_claimed = True
                    return proc.returncode
            return None
        before_wait = (
            self._before_daemon_sole_wait
            if owner == "daemon"
            else self._before_lease_sole_wait
        )
        if before_wait is not None:
            try:
                before_wait()
            except BaseException:
                self.release_sole_wait_claim(slot)
                raise
        try:
            returncode = _wait_proc_clamped(
                proc,
                deadline_monotonic=deadline_monotonic,
                monotonic_now=monotonic_now,
            )
        except subprocess.TimeoutExpired:
            self.release_sole_wait_claim(slot)
            return None
        except BaseException:
            self.release_sole_wait_claim(slot)
            raise
        self.mark_sole_wait_completed(slot)
        return returncode

    def _attempt_anchor_close(self, slot: _ReaperSlot, *, owner: str) -> bool:
        anchor = self.try_claim_anchor_close(slot, owner=owner)
        if anchor is None:
            return slot.anchor_closed
        try:
            anchor.close()
        except BaseException:
            with self._lock:
                slot.anchor_close_claimed = False
            raise
        with self._lock:
            slot.anchor_closed = True
        return True

    def try_finalize(
        self,
        proc: subprocess.Popen[bytes],
        *,
        owned_pgid: int | None,
        slot: _ReaperSlot | None,
        monotonic_now: Callable[[], float],
    ) -> bool:
        if slot is None:
            return False
        with self._lock:
            if slot.launch_in_progress:
                return False
            generation_at_discovery = slot.generation
            if owned_pgid is not None:
                slot.owned_pgid = owned_pgid
        before_completion = self._before_try_finalize_completion
        if before_completion is not None:
            before_completion()
        if not self._slot_complete(slot, monotonic_now=monotonic_now):
            with self._lock:
                # See Note [Slot identity index].
                if id(slot) in self._slot_ids and slot.proc is not None:
                    slot.incomplete = True
            return False
        with self._lock:
            if id(slot) not in self._slot_ids:
                return False
            if slot.generation != generation_at_discovery:
                return False
            if not self._slot_complete(slot, monotonic_now=monotonic_now):
                return False
            slot.incomplete = False
            self._slots.remove(slot)
            self._slot_ids.discard(id(slot))
        return True

    def _drain_once(
        self,
        *,
        work_deadline_monotonic: float,
        monotonic_now: Callable[[], float],
    ) -> None:
        with self._lock:
            pending = [
                (slot, slot.generation)
                for slot in self._slots
                if slot.incomplete and slot.proc is not None
            ]
        completed_slots: list[tuple[_ReaperSlot, int]] = []
        for slot, generation_at_discovery in pending:
            if self._slot_skipped_for_lease_cleanup(slot):
                continue
            proc = slot.proc
            assert proc is not None
            self._attempt_pending_kqueue_close(
                slot,
                work_deadline_monotonic=work_deadline_monotonic,
                monotonic_now=monotonic_now,
            )
            if not _anchor_bound_to_proc(slot):
                if self._slot_skipped_for_lease_cleanup(slot):
                    continue
                if not slot.incomplete or proc is None:
                    continue
                if monotonic_now() >= work_deadline_monotonic:
                    continue
                if self._slot_complete(slot, monotonic_now=monotonic_now):
                    completed_slots.append((slot, generation_at_discovery))
                    continue
                if proc.returncode is None:
                    if not slot.sole_wait_claimed:
                        self._signal_slot_group_if_permitted(slot)
                    remaining = work_deadline_monotonic - monotonic_now()
                    if remaining <= 0:
                        continue
                    returncode = self._attempt_sole_wait(
                        slot,
                        proc,
                        owner="daemon",
                        deadline_monotonic=work_deadline_monotonic,
                        monotonic_now=monotonic_now,
                    )
                    if returncode is None:
                        continue
                elif not slot.wait_invoked:
                    self.mark_sole_wait_completed(slot)
                if self._slot_complete(slot, monotonic_now=monotonic_now):
                    completed_slots.append((slot, generation_at_discovery))
                continue
            anchor = slot.anchor
            assert anchor is not None
            try:
                if self._slot_skipped_for_lease_cleanup(slot):
                    continue
                if monotonic_now() >= work_deadline_monotonic:
                    continue
                if self._slot_complete(slot, monotonic_now=monotonic_now):
                    completed_slots.append((slot, generation_at_discovery))
                    continue
                try:
                    leader_exited = anchor.poll_leader_exit()
                except BaseException:
                    continue
                if not leader_exited and (
                    proc.returncode is not None or slot.anchor_closed
                ):
                    leader_exited = True
                if not leader_exited:
                    if self._slot_skipped_for_lease_cleanup(slot):
                        continue
                    if (
                        slot.incomplete
                        and not slot.wait_invoked
                        and not slot.sole_wait_claimed
                    ):
                        self._signal_slot_group_if_permitted(slot)
                    remaining = work_deadline_monotonic - monotonic_now()
                    if remaining <= 0:
                        continue
                    _clamp_sleep(
                        min(0.05, remaining),
                        sleeper=_resolve_sleeper(monotonic_now, None),
                    )
                    continue
                if self._slot_skipped_for_lease_cleanup(slot):
                    continue
                returncode = self._attempt_sole_wait(
                    slot,
                    proc,
                    owner="daemon",
                    deadline_monotonic=work_deadline_monotonic,
                    monotonic_now=monotonic_now,
                )
                if returncode is None and not slot.wait_invoked:
                    continue
                if self._slot_skipped_for_lease_cleanup(slot):
                    continue
                self._attempt_anchor_close(slot, owner="daemon")
                if self._slot_complete(slot, monotonic_now=monotonic_now):
                    completed_slots.append((slot, generation_at_discovery))
            except BaseException:
                continue
        if not completed_slots:
            return
        before_removal = self._before_drain_removal
        if before_removal is not None:
            before_removal()
        with self._lock:
            for slot, generation_at_discovery in completed_slots:
                # See Note [Slot identity index].
                if id(slot) not in self._slot_ids:
                    continue
                if slot.generation != generation_at_discovery:
                    continue
                if not self._slot_complete(slot, monotonic_now=monotonic_now):
                    continue
                slot.incomplete = False
                self._slots.remove(slot)
                self._slot_ids.discard(id(slot))

    def wait_drained(
        self,
        *,
        deadline_monotonic: float,
        monotonic_now: Callable[[], float] = time.monotonic,
    ) -> bool:
        sleeper = _resolve_sleeper(monotonic_now, None)
        while monotonic_now() < deadline_monotonic:
            now = monotonic_now()
            self._drain_once(
                work_deadline_monotonic=min(
                    deadline_monotonic,
                    now + _DRAIN_ONCE_WORK_BUDGET_SECONDS,
                ),
                monotonic_now=monotonic_now,
            )
            with self._lock:
                drained = not self._slots
            if drained:
                return True
            before = now
            sleeper(0.02)
            after = monotonic_now()
            if not _uses_real_monotonic(monotonic_now) and after <= before:
                return False
        with self._lock:
            return not self._slots

    def _drain_loop(self) -> None:
        while not self._stop.is_set():
            try:
                now = time.monotonic()
                self._drain_once(
                    work_deadline_monotonic=now + _DRAIN_ONCE_WORK_BUDGET_SECONDS,
                    monotonic_now=time.monotonic,
                )
            except BaseException:
                pass
            if self._stop.wait(0.05):
                break


_REAPER = _AutonomousReaper()
# Back-compat read-only alias; tests must not clear this registry.
_REAPER_REGISTRY: list[_ReaperSlot] = _REAPER._slots


def _uses_real_monotonic(monotonic_now: Callable[[], float]) -> bool:
    return monotonic_now is time.monotonic


def _resolve_sleeper(
    monotonic_now: Callable[[], float],
    sleeper: Callable[[float], None] | None,
) -> Callable[[float], None]:
    if sleeper is not None:
        return sleeper
    if _uses_real_monotonic(monotonic_now):
        return time.sleep

    def _fake_sleep(seconds: float) -> None:
        if seconds <= 0:
            return
        advance = getattr(monotonic_now, "advance", None)
        if callable(advance):
            advance(min(seconds, 0.05))

    return _fake_sleep


def _clamp_sleep(
    remaining: float,
    *,
    sleeper: Callable[[float], None],
) -> None:
    if remaining <= 0:
        return
    sleeper(min(remaining, 0.05))


def _set_nonblocking(fd: int) -> None:
    flags = fcntl.fcntl(fd, fcntl.F_GETFL)
    fcntl.fcntl(fd, fcntl.F_SETFL, flags | os.O_NONBLOCK)


def _close_stream(stream: object | None) -> bool:
    if stream is None:
        return True
    try:
        stream.close()  # type: ignore[union-attr]
        return True
    except OSError:
        return False


def _record_stage_error(
    stage_errors: list[dict[str, str]],
    stage: str,
    exc: BaseException,
) -> None:
    stage_errors.append(
        {
            "stage": stage,
            "error_type": type(exc).__name__,
            "error_message": str(exc),
        }
    )


def _unreaped_child_exists(child_pid: int) -> bool:
    """True while the child remains in the process table (including zombies)."""
    try:
        os.kill(child_pid, 0)
    except ProcessLookupError:
        return False
    except PermissionError:
        return True
    return True


def _verify_owned_session(child_pid: int) -> int:
    """Fail closed unless direct child owns its process group and session.

    Darwin rejects getpgid/getsid for unreaped zombies while kill(0) still
    succeeds. PID reuse is impossible until wait, and owned launches use
    start_new_session=True, so an unreaped child retains leader identity
    child_pid without re-querying getsid.
    """
    try:
        pgid = os.getpgid(child_pid)
    except ProcessLookupError:
        if not _unreaped_child_exists(child_pid):
            raise subprocess.SubprocessError(
                f"owned child pid {child_pid} vanished before identity verification"
            )
        return child_pid
    if pgid != child_pid:
        raise subprocess.SubprocessError(
            f"owned child pid {child_pid} is not process-group leader (pgid={pgid})"
        )
    try:
        sid = os.getsid(child_pid)
    except ProcessLookupError:
        if not _unreaped_child_exists(child_pid):
            raise subprocess.SubprocessError(
                f"owned child pid {child_pid} vanished before session verification"
            )
        return child_pid
    if sid != child_pid:
        raise subprocess.SubprocessError(
            f"owned child pid {child_pid} is not session leader (sid={sid})"
        )
    return pgid


def _owned_process_group_gone(owned_pgid: int) -> tuple[bool | None, str]:
    """Probe group liveness via killpg(pgid, 0) only; zombies count as live."""
    try:
        os.killpg(owned_pgid, 0)
    except ProcessLookupError:
        return True, "gone"
    except PermissionError:
        return False, "permission_denied"
    except OSError:
        return None, "probe_error"
    return False, "live"


def _signal_owned_process_group(owned_pgid: int) -> str | None:
    try:
        os.killpg(owned_pgid, signal.SIGKILL)
        return "killpg_sigkill"
    except ProcessLookupError:
        return None
    except PermissionError:
        return None


def _wait_proc_clamped(
    proc: subprocess.Popen[bytes],
    *,
    deadline_monotonic: float,
    monotonic_now: Callable[[], float],
) -> int:
    remaining = deadline_monotonic - monotonic_now()
    if remaining <= 0:
        raise subprocess.TimeoutExpired(proc.args, 0)
    return proc.wait(timeout=remaining)


class _DarwinProcessExitAnchor:
    """Kernel exit notification via kqueue EVFILT_PROC NOTE_EXIT."""

    def __init__(self, child_pid: int) -> None:
        registration = register_darwin_process_exit_anchor(child_pid)
        if registration.error is not None:
            if registration.pending_kqueue_close is not None:
                # Preserve pending ownership on the exception for callers that
                # can transfer it to a reaper slot; stage errors already attached.
                setattr(
                    registration.error,
                    "_d9c_pending_kqueue_close",
                    registration.pending_kqueue_close,
                )
            raise registration.error
        assert registration.anchor is not None
        registered = registration.anchor
        self.child_pid = registered.child_pid
        self._kq = registered._kq
        self._leader_exited = registered._leader_exited
        self._closed = registered._closed

    def poll_leader_exit(self) -> bool:
        if self._leader_exited:
            return True
        if self._kq is None:
            return False
        events = self._kq.control(None, 10, 0)
        for event in events:
            if event.ident == self.child_pid and (event.fflags & _NOTE_EXIT):
                self._leader_exited = True
                return True
        return False

    def close(self) -> None:
        if self._closed:
            return
        if self._kq is not None:
            self._kq.close()
        self._closed = True


class _PendingKqueueClose:
    """Cleanup-only kqueue retained after failed registration close."""

    def __init__(self, kq: object, *, child_pid: int) -> None:
        self._kq = kq
        self.child_pid = child_pid
        self._closed = False

    def close(self) -> bool:
        if self._closed:
            return True
        try:
            self._kq.close()  # type: ignore[union-attr]
        except BaseException:
            return False
        self._closed = True
        return True

    @property
    def closed(self) -> bool:
        return self._closed


@dataclass
class _DarwinProcessExitAnchorRegistration:
    anchor: _DarwinProcessExitAnchor | None
    error: BaseException | None = None
    pending_kqueue_close: _PendingKqueueClose | None = None


def register_darwin_process_exit_anchor(
    child_pid: int,
) -> _DarwinProcessExitAnchorRegistration:
    """Register kqueue anchor; retain cleanup-only kqueue when close fails."""
    if not hasattr(select, "kqueue"):
        return _DarwinProcessExitAnchorRegistration(
            anchor=None,
            error=OSError("Darwin kqueue process-exit anchor is required"),
        )
    kq = select.kqueue()
    kev = select.kevent(
        child_pid,
        filter=_EVFILT_PROC,
        flags=select.KQ_EV_ADD,
        fflags=_NOTE_EXIT,
    )
    try:
        kq.control([kev], 0)
    except BaseException as registration_exc:
        # Darwin rejects EVFILT_PROC add for unreaped zombies with ProcessLookupError
        # (ESRCH) while kill(0) still succeeds. When the kqueue itself closes cleanly,
        # synthesize an already-exited anchor so sole-wait can reap without an early
        # poll. If close fails, keep PendingKqueueClose ownership (do not claim closed).
        absent = isinstance(registration_exc, ProcessLookupError) or (
            isinstance(registration_exc, OSError)
            and getattr(registration_exc, "errno", None) == errno.ESRCH
        )
        if absent and _unreaped_child_exists(child_pid):
            try:
                kq.close()
            except BaseException as close_exc:
                close_stage_errors: list[dict[str, str]] = []
                _record_stage_error(
                    close_stage_errors,
                    "anchor_registration_close",
                    close_exc,
                )
                pending = _PendingKqueueClose(kq, child_pid=child_pid)
                setattr(
                    registration_exc,
                    _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR,
                    close_stage_errors,
                )
                return _DarwinProcessExitAnchorRegistration(
                    anchor=None,
                    error=registration_exc,
                    pending_kqueue_close=pending,
                )
            anchor = _DarwinProcessExitAnchor.__new__(_DarwinProcessExitAnchor)
            anchor.child_pid = child_pid
            anchor._kq = None
            anchor._leader_exited = True
            anchor._closed = True
            return _DarwinProcessExitAnchorRegistration(anchor=anchor, error=None)
        close_stage_errors = []
        try:
            kq.close()
        except BaseException as close_exc:
            _record_stage_error(
                close_stage_errors,
                "anchor_registration_close",
                close_exc,
            )
            pending = _PendingKqueueClose(kq, child_pid=child_pid)
            if close_stage_errors:
                setattr(
                    registration_exc,
                    _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR,
                    close_stage_errors,
                )
            return _DarwinProcessExitAnchorRegistration(
                anchor=None,
                error=registration_exc,
                pending_kqueue_close=pending,
            )
        if close_stage_errors:
            setattr(
                registration_exc,
                _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR,
                close_stage_errors,
            )
        return _DarwinProcessExitAnchorRegistration(
            anchor=None,
            error=registration_exc,
        )
    anchor = _DarwinProcessExitAnchor.__new__(_DarwinProcessExitAnchor)
    anchor.child_pid = child_pid
    anchor._kq = kq
    anchor._leader_exited = False
    anchor._closed = False
    return _DarwinProcessExitAnchorRegistration(anchor=anchor, error=None)


def close_pending_kqueue_bounded(
    pending: _PendingKqueueClose,
    *,
    deadline_monotonic: float,
    monotonic_now: Callable[[], float],
    sleeper: Callable[[float], None] | None = None,
    max_attempts: int = _PENDING_KQUEUE_MAX_CLOSE_ATTEMPTS,
) -> tuple[bool, list[dict[str, str]]]:
    """Shared bounded kqueue close: deadline, iteration cap, clock/sleeper injection."""
    sleep_fn = _resolve_sleeper(monotonic_now, sleeper)
    stage_errors: list[dict[str, str]] = []
    if pending.closed:
        return True, stage_errors
    attempts = 0
    while monotonic_now() < deadline_monotonic and attempts < max_attempts:
        attempts += 1
        closed, errors = close_pending_kqueue_registration(pending)
        stage_errors.extend(errors)
        if closed:
            return True, stage_errors
        remaining = deadline_monotonic - monotonic_now()
        if remaining <= 0:
            break
        before = monotonic_now()
        sleep_fn(min(remaining, 0.01))
        after = monotonic_now()
        if after <= before and not _uses_real_monotonic(monotonic_now):
            _record_stage_error(
                stage_errors,
                "clock_not_progressing",
                RuntimeError(
                    "pending kqueue close sleeper did not advance monotonic clock"
                ),
            )
            return False, stage_errors
    if not pending.closed:
        if attempts >= max_attempts:
            _record_stage_error(
                stage_errors,
                "retry_budget_exhausted",
                RuntimeError("pending kqueue close retry budget exhausted"),
            )
        else:
            _record_stage_error(
                stage_errors,
                "anchor_registration_close",
                OSError("pending kqueue close incomplete before deadline"),
            )
        return False, stage_errors
    return True, stage_errors


def close_pending_kqueue_registration(
    pending: _PendingKqueueClose,
) -> tuple[bool, list[dict[str, str]]]:
    """Bounded retry owner for cleanup-only kqueue after registration failure."""
    stage_errors: list[dict[str, str]] = []
    if pending.closed:
        return True, stage_errors
    try:
        closed = pending.close()
    except BaseException as exc:
        _record_stage_error(stage_errors, "anchor_registration_close", exc)
        return False, stage_errors
    if not closed:
        _record_stage_error(
            stage_errors,
            "anchor_registration_close",
            OSError("pending kqueue close failed"),
        )
        return False, stage_errors
    return True, stage_errors


def _detach_popen_streams(
    proc: subprocess.Popen[bytes],
) -> tuple[bool, bool, list[dict[str, str]]]:
    """Close and detach stdout/stderr in independent guarded stages."""
    stage_errors: list[dict[str, str]] = []
    stdout_closed = proc.stdout is None
    stderr_closed = proc.stderr is None
    if proc.stdout is not None:
        try:
            stdout_closed = _close_stream(proc.stdout)
        except BaseException as exc:
            _record_stage_error(stage_errors, "stdout_close", exc)
            stdout_closed = False
        if not stdout_closed:
            _record_stage_error(
                stage_errors,
                "stdout_close",
                OSError("stdout pipe close failed"),
            )
        try:
            proc.stdout = None
        except BaseException as exc:
            _record_stage_error(stage_errors, "stdout_detach", exc)
    if proc.stderr is not None:
        try:
            stderr_closed = _close_stream(proc.stderr)
        except BaseException as exc:
            _record_stage_error(stage_errors, "stderr_close", exc)
            stderr_closed = False
        if not stderr_closed:
            _record_stage_error(
                stage_errors,
                "stderr_close",
                OSError("stderr pipe close failed"),
            )
        try:
            proc.stderr = None
        except BaseException as exc:
            _record_stage_error(stage_errors, "stderr_detach", exc)
    return stdout_closed, stderr_closed, stage_errors


def _exception_fields(exc: BaseException | None) -> tuple[str | None, str | None]:
    if exc is None:
        return None, None
    return type(exc).__name__, str(exc)


@dataclass
class _CleanupOutcome:
    stdout_closed: bool
    stderr_closed: bool
    reaped: bool
    retained_in_reaper: bool
    signal_action: str | None
    owned_process_group_gone: bool | None
    group_probe_status: str | None
    returncode: int | None
    stage_errors: list[dict[str, str]] = field(default_factory=list)
    cleanup_exception: BaseException | None = None


def _observe_communication_complete(
    *,
    stdout_eof: bool,
    stderr_eof: bool,
    leader_exit_observed: bool,
    owned_pgid: int | None,
) -> bool:
    """Pure observation: pipe EOF plus leader exit anchor; no group finalization."""
    del owned_pgid
    return stdout_eof and stderr_eof and leader_exit_observed


def observe_term_grace_until(
    owned_pgid: int,
    *,
    sample_until_monotonic: float,
    monotonic_now: Callable[[], float],
    sleeper: Callable[[float], None],
    leader_exit_poll: Callable[[], bool] | None = None,
) -> None:
    """Poll group/leader through typed TERM grace deadline."""
    while monotonic_now() < sample_until_monotonic:
        try:
            gone, _status = _owned_process_group_gone(owned_pgid)
            if gone is True:
                return
            if leader_exit_poll is not None and leader_exit_poll():
                return
        except BaseException:
            return
        before = monotonic_now()
        remaining = sample_until_monotonic - before
        if remaining <= 0:
            return
        _clamp_sleep(min(0.05, remaining), sleeper=sleeper)
        after = monotonic_now()
        if not _uses_real_monotonic(monotonic_now) and after <= before:
            return


def drain_owned_client_reaper(
    *,
    deadline_monotonic: float,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> bool:
    return _REAPER.wait_drained(
        deadline_monotonic=deadline_monotonic,
        monotonic_now=monotonic_now,
    )


def owned_client_reaper_incomplete_count() -> int:
    return _REAPER.incomplete_slot_count()


def owned_client_reaper_active_count() -> int:
    return _REAPER.active_slot_count()


def mark_owned_client_lease_cleanup_active(slot: _ReaperSlot) -> None:
    _REAPER.mark_lease_cleanup_active(slot)


def try_activate_owned_client_lease_cleanup(slot: _ReaperSlot) -> bool:
    return _REAPER.try_activate_lease_cleanup(slot)


def owned_client_slot_state_snapshot(slot: _ReaperSlot) -> dict[str, object]:
    return _REAPER.slot_state_snapshot(slot)


def clear_owned_client_lease_cleanup_active(slot: _ReaperSlot) -> bool:
    return _REAPER.clear_lease_cleanup_active(slot)


def launch_owned_client_on_reserved_slot(
    slot: _ReaperSlot,
    args: Sequence[str | bytes],
    *,
    popen_kwargs: Mapping[str, object] | None = None,
    **kwargs: object,
) -> subprocess.Popen[bytes]:
    return _REAPER.launch_on_reserved_slot(
        slot,
        args,
        popen_kwargs=popen_kwargs,
        **kwargs,
    )


def bind_proc_to_owned_client_reaper_slot(
    slot: _ReaperSlot,
    proc: subprocess.Popen[bytes],
) -> None:
    _REAPER.bind_proc_to_reserved_slot(slot, proc)


def complete_owned_client_lease_cleanup(
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    slot: _ReaperSlot,
    monotonic_now: Callable[[], float],
    anchor: _DarwinProcessExitAnchor | None = None,
    wait_invoked: bool = False,
    anchor_closed: bool = False,
    identity_proven: bool = False,
    finalize_if_complete: bool,
) -> str:
    return _REAPER.complete_lease_cleanup_transition(
        proc,
        owned_pgid=owned_pgid,
        slot=slot,
        monotonic_now=monotonic_now,
        anchor=anchor,
        wait_invoked=wait_invoked,
        anchor_closed=anchor_closed,
        identity_proven=identity_proven,
        finalize_if_complete=finalize_if_complete,
    )


def owned_client_sole_wait_completed(slot: _ReaperSlot) -> bool:
    return _REAPER.sole_wait_completed(slot)


def set_owned_client_daemon_sole_wait_barrier(callback: Callable[[], None] | None) -> None:
    _REAPER._before_daemon_sole_wait = callback


def set_owned_client_lease_sole_wait_barrier(callback: Callable[[], None] | None) -> None:
    _REAPER._before_lease_sole_wait = callback


def set_owned_client_lease_activation_barrier(callback: Callable[[], None] | None) -> None:
    _REAPER._before_lease_activation = callback


def set_owned_client_lease_killpg_barrier(callback: Callable[[], None] | None) -> None:
    _REAPER._before_lease_killpg = callback


def set_owned_client_daemon_killpg_barrier(callback: Callable[[], None] | None) -> None:
    _REAPER._before_daemon_killpg = callback


def owned_client_barrier_hooks_clear() -> bool:
    return (
        _REAPER._before_daemon_sole_wait is None
        and _REAPER._before_lease_sole_wait is None
        and _REAPER._before_lease_activation is None
        and _REAPER._before_lease_killpg is None
        and _REAPER._before_daemon_killpg is None
        and _REAPER._after_popen_before_bind is None
    )


def set_owned_client_sole_wait_barrier(callback: Callable[[], None] | None) -> None:
    set_owned_client_daemon_sole_wait_barrier(callback)


def try_claim_owned_client_sole_wait(slot: _ReaperSlot, *, owner: str = "lease") -> bool:
    return _REAPER.try_claim_sole_wait(slot, owner=owner)


def mark_owned_client_sole_wait_completed(slot: _ReaperSlot) -> None:
    _REAPER.mark_sole_wait_completed(slot)


def try_claim_owned_client_lease_killpg(slot: _ReaperSlot) -> int | None:
    return _REAPER.try_claim_killpg(slot, owner="lease")


def try_permit_owned_client_lease_killpg(slot: _ReaperSlot) -> int | None:
    """Alias: durable lease killpg claim (must release_killpg_claim in finally)."""
    return try_claim_owned_client_lease_killpg(slot)


def release_owned_client_killpg_claim(
    slot: _ReaperSlot, *, owner: str = "lease", token: int
) -> None:
    _REAPER.release_killpg_claim(slot, owner=owner, token=token)


def attempt_owned_client_sole_wait(
    slot: _ReaperSlot,
    proc: subprocess.Popen[bytes],
    *,
    deadline_monotonic: float,
    monotonic_now: Callable[[], float],
) -> int | None:
    return _REAPER._attempt_sole_wait(
        slot,
        proc,
        owner="lease",
        deadline_monotonic=deadline_monotonic,
        monotonic_now=monotonic_now,
    )


def close_owned_client_anchor_once(slot: _ReaperSlot) -> bool:
    return _REAPER._attempt_anchor_close(slot, owner="lease")


def _observe_group_gone_until(
    owned_pgid: int,
    *,
    sample_until_monotonic: float,
    monotonic_now: Callable[[], float],
    sleeper: Callable[[float], None],
) -> tuple[bool | None, str]:
    while monotonic_now() < sample_until_monotonic:
        gone, status = _owned_process_group_gone(owned_pgid)
        if gone is True:
            return True, status
        if gone is None:
            return gone, status
        before = monotonic_now()
        _clamp_sleep(
            sample_until_monotonic - before,
            sleeper=sleeper,
        )
        after = monotonic_now()
        if not _uses_real_monotonic(monotonic_now) and after <= before:
            return None, "clock_not_progressing"
    return _owned_process_group_gone(owned_pgid)


def _run_owned_cleanup(
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    anchor: _DarwinProcessExitAnchor | None,
    hard_deadline_monotonic: float,
    monotonic_now: Callable[[], float],
    sleeper: Callable[[float], None],
    abnormal: bool,
    leader_exit_observed: bool,
    reaper_slot: _ReaperSlot | None,
) -> _CleanupOutcome:
    """Single cleanup machine: signal once before wait, close pipes, wait once, observe."""
    stage_errors: list[dict[str, str]] = []
    signal_action: str | None = None
    cleanup_exception: BaseException | None = None
    anchor_valid = anchor is not None and proc.returncode is None
    leader_exited = leader_exit_observed

    if anchor is not None:
        try:
            if not leader_exited:
                leader_exited = anchor.poll_leader_exit()
        except BaseException as exc:
            _record_stage_error(stage_errors, "anchor_poll", exc)
            cleanup_exception = cleanup_exception or exc

    need_signal = (
        anchor_valid
        and proc.returncode is None
        and (abnormal or leader_exited)
    )
    if need_signal and owned_pgid is not None:
        try:
            gone, _probe_status = _owned_process_group_gone(owned_pgid)
            if gone is not True:
                try:
                    signal_action = _signal_owned_process_group(owned_pgid)
                except BaseException as exc:
                    _record_stage_error(stage_errors, "signal", exc)
                    cleanup_exception = cleanup_exception or exc
        except BaseException as exc:
            _record_stage_error(stage_errors, "group_probe", exc)
            cleanup_exception = cleanup_exception or exc

    stdout_closed = False
    stderr_closed = False
    try:
        stdout_closed, stderr_closed, detach_errors = _detach_popen_streams(proc)
        stage_errors.extend(detach_errors)
    except BaseException as exc:
        _record_stage_error(stage_errors, "pipe_detach", exc)
        cleanup_exception = cleanup_exception or exc

    reaped = proc.returncode is not None
    returncode = proc.returncode
    if not reaped:
        try:
            returncode = _wait_proc_clamped(
                proc,
                deadline_monotonic=hard_deadline_monotonic,
                monotonic_now=monotonic_now,
            )
            reaped = True
        except subprocess.TimeoutExpired as exc:
            _record_stage_error(stage_errors, "wait", exc)
            cleanup_exception = cleanup_exception or exc
            reaped = False
        except BaseException as exc:
            _record_stage_error(stage_errors, "wait", exc)
            cleanup_exception = cleanup_exception or exc
            reaped = proc.returncode is not None
            returncode = proc.returncode

    owned_group_gone: bool | None = None
    group_probe_status: str | None = None
    if owned_pgid is not None and (reaped or signal_action is not None):
        try:
            owned_group_gone, group_probe_status = _observe_group_gone_until(
                owned_pgid,
                sample_until_monotonic=hard_deadline_monotonic,
                monotonic_now=monotonic_now,
                sleeper=sleeper,
            )
            if owned_group_gone is None:
                if group_probe_status == "clock_not_progressing":
                    _record_stage_error(
                        stage_errors,
                        "group_observe",
                        RuntimeError("group probe clock not progressing"),
                    )
                else:
                    _record_stage_error(
                        stage_errors,
                        "group_probe",
                        RuntimeError(f"group probe error: {group_probe_status}"),
                    )
            elif owned_group_gone is False and group_probe_status == "permission_denied":
                _record_stage_error(
                    stage_errors,
                    "group_probe",
                    PermissionError("group probe permission denied"),
                )
        except BaseException as exc:
            _record_stage_error(stage_errors, "group_observe", exc)
            cleanup_exception = cleanup_exception or exc

    retained_in_reaper = False
    completed_without_retention = False
    try:
        if not reaped or (owned_pgid is not None and owned_group_gone is not True):
            if reaper_slot is not None:
                retained_in_reaper = _REAPER.retain_incomplete(
                    proc,
                    owned_pgid=owned_pgid,
                    slot=reaper_slot,
                    monotonic_now=monotonic_now,
                    anchor=anchor,
                    wait_invoked=proc.returncode is not None,
                    anchor_closed=False,
                    identity_proven=owned_pgid is not None,
                )
                if not retained_in_reaper:
                    _record_stage_error(
                        stage_errors,
                        "registry",
                        RuntimeError("reaper retention failed"),
                    )
        elif reaper_slot is not None:
            # Wait state only here; finalize after optional anchor close.
            completed_without_retention = True
            _REAPER.sync_slot_completion(
                reaper_slot,
                wait_invoked=proc.returncode is not None,
                anchor_closed=False,
            )
    except BaseException as exc:
        _record_stage_error(stage_errors, "registry", exc)
        cleanup_exception = cleanup_exception or exc

    if anchor is not None and not retained_in_reaper:
        anchor_close_ok = False
        try:
            anchor.close()
            anchor_close_ok = True
        except BaseException as exc:
            _record_stage_error(stage_errors, "anchor", exc)
            cleanup_exception = cleanup_exception or exc
            # Never mark anchor_closed or finalize after a failed close.
            if reaper_slot is not None:
                try:
                    retained_in_reaper = _REAPER.retain_incomplete(
                        proc,
                        owned_pgid=owned_pgid,
                        slot=reaper_slot,
                        monotonic_now=monotonic_now,
                        anchor=anchor,
                        wait_invoked=proc.returncode is not None,
                        anchor_closed=False,
                        identity_proven=owned_pgid is not None,
                    )
                    if not retained_in_reaper:
                        _record_stage_error(
                            stage_errors,
                            "registry",
                            RuntimeError(
                                "reaper retention failed after anchor close error"
                            ),
                        )
                except BaseException as retain_exc:
                    _record_stage_error(stage_errors, "registry", retain_exc)
                    cleanup_exception = cleanup_exception or retain_exc
            completed_without_retention = False
        if (
            reaper_slot is not None
            and completed_without_retention
            and anchor_close_ok
        ):
            try:
                _REAPER.sync_slot_completion(
                    reaper_slot,
                    wait_invoked=proc.returncode is not None,
                    anchor_closed=True,
                )
            except BaseException as exc:
                _record_stage_error(stage_errors, "registry", exc)
                cleanup_exception = cleanup_exception or exc

    if completed_without_retention and reaper_slot is not None:
        try:
            _REAPER.try_finalize(
                proc,
                owned_pgid=owned_pgid,
                slot=reaper_slot,
                monotonic_now=monotonic_now,
            )
        except BaseException as exc:
            _record_stage_error(stage_errors, "registry", exc)
            cleanup_exception = cleanup_exception or exc

    return _CleanupOutcome(
        stdout_closed=stdout_closed,
        stderr_closed=stderr_closed,
        reaped=reaped,
        retained_in_reaper=retained_in_reaper,
        signal_action=signal_action,
        owned_process_group_gone=owned_group_gone,
        group_probe_status=group_probe_status,
        returncode=returncode,
        stage_errors=stage_errors,
        cleanup_exception=cleanup_exception,
    )


def _read_one_chunk(stream: object) -> tuple[StreamReadStatus, bytes, OSError | None]:
    try:
        piece = stream.read(READ_CHUNK_BYTES)  # type: ignore[union-attr]
    except BlockingIOError:
        return StreamReadStatus.EAGAIN, b"", None
    except OSError as exc:
        if exc.errno in (errno.EAGAIN, errno.EWOULDBLOCK):
            return StreamReadStatus.EAGAIN, b"", None
        return StreamReadStatus.ERROR, b"", exc
    if piece is None:
        return StreamReadStatus.EAGAIN, b"", None
    if piece == b"":
        return StreamReadStatus.EOF, b"", None
    return StreamReadStatus.DATA, piece, None


def _append_captured_piece(
    label: str,
    piece: bytes,
    *,
    stdout_chunks: list[bytes],
    stderr_chunks: list[bytes],
    stdout_bytes: int,
    stderr_bytes: int,
    max_capture_bytes: int,
) -> tuple[int, int, bool]:
    if label == "stdout":
        current = stdout_bytes
        chunks = stdout_chunks
    else:
        current = stderr_bytes
        chunks = stderr_chunks
    if current + len(piece) > max_capture_bytes:
        allowed = max(0, max_capture_bytes - current)
        if allowed:
            chunks.append(piece[:allowed])
            current += allowed
        if label == "stdout":
            return current, stderr_bytes, True
        return stdout_bytes, current, True
    chunks.append(piece)
    current += len(piece)
    if label == "stdout":
        return current, stderr_bytes, False
    return stdout_bytes, current, False


def _bounded_communicate(
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    anchor: _DarwinProcessExitAnchor,
    work_deadline_monotonic: float,
    max_capture_bytes: int,
    combined_stream_capture: bool = False,
    monotonic_now: Callable[[], float] = time.monotonic,
    sleeper: Callable[[float], None] = time.sleep,
) -> tuple[bytes | None, bytes | None, bool, bool, bool, bool, bool]:
    """Read stdout/stderr until exit anchor, work deadline, or overflow."""
    stdout_chunks: list[bytes] = []
    stderr_chunks: list[bytes] = []
    stdout_bytes = 0
    stderr_bytes = 0
    combined_bytes = 0
    timed_out = False
    overflow = False
    stdout_eof = proc.stdout is None
    stderr_eof = proc.stderr is None
    leader_exit_observed = False

    open_streams: list[object] = []
    selector = selectors.DefaultSelector()
    try:
        if proc.stdout is not None and proc.stdout.fileno() >= 0:
            _set_nonblocking(proc.stdout.fileno())
            selector.register(proc.stdout, selectors.EVENT_READ, "stdout")
            open_streams.append(proc.stdout)
        if proc.stderr is not None and proc.stderr.fileno() >= 0:
            _set_nonblocking(proc.stderr.fileno())
            selector.register(proc.stderr, selectors.EVENT_READ, "stderr")
            open_streams.append(proc.stderr)

        def stream_label(stream: object) -> str:
            return "stdout" if stream is proc.stdout else "stderr"

        def mark_eof(stream: object) -> None:
            nonlocal stdout_eof, stderr_eof
            if stream is proc.stdout:
                stdout_eof = True
            else:
                stderr_eof = True
            try:
                selector.unregister(stream)
            except KeyError:
                pass
            if stream in open_streams:
                open_streams.remove(stream)

        def handle_read(stream: object) -> OSError | None:
            nonlocal stdout_bytes, stderr_bytes, overflow, combined_bytes
            if overflow:
                return None
            label = stream_label(stream)
            status, piece, err = _read_one_chunk(stream)
            if status is StreamReadStatus.EAGAIN:
                return None
            if status is StreamReadStatus.EOF:
                mark_eof(stream)
                return None
            if status is StreamReadStatus.ERROR:
                return err or OSError("stream read error")
            if combined_stream_capture:
                if combined_bytes + len(piece) > max_capture_bytes:
                    allowed = max(0, max_capture_bytes - combined_bytes)
                    if allowed:
                        piece = piece[:allowed]
                        combined_bytes += allowed
                    overflow = True
                    if label == "stdout":
                        stdout_chunks.append(piece)
                    else:
                        stderr_chunks.append(piece)
                    return None
                combined_bytes += len(piece)
                if label == "stdout":
                    stdout_chunks.append(piece)
                    stdout_bytes += len(piece)
                else:
                    stderr_chunks.append(piece)
                    stderr_bytes += len(piece)
                return None
            stdout_bytes, stderr_bytes, overflow = _append_captured_piece(
                label,
                piece,
                stdout_chunks=stdout_chunks,
                stderr_chunks=stderr_chunks,
                stdout_bytes=stdout_bytes,
                stderr_bytes=stderr_bytes,
                max_capture_bytes=max_capture_bytes,
            )
            return None

        while True:
            now = monotonic_now()
            if now >= work_deadline_monotonic:
                timed_out = True
                break
            if overflow:
                break

            if anchor.poll_leader_exit():
                leader_exit_observed = True

            if _observe_communication_complete(
                stdout_eof=stdout_eof,
                stderr_eof=stderr_eof,
                leader_exit_observed=leader_exit_observed,
                owned_pgid=owned_pgid,
            ):
                break

            remaining = work_deadline_monotonic - now
            if remaining <= 0:
                timed_out = True
                break

            timeout = min(remaining, 0.05) if _uses_real_monotonic(monotonic_now) else 0.0
            progressed = False
            if open_streams:
                events = selector.select(timeout=timeout)
                for key, _mask in events:
                    read_err = handle_read(key.fileobj)
                    if read_err is not None:
                        raise read_err
                    progressed = True
                    if overflow or monotonic_now() >= work_deadline_monotonic:
                        break
            elif timeout > 0:
                sleeper(timeout)
                progressed = True
            if not progressed and not _uses_real_monotonic(monotonic_now):
                timed_out = True
                break
    finally:
        selector.close()

    stdout = b"".join(stdout_chunks) if stdout_chunks else b""
    stderr = b"".join(stderr_chunks) if stderr_chunks else b""
    return (
        stdout or None,
        stderr or None,
        timed_out,
        overflow,
        stdout_eof,
        stderr_eof,
        leader_exit_observed,
    )


def _attach_executor_result(exc: BaseException, result: BoundedSubprocessResult) -> None:
    setattr(exc, "executor_result", result)


def _raise_from_cleanup(
    *,
    original: BaseException | None,
    synthesized: BaseException,
    result: BoundedSubprocessResult,
) -> None:
    """Re-raise the exact original when present; synthesize only when original is None."""
    _attach_executor_result(synthesized, result)
    if original is not None:
        _attach_executor_result(original, result)
        raise original
    raise synthesized


def _copy_executor_result(source: BaseException, target: BaseException) -> None:
    result = getattr(source, "executor_result", None)
    if isinstance(result, BoundedSubprocessResult):
        _attach_executor_result(target, result)


def _make_executor_result(
    *,
    cmd: Sequence[str],
    returncode: int | None,
    stdout_raw: bytes | None,
    stderr_raw: bytes | None,
    hard_deadline_monotonic: float,
    work_deadline_monotonic: float,
    child_pid: int | None,
    owned_pgid: int | None,
    signal_action: str | None,
    owned_process_group_gone: bool | None,
    group_probe_status: str | None,
    stdout_closed: bool,
    stderr_closed: bool,
    reaped: bool,
    retained_in_reaper: bool = False,
    timeout: bool = False,
    overflow: bool = False,
    stop_reason: str | None = None,
    original_exception: BaseException | None = None,
    cleanup_exception: BaseException | None = None,
    cleanup_stage_errors: list[dict[str, str]] | None = None,
) -> BoundedSubprocessResult:
    orig_type, orig_msg = _exception_fields(original_exception)
    cleanup_type, cleanup_msg = _exception_fields(cleanup_exception)
    return BoundedSubprocessResult(
        args=list(cmd),
        returncode=returncode,
        stdout=stdout_raw,
        stderr=stderr_raw,
        timeout=timeout,
        overflow=overflow,
        stop_reason=stop_reason,
        child_pid=child_pid,
        owned_pgid=owned_pgid,
        signal_action=signal_action,
        owned_process_group_gone=owned_process_group_gone,
        group_probe_status=group_probe_status,
        stdout_pipe_closed=stdout_closed,
        stderr_pipe_closed=stderr_closed,
        reaped=reaped,
        retained_in_reaper=retained_in_reaper,
        deadline_monotonic=hard_deadline_monotonic,
        work_deadline_monotonic=work_deadline_monotonic,
        hard_deadline_monotonic=hard_deadline_monotonic,
        original_exception_type=orig_type,
        original_exception_message=orig_msg,
        cleanup_exception_type=cleanup_type,
        cleanup_exception_message=cleanup_msg,
        cleanup_stage_errors=list(cleanup_stage_errors or []),
    )


def _raise_executor_failure(
    cmd: Sequence[str],
    *,
    message: str,
    result: BoundedSubprocessResult,
    from_exc: BaseException | None = None,
) -> None:
    exc = subprocess.SubprocessError(message)
    _attach_executor_result(exc, result)
    if from_exc is not None:
        raise exc from from_exc
    raise exc


def run_bounded_subprocess(
    cmd: Sequence[str],
    *,
    hard_deadline_monotonic: float,
    cleanup_reserve_seconds: float = DEFAULT_SUBPROCESS_CLEANUP_RESERVE_SECONDS,
    env: Optional[Mapping[str, str]] = None,
    capture_output: bool = True,
    text: bool = True,
    max_capture_bytes: int = DEFAULT_SUBPROCESS_CAPTURE_BYTES,
    combined_stream_capture: bool = False,
    monotonic_now: Callable[[], float] = time.monotonic,
    sleeper: Callable[[float], None] | None = None,
) -> BoundedSubprocessResult:
    """Popen/selectors/killpg/reap bounded executor; absolute hard deadline only."""
    work_deadline_monotonic = hard_deadline_monotonic - cleanup_reserve_seconds
    sleep_fn = _resolve_sleeper(monotonic_now, sleeper)
    if monotonic_now() >= work_deadline_monotonic:
        exc = subprocess.TimeoutExpired(list(cmd), None)
        _attach_executor_result(
            exc,
            _make_executor_result(
                cmd=cmd,
                returncode=None,
                stdout_raw=None,
                stderr_raw=None,
                hard_deadline_monotonic=hard_deadline_monotonic,
                work_deadline_monotonic=work_deadline_monotonic,
                child_pid=None,
                owned_pgid=None,
                signal_action=None,
                owned_process_group_gone=None,
                group_probe_status=None,
                stdout_closed=True,
                stderr_closed=True,
                reaped=True,
                timeout=True,
                stop_reason="deadline_exceeded_before_launch",
            ),
        )
        raise exc

    proc: subprocess.Popen[bytes] | None = None
    anchor: _DarwinProcessExitAnchor | None = None
    reaper_slot: _ReaperSlot | None = None
    timed_out = False
    overflow = False
    stop_reason: str | None = None
    child_pid: int | None = None
    owned_pgid: int | None = None
    signal_action: str | None = None
    owned_process_group_gone: bool | None = None
    group_probe_status: str | None = None
    stdout_closed = False
    stderr_closed = False
    reaped = False
    retained_in_reaper = False
    prelaunch_complete = False
    stdout_raw: bytes | None = None
    stderr_raw: bytes | None = None
    returncode: int | None = None
    stdout_eof = not capture_output
    stderr_eof = not capture_output
    leader_exit_observed = False
    original_exception: BaseException | None = None
    cleanup_exception: BaseException | None = None
    cleanup_stage_errors: list[dict[str, str]] = []
    cleanup_ran = False

    def apply_cleanup(
        *,
        abnormal: bool,
        returncode_hint: int | None = None,
        original: BaseException | None = None,
    ) -> BoundedSubprocessResult:
        nonlocal stdout_closed, stderr_closed, reaped, signal_action, returncode
        nonlocal owned_process_group_gone, group_probe_status, retained_in_reaper
        nonlocal cleanup_exception, cleanup_ran, cleanup_stage_errors, anchor
        assert proc is not None
        cleanup_ran = True
        outcome = _run_owned_cleanup(
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            hard_deadline_monotonic=hard_deadline_monotonic,
            monotonic_now=monotonic_now,
            sleeper=sleep_fn,
            abnormal=abnormal,
            leader_exit_observed=leader_exit_observed,
            reaper_slot=reaper_slot,
        )
        anchor = None
        stdout_closed = outcome.stdout_closed
        stderr_closed = outcome.stderr_closed
        reaped = outcome.reaped
        retained_in_reaper = outcome.retained_in_reaper
        signal_action = outcome.signal_action
        owned_process_group_gone = outcome.owned_process_group_gone
        group_probe_status = outcome.group_probe_status
        cleanup_exception = outcome.cleanup_exception
        cleanup_stage_errors = list(outcome.stage_errors)
        if original is not None:
            extra = getattr(original, _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR, None)
            if extra:
                cleanup_stage_errors.extend(extra)
        if returncode_hint is None:
            returncode = (
                outcome.returncode if outcome.returncode is not None else proc.returncode
            )
        else:
            returncode = returncode_hint
        result = _make_executor_result(
            cmd=cmd,
            returncode=returncode,
            stdout_raw=stdout_raw,
            stderr_raw=stderr_raw,
            hard_deadline_monotonic=hard_deadline_monotonic,
            work_deadline_monotonic=work_deadline_monotonic,
            child_pid=child_pid,
            owned_pgid=owned_pgid,
            signal_action=signal_action,
            owned_process_group_gone=owned_process_group_gone,
            group_probe_status=group_probe_status,
            stdout_closed=stdout_closed,
            stderr_closed=stderr_closed,
            reaped=reaped,
            retained_in_reaper=retained_in_reaper,
            timeout=timed_out,
            overflow=overflow,
            stop_reason=stop_reason,
            original_exception=original,
            cleanup_exception=cleanup_exception,
            cleanup_stage_errors=cleanup_stage_errors,
        )
        if timed_out and owned_pgid is not None and owned_process_group_gone is not True:
            result.stop_reason = stop_reason or "timeout_group_not_gone"
            _raise_from_cleanup(
                original=original,
                synthesized=subprocess.TimeoutExpired(list(cmd), None),
                result=result,
            )
        if not reaped:
            stop_reason_local = stop_reason or "child_not_reaped"
            result.stop_reason = stop_reason_local
            _raise_from_cleanup(
                original=original,
                synthesized=subprocess.SubprocessError(
                    "executor cleanup failed to reap direct child"
                ),
                result=result,
            )
        if owned_process_group_gone is not True and owned_pgid is not None:
            stop_reason_local = stop_reason or "owned_process_group_not_gone"
            result.stop_reason = stop_reason_local
            if timed_out:
                synthesized: BaseException = subprocess.TimeoutExpired(list(cmd), None)
            else:
                synthesized = subprocess.SubprocessError(
                    "owned process group not proven gone after cleanup"
                )
            _raise_from_cleanup(
                original=original,
                synthesized=synthesized,
                result=result,
            )
        return result

    try:
        reaper_slot = _REAPER.reserve_slot(
            admission_deadline_monotonic=work_deadline_monotonic,
            monotonic_now=monotonic_now,
        )
        try:
            proc = _REAPER.launch_on_reserved_slot(
                reaper_slot,
                list(cmd),
                stdout=subprocess.PIPE if capture_output else None,
                stderr=subprocess.PIPE if capture_output else None,
                env=dict(env) if env is not None else None,
                text=False,
                start_new_session=True,
                monotonic_now=monotonic_now,
            )
            child_pid = proc.pid
            owned_pgid = _verify_owned_session(child_pid)
            # Construct via class so Slice1 executor harnesses can mock
            # `_DarwinProcessExitAnchor` at the production call site.
            try:
                anchor = _DarwinProcessExitAnchor(child_pid)
            except BaseException as anchor_exc:
                # Preserve Slice1 executor semantics: identity is enriched, stage
                # errors ride on the exception, and pending kqueue close is
                # best-effort here (lease path transfers pending explicitly).
                _REAPER.update_slot_identity_after_launch(
                    reaper_slot,
                    proc,
                    owned_pgid=owned_pgid,
                    identity_proven=True,
                )
                pending = getattr(anchor_exc, "_d9c_pending_kqueue_close", None)
                if pending is not None:
                    with suppress(BaseException):
                        pending.close()
                raise
            _REAPER.update_slot_identity_after_launch(
                reaper_slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=True,
            )
            prelaunch_complete = True
        except BaseException:
            if proc is None:
                _REAPER.release_slot(reaper_slot)
            raise
        (
            stdout_raw,
            stderr_raw,
            timed_out,
            overflow,
            stdout_eof,
            stderr_eof,
            leader_exit_observed,
        ) = _bounded_communicate(
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            work_deadline_monotonic=work_deadline_monotonic,
            max_capture_bytes=max_capture_bytes,
            combined_stream_capture=combined_stream_capture,
            monotonic_now=monotonic_now,
            sleeper=sleep_fn,
        )
        if overflow:
            stop_reason = "capture_overflow"
            result = apply_cleanup(abnormal=True)
            exc = BoundedSubprocessOverflow(cmd, max_capture_bytes)
            _attach_executor_result(exc, result)
            raise exc
        if timed_out:
            stop_reason = "timeout"
            result = apply_cleanup(abnormal=True)
            exc = subprocess.TimeoutExpired(list(cmd), None)
            _attach_executor_result(exc, result)
            raise exc
        if not anchor.poll_leader_exit():
            timed_out = True
            stop_reason = "timeout"
            result = apply_cleanup(abnormal=True)
            exc = subprocess.TimeoutExpired(list(cmd), None)
            _attach_executor_result(exc, result)
            raise exc
        if not stdout_eof or not stderr_eof:
            stop_reason = "pipes_not_eof"
            result = apply_cleanup(abnormal=True)
            _raise_executor_failure(
                cmd,
                message="executor pipes not at EOF after child exit",
                result=result,
            )
        if not _observe_communication_complete(
            stdout_eof=stdout_eof,
            stderr_eof=stderr_eof,
            leader_exit_observed=leader_exit_observed,
            owned_pgid=owned_pgid,
        ):
            timed_out = True
            stop_reason = "communication_incomplete"
            result = apply_cleanup(abnormal=True)
            exc = subprocess.TimeoutExpired(list(cmd), None)
            _attach_executor_result(exc, result)
            raise exc
        result = apply_cleanup(abnormal=False)
        returncode = result.returncode
        reaped = result.reaped
        retained_in_reaper = result.retained_in_reaper
        signal_action = result.signal_action
        owned_process_group_gone = result.owned_process_group_gone
        group_probe_status = result.group_probe_status
        stdout_closed = result.stdout_pipe_closed
        stderr_closed = result.stderr_pipe_closed
        cleanup_exception = (
            None
            if not result.cleanup_exception_type
            else RuntimeError(result.cleanup_exception_message or "")
        )
        if not stdout_closed or not stderr_closed:
            stop_reason = "pipes_not_closed"
            _raise_executor_failure(
                cmd,
                message="executor pipes not closed after successful completion",
                result=result,
            )
        stop_reason = None
    except (subprocess.TimeoutExpired, BoundedSubprocessOverflow):
        raise
    except BaseException as exc:
        stop_reason = stop_reason or "exception"
        if proc is not None and not cleanup_ran:
            result = apply_cleanup(abnormal=True, original=exc)
            _attach_executor_result(exc, result)
        raise exc
    finally:
        if anchor is not None:
            try:
                anchor.close()
            except BaseException:
                pass

    stdout: str | bytes | None = stdout_raw
    stderr: str | bytes | None = stderr_raw
    if text:
        stdout = (
            (stdout_raw or b"").decode("utf-8", errors="replace")
            if stdout_raw is not None
            else None
        )
        stderr = (
            (stderr_raw or b"").decode("utf-8", errors="replace")
            if stderr_raw is not None
            else None
        )

    return BoundedSubprocessResult(
        args=list(cmd),
        returncode=returncode,
        stdout=stdout,
        stderr=stderr,
        timeout=timed_out,
        overflow=overflow,
        stop_reason=stop_reason,
        child_pid=child_pid,
        owned_pgid=owned_pgid,
        signal_action=signal_action,
        owned_process_group_gone=owned_process_group_gone,
        group_probe_status=group_probe_status,
        stdout_pipe_closed=stdout_closed,
        stderr_pipe_closed=stderr_closed,
        reaped=reaped,
        retained_in_reaper=retained_in_reaper,
        deadline_monotonic=hard_deadline_monotonic,
        work_deadline_monotonic=work_deadline_monotonic,
        hard_deadline_monotonic=hard_deadline_monotonic,
        original_exception_type=_exception_fields(original_exception)[0],
        original_exception_message=_exception_fields(original_exception)[1],
        cleanup_exception_type=_exception_fields(cleanup_exception)[0],
        cleanup_exception_message=_exception_fields(cleanup_exception)[1],
        cleanup_stage_errors=list(cleanup_stage_errors),
    )


def _drain_reaper_registry(
    *,
    deadline_monotonic: float,
    monotonic_now: Callable[[], float],
) -> None:
    _REAPER._drain_once(
        work_deadline_monotonic=deadline_monotonic,
        monotonic_now=monotonic_now,
    )


def bounded_ps_output_for_deadline(
    output: str,
    *,
    parse_deadline_monotonic: float,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> str:
    class _ParseBudget:
        stopped_early = False
        stop_reason: str | None = None
        telemetry: dict[str, object] = {}

        def check_parse_budget(self, now: float | None = None) -> None:
            current = monotonic_now() if now is None else now
            if current >= parse_deadline_monotonic:
                self.stopped_early = True
                self.stop_reason = "parse_deadline_exceeded"
                raise ObserverBudgetExceeded("parse deadline exceeded")

        def stop(self, reason: str) -> None:
            self.stopped_early = True
            self.stop_reason = reason

    return bounded_ps_output(output, _ParseBudget(), monotonic_now=monotonic_now)


def run_ps_with_budget(
    args: Sequence[str],
    budget: ObserverCommandBudget,
    *,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> tuple[str | None, dict[str, object]]:
    now = monotonic_now()
    command_deadline = budget.command_deadline(now)
    telemetry: dict[str, object] = {
        "argv": list(args),
        "poll_deadline_monotonic": budget.deadline_monotonic,
        "command_deadline_monotonic": command_deadline,
        "deadline_monotonic": budget.deadline_monotonic,
    }
    if not budget.can_run_ps(now):
        reason = budget.stop_reason or "observer_ps_command_budget_exhausted"
        budget.stop(reason)
        telemetry["budget_stop"] = reason
        telemetry["stop_reason"] = reason
        budget.record_ps_command_result(telemetry)
        return None, telemetry
    if now >= budget.deadline_monotonic:
        budget.stop("observer_call_deadline_exceeded")
        telemetry["budget_stop"] = budget.stop_reason
        telemetry["stop_reason"] = budget.stop_reason
        budget.record_ps_command_result(telemetry)
        return None, telemetry
    budget.record_ps(argv=args)
    try:
        proc = run_bounded_subprocess(
            list(args),
            hard_deadline_monotonic=command_deadline,
            capture_output=True,
            text=True,
            max_capture_bytes=MAX_PS_OUTPUT_BYTES,
            monotonic_now=monotonic_now,
        )
    except subprocess.TimeoutExpired as exc:
        budget.stop("ps_command_timeout")
        telemetry["budget_stop"] = budget.stop_reason
        telemetry["stop_reason"] = "timeout"
        telemetry["timeout"] = True
        result = getattr(exc, "executor_result", None)
        if isinstance(result, BoundedSubprocessResult):
            telemetry.update(result.executor_telemetry())
        budget.record_ps_command_result(telemetry)
        return None, telemetry
    except BoundedSubprocessOverflow as exc:
        budget.stop("ps_output_capture_overflow")
        telemetry["budget_stop"] = budget.stop_reason
        telemetry["stop_reason"] = "capture_overflow"
        telemetry["overflow"] = True
        result = getattr(exc, "executor_result", None)
        if isinstance(result, BoundedSubprocessResult):
            telemetry.update(result.executor_telemetry())
        budget.record_ps_command_result(telemetry)
        return None, telemetry
    except (OSError, subprocess.SubprocessError) as exc:
        telemetry["error"] = str(exc)
        telemetry["stop_reason"] = "subprocess_error"
        result = getattr(exc, "executor_result", None)
        if isinstance(result, BoundedSubprocessResult):
            telemetry.update(result.executor_telemetry())
        budget.record_ps_command_result(telemetry)
        return None, telemetry
    telemetry.update(proc.executor_telemetry())
    if proc.returncode != 0:
        budget.record_ps_command_result(telemetry)
        return None, telemetry
    try:
        out = bounded_ps_output(proc.stdout or "", budget, monotonic_now=monotonic_now)
    except ObserverBudgetExceeded as exc:
        telemetry["budget_stop"] = budget.stop_reason or str(exc)
        telemetry["stop_reason"] = budget.stop_reason or str(exc)
        budget.record_ps_command_result(telemetry)
        return None, telemetry
    telemetry["stop_reason"] = None
    budget.record_ps_command_result(telemetry)
    return out, telemetry


def run_preflight_subprocess(
    cmd: Sequence[str],
    *,
    deadline: PreflightDeadline,
    env: Optional[Mapping[str, str]] = None,
    monotonic_now: Callable[[], float] = time.monotonic,
) -> BoundedSubprocessResult:
    if deadline is None or not isinstance(deadline, PreflightDeadline):
        raise TypeError("PreflightDeadline is required")
    if deadline.expired(monotonic_now()):
        raise PreflightDeadlineExceeded("preflight deadline exceeded before subprocess")
    env_mapping = dict(env) if env is not None else None
    is_ps = len(cmd) >= 1 and Path(str(cmd[0])).name == "ps"
    try:
        return run_bounded_subprocess(
            cmd,
            hard_deadline_monotonic=deadline.deadline_monotonic,
            env=env_mapping,
            capture_output=True,
            text=True,
            max_capture_bytes=MAX_PS_OUTPUT_BYTES if is_ps else DEFAULT_SUBPROCESS_CAPTURE_BYTES,
            combined_stream_capture=is_ps,
            monotonic_now=monotonic_now,
        )
    except subprocess.TimeoutExpired as exc:
        pde = PreflightDeadlineExceeded(
            f"preflight subprocess timeout: {list(cmd)!r}"
        )
        _copy_executor_result(exc, pde)
        raise pde from exc
    except BoundedSubprocessOverflow as exc:
        pde = PreflightDeadlineExceeded(
            f"preflight subprocess capture overflow: {list(cmd)!r}"
        )
        _copy_executor_result(exc, pde)
        raise pde from exc


# Public lifecycle primitives for OwnedProcessGroupLease (P0-02 slice).
verify_owned_session = _verify_owned_session
DarwinProcessExitAnchor = _DarwinProcessExitAnchor
PendingKqueueClose = _PendingKqueueClose
register_darwin_process_exit_anchor = register_darwin_process_exit_anchor
close_pending_kqueue_registration = close_pending_kqueue_registration
close_pending_kqueue_bounded = close_pending_kqueue_bounded


def transfer_pending_kqueue_to_reaper_slot(
    slot: _ReaperSlot,
    pending: _PendingKqueueClose,
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    identity_proven: bool,
) -> None:
    _REAPER.transfer_pending_kqueue_close(
        slot,
        pending,
        proc,
        owned_pgid=owned_pgid,
        identity_proven=identity_proven,
    )


def close_reaper_slot_pending_kqueue_until(
    slot: _ReaperSlot,
    *,
    deadline_monotonic: float,
    monotonic_now: Callable[[], float],
    sleeper: Callable[[float], None] | None = None,
) -> tuple[bool, list[dict[str, str]]]:
    return _REAPER.close_pending_kqueue_until(
        slot,
        deadline_monotonic=deadline_monotonic,
        monotonic_now=monotonic_now,
        sleeper=sleeper,
    )


probe_owned_process_group_gone = _owned_process_group_gone
observe_owned_process_group_gone_until = _observe_group_gone_until
record_stage_error = _record_stage_error
wait_proc_clamped = _wait_proc_clamped
uses_real_monotonic = _uses_real_monotonic
clamp_sleep = _clamp_sleep


def reserve_owned_client_reaper_slot(
    *,
    admission_deadline_monotonic: float,
    monotonic_now: Callable[[], float],
) -> _ReaperSlot:
    return _REAPER.reserve_slot(
        admission_deadline_monotonic=admission_deadline_monotonic,
        monotonic_now=monotonic_now,
    )


def release_owned_client_reaper_slot(slot: _ReaperSlot) -> bool:
    return _REAPER.release_slot(slot)


def enrich_owned_client_reaper_slot(
    slot: _ReaperSlot,
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    anchor: _DarwinProcessExitAnchor | None = None,
    identity_proven: bool = False,
) -> None:
    _REAPER.enrich_slot_after_launch(
        slot,
        proc,
        owned_pgid=owned_pgid,
        anchor=anchor,
        identity_proven=identity_proven,
    )


def update_owned_client_reaper_slot_identity(
    slot: _ReaperSlot,
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    anchor: _DarwinProcessExitAnchor | None = None,
    identity_proven: bool = False,
) -> None:
    _REAPER.update_slot_identity_after_launch(
        slot,
        proc,
        owned_pgid=owned_pgid,
        anchor=anchor,
        identity_proven=identity_proven,
    )


def retain_owned_client_in_reaper(
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    slot: _ReaperSlot,
    monotonic_now: Callable[[], float],
    anchor: _DarwinProcessExitAnchor | None = None,
    wait_invoked: bool = False,
    anchor_closed: bool = False,
    identity_proven: bool = False,
) -> bool:
    return _REAPER.retain_incomplete(
        proc,
        owned_pgid=owned_pgid,
        slot=slot,
        monotonic_now=monotonic_now,
        anchor=anchor,
        wait_invoked=wait_invoked,
        anchor_closed=anchor_closed,
        identity_proven=identity_proven,
    )


def finalize_owned_client_reaper(
    proc: subprocess.Popen[bytes],
    *,
    owned_pgid: int | None,
    slot: _ReaperSlot,
    monotonic_now: Callable[[], float],
) -> bool:
    return _REAPER.try_finalize(
        proc,
        owned_pgid=owned_pgid,
        slot=slot,
        monotonic_now=monotonic_now,
    )
