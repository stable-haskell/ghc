#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Narrow public facade over cleared owned-process lifecycle primitives."""
from __future__ import annotations

import os
import signal
import subprocess
from dataclasses import dataclass, field
from pathlib import Path
from typing import Callable, Mapping, Protocol, Sequence

from d9c_subprocess_budget import (
    attempt_owned_client_sole_wait,
    close_pending_kqueue_bounded,
    close_pending_kqueue_registration,
    close_owned_client_anchor_once,
    close_reaper_slot_pending_kqueue_until,
    complete_owned_client_lease_cleanup,
    DarwinProcessExitAnchor,
    OwnedClientCleanupIncomplete,
    observe_owned_process_group_gone_until,
    observe_term_grace_until,
    owned_client_slot_state_snapshot,
    owned_client_sole_wait_completed,
    PendingKqueueClose,
    probe_owned_process_group_gone,
    record_stage_error,
    register_darwin_process_exit_anchor,
    release_owned_client_killpg_claim,
    release_owned_client_reaper_slot,
    reserve_owned_client_reaper_slot,
    launch_owned_client_on_reserved_slot,
    retain_owned_client_in_reaper,
    transfer_pending_kqueue_to_reaper_slot,
    try_activate_owned_client_lease_cleanup,
    try_claim_owned_client_lease_killpg,
    verify_owned_session,
)
from d9c_subprocess_budget import (
    bind_proc_to_owned_client_reaper_slot as _bind_proc_to_owned_client_reaper_slot,
)
from d9c_subprocess_budget import (
    update_owned_client_reaper_slot_identity as _update_owned_client_reaper_slot_identity,
)
from d9c_subprocess_budget import (
    finalize_owned_client_reaper as _finalize_owned_client_reaper,
)
from d9c_daemon_disappearance import (
    BuilderIdentity,
    DaemonDisappearanceProof,
    builder_identity_from_mapping,
    default_identity_of,
    observe_pid_liveness,
    prove_recorded_external_builder_pids_gone,
)
from d9c_daemon_tree_disappearance import (
    prove_daemon_owned_process_tree_gone as prove_tree_pids_gone,
)
from d9c_supervision_timeline import D9cSupervisionTimeline


class SessionIdentityVerifier(Protocol):
    """Bounded owned-session check before nonzero killpg signaling."""

    def __call__(
        self,
        child_pid: int,
        deadline_monotonic: float,
    ) -> tuple[bool, str | None]:
        """Return (ok, detail). Fail closed on deadline exceed, error, or mismatch."""


def default_session_identity_verifier(
    child_pid: int,
    deadline_monotonic: float,
    *,
    monotonic_now: Callable[[], float],
) -> tuple[bool, str | None]:
    try:
        if monotonic_now() >= deadline_monotonic:
            return False, "session identity deadline exceeded"
    except BaseException as exc:
        return False, f"session identity clock failed: {exc}"
    try:
        verify_owned_session(child_pid)
    except (subprocess.SubprocessError, ProcessLookupError, OSError) as exc:
        return False, f"owned session verification failed: {exc}"
    except BaseException as exc:
        return False, f"owned session verification error: {exc}"
    return True, None


def _signal_killpg(owned_pgid: int, sig: signal.Signals) -> str | None:
    try:
        os.killpg(owned_pgid, sig)
    except ProcessLookupError:
        return None
    except PermissionError:
        return "permission_denied"
    except OSError:
        return "signal_error"
    if sig == signal.SIGTERM:
        return "killpg_sigterm"
    if sig == signal.SIGKILL:
        return "killpg_sigkill"
    return f"killpg_sig{int(sig)}"


def _attach_cleanup_telemetry(exc: BaseException, lease: OwnedProcessGroupLease) -> None:
    setattr(exc, "supervisor_cleanup_telemetry", lease.telemetry())


@dataclass
class OwnedProcessGroupLease:
    """Owned client session: unreaped direct child is the identity anchor until one wait."""

    proc: subprocess.Popen[bytes]
    owned_pgid: int | None
    anchor: DarwinProcessExitAnchor | None
    timeline: D9cSupervisionTimeline
    monotonic_now: Callable[[], float]
    sleeper: Callable[[float], None]
    session_identity_verifier: SessionIdentityVerifier
    reaper_slot: object | None = None
    identity_proven: bool = False
    cleanup_invoked: bool = False
    wait_count: int = 0
    signaled_before_wait: bool = False
    signal_actions: list[str] = field(default_factory=list)
    stage_errors: list[dict[str, str]] = field(default_factory=list)
    reaped: bool = False
    returncode: int | None = None
    owned_process_group_gone: bool | None = None
    group_probe_status: str | None = None
    client_cleanup: bool | None = None
    identity_status: str | None = None
    anchor_registered: bool = False
    anchor_closed: bool = False
    retained_in_reaper: bool = False
    original_exception: BaseException | None = None
    lease_owns_cleanup: bool = False
    pending_kqueue_close: PendingKqueueClose | None = None
    recorded_external_builder_pids: frozenset[int] = field(default_factory=frozenset)
    recorded_external_builder_identities: dict[int, BuilderIdentity] = field(
        default_factory=dict
    )
    daemon_builder_binding_state: str = "unbound"
    daemon_owned_builder_set_gone: bool | None = None
    daemon_owned_builder_set_status: str | None = None
    daemon_builder_pid_reuse_detected: bool = False
    recorded_observer_history_pids: frozenset[int] = field(default_factory=frozenset)
    recorded_daemon_owned_tree_pids: frozenset[int] = field(default_factory=frozenset)
    recorded_daemon_owned_tree_identities: dict[int, BuilderIdentity] = field(
        default_factory=dict
    )
    daemon_tree_binding_state: str = "unbound"
    daemon_owned_process_tree_gone: bool | None = None
    daemon_owned_process_tree_status: str | None = None
    daemon_tree_pid_reuse_detected: bool = False

    def _sync_cleanup_state_from_reaper_slot(self) -> None:
        if self.reaper_slot is None:
            return
        snapshot = owned_client_slot_state_snapshot(self.reaper_slot)
        if snapshot.get("wait_invoked"):
            self.wait_count = max(self.wait_count, 1)
            self.reaped = True
            returncode = snapshot.get("returncode")
            if isinstance(returncode, int):
                self.returncode = returncode
            elif self.proc.returncode is not None:
                self.returncode = self.proc.returncode
        if snapshot.get("anchor_closed"):
            self.anchor_closed = True

    @classmethod
    def launch(
        cls,
        argv: Sequence[str],
        cwd: Path,
        env: Mapping[str, str],
        stdout_f: object,
        stderr_f: object,
        *,
        timeline: D9cSupervisionTimeline,
        monotonic_now: Callable[[], float],
        sleeper: Callable[[float], None],
        admission_deadline_monotonic: float,
        on_child_started: Callable[[int], None] | None = None,
        session_identity_verifier: SessionIdentityVerifier | None = None,
    ) -> OwnedProcessGroupLease:
        """Reserve reaper admission, Popen, verify, anchor, callback — one ownership machine."""
        verifier = session_identity_verifier
        if verifier is None:
            verifier = lambda child_pid, deadline_monotonic: default_session_identity_verifier(
                child_pid,
                deadline_monotonic,
                monotonic_now=monotonic_now,
            )
        slot = reserve_owned_client_reaper_slot(
            admission_deadline_monotonic=admission_deadline_monotonic,
            monotonic_now=monotonic_now,
        )
        proc: subprocess.Popen[bytes] | None = None
        owned_pgid: int | None = None
        anchor: DarwinProcessExitAnchor | None = None
        lease: OwnedProcessGroupLease | None = None
        try:
            proc = launch_owned_client_on_reserved_slot(
                slot,
                list(argv),
                cwd=str(cwd),
                env=dict(env),
                stdout=stdout_f,  # type: ignore[arg-type]
                stderr=stderr_f,  # type: ignore[arg-type]
                start_new_session=True,
            )
            try:
                owned_pgid = verify_owned_session(proc.pid)
            except BaseException as exc:
                _update_owned_client_reaper_slot_identity(
                    slot,
                    proc,
                    owned_pgid=None,
                    identity_proven=False,
                )
                lease = cls._partial_lease(
                    proc=proc,
                    owned_pgid=None,
                    anchor=None,
                    timeline=timeline,
                    monotonic_now=monotonic_now,
                    sleeper=sleeper,
                    session_identity_verifier=verifier,
                    reaper_slot=slot,
                    identity_proven=False,
                )
                lease.original_exception = exc
                lease._run_cleanup_once(abnormal=True, entry_monotonic=monotonic_now())
                _attach_cleanup_telemetry(exc, lease)
                raise
            registration = register_darwin_process_exit_anchor(proc.pid)
            if registration.error is not None:
                _update_owned_client_reaper_slot_identity(
                    slot,
                    proc,
                    owned_pgid=owned_pgid,
                    identity_proven=True,
                )
                pending_on_lease: PendingKqueueClose | None = None
                if registration.pending_kqueue_close is not None:
                    transfer_pending_kqueue_to_reaper_slot(
                        slot,
                        registration.pending_kqueue_close,
                        proc,
                        owned_pgid=owned_pgid,
                        identity_proven=True,
                    )
                else:
                    pending_on_lease = None
                lease = cls._partial_lease(
                    proc=proc,
                    owned_pgid=owned_pgid,
                    anchor=None,
                    timeline=timeline,
                    monotonic_now=monotonic_now,
                    sleeper=sleeper,
                    session_identity_verifier=verifier,
                    reaper_slot=slot,
                    identity_proven=True,
                    pending_kqueue_close=pending_on_lease,
                )
                lease.original_exception = registration.error
                lease._run_cleanup_once(
                    abnormal=True, entry_monotonic=monotonic_now()
                )
                _attach_cleanup_telemetry(registration.error, lease)
                raise registration.error
            anchor = registration.anchor
            assert anchor is not None
            _update_owned_client_reaper_slot_identity(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=True,
            )
            lease = cls(
                proc=proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                timeline=timeline,
                monotonic_now=monotonic_now,
                sleeper=sleeper,
                session_identity_verifier=verifier,
                reaper_slot=slot,
                identity_proven=True,
                anchor_registered=True,
            )
            if on_child_started is not None:
                try:
                    on_child_started(proc.pid)
                except BaseException as exc:
                    lease.original_exception = exc
                    lease._run_cleanup_once(abnormal=True, entry_monotonic=monotonic_now())
                    _attach_cleanup_telemetry(exc, lease)
                    raise
            return lease
        except BaseException as launch_exc:
            if lease is not None:
                if lease.cleanup_invoked:
                    if not hasattr(launch_exc, "supervisor_cleanup_telemetry"):
                        _attach_cleanup_telemetry(launch_exc, lease)
                    raise launch_exc
                lease.original_exception = launch_exc
                lease._run_cleanup_once(abnormal=True, entry_monotonic=monotonic_now())
                _attach_cleanup_telemetry(launch_exc, lease)
                raise launch_exc
            if proc is not None:
                partial = cls._partial_lease(
                    proc=proc,
                    owned_pgid=owned_pgid,
                    anchor=anchor,
                    timeline=timeline,
                    monotonic_now=monotonic_now,
                    sleeper=sleeper,
                    session_identity_verifier=verifier,
                    reaper_slot=slot,
                    identity_proven=owned_pgid is not None and anchor is not None,
                )
                partial.original_exception = launch_exc
                partial._run_cleanup_once(abnormal=True, entry_monotonic=monotonic_now())
                _attach_cleanup_telemetry(launch_exc, partial)
                raise launch_exc
            release_owned_client_reaper_slot(slot)
            raise launch_exc

    @classmethod
    def _partial_lease(
        cls,
        *,
        proc: subprocess.Popen[bytes],
        owned_pgid: int | None,
        anchor: DarwinProcessExitAnchor | None,
        timeline: D9cSupervisionTimeline,
        monotonic_now: Callable[[], float],
        sleeper: Callable[[float], None],
        session_identity_verifier: SessionIdentityVerifier,
        reaper_slot: object,
        identity_proven: bool,
        pending_kqueue_close: PendingKqueueClose | None = None,
    ) -> OwnedProcessGroupLease:
        _update_owned_client_reaper_slot_identity(
            reaper_slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=identity_proven,
        )
        return cls(
            proc=proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            timeline=timeline,
            monotonic_now=monotonic_now,
            sleeper=sleeper,
            session_identity_verifier=session_identity_verifier,
            reaper_slot=reaper_slot,
            identity_proven=identity_proven,
            anchor_registered=anchor is not None,
            pending_kqueue_close=pending_kqueue_close,
        )

    @classmethod
    def register(
        cls,
        proc: subprocess.Popen[bytes],
        *,
        t0: float,
        monotonic_now: Callable[[], float],
        sleeper: Callable[[float], None],
        session_identity_verifier: SessionIdentityVerifier | None = None,
        timeline: D9cSupervisionTimeline | None = None,
        reaper_slot: object | None = None,
    ) -> OwnedProcessGroupLease:
        owned_pgid = verify_owned_session(proc.pid)
        anchor = DarwinProcessExitAnchor(proc.pid)
        verifier = session_identity_verifier
        if verifier is None:
            verifier = lambda child_pid, deadline_monotonic: default_session_identity_verifier(
                child_pid,
                deadline_monotonic,
                monotonic_now=monotonic_now,
            )
        if timeline is None:
            timeline = D9cSupervisionTimeline.from_t0(t0)
        if reaper_slot is not None:
            if getattr(reaper_slot, "proc", None) is None:
                _bind_proc_to_owned_client_reaper_slot(reaper_slot, proc)
            _update_owned_client_reaper_slot_identity(
                reaper_slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=True,
            )
        return cls(
            proc=proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            timeline=timeline,
            monotonic_now=monotonic_now,
            sleeper=sleeper,
            session_identity_verifier=verifier,
            reaper_slot=reaper_slot,
            identity_proven=True,
            anchor_registered=True,
        )

    def _child_unreaped(self) -> bool:
        return not self.reaped

    def _sync_reaped_from_slot(self) -> None:
        if self.reaper_slot is None or self.reaped:
            return
        if owned_client_sole_wait_completed(self.reaper_slot) and self.proc.returncode is not None:
            self.wait_count = max(self.wait_count, 1)
            self.returncode = self.proc.returncode
            self.reaped = True

    def poll_leader_exit(self) -> bool:
        if self.anchor is None:
            record_stage_error(
                self.stage_errors,
                "anchor_poll",
                RuntimeError("leader exit poll requires kqueue anchor"),
            )
            return False
        try:
            return self.anchor.poll_leader_exit()
        except BaseException as exc:
            record_stage_error(self.stage_errors, "anchor_poll", exc)
            return False

    def _session_identity_ok(self, deadline_monotonic: float) -> bool:
        if not self.identity_proven or self.owned_pgid is None:
            self.identity_status = "session identity not proven"
            return False
        try:
            if self.monotonic_now() >= deadline_monotonic:
                self.identity_status = "session identity deadline exceeded"
                return False
        except BaseException as exc:
            record_stage_error(self.stage_errors, "identity_clock", exc)
            self.identity_status = "session identity clock failed"
            return False
        if self.poll_leader_exit():
            self.identity_status = None
            return True
        try:
            ok, detail = self.session_identity_verifier(self.proc.pid, deadline_monotonic)
        except BaseException as exc:
            record_stage_error(self.stage_errors, "identity_verifier", exc)
            self.identity_status = f"session identity verifier failed: {exc}"
            return False
        if not ok:
            self.identity_status = detail
            return False
        self.identity_status = None
        return True

    def _probe_group_gone(self, stage: str) -> tuple[bool | None, str | None]:
        if self.owned_pgid is None:
            return None, "no_owned_pgid"
        try:
            return probe_owned_process_group_gone(self.owned_pgid)
        except BaseException as exc:
            record_stage_error(self.stage_errors, stage, exc)
            return None, "probe_error"

    def signal_term_if_needed(
        self,
        *,
        entry_monotonic: float,
        deadline_monotonic: float,
        force: bool = False,
    ) -> bool:
        if not self._child_unreaped() or self.signaled_before_wait:
            return False
        try:
            if self.monotonic_now() >= deadline_monotonic:
                record_stage_error(
                    self.stage_errors,
                    "term_deadline",
                    TimeoutError("cleanup deadline exceeded before killpg SIGTERM"),
                )
                return False
        except BaseException as exc:
            record_stage_error(self.stage_errors, "term_deadline_clock", exc)
            return False
        if not force and self.reaper_slot is None:
            gone, _status = self._probe_group_gone("group_probe_pre_term")
            if gone is True:
                return False
        try:
            if self.monotonic_now() >= self.timeline.term_deadline_for_entry(entry_monotonic):
                record_stage_error(
                    self.stage_errors,
                    "term_deadline",
                    TimeoutError("term deadline exceeded before killpg SIGTERM"),
                )
                return False
        except BaseException as exc:
            record_stage_error(self.stage_errors, "term_deadline_clock", exc)
            return False
        if not self.identity_proven:
            return False
        if not self._session_identity_ok(deadline_monotonic):
            return False
        if self.owned_pgid is None:
            return False
        action: str | None = None
        if self.reaper_slot is not None:
            claim_token = try_claim_owned_client_lease_killpg(self.reaper_slot)
            if claim_token is None:
                return False
            try:
                if not force:
                    gone, _status = self._probe_group_gone("group_probe_pre_term")
                    if gone is True:
                        return False
                action = _signal_killpg(self.owned_pgid, signal.SIGTERM)
            except BaseException as exc:
                record_stage_error(self.stage_errors, "term_signal", exc)
                return False
            finally:
                release_owned_client_killpg_claim(
                    self.reaper_slot, owner="lease", token=claim_token
                )
        else:
            try:
                action = _signal_killpg(self.owned_pgid, signal.SIGTERM)
            except BaseException as exc:
                record_stage_error(self.stage_errors, "term_signal", exc)
                return False
        if action == "killpg_sigterm":
            self.signal_actions.append(action)
            self.signaled_before_wait = True
        elif action == "permission_denied":
            record_stage_error(
                self.stage_errors,
                "term_signal",
                PermissionError("killpg SIGTERM permission denied"),
            )
        elif action == "signal_error":
            record_stage_error(
                self.stage_errors,
                "term_signal",
                OSError("killpg SIGTERM failed"),
            )
        return action == "killpg_sigterm"

    def signal_kill_if_needed(
        self,
        *,
        entry_monotonic: float,
        deadline_monotonic: float,
        force: bool = False,
    ) -> bool:
        if not self._child_unreaped():
            return False
        if self.wait_count > 0 or self.reaped:
            return False
        try:
            if self.monotonic_now() >= deadline_monotonic:
                record_stage_error(
                    self.stage_errors,
                    "kill_deadline",
                    TimeoutError("cleanup deadline exceeded before killpg SIGKILL"),
                )
                return False
            if self.monotonic_now() >= self.timeline.client_cleanup_deadline_for_entry(
                entry_monotonic
            ):
                record_stage_error(
                    self.stage_errors,
                    "kill_deadline",
                    TimeoutError("kill deadline exceeded before killpg SIGKILL"),
                )
                return False
        except BaseException as exc:
            record_stage_error(self.stage_errors, "kill_deadline_clock", exc)
            return False
        if not force and self.reaper_slot is None:
            gone, _status = self._probe_group_gone("group_probe_pre_kill")
            if gone is True:
                return False
        term_already_sent = (
            self.signaled_before_wait and "killpg_sigterm" in self.signal_actions
        )
        if not self.identity_proven:
            return False
        if not self._session_identity_ok(deadline_monotonic):
            return False
        if self.owned_pgid is None:
            return False
        action: str | None = None
        if self.reaper_slot is not None:
            claim_token = try_claim_owned_client_lease_killpg(self.reaper_slot)
            if claim_token is None:
                return False
            try:
                if not force:
                    gone, _status = self._probe_group_gone("group_probe_pre_kill")
                    if gone is True:
                        return False
                action = _signal_killpg(self.owned_pgid, signal.SIGKILL)
            except BaseException as exc:
                record_stage_error(self.stage_errors, "kill_signal", exc)
                return False
            finally:
                release_owned_client_killpg_claim(
                    self.reaper_slot, owner="lease", token=claim_token
                )
        else:
            try:
                action = _signal_killpg(self.owned_pgid, signal.SIGKILL)
            except BaseException as exc:
                record_stage_error(self.stage_errors, "kill_signal", exc)
                return False
        if action == "killpg_sigkill":
            self.signal_actions.append(action)
            self.signaled_before_wait = True
        elif action == "permission_denied":
            record_stage_error(
                self.stage_errors,
                "kill_signal",
                PermissionError("killpg SIGKILL permission denied"),
            )
        elif action == "signal_error":
            record_stage_error(
                self.stage_errors,
                "kill_signal",
                OSError("killpg SIGKILL failed"),
            )
        return action == "killpg_sigkill"

    def wait_once(self, *, deadline_monotonic: float) -> None:
        if self.wait_count > 0:
            raise RuntimeError("OwnedProcessGroupLease allows exactly one Popen.wait")
        if self.reaped:
            return
        if self.reaper_slot is None:
            record_stage_error(
                self.stage_errors,
                "wait",
                RuntimeError("sole wait requires reaper slot"),
            )
            return
        leader_exited = False
        if self.anchor is not None:
            try:
                while self.monotonic_now() < deadline_monotonic:
                    if self.poll_leader_exit():
                        leader_exited = True
                        break
                    remaining = deadline_monotonic - self.monotonic_now()
                    if remaining <= 0:
                        break
                    self.sleeper(min(0.05, remaining))
            except BaseException as exc:
                record_stage_error(self.stage_errors, "wait_poll", exc)
            leader_exited = leader_exited or self.poll_leader_exit()
        if not leader_exited:
            gone, status = self._probe_group_gone("group_probe_pre_wait")
            if self.anchor is None and self.identity_proven and (
                gone is True
                or (self.signaled_before_wait and status == "permission_denied")
            ):
                leader_exited = True
            else:
                record_stage_error(
                    self.stage_errors,
                    "wait",
                    TimeoutError("leader exit not observed before sole wait"),
                )
                return
        try:
            returncode = attempt_owned_client_sole_wait(
                self.reaper_slot,
                self.proc,
                deadline_monotonic=deadline_monotonic,
                monotonic_now=self.monotonic_now,
            )
        except subprocess.TimeoutExpired as exc:
            record_stage_error(self.stage_errors, "wait", exc)
            return
        except BaseException as exc:
            record_stage_error(self.stage_errors, "wait", exc)
            return
        if returncode is None and not owned_client_sole_wait_completed(self.reaper_slot):
            while self.monotonic_now() < deadline_monotonic:
                if owned_client_sole_wait_completed(self.reaper_slot):
                    break
                remaining = deadline_monotonic - self.monotonic_now()
                if remaining <= 0:
                    break
                self.sleeper(min(0.05, remaining))
        if returncode is not None:
            self.wait_count = 1
            self.returncode = returncode
            self.reaped = True
            return
        self._sync_reaped_from_slot()

    def record_external_builders_from_cancel_plan(
        self,
        cancel_plan: Mapping[str, object] | None,
        *,
        identity_priors: Mapping[int, BuilderIdentity] | None = None,
    ) -> None:
        """Bind cancel-plan identity∪history proof set + immutable priors for P0-03."""
        if cancel_plan is None or cancel_plan.get("plan_bound") is not True:
            self.daemon_builder_binding_state = "unbound"
            self.recorded_external_builder_pids = frozenset()
            self.recorded_external_builder_identities = {}
            self.recorded_observer_history_pids = frozenset()
            return

        def _parse_pid_set(raw: object) -> set[int]:
            out: set[int] = set()
            if isinstance(raw, (list, tuple, set, frozenset)):
                for item in raw:
                    try:
                        out.add(int(item))
                    except (TypeError, ValueError):
                        continue
            return out

        identity_pids = _parse_pid_set(cancel_plan.get("external_pids", ()))
        # Also accept explicit recorded-identity field when present.
        identity_pids |= _parse_pid_set(
            cancel_plan.get("external_pids_recorded_identities", ())
        )
        history_pids = _parse_pid_set(
            cancel_plan.get("external_pids_observer_history_union", ())
        )
        # Proof set = immutable union of bound identities and polling history.
        pids = identity_pids | history_pids

        priors: dict[int, BuilderIdentity] = {}
        if identity_priors is not None:
            priors.update(identity_priors)
        raw_priors = cancel_plan.get("external_identity_priors", {})
        if isinstance(raw_priors, Mapping):
            for key, value in raw_priors.items():
                try:
                    pid = int(key)
                except (TypeError, ValueError):
                    continue
                if not isinstance(value, Mapping):
                    continue
                identity = builder_identity_from_mapping(value)
                if identity is not None:
                    priors[pid] = identity

        self.recorded_external_builder_pids = frozenset(pids)
        self.recorded_observer_history_pids = frozenset(history_pids)
        self.recorded_external_builder_identities = priors
        if not pids:
            self.daemon_builder_binding_state = "empty"
        else:
            self.daemon_builder_binding_state = "bound"

    def prove_daemon_owned_builder_set_gone(
        self,
        *,
        pid_liveness: Callable[[int], object] | None = None,
        identity_of: Callable[[int], BuilderIdentity | None] | None = None,
    ) -> DaemonDisappearanceProof:
        """Prove recorded daemon-owned builder-set PIDs are verified absent.

        Claims only recorded daemon-owned builder-set disappearance — not full
        daemon-tree disappearance (operator P0-03 remains open).
        """
        from d9c_daemon_disappearance import PidLiveness

        plan_bound = self.daemon_builder_binding_state != "unbound"
        liveness_fn = pid_liveness or observe_pid_liveness

        def _as_liveness(pid: int) -> PidLiveness:
            raw = liveness_fn(pid)
            if isinstance(raw, PidLiveness):
                return raw
            return PidLiveness.UNVERIFIABLE

        proof = prove_recorded_external_builder_pids_gone(
            self.recorded_external_builder_pids,
            identity_priors=self.recorded_external_builder_identities,
            pid_liveness=_as_liveness,
            identity_of=identity_of or default_identity_of,
            plan_bound=plan_bound,
            observer_history_pids=self.recorded_observer_history_pids,
        )
        self.daemon_owned_builder_set_gone = proof.gone
        self.daemon_owned_builder_set_status = proof.status
        self.daemon_builder_pid_reuse_detected = proof.pid_reuse_detected
        return proof

    def record_daemon_tree_from_binding(
        self,
        binding: Mapping[str, object] | None,
        *,
        identity_priors: Mapping[int, BuilderIdentity] | None = None,
    ) -> None:
        """Bind full daemon-owned process-tree proof set + immutable priors.

        Distinct from recorded builder-set binding. Tree set includes associated
        daemon, descendants, and escaped/reparented daemon-owned history PIDs.
        """
        if binding is None or binding.get("plan_bound") is not True:
            self.daemon_tree_binding_state = "unbound"
            self.recorded_daemon_owned_tree_pids = frozenset()
            self.recorded_daemon_owned_tree_identities = {}
            return

        def _parse_pid_set(raw: object) -> set[int]:
            out: set[int] = set()
            if isinstance(raw, (list, tuple, set, frozenset)):
                for item in raw:
                    try:
                        out.add(int(item))
                    except (TypeError, ValueError):
                        continue
            return out

        pids = _parse_pid_set(binding.get("tree_pids", ()))
        priors: dict[int, BuilderIdentity] = {}
        if identity_priors is not None:
            priors.update(identity_priors)
        raw_priors = binding.get("tree_identity_priors", {})
        if isinstance(raw_priors, Mapping):
            for key, value in raw_priors.items():
                try:
                    pid = int(key)
                except (TypeError, ValueError):
                    continue
                if not isinstance(value, Mapping):
                    continue
                identity = builder_identity_from_mapping(value)
                if identity is not None:
                    priors[pid] = identity

        self.recorded_daemon_owned_tree_pids = frozenset(pids)
        self.recorded_daemon_owned_tree_identities = priors
        if not pids:
            self.daemon_tree_binding_state = "empty"
        else:
            self.daemon_tree_binding_state = "bound"

    def prove_daemon_owned_process_tree_gone(
        self,
        *,
        pid_liveness: Callable[[int], object] | None = None,
        identity_of: Callable[[int], BuilderIdentity | None] | None = None,
    ) -> DaemonDisappearanceProof:
        """Prove every recorded daemon-owned process-tree PID is verified absent.

        Does not claim Slice 3 builder-set equivalence; tree proof is a strict
        superset obligation covering daemon + descendants + escaped history.
        """
        from d9c_daemon_disappearance import PidLiveness

        plan_bound = self.daemon_tree_binding_state != "unbound"
        liveness_fn = pid_liveness or observe_pid_liveness

        def _as_liveness(pid: int) -> PidLiveness:
            raw = liveness_fn(pid)
            if isinstance(raw, PidLiveness):
                return raw
            return PidLiveness.UNVERIFIABLE

        proof = prove_tree_pids_gone(
            self.recorded_daemon_owned_tree_pids,
            identity_priors=self.recorded_daemon_owned_tree_identities,
            pid_liveness=_as_liveness,
            identity_of=identity_of or default_identity_of,
            plan_bound=plan_bound,
        )
        self.daemon_owned_process_tree_gone = proof.gone
        self.daemon_owned_process_tree_status = proof.status
        self.daemon_tree_pid_reuse_detected = proof.pid_reuse_detected
        return proof

    # Compatibility alias removed: callers must use prove_daemon_owned_builder_set_gone.
    def prove_owned_group_gone(
        self,
        *,
        sample_until_monotonic: float,
    ) -> None:
        if self.owned_pgid is None:
            self.owned_process_group_gone = None
            self.group_probe_status = "no_owned_pgid"
            return
        try:
            gone, status = observe_owned_process_group_gone_until(
                self.owned_pgid,
                sample_until_monotonic=sample_until_monotonic,
                monotonic_now=self.monotonic_now,
                sleeper=self.sleeper,
            )
        except BaseException as exc:
            record_stage_error(self.stage_errors, "group_observe", exc)
            self.owned_process_group_gone = None
            self.group_probe_status = "observe_error"
            return
        self.owned_process_group_gone = gone
        self.group_probe_status = status
        if gone is None:
            if status == "clock_not_progressing":
                record_stage_error(
                    self.stage_errors,
                    "group_observe",
                    RuntimeError("group probe clock not progressing"),
                )
            else:
                record_stage_error(
                    self.stage_errors,
                    "group_probe",
                    RuntimeError(f"group probe error: {status}"),
                )
        elif gone is False and status == "permission_denied":
            record_stage_error(
                self.stage_errors,
                "group_probe",
                PermissionError("group probe permission denied"),
            )

    def close_anchor(self) -> None:
        if self.anchor is None:
            return
        if self.anchor_closed:
            return
        self._sync_reaped_from_slot()
        if not self.reaped:
            record_stage_error(
                self.stage_errors,
                "anchor_close",
                RuntimeError("anchor close before sole wait"),
            )
            return
        if self.reaper_slot is None:
            try:
                self.anchor.close()
                self.anchor_closed = True
            except BaseException as exc:
                record_stage_error(self.stage_errors, "anchor_close", exc)
            return
        if not self.lease_owns_cleanup:
            self._sync_cleanup_state_from_reaper_slot()
            return
        try:
            closed = close_owned_client_anchor_once(self.reaper_slot)
            self.anchor_closed = closed
        except BaseException as exc:
            record_stage_error(self.stage_errors, "anchor_close", exc)

    def _compute_client_cleanup(self) -> bool:
        return bool(
            self.reaped
            and self.wait_count == 1
            and self.owned_process_group_gone is True
            and self.group_probe_status == "gone"
            and self.anchor_registered
            and self.anchor_closed
        )

    def _retain_or_finalize_reaper(self) -> None:
        if self.reaper_slot is None:
            return
        try:
            snapshot = owned_client_slot_state_snapshot(self.reaper_slot)
            if snapshot.get("lease_cleanup_active"):
                outcome = complete_owned_client_lease_cleanup(
                    self.proc,
                    owned_pgid=self.owned_pgid,
                    slot=self.reaper_slot,
                    monotonic_now=self.monotonic_now,
                    anchor=self.anchor,
                    wait_invoked=self.wait_count == 1,
                    anchor_closed=self.anchor_closed,
                    identity_proven=self.identity_proven,
                    finalize_if_complete=self._compute_client_cleanup(),
                )
                if outcome == "retained":
                    self.retained_in_reaper = True
                elif outcome == "finalized":
                    self.retained_in_reaper = False
                else:
                    self.retained_in_reaper = False
                    record_stage_error(
                        self.stage_errors,
                        "registry",
                        RuntimeError("lease cleanup transition refused"),
                    )
                return
            if self._compute_client_cleanup():
                _finalize_owned_client_reaper(
                    self.proc,
                    owned_pgid=self.owned_pgid,
                    slot=self.reaper_slot,
                    monotonic_now=self.monotonic_now,
                )
                self.retained_in_reaper = False
            else:
                self.retained_in_reaper = retain_owned_client_in_reaper(
                    self.proc,
                    owned_pgid=self.owned_pgid,
                    slot=self.reaper_slot,
                    monotonic_now=self.monotonic_now,
                    anchor=self.anchor,
                    wait_invoked=self.wait_count == 1,
                    anchor_closed=self.anchor_closed,
                    identity_proven=self.identity_proven,
                )
                if not self.retained_in_reaper:
                    record_stage_error(
                        self.stage_errors,
                        "registry",
                        RuntimeError("reaper retention failed"),
                    )
        except BaseException as exc:
            record_stage_error(self.stage_errors, "registry", exc)

    def _close_pending_registration_kqueue(
        self, *, pre_wait_deadline_monotonic: float
    ) -> None:
        pending = self.pending_kqueue_close
        if pending is not None and not pending.closed:
            closed, stage_errors = close_pending_kqueue_bounded(
                pending,
                deadline_monotonic=pre_wait_deadline_monotonic,
                monotonic_now=self.monotonic_now,
                sleeper=self.sleeper,
            )
            for entry in stage_errors:
                self.stage_errors.append(entry)
            if closed:
                self.pending_kqueue_close = None
            elif not closed:
                self.retained_in_reaper = True
        if self.reaper_slot is not None:
            closed, stage_errors = close_reaper_slot_pending_kqueue_until(
                self.reaper_slot,
                deadline_monotonic=pre_wait_deadline_monotonic,
                monotonic_now=self.monotonic_now,
                sleeper=self.sleeper,
            )
            for entry in stage_errors:
                self.stage_errors.append(entry)
            if not closed:
                self.retained_in_reaper = True

    def _run_cleanup_once(
        self,
        *,
        abnormal: bool,
        entry_monotonic: float,
        max_processes_seen: int = 1,
    ) -> None:
        if self.cleanup_invoked:
            return
        self.cleanup_invoked = True
        try:
            self._run_finalize_stages(
                abnormal=abnormal,
                entry_monotonic=entry_monotonic,
                max_processes_seen=max_processes_seen,
            )
        finally:
            self.client_cleanup = self._compute_client_cleanup()
            self._retain_or_finalize_reaper()

    def finalize(
        self,
        *,
        abnormal: bool,
        entry_monotonic: float,
        max_processes_seen: int = 1,
    ) -> None:
        """One cleanup machine: TERM/KILL before exactly one wait, then group proof."""
        self._run_cleanup_once(
            abnormal=abnormal,
            entry_monotonic=entry_monotonic,
            max_processes_seen=max_processes_seen,
        )
        if not self.client_cleanup:
            hold = OwnedClientCleanupIncomplete(
                "owned-client cleanup incomplete: "
                f"reaped={self.reaped} group_gone={self.owned_process_group_gone} "
                f"anchor_closed={self.anchor_closed} retained={self.retained_in_reaper}"
            )
            hold.stage_errors = list(self.stage_errors)
            hold.telemetry = self.telemetry()
            if self.original_exception is not None:
                raise hold from self.original_exception
            raise hold

    def _run_finalize_stages(
        self,
        *,
        abnormal: bool,
        entry_monotonic: float,
        max_processes_seen: int,
    ) -> None:
        del max_processes_seen
        try:
            pre_wait_deadline = self.timeline.term_deadline_for_entry(
                entry_monotonic
            )
        except BaseException as exc:
            record_stage_error(self.stage_errors, "timeline_deadline", exc)
            pre_wait_deadline = entry_monotonic
        self._close_pending_registration_kqueue(
            pre_wait_deadline_monotonic=pre_wait_deadline
        )
        self.lease_owns_cleanup = False
        if self.reaper_slot is not None:
            self.lease_owns_cleanup = try_activate_owned_client_lease_cleanup(
                self.reaper_slot
            )
            if not self.lease_owns_cleanup:
                self._sync_cleanup_state_from_reaper_slot()
        try:
            cleanup_deadline = self.timeline.client_cleanup_deadline_for_entry(
                entry_monotonic
            )
            operation_deadline = min(
                cleanup_deadline,
                self.timeline.p0_03_reserve_end,
                self.timeline.hard_end,
            )
            term_grace_deadline = min(
                self.timeline.term_deadline_for_entry(entry_monotonic),
                operation_deadline,
            )
        except BaseException as exc:
            record_stage_error(self.stage_errors, "timeline_deadline", exc)
            operation_deadline = entry_monotonic
            term_grace_deadline = entry_monotonic

        leader_exited = self.poll_leader_exit()
        gone_before_signal, group_status_before = self._probe_group_gone(
            "group_probe_pre_signal"
        )
        if group_status_before is not None and self.group_probe_status is None:
            self.group_probe_status = group_status_before

        need_signal = (
            self._child_unreaped()
            and gone_before_signal is not True
            and self.identity_proven
            and (abnormal or (leader_exited and gone_before_signal is False))
        )

        try:
            now = self.monotonic_now()
        except BaseException as exc:
            record_stage_error(self.stage_errors, "operation_clock", exc)
            now = entry_monotonic

        if need_signal and now < operation_deadline and self.lease_owns_cleanup:
            self.signal_term_if_needed(
                entry_monotonic=entry_monotonic,
                deadline_monotonic=operation_deadline,
                force=True,
            )
            if self.owned_pgid is not None:
                try:
                    observe_term_grace_until(
                        self.owned_pgid,
                        sample_until_monotonic=term_grace_deadline,
                        monotonic_now=self.monotonic_now,
                        sleeper=self.sleeper,
                        leader_exit_poll=self.poll_leader_exit,
                    )
                except BaseException as exc:
                    record_stage_error(self.stage_errors, "term_grace_observe", exc)

        try:
            now = self.monotonic_now()
        except BaseException as exc:
            record_stage_error(self.stage_errors, "operation_clock", exc)
            now = operation_deadline

        if self._child_unreaped() and now < operation_deadline and self.lease_owns_cleanup:
            gone_mid, _ = self._probe_group_gone("group_probe_pre_kill")
            if gone_mid is not True and self.identity_proven:
                self.signal_kill_if_needed(
                    entry_monotonic=entry_monotonic,
                    deadline_monotonic=operation_deadline,
                    force=True,
                )

        try:
            now = self.monotonic_now()
        except BaseException as exc:
            record_stage_error(self.stage_errors, "operation_clock", exc)
            now = operation_deadline

        if self._child_unreaped() and now < operation_deadline:
            try:
                self.wait_once(deadline_monotonic=operation_deadline)
            except BaseException as exc:
                record_stage_error(self.stage_errors, "wait", exc)
                if self.original_exception is None:
                    self.original_exception = exc

        if self.reaped or self.signaled_before_wait:
            self.prove_owned_group_gone(sample_until_monotonic=operation_deadline)
        else:
            self.owned_process_group_gone = None

        try:
            self.prove_daemon_owned_builder_set_gone()
        except BaseException as exc:
            record_stage_error(self.stage_errors, "daemon_owned_builder_set", exc)
            self.daemon_owned_builder_set_gone = None
            self.daemon_owned_builder_set_status = "prove_error"

        try:
            self.prove_daemon_owned_process_tree_gone()
        except BaseException as exc:
            record_stage_error(self.stage_errors, "daemon_owned_process_tree", exc)
            self.daemon_owned_process_tree_gone = None
            self.daemon_owned_process_tree_status = "prove_error"

        self.close_anchor()

    def telemetry(self) -> dict[str, object]:
        return {
            "t0": self.timeline.t0,
            "owned_pgid": self.owned_pgid,
            "child_pid": self.proc.pid,
            "wait_count": self.wait_count,
            "signal_actions": list(self.signal_actions),
            "reaped": self.reaped,
            "returncode": self.returncode,
            "owned_process_group_gone": self.owned_process_group_gone,
            "group_probe_status": self.group_probe_status,
            "client_cleanup": self.client_cleanup,
            "identity_status": self.identity_status,
            "identity_proven": self.identity_proven,
            "anchor_registered": self.anchor_registered,
            "anchor_closed": self.anchor_closed,
            "retained_in_reaper": self.retained_in_reaper,
            "cleanup_invoked": self.cleanup_invoked,
            "daemon_builder_binding_state": self.daemon_builder_binding_state,
            "daemon_owned_builder_set_gone": self.daemon_owned_builder_set_gone,
            "daemon_owned_builder_set_status": self.daemon_owned_builder_set_status,
            "daemon_builder_pid_reuse_detected": self.daemon_builder_pid_reuse_detected,
            "daemon_tree_binding_state": self.daemon_tree_binding_state,
            "daemon_owned_process_tree_gone": self.daemon_owned_process_tree_gone,
            "daemon_owned_process_tree_status": self.daemon_owned_process_tree_status,
            "daemon_tree_pid_reuse_detected": self.daemon_tree_pid_reuse_detected,
            "stage_errors": list(self.stage_errors),
        }
