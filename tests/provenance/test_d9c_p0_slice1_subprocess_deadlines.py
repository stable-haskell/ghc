#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 slice 1: bounded observer and preflight subprocess deadlines."""
from __future__ import annotations

import gc
import hashlib
import json
import errno
import os
import signal
import subprocess
import sys
import tempfile
import threading
import time
import unittest
import warnings
from contextlib import contextmanager, suppress
from pathlib import Path
from subprocess import CompletedProcess
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import d9c_subprocess_budget as _budget_module  # noqa: E402

from d9c_live_attribution_probe import (  # noqa: E402
    FROZEN_PROBE_CONTRACT_EVIDENCE,
    HOLD_EXECUTION_REVIEW,
    HOLD_PREFLIGHT_INCONCLUSIVE,
    ProbeAttributionRecordingObserver,
    ProbePreflightHold,
    load_probe_contract,
    probe_contract_hash,
    preflight_probe_execution,
    preflight_probe_launch,
    preflight_probe_output_absent,
    run_supervised_attribution_probe,
    _verify_authorized_gate,
)
from d9c_probe_execution_preflight import (  # noqa: E402
    build_default_execution_preflight_deps,
    check_probe_closed_closure,
    check_probe_no_concurrent_heavy_job,
    check_probe_resources,
)
from d9c_subprocess_budget import (  # noqa: E402
    BoundedSubprocessOverflow,
    BoundedSubprocessResult,
    ExecutorAdmissionRejected,
    MAX_PS_OUTPUT_BYTES,
    MAX_PS_OUTPUT_ROWS,
    ObserverBudgetExceeded,
    ObserverCommandBudget,
    ObserverSession,
    PreflightDeadline,
    PreflightDeadlineExceeded,
    StreamReadStatus,
    _AutonomousReaper,
    _CleanupOutcome,
    _REAPER,
    _detach_popen_streams,
    _observe_communication_complete,
    _observe_group_gone_until,
    _owned_process_group_gone,
    _read_one_chunk,
    _ReaperSlot,
    _run_owned_cleanup,
    bounded_ps_output,
    bounded_ps_output_for_deadline,
    run_bounded_subprocess,
    run_ps_with_budget,
)
from d9c_probe_execution_preflight import classify_preflight_ps_output  # noqa: E402
from d9c_supervision_contract import (  # noqa: E402
    D9cSupervisionContractError,
    d9c_supervision_deadlines_from_probe_contract,
    run_supervised_d9c_check,
    validate_d9c_supervision_deadlines,
    validate_d9c_supervision_enforcement,
)
from nix_tree_attribution import (  # noqa: E402
    BOUNDED_PS_COMM_ONLY,
    AttributionState,
    make_complete_tree_process_cap_observer,
    sample_ps_rows_bounded,
)

CONTRACT_V3_PATH = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)
FROZEN_V2_CONTRACT_PATH = FROZEN_PROBE_CONTRACT_EVIDENCE / "probe-contract.json"
FROZEN_V2_CONTRACT_HASH = (
    "69ec5809e433a18e596506caaeeefa5a9c8b6204b175c5890c114a3ecced04d7"
)
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
STORE_HASH = "8hzncq3haxk8l16y480hrxkhrap926px"
PARENT_INTEGRATION_COMMIT = "a21f049d2af0a46f14cabe04c805e195742e46ee"
ELEVENTH_PRE_FIX_DIFF_SHA256 = (
    "309a62525c5a5d17c52cbb458fc12ae30ed57a26655e7d1c258a50afef4f83c2"
)

_MODULE_UNRAISABLE_CAPTURES: list[object] = []
_MODULE_ORIGINAL_UNRAISABLE_HOOK = sys.unraisablehook


def _module_unraisablehook(args: object) -> None:
    if getattr(args, "exc_type", None) is ResourceWarning:
        _MODULE_UNRAISABLE_CAPTURES.append(args)
    _MODULE_ORIGINAL_UNRAISABLE_HOOK(args)


def setUpModule() -> None:
    warnings.simplefilter("error", ResourceWarning)
    _MODULE_UNRAISABLE_CAPTURES.clear()
    sys.unraisablehook = _module_unraisablehook


def tearDownModule() -> None:
    gc.collect()
    sys.unraisablehook = _MODULE_ORIGINAL_UNRAISABLE_HOOK
    resource_warnings = [
        item
        for item in _MODULE_UNRAISABLE_CAPTURES
        if getattr(item, "exc_type", None) is ResourceWarning
    ]
    if resource_warnings:
        raise AssertionError(
            f"ResourceWarning leaked via unraisablehook: {resource_warnings!r}"
        )

# Seventh-review leader/group subprocess tests use an explicit cleanup_reserve larger than
# DEFAULT_SUBPROCESS_CLEANUP_RESERVE_SECONDS (0.05). After killpg(SIGKILL), killpg(pgid,0)
# group-gone proof must run inside the hard_deadline window; on Darwin, descendant zombies
# can remain visible briefly until init reaps. This does not weaken hard/work split:
# work_deadline_monotonic remains hard_deadline_monotonic - cleanup_reserve_seconds.
LEADER_GROUP_TEST_HARD_SECONDS = 0.75
LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS = 0.25
DELAYED_OBSERVER_TEST_HARD_SECONDS = 0.65


def _completed(
    args,
    *,
    returncode=0,
    stdout="",
    stderr="",
    deadline_monotonic: float | None = None,
) -> BoundedSubprocessResult:
    return BoundedSubprocessResult(
        args=list(args),
        returncode=returncode,
        stdout=stdout,
        stderr=stderr,
        child_pid=4242,
        reaped=True,
        deadline_monotonic=deadline_monotonic,
    )


def _deadline_after(seconds: float) -> float:
    return time.monotonic() + seconds


@contextmanager
def _resource_warning_is_error():
    with warnings.catch_warnings():
        warnings.simplefilter("error", ResourceWarning)
        yield


def _process_table_state(pid: int) -> str | None:
    proc_state = subprocess.run(
        ["ps", "-o", "state=", "-p", str(pid)],
        capture_output=True,
        text=True,
        check=False,
    )
    if proc_state.returncode != 0:
        return None
    state = proc_state.stdout.strip()
    return state or None


def _assert_pid_gone(pid: int, *, timeout_seconds: float = 0.5) -> None:
    deadline = time.monotonic() + timeout_seconds
    while time.monotonic() < deadline:
        try:
            os.kill(pid, 0)
        except ProcessLookupError:
            return
        state = _process_table_state(pid)
        if state is None:
            return
        # A zombie reading is transient (reparented orphans await init reap,
        # whose window stretches under load): keep polling inside the budget.
        # Only a zombie still present at the deadline fails, as before.
        time.sleep(0.01)
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return
    state = _process_table_state(pid)
    if state is None:
        return
    if state and "Z" in state:
        raise AssertionError(f"process {pid} is zombie (state={state})")
    raise AssertionError(f"process {pid} still alive (state={state})")


def _assert_pgroup_gone(pgid: int, *, timeout_seconds: float = 0.5) -> None:
    deadline = time.monotonic() + timeout_seconds
    while time.monotonic() < deadline:
        try:
            os.killpg(pgid, 0)
        except ProcessLookupError:
            return
        except PermissionError:
            # Zombie-only owned group (Darwin reports killpg as EPERM until
            # reap): transient, keep polling inside the budget. A group still
            # present at the deadline fails below, as before.
            pass
        time.sleep(0.01)
    try:
        os.killpg(pgid, 0)
    except ProcessLookupError:
        return
    except PermissionError:
        pass
    raise AssertionError(f"process group {pgid} still present")


def _fork_sleep_grandchild_script(
    pid_path: str,
    *,
    leader_closes_pipes: bool = False,
    grandchild_closes_pipes: bool = False,
    grandchild_ready_delay_seconds: float = 0.0,
) -> str:
    """Fork-and-sleep script whose pid file never depends on child scheduling.

    The leader records the fork() result synchronously before exiting, so the
    pid file is complete even if the grandchild is never scheduled before the
    supervisor's group SIGKILL (work deadline 0.5s; an unscheduled grandchild
    previously left an empty file and `int('')` ValueError under load). The
    grandchild only sleeps to hold the group open.
    """
    lines = [
        "import os, sys, time, signal",
        "pid = os.fork()",
        "if pid == 0:",
        "    signal.signal(signal.SIGHUP, signal.SIG_IGN)",
    ]
    if grandchild_closes_pipes:
        lines += ["    sys.stdout.close()", "    sys.stderr.close()"]
    if grandchild_ready_delay_seconds > 0:
        lines.append(f"    time.sleep({grandchild_ready_delay_seconds})")
    lines += [
        "    time.sleep(60)",
        "    sys.exit(0)",
        f"open({pid_path!r}, 'w').write(str(pid))",
    ]
    if leader_closes_pipes:
        lines += ["sys.stdout.close()", "sys.stderr.close()"]
    lines.append("os._exit(0)")
    return "\n".join(lines) + "\n"


def _run_bounded_for_pid_file(
    argv: list[str],
    pid_path: str,
    *,
    hard_seconds: float,
    cleanup_reserve_seconds: float,
    expected_exc: tuple[type[BaseException], ...] = (
        subprocess.TimeoutExpired,
        OSError,
    ),
    max_attempts: int = 3,
) -> tuple[float, BaseException]:
    """Run a fork-script until the leader provably ran, else retry setup.

    At extreme load the leader itself may get zero timeslices before the 0.5s
    work-deadline SIGKILL (measured 2/10 loop iterations at load 68-84 leave
    an empty pid file despite leader-synchronous write; one also showed
    owned_process_group_gone False for the never-scheduled group). An empty
    file after a full-deadline run proves setup starvation rather than
    supervisor misbehavior — the supervisor waited the whole contracted
    deadline — so re-roll setup with a fresh file. Every attempt runs the full
    deadline and all caller assertions execute on the final attempt; a
    supervisor that misbehaves on every attempt still fails. A run that
    returns (no raise) for a 60s sleeper is never retried: that is a real
    finding, not starvation.
    """
    last_exc: BaseException | None = None
    last_elapsed = 0.0
    for attempt in range(max_attempts):
        Path(pid_path).write_text("", encoding="utf-8")
        started = time.monotonic()
        try:
            run_bounded_subprocess(
                argv,
                hard_deadline_monotonic=_deadline_after(hard_seconds),
                cleanup_reserve_seconds=cleanup_reserve_seconds,
            )
        except expected_exc as exc:
            last_elapsed = time.monotonic() - started
            last_exc = exc
            text = Path(pid_path).read_text(encoding="utf-8").strip()
            if text or attempt == max_attempts - 1:
                return last_elapsed, exc
        else:
            raise AssertionError(
                f"expected {expected_exc!r} for 60s sleeper, run returned"
            )
    assert last_exc is not None
    return last_elapsed, last_exc


class FakeClock:
    def __init__(self, start: float = 0.0) -> None:
        self.t = start

    def __call__(self) -> float:
        return self.t

    def advance(self, delta: float) -> None:
        self.t += delta


REAPER_DRAIN_SECONDS = 3.0


class IsolatedReaperTestCase(unittest.TestCase):
    """Fresh autonomous reaper per test; daemon must drain without registry mutation."""

    _isolated_reaper: _AutonomousReaper
    _reaper_patch: mock._patch

    def setUp(self) -> None:
        super().setUp()
        self._isolated_reaper = _AutonomousReaper(start_daemon=True)
        self._reaper_patch = mock.patch(
            "d9c_subprocess_budget._REAPER",
            self._isolated_reaper,
        )
        self._reaper_patch.start()

    def tearDown(self) -> None:
        deadline = time.monotonic() + REAPER_DRAIN_SECONDS
        while (
            self._isolated_reaper.active_slot_count() > 0
            and time.monotonic() < deadline
        ):
            time.sleep(0.05)
        terminated = self._isolated_reaper.shutdown()
        self._reaper_patch.stop()
        self.assertTrue(terminated, "isolated reaper daemon did not terminate")
        self.assertEqual(
            self._isolated_reaper.active_slot_count(),
            0,
            "isolated reaper daemon did not drain slots autonomously",
        )
        super().tearDown()


def _mock_executor_proc(pid: int = 9999) -> mock.Mock:
    proc = mock.Mock()
    proc.pid = pid
    proc.returncode = None
    proc.stdout = mock.Mock(fileno=mock.Mock(return_value=10))
    proc.stderr = mock.Mock(fileno=mock.Mock(return_value=11))

    def mark_reaped(*_args: object, **_kwargs: object) -> int:
        proc.returncode = 0
        return 0

    proc.wait = mock.Mock(side_effect=mark_reaped)
    return proc


def _completed_cleanup_outcome(**overrides: object) -> _CleanupOutcome:
    base = dict(
        stdout_closed=True,
        stderr_closed=True,
        reaped=True,
        retained_in_reaper=False,
        signal_action="killpg_sigkill",
        owned_process_group_gone=True,
        group_probe_status="gone",
        returncode=0,
        stage_errors=[],
        cleanup_exception=None,
    )
    base.update(overrides)
    return _CleanupOutcome(**base)  # type: ignore[arg-type]


def _mock_cleanup_complete(proc: object, *_args: object, **kwargs: object) -> _CleanupOutcome:
    getattr(proc, "returncode", None)
    if hasattr(proc, "returncode"):
        proc.returncode = 0  # type: ignore[union-attr]
    reaper_slot = kwargs.get("reaper_slot")
    if reaper_slot is not None and hasattr(proc, "returncode"):
        reaper_slot.owned_pgid = None
        _budget_module._REAPER.try_finalize(
            proc,  # type: ignore[arg-type]
            owned_pgid=None,
            slot=reaper_slot,
            monotonic_now=time.monotonic,
        )
    return _completed_cleanup_outcome()


def _absent_preflight_side_effect(out_path: str):
    def side_effect(cmd, **kwargs):
        args = list(cmd)
        deadline = kwargs.get("deadline")
        dm = (
            deadline.deadline_monotonic
            if deadline is not None and hasattr(deadline, "deadline_monotonic")
            else None
        )
        if args[:3] == ["nix-store", "-q", "--outputs"]:
            return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
        if args[:2] == ["nix", "path-info"]:
            if len(args) > 2 and args[2] == "--recursive":
                return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
            return _completed(
                args,
                returncode=1,
                stderr=f"error: path '{out_path}' is not a valid store path",
                deadline_monotonic=dm,
            )
        raise AssertionError(args)

    return side_effect


def _store_comm(basename: str) -> str:
    return f"/nix/store/{STORE_HASH}-nix/bin/{basename}"


def _lstart() -> str:
    return "Mon Jan 1 00:00:00 2026"


def _client_identity_output(pid: int = 5000, pgid: int = 5000) -> str:
    return (
        f"{pid} 4999 {pgid} 501 {_lstart()} nix-build "
        f"nix build /nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus.drv\n"
    )


def _comm_discovery_output(extra_nix: int = 0) -> str:
    lines = [f"5100 {_store_comm('nix-daemon')}"]
    for index in range(extra_nix):
        lines.append(f"{5200 + index} nix")
    return "\n".join(lines) + "\n"


def _group_output(pgid: int = 5000) -> str:
    return f"5000 4999 {pgid} 501 {_lstart()} nix-build\n"


def _topology_output() -> str:
    return (
        f"5000 4999 5000 501 {_lstart()} nix-build\n"
        f"5100 1 5100 501 {_lstart()} {_store_comm('nix-daemon')}\n"
    )


def _candidate_identity_output(pid: int) -> str:
    if pid == 5100:
        raw = _store_comm("nix-daemon")
        return (
            f"{pid} 1 {pid} 501 {_lstart()} {raw} "
            f"{raw} nix-daemon builder {PINNED_TOKEN}\n"
        )
    raw = _store_comm("nix")
    return f"{pid} 1 {pid} 501 {_lstart()} {raw} {raw} nix\n"


def _deadlines() -> object:
    return d9c_supervision_deadlines_from_probe_contract(load_probe_contract())


def _preflight_deadline(*, started: float | None = None) -> PreflightDeadline:
    start = time.monotonic() if started is None else started
    return PreflightDeadline.from_deadlines(_deadlines(), started_monotonic=start)


def _bounded_ps_side_effect(*, extra_nix: int = 0):
    def side_effect(cmd, **kwargs):
        args = list(cmd)
        if args[:3] == ["ps", "-ax", "-o"]:
            if args[3] == BOUNDED_PS_COMM_ONLY:
                return _completed(args, stdout=_comm_discovery_output(extra_nix))
            if "topology" in args[3] or "pid=,ppid=,pgid=" in args[3]:
                return _completed(args, stdout=_topology_output())
            if "pid=,ppid=,pgid=,uid=,lstart=,comm=,args=" in args[3]:
                pid = int(args[2])
                if pid == 5000:
                    return _completed(args, stdout=_client_identity_output(pid))
                return _completed(args, stdout=_candidate_identity_output(pid))
            if "pid=,ppid=,pgid=,uid=,lstart=,comm=" in args[3]:
                return _completed(args, stdout=_group_output())
        if args[:2] == ["ps", "-p"] and args[3] == "-o":
            pid = int(args[2])
            if pid == 5000:
                return _completed(args, stdout=_client_identity_output(pid))
            return _completed(args, stdout=_candidate_identity_output(pid))
        if args[:2] == ["ps", "-g"]:
            return _completed(args, stdout=_group_output())
        raise AssertionError(args)

    return side_effect


class D9cContractV3DeadlineTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract(CONTRACT_V3_PATH)

    def test_frozen_v2_contract_hash_at_design_path(self) -> None:
        digest = hashlib.sha256(FROZEN_V2_CONTRACT_PATH.read_bytes()).hexdigest()
        self.assertEqual(digest, FROZEN_V2_CONTRACT_HASH)
        frozen = json.loads(FROZEN_V2_CONTRACT_PATH.read_text(encoding="utf-8"))
        self.assertEqual(frozen["schema_version"], 2)
        self.assertNotIn("supervision_deadlines", frozen)

    def test_probe_contract_schema_version_3(self) -> None:
        self.assertEqual(self.contract["schema_version"], 3)

    def test_probe_contract_supervision_deadlines_fields(self) -> None:
        deadlines = self.contract["supervision_deadlines"]
        self.assertEqual(deadlines["wall_seconds"], 180)
        self.assertEqual(deadlines["cleanup_reserve_seconds"], 75)
        self.assertEqual(deadlines["normal_work_deadline_seconds"], 105)
        self.assertEqual(deadlines["observer_call_budget_seconds"], 2)
        self.assertEqual(deadlines["individual_ps_budget_seconds"], 0.5)
        self.assertEqual(deadlines["max_nix_candidates"], 8)
        self.assertEqual(deadlines["max_ps_commands_per_poll"], 12)
        self.assertEqual(deadlines["final_evidence_reserve_seconds"], 2)
        self.assertEqual(deadlines["preflight_total_deadline_seconds"], 30)

    def test_probe_contract_supervision_enforcement_fields(self) -> None:
        enforcement = self.contract["supervision_enforcement"]
        self.assertEqual(enforcement["normal_work_deadline_enforced_via"], "observer_clamping")
        self.assertEqual(enforcement["cleanup_reserve_seconds_status"], "target_pending_p0_02")
        self.assertEqual(enforcement["final_evidence_reserve_seconds_status"], "target_pending_p0_03")
        self.assertTrue(enforcement["wall_seconds_supervisor_check"])
        self.assertFalse(enforcement["hard_105_75_180_split_enforced_by_supervisor"])

    def test_validate_d9c_supervision_enforcement_requires_execution_evidence_id(self) -> None:
        broken = dict(self.contract)
        gate = dict(broken["execution_gate"])
        gate["required_execution_evidence_id"] = "wrong-id"
        broken["execution_gate"] = gate
        with self.assertRaises(D9cSupervisionContractError):
            validate_d9c_supervision_enforcement(broken)

    def test_validate_d9c_supervision_enforcement_from_contract(self) -> None:
        validate_d9c_supervision_enforcement(self.contract)

    def test_validate_d9c_supervision_deadlines_from_contract(self) -> None:
        parsed = d9c_supervision_deadlines_from_probe_contract(self.contract)
        validate_d9c_supervision_deadlines(parsed)
        self.assertEqual(
            parsed.normal_work_deadline_seconds + parsed.cleanup_reserve_seconds,
            parsed.wall_seconds,
        )

    def test_validate_rejects_mismatched_work_plus_cleanup(self) -> None:
        parsed = d9c_supervision_deadlines_from_probe_contract(self.contract)
        broken = parsed.__class__(**{**parsed.__dict__, "normal_work_deadline_seconds": 100})
        with self.assertRaises(D9cSupervisionContractError):
            validate_d9c_supervision_deadlines(broken)

    def test_load_probe_contract_validates_enforcement_and_deadlines(self) -> None:
        with self.assertRaises(D9cSupervisionContractError):
            load_probe_contract(FROZEN_V2_CONTRACT_PATH)


class ObserverBudgetTests(unittest.TestCase):
    def setUp(self) -> None:
        self.deadlines = _deadlines()
        self.session = ObserverSession.start(started_monotonic=1000.0)

    def test_one_candidate_five_command_poll_succeeds(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            session=self.session,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=_bounded_ps_side_effect(),
        ):
            result = sample_ps_rows_bounded(
                5000,
                drv_token=PINNED_TOKEN,
                command_budget=budget,
                monotonic_now=lambda: 1000.0,
            )
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertEqual(budget.ps_commands_used, 5)

    def test_eight_candidates_twelve_commands_ok(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            session=self.session,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=_bounded_ps_side_effect(extra_nix=7),
        ):
            result = sample_ps_rows_bounded(
                5000,
                drv_token=PINNED_TOKEN,
                command_budget=budget,
                monotonic_now=lambda: 1000.0,
            )
        self.assertEqual(result.worst_state, AttributionState.OK)
        self.assertEqual(budget.ps_commands_used, 12)

    def test_ninth_candidate_overflow_fails_closed(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            session=self.session,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=_bounded_ps_side_effect(extra_nix=8),
        ):
            result = sample_ps_rows_bounded(
                5000,
                drv_token=PINNED_TOKEN,
                command_budget=budget,
                monotonic_now=lambda: 1000.0,
            )
        self.assertEqual(result.worst_state, AttributionState.ERROR)
        self.assertIn("overflow", result.note or "")
        self.assertEqual(result.budget_telemetry.get("budget_stop"), "nix_candidate_overflow")

    def test_thirteenth_command_fails_closed(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            session=self.session,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        budget.max_nix_candidates = 9
        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=_bounded_ps_side_effect(extra_nix=8),
        ):
            result = sample_ps_rows_bounded(
                5000,
                drv_token=PINNED_TOKEN,
                command_budget=budget,
                monotonic_now=lambda: 1000.0,
            )
        self.assertNotEqual(result.worst_state, AttributionState.OK)
        self.assertTrue(budget.stopped_early)
        self.assertEqual(budget.ps_commands_used, 12)

    def test_late_poll_cannot_extend_past_launch_plus_105(self) -> None:
        session = ObserverSession.start(started_monotonic=0.0)
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            session=session,
            started_monotonic=106.0,
            monotonic_now=lambda: 106.0,
        )
        self.assertEqual(budget.deadline_monotonic, 105.0)
        self.assertEqual(budget.remaining_call_seconds(106.0), 0.0)
        self.assertFalse(budget.can_run_ps(106.0))

    def test_remaining_call_seconds_is_deadline_minus_now_only(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            session=self.session,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        budget.ps_commands_used = 4
        self.assertEqual(budget.remaining_call_seconds(1000.5), 1.5)

    def test_real_blocking_subprocess_times_out_and_reaps_pid(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            started_monotonic=time.monotonic(),
        )
        out, telemetry = run_ps_with_budget(
            [sys.executable, "-c", "import time; time.sleep(2)"],
            budget,
        )
        self.assertIsNone(out)
        self.assertEqual(telemetry.get("budget_stop"), "ps_command_timeout")
        self.assertTrue(budget.stopped_early)
        self.assertIn("ps_command_results", budget.telemetry)

    def test_bounded_executor_reaps_child_on_timeout(self) -> None:
        with self.assertRaises(subprocess.TimeoutExpired):
            run_bounded_subprocess(
                [sys.executable, "-c", "import time; time.sleep(5)"],
                hard_deadline_monotonic=_deadline_after(0.2),
            )

    def test_bounded_executor_reaps_direct_child_after_timeout(self) -> None:
        with self.assertRaises(subprocess.TimeoutExpired):
            run_bounded_subprocess(
                [sys.executable, "-c", "import time; time.sleep(5)"],
                hard_deadline_monotonic=_deadline_after(0.2),
            )
        result = run_bounded_subprocess(
            [sys.executable, "-c", "print('ok')"],
            hard_deadline_monotonic=_deadline_after(2.0),
        )
        self.assertEqual(result.returncode, 0)
        self.assertTrue(result.reaped)
        self.assertIsNotNone(result.child_pid)

    def test_bounded_executor_reaps_with_descendant_holding_pipes(self) -> None:
        script = (
            "import subprocess, sys, time\n"
            "subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(30)'],"
            " stdout=subprocess.PIPE)\n"
            "time.sleep(30)\n"
        )
        with self.assertRaises(subprocess.TimeoutExpired):
            run_bounded_subprocess(
                [sys.executable, "-c", script],
                hard_deadline_monotonic=_deadline_after(0.3),
            )

    def test_bounded_executor_stdout_overflow_fail_closed(self) -> None:
        limit = 4096
        script = "import sys; sys.stdout.write('x' * 10000)"
        with _resource_warning_is_error():
            with self.assertRaises(BoundedSubprocessOverflow):
                run_bounded_subprocess(
                    [sys.executable, "-c", script],
                    hard_deadline_monotonic=_deadline_after(2.0),
                    max_capture_bytes=limit,
                )

    def test_bounded_executor_stderr_overflow_fail_closed(self) -> None:
        limit = 4096
        script = "import sys; sys.stderr.write('y' * 10000)"
        with _resource_warning_is_error():
            with self.assertRaises(BoundedSubprocessOverflow):
                run_bounded_subprocess(
                    [sys.executable, "-c", script],
                    hard_deadline_monotonic=_deadline_after(2.0),
                    max_capture_bytes=limit,
                )

    def test_bounded_executor_closed_pipes_complete(self) -> None:
        script = "pass"
        result = run_bounded_subprocess(
            [sys.executable, "-c", script],
            hard_deadline_monotonic=_deadline_after(2.0),
        )
        self.assertEqual(result.returncode, 0)
        self.assertTrue(result.reaped)
        self.assertIsNotNone(result.child_pid)

    def test_bounded_executor_poll_not_none_after_cleanup(self) -> None:
        proc_holder: dict[str, subprocess.Popen[bytes]] = {}
        original_popen = subprocess.Popen

        def tracking_popen(*args, **kwargs):
            proc = original_popen(*args, **kwargs)
            proc_holder["proc"] = proc
            return proc

        with mock.patch("subprocess.Popen", side_effect=tracking_popen):
            with self.assertRaises(subprocess.TimeoutExpired):
                run_bounded_subprocess(
                    [sys.executable, "-c", "import time; time.sleep(5)"],
                    hard_deadline_monotonic=_deadline_after(0.5),
                )
        proc = proc_holder.get("proc")
        self.assertIsNotNone(proc)
        assert proc is not None
        self.assertIsNotNone(proc.poll())

    def test_malformed_comm_discovery_fails_closed_with_budget_telemetry(self) -> None:
        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=self.deadlines,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )

        def side_effect(cmd, **kwargs):
            args = list(cmd)
            if args[:3] == ["ps", "-ax", "-o"] and "comm=" in args[3]:
                return _completed(args, stdout="not-a-valid-row\n")
            raise AssertionError(args)

        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=side_effect,
        ):
            from agent_supervisor import ProcessCapSample

            sample = observer.__call__(5000)
        self.assertIsInstance(sample, ProcessCapSample)
        self.assertIsNotNone(observer._last_budget_telemetry)
        self.assertNotEqual(observer.attribution_worst_state, "ok")

    def test_ps_output_byte_overflow_fails_closed(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(self.deadlines)
        huge = "x" * (MAX_PS_OUTPUT_BYTES + 1)
        with self.assertRaises(ObserverBudgetExceeded):
            bounded_ps_output(huge, budget)

    def test_ps_output_row_overflow_fails_closed(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(self.deadlines)
        rows = "\n".join(f"row{i}" for i in range(MAX_PS_OUTPUT_ROWS + 2))
        with self.assertRaises(ObserverBudgetExceeded):
            bounded_ps_output(rows, budget)

    def test_parser_deadline_exceeded_during_row_scan(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1002.0,
        )
        rows = "\n".join(f"row{i}" for i in range(10))
        with self.assertRaises(ObserverBudgetExceeded):
            bounded_ps_output(rows, budget, monotonic_now=lambda: 1002.0)

    def test_observer_requires_supervision_deadlines(self) -> None:
        with self.assertRaises(ValueError):
            ProbeAttributionRecordingObserver(PINNED_TOKEN, supervision_deadlines=None)

    def test_make_observer_requires_supervision_deadlines(self) -> None:
        with self.assertRaises(ValueError):
            make_complete_tree_process_cap_observer(PINNED_TOKEN, supervision_deadlines=None)

    def test_injected_subprocess_run_cannot_bypass_bounded_ps(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        calls = 0

        def blocking_run(*args, **kwargs):
            nonlocal calls
            calls += 1
            time.sleep(5)
            return _completed(args[0] if args else [], stdout="")

        with mock.patch("subprocess.run", side_effect=blocking_run):
            with mock.patch(
                "d9c_subprocess_budget.run_bounded_subprocess",
                side_effect=_bounded_ps_side_effect(),
            ) as bounded:
                sample_ps_rows_bounded(
                    5000,
                    drv_token=PINNED_TOKEN,
                    command_budget=budget,
                    monotonic_now=lambda: 1000.0,
                )
        bounded.assert_called()
        self.assertEqual(calls, 0)

    def test_decreasing_timeouts_across_commands_on_shared_deadline(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            self.deadlines,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        first = budget.command_timeout(1000.0)
        second = budget.command_timeout(1001.6)
        third = budget.command_timeout(1001.7)
        self.assertGreater(first, second)
        self.assertGreater(second, third)

    def test_budget_telemetry_persisted_on_observer_poll(self) -> None:
        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=self.deadlines,
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=_bounded_ps_side_effect(),
        ):
            observer.__call__(5000)
        telemetry = observer._last_budget_telemetry
        self.assertIsNotNone(telemetry)
        self.assertIn("ps_commands_used", telemetry)
        self.assertIn("deadline_monotonic", telemetry)
        self.assertIn("ps_command_results", telemetry)

    def test_run_preflight_subprocess_requires_deadline(self) -> None:
        from d9c_subprocess_budget import run_preflight_subprocess

        with self.assertRaises(TypeError):
            run_preflight_subprocess(["true"], deadline=None)  # type: ignore[arg-type]


class PreflightDeadlineTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()

    def _write_launch_gate(self, evidence: Path) -> None:
        gate = self.contract["execution_gate"]
        review = {
            "schema_version": 1,
            "probe_execution_permitted": True,
            "pinned_drv_token": PINNED_TOKEN,
            "evidence_id": gate["required_execution_evidence_id"],
            "contract_hash": probe_contract_hash(
                CONTRACT_V3_PATH,
                preflight_deadline=PreflightDeadline(deadline_monotonic=time.monotonic() + 60.0),
            ),
            "baseline_commit": gate["implementation_baseline_commit"],
            "implementation_commit": gate["integrated_implementation_commit"],
            "preflight_implementation_commit": gate["integrated_preflight_implementation_commit"],
            "rev47_build_permitted": False,
            "wire20_permitted": False,
            "retry_permitted": False,
            "push_permitted": False,
        }
        (evidence / "AUTHORIZED").write_bytes(b"")
        (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")
        (evidence / "execution-review.json").write_text(
            json.dumps(review, indent=2) + "\n",
            encoding="utf-8",
        )

    def test_preflight_subprocess_timeout_before_supervised_launch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            self._write_launch_gate(evidence)
            out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            preflight_deadline = PreflightDeadline(deadline_monotonic=time.monotonic() + 0.5)

            def slow_preflight(cmd, **kwargs):
                args = list(cmd)
                if args[:3] == ["nix-store", "-q", "--outputs"]:
                    return _completed(args, stdout=f"{out_path}\n")
                if args[:2] == ["nix", "path-info"] and "--recursive" in args:
                    time.sleep(2)
                    return _completed(args, stdout="")
                if args[:2] == ["nix", "path-info"]:
                    return _completed(
                        args,
                        returncode=1,
                        stderr=f"error: path '{out_path}' is not a valid store path",
                    )
                if args[:2] == ["nix", "show-config"]:
                    return _completed(args, stdout="sandbox = true\n")
                if args[:3] == ["ps", "-ax", "-o"]:
                    return _completed(args, stdout="")
                if args == ["vm_stat"]:
                    return _completed(
                        args,
                        stdout=(
                            "Mach Virtual Memory Statistics: (page size of 4096 bytes)\n"
                            "Pages active: 100.\nPages wired down: 100.\n"
                            "Pages occupied by compressor: 100.\n"
                        ),
                    )
                raise AssertionError(args)

            with mock.patch(
                "d9c_supervision_contract.run_supervised_d9c_check",
            ) as supervised:
                with mock.patch(
                    "d9c_subprocess_budget.run_preflight_subprocess",
                    side_effect=slow_preflight,
                ):
                    with self.assertRaises(ProbePreflightHold) as ctx:
                        run_supervised_attribution_probe(
                            evidence,
                            contract=self.contract,
                        )
                supervised.assert_not_called()
            self.assertEqual(ctx.exception.outcome, "HOLD_PREFLIGHT_INCONCLUSIVE")

    def test_check_probe_closed_closure_respects_preflight_deadline(self) -> None:
        deadline = PreflightDeadline(deadline_monotonic=time.monotonic() + 0.05)

        def slow_preflight(cmd, **kwargs):
            raise PreflightDeadlineExceeded("preflight subprocess timeout")

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=slow_preflight,
        ):
            ok, detail = check_probe_closed_closure(
                f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus.drv",
                preflight_deadline=deadline,
            )
        self.assertFalse(ok)
        self.assertIn("preflight", detail.lower())

    def test_output_absent_first_nix_query_timeout_hold(self) -> None:
        deadline = PreflightDeadline(deadline_monotonic=time.monotonic() - 1.0)
        result = preflight_probe_output_absent(
            f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus.drv",
            preflight_deadline=deadline,
        )
        self.assertEqual(result.outcome, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertFalse(result.output_absent_proven)

    def test_output_absent_second_nix_query_timeout_hold(self) -> None:
        out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
        deadline = PreflightDeadline(deadline_monotonic=time.monotonic() + 0.05)

        def bounded_side_effect(cmd, **kwargs):
            args = list(cmd)
            if args[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(args, stdout=f"{out_path}\n")
            if args[:2] == ["nix", "path-info"]:
                time.sleep(2)
                return _completed(args, stdout="")
            raise AssertionError(args)

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=bounded_side_effect,
        ):
            result = preflight_probe_output_absent(
                f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus.drv",
                preflight_deadline=deadline,
            )
        self.assertEqual(result.outcome, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertEqual(result.out_path, out_path)

    def test_invalid_contract_blocks_supervised_launch(self) -> None:
        broken = dict(self.contract)
        broken.pop("supervision_deadlines")
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            with mock.patch("d9c_supervision_contract.run_supervised_d9c_check") as supervised:
                with self.assertRaises(ProbePreflightHold):
                    run_supervised_attribution_probe(evidence, contract=broken)
                supervised.assert_not_called()

    def test_run_supervised_d9c_check_never_unbounded_fallback_observer(self) -> None:
        with mock.patch("agent_supervisor.run_supervised") as run_supervised:
            from agent_supervisor import SupervisorResult

            run_supervised.return_value = SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason=None,
                stdout_path=Path("/tmp/out"),
                stderr_path=Path("/tmp/err"),
            )
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                run_supervised_d9c_check(
                    argv=["/bin/true"],
                    cwd=tmp_path,
                    env={"PATH": "/bin:/usr/bin"},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                    drv_token=PINNED_TOKEN,
                )
            observer = run_supervised.call_args.kwargs.get("process_cap_observer")
            self.assertIsNotNone(observer)


class FourthReviewExecutorTests(unittest.TestCase):
    def test_continuous_stdout_stderr_writers_beyond_pipe_capacity(self) -> None:
        script = (
            "import sys, time\n"
            "while True:\n"
            "    sys.stdout.write('x' * 65536)\n"
            "    sys.stdout.flush()\n"
            "    sys.stderr.write('y' * 65536)\n"
            "    sys.stderr.flush()\n"
            "    time.sleep(0.01)\n"
        )
        with self.assertRaises(subprocess.TimeoutExpired) as ctx:
            run_bounded_subprocess(
                [sys.executable, "-c", script],
                hard_deadline_monotonic=_deadline_after(0.5),
            )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertTrue(result.reaped)
        self.assertIsNotNone(result.child_pid)

    def test_grandchild_inheriting_executor_pipes_same_child_reaped(self) -> None:
        script = (
            "import subprocess, sys, time\n"
            "subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(60)'])\n"
            "time.sleep(60)\n"
        )
        with _resource_warning_is_error():
            with self.assertRaises(subprocess.TimeoutExpired) as ctx:
                run_bounded_subprocess(
                    [sys.executable, "-c", script],
                    hard_deadline_monotonic=_deadline_after(1.0),
                )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        child_pid = result.child_pid
        self.assertIsNotNone(child_pid)
        self.assertTrue(result.reaped)
        self.assertTrue(result.stdout_pipe_closed)
        self.assertTrue(result.stderr_pipe_closed)
        _assert_pid_gone(child_pid)
        if result.owned_pgid is not None:
            _assert_pgroup_gone(result.owned_pgid)

    def test_read_one_chunk_eagain_distinct_from_eof(self) -> None:
        from d9c_subprocess_budget import StreamReadStatus, _read_one_chunk

        eagain_stream = mock.Mock()
        eagain_stream.read.side_effect = BlockingIOError()
        status, data, err = _read_one_chunk(eagain_stream)
        self.assertEqual(status, StreamReadStatus.EAGAIN)
        self.assertEqual(data, b"")
        self.assertIsNone(err)

        eof_stream = mock.Mock()
        eof_stream.read.return_value = b""
        status, data, err = _read_one_chunk(eof_stream)
        self.assertEqual(status, StreamReadStatus.EOF)
        self.assertEqual(data, b"")
        self.assertIsNone(err)

        none_stream = mock.Mock()
        none_stream.read.return_value = None
        status, data, err = _read_one_chunk(none_stream)
        self.assertEqual(status, StreamReadStatus.EAGAIN)
        self.assertEqual(data, b"")
        self.assertIsNone(err)

    def test_bounded_executor_exception_invokes_cleanup(self) -> None:
        with mock.patch("d9c_subprocess_budget._run_owned_cleanup") as cleanup:
            cleanup.return_value = _CleanupOutcome(
                stdout_closed=True,
                stderr_closed=True,
                reaped=True,
                retained_in_reaper=False,
                signal_action="killpg_sigkill",
                owned_process_group_gone=True,
                group_probe_status="gone",
                returncode=0,
            )
            with mock.patch("subprocess.Popen") as popen:
                proc = mock.Mock()
                proc.pid = 12345
                proc.returncode = None
                proc.stdout = mock.Mock(fileno=mock.Mock(return_value=10))
                proc.stderr = mock.Mock(fileno=mock.Mock(return_value=11))
                popen.return_value = proc
                with mock.patch(
                    "d9c_subprocess_budget._verify_owned_session",
                    return_value=12345,
                ):
                    with mock.patch(
                        "d9c_subprocess_budget._DarwinProcessExitAnchor"
                    ) as anchor_cls:
                        anchor_cls.return_value.poll_leader_exit.return_value = False
                        with mock.patch(
                            "d9c_subprocess_budget._bounded_communicate",
                            side_effect=ValueError("communicate failed"),
                        ):
                            with self.assertRaises(ValueError):
                                run_bounded_subprocess(
                                    [sys.executable, "-c", "print('x')"],
                                    hard_deadline_monotonic=_deadline_after(10.0),
                                )
            cleanup.assert_called_once()
            self.assertEqual(cleanup.call_args.kwargs["owned_pgid"], 12345)

    def test_dispatch_delay_preserves_command_deadline_not_poll_deadline(self) -> None:
        tick = [1000.0]
        poll_deadline = 1002.0
        passed_deadlines: list[float] = []

        def monotonic_now() -> float:
            return tick[0]

        def spy_bounded(cmd, **kwargs):
            passed_deadlines.append(kwargs["hard_deadline_monotonic"])
            tick[0] = 1000.9
            return _completed(
                cmd,
                stdout="1 1 nix\n",
                deadline_monotonic=kwargs["hard_deadline_monotonic"],
            )

        budget = ObserverCommandBudget.from_deadlines(
            _deadlines(),
            started_monotonic=1000.0,
            monotonic_now=monotonic_now,
        )
        budget.deadline_monotonic = poll_deadline
        with mock.patch(
            "d9c_subprocess_budget.run_bounded_subprocess",
            side_effect=spy_bounded,
        ):
            _out, telemetry = run_ps_with_budget(["ps", "-ax"], budget, monotonic_now=monotonic_now)
        self.assertEqual(passed_deadlines, [1000.5])
        self.assertEqual(telemetry.get("poll_deadline_monotonic"), poll_deadline)
        self.assertEqual(telemetry.get("command_deadline_monotonic"), 1000.5)

    def test_output_absent_first_query_deadline_hold_fake_clock(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.5)
        call_count = [0]

        def preflight_side_effect(cmd, **kwargs):
            call_count[0] += 1
            args = list(cmd)
            if call_count[0] == 1:
                clock.advance(0.6)
                raise PreflightDeadlineExceeded("timeout during first query")
            raise AssertionError(args)

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=preflight_side_effect,
        ):
            result = preflight_probe_output_absent(
                f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus.drv",
                preflight_deadline=deadline,
                monotonic_now=clock,
            )
        self.assertEqual(result.outcome, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertFalse(result.output_absent_proven)
        self.assertEqual(call_count[0], 1)

    def test_output_absent_second_query_deadline_hold_fake_clock(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=1.0)
        out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
        call_count = [0]

        def preflight_side_effect(cmd, **kwargs):
            call_count[0] += 1
            args = list(cmd)
            if call_count[0] == 1:
                clock.advance(0.1)
                return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=1.0)
            clock.advance(1.0)
            raise PreflightDeadlineExceeded("timeout on second query")

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=preflight_side_effect,
        ):
            result = preflight_probe_output_absent(
                f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus.drv",
                preflight_deadline=deadline,
                monotonic_now=clock,
            )
        self.assertEqual(result.outcome, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertEqual(result.out_path, out_path)

    def test_bounded_executor_prelaunch_timeout_fake_clock(self) -> None:
        clock = FakeClock(10.0)
        with self.assertRaises(subprocess.TimeoutExpired) as ctx:
            run_bounded_subprocess(
                [sys.executable, "-c", "print('ok')"],
                hard_deadline_monotonic=9.0,
                monotonic_now=clock,
            )
        result = ctx.exception.executor_result
        self.assertEqual(result.stop_reason, "deadline_exceeded_before_launch")

    def test_live_heavy_build_processes_nonzero_ps_returns_hold(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["ps", "-ax", "-o", "pid=,comm=,args="],
                returncode=1,
                stderr="ps failed",
            ),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("process enumeration", detail)

    def test_sample_ps_rows_bounded_requires_command_budget(self) -> None:
        with self.assertRaises(TypeError):
            sample_ps_rows_bounded(5000, drv_token=PINNED_TOKEN)  # type: ignore[call-arg]

    def test_run_checked_requires_preflight_deadline(self) -> None:
        from d9c_live_attribution_probe import _run_checked

        with self.assertRaises(TypeError):
            _run_checked(["true"], preflight_deadline=object())  # type: ignore[arg-type]


class FifthReviewExecutorTests(IsolatedReaperTestCase):
    def test_command_deadline_1000_5_not_poll_1002(self) -> None:
        budget = ObserverCommandBudget.from_deadlines(
            _deadlines(),
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.0,
        )
        budget.deadline_monotonic = 1002.0
        self.assertEqual(budget.command_deadline(1000.0), 1000.5)
        passed: list[float] = []

        def spy(cmd, **kwargs):
            passed.append(kwargs["hard_deadline_monotonic"])
            return _completed(cmd, stdout="ok\n")

        with mock.patch("d9c_subprocess_budget.run_bounded_subprocess", side_effect=spy):
            run_ps_with_budget(["ps", "-ax"], budget, monotonic_now=lambda: 1000.0)
        self.assertEqual(passed, [1000.5])

    def test_zero_post_hard_deadline_waits(self) -> None:
        from d9c_subprocess_budget import _wait_proc_clamped

        clock = FakeClock(10.0)
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(30)"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
        )
        try:
            with self.assertRaises(subprocess.TimeoutExpired):
                _wait_proc_clamped(
                    proc,
                    deadline_monotonic=10.0,
                    monotonic_now=clock,
                )
        finally:
            if proc.stdout is not None:
                proc.stdout.close()
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            proc.wait(timeout=1)

    def test_success_mandatory_reaped_and_closed_pipes(self) -> None:
        with _resource_warning_is_error():
            result = run_bounded_subprocess(
                [sys.executable, "-c", "print('ok')"],
                hard_deadline_monotonic=_deadline_after(2.0),
            )
        self.assertEqual(result.returncode, 0)
        self.assertTrue(result.reaped)
        self.assertTrue(result.stdout_pipe_closed)
        self.assertTrue(result.stderr_pipe_closed)
        self.assertIsNotNone(result.child_pid)
        _assert_pid_gone(result.child_pid)

    def test_stream_read_error_attaches_executor_telemetry(self) -> None:
        with mock.patch("subprocess.Popen") as popen:
            proc = _mock_executor_proc(9999)
            popen.return_value = proc
            with mock.patch(
                "d9c_subprocess_budget._verify_owned_session",
                return_value=9999,
            ):
                with mock.patch("d9c_subprocess_budget._DarwinProcessExitAnchor"):
                    with mock.patch(
                        "d9c_subprocess_budget._bounded_communicate",
                        side_effect=OSError(errno.EIO, "read failed"),
                    ):
                        with mock.patch(
                            "d9c_subprocess_budget._run_owned_cleanup",
                            side_effect=_mock_cleanup_complete,
                        ):
                            with self.assertRaises(OSError) as ctx:
                                run_bounded_subprocess(
                                    [sys.executable, "-c", "print('x')"],
                                    hard_deadline_monotonic=_deadline_after(10.0),
                                )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertEqual(result.child_pid, 9999)
        self.assertTrue(result.reaped)
        self.assertEqual(result.original_exception_type, "OSError")

    def test_continuous_overflow_cleanup_within_hard_deadline(self) -> None:
        script = (
            "import sys, time\n"
            "while True:\n"
            "    sys.stdout.write('x' * 65536)\n"
            "    sys.stdout.flush()\n"
            "    time.sleep(0.001)\n"
        )
        with _resource_warning_is_error():
            with self.assertRaises(BoundedSubprocessOverflow) as ctx:
                run_bounded_subprocess(
                    [sys.executable, "-c", script],
                    hard_deadline_monotonic=_deadline_after(1.0),
                    max_capture_bytes=4096,
                )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertTrue(result.overflow)
        self.assertTrue(result.reaped)
        self.assertTrue(result.stdout_pipe_closed)
        self.assertTrue(result.stderr_pipe_closed)
        self.assertIsNotNone(result.child_pid)
        self.assertIsNotNone(result.owned_pgid)
        _assert_pid_gone(result.child_pid)
        _assert_pgroup_gone(result.owned_pgid)

    def test_leader_exits_grandchild_inherits_pipes_both_pids_group_proof(self) -> None:
        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            gc_pid_path = tmp.name
        script = _fork_sleep_grandchild_script(gc_pid_path)
        leader_pid: int | None = None
        grandchild_pid: int | None = None
        owned_pgid: int | None = None
        killpg_calls: list[tuple[int, int]] = []
        original_killpg = os.killpg

        def tracking_killpg(pgid, sig):
            if sig != 0:
                killpg_calls.append((pgid, sig))
            return original_killpg(pgid, sig)

        try:
            with _resource_warning_is_error():
                with mock.patch("os.killpg", side_effect=tracking_killpg):
                    elapsed, exc = _run_bounded_for_pid_file(
                        [sys.executable, "-c", script],
                        gc_pid_path,
                        hard_seconds=LEADER_GROUP_TEST_HARD_SECONDS,
                        cleanup_reserve_seconds=LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS,
                    )
            work_deadline = (
                LEADER_GROUP_TEST_HARD_SECONDS
                - LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS
            )
            self.assertGreaterEqual(elapsed, work_deadline * 0.85)
            self.assertLessEqual(
                elapsed,
                LEADER_GROUP_TEST_HARD_SECONDS + 0.05,
            )
            result = exc.executor_result
            self.assertIsInstance(result, BoundedSubprocessResult)
            leader_pid = result.child_pid
            owned_pgid = result.owned_pgid
            self.assertIsNotNone(leader_pid)
            self.assertIsNotNone(owned_pgid)
            self.assertEqual(leader_pid, owned_pgid)
            gc_text = Path(gc_pid_path).read_text(encoding="utf-8").strip()
            grandchild_pid = int(gc_text)
            self.assertNotEqual(grandchild_pid, leader_pid)
            self.assertTrue(result.reaped)
            self.assertTrue(result.stdout_pipe_closed)
            self.assertTrue(result.stderr_pipe_closed)
            self.assertIs(result.owned_process_group_gone, True)
            self.assertTrue(
                any(pgid == owned_pgid and sig == signal.SIGKILL for pgid, sig in killpg_calls)
            )
            _assert_pid_gone(leader_pid)
            _assert_pid_gone(grandchild_pid)
            _assert_pgroup_gone(owned_pgid)
        finally:
            Path(gc_pid_path).unlink(missing_ok=True)

    def test_reap_uses_popen_wait_not_waitpid(self) -> None:
        wait_calls: list[float | None] = []
        original_wait = subprocess.Popen.wait

        def tracking_wait(self_proc, timeout=None):
            wait_calls.append(timeout)
            return original_wait(self_proc, timeout=timeout)

        with mock.patch.object(subprocess.Popen, "wait", tracking_wait):
            result = run_bounded_subprocess(
                [sys.executable, "-c", "print('pidcheck')"],
                hard_deadline_monotonic=_deadline_after(2.0),
            )
        self.assertIsNotNone(result.child_pid)
        self.assertTrue(any(timeout is not None for timeout in wait_calls))

    def test_invalid_explicit_contract_fails_closed(self) -> None:
        from d9c_live_attribution_probe import _resolve_probe_contract

        with self.assertRaises(ValueError):
            _resolve_probe_contract({})
        with self.assertRaises(ValueError):
            _resolve_probe_contract({"schema_version": 2})
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            with self.assertRaises(ProbePreflightHold):
                run_supervised_attribution_probe(evidence, contract={})

    def test_empty_explicit_contract_fails_closed_on_launch(self) -> None:
        deadline = _preflight_deadline()
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            with self.assertRaises(ValueError):
                preflight_probe_launch(
                    evidence,
                    {},
                    preflight_deadline=deadline,
                )

    def test_real_subprocess_executor_emits_zero_resource_warnings(self) -> None:
        """Regression gate: ResourceWarning via Popen.__del__ must not fire."""
        unraisable: list[object] = []
        old_hook = sys.unraisablehook

        def capture_unraisable(args: object) -> None:
            unraisable.append(args)

        sys.unraisablehook = capture_unraisable
        try:
            with self.assertRaises(BoundedSubprocessOverflow):
                run_bounded_subprocess(
                    [sys.executable, "-c", "import sys; sys.stdout.write('z'*100000)"],
                    hard_deadline_monotonic=_deadline_after(0.5),
                    max_capture_bytes=1024,
                )
            gc.collect()
        finally:
            sys.unraisablehook = old_hook
        resource_warnings = [
            item
            for item in unraisable
            if getattr(item, "exc_type", None) is ResourceWarning
        ]
        self.assertEqual(resource_warnings, [])


class SixthReviewExecutorTests(unittest.TestCase):
    EVIDENCE_DIR = ROOT / (
        "oracle/0001/evidence/"
        "2026-08-27T052800Z-0020-rev47-d9c-p0-slice1-subprocess-deadlines"
    )

    def test_returncode_zero(self) -> None:
        result = run_bounded_subprocess(
            [sys.executable, "-c", "print('ok')"],
            hard_deadline_monotonic=_deadline_after(2.0),
        )
        self.assertEqual(result.returncode, 0)
        self.assertTrue(result.reaped)

    def test_returncode_seven(self) -> None:
        result = run_bounded_subprocess(
            [sys.executable, "-c", "import sys; sys.exit(7)"],
            hard_deadline_monotonic=_deadline_after(2.0),
        )
        self.assertEqual(result.returncode, 7)
        self.assertTrue(result.reaped)

    def test_returncode_signal_death(self) -> None:
        result = run_bounded_subprocess(
            [
                sys.executable,
                "-c",
                "import os, signal; os.kill(os.getpid(), signal.SIGTERM)",
            ],
            hard_deadline_monotonic=_deadline_after(2.0),
        )
        self.assertIsNotNone(result.returncode)
        assert result.returncode is not None
        self.assertLess(result.returncode, 0)
        self.assertEqual(result.returncode, -signal.SIGTERM)
        self.assertTrue(result.reaped)

    def test_pipe_eof_then_sleep_times_out_not_success(self) -> None:
        script = (
            "import sys, time\n"
            "sys.stdout.close()\n"
            "sys.stderr.close()\n"
            "time.sleep(0.55)\n"
        )
        with self.assertRaises(subprocess.TimeoutExpired) as ctx:
            run_bounded_subprocess(
                [sys.executable, "-c", script],
                hard_deadline_monotonic=_deadline_after(0.55),
                cleanup_reserve_seconds=0.05,
            )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertTrue(result.timeout)
        self.assertEqual(result.stop_reason, "timeout")

    def test_leader_child_group_signal_before_reap(self) -> None:
        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            child_pid_path = tmp.name
        script = _fork_sleep_grandchild_script(
            child_pid_path,
            leader_closes_pipes=True,
            grandchild_closes_pipes=True,
        )
        killpg_calls: list[tuple[int, int]] = []
        original_killpg = os.killpg

        def tracking_killpg(pgid, sig):
            if sig != 0:
                killpg_calls.append((pgid, sig))
            return original_killpg(pgid, sig)

        try:
            with mock.patch("os.killpg", side_effect=tracking_killpg):
                elapsed, exc = _run_bounded_for_pid_file(
                    [sys.executable, "-c", script],
                    child_pid_path,
                    hard_seconds=LEADER_GROUP_TEST_HARD_SECONDS,
                    cleanup_reserve_seconds=LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS,
                    expected_exc=(subprocess.TimeoutExpired,),
                )
            work_deadline = (
                LEADER_GROUP_TEST_HARD_SECONDS
                - LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS
            )
            self.assertGreaterEqual(elapsed, work_deadline * 0.85)
            self.assertLessEqual(
                elapsed,
                LEADER_GROUP_TEST_HARD_SECONDS + 0.05,
            )
            result = exc.executor_result
            self.assertIsInstance(result, BoundedSubprocessResult)
            leader_pid = result.child_pid
            owned_pgid = result.owned_pgid
            self.assertIsNotNone(leader_pid)
            self.assertIsNotNone(owned_pgid)
            child_pid = int(Path(child_pid_path).read_text(encoding="utf-8").strip())
            self.assertNotEqual(child_pid, leader_pid)
            self.assertTrue(
                any(pgid == owned_pgid and sig == signal.SIGKILL for pgid, sig in killpg_calls)
            )
            self.assertIs(result.owned_process_group_gone, True)
            self.assertTrue(result.timeout)
            _assert_pid_gone(leader_pid)
            _assert_pid_gone(child_pid)
            _assert_pgroup_gone(owned_pgid)
        finally:
            Path(child_pid_path).unlink(missing_ok=True)

    def test_unraisablehook_resource_warning_gate(self) -> None:
        unraisable: list[object] = []
        old_hook = sys.unraisablehook

        def capture_unraisable(args: object) -> None:
            unraisable.append(args)

        sys.unraisablehook = capture_unraisable
        try:
            result = run_bounded_subprocess(
                [sys.executable, "-c", "print('clean')"],
                hard_deadline_monotonic=_deadline_after(2.0),
            )
            self.assertEqual(result.returncode, 0)
            gc.collect()
        finally:
            sys.unraisablehook = old_hook
        resource_warnings = [
            item
            for item in unraisable
            if getattr(item, "exc_type", None) is ResourceWarning
        ]
        self.assertEqual(resource_warnings, [])

    def test_real_stream_read_error_without_mocking_communicate(self) -> None:
        with self.assertRaises((OSError, subprocess.TimeoutExpired, BoundedSubprocessOverflow)) as ctx:
            run_bounded_subprocess(
                [
                    sys.executable,
                    "-c",
                    "import sys, time; time.sleep(0.05); "
                    "sys.stdout.write('x' * 100000); sys.stdout.flush(); time.sleep(5)",
                ],
                hard_deadline_monotonic=_deadline_after(0.35),
                max_capture_bytes=1024,
            )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertTrue(result.reaped or result.retained_in_reaper)

    def test_nonzero_ps_returns_hold(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["ps", "-ax", "-o", "pid=,comm=,args="],
                returncode=1,
                stderr="ps failed",
            ),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("process enumeration", detail)

    def test_explicit_empty_contract_fails_closed_supervision_deadlines(self) -> None:
        with self.assertRaises(D9cSupervisionContractError):
            d9c_supervision_deadlines_from_probe_contract({})

    def test_none_contract_loads_default_supervision_deadlines(self) -> None:
        parsed = d9c_supervision_deadlines_from_probe_contract(None)
        validate_d9c_supervision_deadlines(parsed)

    def test_sha256sums_excludes_itself_and_artifact_hashes(self) -> None:
        sums_path = self.EVIDENCE_DIR / "SHA256SUMS"
        self.assertTrue(sums_path.is_file())
        lines = sums_path.read_text(encoding="utf-8").splitlines()
        basenames = [line.split(None, 1)[1].strip() for line in lines if line.strip()]
        self.assertNotIn("SHA256SUMS", basenames)
        self.assertNotIn("artifact-hashes.json", basenames)
        expected = {
            "README.md",
            "adversarial-review-record.json",
            "eleventh-red-batch-truncated-output.txt",
            "eleventh-red-per-test/test_group_observe_fake_clock_not_progressing.txt",
            "eleventh-red-per-test/test_kqueue_registration_failure_closes_kqueue.txt",
            "eleventh-red-per-test/test_original_exception_identity_when_group_not_gone.txt",
            "eleventh-red-per-test/test_preflight_launch_ok_deadline_hold.txt",
            "eleventh-red-per-test/test_shutdown_returns_true_when_daemon_terminated.txt",
            "eleventh-red-test-output.txt",
            "eleventh-red-test-summary.json",
            "green-broader-output.txt",
            "green-test-output.txt",
            "green-test-summary.json",
            "historical-rejection-record.json",
            "parent-behavioral-red-test-output.txt",
            "red-test-output.txt",
            "red-test-summary.json",
            "slice-record.json",
        }
        self.assertEqual(set(basenames), expected)

    def test_artifact_hashes_includes_sha256sums_excludes_self(self) -> None:
        import hashlib
        import json

        evidence = self.EVIDENCE_DIR
        hashes_path = evidence / "artifact-hashes.json"
        payload = json.loads(hashes_path.read_text(encoding="utf-8"))
        self.assertNotIn("artifact-hashes.json", payload["files"])
        self.assertIn("SHA256SUMS", payload["files"])
        sums_digest = hashlib.sha256(
            (evidence / "SHA256SUMS").read_bytes()
        ).hexdigest()
        self.assertEqual(payload["files"]["SHA256SUMS"], sums_digest)

    def test_preflight_deadline_exceeded_copies_executor_result(self) -> None:
        from d9c_subprocess_budget import run_preflight_subprocess

        deadline = PreflightDeadline(deadline_monotonic=time.monotonic() + 0.2)
        with self.assertRaises(PreflightDeadlineExceeded) as ctx:
            run_preflight_subprocess(
                [sys.executable, "-c", "import time; time.sleep(5)"],
                deadline=deadline,
            )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertTrue(result.timeout)


class SeventhReviewExecutorTests(IsolatedReaperTestCase):
    EVIDENCE_DIR = ROOT / (
        "oracle/0001/evidence/"
        "2026-08-27T052800Z-0020-rev47-d9c-p0-slice1-subprocess-deadlines"
    )

    def test_bounded_executor_source_has_no_internal_ps_observer(self) -> None:
        import ast

        path = ROOT / "scripts/d9c_subprocess_budget.py"
        tree = ast.parse(path.read_text(encoding="utf-8"))
        offenders: list[str] = []
        for node in ast.walk(tree):
            if not isinstance(node, ast.Call):
                continue
            func = node.func
            name = None
            if isinstance(func, ast.Attribute) and isinstance(func.value, ast.Name):
                if func.value.id == "subprocess" and func.attr in ("run", "check_output"):
                    name = f"subprocess.{func.attr}"
            if name is not None:
                offenders.append(name)
        self.assertEqual(offenders, [])

    def test_permission_error_not_group_gone(self) -> None:
        with mock.patch("d9c_subprocess_budget.os.killpg", side_effect=PermissionError):
            gone, status = _owned_process_group_gone(424242)
        self.assertIs(gone, False)
        self.assertEqual(status, "permission_denied")

    def test_live_group_not_gone(self) -> None:
        gone, status = _owned_process_group_gone(os.getpgrp())
        self.assertIs(gone, False)
        self.assertEqual(status, "live")

    def test_sigkill_before_first_popen_wait_on_leader_exit(self) -> None:
        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            child_pid_path = tmp.name
        script = (
            "import os, sys, time, signal\n"
            "pid = os.fork()\n"
            "if pid == 0:\n"
            "    signal.signal(signal.SIGHUP, signal.SIG_IGN)\n"
            f"    open({child_pid_path!r}, 'w').write(str(os.getpid()))\n"
            "    time.sleep(60)\n"
            "    sys.exit(0)\n"
            "sys.stdout.close()\n"
            "sys.stderr.close()\n"
            "os._exit(0)\n"
        )
        wait_started = False
        sigkill_before_wait: list[bool] = []
        original_wait = subprocess.Popen.wait
        original_killpg = os.killpg

        def tracking_wait(self_proc, timeout=None):
            nonlocal wait_started
            wait_started = True
            return original_wait(self_proc, timeout=timeout)

        def tracking_killpg(pgid, sig):
            if sig == signal.SIGKILL:
                sigkill_before_wait.append(not wait_started)
            return original_killpg(pgid, sig)

        try:
            started = time.monotonic()
            with mock.patch.object(subprocess.Popen, "wait", tracking_wait):
                with mock.patch("os.killpg", side_effect=tracking_killpg):
                    with self.assertRaises(subprocess.TimeoutExpired):
                        run_bounded_subprocess(
                            [sys.executable, "-c", script],
                            hard_deadline_monotonic=_deadline_after(
                                LEADER_GROUP_TEST_HARD_SECONDS
                            ),
                            cleanup_reserve_seconds=LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS,
                        )
            elapsed = time.monotonic() - started
            work_deadline = (
                LEADER_GROUP_TEST_HARD_SECONDS
                - LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS
            )
            self.assertGreaterEqual(elapsed, work_deadline * 0.85)
            self.assertLessEqual(
                elapsed,
                LEADER_GROUP_TEST_HARD_SECONDS + 0.05,
            )
            self.assertTrue(sigkill_before_wait)
            self.assertTrue(all(sigkill_before_wait))
        finally:
            Path(child_pid_path).unlink(missing_ok=True)

    def test_delayed_observer_cannot_exceed_hard_deadline_or_succeed_with_descendant(
        self,
    ) -> None:
        script = (
            "import os, sys, time, signal\n"
            "pid = os.fork()\n"
            "if pid == 0:\n"
            "    signal.signal(signal.SIGHUP, signal.SIG_IGN)\n"
            "    sys.stdout.close()\n"
            "    sys.stderr.close()\n"
            "    time.sleep(60)\n"
            "    sys.exit(0)\n"
            "sys.stdout.close()\n"
            "sys.stderr.close()\n"
            "os._exit(0)\n"
        )
        hard = _deadline_after(DELAYED_OBSERVER_TEST_HARD_SECONDS)
        started = time.monotonic()
        with self.assertRaises(subprocess.TimeoutExpired) as ctx:
            run_bounded_subprocess(
                [sys.executable, "-c", script],
                hard_deadline_monotonic=hard,
                cleanup_reserve_seconds=LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS,
            )
        elapsed = time.monotonic() - started
        work_deadline = (
            DELAYED_OBSERVER_TEST_HARD_SECONDS
            - LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS
        )
        self.assertGreaterEqual(elapsed, work_deadline * 0.85)
        self.assertLessEqual(
            elapsed,
            DELAYED_OBSERVER_TEST_HARD_SECONDS + 0.05,
        )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertTrue(result.timeout)
        self.assertIs(result.owned_process_group_gone, True)

    def test_original_eio_and_cleanup_runtime_error_telemetry(self) -> None:
        with mock.patch("d9c_subprocess_budget.subprocess.Popen") as popen:
            proc = _mock_executor_proc(8888)
            popen.return_value = proc
            with mock.patch(
                "d9c_subprocess_budget._verify_owned_session",
                return_value=8888,
            ):
                with mock.patch("d9c_subprocess_budget._DarwinProcessExitAnchor"):
                    with mock.patch(
                        "d9c_subprocess_budget._bounded_communicate",
                        side_effect=OSError(errno.EIO, "read failed"),
                    ):
                        with mock.patch(
                            "d9c_subprocess_budget._wait_proc_clamped",
                            side_effect=RuntimeError("cleanup wait failed"),
                        ):
                            with self.assertRaises(OSError) as ctx:
                                run_bounded_subprocess(
                                    [sys.executable, "-c", "print('x')"],
                                    hard_deadline_monotonic=_deadline_after(10.0),
                                )
        result = ctx.exception.executor_result
        self.assertEqual(result.original_exception_type, "OSError")
        self.assertEqual(result.cleanup_exception_type, "RuntimeError")
        proc.returncode = 1

    def test_forced_unreaped_retention_later_reap_zero_unraisable(self) -> None:
        unraisable: list[object] = []
        old_hook = sys.unraisablehook

        def capture_unraisable(args: object) -> None:
            unraisable.append(args)

        sys.unraisablehook = capture_unraisable
        wait_calls = [0]
        from d9c_subprocess_budget import _wait_proc_clamped as original_wait_fn

        original_wait_clamped = original_wait_fn

        def flaky_wait(proc, **kwargs):
            wait_calls[0] += 1
            if wait_calls[0] == 1:
                raise subprocess.TimeoutExpired(proc.args, 0)
            return original_wait_clamped(proc, **kwargs)

        try:
            with mock.patch(
                "d9c_subprocess_budget._wait_proc_clamped",
                side_effect=flaky_wait,
            ):
                with self.assertRaises(subprocess.SubprocessError):
                    run_bounded_subprocess(
                        [sys.executable, "-c", "import time; time.sleep(30)"],
                        hard_deadline_monotonic=_deadline_after(0.4),
                    )
            deadline = time.monotonic() + REAPER_DRAIN_SECONDS
            while (
                self._isolated_reaper.active_slot_count() > 0
                and time.monotonic() < deadline
            ):
                time.sleep(0.05)
            self.assertEqual(self._isolated_reaper.active_slot_count(), 0)
            gc.collect()
        finally:
            sys.unraisablehook = old_hook
        resource_warnings = [
            item
            for item in unraisable
            if getattr(item, "exc_type", None) is ResourceWarning
        ]
        self.assertEqual(resource_warnings, [])

    def test_runtime_get_type_hints_preflight_deadline(self) -> None:
        import typing
        from typing import Mapping, Optional, Sequence

        import d9c_live_attribution_probe as probe_mod
        import d9c_probe_execution_preflight as preflight_mod
        import d9c_subprocess_budget as budget_mod

        self.assertEqual(
            preflight_mod.check_probe_no_concurrent_heavy_job.__annotations__[
                "preflight_deadline"
            ],
            "PreflightDeadline",
        )
        self.assertEqual(
            probe_mod.preflight_probe_launch.__annotations__["preflight_deadline"],
            "PreflightDeadline",
        )
        hints = typing.get_type_hints(
            budget_mod.run_preflight_subprocess,
            globalns={
                **vars(budget_mod),
                "Optional": Optional,
                "Mapping": Mapping,
                "Sequence": Sequence,
            },
        )
        self.assertIs(hints["deadline"], budget_mod.PreflightDeadline)

    def test_live_heavy_build_processes_catches_subprocess_error_hold(self) -> None:
        exc = subprocess.SubprocessError("executor failed")
        exc.executor_result = _completed(["ps", "-ax"], returncode=1)  # type: ignore[attr-defined]
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=exc,
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("process enumeration unavailable", detail)
        self.assertIn("executor_telemetry", detail)

    def test_sha256sums_excludes_itself_and_artifact_hashes(self) -> None:
        sums_path = self.EVIDENCE_DIR / "SHA256SUMS"
        self.assertTrue(sums_path.is_file())
        lines = sums_path.read_text(encoding="utf-8").splitlines()
        basenames = [line.split(None, 1)[1].strip() for line in lines if line.strip()]
        self.assertNotIn("SHA256SUMS", basenames)
        self.assertNotIn("artifact-hashes.json", basenames)


class EighthReviewExecutorTests(IsolatedReaperTestCase):
    EVIDENCE_DIR = ROOT / (
        "oracle/0001/evidence/"
        "2026-08-27T052800Z-0020-rev47-d9c-p0-slice1-subprocess-deadlines"
    )

    def test_observe_communication_complete_has_no_side_effects(self) -> None:
        import ast

        path = ROOT / "scripts/d9c_subprocess_budget.py"
        tree = ast.parse(path.read_text(encoding="utf-8"))
        offenders: list[str] = []
        for node in ast.walk(tree):
            if isinstance(node, ast.FunctionDef) and node.name == "_observe_communication_complete":
                for child in ast.walk(node):
                    if isinstance(child, ast.Call) and isinstance(child.func, ast.Attribute):
                        if child.func.attr in ("wait", "killpg", "kill"):
                            offenders.append(child.func.attr)
        self.assertEqual(offenders, [])
        with mock.patch("d9c_subprocess_budget.os.killpg") as killpg:
            self.assertTrue(
                _observe_communication_complete(
                    stdout_eof=True,
                    stderr_eof=True,
                    leader_exit_observed=True,
                    owned_pgid=None,
                )
            )
            killpg.assert_not_called()

    def test_no_killpg_after_first_popen_wait(self) -> None:
        wait_started = False
        sigkill_after_wait: list[bool] = []
        original_wait = subprocess.Popen.wait
        original_killpg = os.killpg

        def tracking_wait(self_proc, timeout=None):
            nonlocal wait_started
            wait_started = True
            return original_wait(self_proc, timeout=timeout)

        def tracking_killpg(pgid, sig):
            if sig == signal.SIGKILL:
                sigkill_after_wait.append(wait_started)
            return original_killpg(pgid, sig)

        with mock.patch.object(subprocess.Popen, "wait", tracking_wait):
            with mock.patch("os.killpg", side_effect=tracking_killpg):
                with self.assertRaises(subprocess.TimeoutExpired):
                    run_bounded_subprocess(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        hard_deadline_monotonic=_deadline_after(0.35),
                        cleanup_reserve_seconds=0.1,
                    )
        self.assertFalse(any(sigkill_after_wait))

    def test_cleanup_timeout_requires_group_gone(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget._owned_process_group_gone",
            return_value=(False, "live"),
        ):
            with self.assertRaises(subprocess.TimeoutExpired) as ctx:
                run_bounded_subprocess(
                    [sys.executable, "-c", "import time; time.sleep(60)"],
                    hard_deadline_monotonic=_deadline_after(0.35),
                    cleanup_reserve_seconds=0.1,
                )
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertIs(result.owned_process_group_gone, False)

    def test_keyboard_interrupt_cleanup_telemetry(self) -> None:
        with mock.patch("d9c_subprocess_budget.subprocess.Popen") as popen:
            proc = _mock_executor_proc(7777)
            popen.return_value = proc
            with mock.patch(
                "d9c_subprocess_budget._verify_owned_session",
                return_value=7777,
            ):
                with mock.patch("d9c_subprocess_budget._DarwinProcessExitAnchor"):
                    with mock.patch(
                        "d9c_subprocess_budget._bounded_communicate",
                        side_effect=KeyboardInterrupt("stop"),
                    ):
                        with self.assertRaises(KeyboardInterrupt) as ctx:
                            run_bounded_subprocess(
                                [sys.executable, "-c", "print('x')"],
                                hard_deadline_monotonic=_deadline_after(10.0),
                            )
        result = ctx.exception.executor_result
        self.assertEqual(result.original_exception_type, "KeyboardInterrupt")
        self.assertTrue(
            result.cleanup_stage_errors
            or result.signal_action is not None
            or result.reaped is not None
        )
        self.assertIsInstance(result, BoundedSubprocessResult)

    def test_cleanup_stage_error_aggregation(self) -> None:
        with mock.patch("d9c_subprocess_budget.subprocess.Popen") as popen:
            proc = _mock_executor_proc(8888)
            popen.return_value = proc
            with mock.patch(
                "d9c_subprocess_budget._verify_owned_session",
                return_value=8888,
            ):
                with mock.patch("d9c_subprocess_budget._DarwinProcessExitAnchor"):
                    with mock.patch(
                        "d9c_subprocess_budget._bounded_communicate",
                        side_effect=OSError(errno.EIO, "read failed"),
                    ):
                        with mock.patch(
                            "d9c_subprocess_budget._wait_proc_clamped",
                            side_effect=RuntimeError("cleanup wait failed"),
                        ):
                            with self.assertRaises(OSError) as ctx:
                                run_bounded_subprocess(
                                    [sys.executable, "-c", "print('x')"],
                                    hard_deadline_monotonic=_deadline_after(10.0),
                                )
        result = ctx.exception.executor_result
        stages = {entry["stage"] for entry in result.cleanup_stage_errors}
        self.assertIn("wait", stages)
        self.assertEqual(result.original_exception_type, "OSError")
        proc.returncode = 1

    def test_ninth_admission_rejected_before_popen(self) -> None:
        reserved: list[object] = []
        admission_deadline = time.monotonic() + 60.0
        for _ in range(8):
            reserved.append(
                self._isolated_reaper.reserve_slot(
                    admission_deadline_monotonic=admission_deadline,
                    monotonic_now=time.monotonic,
                )
            )
        try:
            with mock.patch("d9c_subprocess_budget.subprocess.Popen") as popen:
                with self.assertRaises(ExecutorAdmissionRejected):
                    run_bounded_subprocess(
                        [sys.executable, "-c", "print('admission')"],
                        hard_deadline_monotonic=_deadline_after(2.0),
                    )
                popen.assert_not_called()
        finally:
            for slot in reserved:
                self._isolated_reaper.release_slot(slot)

    def test_stream_read_error_real_closed_pipe(self) -> None:
        fd = os.open(os.devnull, os.O_WRONLY)
        with os.fdopen(fd, "rb", closefd=True) as stream:
            status, _piece, err = _read_one_chunk(stream)
        self.assertEqual(status, StreamReadStatus.ERROR)
        self.assertIsInstance(err, OSError)

    def test_preflight_final_hook_deadline_hold(self) -> None:
        from d9c_live_attribution_probe import ExecutionPreflightDeps

        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=30.0)

        def slow_resources() -> tuple[bool, str]:
            clock.advance(31.0)
            return True, ""

        deps = ExecutionPreflightDeps(
            check_resources=slow_resources,
            check_closed_closure=lambda *_a, **_k: (True, ""),
            check_sandbox_config=lambda: (True, ""),
            check_no_concurrent_heavy_job=lambda: (True, ""),
            check_stripped_env=lambda _env: (True, ""),
        )
        with mock.patch(
            "d9c_live_attribution_probe.preflight_probe_launch",
            return_value=mock.Mock(
                launch_decision="LAUNCH_OK",
                output_absent_proven=True,
                drv_path="/nix/store/x.drv",
                drv_token="tok",
                client_argv=["nix", "build"],
                detail="ok",
                outcome=None,
            ),
        ):
            with mock.patch(
                "d9c_live_attribution_probe.load_execution_review",
                return_value={"execution_permitted": False},
            ):
                with mock.patch(
                    "d9c_live_attribution_probe.verify_execution_review",
                    return_value=(True, ""),
                ):
                    with mock.patch(
                        "d9c_probe_execution_preflight.build_default_execution_preflight_deps",
                        return_value=deps,
                    ):
                        result = preflight_probe_execution(
                            ROOT / "oracle/0001/evidence/fake",
                            load_probe_contract(),
                            monotonic_now=clock,
                        )
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertIn("deadline exceeded", result.detail)

    def test_preflight_ps_empty_output_hold(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["ps", "-ax"], stdout=""),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("empty output", detail)

    def test_preflight_ps_malformed_rows_hold(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["ps", "-ax"],
                stdout="not-a-valid-row\nalso-bad\n",
            ),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("malformed", detail)

    def test_preflight_ps_mixed_valid_and_malformed_hold(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(
                ["ps", "-ax"],
                stdout="    1 launchd\nnot-a-valid-row\n",
            ),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("malformed", detail)

    def test_preflight_ps_row_overflow_hold(self) -> None:
        rows = "\n".join("    1 launchd\n" for _ in range(MAX_PS_OUTPUT_ROWS + 1))
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["ps", "-ax"], stdout=rows),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("bounds exceeded", detail)

    def test_preflight_ps_parse_deadline_hold(self) -> None:
        clock = FakeClock(0.0)

        def _expired_now() -> float:
            clock.advance(1.0)
            return clock()

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["ps", "-ax"], stdout="    1 launchd\n"),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=PreflightDeadline(deadline_monotonic=0.5),
                monotonic_now=_expired_now,
            )
        self.assertFalse(ok)
        self.assertIn("deadline exceeded", detail)

    def test_preflight_ps_combined_capture_overflow_hold(self) -> None:
        half = MAX_PS_OUTPUT_BYTES // 2 + 1
        script = (
            "import sys\n"
            f"sys.stdout.write('x' * {half})\n"
            f"sys.stderr.write('y' * {half})\n"
        )
        with self.assertRaises(BoundedSubprocessOverflow):
            run_bounded_subprocess(
                [sys.executable, "-c", script],
                hard_deadline_monotonic=_deadline_after(10.0),
                max_capture_bytes=MAX_PS_OUTPUT_BYTES,
                combined_stream_capture=True,
            )

    def test_preflight_ps_oversized_hold(self) -> None:
        huge = "x" * (MAX_PS_OUTPUT_BYTES + 1)
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            return_value=_completed(["ps", "-ax"], stdout=huge),
        ):
            ok, detail = check_probe_no_concurrent_heavy_job(
                evidence_root=Path("/nonexistent"),
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(ok)
        self.assertIn("bounds exceeded", detail)

    def test_partial_deadline_contract_structured_error(self) -> None:
        with self.assertRaises(D9cSupervisionContractError) as ctx:
            d9c_supervision_deadlines_from_probe_contract(
                {"supervision_deadlines": {"wall_seconds": 180}}
            )
        self.assertIn("missing supervision_deadlines.", str(ctx.exception))

    def test_strict_deadline_elapsed(self) -> None:
        started = time.monotonic()
        with self.assertRaises(subprocess.TimeoutExpired):
            run_bounded_subprocess(
                [sys.executable, "-c", "import time; time.sleep(60)"],
                hard_deadline_monotonic=_deadline_after(0.3),
                cleanup_reserve_seconds=0.1,
            )
        elapsed = time.monotonic() - started
        self.assertGreaterEqual(elapsed, 0.2 * 0.85)
        self.assertLessEqual(elapsed, 0.3 + 0.05)


class NinthReviewExecutorTests(IsolatedReaperTestCase):
    def test_autonomous_drain_releases_slot_without_deadlock(self) -> None:
        run_bounded_subprocess(
            [sys.executable, "-c", "print('ok')"],
            hard_deadline_monotonic=_deadline_after(5.0),
        )
        deadline = time.monotonic() + REAPER_DRAIN_SECONDS
        while (
            self._isolated_reaper.active_slot_count() > 0
            and time.monotonic() < deadline
        ):
            time.sleep(0.05)
        self.assertEqual(self._isolated_reaper.active_slot_count(), 0)

    def test_already_returncoded_drain_no_deadlock(self) -> None:
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('done')"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        proc.wait(timeout=5.0)
        if proc.stdout is not None:
            proc.stdout.close()
        if proc.stderr is not None:
            proc.stderr.close()
        slot = self._isolated_reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        slot.proc = proc
        slot.owned_pgid = proc.pid
        self._isolated_reaper.retain_incomplete(
            proc,
            owned_pgid=proc.pid,
            slot=slot,
            monotonic_now=time.monotonic,
        )
        deadline = time.monotonic() + REAPER_DRAIN_SECONDS
        while (
            self._isolated_reaper.active_slot_count() > 0
            and time.monotonic() < deadline
        ):
            time.sleep(0.05)
        self.assertEqual(self._isolated_reaper.active_slot_count(), 0)

    def test_popen_failure_releases_slot(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget.subprocess.Popen",
            side_effect=OSError(errno.EMFILE, "too many open files"),
        ):
            with self.assertRaises(OSError):
                run_bounded_subprocess(
                    [sys.executable, "-c", "print('x')"],
                    hard_deadline_monotonic=_deadline_after(5.0),
                )
        self.assertEqual(self._isolated_reaper.active_slot_count(), 0)

    def test_group_live_retains_slot_and_record(self) -> None:
        retain_calls: list[bool] = []
        original_retain = self._isolated_reaper.retain_incomplete

        def track_retain(*args, **kwargs):
            retain_calls.append(True)
            return original_retain(*args, **kwargs)

        with mock.patch.object(
            self._isolated_reaper, "retain_incomplete", side_effect=track_retain
        ):
            with mock.patch(
                "d9c_subprocess_budget._owned_process_group_gone",
                return_value=(False, "live"),
            ):
                with self.assertRaises(subprocess.TimeoutExpired):
                    run_bounded_subprocess(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        hard_deadline_monotonic=_deadline_after(0.35),
                        cleanup_reserve_seconds=0.1,
                    )
        self.assertTrue(retain_calls)
        self.assertGreater(self._isolated_reaper.active_slot_count(), 0)

    def test_classify_preflight_ps_rejects_mixed_rows_directly(self) -> None:
        from d9c_probe_execution_preflight import _parse_ps_sample

        live, detail = classify_preflight_ps_output(
            "    1 launchd\nbad-row\n",
            parse_deadline_monotonic=time.monotonic() + 5.0,
            parse_sample=_parse_ps_sample,
            pid_alive=lambda _pid: True,
            is_heavy_client=lambda _c, _a: False,
        )
        self.assertIsNone(live)
        self.assertIn("malformed", detail)


class TenthReviewExecutorTests(IsolatedReaperTestCase):
    def test_already_returncoded_cleanup_sends_zero_signals(self) -> None:
        killpg_calls: list[tuple[int, int]] = []
        original_killpg = os.killpg

        def tracking_killpg(pgid, sig):
            if sig != 0:
                killpg_calls.append((pgid, sig))
            return original_killpg(pgid, sig)

        proc = subprocess.Popen(
            [sys.executable, "-c", "print('done')"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        proc.wait(timeout=5.0)
        if proc.stdout is not None:
            proc.stdout.close()
        if proc.stderr is not None:
            proc.stderr.close()
        with mock.patch("os.killpg", side_effect=tracking_killpg):
            outcome = _run_owned_cleanup(
                proc,
                owned_pgid=proc.pid,
                anchor=None,
                hard_deadline_monotonic=time.monotonic() + 5.0,
                monotonic_now=time.monotonic,
                sleeper=time.sleep,
                abnormal=True,
                leader_exit_observed=True,
                reaper_slot=None,
            )
        self.assertEqual(outcome.returncode, 0)
        self.assertEqual(killpg_calls, [])

    def test_cleanup_stage_errors_aggregate_anchor_poll_failure(self) -> None:
        proc = _mock_executor_proc(7001)
        anchor = mock.Mock()
        anchor.poll_leader_exit.side_effect = RuntimeError("anchor poll failed")
        outcome = _run_owned_cleanup(
            proc,
            owned_pgid=7001,
            anchor=anchor,
            hard_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
            sleeper=time.sleep,
            abnormal=False,
            leader_exit_observed=False,
            reaper_slot=None,
        )
        stages = {entry["stage"] for entry in outcome.stage_errors}
        self.assertIn("anchor_poll", stages)

    def test_cleanup_stage_errors_aggregate_wait_failure(self) -> None:
        proc = _mock_executor_proc(7002)
        with mock.patch(
            "d9c_subprocess_budget._wait_proc_clamped",
            side_effect=RuntimeError("wait failed"),
        ):
            outcome = _run_owned_cleanup(
                proc,
                owned_pgid=7002,
                anchor=mock.Mock(poll_leader_exit=mock.Mock(return_value=False)),
                hard_deadline_monotonic=time.monotonic() + 5.0,
                monotonic_now=time.monotonic,
                sleeper=time.sleep,
                abnormal=True,
                leader_exit_observed=False,
                reaper_slot=None,
            )
        stages = {entry["stage"] for entry in outcome.stage_errors}
        self.assertIn("wait", stages)

    def test_verify_failure_after_popen_keeps_counted_slot(self) -> None:
        with mock.patch("d9c_subprocess_budget.subprocess.Popen") as popen:
            proc = _mock_executor_proc(7100)
            proc.returncode = None
            popen.return_value = proc
            with mock.patch(
                "d9c_subprocess_budget._verify_owned_session",
                side_effect=subprocess.SubprocessError("session invalid"),
            ):
                with mock.patch(
                    "d9c_subprocess_budget._wait_proc_clamped",
                    side_effect=subprocess.TimeoutExpired(proc.args, 0),
                ):
                    with self.assertRaises(subprocess.SubprocessError):
                        run_bounded_subprocess(
                            [sys.executable, "-c", "print('x')"],
                            hard_deadline_monotonic=_deadline_after(5.0),
                        )
        self.assertEqual(self._isolated_reaper.active_slot_count(), 1)
        self.assertTrue(self._isolated_reaper.incomplete_slot_count() >= 1)

    def test_admission_denied_while_slot_held_by_incomplete_child(self) -> None:
        extra_slots: list[object] = []
        slot = self._isolated_reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 60.0,
            monotonic_now=time.monotonic,
        )
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(60)"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        self._isolated_reaper.retain_incomplete(
            proc,
            owned_pgid=proc.pid,
            slot=slot,
            monotonic_now=time.monotonic,
        )
        try:
            for _ in range(7):
                extra_slots.append(
                    self._isolated_reaper.reserve_slot(
                        admission_deadline_monotonic=time.monotonic() + 60.0,
                        monotonic_now=time.monotonic,
                    )
                )
            with self.assertRaises(ExecutorAdmissionRejected):
                run_bounded_subprocess(
                    [sys.executable, "-c", "print('blocked')"],
                    hard_deadline_monotonic=_deadline_after(2.0),
                )
        finally:
            for extra in extra_slots:
                self._isolated_reaper.release_slot(extra)
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            proc.wait(timeout=2.0)
            if proc.stdout is not None:
                proc.stdout.close()
            if proc.stderr is not None:
                proc.stderr.close()

    def test_concurrent_retain_during_drain_preserves_slot(self) -> None:
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(2)"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        slot = self._isolated_reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 10.0,
            monotonic_now=time.monotonic,
        )
        self._isolated_reaper.retain_incomplete(
            proc,
            owned_pgid=proc.pid,
            slot=slot,
            monotonic_now=time.monotonic,
        )
        self._isolated_reaper._drain_once(
            work_deadline_monotonic=time.monotonic() + 0.01,
            monotonic_now=time.monotonic,
        )
        self._isolated_reaper.retain_incomplete(
            proc,
            owned_pgid=proc.pid,
            slot=slot,
            monotonic_now=time.monotonic,
        )
        self.assertIn(slot, self._isolated_reaper._slots)
        self.assertTrue(slot.incomplete)
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        proc.wait(timeout=2.0)
        if proc.stdout is not None:
            proc.stdout.close()
        if proc.stderr is not None:
            proc.stderr.close()

    def test_reserve_slot_lock_contention_bounded(self) -> None:
        reaper = _AutonomousReaper(start_daemon=False)
        hold = threading.Event()
        started = threading.Event()

        def blocker() -> None:
            reaper._lock.acquire()
            started.set()
            hold.wait(timeout=2.0)
            reaper._lock.release()

        thread = threading.Thread(target=blocker)
        thread.start()
        started.wait(timeout=2.0)
        t0 = time.monotonic()
        try:
            with self.assertRaises(ExecutorAdmissionRejected):
                reaper.reserve_slot(
                    admission_deadline_monotonic=t0 + 0.05,
                    monotonic_now=time.monotonic,
                )
        finally:
            hold.set()
            thread.join(timeout=2.0)
            self.assertTrue(reaper.shutdown())
        elapsed = time.monotonic() - t0
        self.assertGreaterEqual(elapsed, 0.04)
        self.assertLessEqual(elapsed, 0.2)

    def test_preflight_lease_read_deadline_hold(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.01)
        with tempfile.TemporaryDirectory() as tmp:
            leases = Path(tmp) / "leases.json"
            leases.write_text(
                json.dumps(
                    {
                        "leases": [
                            {
                                "status": "active",
                                "goal_id": "0020-foo",
                                "run_id": "x",
                            }
                        ]
                    }
                ),
                encoding="utf-8",
            )
            original_read = Path.read_text

            def selective_read(self, *args, **kwargs):
                if self.resolve() == leases.resolve():
                    clock.advance(0.02)
                    return '{"leases": []}'
                return original_read(self, *args, **kwargs)

            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                return_value=_completed(["ps", "-ax"], stdout="    1 launchd\n"),
            ):
                with mock.patch.object(Path, "read_text", selective_read):
                    ok, detail = check_probe_no_concurrent_heavy_job(
                        evidence_root=Path("/nonexistent"),
                        leases_path=leases,
                        preflight_deadline=deadline,
                        monotonic_now=clock,
                    )
        self.assertFalse(ok)
        self.assertIn("deadline exceeded", detail)

    def test_preflight_disk_usage_deadline_hold(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.01)

        def slow_disk(*_a, **_k):
            clock.advance(0.02)
            return mock.Mock(free=10**12, total=10**13, used=0)

        with mock.patch(
            "d9c_probe_execution_preflight.physical_memory_used_fraction",
            return_value=0.1,
        ):
            with mock.patch("shutil.disk_usage", side_effect=slow_disk):
                ok, detail = check_probe_resources(
                    preflight_deadline=deadline,
                    monotonic_now=clock,
                )
        self.assertFalse(ok)
        self.assertIn("deadline exceeded", detail)

    def test_fake_clock_communicate_fails_closed_without_spin(self) -> None:
        # 2026-09-29: the communicate phase must not spin when the (fake)
        # deadline cannot advance, but the injected sleeper is shared with
        # cleanup, which legitimately waits for SIGKILL to take effect.
        # Counting both phases together flaked under load (iterations=1
        # when the kernel was slow to report exit). Spy the phases
        # separately: communicate must sleep zero times, while cleanup
        # must still kill and reap (proven via the attached result).
        clock = FakeClock(10.0)
        communicate_iterations = [0]
        cleanup_iterations = [0]

        def counting_sleep(_seconds: float) -> None:
            communicate_iterations[0] += 1

        def cleanup_sleep(_seconds: float) -> None:
            cleanup_iterations[0] += 1

        import d9c_subprocess_budget as budget_mod

        real_run_owned_cleanup = budget_mod._run_owned_cleanup

        def cleanup_spy(*args, **kwargs):
            kwargs["sleeper"] = cleanup_sleep
            return real_run_owned_cleanup(*args, **kwargs)

        with mock.patch(
            "d9c_subprocess_budget._run_owned_cleanup", side_effect=cleanup_spy
        ):
            with self.assertRaises(subprocess.TimeoutExpired) as ctx:
                run_bounded_subprocess(
                    [sys.executable, "-c", "import time; time.sleep(60)"],
                    hard_deadline_monotonic=15.0,
                    cleanup_reserve_seconds=0.1,
                    monotonic_now=clock,
                    sleeper=counting_sleep,
                )
        self.assertEqual(communicate_iterations[0], 0)
        result = getattr(ctx.exception, "executor_result", None)
        self.assertIsNotNone(result)
        self.assertTrue(result.timeout)
        self.assertTrue(result.reaped)
        self.assertIsNotNone(result.signal_action)


class EleventhReviewExecutorTests(IsolatedReaperTestCase):
    def test_original_exception_identity_when_group_not_gone(self) -> None:
        original = RuntimeError("original-failure")
        with mock.patch(
            "d9c_subprocess_budget._bounded_communicate",
            side_effect=original,
        ):
            with mock.patch(
                "d9c_subprocess_budget._owned_process_group_gone",
                return_value=(False, "live"),
            ):
                with self.assertRaises(RuntimeError) as ctx:
                    run_bounded_subprocess(
                        [sys.executable, "-c", "print('x')"],
                        hard_deadline_monotonic=_deadline_after(2.0),
                    )
        self.assertIs(ctx.exception, original)
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        self.assertIsNotNone(result.child_pid)
        self.assertFalse(result.owned_process_group_gone)

    def test_cleanup_synthesizes_only_when_original_none(self) -> None:
        with mock.patch(
            "d9c_subprocess_budget._owned_process_group_gone",
            return_value=(False, "live"),
        ):
            with self.assertRaises(subprocess.TimeoutExpired) as ctx:
                run_bounded_subprocess(
                    [sys.executable, "-c", "import time; time.sleep(60)"],
                    hard_deadline_monotonic=_deadline_after(0.15),
                    cleanup_reserve_seconds=0.05,
                )
        self.assertIsInstance(ctx.exception.executor_result, BoundedSubprocessResult)

    def test_stdout_close_failure_still_closes_stderr(self) -> None:
        proc = _mock_executor_proc(7202)
        stdout = proc.stdout
        stderr = proc.stderr

        def fail_stdout_close(_stream: object) -> bool:
            raise OSError("stdout close failed")

        with mock.patch(
            "d9c_subprocess_budget._close_stream",
            side_effect=lambda stream: (
                fail_stdout_close(stream)
                if stream is stdout
                else True
            ),
        ):
            outcome = _run_owned_cleanup(
                proc,
                owned_pgid=7202,
                anchor=None,
                hard_deadline_monotonic=time.monotonic() + 5.0,
                monotonic_now=time.monotonic,
                sleeper=time.sleep,
                abnormal=False,
                leader_exit_observed=True,
                reaper_slot=None,
            )
        stages = {entry["stage"] for entry in outcome.stage_errors}
        self.assertIn("stdout_close", stages)
        self.assertTrue(outcome.stderr_closed)
        self.assertIsNone(proc.stderr)

    def test_kqueue_registration_failure_closes_kqueue(self) -> None:
        import select

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")
        closed: list[bool] = []

        class TrackingKqueue:
            def control(self, *_a, **_k):
                raise OSError("registration failed")

            def close(self) -> None:
                closed.append(True)

        with mock.patch.object(select, "kqueue", return_value=TrackingKqueue()):
            with self.assertRaises(OSError):
                from d9c_subprocess_budget import _DarwinProcessExitAnchor

                _DarwinProcessExitAnchor(12345)
        self.assertEqual(closed, [True])

    def test_group_observe_fake_clock_not_progressing(self) -> None:
        clock = FakeClock(0.0)
        with mock.patch(
            "d9c_subprocess_budget._owned_process_group_gone",
            return_value=(False, "live"),
        ):
            gone, status = _observe_group_gone_until(
                99999,
                sample_until_monotonic=1.0,
                monotonic_now=clock,
                sleeper=lambda _seconds: None,
            )
        self.assertIsNone(gone)
        self.assertEqual(status, "clock_not_progressing")

    def test_preflight_leases_is_file_deadline_before_read(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.01)
        with tempfile.TemporaryDirectory() as tmp:
            leases = Path(tmp) / "leases.json"
            leases.write_text('{"leases": []}', encoding="utf-8")
            calls: list[str] = []

            def tracking_is_file(self) -> bool:
                if self.resolve() == leases.resolve():
                    calls.append("is_file")
                    clock.advance(0.02)
                    return True
                return Path.is_file(self)

            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                return_value=_completed(["ps", "-ax"], stdout="    1 launchd\n"),
            ):
                with mock.patch.object(Path, "is_file", tracking_is_file):
                    ok, detail = check_probe_no_concurrent_heavy_job(
                        evidence_root=Path("/nonexistent"),
                        leases_path=leases,
                        preflight_deadline=deadline,
                        monotonic_now=clock,
                    )
        self.assertFalse(ok)
        self.assertIn("deadline exceeded", detail)
        self.assertEqual(calls, ["is_file"])

    def test_preflight_launch_ok_deadline_hold(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=1.0)
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            (evidence / "AUTHORIZED").write_text("", encoding="utf-8")
            (evidence / "authorized.json").write_text("{}", encoding="utf-8")

            def absent_then_expire(*_a, **_k):
                clock.advance(2.0)
                return mock.Mock(
                    output_absent_proven=True,
                    outcome=None,
                    detail="",
                )

            with mock.patch(
                "d9c_live_attribution_probe.preflight_probe_output_absent",
                side_effect=absent_then_expire,
            ):
                result = preflight_probe_launch(
                    evidence,
                    load_probe_contract(CONTRACT_V3_PATH),
                    preflight_deadline=deadline,
                    monotonic_now=clock,
                )
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertIn("deadline exceeded", result.detail)

    def test_shutdown_returns_true_when_daemon_terminated(self) -> None:
        reaper = _AutonomousReaper(start_daemon=True)
        self.assertTrue(reaper.shutdown())

    def test_concurrent_retain_race_with_barrier_preserves_slot(self) -> None:
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(0.2)"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        slot = self._isolated_reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 10.0,
            monotonic_now=time.monotonic,
        )
        self._isolated_reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=proc.pid,
        )
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        proc.wait(timeout=2.0)
        if proc.stdout is not None:
            proc.stdout.close()
        if proc.stderr is not None:
            proc.stderr.close()
        self._isolated_reaper.retain_incomplete(
            proc,
            owned_pgid=proc.pid,
            slot=slot,
            monotonic_now=time.monotonic,
        )

        self._isolated_reaper._stop.set()
        if self._isolated_reaper._thread is not None:
            self._isolated_reaper._thread.join(timeout=2.0)

        pause = threading.Event()
        release = threading.Event()
        errors: list[BaseException] = []

        def before_removal() -> None:
            pause.set()
            if not release.wait(timeout=2.0):
                errors.append(TimeoutError("release wait timed out"))

        self._isolated_reaper._before_drain_removal = before_removal

        def retainer() -> None:
            try:
                if not pause.wait(timeout=2.0):
                    raise AssertionError("drain did not reach removal pause")
                self._isolated_reaper.retain_incomplete(
                    proc,
                    owned_pgid=proc.pid,
                    slot=slot,
                    monotonic_now=time.monotonic,
                )
            except BaseException as exc:
                errors.append(exc)
            finally:
                release.set()

        def drainer() -> None:
            try:
                self._isolated_reaper._drain_once(
                    work_deadline_monotonic=time.monotonic() + 2.0,
                    monotonic_now=time.monotonic,
                )
            except BaseException as exc:
                errors.append(exc)

        drain_thread = threading.Thread(target=drainer)
        retain_thread = threading.Thread(target=retainer)
        drain_thread.start()
        retain_thread.start()
        drain_thread.join(timeout=3.0)
        retain_thread.join(timeout=3.0)
        self.assertFalse(drain_thread.is_alive())
        self.assertFalse(retain_thread.is_alive())
        self.assertEqual(errors, [])
        self.assertIn(slot, self._isolated_reaper._slots)
        self.assertTrue(slot.incomplete)
        if not self._isolated_reaper.try_finalize(
            proc,
            owned_pgid=proc.pid,
            slot=slot,
            monotonic_now=time.monotonic,
        ):
            self._isolated_reaper.release_slot(slot)


class ThirteenthReviewExecutorTests(IsolatedReaperTestCase):
    def test_stdout_detach_failure_still_detaches_stderr(self) -> None:
        class DetachProc:
            def __init__(self) -> None:
                self._stdout = mock.Mock()
                self._stderr = mock.Mock()

            @property
            def stdout(self) -> object:
                return self._stdout

            @stdout.setter
            def stdout(self, value: object) -> None:
                if value is None:
                    raise RuntimeError("stdout assign failed")
                self._stdout = value

            @property
            def stderr(self) -> object:
                return self._stderr

            @stderr.setter
            def stderr(self, value: object) -> None:
                self._stderr = value

        proc = DetachProc()
        with mock.patch(
            "d9c_subprocess_budget._close_stream",
            return_value=True,
        ):
            closed_stdout, closed_stderr, errors = _detach_popen_streams(proc)  # type: ignore[arg-type]
        stages = {entry["stage"] for entry in errors}
        self.assertIn("stdout_detach", stages)
        self.assertTrue(closed_stderr)
        self.assertIsNone(proc.stderr)

    def test_kqueue_registration_preserves_original_when_close_raises(self) -> None:
        import select

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")
        original_exc = OSError("registration failed")

        class FailingKqueue:
            def control(self, *_a, **_k):
                raise original_exc

            def close(self) -> None:
                raise OSError("close failed")

        with mock.patch.object(select, "kqueue", return_value=FailingKqueue()):
            with self.assertRaises(OSError) as ctx:
                from d9c_subprocess_budget import (
                    _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR,
                    _DarwinProcessExitAnchor,
                )

                _DarwinProcessExitAnchor(12345)
        self.assertIs(ctx.exception, original_exc)
        stage_errors = getattr(ctx.exception, _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR, None)
        self.assertIsInstance(stage_errors, list)
        stages = {entry["stage"] for entry in stage_errors}
        self.assertIn("anchor_registration_close", stages)

    def test_run_bounded_subprocess_has_no_finally_try_finalize(self) -> None:
        import ast

        source = (ROOT / "scripts/d9c_subprocess_budget.py").read_text(
            encoding="utf-8"
        )
        tree = ast.parse(source)
        func_node = next(
            (
                node
                for node in tree.body
                if isinstance(node, ast.FunctionDef)
                and node.name == "run_bounded_subprocess"
            ),
            None,
        )
        self.assertIsNotNone(func_node)
        for node in ast.walk(func_node):
            if not isinstance(node, ast.Call):
                continue
            func = node.func
            if isinstance(func, ast.Attribute) and func.attr == "try_finalize":
                self.fail("run_bounded_subprocess must not call try_finalize")

    def test_wait_drained_fake_clock_fails_closed(self) -> None:
        reaper = _AutonomousReaper(start_daemon=False)
        proc = mock.Mock()
        proc.pid = 7302
        proc.returncode = None
        proc.wait = mock.Mock(side_effect=subprocess.TimeoutExpired(proc.args, 0))
        proc.stdout = None
        proc.stderr = None
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 10.0,
            monotonic_now=time.monotonic,
        )
        reaper.retain_incomplete(
            proc,  # type: ignore[arg-type]
            owned_pgid=7302,
            slot=slot,
            monotonic_now=time.monotonic,
        )
        clock = FakeClock(0.0)
        drained = reaper.wait_drained(
            deadline_monotonic=1.0,
            monotonic_now=clock,
        )
        self.assertFalse(drained)
        reaper.shutdown()


class FourteenthReviewExecutorTests(IsolatedReaperTestCase):
    def test_kqueue_registration_close_failure_recorded_on_executor_result(self) -> None:
        import select

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")
        original_exc = OSError("registration failed")

        class FailingKqueue:
            def control(self, *_args: object, **_kwargs: object) -> None:
                raise original_exc

            def close(self) -> None:
                raise OSError("close failed")

        with mock.patch("subprocess.Popen") as popen:
            proc = _mock_executor_proc(9999)
            popen.return_value = proc
            with mock.patch(
                "d9c_subprocess_budget._verify_owned_session",
                return_value=9999,
            ):
                with mock.patch.object(
                    select, "kqueue", return_value=FailingKqueue()
                ):
                    with self.assertRaises(OSError) as ctx:
                        run_bounded_subprocess(
                            [sys.executable, "-c", "print('x')"],
                            hard_deadline_monotonic=_deadline_after(10.0),
                        )
        self.assertIs(ctx.exception, original_exc)
        result = ctx.exception.executor_result
        self.assertIsInstance(result, BoundedSubprocessResult)
        stages = {entry["stage"] for entry in result.cleanup_stage_errors}
        self.assertIn("anchor_registration_close", stages)

    def test_same_tick_retain_preserves_slot_during_production_drain(self) -> None:
        clock = FakeClock(0.0)
        reaper = _AutonomousReaper(start_daemon=False)
        proc = mock.Mock()
        proc.pid = 8801
        proc.returncode = -9
        proc.wait = mock.Mock(return_value=-9)
        proc.stdout = None
        proc.stderr = None
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=1.0,
            monotonic_now=clock,
        )
        reaper.enrich_slot_after_launch(slot, proc, owned_pgid=None)  # type: ignore[arg-type]
        reaper.retain_incomplete(
            proc,  # type: ignore[arg-type]
            owned_pgid=None,
            slot=slot,
            monotonic_now=clock,
        )
        pause = threading.Event()
        release = threading.Event()

        def before_removal() -> None:
            pause.set()
            release.wait(timeout=2.0)

        reaper._before_drain_removal = before_removal

        def retainer() -> None:
            if pause.wait(timeout=2.0):
                reaper.retain_incomplete(
                    proc,  # type: ignore[arg-type]
                    owned_pgid=None,
                    slot=slot,
                    monotonic_now=clock,
                )
            release.set()

        retain_thread = threading.Thread(target=retainer)
        retain_thread.start()
        reaper._drain_once(
            work_deadline_monotonic=1.0,
            monotonic_now=clock,
        )
        retain_thread.join(timeout=2.0)
        self.assertFalse(retain_thread.is_alive())
        self.assertIn(slot, reaper._slots)
        self.assertTrue(slot.incomplete)
        reaper.release_slot(slot)
        reaper.shutdown()

    def test_authorized_gate_is_file_false_crossing_deadline_hold(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.01)
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            (evidence / "authorized.json").write_text("{}", encoding="utf-8")
            contract = load_probe_contract(CONTRACT_V3_PATH)
            gate = contract["authorized_gate"]

            def tracking_is_file(self) -> bool:
                if self.name == "AUTHORIZED":
                    clock.advance(0.02)
                    return False
                return Path.is_file(self)

            with mock.patch.object(Path, "is_file", tracking_is_file):
                ok, detail = _verify_authorized_gate(
                    evidence,
                    gate,
                    preflight_deadline=deadline,
                    monotonic_now=clock,
                )
        self.assertFalse(ok)
        self.assertIn("deadline exceeded", detail)

    def test_probe_contract_hash_read_crossing_deadline_hold(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.01)
        original_read_bytes = Path.read_bytes

        def slow_read_bytes(self: Path) -> bytes:
            if self.resolve() == CONTRACT_V3_PATH.resolve():
                clock.advance(0.02)
            return original_read_bytes(self)

        with mock.patch.object(Path, "read_bytes", slow_read_bytes):
            with self.assertRaises(ValueError) as ctx:
                probe_contract_hash(
                    CONTRACT_V3_PATH,
                    preflight_deadline=deadline,
                    monotonic_now=clock,
                )
        self.assertIn("deadline exceeded", str(ctx.exception))


class FifteenthReviewExecutorTests(IsolatedReaperTestCase):
    def test_authorized_gate_marker_body_crossing_deadline_hold(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.01)
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            (evidence / "AUTHORIZED").write_bytes(b"x")
            (evidence / "authorized.json").write_text("{}", encoding="utf-8")
            contract = load_probe_contract(CONTRACT_V3_PATH)
            gate = contract["authorized_gate"]
            original_read = Path.read_bytes

            def slow_read_bytes(self: Path) -> bytes:
                body = original_read(self)
                if self.name == "AUTHORIZED":
                    clock.advance(0.02)
                return body

            with mock.patch.object(Path, "read_bytes", slow_read_bytes):
                ok, detail = _verify_authorized_gate(
                    evidence,
                    gate,
                    preflight_deadline=deadline,
                    monotonic_now=clock,
                )
        self.assertFalse(ok)
        self.assertIn("deadline exceeded", detail)
        self.assertNotIn("must be empty", detail)

    def test_authorized_gate_companion_body_crossing_deadline_hold(self) -> None:
        clock = FakeClock(0.0)
        deadline = PreflightDeadline(deadline_monotonic=0.01)
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            (evidence / "AUTHORIZED").write_bytes(b"")
            (evidence / "authorized.json").write_text('{"note":"nonempty"}\n', encoding="utf-8")
            contract = load_probe_contract(CONTRACT_V3_PATH)
            gate = contract["authorized_gate"]
            original_read = Path.read_bytes

            def slow_read_bytes(self: Path) -> bytes:
                body = original_read(self)
                if self.name == "authorized.json":
                    clock.advance(0.02)
                return body

            with mock.patch.object(Path, "read_bytes", slow_read_bytes):
                ok, detail = _verify_authorized_gate(
                    evidence,
                    gate,
                    preflight_deadline=deadline,
                    monotonic_now=clock,
                )
        self.assertFalse(ok)
        self.assertIn("deadline exceeded", detail)
        self.assertNotIn("must be empty record", detail)

    def test_same_tick_retain_preserves_slot_during_production_try_finalize(self) -> None:
        clock = FakeClock(0.0)
        reaper = _AutonomousReaper(start_daemon=False)
        proc = mock.Mock()
        proc.pid = 8802
        proc.returncode = 0
        proc.wait = mock.Mock(return_value=0)
        proc.stdout = None
        proc.stderr = None
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=1.0,
            monotonic_now=clock,
        )
        reaper.enrich_slot_after_launch(slot, proc, owned_pgid=None)  # type: ignore[arg-type]
        reaper.retain_incomplete(
            proc,  # type: ignore[arg-type]
            owned_pgid=None,
            slot=slot,
            monotonic_now=clock,
        )
        pause = threading.Event()
        release = threading.Event()
        errors: list[BaseException] = []

        def before_completion() -> None:
            pause.set()
            if not release.wait(timeout=2.0):
                errors.append(TimeoutError("release wait timed out"))

        reaper._before_try_finalize_completion = before_completion

        def retainer() -> None:
            try:
                if not pause.wait(timeout=2.0):
                    raise AssertionError("try_finalize did not reach completion pause")
                reaper.retain_incomplete(
                    proc,  # type: ignore[arg-type]
                    owned_pgid=None,
                    slot=slot,
                    monotonic_now=clock,
                )
            except BaseException as exc:
                errors.append(exc)
            finally:
                release.set()

        finalize_result: list[bool] = []

        def finalizer() -> None:
            try:
                finalize_result.append(
                    reaper.try_finalize(
                        proc,  # type: ignore[arg-type]
                        owned_pgid=None,
                        slot=slot,
                        monotonic_now=clock,
                    )
                )
            except BaseException as exc:
                errors.append(exc)

        finalize_thread = threading.Thread(target=finalizer)
        retain_thread = threading.Thread(target=retainer)
        finalize_thread.start()
        retain_thread.start()
        finalize_thread.join(timeout=3.0)
        retain_thread.join(timeout=3.0)
        self.assertFalse(finalize_thread.is_alive())
        self.assertFalse(retain_thread.is_alive())
        self.assertEqual(errors, [])
        self.assertEqual(finalize_result, [False])
        self.assertIn(slot, reaper._slots)
        self.assertTrue(slot.incomplete)
        reaper.release_slot(slot)
        reaper.shutdown()


class SixteenthReviewExecutorTests(unittest.TestCase):
    def _preflight_with_hook_deps(
        self,
        deps: object,
        *,
        clock: FakeClock,
    ):
        from d9c_live_attribution_probe import ExecutionPreflightDeps

        assert isinstance(deps, ExecutionPreflightDeps)
        with mock.patch(
            "d9c_live_attribution_probe.preflight_probe_launch",
            return_value=mock.Mock(
                launch_decision="LAUNCH_OK",
                output_absent_proven=True,
                drv_path="/nix/store/x.drv",
                drv_token="tok",
                client_argv=["nix", "build"],
                detail="ok",
                outcome=None,
            ),
        ):
            with mock.patch(
                "d9c_live_attribution_probe.load_execution_review",
                return_value={"execution_permitted": False},
            ):
                with mock.patch(
                    "d9c_live_attribution_probe.verify_execution_review",
                    return_value=(True, ""),
                ):
                    with mock.patch(
                        "d9c_probe_execution_preflight.build_default_execution_preflight_deps",
                        return_value=deps,
                    ):
                        return preflight_probe_execution(
                            ROOT / "oracle/0001/evidence/fake",
                            load_probe_contract(),
                            monotonic_now=clock,
                        )

    def test_preflight_check_resources_hook_failure_after_deadline_hold(self) -> None:
        from d9c_live_attribution_probe import ExecutionPreflightDeps

        clock = FakeClock(0.0)
        hook_reason = "resource check failed"

        def failing_resources() -> tuple[bool, str]:
            clock.advance(31.0)
            return False, hook_reason

        deps = ExecutionPreflightDeps(
            check_resources=failing_resources,
            check_closed_closure=lambda *_a, **_k: (True, ""),
            check_sandbox_config=lambda: (True, ""),
            check_no_concurrent_heavy_job=lambda: (True, ""),
            check_stripped_env=lambda _env: (True, ""),
        )
        result = self._preflight_with_hook_deps(deps, clock=clock)
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertIn("deadline exceeded", result.detail)
        self.assertIn("after check_resources", result.detail)
        self.assertNotIn(hook_reason, result.detail)

    def test_preflight_check_closed_closure_hook_failure_after_deadline_hold(
        self,
    ) -> None:
        from d9c_live_attribution_probe import ExecutionPreflightDeps

        clock = FakeClock(0.0)
        hook_reason = "closed closure check failed"

        def failing_closure(_drv: str, _ctx: object) -> tuple[bool, str]:
            clock.advance(31.0)
            return False, hook_reason

        deps = ExecutionPreflightDeps(
            check_resources=lambda: (True, ""),
            check_closed_closure=failing_closure,
            check_sandbox_config=lambda: (True, ""),
            check_no_concurrent_heavy_job=lambda: (True, ""),
            check_stripped_env=lambda _env: (True, ""),
        )
        result = self._preflight_with_hook_deps(deps, clock=clock)
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertIn("deadline exceeded", result.detail)
        self.assertIn("after check_closed_closure", result.detail)
        self.assertNotIn(hook_reason, result.detail)

    def test_preflight_check_sandbox_config_hook_failure_after_deadline_hold(
        self,
    ) -> None:
        from d9c_live_attribution_probe import ExecutionPreflightDeps

        clock = FakeClock(0.0)
        hook_reason = "sandbox config check failed"

        def failing_sandbox() -> tuple[bool, str]:
            clock.advance(31.0)
            return False, hook_reason

        deps = ExecutionPreflightDeps(
            check_resources=lambda: (True, ""),
            check_closed_closure=lambda *_a, **_k: (True, ""),
            check_sandbox_config=failing_sandbox,
            check_no_concurrent_heavy_job=lambda: (True, ""),
            check_stripped_env=lambda _env: (True, ""),
        )
        result = self._preflight_with_hook_deps(deps, clock=clock)
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertIn("deadline exceeded", result.detail)
        self.assertIn("after check_sandbox_config", result.detail)
        self.assertNotIn(hook_reason, result.detail)

    def test_preflight_check_no_concurrent_heavy_job_hook_failure_after_deadline_hold(
        self,
    ) -> None:
        from d9c_live_attribution_probe import ExecutionPreflightDeps

        clock = FakeClock(0.0)
        hook_reason = "concurrent heavy job check failed"

        def failing_heavy_job() -> tuple[bool, str]:
            clock.advance(31.0)
            return False, hook_reason

        deps = ExecutionPreflightDeps(
            check_resources=lambda: (True, ""),
            check_closed_closure=lambda *_a, **_k: (True, ""),
            check_sandbox_config=lambda: (True, ""),
            check_no_concurrent_heavy_job=failing_heavy_job,
            check_stripped_env=lambda _env: (True, ""),
        )
        result = self._preflight_with_hook_deps(deps, clock=clock)
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertIn("deadline exceeded", result.detail)
        self.assertIn("after check_no_concurrent_heavy_job", result.detail)
        self.assertNotIn(hook_reason, result.detail)

    def test_preflight_check_stripped_env_hook_failure_after_deadline_hold(
        self,
    ) -> None:
        from d9c_live_attribution_probe import ExecutionPreflightDeps

        clock = FakeClock(0.0)
        hook_reason = "stripped env check failed"

        def failing_stripped_env(_env: object) -> tuple[bool, str]:
            clock.advance(31.0)
            return False, hook_reason

        deps = ExecutionPreflightDeps(
            check_resources=lambda: (True, ""),
            check_closed_closure=lambda *_a, **_k: (True, ""),
            check_sandbox_config=lambda: (True, ""),
            check_no_concurrent_heavy_job=lambda: (True, ""),
            check_stripped_env=failing_stripped_env,
        )
        result = self._preflight_with_hook_deps(deps, clock=clock)
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertIn("deadline exceeded", result.detail)
        self.assertIn("after check_stripped_env", result.detail)
        self.assertNotIn(hook_reason, result.detail)


class Slice1RegressionGuardTests(unittest.TestCase):
    def test_parent_integration_commit_recorded_for_slice(self) -> None:
        self.assertEqual(PARENT_INTEGRATION_COMMIT, "a21f049d2af0a46f14cabe04c805e195742e46ee")

    def test_gone_helpers_poll_through_transient_zombie_eperm(self) -> None:
        """Zombie-only owned group must read as transient, not terminal failure.

        On Darwin, killpg(pgid, 0) on a zombie-only owned group raises EPERM
        (measured 5/5 pre-reap, ESRCH immediately post-reap), and a reparented
        orphan reads state Z until init reaps. Under load those windows stretch
        past a single probe, so the gone-helpers must poll through them inside
        their timeout budget instead of raising on first sight.
        """
        pid = os.fork()
        if pid == 0:
            os.setpgid(0, 0)
            os._exit(0)
        pgid = pid
        try:
            zombie_deadline = time.monotonic() + 10.0
            state: str | None = None
            while time.monotonic() < zombie_deadline:
                state = _process_table_state(pid)
                if state is not None and "Z" in state:
                    break
                time.sleep(0.02)
            self.assertIsNotNone(state)
            assert state is not None
            self.assertIn("Z", state)
            eperm_hits = 0
            for _ in range(3):
                try:
                    os.killpg(pgid, 0)
                except PermissionError:
                    eperm_hits += 1
                except ProcessLookupError:
                    pass
            self.assertEqual(eperm_hits, 3)

            reaped: list[int] = []

            def delayed_reap() -> None:
                time.sleep(0.2)
                _, status = os.waitpid(pid, 0)
                reaped.append(status)

            reaper = threading.Thread(target=delayed_reap, daemon=True)
            reaper.start()
            try:
                _assert_pgroup_gone(pgid, timeout_seconds=5.0)
                _assert_pid_gone(pid, timeout_seconds=5.0)
            finally:
                reaper.join(timeout=10.0)
                self.assertFalse(reaper.is_alive())
            self.assertEqual(len(reaped), 1)
        finally:
            with suppress(OSError):
                os.waitpid(pid, os.WNOHANG)

    def test_grandchild_pid_file_present_when_child_write_delayed_past_kill(
        self,
    ) -> None:
        """Pid file must not depend on the grandchild winning a scheduling race.

        The leader records the fork() result synchronously; the grandchild
        dawdles 2s past the 0.5s group SIGKILL and never writes, proving the
        file is correct regardless of grandchild scheduling. (Pre-fix the
        grandchild wrote the file and the 2s delay determinized the empty-file
        `int('')` ValueError: write at >=spawn+2.0s never precedes the kill.)
        """
        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            gc_pid_path = tmp.name
        try:
            script = _fork_sleep_grandchild_script(
                gc_pid_path,
                grandchild_ready_delay_seconds=2.0,
            )
            _run_bounded_for_pid_file(
                [sys.executable, "-c", script],
                gc_pid_path,
                hard_seconds=LEADER_GROUP_TEST_HARD_SECONDS,
                cleanup_reserve_seconds=LEADER_GROUP_TEST_CLEANUP_RESERVE_SECONDS,
            )
            gc_text = Path(gc_pid_path).read_text(encoding="utf-8").strip()
            grandchild_pid = int(gc_text)
            self.assertGreater(grandchild_pid, 0)
        finally:
            Path(gc_pid_path).unlink(missing_ok=True)

    def test_build_default_execution_preflight_deps_requires_deadline(self) -> None:
        deadline = _preflight_deadline()
        deps = build_default_execution_preflight_deps(preflight_deadline=deadline)
        self.assertTrue(callable(deps.check_resources))


if __name__ == "__main__":
    unittest.main()
