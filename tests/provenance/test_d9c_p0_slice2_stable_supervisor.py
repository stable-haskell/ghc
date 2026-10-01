#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 slice 2: stable owned-client supervisor teardown (TDD)."""
from __future__ import annotations

import ast
import gc
import hashlib
import json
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
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import (  # noqa: E402
    ProcessCapSample,
    SupervisorResult,
    run_supervised_d9c_stable,
)
from d9c_subprocess_budget import (  # noqa: E402
    ExecutorAdmissionRejected,
    OwnedClientCleanupIncomplete,
    owned_client_barrier_hooks_clear,
    owned_client_reaper_active_count,
    probe_owned_process_group_gone,
    run_bounded_subprocess,
    set_owned_client_daemon_killpg_barrier,
    set_owned_client_daemon_sole_wait_barrier,
    set_owned_client_lease_activation_barrier,
    set_owned_client_lease_killpg_barrier,
    set_owned_client_lease_sole_wait_barrier,
)
from d9c_supervision_contract import (  # noqa: E402
    D9cSupervisionContractError,
    load_v4_probe_contract,
    run_supervised_d9c_check,
)
from d9c_supervision_timeline import D9cSupervisionTimeline  # noqa: E402
from nix_tree_attribution import (  # noqa: E402
    CancelPlan,
    parse_ps_rows,
    plan_owned_client_cancel,
)
from owned_process_group_lease import OwnedProcessGroupLease  # noqa: E402

CONTRACT_V3_PATH = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)
CONTRACT_V4_PATH = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-contract-v4/probe-contract.json"
)
PARENT_INTEGRATION_COMMIT = "f8798c9ce90df699822d9ccaf61655f85644caad"
DRV_TOKEN = "c6x86xrqcx6f5sdcdcwyzcmk8phsy82i"

LEADER_GROUP_TEST_WALL_SECONDS = 0.75
LEADER_GROUP_TEST_NO_OUTPUT_SECONDS = 2.0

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
    if not owned_client_barrier_hooks_clear():
        raise AssertionError(
            "owned-client barrier hooks still set after slice2 tests; "
            "tests must clear hooks locally"
        )
    if owned_client_reaper_active_count() != 0:
        raise AssertionError(
            "owned-client reaper slots still active after slice2 tests; "
            "tests must drain their own slots locally"
        )


class FakeClock:
    def __init__(self, start: float = 0.0) -> None:
        self.t = start

    def __call__(self) -> float:
        return self.t

    def advance(self, delta: float) -> None:
        self.t += delta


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


def _wait_for_readiness_marker(
    marker_path: Path,
    *,
    deadline_monotonic: float,
    expected: str = "handler-ready",
) -> None:
    while time.monotonic() < deadline_monotonic:
        if marker_path.is_file():
            content = marker_path.read_text(encoding="utf-8").strip()
            if content == expected:
                return
        time.sleep(0.02)
    observed = marker_path.read_text(encoding="utf-8").strip() if marker_path.is_file() else None
    raise AssertionError(
        f"readiness marker {marker_path} expected {expected!r}, observed {observed!r}"
    )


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


@contextmanager
def _resource_warning_is_error():
    with warnings.catch_warnings():
        warnings.simplefilter("error", ResourceWarning)
        yield


def _darwin_realistic_ps_ok() -> list:
    lines = [
        "PID PPID PGID COMM ARGS",
        f"5000 4999 5000 nix-build nix-build --check /nix/store/{DRV_TOKEN}-ghc-jvm-native-oracle-9.14.drv",
        f"5100 1 5100 nix-daemon nix-daemon --build-users-group nixbld builder {DRV_TOKEN}",
        "5101 5100 5100 bash bash -e /nix/store/…-builder.sh",
        "5102 5101 5100 clang clang -c /private/tmp/nix-build-…/source.c",
    ]
    return parse_ps_rows(lines)


def _stable_env() -> dict[str, str]:
    return {"PATH": os.environ.get("PATH", "/bin:/usr/bin")}


def _clear_owned_client_barriers() -> None:
    set_owned_client_daemon_sole_wait_barrier(None)
    set_owned_client_lease_sole_wait_barrier(None)
    set_owned_client_lease_activation_barrier(None)
    set_owned_client_lease_killpg_barrier(None)
    set_owned_client_daemon_killpg_barrier(None)


def _assert_thread_terminated(
    thread: threading.Thread,
    *,
    timeout: float,
    label: str,
) -> None:
    thread.join(timeout=timeout)
    if thread.is_alive():
        raise AssertionError(f"{label} did not terminate within {timeout}s")


def _terminate_exact_owned_pgid(
    owned_pgid: int,
    *,
    expected_leader_pid: int | None = None,
    wait_proc: subprocess.Popen[bytes] | None = None,
) -> None:
    """Terminate only a validated owned process group; never pattern-kill."""
    if expected_leader_pid is not None:
        try:
            observed_pgid = os.getpgid(expected_leader_pid)
        except ProcessLookupError:
            observed_pgid = None
        else:
            if observed_pgid != owned_pgid:
                raise AssertionError(
                    f"refusing cleanup: pid {expected_leader_pid} "
                    f"pgid {observed_pgid} != owned {owned_pgid}"
                )
            with suppress(ProcessLookupError, PermissionError):
                os.kill(expected_leader_pid, signal.SIGTERM)
            if wait_proc is not None:
                with suppress(subprocess.TimeoutExpired):
                    wait_proc.wait(timeout=1.0)
            else:
                with suppress(ChildProcessError, ProcessLookupError, OSError):
                    os.waitpid(expected_leader_pid, os.WNOHANG)
            with suppress(ProcessLookupError, PermissionError):
                os.kill(expected_leader_pid, signal.SIGKILL)
            if wait_proc is not None:
                with suppress(subprocess.TimeoutExpired):
                    wait_proc.wait(timeout=1.0)
            else:
                deadline = time.monotonic() + 2.0
                while time.monotonic() < deadline:
                    try:
                        os.kill(expected_leader_pid, 0)
                    except ProcessLookupError:
                        break
                    with suppress(ChildProcessError, ProcessLookupError, OSError):
                        waited = os.waitpid(expected_leader_pid, os.WNOHANG)
                        if waited[0] != 0:
                            break
                    time.sleep(0.02)
    with suppress(ProcessLookupError, PermissionError):
        os.killpg(owned_pgid, signal.SIGTERM)
    if wait_proc is not None:
        with suppress(subprocess.TimeoutExpired):
            wait_proc.wait(timeout=1.0)
    with suppress(ProcessLookupError, PermissionError):
        os.killpg(owned_pgid, signal.SIGKILL)
    if wait_proc is not None:
        with suppress(subprocess.TimeoutExpired):
            wait_proc.wait(timeout=1.0)
    if expected_leader_pid is not None:
        with suppress(ChildProcessError, ProcessLookupError, OSError):
            os.waitpid(expected_leader_pid, 0)
        try:
            os.kill(expected_leader_pid, 0)
        except ProcessLookupError:
            return
        except PermissionError:
            return
        raise AssertionError(
            f"owned leader pid {expected_leader_pid} still alive after exact cleanup"
        )
    try:
        os.killpg(owned_pgid, 0)
    except (ProcessLookupError, PermissionError):
        return
    raise AssertionError(f"owned pgid {owned_pgid} still alive after SIGKILL")


def _kill_owned_child_group_for_cleanup(child: subprocess.Popen[bytes]) -> None:
    """Best-effort SIGKILL of an owned direct child's process group.

    The child is a direct, unreaped Popen launched with
    start_new_session=True, so its pid cannot be recycled and its pgid is
    provably ours; post-verification signal outcomes (exited between verify
    and kill) are benign for cleanup. Darwin reports killpg on a
    zombie-only owned group as EPERM, so PermissionError is suppressed
    here exactly as in the sibling cleanup helpers below. The caller
    still waits to reap.
    """
    import d9c_subprocess_budget as budget_mod

    with suppress(ProcessLookupError, PermissionError, subprocess.SubprocessError):
        os.killpg(budget_mod.verify_owned_session(child.pid), signal.SIGKILL)


def _retain_exact_proc_until(
    reaper: object,
    proc: subprocess.Popen[bytes],
    slot: object,
    *,
    timeout_seconds: float = 10.0,
    poll_seconds: float = 0.01,
) -> int:
    """Retry exact-proc retention through transient daemon sole-wait claims.

    The autonomous reaper holds sole_wait_claimed (without wait_invoked) for
    up to 0.25s per drain cycle on a live child (~83% duty), during which
    retain_incomplete refuses even the exact proc (probe: 15/20 single-shot
    refusals, always that bit). Claims always release via the bounded clamped
    wait, so a bounded retry converges; returns attempts on success and raises
    past the deadline. Foreign-proc refusal stays single-shot by design: exact
    mismatch refuses claim-independently.
    """
    deadline = time.monotonic() + timeout_seconds
    attempts = 0
    while True:
        attempts += 1
        if reaper.retain_incomplete(  # type: ignore[attr-defined]
            proc,
            owned_pgid=None,
            slot=slot,
            monotonic_now=time.monotonic,
        ):
            return attempts
        if time.monotonic() >= deadline:
            raise AssertionError(
                f"exact-proc retain_incomplete refused for {timeout_seconds}s "
                f"({attempts} attempts; daemon claim never released?)"
            )
        time.sleep(poll_seconds)


def _run_stable(
    argv: list[str],
    tmp_path: Path,
    *,
    wall_seconds: int = 180,
    no_output_seconds: int = 180,
    clock: FakeClock | None = None,
    poll_seconds: float = 0.05,
    process_cap_observer=None,
    on_child_started=None,
    max_log_bytes: int = 1024 * 1024,
    session_identity_verifier=None,
    settle_real_seconds: float = 0.0,
) -> SupervisorResult:
    stdout_path = tmp_path / "out.log"
    stderr_path = tmp_path / "err.log"
    if process_cap_observer is None:
        process_cap_observer = lambda _pid: ProcessCapSample(count=1)
    t0 = 0.0 if clock is not None else time.monotonic()
    monotonic_now = clock if clock is not None else time.monotonic
    if clock is None:
        sleeper = None
    elif settle_real_seconds > 0:
        # Fake sleep with bounded real settle: logical deadlines still run
        # on the fake clock, but each logical wait also yields bounded real
        # time so kernel state (signal delivery, kqueue NOTE_EXIT, pgrp
        # teardown, whose post-reap killpg EPERM windows measure up to
        # ~400ms) can settle between probes. Default 0 preserves the
        # zero-real-time behavior for deadline-logic tests.
        def sleeper(seconds: float) -> None:
            assert clock is not None
            clock.advance(max(seconds, 0.01))
            time.sleep(min(max(seconds, 0.0), settle_real_seconds))
    else:
        sleeper = lambda seconds: clock.advance(max(seconds, 0.01))
    launch_started = t0 if clock is not None else None
    return run_supervised_d9c_stable(
        argv,
        tmp_path,
        _stable_env(),
        stdout_path,
        stderr_path,
        wall_seconds=wall_seconds,
        no_output_seconds=no_output_seconds,
        max_processes=8,
        max_log_bytes=max_log_bytes,
        poll_seconds=poll_seconds,
        process_cap_observer=process_cap_observer,
        on_child_started=on_child_started,
        launch_started_monotonic=launch_started,
        monotonic_now=monotonic_now,
        sleeper=sleeper,
        session_identity_verifier=session_identity_verifier,
    )


def _await_owned_client_reaper_idle(*, timeout_seconds: float = 15.0) -> None:
    """Wait for autonomous reaper to finish transferred slots; no kill/repair."""
    from d9c_subprocess_budget import (
        drain_owned_client_reaper,
        owned_client_reaper_active_count,
    )

    deadline = time.monotonic() + timeout_seconds
    while owned_client_reaper_active_count() > 0 and time.monotonic() < deadline:
        drain_owned_client_reaper(deadline_monotonic=min(time.monotonic() + 0.5, deadline))
    if owned_client_reaper_active_count() != 0:
        raise AssertionError(
            "owned-client reaper still has active slots after local await; "
            f"count={owned_client_reaper_active_count()}"
        )


def _finish_retained_owned_client(
    *,
    owned_pgid: int | None,
    child_pid: int | None,
    wait_proc: subprocess.Popen[bytes] | None = None,
) -> None:
    """Complete a test that intentionally retained work: exact child then reaper idle."""
    try:
        if owned_pgid is not None:
            _terminate_exact_owned_pgid(
                owned_pgid,
                expected_leader_pid=child_pid,
                wait_proc=wait_proc,
            )
    finally:
        _await_owned_client_reaper_idle()


def _cleanup_isolated_reaper_slot(
    reaper: object,
    slot: object,
    *,
    proc: subprocess.Popen[bytes] | None = None,
    owned_pgid: int | None = None,
) -> None:
    """Release pristine slots; otherwise drain via public APIs and fail if retained."""
    lease_active = bool(getattr(slot, "lease_cleanup_active", False))
    if reaper.release_slot(slot):  # type: ignore[attr-defined]
        reaper.shutdown()  # type: ignore[attr-defined]
        return
    bound = proc if proc is not None else getattr(slot, "proc", None)
    if bound is not None:
        with suppress(OSError):
            if bound.stdout is not None:
                bound.stdout.close()
            if bound.stderr is not None:
                bound.stderr.close()
        if isinstance(bound, subprocess.Popen):
            pgid = owned_pgid if owned_pgid is not None else bound.pid
            with suppress(ProcessLookupError, PermissionError):
                os.killpg(pgid, signal.SIGKILL)
            with suppress(subprocess.TimeoutExpired):
                bound.wait(timeout=2.0)
        elif bound.returncode is None:
            raise AssertionError(
                "isolated cleanup refuses to mutate mock returncode; "
                "tests must set returncode before cleanup"
            )
        if hasattr(reaper, "_attempt_anchor_close"):
            reaper._attempt_anchor_close(  # type: ignore[attr-defined]
                slot,
                owner="lease" if lease_active else "daemon",
            )
        if bound.returncode is not None and hasattr(reaper, "mark_sole_wait_completed"):
            reaper.mark_sole_wait_completed(slot)  # type: ignore[attr-defined]
        with mock.patch(
            "d9c_subprocess_budget._owned_process_group_gone",
            return_value=(True, "gone"),
        ):
            reaper.try_finalize(  # type: ignore[attr-defined]
                bound,
                owned_pgid=owned_pgid or getattr(slot, "owned_pgid", None),
                slot=slot,
                monotonic_now=time.monotonic,
            )
            reaper.wait_drained(  # type: ignore[attr-defined]
                deadline_monotonic=time.monotonic() + 5.0,
                monotonic_now=time.monotonic,
            )
    if hasattr(reaper, "clear_lease_cleanup_active"):
        reaper.clear_lease_cleanup_active(slot)  # type: ignore[attr-defined]
    if reaper.release_slot(slot):  # type: ignore[attr-defined]
        reaper.shutdown()  # type: ignore[attr-defined]
        return
    remaining = reaper.active_slot_count()  # type: ignore[attr-defined]
    reaper.shutdown()  # type: ignore[attr-defined]
    if remaining > 0:
        raise AssertionError(
            f"isolated reaper retained {remaining} slot(s) after public drain"
        )


def _cleanup_global_reaper_test_slot(slot: object) -> None:
    """Release pristine global reaper slots or finalize via public drain APIs."""
    import d9c_subprocess_budget as budget_mod

    budget_mod.clear_owned_client_lease_cleanup_active(slot)  # type: ignore[arg-type]
    if budget_mod.release_owned_client_reaper_slot(slot):  # type: ignore[arg-type]
        return
    proc = getattr(slot, "proc", None)
    if proc is not None:
        if isinstance(proc, subprocess.Popen):
            with suppress(ProcessLookupError, PermissionError):
                pgid = getattr(slot, "owned_pgid", None) or proc.pid
                os.killpg(pgid, signal.SIGKILL)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2.0)
        elif proc.returncode is None:
            raise AssertionError(
                "global cleanup refuses to mutate mock returncode; "
                "tests must set returncode before cleanup"
            )
        budget_mod.close_owned_client_anchor_once(slot)  # type: ignore[arg-type]
        if isinstance(proc, subprocess.Popen) and proc.returncode is None:
            budget_mod.attempt_owned_client_sole_wait(
                slot,  # type: ignore[arg-type]
                proc,
                deadline_monotonic=time.monotonic() + 2.0,
                monotonic_now=time.monotonic,
            )
        with mock.patch(
            "d9c_subprocess_budget._owned_process_group_gone",
            return_value=(True, "gone"),
        ):
            budget_mod.finalize_owned_client_reaper(
                proc,
                owned_pgid=getattr(slot, "owned_pgid", None),
                slot=slot,  # type: ignore[arg-type]
                monotonic_now=time.monotonic,
            )
            budget_mod.drain_owned_client_reaper(
                deadline_monotonic=time.monotonic() + 5.0,
            )
        if budget_mod.owned_client_reaper_active_count() > 0:
            raise AssertionError(
                "global reaper retained slots after public finalize/drain"
            )
        return
    if budget_mod.owned_client_reaper_active_count() > 0:
        raise AssertionError("global reaper has unexplained active slots")


def _leader_exit_with_descendant_script(pid_path: str) -> str:
    return (
        "import os, sys, time, signal\n"
        "pid = os.fork()\n"
        "if pid == 0:\n"
        "    signal.signal(signal.SIGHUP, signal.SIG_IGN)\n"
        "    signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
        f"    open({pid_path!r}, 'w').write(str(os.getpid()))\n"
        "    time.sleep(60)\n"
        "    sys.exit(0)\n"
        # The leader used to os._exit(0) immediately, which raced the
        # grandchild's write against the supervisor's group reap: the reap
        # begins the moment the leader exits, the grandchild ignores SIGTERM so
        # reaping it means SIGKILL, and under load the kill landed before the
        # write. Measured at 25% in isolation, surfacing as int('') in one test
        # and "pid marker never written" in another after a 2 s poll.
        # The leader now waits for the marker it is the precondition for.
        f"_d = time.time() + 10.0\n"
        f"while time.time() < _d:\n"
        f"    try:\n"
        f"        if open({pid_path!r}).read().strip():\n"
        f"            break\n"
        f"    except OSError:\n"
        f"        pass\n"
        f"    time.sleep(0.01)\n"
        "os._exit(0)\n"
    )


def _stable_supervisor_function_node() -> ast.FunctionDef:
    source = (ROOT / "scripts/agent_supervisor.py").read_text(encoding="utf-8")
    tree = ast.parse(source)
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and node.name == "run_supervised_d9c_stable":
            return node
    raise AssertionError("run_supervised_d9c_stable not found in agent_supervisor.py")


def _collect_proc_reap_call_sites(func_node: ast.FunctionDef) -> list[str]:
    offenders: list[str] = []
    for node in ast.walk(func_node):
        if not isinstance(node, ast.Call):
            continue
        func = node.func
        if isinstance(func, ast.Attribute) and isinstance(func.value, ast.Name):
            if func.value.id == "proc" and func.attr in ("poll", "wait", "communicate"):
                offenders.append(f"proc.{func.attr}")
    return offenders


def _poll_from_stable_supervision_path() -> bool:
    import inspect

    for frame in inspect.stack()[1:]:
        path = Path(frame.filename)
        if path.name == "agent_supervisor.py" and frame.function == "run_supervised_d9c_stable":
            return True
        if path.name == "owned_process_group_lease.py":
            return True
    return False


def _collect_forbidden_lease_calls(path: Path, *, forbidden_attrs: tuple[str, ...]) -> list[str]:
    tree = ast.parse(path.read_text(encoding="utf-8"))
    offenders: list[str] = []
    for node in ast.walk(tree):
        if not isinstance(node, ast.Call):
            continue
        func = node.func
        if isinstance(func, ast.Attribute) and isinstance(func.value, ast.Name):
            base = func.value.id
            attr = func.attr
            if base == "subprocess" and attr == "check_output":
                offenders.append("subprocess.check_output")
            if base == "time" and attr == "sleep":
                offenders.append("time.sleep")
            if base in {"subprocess"} and attr in forbidden_attrs:
                offenders.append(f"{base}.{attr}")
        if isinstance(func, ast.Attribute) and func.attr == "poll":
            if isinstance(func.value, ast.Name) and func.value.id == "proc":
                offenders.append("proc.poll")
            if (
                isinstance(func.value, ast.Attribute)
                and func.value.attr == "proc"
            ):
                offenders.append("proc.poll")
        if isinstance(func, ast.Name) and func.id == "preexec_fn":
            offenders.append("preexec_fn")
        if isinstance(node, ast.keyword) and node.arg == "preexec_fn":
            offenders.append("preexec_fn")
    return offenders


def _function_source_has_forbidden_tokens(
    func_name: str,
    path: Path,
    *,
    forbidden: tuple[str, ...],
) -> list[str]:
    source = path.read_text(encoding="utf-8")
    tree = ast.parse(source)
    for node in tree.body:
        if isinstance(node, ast.FunctionDef) and node.name == func_name:
            segment = ast.get_source_segment(source, node) or ""
            return [token for token in forbidden if token in segment]
    return list(forbidden)


class StableSupervisorLeaseHygieneTests(unittest.TestCase):
    def test_owned_process_group_lease_ast_has_no_raw_ps_or_wall_sleep(self) -> None:
        path = ROOT / "scripts/owned_process_group_lease.py"
        self.assertEqual(_collect_forbidden_lease_calls(path, forbidden_attrs=()), [])

    def test_owned_process_group_lease_source_has_no_time_import(self) -> None:
        source = (ROOT / "scripts/owned_process_group_lease.py").read_text(encoding="utf-8")
        tree = ast.parse(source)
        for node in tree.body:
            if isinstance(node, ast.Import):
                for alias in node.names:
                    self.assertNotEqual(alias.name, "time")
            if isinstance(node, ast.ImportFrom) and node.module == "time":
                self.fail("owned_process_group_lease must not import time")

    def test_owned_process_group_lease_has_no_preexec_fn(self) -> None:
        path = ROOT / "scripts/owned_process_group_lease.py"
        offenders = _collect_forbidden_lease_calls(path, forbidden_attrs=())
        self.assertNotIn("preexec_fn", offenders)

    def test_owned_process_group_lease_has_no_proc_poll(self) -> None:
        path = ROOT / "scripts/owned_process_group_lease.py"
        offenders = _collect_forbidden_lease_calls(path, forbidden_attrs=())
        self.assertNotIn("proc.poll", offenders)

    def test_reaper_drain_has_no_proc_poll(self) -> None:
        source = (ROOT / "scripts/d9c_subprocess_budget.py").read_text(encoding="utf-8")
        tree = ast.parse(source)
        for node in ast.walk(tree):
            if not isinstance(node, ast.FunctionDef) or node.name != "_drain_once":
                continue
            segment = ast.get_source_segment(source, node) or ""
            self.assertNotIn("proc.poll", segment)
            return
        self.fail("_drain_once not found")

    def test_stable_supervisor_has_no_pthread_sigmask_block(self) -> None:
        path = ROOT / "scripts/agent_supervisor.py"
        offenders = _function_source_has_forbidden_tokens(
            "run_supervised_d9c_stable",
            path,
            forbidden=("pthread_sigmask",),
        )
        self.assertEqual(offenders, [])


class StableSupervisorReapInvariantTests(unittest.TestCase):
    def test_run_supervised_d9c_stable_ast_never_calls_proc_poll_wait_communicate(self) -> None:
        func_node = _stable_supervisor_function_node()
        self.assertEqual(_collect_proc_reap_call_sites(func_node), [])

    def test_stable_path_never_calls_proc_poll_and_one_lease_wait_after_killpg(
        self,
    ) -> None:
        import d9c_subprocess_budget

        poll_calls: list[int] = []
        wait_calls: list[int] = []
        killpg_nonzero: list[tuple[int, int]] = []
        original_poll = subprocess.Popen.poll
        original_wait = d9c_subprocess_budget._wait_proc_clamped
        original_killpg = os.killpg

        def tracking_poll(self_proc: subprocess.Popen[bytes]) -> int | None:
            if (
                supervised_pid
                and self_proc.pid == supervised_pid[0]
                and _poll_from_stable_supervision_path()
            ):
                poll_calls.append(self_proc.pid)
            return original_poll(self_proc)

        def tracking_wait(
            proc: subprocess.Popen[bytes],
            *,
            deadline_monotonic: float,
            monotonic_now,
        ) -> int:
            wait_calls.append(proc.pid)
            return original_wait(
                proc,
                deadline_monotonic=deadline_monotonic,
                monotonic_now=monotonic_now,
            )

        def tracking_killpg(pgid: int, sig: int) -> None:
            if sig != 0:
                killpg_nonzero.append((pgid, sig))
            return original_killpg(pgid, sig)

        clock = FakeClock(0.0)

        def force_work_deadline(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=1)

        result: SupervisorResult | None = None
        supervised_pid: list[int] = []

        def capture_child(pid: int) -> None:
            supervised_pid.append(pid)

        with mock.patch.object(subprocess.Popen, "poll", tracking_poll):
            with mock.patch(
                "d9c_subprocess_budget._wait_proc_clamped",
                side_effect=tracking_wait,
            ):
                with mock.patch("os.killpg", side_effect=tracking_killpg):
                    with tempfile.TemporaryDirectory() as tmp:
                        result = _run_stable(
                            [sys.executable, "-c", "import time; time.sleep(60)"],
                            Path(tmp),
                            clock=clock,
                            process_cap_observer=force_work_deadline,
                            on_child_started=capture_child,
                        )
        assert result is not None
        self.assertEqual(poll_calls, [])
        self.assertEqual(len(wait_calls), 1)
        self.assertTrue(killpg_nonzero)
        final_pgid, final_sig = killpg_nonzero[-1]
        self.assertIsNotNone(result.owned_pgid)
        self.assertEqual(final_pgid, result.owned_pgid)
        self.assertNotEqual(final_sig, 0)
        self.assertEqual(wait_calls[0], result.child_pid)


class StableSupervisorForbiddenSignalTests(unittest.TestCase):
    def test_stable_path_never_uses_forbidden_pid_signal_apis(self) -> None:
        kill_calls: list[tuple[int, int]] = []
        killpg_calls: list[tuple[int, int]] = []
        proc_method_calls: list[str] = []
        original_kill = os.kill
        original_killpg = os.killpg
        original_terminate = subprocess.Popen.terminate
        original_kill_proc = subprocess.Popen.kill
        original_send_signal = subprocess.Popen.send_signal

        def tracking_kill(pid: int, sig: int) -> None:
            kill_calls.append((pid, sig))
            return original_kill(pid, sig)

        def tracking_killpg(pgid: int, sig: int) -> None:
            if sig != 0:
                killpg_calls.append((pgid, sig))
            return original_killpg(pgid, sig)

        def tracking_terminate(self_proc: subprocess.Popen[bytes]) -> None:
            proc_method_calls.append("terminate")
            return original_terminate(self_proc)

        def tracking_kill_proc(self_proc: subprocess.Popen[bytes]) -> None:
            proc_method_calls.append("kill")
            return original_kill_proc(self_proc)

        def tracking_send_signal(self_proc: subprocess.Popen[bytes], sig: int) -> None:
            proc_method_calls.append(f"send_signal:{sig}")
            return original_send_signal(self_proc, sig)

        clock = FakeClock(0.0)

        def force_work_deadline(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=1)

        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch("os.kill", side_effect=tracking_kill):
                with mock.patch("os.killpg", side_effect=tracking_killpg):
                    with mock.patch.object(subprocess.Popen, "terminate", tracking_terminate):
                        with mock.patch.object(subprocess.Popen, "kill", tracking_kill_proc):
                            with mock.patch.object(
                                subprocess.Popen,
                                "send_signal",
                                tracking_send_signal,
                            ):
                                result = _run_stable(
                                    [sys.executable, "-c", "import time; time.sleep(60)"],
                                    Path(tmp),
                                    clock=clock,
                                    process_cap_observer=force_work_deadline,
                                )
        self.assertEqual(kill_calls, [])
        self.assertEqual(proc_method_calls, [])
        self.assertTrue(killpg_calls)
        owned_pgid = result.owned_pgid
        self.assertIsNotNone(owned_pgid)
        for pgid, sig in killpg_calls:
            self.assertEqual(pgid, owned_pgid)
        self.assertTrue(
            any(sig == signal.SIGKILL for _pgid, sig in killpg_calls),
            f"expected killpg SIGKILL on owned_pgid, got {killpg_calls!r}",
        )


class StableSupervisorLeaderExitIntegrationTests(unittest.TestCase):
    def test_darwin_leader_exit_with_live_descendant_via_stable_path(self) -> None:
        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            gc_pid_path = tmp.name
        script = _leader_exit_with_descendant_script(gc_pid_path)
        killpg_calls: list[tuple[int, int]] = []
        wait_started = False
        sigkill_before_wait: list[bool] = []
        sigkill_after_wait: list[bool] = []
        original_killpg = os.killpg

        def tracking_killpg(pgid: int, sig: int) -> None:
            if sig != 0:
                killpg_calls.append((pgid, sig))
            if sig == signal.SIGKILL:
                if wait_started:
                    sigkill_after_wait.append(True)
                else:
                    sigkill_before_wait.append(True)
            return original_killpg(pgid, sig)

        def descendant_cap_observer(_pid: int) -> ProcessCapSample:
            return ProcessCapSample(count=2)

        import d9c_subprocess_budget

        original_wait = d9c_subprocess_budget._wait_proc_clamped

        def tracking_wait(
            proc: subprocess.Popen[bytes],
            *,
            deadline_monotonic: float,
            monotonic_now,
        ) -> int:
            nonlocal wait_started
            wait_started = True
            return original_wait(
                proc,
                deadline_monotonic=deadline_monotonic,
                monotonic_now=monotonic_now,
            )

        try:
            started = time.monotonic()
            with _resource_warning_is_error():
                with mock.patch(
                    "d9c_subprocess_budget._wait_proc_clamped",
                    side_effect=tracking_wait,
                ):
                    with mock.patch("os.killpg", side_effect=tracking_killpg):
                        with tempfile.TemporaryDirectory() as tmp:
                            result = _run_stable(
                                [sys.executable, "-c", script],
                                Path(tmp),
                                wall_seconds=int(LEADER_GROUP_TEST_WALL_SECONDS),
                                no_output_seconds=int(LEADER_GROUP_TEST_NO_OUTPUT_SECONDS),
                                poll_seconds=0.05,
                                process_cap_observer=descendant_cap_observer,
                            )
            elapsed = time.monotonic() - started
            self.assertLessEqual(elapsed, LEADER_GROUP_TEST_WALL_SECONDS + 0.5)
            leader_pid = result.child_pid
            owned_pgid = result.owned_pgid
            self.assertIsNotNone(leader_pid)
            self.assertIsNotNone(owned_pgid)
            deadline = time.monotonic() + 1.0
            while time.monotonic() < deadline:
                text = Path(gc_pid_path).read_text(encoding="utf-8").strip()
                if text:
                    break
                time.sleep(0.01)
            grandchild_pid = int(Path(gc_pid_path).read_text(encoding="utf-8").strip())
            self.assertNotEqual(grandchild_pid, leader_pid)
            term_calls = [
                (pgid, sig) for pgid, sig in killpg_calls if sig == signal.SIGTERM
            ]
            kill_calls = [
                (pgid, sig) for pgid, sig in killpg_calls if sig == signal.SIGKILL
            ]
            self.assertTrue(term_calls)
            self.assertTrue(kill_calls)
            self.assertLess(
                killpg_calls.index(term_calls[0]),
                killpg_calls.index(kill_calls[0]),
            )
            self.assertTrue(sigkill_before_wait)
            self.assertTrue(all(sigkill_before_wait))
            self.assertFalse(sigkill_after_wait)
            self.assertTrue(
                any(pgid == owned_pgid and sig == signal.SIGKILL for pgid, sig in killpg_calls)
            )
            self.assertIs(result.client_cleanup, True)
            _assert_pid_gone(leader_pid)
            _assert_pid_gone(grandchild_pid)
            _assert_pgroup_gone(owned_pgid)
        finally:
            Path(gc_pid_path).unlink(missing_ok=True)


class StableSupervisorTermThenKillTests(unittest.TestCase):
    def test_term_ignored_then_kill_on_trap_sigterm_script(self) -> None:
        # The child reports handler-ready only after installing SIG_IGN;
        # the observer forces the work deadline only after that marker,
        # so SIGTERM provably lands on an ignoring child (D9C-SUPERVISOR-FLAKE-FIX).
        script = (
            "import signal, sys, time\n"
            "from pathlib import Path\n"
            "signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
            "Path(sys.argv[1]).write_text('handler-ready', encoding='utf-8')\n"
            "time.sleep(60)\n"
        )
        killpg_calls: list[tuple[int, int]] = []
        original_killpg = os.killpg

        def tracking_killpg(pgid: int, sig: int) -> None:
            if sig != 0:
                killpg_calls.append((pgid, sig))
            return original_killpg(pgid, sig)

        clock = FakeClock(0.0)

        with tempfile.TemporaryDirectory() as tmp:
            marker_path = Path(tmp) / "handler-ready"

            def force_work_deadline(_pid: int) -> ProcessCapSample:
                _wait_for_readiness_marker(
                    marker_path,
                    deadline_monotonic=time.monotonic() + 15.0,
                )
                clock.advance(106.0)
                return ProcessCapSample(count=1)

            with mock.patch("os.killpg", side_effect=tracking_killpg):
                result = _run_stable(
                    [sys.executable, "-c", script, str(marker_path)],
                    Path(tmp),
                    clock=clock,
                    process_cap_observer=force_work_deadline,
                    settle_real_seconds=0.01,
                )
        owned_pgid = result.owned_pgid
        self.assertIsNotNone(owned_pgid)
        term_calls = [
            (pgid, sig) for pgid, sig in killpg_calls if sig == signal.SIGTERM
        ]
        kill_calls = [
            (pgid, sig) for pgid, sig in killpg_calls if sig == signal.SIGKILL
        ]
        self.assertTrue(term_calls)
        self.assertTrue(kill_calls)
        self.assertLess(
            killpg_calls.index(term_calls[0]),
            killpg_calls.index(kill_calls[0]),
        )
        self.assertIs(result.client_cleanup, True)
        # -SIGKILL proves SIGTERM was ignored and SIGKILL did the killing.
        self.assertEqual(result.exit_code, -signal.SIGKILL)
        _assert_pgroup_gone(owned_pgid)

    def test_term_kill_path_requires_handler_ready_before_work_deadline(self) -> None:
        """Regression test (D9C-SUPERVISOR-FLAKE-FIX).

        Committed failing-first with a 3s-slow child and an instant
        observer (exit was -SIGTERM: SIGTERM landed before SIG_IGN was
        installed). Fixed form: the child reports handler-ready after
        installing SIG_IGN and the observer forces the work deadline only
        then, so SIGTERM is provably ignored and SIGKILL does the killing.
        """
        script = (
            "import signal, sys, time\n"
            "from pathlib import Path\n"
            "signal.signal(signal.SIGTERM, signal.SIG_IGN)\n"
            "Path(sys.argv[1]).write_text('handler-ready', encoding='utf-8')\n"
            "time.sleep(60)\n"
        )
        clock = FakeClock(0.0)

        with tempfile.TemporaryDirectory() as tmp:
            marker_path = Path(tmp) / "handler-ready"

            def force_work_deadline(_pid: int) -> ProcessCapSample:
                _wait_for_readiness_marker(
                    marker_path,
                    deadline_monotonic=time.monotonic() + 15.0,
                )
                clock.advance(106.0)
                return ProcessCapSample(count=1)

            result = _run_stable(
                [sys.executable, "-c", script, str(marker_path)],
                Path(tmp),
                clock=clock,
                process_cap_observer=force_work_deadline,
                settle_real_seconds=0.01,
            )
        self.assertEqual(result.exit_code, -signal.SIGKILL)
        self.assertIs(result.client_cleanup, True)
        assert result.owned_pgid is not None
        _assert_pgroup_gone(result.owned_pgid)


class StableSupervisorExitStatusTests(unittest.TestCase):
    def test_exact_exit_status_zero(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            result = _run_stable(["/bin/echo", "ok"], Path(tmp), wall_seconds=2, no_output_seconds=2)
        self.assertEqual(result.exit_code, 0)
        self.assertIs(result.client_cleanup, True)

    def test_exact_exit_status_seven(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            result = _run_stable(
                [sys.executable, "-c", "import sys; sys.exit(7)"],
                Path(tmp),
                wall_seconds=2,
                no_output_seconds=2,
            )
        self.assertEqual(result.exit_code, 7)
        self.assertIs(result.client_cleanup, True)

    def test_signal_death_exit_status_preserved(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            result = _run_stable(
                [
                    sys.executable,
                    "-c",
                    (
                        "import os, signal\n"
                        "signal.signal(signal.SIGTERM, signal.SIG_DFL)\n"
                        "os.kill(os.getpid(), signal.SIGTERM)\n"
                    ),
                ],
                Path(tmp),
                wall_seconds=2,
                no_output_seconds=2,
            )
        self.assertIsNotNone(result.exit_code)
        assert result.exit_code is not None
        self.assertIn(
            result.exit_code,
            (-signal.SIGTERM, 128 + signal.SIGTERM),
        )
        telemetry = result.cleanup_telemetry or {}
        self.assertEqual(telemetry.get("wait_count"), 1)
        self.assertEqual(telemetry.get("signal_actions"), [])

    def test_launch_gap_sigterm_pending_then_cleaned(self) -> None:
        launch_started = threading.Event()
        release_launch = threading.Event()
        original_popen = subprocess.Popen

        def slow_launch(*args, **kwargs):
            launch_started.set()
            release_launch.wait(timeout=5.0)
            return original_popen(*args, **kwargs)

        supervisor_pid = os.getpid()

        def send_sigterm_during_launch_gap() -> None:
            if not launch_started.wait(timeout=5.0):
                return
            time.sleep(0.02)
            os.kill(supervisor_pid, signal.SIGTERM)
            time.sleep(0.05)
            release_launch.set()

        with mock.patch("subprocess.Popen", side_effect=slow_launch):
            with tempfile.TemporaryDirectory() as tmp:
                sender = threading.Thread(
                    target=send_sigterm_during_launch_gap,
                    daemon=True,
                )
                sender.start()
                with self.assertRaises(SystemExit) as ctx:
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        Path(tmp),
                        wall_seconds=5,
                        no_output_seconds=5,
                    )
                sender.join(timeout=2.0)
        self.assertEqual(ctx.exception.code, 128 + signal.SIGTERM)


class StableSupervisorWaitOrderingTests(unittest.TestCase):
    def test_no_signal_after_first_popen_wait(self) -> None:
        import d9c_subprocess_budget

        wait_started = False
        sigkill_before_wait: list[bool] = []
        sigkill_after_wait: list[bool] = []
        original_wait = d9c_subprocess_budget._wait_proc_clamped
        original_killpg = os.killpg

        def tracking_wait(
            proc: subprocess.Popen[bytes],
            *,
            deadline_monotonic: float,
            monotonic_now,
        ) -> int:
            nonlocal wait_started
            wait_started = True
            return original_wait(
                proc,
                deadline_monotonic=deadline_monotonic,
                monotonic_now=monotonic_now,
            )

        def tracking_killpg(pgid: int, sig: int) -> None:
            if sig == signal.SIGKILL:
                if wait_started:
                    sigkill_after_wait.append(True)
                else:
                    sigkill_before_wait.append(not wait_started)
            return original_killpg(pgid, sig)

        clock = FakeClock(0.0)

        def force_work_deadline(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=1)

        with tempfile.TemporaryDirectory() as tmp:
            with mock.patch(
                "d9c_subprocess_budget._wait_proc_clamped",
                side_effect=tracking_wait,
            ):
                with mock.patch("os.killpg", side_effect=tracking_killpg):
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        Path(tmp),
                        clock=clock,
                        process_cap_observer=force_work_deadline,
                    )
        self.assertTrue(sigkill_before_wait)
        self.assertTrue(all(sigkill_before_wait))
        self.assertFalse(any(sigkill_after_wait))


class StableSupervisorSoleWaitArbitrationTests(unittest.TestCase):
    def test_concurrent_sole_wait_on_exited_leader_waits_once(self) -> None:
        import d9c_subprocess_budget as budget

        wait_calls: list[int] = []
        original_wait = budget._wait_proc_clamped
        holder_ready = threading.Event()
        release_wait = threading.Event()

        def hooked_wait(
            proc: subprocess.Popen[bytes],
            *,
            deadline_monotonic: float,
            monotonic_now,
        ) -> int:
            wait_calls.append(proc.pid)
            holder_ready.set()
            release_wait.wait(timeout=5.0)
            return original_wait(
                proc,
                deadline_monotonic=deadline_monotonic,
                monotonic_now=monotonic_now,
            )

        slot = budget.reserve_owned_client_reaper_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        proc: subprocess.Popen[bytes] | None = None
        owned_pgid: int | None = None
        try:
            proc = subprocess.Popen(
                [sys.executable, "-c", "import time; time.sleep(120)"],
                start_new_session=True,
            )
            owned_pgid = budget.verify_owned_session(proc.pid)
            anchor = budget.DarwinProcessExitAnchor(proc.pid)
            budget.enrich_owned_client_reaper_slot(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=True,
            )
            os.killpg(owned_pgid, signal.SIGKILL)
            deadline = time.monotonic() + 2.0
            while time.monotonic() < deadline:
                if anchor.poll_leader_exit():
                    break
                time.sleep(0.01)
            self.assertTrue(anchor.poll_leader_exit())
            self.assertTrue(budget.try_activate_owned_client_lease_cleanup(slot))

            def first_attempt() -> int | None:
                with mock.patch.object(budget, "_wait_proc_clamped", side_effect=hooked_wait):
                    return budget.attempt_owned_client_sole_wait(
                        slot,
                        proc,
                        deadline_monotonic=time.monotonic() + 5.0,
                        monotonic_now=time.monotonic,
                    )

            def second_attempt() -> int | None:
                self.assertTrue(holder_ready.wait(timeout=5.0))
                return budget.attempt_owned_client_sole_wait(
                    slot,
                    proc,
                    deadline_monotonic=time.monotonic() + 5.0,
                    monotonic_now=time.monotonic,
                )

            first = threading.Thread(target=first_attempt, daemon=True)
            second = threading.Thread(target=second_attempt, daemon=True)
            first.start()
            second.start()
            release_wait.set()
            _assert_thread_terminated(first, timeout=5.0, label="first sole-wait thread")
            _assert_thread_terminated(second, timeout=5.0, label="second sole-wait thread")
        finally:
            release_wait.set()
            if "first" in locals():
                _assert_thread_terminated(first, timeout=5.0, label="first sole-wait thread")
            if "second" in locals():
                _assert_thread_terminated(second, timeout=5.0, label="second sole-wait thread")
            budget.clear_owned_client_lease_cleanup_active(slot)
            budget.close_owned_client_anchor_once(slot)
            if not budget.finalize_owned_client_reaper(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
            ):
                budget.retain_owned_client_in_reaper(
                    proc,
                    owned_pgid=owned_pgid,
                    slot=slot,
                    monotonic_now=time.monotonic,
                    anchor=anchor,
                    wait_invoked=budget.owned_client_sole_wait_completed(slot),
                    anchor_closed=slot.anchor_closed,
                    identity_proven=True,
                )
                budget.drain_owned_client_reaper(
                    deadline_monotonic=time.monotonic() + 5.0,
                )

        self.assertEqual(len(wait_calls), 1)

    def test_sole_wait_claim_is_exclusive_under_slot_lock(self) -> None:
        import d9c_subprocess_budget as budget

        slot = budget.reserve_owned_client_reaper_slot(
            admission_deadline_monotonic=time.monotonic() + 1.0,
            monotonic_now=time.monotonic,
        )
        try:
            self.assertFalse(budget.try_claim_owned_client_sole_wait(slot, owner="lease"))
            self.assertTrue(budget.try_activate_owned_client_lease_cleanup(slot))
            self.assertTrue(budget.try_claim_owned_client_sole_wait(slot, owner="lease"))
            self.assertFalse(budget.try_claim_owned_client_sole_wait(slot, owner="lease"))
            self.assertFalse(budget.try_claim_owned_client_sole_wait(slot, owner="daemon"))
            budget.mark_owned_client_sole_wait_completed(slot)
            self.assertFalse(budget.try_claim_owned_client_sole_wait(slot, owner="lease"))
        finally:
            budget.clear_owned_client_lease_cleanup_active(slot)
            _cleanup_global_reaper_test_slot(slot)


class StableSupervisorIdentityTests(unittest.TestCase):
    def test_identity_mismatch_before_term_kill_fails_closed(self) -> None:
        clock = FakeClock(0.0)

        def force_work_deadline(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=1)

        def _failing_verifier(_pid: int, _deadline: float) -> tuple[bool, str | None]:
            return False, "session identity mismatch"

        hold: OwnedClientCleanupIncomplete | None = None
        try:
            with tempfile.TemporaryDirectory() as tmp:
                with self.assertRaises(OwnedClientCleanupIncomplete) as ctx:
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        Path(tmp),
                        clock=clock,
                        process_cap_observer=force_work_deadline,
                        session_identity_verifier=_failing_verifier,
                    )
            hold = ctx.exception
            telemetry = hold.telemetry
            self.assertEqual(telemetry.get("identity_status"), "session identity mismatch")
            self.assertNotIn("killpg_sigterm", telemetry.get("signal_actions", []))
            self.assertNotIn("killpg_sigkill", telemetry.get("signal_actions", []))
            self.assertIs(telemetry.get("client_cleanup"), False)
            self.assertTrue(hold.telemetry.get("retained_in_reaper"))
            self.assertEqual(telemetry.get("wait_count"), 0)
        finally:
            telemetry = hold.telemetry if hold is not None else {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )

    def test_identity_mismatch_via_production_launch_path(self) -> None:
        def _failing_verifier(_pid: int, _deadline: float) -> tuple[bool, str | None]:
            return False, "session identity mismatch"

        clock = FakeClock(0.0)

        def force_work_deadline(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=1)

        hold: OwnedClientCleanupIncomplete | None = None
        try:
            with tempfile.TemporaryDirectory() as tmp:
                with self.assertRaises(OwnedClientCleanupIncomplete) as ctx:
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        Path(tmp),
                        clock=clock,
                        process_cap_observer=force_work_deadline,
                        session_identity_verifier=_failing_verifier,
                    )
            hold = ctx.exception
            self.assertEqual(hold.telemetry.get("wait_count"), 0)
        finally:
            telemetry = hold.telemetry if hold is not None else {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )


class StableSupervisorLeaderAbsentTests(unittest.TestCase):
    def test_leader_absent_group_still_live_client_cleanup_false(self) -> None:
        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            gc_pid_path = tmp.name
        script = _leader_exit_with_descendant_script(gc_pid_path)
        hold: OwnedClientCleanupIncomplete | None = None
        try:
            with mock.patch(
                "owned_process_group_lease.observe_owned_process_group_gone_until",
                return_value=(False, "live"),
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(OwnedClientCleanupIncomplete) as ctx:
                        _run_stable(
                            [sys.executable, "-c", script],
                            Path(tmp),
                            wall_seconds=int(LEADER_GROUP_TEST_WALL_SECONDS),
                            no_output_seconds=int(LEADER_GROUP_TEST_NO_OUTPUT_SECONDS),
                            poll_seconds=0.05,
                        )
            hold = ctx.exception
            self.assertIs(hold.telemetry.get("client_cleanup"), False)
            self.assertEqual(hold.telemetry.get("group_probe_status"), "live")
            self.assertTrue(hold.telemetry.get("retained_in_reaper"))
        finally:
            if Path(gc_pid_path).exists():
                gc_pid = Path(gc_pid_path).read_text(encoding="utf-8").strip()
                if gc_pid.isdigit():
                    with suppress(ProcessLookupError, PermissionError):
                        os.kill(int(gc_pid), signal.SIGKILL)
            Path(gc_pid_path).unlink(missing_ok=True)
            telemetry = hold.telemetry if hold is not None else {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )


class StableSupervisorGroupProbeTests(unittest.TestCase):
    def test_esrch_means_group_gone(self) -> None:
        gone, status = probe_owned_process_group_gone(42424242)
        self.assertIs(gone, True)
        self.assertEqual(status, "gone")

    def test_permission_error_not_group_gone(self) -> None:
        with mock.patch("owned_process_group_lease.os.killpg", side_effect=PermissionError):
            gone, status = probe_owned_process_group_gone(424242)
        self.assertIs(gone, False)
        self.assertEqual(status, "permission_denied")

    def test_probe_error_distinct_from_permission(self) -> None:
        with mock.patch("owned_process_group_lease.os.killpg", side_effect=OSError("probe failed")):
            gone, status = probe_owned_process_group_gone(424242)
        self.assertIsNone(gone)
        self.assertEqual(status, "probe_error")

    def test_killpg_statuses_surface_on_stable_path(self) -> None:
        hold: OwnedClientCleanupIncomplete | None = None
        try:
            with mock.patch(
                "owned_process_group_lease.observe_owned_process_group_gone_until",
                return_value=(False, "permission_denied"),
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(OwnedClientCleanupIncomplete) as ctx:
                        _run_stable(
                            ["/bin/sleep", "30"],
                            Path(tmp),
                            wall_seconds=1,
                            no_output_seconds=2,
                            poll_seconds=0.05,
                        )
            hold = ctx.exception
            self.assertIs(hold.telemetry.get("client_cleanup"), False)
            self.assertEqual(hold.telemetry.get("group_probe_status"), "permission_denied")
        finally:
            telemetry = hold.telemetry if hold is not None else {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )


class StableSupervisorObserverInterruptTests(unittest.TestCase):
    def test_one_cleanup_on_keyboard_interrupt_in_observer(self) -> None:
        clock = FakeClock(0.0)
        finalize_calls: list[bool] = []
        original_finalize = OwnedProcessGroupLease.finalize

        def counting_finalize(
            self_lease,
            *,
            abnormal,
            entry_monotonic,
            max_processes_seen=1,
        ):
            finalize_calls.append(abnormal)
            return original_finalize(
                self_lease,
                abnormal=abnormal,
                entry_monotonic=entry_monotonic,
                max_processes_seen=max_processes_seen,
            )

        def exploding_observer(_pid: int) -> ProcessCapSample:
            clock.advance(1.0)
            raise KeyboardInterrupt("observer stop")

        with mock.patch.object(
            OwnedProcessGroupLease,
            "finalize",
            counting_finalize,
        ):
            with self.assertRaises(KeyboardInterrupt):
                with tempfile.TemporaryDirectory() as tmp:
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        Path(tmp),
                        clock=clock,
                        process_cap_observer=exploding_observer,
                    )
        self.assertEqual(len(finalize_calls), 1)

    def test_one_cleanup_on_system_exit_in_observer(self) -> None:
        clock = FakeClock(0.0)
        finalize_calls: list[bool] = []
        original_finalize = OwnedProcessGroupLease.finalize

        def counting_finalize(
            self_lease,
            *,
            abnormal,
            entry_monotonic,
            max_processes_seen=1,
        ):
            finalize_calls.append(abnormal)
            return original_finalize(
                self_lease,
                abnormal=abnormal,
                entry_monotonic=entry_monotonic,
                max_processes_seen=max_processes_seen,
            )

        def exploding_observer(_pid: int) -> ProcessCapSample:
            clock.advance(1.0)
            raise SystemExit(99)

        with mock.patch.object(
            OwnedProcessGroupLease,
            "finalize",
            counting_finalize,
        ):
            with self.assertRaises(SystemExit) as ctx:
                with tempfile.TemporaryDirectory() as tmp:
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        Path(tmp),
                        clock=clock,
                        process_cap_observer=exploding_observer,
                    )
        self.assertEqual(ctx.exception.code, 99)
        self.assertEqual(len(finalize_calls), 1)


class StableSupervisorExternalSigtermTests(unittest.TestCase):
    _SIGTERM_READINESS_DEADLINE_SECONDS = 5.0
    _SIGTERM_WAIT_TIMEOUT_SECONDS = 10.0
    _SIGTERM_STABILITY_ITERATIONS = 8

    def _run_external_signal_pattern_once(
        self,
        tmp_path: Path,
        *,
        signum: int,
        expected_exit: int,
    ) -> None:
        ready_path = tmp_path / "handler-ready.marker"
        owned_pgid_path = tmp_path / "owned-pgid.txt"
        runner = tmp_path / "runner.py"
        runner.write_text(
            f"""\
import sys
from pathlib import Path

sys.path.insert(0, {str(ROOT / "scripts")!r})
from agent_supervisor import ProcessCapSample, run_supervised_d9c_stable

ready_path = Path({str(ready_path)!r})
owned_pgid_path = Path({str(owned_pgid_path)!r})

def on_child_started(pid: int) -> None:
    owned_pgid_path.write_text(str(pid), encoding="utf-8")
    ready_path.write_text("handler-ready", encoding="utf-8")

run_supervised_d9c_stable(
    ["/bin/sleep", "120"],
    Path({str(tmp_path)!r}),
    {{"PATH": "/bin:/usr/bin"}},
    Path("out.log"),
    Path("err.log"),
    wall_seconds=30,
    no_output_seconds=60,
    max_processes=8,
    max_log_bytes=1024,
    poll_seconds=0.1,
    on_child_started=on_child_started,
    process_cap_observer=lambda _pid: ProcessCapSample(count=1),
)
""",
            encoding="utf-8",
        )
        proc = subprocess.Popen(
            [sys.executable, str(runner)],
            cwd=str(tmp_path),
            start_new_session=True,
        )
        owned_child_pgid: int | None = None
        try:
            _wait_for_readiness_marker(
                ready_path,
                deadline_monotonic=time.monotonic() + self._SIGTERM_READINESS_DEADLINE_SECONDS,
            )
            owned_child_pgid = int(owned_pgid_path.read_text(encoding="utf-8").strip())
            os.kill(proc.pid, signum)
            exit_code = proc.wait(timeout=self._SIGTERM_WAIT_TIMEOUT_SECONDS)
            self.assertEqual(exit_code, expected_exit)
            _assert_pgroup_gone(owned_child_pgid, timeout_seconds=2.0)
        finally:
            if owned_child_pgid is not None:
                with suppress(AssertionError, ProcessLookupError, PermissionError, OSError):
                    _terminate_exact_owned_pgid(owned_child_pgid)
            if proc.poll() is None:
                with suppress(ProcessLookupError):
                    os.kill(proc.pid, signal.SIGKILL)
                with suppress(subprocess.TimeoutExpired):
                    proc.wait(timeout=1.0)

    def _run_external_sigterm_handler_pattern_once(self, tmp_path: Path) -> int:
        self._run_external_signal_pattern_once(
            tmp_path,
            signum=signal.SIGTERM,
            expected_exit=143,
        )
        return 143

    def test_external_sigterm_handler_pattern_with_stable_path(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            exit_code = self._run_external_sigterm_handler_pattern_once(Path(tmp))
            self.assertEqual(exit_code, 143)

    def test_external_sigterm_handler_pattern_stable_under_repeated_runs(self) -> None:
        for iteration in range(self._SIGTERM_STABILITY_ITERATIONS):
            with self.subTest(iteration=iteration):
                with tempfile.TemporaryDirectory() as tmp:
                    exit_code = self._run_external_sigterm_handler_pattern_once(Path(tmp))
                    self.assertEqual(exit_code, 143)

    def test_external_sigint_handler_pattern_with_stable_path(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            self._run_external_signal_pattern_once(
                Path(tmp),
                signum=signal.SIGINT,
                expected_exit=130,
            )


class StableSupervisorResourceWarningTests(unittest.TestCase):
    def test_real_subprocess_emits_zero_resource_warnings(self) -> None:
        unraisable: list[object] = []
        old_hook = sys.unraisablehook

        def capture_unraisable(args: object) -> None:
            unraisable.append(args)

        env = dict(_stable_env())
        env["PYTHONWARNINGS"] = "error"
        sys.unraisablehook = capture_unraisable
        try:
            with tempfile.TemporaryDirectory() as tmp:
                run_supervised_d9c_stable(
                    [sys.executable, "-c", "print('stable')"],
                    Path(tmp),
                    env,
                    Path(tmp) / "out.log",
                    Path(tmp) / "err.log",
                    wall_seconds=2,
                    no_output_seconds=2,
                    max_processes=8,
                    max_log_bytes=1024 * 1024,
                    poll_seconds=0.05,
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


class StableSupervisorTimelineTests(unittest.TestCase):
    def test_timeline_boundaries_from_t0(self) -> None:
        timeline = D9cSupervisionTimeline.from_t0(10.0)
        self.assertEqual(timeline.work_end, 115.0)
        self.assertEqual(timeline.term_cap, 120.0)
        # Hard 105/75/180: cleanup cap is work_end + 75 == hard_end.
        self.assertEqual(timeline.client_cleanup_cap, 190.0)
        self.assertEqual(timeline.p0_03_reserve_end, 188.0)
        self.assertEqual(timeline.hard_end, 190.0)

    def test_fake_clock_clamps_term_and_cleanup_deadlines(self) -> None:
        timeline = D9cSupervisionTimeline.from_t0(0.0)
        self.assertEqual(timeline.term_deadline_for_entry(100.0), 105.0)
        self.assertEqual(timeline.term_deadline_for_entry(106.0), 110.0)
        self.assertEqual(timeline.client_cleanup_deadline_for_entry(100.0), 115.0)
        self.assertEqual(timeline.client_cleanup_deadline_for_entry(106.0), 121.0)
        # Absolute cleanup ceiling is hard_end; final-evidence reserve clamps ops.
        self.assertEqual(timeline.client_cleanup_deadline_for_entry(178.0), 178.0)
        self.assertEqual(timeline.client_cleanup_deadline_for_entry(170.0), 178.0)

    def test_work_deadline_at_105_triggers_stable_cleanup(self) -> None:
        clock = FakeClock(0.0)

        def force_work_deadline(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=1)

        with tempfile.TemporaryDirectory() as tmp:
            result = _run_stable(
                [sys.executable, "-c", "import time; time.sleep(60)"],
                Path(tmp),
                clock=clock,
                process_cap_observer=force_work_deadline,
            )
        self.assertEqual(result.stop_reason, "work-deadline")
        self.assertIs(result.client_cleanup, True)


class StableSupervisorMalformedPolicyTests(unittest.TestCase):
    def test_kqueue_unavailable_fails_closed_before_supervision_proceeds(self) -> None:
        exc: BaseException | None = None
        try:
            with mock.patch(
                "owned_process_group_lease.register_darwin_process_exit_anchor",
                return_value=type(
                    "Reg",
                    (),
                    {
                        "anchor": None,
                        "error": OSError(
                            "Darwin kqueue process-exit anchor is required"
                        ),
                        "pending_kqueue_close": None,
                    },
                )(),
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(OSError) as ctx:
                        _run_stable(
                            [sys.executable, "-c", "import time; time.sleep(60)"],
                            Path(tmp),
                            wall_seconds=2,
                            no_output_seconds=2,
                        )
            exc = ctx.exception
        finally:
            telemetry = getattr(exc, "supervisor_cleanup_telemetry", None)
            if not isinstance(telemetry, dict):
                telemetry = {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )

    def test_kqueue_unavailable_anchor_absence_refuses_client_cleanup_success(self) -> None:
        exc: BaseException | None = None
        try:
            with mock.patch(
                "owned_process_group_lease.register_darwin_process_exit_anchor",
                return_value=type(
                    "Reg",
                    (),
                    {
                        "anchor": None,
                        "error": OSError(
                            "Darwin kqueue process-exit anchor is required"
                        ),
                        "pending_kqueue_close": None,
                    },
                )(),
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(OSError) as ctx:
                        _run_stable(
                            [sys.executable, "-c", "import time; time.sleep(60)"],
                            Path(tmp),
                            wall_seconds=2,
                            no_output_seconds=2,
                        )
            exc = ctx.exception
            telemetry = getattr(exc, "supervisor_cleanup_telemetry", None)
            self.assertIsInstance(telemetry, dict)
            assert isinstance(telemetry, dict)
            self.assertIs(telemetry.get("anchor_registered"), False)
            self.assertIs(telemetry.get("client_cleanup"), False)
            self.assertIsNot(telemetry.get("anchor_closed"), True)
        finally:
            telemetry = getattr(exc, "supervisor_cleanup_telemetry", None)
            if not isinstance(telemetry, dict):
                telemetry = {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )
            self.assertEqual(owned_client_reaper_active_count(), 0)


class StableSupervisorReaperDrainDeadlineTests(unittest.TestCase):
    def test_drain_owned_client_reaper_respects_absolute_deadline(self) -> None:
        import d9c_subprocess_budget as budget

        slot = budget.reserve_owned_client_reaper_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(600)"],
            start_new_session=True,
        )
        owned_pgid = os.getpgid(proc.pid)
        leader_pid = proc.pid
        try:
            anchor = budget.DarwinProcessExitAnchor(proc.pid)
            budget.enrich_owned_client_reaper_slot(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=True,
            )
            budget.retain_owned_client_in_reaper(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                identity_proven=True,
            )

            def timeout_wait(
                blocked_proc: subprocess.Popen[bytes],
                *,
                deadline_monotonic: float,
                monotonic_now,
            ) -> int:
                del deadline_monotonic, monotonic_now
                raise subprocess.TimeoutExpired(blocked_proc.args, 0)

            with mock.patch.object(budget, "_wait_proc_clamped", side_effect=timeout_wait):
                start = time.monotonic()
                drained = budget.drain_owned_client_reaper(
                    deadline_monotonic=start + 5.0,
                )
                elapsed = time.monotonic() - start
            self.assertLessEqual(elapsed, 5.5)
            self.assertFalse(drained)
            self.assertGreater(budget.owned_client_reaper_active_count(), 0)
        finally:
            _terminate_exact_owned_pgid(
                owned_pgid,
                expected_leader_pid=leader_pid,
                wait_proc=proc,
            )
            _await_owned_client_reaper_idle()
            self.assertEqual(budget.owned_client_reaper_active_count(), 0)


class StableSupervisorIncompleteTelemetryTests(unittest.TestCase):
    def test_incomplete_cleanup_telemetry_fails_closed_when_group_not_gone(self) -> None:
        hold: OwnedClientCleanupIncomplete | None = None
        try:
            with mock.patch(
                "owned_process_group_lease.observe_owned_process_group_gone_until",
                return_value=(False, "live"),
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(OwnedClientCleanupIncomplete) as ctx:
                        _run_stable(
                            [sys.executable, "-c", "import time; time.sleep(60)"],
                            Path(tmp),
                            wall_seconds=1,
                            no_output_seconds=2,
                            poll_seconds=0.05,
                        )
            hold = ctx.exception
            self.assertIs(hold.telemetry.get("client_cleanup"), False)
            self.assertIs(hold.telemetry.get("owned_process_group_gone"), False)
            self.assertEqual(hold.telemetry.get("group_probe_status"), "live")
            self.assertTrue(hold.telemetry.get("retained_in_reaper"))
        finally:
            telemetry = hold.telemetry if hold is not None else {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )


class StableSupervisorCancelPlanTests(unittest.TestCase):
    def test_plan_owned_client_cancel_external_daemon_builders_never_signaled(self) -> None:
        rows = _darwin_realistic_ps_ok()
        plan = plan_owned_client_cancel(5000, rows, drv_token=DRV_TOKEN)
        self.assertIsInstance(plan, CancelPlan)
        self.assertEqual(plan.signal_pids, frozenset({5000}))
        self.assertTrue(plan.external_pids)
        self.assertFalse(plan.signal_pids & plan.external_pids)
        self.assertIn(5100, plan.external_pids)
        self.assertIn(5102, plan.external_pids)


class StableSupervisorNormalExitTests(unittest.TestCase):
    def test_normal_echo_exit_client_cleanup_true_no_descendant_resources(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            result = _run_stable(["/bin/echo", "hello"], Path(tmp), wall_seconds=2, no_output_seconds=2)
        self.assertEqual(result.exit_code, 0)
        self.assertIs(result.client_cleanup, True)
        self.assertIsNone(result.stop_reason)
        self.assertIsNotNone(result.owned_pgid)
        _assert_pgroup_gone(result.owned_pgid)
        telemetry = result.cleanup_telemetry or {}
        self.assertTrue(telemetry.get("reaped"))
        self.assertEqual(telemetry.get("signal_actions"), [])


class StableSupervisorOwnerAwareInterleavingTests(unittest.TestCase):
    """Deterministic owner-aware lease/daemon interleavings; local barrier cleanup only."""

    def test_lease_wins_interleaving_daemon_no_wait_close_signals_before_wait(
        self,
    ) -> None:
        """Lease owns cleanup: daemon skips wait/close; lease signals only pre-wait."""
        import d9c_subprocess_budget as budget_mod

        daemon_sole_waits: list[bool] = []
        daemon_anchor_closes: list[bool] = []
        killpg_before_wait: list[bool] = []
        wait_started = False
        original_close = budget_mod._AutonomousReaper._attempt_anchor_close
        original_wait = budget_mod._wait_proc_clamped
        original_killpg = os.killpg

        def daemon_sole_wait_barrier() -> None:
            daemon_sole_waits.append(True)

        def tracking_close(self, slot, *, owner: str) -> bool:
            if owner == "daemon":
                daemon_anchor_closes.append(True)
            return original_close(self, slot, owner=owner)

        def tracking_wait(*args, **kwargs):
            nonlocal wait_started
            wait_started = True
            return original_wait(*args, **kwargs)

        def tracking_killpg(pgid: int, sig: signal.Signals) -> None:
            if sig in (signal.SIGTERM, signal.SIGKILL):
                killpg_before_wait.append(not wait_started)
            return original_killpg(pgid, sig)

        set_owned_client_daemon_sole_wait_barrier(daemon_sole_wait_barrier)
        try:
            clock = FakeClock(0.0)

            def force_wall_timeout(_pid: int) -> ProcessCapSample:
                clock.advance(106.0)
                return ProcessCapSample(count=2)

            with mock.patch.object(
                budget_mod._AutonomousReaper, "_attempt_anchor_close", tracking_close
            ):
                with mock.patch.object(
                    budget_mod, "_wait_proc_clamped", side_effect=tracking_wait
                ):
                    with mock.patch("os.killpg", side_effect=tracking_killpg):
                        with tempfile.TemporaryDirectory() as tmp:
                            result = _run_stable(
                                [sys.executable, "-c", "import time; time.sleep(60)"],
                                Path(tmp),
                                clock=clock,
                                process_cap_observer=force_wall_timeout,
                            )
            telemetry = result.cleanup_telemetry or {}
            self.assertEqual(daemon_sole_waits, [])
            self.assertEqual(daemon_anchor_closes, [])
            self.assertEqual(telemetry.get("wait_count"), 1)
            self.assertTrue(killpg_before_wait)
            self.assertTrue(all(killpg_before_wait))
            self.assertIn("killpg_sigterm", telemetry.get("signal_actions", []))
            self.assertIs(result.client_cleanup, True)
            self.assertEqual(owned_client_reaper_active_count(), 0)
        finally:
            _clear_owned_client_barriers()
            self.assertTrue(owned_client_barrier_hooks_clear())
            self.assertEqual(owned_client_reaper_active_count(), 0)

    def test_daemon_claim_wins_interleaving_lease_zero_signals_one_wait(
        self,
    ) -> None:
        """Retained incomplete slot: daemon claims sole wait before lease activation."""
        import d9c_subprocess_budget as budget_mod

        gc_pid_path: str | None = None
        release_thread: threading.Thread | None = None
        lease: OwnedProcessGroupLease | None = None
        daemon_claimed = threading.Event()
        release_daemon = threading.Event()
        activation_attempted = threading.Event()

        def daemon_sole_wait_barrier() -> None:
            daemon_claimed.set()
            if not release_daemon.wait(timeout=10.0):
                raise TimeoutError("daemon sole-wait barrier release timed out")

        def lease_activation_barrier() -> None:
            if not daemon_claimed.wait(timeout=10.0):
                raise TimeoutError("lease activation waited for daemon claim timed out")
            activation_attempted.set()

        def release_daemon_after_activation_attempt() -> None:
            if not activation_attempted.wait(timeout=10.0):
                release_daemon.set()
                return
            release_daemon.set()

        try:
            with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
                gc_pid_path = tmp.name
            # No long-lived descendant: after daemon sole-wait the group is gone without
            # lease signals (daemon-wins must send zero lease killpg).
            script = (
                "import os, sys, time\n"
                f"open({gc_pid_path!r}, 'w').write(str(os.getpid()))\n"
                "sys.stdout.flush()\n"
                "time.sleep(60)\n"
            )
            set_owned_client_daemon_sole_wait_barrier(daemon_sole_wait_barrier)
            set_owned_client_lease_activation_barrier(lease_activation_barrier)
            release_thread = threading.Thread(
                target=release_daemon_after_activation_attempt,
                daemon=True,
            )
            release_thread.start()
            t0 = time.monotonic()
            timeline = D9cSupervisionTimeline.from_t0(t0)
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                stdout_path = tmp_path / "out.log"
                stderr_path = tmp_path / "err.log"
                with stdout_path.open("wb") as stdout_f, stderr_path.open("wb") as stderr_f:
                    lease = OwnedProcessGroupLease.launch(
                        [sys.executable, "-c", script],
                        tmp_path,
                        _stable_env(),
                        stdout_f,
                        stderr_f,
                        timeline=timeline,
                        monotonic_now=time.monotonic,
                        sleeper=time.sleep,
                        admission_deadline_monotonic=time.monotonic() + 5.0,
                    )
                # Force leader exit so daemon drain can claim sole wait before lease.
                os.kill(lease.proc.pid, signal.SIGKILL)
                deadline = time.monotonic() + 5.0
                while time.monotonic() < deadline:
                    if lease.poll_leader_exit():
                        break
                    time.sleep(0.02)
                self.assertTrue(lease.poll_leader_exit())
                self.assertIsNotNone(lease.reaper_slot)
                budget_mod.retain_owned_client_in_reaper(
                    lease.proc,
                    owned_pgid=lease.owned_pgid,
                    slot=lease.reaper_slot,
                    monotonic_now=time.monotonic,
                    anchor=lease.anchor,
                    wait_invoked=False,
                    anchor_closed=False,
                    identity_proven=True,
                )
                lease._run_cleanup_once(
                    abnormal=True,
                    entry_monotonic=time.monotonic(),
                )
                telemetry = lease.telemetry()
                self.assertTrue(daemon_claimed.is_set())
                self.assertFalse(lease.lease_owns_cleanup)
                self.assertEqual(telemetry.get("wait_count"), 1)
                self.assertEqual(telemetry.get("signal_actions"), [])
        finally:
            release_daemon.set()
            activation_attempted.set()
            if release_thread is not None:
                _assert_thread_terminated(
                    release_thread,
                    timeout=5.0,
                    label="daemon-release thread",
                )
            _clear_owned_client_barriers()
            lease_pgid = lease.owned_pgid if lease is not None else None
            lease_pid = lease.proc.pid if lease is not None and lease.proc is not None else None
            if gc_pid_path is not None:
                if Path(gc_pid_path).exists():
                    gc_pid = Path(gc_pid_path).read_text(encoding="utf-8").strip()
                    if gc_pid.isdigit():
                        with suppress(ProcessLookupError, PermissionError):
                            os.kill(int(gc_pid), signal.SIGKILL)
                Path(gc_pid_path).unlink(missing_ok=True)
            _finish_retained_owned_client(
                owned_pgid=lease_pgid if isinstance(lease_pgid, int) else None,
                child_pid=lease_pid if isinstance(lease_pid, int) else None,
            )
            self.assertTrue(owned_client_barrier_hooks_clear())
            self.assertEqual(owned_client_reaper_active_count(), 0)


class StableSupervisorSleeperLocalCleanupTests(unittest.TestCase):
    """Every test-created sleeper must be reaped locally; no module-level repair."""

    def test_created_sleeper_cleaned_locally_even_if_body_fails(self) -> None:
        proc: subprocess.Popen[bytes] | None = None
        owned_pgid: int | None = None
        leader_pid: int | None = None
        body_failed = False
        try:
            proc = subprocess.Popen(
                [sys.executable, "-c", "import time; time.sleep(600)"],
                start_new_session=True,
            )
            leader_pid = proc.pid
            owned_pgid = os.getpgid(proc.pid)
            raise RuntimeError("forced failure after sleeper launch")
        except RuntimeError:
            body_failed = True
        finally:
            self.assertTrue(body_failed)
            self.assertIsNotNone(owned_pgid)
            assert owned_pgid is not None
            _terminate_exact_owned_pgid(
                owned_pgid,
                expected_leader_pid=leader_pid,
                wait_proc=proc,
            )
            with self.assertRaises((ProcessLookupError, PermissionError)):
                os.kill(leader_pid, 0)

    def test_run_stable_callback_failure_cleans_exact_owned_pgid(self) -> None:
        owned: dict[str, int] = {}
        caught: BaseException | None = None

        def boom(pid: int) -> None:
            owned["pid"] = pid
            owned["pgid"] = os.getpgid(pid)
            raise RuntimeError("forced on_child_started failure")

        try:
            with tempfile.TemporaryDirectory() as tmp:
                with self.assertRaises(RuntimeError) as ctx:
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(600)"],
                        Path(tmp),
                        on_child_started=boom,
                    )
            caught = ctx.exception
            self.assertIn("pgid", owned)
            with self.assertRaises((ProcessLookupError, PermissionError)):
                os.kill(owned["pid"], 0)
            self.assertEqual(owned_client_reaper_active_count(), 0)
        finally:
            telemetry = getattr(caught, "supervisor_cleanup_telemetry", None)
            if not isinstance(telemetry, dict):
                telemetry = {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            if "pgid" in owned and not isinstance(raw_pgid, int):
                raw_pgid = owned["pgid"]
                raw_pid = owned.get("pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )


class StableSupervisorContractWiringTests(unittest.TestCase):
    def test_run_supervised_d9c_check_selects_stable_path(self) -> None:
        with mock.patch("agent_supervisor.run_supervised") as supervised:
            supervised.return_value = SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason=None,
                stdout_path=Path("/tmp/out"),
                stderr_path=Path("/tmp/err"),
                client_cleanup=True,
            )
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                run_supervised_d9c_check(
                    argv=["/bin/true"],
                    cwd=tmp_path,
                    env={"PATH": "/bin:/usr/bin"},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                    max_processes=2,
                )
            supervised.assert_called_once()
            kwargs = supervised.call_args.kwargs
            self.assertEqual(
                kwargs.get("cleanup_policy"),
                "stable_owned_client",
            )
            self.assertEqual(kwargs.get("process_cap_metric"), "complete_tree")
            self.assertIsNotNone(kwargs.get("process_cap_observer"))

    def test_run_supervised_d9c_check_missing_token_uses_fail_closed_observer(self) -> None:
        with mock.patch("agent_supervisor.run_supervised") as supervised:
            from agent_supervisor import (
                SupervisorResult,
                fail_closed_complete_tree_process_cap_observer,
            )

            supervised.return_value = SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason="attribution-unavailable",
                stdout_path=Path("/tmp/out"),
                stderr_path=Path("/tmp/err"),
                client_cleanup=True,
            )
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                run_supervised_d9c_check(
                    argv=["/bin/true"],
                    cwd=tmp_path,
                    env={"PATH": "/bin:/usr/bin"},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                    max_processes=2,
                )
            observer = supervised.call_args.kwargs.get("process_cap_observer")
            self.assertIs(observer, fail_closed_complete_tree_process_cap_observer)

    def test_run_supervised_stable_policy_rejects_before_popen(self) -> None:
        from agent_supervisor import (
            STABLE_OWNED_CLIENT_CLEANUP_POLICY,
            run_supervised,
        )

        with mock.patch("agent_supervisor.subprocess.Popen") as popen:
            with self.assertRaises(ValueError):
                run_supervised(
                    argv=[sys.executable, "-c", "pass"],
                    cwd=Path("."),
                    env={"PATH": os.environ.get("PATH", "/bin:/usr/bin")},
                    stdout_path=Path("/tmp/out.log"),
                    stderr_path=Path("/tmp/err.log"),
                    wall_seconds=5,
                    no_output_seconds=5,
                    max_processes=2,
                    max_log_bytes=1024,
                    cleanup_policy=STABLE_OWNED_CLIENT_CLEANUP_POLICY,
                    process_cap_metric="client_pgid_only",
                )
            popen.assert_not_called()

    def test_run_supervised_invalid_cleanup_policy_rejects_before_popen(self) -> None:
        from agent_supervisor import run_supervised

        with mock.patch("agent_supervisor.subprocess.Popen") as popen:
            with self.assertRaises(ValueError):
                run_supervised(
                    argv=[sys.executable, "-c", "pass"],
                    cwd=Path("."),
                    env={"PATH": os.environ.get("PATH", "/bin:/usr/bin")},
                    stdout_path=Path("/tmp/out.log"),
                    stderr_path=Path("/tmp/err.log"),
                    wall_seconds=5,
                    no_output_seconds=5,
                    max_processes=2,
                    max_log_bytes=1024,
                    cleanup_policy="bogus_policy",
                    process_cap_metric="complete_tree",
                )
            popen.assert_not_called()

    def test_run_supervised_stable_policy_delegates_to_stable_wrapper(self) -> None:
        from agent_supervisor import (
            STABLE_OWNED_CLIENT_CLEANUP_POLICY,
            run_supervised,
        )

        with mock.patch("agent_supervisor.run_supervised_d9c_stable") as stable:
            stable.return_value = SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason=None,
                stdout_path=Path("/tmp/out"),
                stderr_path=Path("/tmp/err"),
                client_cleanup=True,
            )
            with mock.patch("agent_supervisor.subprocess.Popen") as popen:
                run_supervised(
                    argv=[sys.executable, "-c", "pass"],
                    cwd=Path("."),
                    env={"PATH": os.environ.get("PATH", "/bin:/usr/bin")},
                    stdout_path=Path("/tmp/out.log"),
                    stderr_path=Path("/tmp/err.log"),
                    wall_seconds=5,
                    no_output_seconds=5,
                    max_processes=2,
                    max_log_bytes=1024,
                    cleanup_policy=STABLE_OWNED_CLIENT_CLEANUP_POLICY,
                    process_cap_metric="complete_tree",
                )
            popen.assert_not_called()
            stable.assert_called_once()
            self.assertIsNotNone(stable.call_args.kwargs.get("process_cap_observer"))

    def test_run_supervised_stable_missing_observer_uses_fail_closed_before_popen(self) -> None:
        from agent_supervisor import (
            STABLE_OWNED_CLIENT_CLEANUP_POLICY,
            fail_closed_complete_tree_process_cap_observer,
            run_supervised,
        )

        with mock.patch("agent_supervisor.run_supervised_d9c_stable") as stable:
            stable.return_value = SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason="attribution-unavailable",
                stdout_path=Path("/tmp/out"),
                stderr_path=Path("/tmp/err"),
                client_cleanup=True,
            )
            with mock.patch("agent_supervisor.subprocess.Popen") as popen:
                run_supervised(
                    argv=[sys.executable, "-c", "pass"],
                    cwd=Path("."),
                    env={"PATH": os.environ.get("PATH", "/bin:/usr/bin")},
                    stdout_path=Path("/tmp/out.log"),
                    stderr_path=Path("/tmp/err.log"),
                    wall_seconds=5,
                    no_output_seconds=5,
                    max_processes=2,
                    max_log_bytes=1024,
                    cleanup_policy=STABLE_OWNED_CLIENT_CLEANUP_POLICY,
                    process_cap_metric="complete_tree",
                )
            popen.assert_not_called()
            observer = stable.call_args.kwargs.get("process_cap_observer")
            self.assertIs(observer, fail_closed_complete_tree_process_cap_observer)

    def test_fail_closed_observer_stops_stable_supervision_safely(self) -> None:
        from agent_supervisor import (
            STABLE_OWNED_CLIENT_CLEANUP_POLICY,
            run_supervised,
        )

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            started = time.monotonic()
            result = run_supervised(
                argv=[sys.executable, "-c", "import time; time.sleep(600)"],
                cwd=tmp_path,
                env={"PATH": os.environ.get("PATH", "/bin:/usr/bin")},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                cleanup_policy=STABLE_OWNED_CLIENT_CLEANUP_POLICY,
                process_cap_metric="complete_tree",
            )
            elapsed = time.monotonic() - started
            try:
                self.assertEqual(result.stop_reason, "attribution-unavailable")
                self.assertLess(elapsed, 5.0)
                self.assertIsNotNone(result.owned_pgid)
                _assert_pgroup_gone(result.owned_pgid)
            finally:
                _finish_retained_owned_client(
                    owned_pgid=result.owned_pgid,
                    child_pid=result.child_pid,
                )

    def test_validate_d9c_required_cleanup_policy_rejects_missing_stable(self) -> None:
        from d9c_supervision_contract import validate_d9c_required_cleanup_policy

        with self.assertRaises(D9cSupervisionContractError):
            validate_d9c_required_cleanup_policy("client_pgid_only")

    def test_v4_contract_append_only_fields(self) -> None:
        v3 = json.loads(CONTRACT_V3_PATH.read_text(encoding="utf-8"))
        v4 = json.loads(CONTRACT_V4_PATH.read_text(encoding="utf-8"))
        self.assertEqual(v4["schema_version"], 4)
        self.assertEqual(v3["caps"], v4["caps"])
        self.assertEqual(v3["supervision_deadlines"], v4["supervision_deadlines"])
        self.assertEqual(v3["client_argv_exact"], v4["client_argv_exact"])
        enforcement_v3 = dict(v3["supervision_enforcement"])
        enforcement_v4 = dict(v4["supervision_enforcement"])
        for key, value in enforcement_v3.items():
            if key in {"cleanup_reserve_seconds_status", "note"}:
                continue
            self.assertEqual(enforcement_v4.get(key), value, msg=key)
        self.assertEqual(
            enforcement_v4["cleanup_reserve_seconds_status"],
            "pending_p0_02_adversarial_review",
        )
        self.assertEqual(
            enforcement_v4["stable_owned_client_supervisor_path"],
            "run_supervised_d9c_stable",
        )
        self.assertIn("label_mapping_note", v4)
        self.assertIn("p0_03_daemon_disappearance_status", enforcement_v4)


class StableSupervisorP0RemediationTests(unittest.TestCase):
    def test_missed_descendant_count_one_still_term_kill_before_wait(self) -> None:
        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            gc_pid_path = tmp.name
        script = _leader_exit_with_descendant_script(gc_pid_path)
        killpg_calls: list[tuple[int, int]] = []
        original_killpg = os.killpg

        def tracking_killpg(pgid: int, sig: int) -> None:
            if sig != 0:
                killpg_calls.append((pgid, sig))
            return original_killpg(pgid, sig)

        def single_count_observer(_pid: int) -> ProcessCapSample:
            return ProcessCapSample(count=1)

        try:
            with mock.patch("os.killpg", side_effect=tracking_killpg):
                with tempfile.TemporaryDirectory() as tmp:
                    result = _run_stable(
                        [sys.executable, "-c", script],
                        Path(tmp),
                        wall_seconds=int(LEADER_GROUP_TEST_WALL_SECONDS),
                        no_output_seconds=int(LEADER_GROUP_TEST_NO_OUTPUT_SECONDS),
                        poll_seconds=0.05,
                        process_cap_observer=single_count_observer,
                    )
            term_calls = [item for item in killpg_calls if item[1] == signal.SIGTERM]
            kill_calls = [item for item in killpg_calls if item[1] == signal.SIGKILL]
            self.assertTrue(term_calls)
            self.assertTrue(kill_calls)
            self.assertIs(result.client_cleanup, True)
        finally:
            if Path(gc_pid_path).exists():
                gc_pid = Path(gc_pid_path).read_text(encoding="utf-8").strip()
                if gc_pid.isdigit():
                    with suppress(ProcessLookupError, PermissionError):
                        os.kill(int(gc_pid), signal.SIGKILL)
            Path(gc_pid_path).unlink(missing_ok=True)
            _await_owned_client_reaper_idle()

    def test_on_child_started_callback_failure_exactly_one_wait(self) -> None:
        wait_calls: list[bool] = []
        import d9c_subprocess_budget as budget_mod

        original_wait = budget_mod._wait_proc_clamped

        def counting_wait(*args, **kwargs):
            wait_calls.append(True)
            return original_wait(*args, **kwargs)

        def exploding_callback(_pid: int) -> None:
            raise RuntimeError("callback refused")

        caught: BaseException | None = None
        try:
            with mock.patch.object(budget_mod, "_wait_proc_clamped", side_effect=counting_wait):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(RuntimeError) as ctx:
                        _run_stable(
                            [sys.executable, "-c", "import time; time.sleep(60)"],
                            Path(tmp),
                            on_child_started=exploding_callback,
                        )
            caught = ctx.exception
            self.assertEqual(len(wait_calls), 1)
        finally:
            telemetry = getattr(caught, "supervisor_cleanup_telemetry", None)
            if not isinstance(telemetry, dict):
                telemetry = {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )

    def test_finalize_stage_baseexception_recorded_via_production_path(self) -> None:
        clock = FakeClock(0.0)

        def force_work_deadline(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=1)

        hold: OwnedClientCleanupIncomplete | None = None
        try:
            with mock.patch(
                "owned_process_group_lease._signal_killpg",
                side_effect=OSError("term signal blocked"),
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(OwnedClientCleanupIncomplete) as ctx:
                        _run_stable(
                            [sys.executable, "-c", "import time; time.sleep(60)"],
                            Path(tmp),
                            clock=clock,
                            process_cap_observer=force_work_deadline,
                        )
            hold = ctx.exception
            stages = [item["stage"] for item in hold.stage_errors]
            self.assertIn("term_signal", stages)
        finally:
            telemetry = hold.telemetry if hold is not None else {}
            raw_pgid = telemetry.get("owned_pgid")
            raw_pid = telemetry.get("child_pid")
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )

    def test_real_zombie_child_in_owned_group_is_reaped(self) -> None:
        script = (
            "import os, sys, time\n"
            "child = os.fork()\n"
            "if child == 0:\n"
            "    os._exit(0)\n"
            "time.sleep(120)\n"
        )
        with tempfile.TemporaryDirectory() as tmp:
            result = _run_stable(
                [sys.executable, "-c", script],
                Path(tmp),
                wall_seconds=2,
                no_output_seconds=2,
                poll_seconds=0.05,
            )
        self.assertIs(result.client_cleanup, True)
        self.assertIsNotNone(result.owned_pgid)
        states = subprocess.run(
            ["ps", "-g", str(result.owned_pgid), "-o", "state="],
            capture_output=True,
            text=True,
            check=False,
        )
        if states.returncode == 0:
            for state in states.stdout.splitlines():
                if "Z" in state:
                    self.fail(f"zombie process remained in owned pgid: {state!r}")

    def test_cleanup_deadline_at_hard_end_never_borrows_p0_03_window(self) -> None:
        timeline = D9cSupervisionTimeline.from_t0(0.0)
        # Full cleanup reserve may reach p0_03_reserve_end; never past it into
        # the final-evidence window before hard_end.
        self.assertEqual(
            timeline.client_cleanup_deadline_for_entry(178.0),
            timeline.p0_03_reserve_end,
        )
        self.assertEqual(
            timeline.client_cleanup_deadline_for_entry(179.0),
            timeline.p0_03_reserve_end,
        )
        self.assertLessEqual(
            timeline.client_cleanup_deadline_for_entry(178.0),
            timeline.p0_03_reserve_end,
        )
        self.assertLess(timeline.p0_03_reserve_end, timeline.hard_end)

    def test_v4_probe_contract_loads_with_exact_execution_id(self) -> None:
        contract = load_v4_probe_contract()
        self.assertEqual(contract["schema_version"], 4)
        self.assertEqual(
            contract["execution_gate"]["required_execution_evidence_id"],
            "2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-execution-v4",
        )

    def test_run_supervised_d9c_check_uses_v4_typed_timeline_not_goal_defaults(self) -> None:
        clock = FakeClock(100.0)
        captured: dict[str, object] = {}

        def capture_stable(**kwargs):
            captured.update(kwargs)
            return SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason=None,
                stdout_path=kwargs["stdout_path"],
                stderr_path=kwargs["stderr_path"],
                client_cleanup=True,
            )

        with mock.patch("agent_supervisor.run_supervised_d9c_stable", side_effect=capture_stable):
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                run_supervised_d9c_check(
                    ["/bin/echo", "ok"],
                    tmp_path,
                    _stable_env(),
                    tmp_path / "out.log",
                    tmp_path / "err.log",
                    monotonic_now=clock,
                )
        self.assertEqual(captured.get("wall_seconds"), 180)
        self.assertEqual(captured.get("no_output_seconds"), 180)
        timeline = captured.get("supervision_timeline")
        self.assertIsNotNone(timeline)
        assert timeline is not None
        self.assertEqual(timeline.work_end, 205.0)
        self.assertEqual(timeline.hard_end, 280.0)


class StableSupervisorIntegrationCommitTests(unittest.TestCase):
    def test_parent_integration_commit_recorded(self) -> None:
        self.assertEqual(PARENT_INTEGRATION_COMMIT, "f8798c9ce90df699822d9ccaf61655f85644caad")


class StableSupervisorSliceEvidenceTests(unittest.TestCase):
    EVIDENCE_DIR = ROOT / (
        "oracle/0001/evidence/"
        "2026-08-27T093000Z-0020-rev47-d9c-p0-slice2-stable-supervisor"
    )
    EXECUTION_V4_DIR = ROOT / (
        "oracle/0001/evidence/"
        "2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-execution-v4"
    )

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
            "behavioral-red-test-output.txt",
            "d9c-attribution-probe-check-output.txt",
            "eighth-adversarial-rejection-record.json",
            "eleventh-adversarial-rejection-record.json",
            "fifteenth-adversarial-rejection-record.json",
            "sixteenth-adversarial-acceptance-record.json",
            "fifth-adversarial-rejection-record.json",
            "first-adversarial-rejection-record.json",
            "fourteenth-adversarial-rejection-record.json",
            "fourth-adversarial-rejection-record.json",
            "green-broader-output.txt",
            "green-test-output.txt",
            "green-test-summary.json",
            "invalidated-broader-output-2026-08-28T003500Z-cancelled-run.meta.json",
            "invalidated-broader-output-2026-08-28T003500Z-cancelled-run.txt",
            "invalidated-broader-output-2026-08-28T013500Z-combined-run-failed.meta.json",
            "invalidated-broader-output-2026-08-28T013500Z-combined-run-failed.txt",
            "invalidated-diagnostic-output-2026-08-28T042100Z-orphan-slot-sameproc-harness-import-path-failed.meta.json",
            "invalidated-diagnostic-output-2026-08-28T042100Z-orphan-slot-sameproc-harness-import-path-failed.txt",
            "invalidated-failfast-diagnostic-2026-08-28T033400Z-tearDownModule-stale-slot.meta.json",
            "invalidated-failfast-diagnostic-2026-08-28T033400Z-tearDownModule-stale-slot.txt",
            "invalidated-failfast-diagnostic-2026-08-28T044000Z-timeout-90-truncated.meta.json",
            "invalidated-full-bounded-fifteenth-2026-08-28T061500Z-pre-fix-failures.meta.json",
            "invalidated-full-bounded-fourteenth-2026-08-28T054400Z-timeout-180-truncated.meta.json",
            "invalidated-full-bounded-fourteenth-2026-08-28T054600Z-timeout-200-truncated.meta.json",
            "invalidated-full-bounded-fourteenth-2026-08-28T054800Z-timeout-240-truncated.meta.json",
            "invalidated-full-bounded-fourteenth-2026-08-28T054900Z-pre-fix-failures.meta.json",
            "invalidated-gate-combined-slice2-slice1-2026-08-28T021400Z-tail-pipeline-terminated.meta.json",
            "invalidated-gate-combined-slice2-slice1-2026-08-28T021400Z-tail-pipeline-terminated.txt",
            "invalidated-make-ready-eleventh-2026-08-28T025800Z-stale-manifest.meta.json",
            "invalidated-make-ready-ninth-2026-08-28T012413Z-unbounded-or-truncated.meta.json",
            "invalidated-make-ready-ninth-2026-08-28T012413Z-unbounded-or-truncated.txt",
            "invalidated-make-ready-ninth-2026-08-28T012927Z-terminated-unbounded-empty.meta.json",
            "invalidated-make-ready-ninth-2026-08-28T012927Z-terminated-unbounded-empty.txt",
            "invalidated-make-ready-ninth-2026-08-28T013800Z-unbounded-time-truncated.meta.json",
            "invalidated-make-ready-ninth-2026-08-28T013800Z-unbounded-time-truncated.txt",
            "invalidated-make-ready-output-2026-08-28T012400Z-stale-212s-vs-196.3s-handoff.meta.json",
            "invalidated-make-ready-output-2026-08-28T012400Z-stale-212s-vs-196.3s-handoff.txt",
            "invalidated-make-ready-output-2026-08-28T020000Z-manifest-self-reference-failed.meta.json",
            "invalidated-make-ready-output-2026-08-28T020000Z-manifest-self-reference-failed.txt",
            "invalidated-make-ready-sixteenth-2026-08-28T065200Z-stale-manifest.meta.json",
            "invalidated-make-ready-sixteenth-2026-08-28T065200Z-stale-manifest.txt",
            "invalidated-make-ready-sixteenth-2026-08-28T070600Z-incomplete-manifest.meta.json",
            "invalidated-make-ready-sixteenth-2026-08-28T070600Z-incomplete-manifest.txt",
            "invalidated-make-ready-twelfth-2026-08-28T041200Z-evidence-expected-set-membership.meta.json",
            "invalidated-make-ready-twelfth-2026-08-28T041800Z-incomplete-artifact-hashes-manifest.meta.json",
            "invalidated-slice1-separate-2026-08-28T022620Z-admission-hang-terminated.meta.json",
            "invalidated-slice1-separate-2026-08-28T022620Z-admission-hang-terminated.txt",
            "invalidated-slice2-separate-2026-08-28T035600Z-identity-order-dependent-failure.meta.json",
            "invalidated-slice2-separate-2026-08-28T035600Z-identity-order-dependent-failure.txt",
            "make-ready-output.txt",
            "make-ready-pre-final-pass-output.txt",
            "ninth-adversarial-rejection-record.json",
            "parent-behavioral-red-test-output.txt",
            "red-test-output.txt",
            "red-test-summary.json",
            "seventh-adversarial-rejection-record.json",
            "sixth-adversarial-rejection-record.json",
            "slice-record.json",
            "staging-hygiene-record.json",
            "structural-red-test-output.txt",
            "tenth-adversarial-rejection-record.json",
            "third-adversarial-rejection-ops-incident-2026-08-28T031800Z.json",
            "third-adversarial-rejection-record.json",
            "thirteenth-adversarial-rejection-record.json",
            "twelfth-adversarial-rejection-record.json",
        }
        self.assertEqual(set(basenames), expected)

    def test_artifact_hashes_includes_sha256sums_excludes_self(self) -> None:
        import hashlib

        evidence = self.EVIDENCE_DIR
        hashes_path = evidence / "artifact-hashes.json"
        payload = json.loads(hashes_path.read_text(encoding="utf-8"))
        self.assertNotIn("artifact-hashes.json", payload["files"])
        self.assertIn("SHA256SUMS", payload["files"])
        sums_digest = hashlib.sha256(
            (evidence / "SHA256SUMS").read_bytes()
        ).hexdigest()
        self.assertEqual(payload["files"]["SHA256SUMS"], sums_digest)

    def test_execution_v4_binding_record_matches_contract(self) -> None:
        binding = json.loads(
            (self.EXECUTION_V4_DIR / "contract-binding-record.json").read_text(
                encoding="utf-8"
            )
        )
        contract = json.loads(CONTRACT_V4_PATH.read_text(encoding="utf-8"))
        self.assertEqual(
            binding["evidence_id"],
            "2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-execution-v4",
        )
        self.assertEqual(
            binding["required_execution_evidence_id"],
            contract["execution_gate"]["required_execution_evidence_id"],
        )
        import hashlib

        digest = hashlib.sha256(CONTRACT_V4_PATH.read_bytes()).hexdigest()
        self.assertEqual(binding["contract_sha256"], digest)
        self.assertFalse(binding["execution_permitted"])
        self.assertFalse(binding["live_probe_permitted"])
        self.assertIsNone(binding["binding_integration_commit"])
        self.assertEqual(
            binding["binding_integration_commit_status"],
            "pending_slice2_integration",
        )


def _fourth_review_preflight() -> object:
    from d9c_live_attribution_probe import PreflightLaunchResult

    return PreflightLaunchResult(
        launch_decision="LAUNCH_OK",
        output_absent_proven=True,
        drv_path=f"/nix/store/{DRV_TOKEN}-d9c-attribution-probe-stimulus.drv",
        drv_token=DRV_TOKEN,
        client_argv=[],
    )


def _fourth_review_builder_telemetry() -> object:
    from d9c_live_attribution_probe import BuilderWindowTelemetry

    return BuilderWindowTelemetry(
        stimulus_window_observed=True,
        polls_while_client_alive=1,
        polls_with_daemon_candidate=1,
        polls_with_external_builder_pids=0,
        attribution_worst_state="ok",
        same_drv_ambiguity=False,
        pid_reuse_detected=False,
        first_poll_elapsed_seconds=0.1,
        client_exit_elapsed_seconds=1.0,
        build_phase_seconds_expected=45,
    )


class FourthAdversarialRemediationTests(unittest.TestCase):
    """Third adversarial rejection remediation: drain/telemetry/observer/signal paths."""

    def test_drain_once_skips_wait_close_while_lease_cleanup_active(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        sole_wait_calls: list[bool] = []
        anchor_close_calls: list[bool] = []
        original_sole = reaper._attempt_sole_wait
        original_close = reaper._attempt_anchor_close

        def tracking_sole_wait(*args, **kwargs):
            sole_wait_calls.append(True)
            return original_sole(*args, **kwargs)

        def tracking_anchor_close(*args, **kwargs):
            anchor_close_calls.append(True)
            return original_close(*args, **kwargs)

        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(60)"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        owned_pgid = budget_mod.verify_owned_session(proc.pid)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=True,
        )
        reaper.mark_lease_cleanup_active(slot)
        reaper.retain_incomplete(
            proc,
            owned_pgid=owned_pgid,
            slot=slot,
            monotonic_now=time.monotonic,
            anchor=anchor,
            identity_proven=True,
        )
        try:
            with mock.patch.object(reaper, "_attempt_sole_wait", side_effect=tracking_sole_wait):
                with mock.patch.object(
                    reaper, "_attempt_anchor_close", side_effect=tracking_anchor_close
                ):
                    anchor._leader_exited = True
                    reaper._drain_once(
                        work_deadline_monotonic=time.monotonic() + 1.0,
                        monotonic_now=time.monotonic,
                    )
            self.assertEqual(sole_wait_calls, [])
            self.assertEqual(anchor_close_calls, [])
        finally:
            proc.terminate()
            proc.stdout.close()
            proc.stderr.close()
            try:
                proc.wait(timeout=2)
            except subprocess.TimeoutExpired:
                proc.kill()
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_leader_exited_production_path_one_wait_no_post_wait_drain(self) -> None:
        import d9c_subprocess_budget as budget_mod

        with tempfile.NamedTemporaryFile(mode="w", delete=False, suffix=".pid") as tmp:
            gc_pid_path = tmp.name
        script = (
            "import os, sys, time, signal\n"
            "pid = os.fork()\n"
            "if pid == 0:\n"
            "    signal.signal(signal.SIGHUP, signal.SIG_IGN)\n"
            f"    open({gc_pid_path!r}, 'w').write(str(os.getpid()))\n"
            "    time.sleep(60)\n"
            "    sys.exit(0)\n"
            "os._exit(0)\n"
        )
        drain_sole_waits: list[bool] = []
        original_drain = budget_mod._AutonomousReaper._drain_once

        def tracking_drain(self, *, work_deadline_monotonic, monotonic_now):
            with self._lock:
                cleanup_active = any(
                    slot.lease_cleanup_active and slot.incomplete for slot in self._slots
                )
            if cleanup_active:
                original_sole = self._attempt_sole_wait

                def drain_sole(*args, **kwargs):
                    drain_sole_waits.append(True)
                    return original_sole(*args, **kwargs)

                with mock.patch.object(self, "_attempt_sole_wait", side_effect=drain_sole):
                    with mock.patch.object(self, "_attempt_anchor_close") as close_mock:
                        original_drain(
                            self,
                            work_deadline_monotonic=work_deadline_monotonic,
                            monotonic_now=monotonic_now,
                        )
                        if close_mock.called:
                            drain_sole_waits.append(True)
                return
            return original_drain(
                self,
                work_deadline_monotonic=work_deadline_monotonic,
                monotonic_now=monotonic_now,
            )

        try:
            with mock.patch.object(
                budget_mod._AutonomousReaper, "_drain_once", tracking_drain
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    result = _run_stable(
                        [sys.executable, "-c", script],
                        Path(tmp),
                        wall_seconds=int(LEADER_GROUP_TEST_WALL_SECONDS),
                        no_output_seconds=int(LEADER_GROUP_TEST_NO_OUTPUT_SECONDS),
                        poll_seconds=0.05,
                        process_cap_observer=lambda _pid: ProcessCapSample(count=2),
                    )
            telemetry = result.cleanup_telemetry or {}
            self.assertEqual(drain_sole_waits, [])
            self.assertIs(result.client_cleanup, True)
            self.assertEqual(telemetry.get("wait_count"), 1)
            self.assertIs(telemetry.get("owned_process_group_gone"), True)
        finally:
            Path(gc_pid_path).unlink(missing_ok=True)

    def test_null_observer_rejected_before_popen(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            stdout = tmp_path / "out.log"
            stderr = tmp_path / "err.log"
            result = run_supervised_d9c_stable(
                argv=[sys.executable, "-c", "print('x')"],
                cwd=tmp_path,
                env={"PATH": os.environ.get("PATH", "/bin:/usr/bin")},
                stdout_path=stdout,
                stderr_path=stderr,
                wall_seconds=5,
                no_output_seconds=5,
                max_processes=8,
                max_log_bytes=1_000_000,
                process_cap_observer=None,
            )
        self.assertEqual(result.stop_reason, "attribution-unavailable")
        self.assertIsNone(result.child_pid)
        self.assertIsNone(result.client_cleanup)

    def test_derive_probe_outcome_absent_telemetry_probe_refused(self) -> None:
        from d9c_live_attribution_probe import derive_probe_outcome

        preflight = _fourth_review_preflight()
        telemetry = _fourth_review_builder_telemetry()
        result = SupervisorResult(
            exit_code=0,
            wall_seconds=1.0,
            log_bytes=0,
            max_processes=1,
            stop_reason=None,
            stdout_path=Path("/tmp/out"),
            stderr_path=Path("/tmp/err"),
            client_cleanup=True,
            cleanup_telemetry=None,
        )
        outcome = derive_probe_outcome(
            preflight=preflight,
            telemetry=telemetry,
            builder_classification="ok",
            supervisor_result=result,
            associated_daemon_pid=999,
        )
        self.assertEqual(outcome, "probe-refused")

    def test_derive_probe_outcome_wrong_type_telemetry_probe_refused(self) -> None:
        from d9c_live_attribution_probe import derive_probe_outcome

        preflight = _fourth_review_preflight()
        telemetry = _fourth_review_builder_telemetry()
        result = SupervisorResult(
            exit_code=0,
            wall_seconds=1.0,
            log_bytes=0,
            max_processes=1,
            stop_reason=None,
            stdout_path=Path("/tmp/out"),
            stderr_path=Path("/tmp/err"),
            client_cleanup=True,
            cleanup_telemetry="not-a-dict",  # type: ignore[arg-type]
        )
        outcome = derive_probe_outcome(
            preflight=preflight,
            telemetry=telemetry,
            builder_classification="ok",
            supervisor_result=result,
            associated_daemon_pid=999,
        )
        self.assertEqual(outcome, "probe-refused")

    def test_derive_probe_outcome_partial_telemetry_probe_refused(self) -> None:
        from d9c_live_attribution_probe import derive_probe_outcome

        preflight = _fourth_review_preflight()
        telemetry = _fourth_review_builder_telemetry()
        result = SupervisorResult(
            exit_code=0,
            wall_seconds=1.0,
            log_bytes=0,
            max_processes=1,
            stop_reason=None,
            stdout_path=Path("/tmp/out"),
            stderr_path=Path("/tmp/err"),
            client_cleanup=True,
            cleanup_telemetry={"wait_count": 1},
        )
        outcome = derive_probe_outcome(
            preflight=preflight,
            telemetry=telemetry,
            builder_classification="ok",
            supervisor_result=result,
            associated_daemon_pid=999,
        )
        self.assertEqual(outcome, "probe-refused")

    def test_derive_probe_outcome_false_field_telemetry_probe_refused(self) -> None:
        from d9c_live_attribution_probe import derive_probe_outcome

        preflight = _fourth_review_preflight()
        telemetry = _fourth_review_builder_telemetry()
        result = SupervisorResult(
            exit_code=0,
            wall_seconds=1.0,
            log_bytes=0,
            max_processes=1,
            stop_reason=None,
            stdout_path=Path("/tmp/out"),
            stderr_path=Path("/tmp/err"),
            client_cleanup=True,
            cleanup_telemetry={
                "wait_count": 1,
                "anchor_registered": True,
                "anchor_closed": False,
                "owned_process_group_gone": True,
                "group_probe_status": "gone",
                "child_pid": 1,
                "owned_pgid": 1,
                "cleanup_invoked": True,
            },
        )
        outcome = derive_probe_outcome(
            preflight=preflight,
            telemetry=telemetry,
            builder_classification="ok",
            supervisor_result=result,
            associated_daemon_pid=999,
        )
        self.assertEqual(outcome, "probe-refused")

    def test_derive_probe_outcome_complete_positive_probe_success(self) -> None:
        from d9c_live_attribution_probe import derive_probe_outcome

        preflight = _fourth_review_preflight()
        telemetry = _fourth_review_builder_telemetry()
        result = SupervisorResult(
            exit_code=0,
            wall_seconds=1.0,
            log_bytes=0,
            max_processes=1,
            stop_reason=None,
            stdout_path=Path("/tmp/out"),
            stderr_path=Path("/tmp/err"),
            client_cleanup=True,
            cleanup_telemetry={
                "wait_count": 1,
                "anchor_registered": True,
                "anchor_closed": True,
                "owned_process_group_gone": True,
                "group_probe_status": "gone",
                "child_pid": 1,
                "owned_pgid": 1,
                "cleanup_invoked": True,
            },
        )
        outcome = derive_probe_outcome(
            preflight=preflight,
            telemetry=telemetry,
            builder_classification="ok",
            supervisor_result=result,
            associated_daemon_pid=999,
        )
        self.assertEqual(outcome, "probe-success")

    def test_durable_lease_killpg_claim_blocks_daemon_sole_wait_until_release(
        self,
    ) -> None:
        """P0-1: after lease killpg claim, sole-wait/anchor-close refused until release."""
        import d9c_subprocess_budget as budget_mod

        claim_held = threading.Event()
        release_barrier = threading.Event()
        concurrent_results: list[tuple[str, bool]] = []

        def lease_killpg_barrier() -> None:
            claim_held.set()
            if not release_barrier.wait(timeout=10.0):
                raise TimeoutError("lease killpg claim barrier release timed out")

        def force_wall(_pid: int) -> ProcessCapSample:
            clock.advance(106.0)
            return ProcessCapSample(count=2)

        def poke_during_claim() -> None:
            if not claim_held.wait(timeout=10.0):
                release_barrier.set()
                return
            # Locate the live production slot under claim.
            with budget_mod._REAPER._lock:
                slots = [
                    s for s in list(budget_mod._REAPER._slots) if s.signal_claimed
                ]
            self.assertEqual(len(slots), 1)
            slot = slots[0]
            concurrent_results.append(
                (
                    "daemon_sole_wait",
                    budget_mod._REAPER.try_claim_sole_wait(slot, owner="daemon"),
                )
            )
            concurrent_results.append(
                (
                    "lease_sole_wait",
                    budget_mod._REAPER.try_claim_sole_wait(slot, owner="lease"),
                )
            )
            concurrent_results.append(
                (
                    "anchor_close",
                    budget_mod._REAPER.try_claim_anchor_close(slot, owner="lease")
                    is not None,
                )
            )
            release_barrier.set()

        clock = FakeClock(0.0)
        poke = threading.Thread(target=poke_during_claim, daemon=True)
        set_owned_client_lease_killpg_barrier(lease_killpg_barrier)
        try:
            poke.start()
            with tempfile.TemporaryDirectory() as tmp:
                result = _run_stable(
                    [sys.executable, "-c", "import time; time.sleep(60)"],
                    Path(tmp),
                    clock=clock,
                    process_cap_observer=force_wall,
                )
            _assert_thread_terminated(poke, timeout=5.0, label="poke_during_claim")
            telemetry = result.cleanup_telemetry or {}
            self.assertEqual(telemetry.get("wait_count"), 1)
            self.assertIn("killpg_sigterm", telemetry.get("signal_actions", []))
            self.assertEqual(
                concurrent_results,
                [
                    ("daemon_sole_wait", False),
                    ("lease_sole_wait", False),
                    ("anchor_close", False),
                ],
            )
            self.assertEqual(owned_client_reaper_active_count(), 0)
        finally:
            release_barrier.set()
            _clear_owned_client_barriers()
            self.assertTrue(owned_client_barrier_hooks_clear())
            self.assertEqual(owned_client_reaper_active_count(), 0)

    def test_durable_daemon_killpg_claim_blocks_lease_activation(self) -> None:
        """P0-1: daemon killpg claim refuses lease activation until released."""
        import d9c_subprocess_budget as budget_mod

        claim_held = threading.Event()
        release_barrier = threading.Event()
        activation_results: list[bool] = []
        original_activate = budget_mod._AutonomousReaper.try_activate_lease_cleanup

        def daemon_killpg_barrier() -> None:
            claim_held.set()
            if not release_barrier.wait(timeout=10.0):
                raise TimeoutError("daemon killpg claim barrier release timed out")

        def tracking_activate(self, slot):
            with self._lock:
                signal_held = slot.signal_claimed
            ok = original_activate(self, slot)
            if signal_held:
                activation_results.append(ok)
            return ok

        # Drive daemon signal path via incomplete retain + drain with lease inactive.
        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(60)"],
            start_new_session=True,
        )
        owned_pgid = budget_mod.verify_owned_session(proc.pid)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=True,
        )
        reaper.retain_incomplete(
            proc,
            owned_pgid=owned_pgid,
            slot=slot,
            monotonic_now=time.monotonic,
            anchor=anchor,
            identity_proven=True,
        )
        set_owned_client_daemon_killpg_barrier(daemon_killpg_barrier)
        # Patch module-level barrier onto this isolated reaper.
        reaper._before_daemon_killpg = daemon_killpg_barrier
        try:
            with mock.patch.object(
                budget_mod._AutonomousReaper,
                "try_activate_lease_cleanup",
                tracking_activate,
            ):
                def try_activate_during_claim() -> None:
                    if not claim_held.wait(timeout=10.0):
                        release_barrier.set()
                        return
                    activation_results.append(
                        reaper.try_activate_lease_cleanup(slot)
                    )
                    release_barrier.set()

                t = threading.Thread(target=try_activate_during_claim, daemon=True)
                t.start()
                reaper._signal_slot_group_if_permitted(slot)
                _assert_thread_terminated(t, timeout=5.0, label="lease_activation_probe")
            self.assertTrue(activation_results)
            self.assertTrue(all(ok is False for ok in activation_results))
            with reaper._lock:
                self.assertFalse(slot.signal_claimed)
                self.assertFalse(slot.lease_cleanup_active)
        finally:
            release_barrier.set()
            set_owned_client_daemon_killpg_barrier(None)
            reaper._before_daemon_killpg = None
            with suppress(ProcessLookupError, PermissionError):
                os.killpg(owned_pgid, signal.SIGKILL)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            self.assertEqual(reaper.active_slot_count(), 0)

    def test_killpg_claim_barrier_baseexception_releases_claim(self) -> None:
        """Barrier BaseException must release signal claim before re-raise."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(60)"],
            start_new_session=True,
        )
        owned_pgid = budget_mod.verify_owned_session(proc.pid)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=True,
        )
        reaper.retain_incomplete(
            proc,
            owned_pgid=owned_pgid,
            slot=slot,
            monotonic_now=time.monotonic,
            anchor=anchor,
            identity_proven=True,
        )

        def raising_barrier() -> None:
            raise KeyboardInterrupt("injected killpg barrier interrupt")

        reaper._before_daemon_killpg = raising_barrier
        try:
            with self.assertRaises(KeyboardInterrupt) as raised:
                reaper.try_claim_killpg(slot, owner="daemon")
            self.assertEqual(
                str(raised.exception),
                "injected killpg barrier interrupt",
            )
            with reaper._lock:
                self.assertFalse(slot.signal_claimed)
            # Wait/cleanup arbitration must proceed after barrier failure.
            self.assertTrue(reaper.try_claim_sole_wait(slot, owner="daemon"))
            reaper.release_sole_wait_claim(slot)
            self.assertTrue(reaper.try_activate_lease_cleanup(slot))
            reaper.clear_lease_cleanup_active(slot)
        finally:
            reaper._before_daemon_killpg = None
            with suppress(ProcessLookupError, PermissionError):
                os.killpg(owned_pgid, signal.SIGKILL)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            self.assertEqual(reaper.active_slot_count(), 0)

    def test_real_bounded_executor_cleanup_releases_slot(self) -> None:
        """P1: real _run_owned_cleanup releases slot; no orphan-slot compensation."""
        self.assertEqual(owned_client_reaper_active_count(), 0)
        result = run_bounded_subprocess(
            [sys.executable, "-c", "print('slice2-lifecycle-ok')"],
            hard_deadline_monotonic=time.monotonic() + 10.0,
            max_capture_bytes=64 * 1024,
            combined_stream_capture=True,
        )
        self.assertEqual(result.returncode, 0)
        self.assertIs(result.retained_in_reaper, False)
        self.assertIs(result.reaped, True)
        self.assertIs(result.owned_process_group_gone, True)
        self.assertEqual(owned_client_reaper_active_count(), 0)

    def test_lifecycle_inaccurate_mocked_cleanup_leaves_slot_uncompensated(self) -> None:
        """P1: production must not auto-release slots after mocked incomplete cleanup."""
        import d9c_subprocess_budget as budget_mod
        from d9c_subprocess_budget import _CleanupOutcome

        self.assertEqual(owned_client_reaper_active_count(), 0)
        fake_outcome = _CleanupOutcome(
            stdout_closed=True,
            stderr_closed=True,
            reaped=True,
            retained_in_reaper=False,
            signal_action="killpg_sigkill",
            owned_process_group_gone=True,
            group_probe_status="gone",
            returncode=0,
        )
        try:
            with mock.patch(
                "d9c_subprocess_budget._run_owned_cleanup",
                return_value=fake_outcome,
            ):
                with mock.patch("subprocess.Popen") as popen:
                    proc = mock.Mock()
                    proc.pid = 424242
                    proc.returncode = None
                    proc.stdout = mock.Mock(fileno=mock.Mock(return_value=10))
                    proc.stderr = mock.Mock(fileno=mock.Mock(return_value=11))
                    popen.return_value = proc
                    with mock.patch(
                        "d9c_subprocess_budget._verify_owned_session",
                        return_value=424242,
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
                                        hard_deadline_monotonic=time.monotonic() + 10.0,
                                        max_capture_bytes=1024,
                                        combined_stream_capture=True,
                                    )
            # Mock returned retained_in_reaper=False without releasing the reserved slot.
            self.assertGreater(owned_client_reaper_active_count(), 0)
        finally:
            # Non-pristine slots refuse release_slot; finalize via public lifecycle APIs.
            with budget_mod._REAPER._lock:
                leftover = list(budget_mod._REAPER._slots)
            for slot in leftover:
                bound = getattr(slot, "proc", None)
                if bound is not None and not isinstance(bound, subprocess.Popen):
                    if bound.returncode is None:
                        bound.returncode = 0
                _cleanup_global_reaper_test_slot(slot)
            self.assertEqual(owned_client_reaper_active_count(), 0)

    def test_preflight_execution_hashes_resolved_v4_not_v3(self) -> None:
        """P0-3: verify_execution_review must hash the resolved V4 contract path."""
        from d9c_live_attribution_probe import (
            probe_contract_hash,
            verify_execution_review,
        )
        from d9c_subprocess_budget import PreflightDeadline
        from d9c_supervision_contract import (
            DEFAULT_PROBE_CONTRACT,
            V4_PROBE_CONTRACT,
            load_v4_probe_contract,
        )

        v4 = load_v4_probe_contract()
        deadline = PreflightDeadline(
            deadline_monotonic=time.monotonic() + 60.0,
        )
        v4_hash = probe_contract_hash(
            V4_PROBE_CONTRACT, preflight_deadline=deadline
        )
        v3_hash = probe_contract_hash(
            DEFAULT_PROBE_CONTRACT, preflight_deadline=deadline
        )
        self.assertEqual(
            v4_hash,
            "bd2a9896f317bb4eb762c457441c1763f677f991e78f1ea63ef0047c94dfea42",
        )
        self.assertNotEqual(v4_hash, v3_hash)
        review = {
            "schema_version": 1,
            "probe_execution_permitted": True,
            "pinned_drv_token": v4["stimulus_derivation"]["pinned_drv_token"],
            "evidence_id": v4["execution_gate"]["required_execution_evidence_id"],
            "contract_hash": v4_hash,
            "baseline_commit": v4["execution_gate"]["implementation_baseline_commit"],
            "implementation_commit": v4["execution_gate"][
                "integrated_implementation_commit"
            ],
            "preflight_implementation_commit": v4["execution_gate"][
                "integrated_preflight_implementation_commit"
            ],
            "rev47_build_permitted": False,
            "wire20_permitted": False,
            "retry_permitted": False,
            "push_permitted": False,
        }
        ok, detail = verify_execution_review(
            review,
            v4,
            drv_token=str(v4["stimulus_derivation"]["pinned_drv_token"]),
            preflight_deadline=deadline,
            contract_path=V4_PROBE_CONTRACT,
        )
        self.assertTrue(ok, detail)
        bad = dict(review)
        bad["contract_hash"] = v3_hash
        ok_bad, detail_bad = verify_execution_review(
            bad,
            v4,
            drv_token=str(v4["stimulus_derivation"]["pinned_drv_token"]),
            preflight_deadline=deadline,
            contract_path=V4_PROBE_CONTRACT,
        )
        self.assertFalse(ok_bad)
        self.assertIn("contract_hash", detail_bad)


class FifthAdversarialRemediationTests(unittest.TestCase):
    """Fifth-review P0/P1 remediations: CLI V4 bind, resolved bytes, anchor close, token claim."""

    def test_cli_defaults_to_exact_v4_contract_source(self) -> None:
        from d9c_live_attribution_probe import resolve_probe_contract_source, run_probe_cli
        from d9c_supervision_contract import V4_PROBE_CONTRACT

        resolved = resolve_probe_contract_source(
            V4_PROBE_CONTRACT, require_schema_version=4
        )
        self.assertEqual(resolved.path, V4_PROBE_CONTRACT.resolve())
        self.assertEqual(
            resolved.sha256,
            "bd2a9896f317bb4eb762c457441c1763f677f991e78f1ea63ef0047c94dfea42",
        )
        with mock.patch(
            "d9c_live_attribution_probe.run_supervised_attribution_probe"
        ) as run_probe:
            run_probe.return_value = {}
            with mock.patch(
                "d9c_live_attribution_probe.validate_probe_evidence_directory",
                return_value=(True, ""),
            ):
                rc = run_probe_cli(
                    ["--evidence-dir", str(CONTRACT_V4_PATH.parent)]
                )
            self.assertEqual(rc, 0)
            kwargs = run_probe.call_args.kwargs["contract"]
            self.assertEqual(kwargs.path, V4_PROBE_CONTRACT.resolve())
            self.assertEqual(kwargs.sha256, resolved.sha256)

    def test_cli_rejects_v3_contract_path_before_popen(self) -> None:
        from d9c_live_attribution_probe import run_probe_cli

        popen = mock.Mock()
        with mock.patch("subprocess.Popen", popen):
            with self.assertRaises(SystemExit) as raised:
                run_probe_cli(
                    [
                        "--evidence-dir",
                        str(CONTRACT_V4_PATH.parent),
                        "--contract-path",
                        str(CONTRACT_V3_PATH),
                    ]
                )
        self.assertNotEqual(raised.exception.code, 0)
        popen.assert_not_called()

    def test_injected_mapping_mismatch_holds_before_popen(self) -> None:
        from d9c_live_attribution_probe import (
            HOLD_PREFLIGHT_INCONCLUSIVE,
            preflight_probe_execution,
            resolve_probe_contract_source,
        )
        from d9c_supervision_contract import V4_PROBE_CONTRACT

        resolved = resolve_probe_contract_source(
            V4_PROBE_CONTRACT, require_schema_version=4
        )
        mutated = dict(resolved.data)
        argv = list(mutated["client_argv_exact"])
        argv.append("--impure")
        mutated["client_argv_exact"] = argv
        popen = mock.Mock()
        with mock.patch("subprocess.Popen", popen):
            result = preflight_probe_execution(
                CONTRACT_V4_PATH.parent,
                mutated,
                contract_path=V4_PROBE_CONTRACT,
            )
        self.assertEqual(result.launch_decision, HOLD_PREFLIGHT_INCONCLUSIVE)
        self.assertIn("does not match bound contract bytes", result.detail)
        popen.assert_not_called()

    def test_modified_client_argv_impure_rejected_in_launch_checks(self) -> None:
        from d9c_live_attribution_probe import _launch_argv_checks, resolve_pinned_client_argv
        from d9c_supervision_contract import load_v4_probe_contract

        data = load_v4_probe_contract()
        argv = resolve_pinned_client_argv(data)
        with self.assertRaises(ValueError) as raised:
            _launch_argv_checks(data, list(argv) + ["--impure"])
        self.assertIn("--impure", str(raised.exception))

    def test_resolved_contract_path_ambiguity_uses_resolved_path_only(self) -> None:
        from d9c_live_attribution_probe import resolve_probe_contract_source
        from d9c_supervision_contract import V4_PROBE_CONTRACT

        relative = Path(
            "oracle/0001/evidence/"
            "2026-08-27T080000Z-0020-rev47-d9c-live-attribution-probe-contract-v4/"
            "probe-contract.json"
        )
        resolved = resolve_probe_contract_source(
            relative, require_schema_version=4
        )
        self.assertTrue(resolved.path.is_absolute())
        self.assertEqual(resolved.path, V4_PROBE_CONTRACT.resolve())
        self.assertEqual(resolved.raw_bytes, V4_PROBE_CONTRACT.read_bytes())

    def test_resolved_data_mutation_does_not_retarget_bound_bytes(self) -> None:
        """Mutating a returned .data dict must not change later bytes-derived views."""
        from d9c_live_attribution_probe import (
            assert_mapping_matches_resolved,
            parse_probe_contract_bytes,
            resolve_probe_contract_source,
        )
        from d9c_supervision_contract import V4_PROBE_CONTRACT

        resolved = resolve_probe_contract_source(
            V4_PROBE_CONTRACT, require_schema_version=4
        )
        first = resolved.data
        argv = list(first["client_argv_exact"])
        argv.append("--impure")
        first["client_argv_exact"] = argv
        first["schema_version"] = 99
        second = resolved.data
        self.assertNotEqual(first, second)
        self.assertEqual(second.get("schema_version"), 4)
        self.assertNotIn("--impure", second["client_argv_exact"])
        bound = parse_probe_contract_bytes(resolved.raw_bytes)
        self.assertEqual(second, bound)
        with self.assertRaises(ValueError) as raised:
            assert_mapping_matches_resolved(resolved, first)
        self.assertIn("does not match bound contract bytes", str(raised.exception))
        self.assertEqual(assert_mapping_matches_resolved(resolved, second), bound)

    def test_verify_execution_review_rejects_mismatched_mapping_with_resolved(
        self,
    ) -> None:
        """Direct verify: mismatched contract mapping fails even when hash binds raw_bytes."""
        from d9c_live_attribution_probe import (
            resolve_probe_contract_source,
            verify_execution_review,
        )
        from d9c_subprocess_budget import PreflightDeadline
        from d9c_supervision_contract import V4_PROBE_CONTRACT

        resolved = resolve_probe_contract_source(
            V4_PROBE_CONTRACT, require_schema_version=4
        )
        bound = resolved.data
        deadline = PreflightDeadline(deadline_monotonic=time.monotonic() + 60.0)
        review = {
            "schema_version": 1,
            "probe_execution_permitted": True,
            "pinned_drv_token": bound["stimulus_derivation"]["pinned_drv_token"],
            "evidence_id": bound["execution_gate"]["required_execution_evidence_id"],
            "contract_hash": resolved.sha256,
            "baseline_commit": bound["execution_gate"][
                "implementation_baseline_commit"
            ],
            "implementation_commit": bound["execution_gate"][
                "integrated_implementation_commit"
            ],
            "preflight_implementation_commit": bound["execution_gate"][
                "integrated_preflight_implementation_commit"
            ],
            "rev47_build_permitted": False,
            "wire20_permitted": False,
            "retry_permitted": False,
            "push_permitted": False,
        }
        ok, detail = verify_execution_review(
            review,
            bound,
            drv_token=str(bound["stimulus_derivation"]["pinned_drv_token"]),
            preflight_deadline=deadline,
            resolved=resolved,
        )
        self.assertTrue(ok, detail)

        mismatched = dict(bound)
        gate = dict(mismatched["execution_gate"])
        gate["required_execution_evidence_id"] = "mutated-evidence-id"
        mismatched["execution_gate"] = gate
        # Mutation would satisfy mutated gate if authorization used the mapping alone;
        # hash still matches resolved.raw_bytes. Fail closed on mapping/bytes mismatch.
        mutated_review = dict(review)
        mutated_review["evidence_id"] = "mutated-evidence-id"
        ok_bad, detail_bad = verify_execution_review(
            mutated_review,
            mismatched,
            drv_token=str(bound["stimulus_derivation"]["pinned_drv_token"]),
            preflight_deadline=deadline,
            resolved=resolved,
        )
        self.assertFalse(ok_bad)
        self.assertIn(
            "contract mapping does not match resolved contract bytes",
            detail_bad,
        )

    def test_anchor_close_failure_retains_slot_without_false_closed(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('ok')"],
            start_new_session=True,
        )
        owned_pgid = budget_mod.verify_owned_session(proc.pid)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=True,
        )
        with mock.patch.object(budget_mod, "_REAPER", reaper):
            with mock.patch.object(anchor, "close", side_effect=OSError("close failed")):
                with mock.patch(
                    "d9c_subprocess_budget._owned_process_group_gone",
                    return_value=(True, "gone"),
                ):
                    outcome = budget_mod._run_owned_cleanup(
                        proc,
                        owned_pgid=owned_pgid,
                        anchor=anchor,
                        hard_deadline_monotonic=time.monotonic() + 5.0,
                        monotonic_now=time.monotonic,
                        sleeper=time.sleep,
                        abnormal=False,
                        leader_exit_observed=True,
                        reaper_slot=slot,
                    )
        self.assertTrue(outcome.retained_in_reaper)
        self.assertFalse(slot.anchor_closed)
        self.assertEqual(reaper.active_slot_count(), 1)
        stages = {entry["stage"] for entry in outcome.stage_errors}
        self.assertIn("anchor", stages)
        # Retry close then finalize via daemon drain path.
        with mock.patch.object(anchor, "close", return_value=None):
            closed = reaper._attempt_anchor_close(slot, owner="daemon")
            self.assertTrue(closed)
            self.assertTrue(slot.anchor_closed)
            self.assertTrue(
                reaper.try_finalize(
                    proc,
                    owned_pgid=owned_pgid,
                    slot=slot,
                    monotonic_now=time.monotonic,
                )
            )
        self.assertEqual(reaper.active_slot_count(), 0)
        with suppress(subprocess.TimeoutExpired):
            proc.wait(timeout=2)

    def test_killpg_claim_token_wrong_owner_and_stale_token_refuse_release(
        self,
    ) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "import time; time.sleep(60)"],
            start_new_session=True,
        )
        owned_pgid = budget_mod.verify_owned_session(proc.pid)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=True,
        )
        reaper.retain_incomplete(
            proc,
            owned_pgid=owned_pgid,
            slot=slot,
            monotonic_now=time.monotonic,
            anchor=anchor,
            identity_proven=True,
        )
        try:
            token = reaper.try_claim_killpg(slot, owner="daemon")
            self.assertIsNotNone(token)
            with self.assertRaises(RuntimeError):
                reaper.release_killpg_claim(slot, owner="lease", token=int(token))
            with self.assertRaises(RuntimeError):
                reaper.release_killpg_claim(
                    slot, owner="daemon", token=int(token) + 1
                )
            self.assertTrue(slot.signal_claimed)
            reaper.release_killpg_claim(slot, owner="daemon", token=int(token))
            self.assertFalse(slot.signal_claimed)
        finally:
            with suppress(ProcessLookupError, PermissionError):
                os.killpg(owned_pgid, signal.SIGKILL)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            self.assertEqual(reaper.active_slot_count(), 0)

    def test_duplicate_lease_activation_rejects(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        proc = mock.Mock()
        proc.pid = 4242
        proc.returncode = None
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=4242,
            identity_proven=True,
        )
        self.assertTrue(reaper.try_activate_lease_cleanup(slot))
        self.assertFalse(reaper.try_activate_lease_cleanup(slot))
        reaper.clear_lease_cleanup_active(slot)
        proc.returncode = 0
        _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)


class SixthAdversarialRemediationTests(unittest.TestCase):
    """Sixth-review P0/P1: resolved pass-through; anchor _closed after kqueue success."""

    def test_byte_distinct_parsed_equal_contract_no_second_read_before_popen(
        self,
    ) -> None:
        """Resolved object must flow launch boundary; no V4 reread / mapping rebuild."""
        import d9c_live_attribution_probe as probe
        from d9c_live_attribution_probe import (
            ResolvedProbeContract,
            preflight_probe_execution,
            resolve_probe_contract_source,
            resolve_pinned_client_argv,
        )
        from d9c_subprocess_budget import PreflightDeadline
        from d9c_supervision_contract import V4_PROBE_CONTRACT

        canonical = resolve_probe_contract_source(
            V4_PROBE_CONTRACT, require_schema_version=4
        )
        # Byte-distinct serialization that parses equal to the canonical mapping.
        alt_bytes = (
            json.dumps(canonical.data, indent=4, sort_keys=True) + "\n"
        ).encode("utf-8")
        self.assertNotEqual(alt_bytes, canonical.raw_bytes)
        self.assertEqual(json.loads(alt_bytes), canonical.data)
        alt_digest = hashlib.sha256(alt_bytes).hexdigest()
        self.assertNotEqual(alt_digest, canonical.sha256)

        with tempfile.TemporaryDirectory() as tmp:
            alt_path = Path(tmp) / "probe-contract.json"
            alt_path.write_bytes(alt_bytes)
            resolved = resolve_probe_contract_source(
                alt_path, require_schema_version=4
            )
            self.assertEqual(resolved.sha256, alt_digest)
            self.assertEqual(resolved.data, canonical.data)
            expected_argv = resolve_pinned_client_argv(resolved.data)

            v4_reads: list[Path] = []
            original_read_bytes = Path.read_bytes

            def tracking_read_bytes(self: Path) -> bytes:
                if self.resolve() == V4_PROBE_CONTRACT.resolve():
                    v4_reads.append(self.resolve())
                return original_read_bytes(self)

            captured: dict[str, object] = {}

            def capture_launch(evidence_dir, contract, **kwargs):
                captured["contract"] = contract
                assert isinstance(contract, ResolvedProbeContract)
                captured["sha256"] = contract.sha256
                captured["raw_bytes"] = contract.raw_bytes
                captured["argv"] = resolve_pinned_client_argv(contract.data)
                return probe.PreflightLaunchResult(
                    launch_decision="LAUNCH_OK",
                    output_absent_proven=True,
                    drv_path=str(
                        resolved.data["stimulus_derivation"]["pinned_drv_path"]
                    ),
                    drv_token=str(
                        resolved.data["stimulus_derivation"]["pinned_drv_token"]
                    ),
                    client_argv=list(expected_argv),
                    detail="captured",
                    outcome=None,
                )

            popen = mock.Mock()
            with mock.patch.object(Path, "read_bytes", tracking_read_bytes):
                with mock.patch.object(
                    probe, "preflight_probe_launch", side_effect=capture_launch
                ) as launch_mock:
                    with mock.patch(
                        "d9c_probe_execution_preflight.verify_execution_preflight_contract",
                        return_value=(True, ""),
                    ):
                        with mock.patch(
                            "d9c_probe_execution_preflight.sanitize_probe_launch_env",
                            return_value={},
                        ):
                            with mock.patch("subprocess.Popen", popen):
                                result = preflight_probe_execution(
                                    Path(tmp),
                                    resolved,
                                )
            self.assertIs(launch_mock.call_args.args[1], resolved)
            self.assertIs(captured["contract"], resolved)
            self.assertEqual(captured["sha256"], alt_digest)
            self.assertEqual(captured["raw_bytes"], alt_bytes)
            self.assertEqual(captured["argv"], expected_argv)
            self.assertEqual(v4_reads, [])
            # HOLD after launch mock is fine; Popen must never run.
            self.assertIsNotNone(result)
            popen.assert_not_called()

            # Direct launch boundary with the same resolved object.
            v4_reads.clear()
            with mock.patch.object(Path, "read_bytes", tracking_read_bytes):
                with mock.patch(
                    "d9c_live_attribution_probe.preflight_probe_output_absent",
                    return_value=mock.Mock(
                        output_absent_proven=True,
                        outcome=None,
                        detail="",
                    ),
                ):
                    with mock.patch(
                        "d9c_live_attribution_probe._verify_authorized_gate",
                        return_value=(True, ""),
                    ):
                        with mock.patch("subprocess.Popen", popen):
                            launch = probe.preflight_probe_launch(
                                Path(tmp),
                                resolved,
                                preflight_deadline=PreflightDeadline(
                                    deadline_monotonic=time.monotonic() + 60.0
                                ),
                            )
            self.assertEqual(launch.launch_decision, "LAUNCH_OK")
            self.assertEqual(launch.client_argv, expected_argv)
            self.assertEqual(v4_reads, [])
            popen.assert_not_called()

    def test_anchor_close_sets_closed_only_after_kqueue_success_fail_once(
        self,
    ) -> None:
        """Fail-once kqueue: first close raises, slot stays open; retry succeeds."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('ok')"],
            start_new_session=True,
        )
        owned_pgid = budget_mod.verify_owned_session(proc.pid)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        real_kq = anchor._kq
        close_calls = {"n": 0}

        class FailOnceKqueue:
            def control(self, *args, **kwargs):
                return real_kq.control(*args, **kwargs)

            def close(self) -> None:
                close_calls["n"] += 1
                if close_calls["n"] == 1:
                    raise OSError("kqueue close failed once")
                real_kq.close()

        anchor._kq = FailOnceKqueue()  # type: ignore[assignment]
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=True,
        )
        with mock.patch.object(budget_mod, "_REAPER", reaper):
            with mock.patch(
                "d9c_subprocess_budget._owned_process_group_gone",
                return_value=(True, "gone"),
            ):
                outcome = budget_mod._run_owned_cleanup(
                    proc,
                    owned_pgid=owned_pgid,
                    anchor=anchor,
                    hard_deadline_monotonic=time.monotonic() + 5.0,
                    monotonic_now=time.monotonic,
                    sleeper=time.sleep,
                    abnormal=False,
                    leader_exit_observed=True,
                    reaper_slot=slot,
                )
        self.assertTrue(outcome.retained_in_reaper)
        self.assertFalse(slot.anchor_closed)
        self.assertFalse(getattr(anchor, "_closed"))
        self.assertEqual(reaper.active_slot_count(), 1)
        stages = {entry["stage"] for entry in outcome.stage_errors}
        self.assertIn("anchor", stages)
        self.assertEqual(close_calls["n"], 1)

        # Direct attempt must release claim and propagate, not silent success.
        reaper.clear_lease_cleanup_active(slot)
        close_calls["n"] = 0
        with self.assertRaises(OSError) as raised:
            reaper._attempt_anchor_close(slot, owner="daemon")
        self.assertIn("kqueue close failed once", str(raised.exception))
        self.assertFalse(slot.anchor_closed)
        self.assertFalse(slot.anchor_close_claimed)
        self.assertFalse(getattr(anchor, "_closed"))
        self.assertEqual(close_calls["n"], 1)

        # Retry: second kqueue.close succeeds, then finalize/remove.
        self.assertTrue(reaper._attempt_anchor_close(slot, owner="daemon"))
        self.assertTrue(slot.anchor_closed)
        self.assertTrue(getattr(anchor, "_closed"))
        self.assertEqual(close_calls["n"], 2)
        self.assertTrue(
            reaper.try_finalize(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
            )
        )
        self.assertEqual(reaper.active_slot_count(), 0)
        with suppress(subprocess.TimeoutExpired):
            proc.wait(timeout=2)


class SeventhAdversarialRemediationTests(unittest.TestCase):
    """Seventh-review P1: aggregate post-restore escape; atomic retain_incomplete."""

    def tearDown(self) -> None:
        _clear_owned_client_barriers()
        # Best-effort restore default cancellation handlers after restore-failure tests.
        with suppress(BaseException):
            signal.signal(signal.SIGTERM, signal.SIG_DFL)
        with suppress(BaseException):
            signal.signal(signal.SIGINT, signal.SIG_DFL)

    def _signal_with_term_restore_failure(self):
        real_signal = signal.signal
        term_calls = {"n": 0}

        def gated(signum: int, handler: object) -> object:
            if signum == signal.SIGTERM:
                term_calls["n"] += 1
                if term_calls["n"] >= 2:
                    raise OSError("injected SIGTERM handler restore failure")
            return real_signal(signum, handler)

        return gated

    def test_external_sigterm_restore_failure_escapes_with_signum_and_telemetry(
        self,
    ) -> None:
        """SIGTERM + restore failure → SystemExit(128+signum) with stage errors."""
        supervisor_pid = os.getpid()
        child_ready = threading.Event()

        def on_child_started(_pid: int) -> None:
            child_ready.set()
            os.kill(supervisor_pid, signal.SIGTERM)

        with mock.patch("signal.signal", side_effect=self._signal_with_term_restore_failure()):
            with tempfile.TemporaryDirectory() as tmp:
                with self.assertRaises(SystemExit) as ctx:
                    _run_stable(
                        [sys.executable, "-c", "import time; time.sleep(60)"],
                        Path(tmp),
                        wall_seconds=5,
                        no_output_seconds=5,
                        on_child_started=on_child_started,
                    )
        self.assertTrue(child_ready.wait(timeout=5.0))
        self.assertEqual(ctx.exception.code, 128 + signal.SIGTERM)
        telemetry = getattr(ctx.exception, "supervisor_cleanup_telemetry", None)
        self.assertIsInstance(telemetry, dict)
        assert isinstance(telemetry, dict)
        stage_errors = telemetry.get("handler_stage_errors")
        self.assertIsInstance(stage_errors, list)
        assert isinstance(stage_errors, list)
        restore_stages = [
            entry for entry in stage_errors if entry.get("stage") == "handler_restore"
        ]
        self.assertTrue(restore_stages)
        self.assertEqual(str(restore_stages[0].get("signum")), str(signal.SIGTERM))
        self.assertEqual(telemetry.get("external_cancel_signum"), signal.SIGTERM)
        raw_pgid = telemetry.get("owned_pgid")
        raw_pid = telemetry.get("child_pid")
        _finish_retained_owned_client(
            owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
            child_pid=raw_pid if isinstance(raw_pid, int) else None,
        )

    def test_telemetry_exception_plus_restore_failure_preserves_exact_original(
        self,
    ) -> None:
        """Existing telemetry exception identity preserved; restore errors merged."""
        original = RuntimeError("preexisting cleanup failure")
        original.supervisor_cleanup_telemetry = {
            "marker": "preexisting",
            "client_cleanup": False,
        }

        class FakeProc:
            pid = 424242
            returncode = -15

        class FakeLease:
            cleanup_invoked = False
            client_cleanup = False
            returncode = -15
            owned_pgid = 424242
            group_probe_status = "gone"
            proc = FakeProc()

            def poll_leader_exit(self) -> bool:
                return True

            def finalize(self, **_kwargs: object) -> None:
                raise original

            def telemetry(self) -> dict[str, object]:
                return {"from_lease": True, "client_cleanup": False}

        with mock.patch(
            "owned_process_group_lease.OwnedProcessGroupLease.launch",
            return_value=FakeLease(),
        ):
            with mock.patch(
                "signal.signal",
                side_effect=self._signal_with_term_restore_failure(),
            ):
                with tempfile.TemporaryDirectory() as tmp:
                    with self.assertRaises(RuntimeError) as ctx:
                        _run_stable(
                            [sys.executable, "-c", "print('unused')"],
                            Path(tmp),
                            wall_seconds=2,
                            no_output_seconds=2,
                        )
        self.assertIs(ctx.exception, original)
        telemetry = getattr(ctx.exception, "supervisor_cleanup_telemetry", None)
        self.assertIsInstance(telemetry, dict)
        assert isinstance(telemetry, dict)
        self.assertEqual(telemetry.get("marker"), "preexisting")
        stage_errors = telemetry.get("handler_stage_errors")
        self.assertIsInstance(stage_errors, list)
        assert isinstance(stage_errors, list)
        self.assertTrue(
            any(entry.get("stage") == "handler_restore" for entry in stage_errors)
        )

    def test_retain_incomplete_rejects_released_slot(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('ok')"],
            start_new_session=True,
        )
        try:
            owned_pgid = budget_mod.verify_owned_session(proc.pid)
            slot = reaper.reserve_slot(
                admission_deadline_monotonic=time.monotonic() + 2.0,
                monotonic_now=time.monotonic,
            )
            reaper.enrich_slot_after_launch(
                slot,
                proc,
                owned_pgid=owned_pgid,
                identity_proven=True,
            )
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            retained = reaper.retain_incomplete(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                identity_proven=True,
            )
            self.assertIs(retained, False)
            self.assertEqual(reaper.active_slot_count(), 0)
            self.assertIs(slot.incomplete, False)
        finally:
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            self.assertEqual(reaper.active_slot_count(), 0)

    def test_retain_incomplete_rejects_wrong_reaper_slot(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper_a = budget_mod._AutonomousReaper(start_daemon=False)
        reaper_b = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('ok')"],
            start_new_session=True,
        )
        try:
            owned_pgid = budget_mod.verify_owned_session(proc.pid)
            slot = reaper_a.reserve_slot(
                admission_deadline_monotonic=time.monotonic() + 2.0,
                monotonic_now=time.monotonic,
            )
            reaper_a.enrich_slot_after_launch(
                slot,
                proc,
                owned_pgid=owned_pgid,
                identity_proven=True,
            )
            retained = reaper_b.retain_incomplete(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                identity_proven=True,
            )
            self.assertIs(retained, False)
            self.assertEqual(reaper_b.active_slot_count(), 0)
            self.assertEqual(reaper_a.active_slot_count(), 1)
            self.assertIs(slot.incomplete, False)
        finally:
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper_a, slot, proc=proc)
            self.assertEqual(reaper_a.active_slot_count(), 0)

    def test_retain_incomplete_rejects_after_clear_vs_removal_race(self) -> None:
        """Same reaper: clear_lease_cleanup_active then daemon removal → retain fails."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('ok')"],
            start_new_session=True,
        )
        try:
            owned_pgid = budget_mod.verify_owned_session(proc.pid)
            slot = reaper.reserve_slot(
                admission_deadline_monotonic=time.monotonic() + 2.0,
                monotonic_now=time.monotonic,
            )
            anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
            reaper.enrich_slot_after_launch(
                slot,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=True,
            )
            self.assertTrue(reaper.try_activate_lease_cleanup(slot))
            cleared = reaper.clear_lease_cleanup_active(slot)
            self.assertIs(cleared, True)
            # Daemon (or finalize path) removes the slot after lease clears ownership.
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            self.assertEqual(reaper.active_slot_count(), 0)
            # clear against already-removed slot must not invent durable ownership.
            self.assertIs(reaper.clear_lease_cleanup_active(slot), False)
            retained = reaper.retain_incomplete(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                identity_proven=True,
            )
            self.assertIs(retained, False)
            self.assertEqual(reaper.active_slot_count(), 0)
            with suppress(BaseException):
                anchor.close()
        finally:
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            self.assertEqual(reaper.active_slot_count(), 0)

    def test_registration_failure_kqueue_close_truthful_and_retryable(self) -> None:
        import select

        from d9c_subprocess_budget import (
            _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR,
            close_pending_kqueue_registration,
            register_darwin_process_exit_anchor,
        )

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")
        original_exc = OSError("registration failed")
        close_calls = {"n": 0}

        class FailOnceCloseKqueue:
            def control(self, *_a, **_k):
                raise original_exc

            def close(self) -> None:
                close_calls["n"] += 1
                if close_calls["n"] == 1:
                    raise OSError("registration close failed once")

        with mock.patch.object(select, "kqueue", return_value=FailOnceCloseKqueue()):
            registration = register_darwin_process_exit_anchor(12345)
        self.assertIs(registration.anchor, None)
        self.assertIs(registration.error, original_exc)
        self.assertIsNotNone(registration.pending_kqueue_close)
        stage_errors = getattr(
            original_exc, _ANCHOR_REGISTRATION_STAGE_ERRORS_ATTR, None
        )
        self.assertIsInstance(stage_errors, list)
        self.assertEqual(close_calls["n"], 1)
        pending = registration.pending_kqueue_close
        assert pending is not None
        self.assertFalse(pending.closed)
        closed, retry_errors = close_pending_kqueue_registration(pending)
        self.assertTrue(closed)
        self.assertEqual(retry_errors, [])
        self.assertEqual(close_calls["n"], 2)
        self.assertTrue(pending.closed)


class EighthAdversarialRemediationTests(unittest.TestCase):
    """Eighth-review P1: lifecycle-conflict retention; registration cleanup owner."""

    def _reserve_enriched_slot(
        self, reaper: object, *, with_anchor: bool = True
    ) -> tuple[subprocess.Popen[bytes], object, int, object | None]:
        import d9c_subprocess_budget as budget_mod

        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        with mock.patch("d9c_subprocess_budget._REAPER", reaper):
            proc = subprocess.Popen(
                [sys.executable, "-c", "print('ok')"],
                start_new_session=True,
            )
        owned_pgid = budget_mod.verify_owned_session(proc.pid)
        anchor = None
        if with_anchor:
            anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        reaper.enrich_slot_after_launch(
            slot,
            proc,
            owned_pgid=owned_pgid,
            anchor=anchor,
            identity_proven=True,
        )
        return proc, slot, owned_pgid, anchor

    def test_retain_incomplete_rejects_active_daemon_signal_claim(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc, slot, owned_pgid, anchor = self._reserve_enriched_slot(reaper)
        token = reaper.try_claim_killpg(slot, owner="daemon")
        self.assertIsNotNone(token)
        try:
            retained = reaper.retain_incomplete(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                identity_proven=True,
            )
            self.assertIs(retained, False)
        finally:
            reaper.release_killpg_claim(slot, owner="daemon", token=token)  # type: ignore[arg-type]
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            if anchor is not None:
                with suppress(BaseException):
                    anchor.close()
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_retain_incomplete_rejects_sole_wait_claimed(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc, slot, owned_pgid, anchor = self._reserve_enriched_slot(reaper)
        try:
            self.assertTrue(reaper.try_claim_sole_wait(slot, owner="daemon"))
            retained = reaper.retain_incomplete(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                identity_proven=True,
            )
            self.assertIs(retained, False)
        finally:
            reaper.release_sole_wait_claim(slot)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            if anchor is not None:
                with suppress(BaseException):
                    anchor.close()
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_retain_incomplete_rejects_anchor_close_claimed(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc, slot, owned_pgid, anchor = self._reserve_enriched_slot(reaper)
        assert anchor is not None
        with suppress(subprocess.TimeoutExpired):
            proc.wait(timeout=2)
        claimed = reaper.try_claim_anchor_close(slot, owner="daemon")
        self.assertIs(claimed, anchor)
        try:
            retained = reaper.retain_incomplete(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                wait_invoked=True,
                identity_proven=True,
            )
            self.assertIs(retained, False)
        finally:
            with reaper._lock:
                slot.anchor_close_claimed = False
            with suppress(BaseException):
                anchor.close()
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_retain_incomplete_rejects_active_lease_cleanup(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc, slot, owned_pgid, anchor = self._reserve_enriched_slot(reaper)
        try:
            self.assertTrue(reaper.try_activate_lease_cleanup(slot))
            retained = reaper.retain_incomplete(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                identity_proven=True,
            )
            self.assertIs(retained, False)
        finally:
            reaper.clear_lease_cleanup_active(slot)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            if anchor is not None:
                with suppress(BaseException):
                    anchor.close()
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_complete_lease_cleanup_atomic_without_conflicting_claims(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc, slot, owned_pgid, anchor = self._reserve_enriched_slot(reaper)
        try:
            self.assertTrue(reaper.try_activate_lease_cleanup(slot))
            outcome = reaper.complete_lease_cleanup_transition(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                identity_proven=True,
                finalize_if_complete=False,
            )
            self.assertEqual(outcome, "retained")
            self.assertFalse(slot.lease_cleanup_active)
            self.assertTrue(slot.incomplete)
        finally:
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            if anchor is not None:
                with suppress(BaseException):
                    anchor.close()
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_complete_lease_cleanup_refuses_under_lease_signal_claim(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        proc, slot, owned_pgid, anchor = self._reserve_enriched_slot(reaper)
        try:
            self.assertTrue(reaper.try_activate_lease_cleanup(slot))
            token = reaper.try_claim_killpg(slot, owner="lease")
            self.assertIsNotNone(token)
            outcome = reaper.complete_lease_cleanup_transition(
                proc,
                owned_pgid=owned_pgid,
                slot=slot,
                monotonic_now=time.monotonic,
                anchor=anchor,
                identity_proven=True,
                finalize_if_complete=False,
            )
            self.assertEqual(outcome, "refused")
            self.assertTrue(slot.lease_cleanup_active)
            reaper.release_killpg_claim(slot, owner="lease", token=token)  # type: ignore[arg-type]
        finally:
            reaper.clear_lease_cleanup_active(slot)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2)
            if anchor is not None:
                with suppress(BaseException):
                    anchor.close()
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_launch_registration_close_failure_cleans_pending_kqueue(self) -> None:
        import select

        from d9c_supervision_timeline import D9cSupervisionTimeline

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")
        close_calls = {"n": 0}
        original_kqueue = select.kqueue

        class FailOnceCloseKqueue:
            def __init__(self) -> None:
                self._real = original_kqueue()

            def control(self, *_a, **_k):
                raise OSError("registration failed")

            def close(self) -> None:
                close_calls["n"] += 1
                if close_calls["n"] == 1:
                    raise OSError("registration close failed once")
                self._real.close()

        timeline = D9cSupervisionTimeline.from_t0(time.monotonic())
        exc: BaseException | None = None
        try:
            with mock.patch.object(select, "kqueue", FailOnceCloseKqueue):
                with tempfile.TemporaryDirectory() as tmp:
                    out_path = Path(tmp) / "out.log"
                    err_path = Path(tmp) / "err.log"
                    with out_path.open("wb") as out_f, err_path.open("wb") as err_f:
                        with self.assertRaises(OSError) as ctx:
                            OwnedProcessGroupLease.launch(
                                [sys.executable, "-c", "import time; time.sleep(60)"],
                                Path(tmp),
                                _stable_env(),
                                out_f,
                                err_f,
                                timeline=timeline,
                                monotonic_now=time.monotonic,
                                sleeper=time.sleep,
                                admission_deadline_monotonic=time.monotonic() + 10.0,
                            )
            exc = ctx.exception
            self.assertIn("registration failed", str(exc))
            self.assertGreaterEqual(close_calls["n"], 2)
        finally:
            telemetry = getattr(exc, "supervisor_cleanup_telemetry", None)
            if isinstance(telemetry, dict):
                raw_pgid = telemetry.get("owned_pgid")
                raw_pid = telemetry.get("child_pid")
                _finish_retained_owned_client(
                    owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                    child_pid=raw_pid if isinstance(raw_pid, int) else None,
                )
            self.assertEqual(owned_client_reaper_active_count(), 0)


class NinthAdversarialRemediationTests(unittest.TestCase):
    """Ninth-review P1: exact proc enrichment; reaper pending kqueue owner."""

    def test_slot_proc_matches_rejects_unenriched_slot_with_unrelated_proc(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        with mock.patch("d9c_subprocess_budget._REAPER", reaper):
            proc_a = subprocess.Popen(
                [sys.executable, "-c", "import time; time.sleep(30)"],
                start_new_session=True,
            )
            proc_b = subprocess.Popen(
                [sys.executable, "-c", "print('other')"],
                start_new_session=True,
            )
        try:
            slot = reaper.reserve_slot(
                admission_deadline_monotonic=time.monotonic() + 2.0,
                monotonic_now=time.monotonic,
                launch_bind=False,
            )
            self.assertIsNone(slot.proc)
            retained = reaper.retain_incomplete(
                proc_b,
                owned_pgid=None,
                slot=slot,
                monotonic_now=time.monotonic,
            )
            self.assertIs(retained, False)
            self.assertTrue(reaper.try_activate_lease_cleanup(slot))
            outcome = reaper.complete_lease_cleanup_transition(
                proc_b,
                owned_pgid=None,
                slot=slot,
                monotonic_now=time.monotonic,
                finalize_if_complete=False,
            )
            self.assertEqual(outcome, "refused")
            reaper.clear_lease_cleanup_active(slot)
            reaper.enrich_slot_after_launch(
                slot,
                proc_a,
                owned_pgid=budget_mod.verify_owned_session(proc_a.pid),
                identity_proven=True,
            )
            retained_wrong = reaper.retain_incomplete(
                proc_b,
                owned_pgid=None,
                slot=slot,
                monotonic_now=time.monotonic,
            )
            self.assertIs(retained_wrong, False)
        finally:
            for proc in (proc_a, proc_b):
                _kill_owned_child_group_for_cleanup(proc)
                with suppress(subprocess.TimeoutExpired):
                    proc.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            self.assertEqual(reaper.active_slot_count(), 0)

    def test_identity_verification_failure_enriches_exact_proc(self) -> None:
        import d9c_subprocess_budget as budget_mod
        from d9c_supervision_timeline import D9cSupervisionTimeline

        timeline = D9cSupervisionTimeline.from_t0(time.monotonic())
        original_exc = subprocess.SubprocessError("owned session verification failed")
        slot_ref: list[object] = []

        def capture_reserve(*args, **kwargs):
            slot = budget_mod.reserve_owned_client_reaper_slot(*args, **kwargs)
            slot_ref.append(slot)
            return slot

        try:
            with mock.patch(
                "owned_process_group_lease.verify_owned_session",
                side_effect=original_exc,
            ):
                with mock.patch(
                    "owned_process_group_lease.reserve_owned_client_reaper_slot",
                    side_effect=capture_reserve,
                ):
                    with tempfile.TemporaryDirectory() as tmp:
                        out_path = Path(tmp) / "out.log"
                        err_path = Path(tmp) / "err.log"
                        with out_path.open("wb") as out_f, err_path.open("wb") as err_f:
                            with self.assertRaises(subprocess.SubprocessError) as ctx:
                                OwnedProcessGroupLease.launch(
                                    [sys.executable, "-c", "import time; time.sleep(60)"],
                                    Path(tmp),
                                    _stable_env(),
                                    out_f,
                                    err_f,
                                    timeline=timeline,
                                    monotonic_now=time.monotonic,
                                    sleeper=time.sleep,
                                    admission_deadline_monotonic=time.monotonic() + 10.0,
                                )
            self.assertIs(ctx.exception, original_exc)
            self.assertEqual(len(slot_ref), 1)
            slot = slot_ref[0]
            proc = getattr(slot, "proc", None)
            self.assertIsNotNone(proc)
            assert proc is not None
            unrelated = subprocess.Popen(
                [sys.executable, "-c", "print('other')"],
                start_new_session=True,
            )
            try:
                self.assertFalse(
                    budget_mod._REAPER.retain_incomplete(
                        unrelated,
                        owned_pgid=None,
                        slot=slot,  # type: ignore[arg-type]
                        monotonic_now=time.monotonic,
                    )
                )
                # Exact-proc retain retries through the daemon's transient
                # sole-wait claims (single-shot loses ~83% duty standalone).
                attempts = _retain_exact_proc_until(budget_mod._REAPER, proc, slot)
                self.assertGreaterEqual(attempts, 1)
                self.assertIs(getattr(slot, "proc", None), proc)
            finally:
                with suppress(subprocess.TimeoutExpired):
                    unrelated.wait(timeout=2)
        finally:
            if slot_ref:
                slot = slot_ref[0]
                proc = getattr(slot, "proc", None)
                if proc is not None:
                    with suppress(ProcessLookupError, subprocess.SubprocessError):
                        pgid = budget_mod.verify_owned_session(proc.pid)
                        os.killpg(pgid, signal.SIGKILL)
                    with suppress(subprocess.TimeoutExpired):
                        proc.wait(timeout=2)
                _cleanup_global_reaper_test_slot(slot)
            self.assertEqual(owned_client_reaper_active_count(), 0)

    def test_retain_exact_proc_absorbs_transient_daemon_claim(self) -> None:
        """Exact-proc retain must survive a daemon-held sole-wait claim.

        Failing-first: the autonomous reaper holds sole_wait_claimed (without
        wait_invoked) for up to 0.25s per drain cycle on a live child (~83%
        duty), during which single-shot retain_incomplete refuses even the
        exact proc (standalone probe: 15/20 refusals, always that bit).
        Parking the daemon in its sole-wait barrier holds the exact refusal
        bit deterministically; the bounded retry below rides through the held
        claim once a timer releases the daemon (0.5s hold vs 10s budget).
        """
        import d9c_subprocess_budget as budget_mod
        from d9c_supervision_timeline import D9cSupervisionTimeline

        timeline = D9cSupervisionTimeline.from_t0(time.monotonic())
        original_exc = subprocess.SubprocessError("owned session verification failed")
        slot_ref: list[object] = []
        daemon_parked = threading.Event()
        release_daemon = threading.Event()

        def capture_reserve(*args, **kwargs):
            slot = budget_mod.reserve_owned_client_reaper_slot(*args, **kwargs)
            slot_ref.append(slot)
            return slot

        def daemon_sole_wait_barrier() -> None:
            daemon_parked.set()
            if not release_daemon.wait(timeout=30.0):
                raise TimeoutError("daemon sole-wait barrier release timed out")

        set_owned_client_daemon_sole_wait_barrier(daemon_sole_wait_barrier)
        try:
            with mock.patch(
                "owned_process_group_lease.verify_owned_session",
                side_effect=original_exc,
            ):
                with mock.patch(
                    "owned_process_group_lease.reserve_owned_client_reaper_slot",
                    side_effect=capture_reserve,
                ):
                    with tempfile.TemporaryDirectory() as tmp:
                        out_path = Path(tmp) / "out.log"
                        err_path = Path(tmp) / "err.log"
                        with out_path.open("wb") as out_f, err_path.open("wb") as err_f:
                            with self.assertRaises(subprocess.SubprocessError):
                                OwnedProcessGroupLease.launch(
                                    [sys.executable, "-c", "import time; time.sleep(60)"],
                                    Path(tmp),
                                    _stable_env(),
                                    out_f,
                                    err_f,
                                    timeline=timeline,
                                    monotonic_now=time.monotonic,
                                    sleeper=time.sleep,
                                    admission_deadline_monotonic=time.monotonic() + 10.0,
                                )
            self.assertEqual(len(slot_ref), 1)
            slot = slot_ref[0]
            proc = getattr(slot, "proc", None)
            self.assertIsNotNone(proc)
            assert proc is not None
            self.assertTrue(
                daemon_parked.wait(timeout=10.0),
                "daemon never entered sole-wait barrier for the retained slot",
            )
            claim_deadline = time.monotonic() + 10.0
            while time.monotonic() < claim_deadline:
                snapshot = budget_mod.owned_client_slot_state_snapshot(slot)  # type: ignore[arg-type]
                if snapshot.get("sole_wait_claimed") and not snapshot.get("wait_invoked"):
                    break
                time.sleep(0.01)
            else:
                self.fail("daemon never held sole-wait claim on the retained slot")
            # The daemon stays parked until released; a timer frees it mid-retry
            # so the helper must absorb the held claim and then succeed.
            releaser = threading.Timer(0.5, release_daemon.set)
            releaser.daemon = True
            releaser.start()
            try:
                attempts = _retain_exact_proc_until(budget_mod._REAPER, proc, slot)
            finally:
                releaser.cancel()
                releaser.join(timeout=5.0)
            self.assertGreaterEqual(attempts, 1)
            self.assertIs(getattr(slot, "proc", None), proc)
        finally:
            release_daemon.set()
            _clear_owned_client_barriers()
            self.assertTrue(owned_client_barrier_hooks_clear())
            if slot_ref:
                slot = slot_ref[0]
                proc = getattr(slot, "proc", None)
                if proc is not None:
                    with suppress(ProcessLookupError, subprocess.SubprocessError):
                        pgid = budget_mod.verify_owned_session(proc.pid)
                        os.killpg(pgid, signal.SIGKILL)
                    with suppress(subprocess.TimeoutExpired):
                        proc.wait(timeout=5)
                _cleanup_global_reaper_test_slot(slot)
            self.assertEqual(owned_client_reaper_active_count(), 0)

    def test_launch_registration_close_multi_failure_then_retry(self) -> None:
        import select

        from d9c_supervision_timeline import D9cSupervisionTimeline

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")
        close_calls = {"n": 0}
        original_kqueue = select.kqueue

        class FailTwiceCloseKqueue:
            def __init__(self) -> None:
                self._real = original_kqueue()

            def control(self, *_a, **_k):
                raise OSError("registration failed")

            def close(self) -> None:
                close_calls["n"] += 1
                if close_calls["n"] <= 2:
                    raise OSError(f"registration close failed attempt {close_calls['n']}")
                self._real.close()

        timeline = D9cSupervisionTimeline.from_t0(time.monotonic())
        exc: BaseException | None = None
        try:
            with mock.patch.object(select, "kqueue", FailTwiceCloseKqueue):
                with tempfile.TemporaryDirectory() as tmp:
                    out_path = Path(tmp) / "out.log"
                    err_path = Path(tmp) / "err.log"
                    with out_path.open("wb") as out_f, err_path.open("wb") as err_f:
                        with self.assertRaises(OSError) as ctx:
                            OwnedProcessGroupLease.launch(
                                [sys.executable, "-c", "import time; time.sleep(60)"],
                                Path(tmp),
                                _stable_env(),
                                out_f,
                                err_f,
                                timeline=timeline,
                                monotonic_now=time.monotonic,
                                sleeper=time.sleep,
                                admission_deadline_monotonic=time.monotonic() + 10.0,
                            )
            exc = ctx.exception
            self.assertIn("registration failed", str(exc))
            self.assertGreaterEqual(close_calls["n"], 3)
        finally:
            telemetry = getattr(exc, "supervisor_cleanup_telemetry", None)
            if isinstance(telemetry, dict):
                raw_pgid = telemetry.get("owned_pgid")
                raw_pid = telemetry.get("child_pid")
                _finish_retained_owned_client(
                    owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                    child_pid=raw_pid if isinstance(raw_pid, int) else None,
                )
            self.assertEqual(owned_client_reaper_active_count(), 0)


class EleventhAdversarialRemediationTests(unittest.TestCase):
    """Tenth-review P1: strict proc identity; durable pending kqueue in reaper."""

    def test_retain_refuses_unenriched_unrelated_for_each_identity_field(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        with mock.patch("d9c_subprocess_budget._REAPER", reaper):
            proc = subprocess.Popen(
                [sys.executable, "-c", "print('target')"],
                start_new_session=True,
            )
            unrelated = subprocess.Popen(
                [sys.executable, "-c", "print('other')"],
                start_new_session=True,
            )
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
            launch_bind=False,
        )
        anchor = budget_mod.DarwinProcessExitAnchor(proc.pid)
        try:
            self.assertFalse(
                reaper.retain_incomplete(
                    unrelated,
                    owned_pgid=proc.pid + 10_000,
                    slot=slot,
                    monotonic_now=time.monotonic,
                )
            )
            self.assertFalse(
                reaper.retain_incomplete(
                    unrelated,
                    owned_pgid=None,
                    slot=slot,
                    monotonic_now=time.monotonic,
                    anchor=anchor,
                )
            )
            self.assertFalse(
                reaper.retain_incomplete(
                    unrelated,
                    owned_pgid=None,
                    slot=slot,
                    monotonic_now=time.monotonic,
                    identity_proven=True,
                )
            )
            self.assertFalse(reaper._slot_proc_matches(slot, unrelated))
        finally:
            with suppress(BaseException):
                anchor.close()
            for child in (proc, unrelated):
                _kill_owned_child_group_for_cleanup(child)
                with suppress(subprocess.TimeoutExpired):
                    child.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            self.assertEqual(reaper.active_slot_count(), 0)

    def test_cleanup_killpg_tolerates_zombie_window(self) -> None:
        """Cleanup SIGKILL must survive the child exiting first (2026-09-29).

        Full-check load widens the spawn-to-cleanup gap, so a short-lived
        owned child is a zombie by cleanup time. Darwin rejects killpg on a
        zombie-only group with EPERM; the old inline idiom let that escape,
        aborting the finally and cascading into teardown ResourceWarnings.
        Observed deterministically without reaping via the exit anchor.
        """
        import d9c_subprocess_budget as budget_mod

        child = subprocess.Popen(
            [sys.executable, "-c", "print('zombie')"],
            start_new_session=True,
            stdout=subprocess.DEVNULL,
        )
        try:
            anchor = budget_mod.DarwinProcessExitAnchor(child.pid)
            try:
                deadline = time.monotonic() + 10.0
                while not anchor.poll_leader_exit():
                    if time.monotonic() >= deadline:
                        self.fail("short-lived owned child never exited")
                    time.sleep(0.01)
            finally:
                anchor.close()
            self.assertIsNone(child.returncode)
            _kill_owned_child_group_for_cleanup(child)
        finally:
            child.wait(timeout=5)
        self.assertEqual(child.returncode, 0)

    def test_cleanup_verify_killpg_routed_via_helper(self) -> None:
        """Every verify-then-SIGKILL cleanup routes via the helper (2026-09-30).

        Second zombie-window EPERM site (batch-1 check-report errors=2:
        test_slot_proc_matches...:4524 PermissionError + teardown
        ResourceWarning). Same mechanism as 5b282695: Darwin reports
        killpg on a zombie-only owned group as EPERM, and an inline
        suppress set without PermissionError lets it escape the finally.
        Per OPERATOR-DECISION-BATCH1-TRIAGE-2026-09-30 item 2, the only
        inline os.killpg(verify_owned_session(...), SIGKILL) in this
        file is the one inside _kill_owned_child_group_for_cleanup.
        """
        helper_start = None
        helper_end = None
        own_start = None
        own_end = None
        with open(__file__, encoding="utf-8") as handle:
            lines = handle.read().splitlines()
        for index, line in enumerate(lines):
            if line.startswith("def _kill_owned_child_group_for_cleanup("):
                helper_start = index
            elif helper_start is not None and helper_end is None and (
                line.startswith("def ") or line.startswith("class ")
            ):
                helper_end = index
            if line.strip() == "def test_cleanup_verify_killpg_routed_via_helper(self) -> None:":
                own_start = index
            elif own_start is not None and own_end is None and line.startswith("    def "):
                own_end = index
        self.assertIsNotNone(helper_start, "helper not found; the scan is broken")
        self.assertIsNotNone(helper_end, "helper end not found; the scan is broken")
        body = lines[helper_start:helper_end]
        self.assertTrue(
            any("os.killpg" in line and "verify_owned_session" in line for line in body),
            "helper no longer verify-kills; the scan is broken",
        )
        own_end = own_end if own_end is not None else len(lines)
        outside = [
            (number, line.strip())
            for number, line in enumerate(lines, start=1)
            if "os.killpg" in line
            and "verify_owned_session" in line
            and not (helper_start <= number - 1 < helper_end)
            and not (own_start is not None and own_start <= number - 1 < own_end)
            and "mock.patch" not in line
            and "original_killpg" not in line
        ]
        self.assertEqual(
            outside, [],
            "inline verify-then-SIGKILL outside the helper (zombie-window EPERM risk): "
            + "; ".join(f"{number}: {text}" for number, text in outside),
        )

    def test_pending_kqueue_blocks_slot_complete_until_daemon_closes(self) -> None:
        import d9c_subprocess_budget as budget_mod

        pending = budget_mod.PendingKqueueClose(object(), child_pid=12345)
        slot = budget_mod._ReaperSlot(
            incomplete=False,
            pending_kqueue_close=pending,
        )
        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        with reaper._lock:
            reaper._slots.append(slot)
        self.assertFalse(
            reaper._slot_complete(slot, monotonic_now=time.monotonic)
        )
        pending._closed = True
        self.assertTrue(
            reaper._slot_complete(slot, monotonic_now=time.monotonic)
        )
        self.assertFalse(reaper.release_slot(slot))
        self.assertIn(slot, reaper._slots)
        with reaper._lock:
            reaper._slots.remove(slot)

    def test_launch_pending_kqueue_survives_sync_cleanup_until_daemon_succeeds(
        self,
    ) -> None:
        import select

        from d9c_supervision_timeline import D9cSupervisionTimeline

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")
        close_calls = {"n": 0}
        original_kqueue = select.kqueue
        fail_until = 6

        class FailUntilCloseKqueue:
            def __init__(self) -> None:
                self._real = original_kqueue()

            def control(self, *_a, **_k):
                raise OSError("registration failed")

            def close(self) -> None:
                close_calls["n"] += 1
                if close_calls["n"] < fail_until:
                    raise OSError(
                        f"registration close failed attempt {close_calls['n']}"
                    )
                self._real.close()

        timeline = D9cSupervisionTimeline.from_t0(time.monotonic())
        exc: BaseException | None = None
        try:
            with mock.patch.object(select, "kqueue", FailUntilCloseKqueue):
                with tempfile.TemporaryDirectory() as tmp:
                    out_path = Path(tmp) / "out.log"
                    err_path = Path(tmp) / "err.log"
                    with out_path.open("wb") as out_f, err_path.open("wb") as err_f:
                        with self.assertRaises(OSError) as ctx:
                            OwnedProcessGroupLease.launch(
                                [sys.executable, "-c", "import time; time.sleep(60)"],
                                Path(tmp),
                                _stable_env(),
                                out_f,
                                err_f,
                                timeline=timeline,
                                monotonic_now=time.monotonic,
                                sleeper=time.sleep,
                                admission_deadline_monotonic=time.monotonic() + 10.0,
                            )
            exc = ctx.exception
            self.assertIn("registration failed", str(exc))
            self.assertGreater(owned_client_reaper_active_count(), 0)
            telemetry = getattr(exc, "supervisor_cleanup_telemetry", None)
            self.assertIsInstance(telemetry, dict)
            raw_pgid = telemetry.get("owned_pgid") if isinstance(telemetry, dict) else None
            raw_pid = telemetry.get("child_pid") if isinstance(telemetry, dict) else None
            _finish_retained_owned_client(
                owned_pgid=raw_pgid if isinstance(raw_pgid, int) else None,
                child_pid=raw_pid if isinstance(raw_pid, int) else None,
            )
            self.assertGreaterEqual(close_calls["n"], fail_until)
        finally:
            self.assertEqual(owned_client_reaper_active_count(), 0)

    def test_bounded_admission_denial_after_post_popen_enrich(self) -> None:
        """Production path: enrich at post-Popen boundary, then retain incomplete."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=True)
        extra_slots: list[object] = []
        proc: subprocess.Popen[bytes] | None = None
        try:
            with mock.patch("d9c_subprocess_budget._REAPER", reaper):
                slot = reaper.reserve_slot(
                    admission_deadline_monotonic=time.monotonic() + 10.0,
                    monotonic_now=time.monotonic,
                )
                proc = subprocess.Popen(
                    [sys.executable, "-c", "import time; time.sleep(60)"],
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    start_new_session=True,
                )
                reaper.enrich_slot_after_launch(
                    slot,
                    proc,
                    owned_pgid=proc.pid,
                    identity_proven=False,
                )
                self.assertTrue(
                    reaper.retain_incomplete(
                        proc,
                        owned_pgid=proc.pid,
                        slot=slot,
                        monotonic_now=time.monotonic,
                    )
                )
                self.assertTrue(slot.incomplete)
                for _ in range(7):
                    extra_slots.append(
                        reaper.reserve_slot(
                            admission_deadline_monotonic=time.monotonic() + 10.0,
                            monotonic_now=time.monotonic,
                        )
                    )
                with self.assertRaises(ExecutorAdmissionRejected):
                    run_bounded_subprocess(
                        [sys.executable, "-c", "print('blocked')"],
                        hard_deadline_monotonic=time.monotonic() + 2.0,
                    )
        finally:
            for extra in extra_slots:
                reaper.release_slot(extra)
            if proc is not None:
                with suppress(ProcessLookupError):
                    os.killpg(proc.pid, signal.SIGKILL)
                with suppress(subprocess.TimeoutExpired):
                    proc.wait(timeout=2.0)
                with suppress(OSError):
                    if proc.stdout is not None:
                        proc.stdout.close()
                    if proc.stderr is not None:
                        proc.stderr.close()
            self.assertTrue(reaper.shutdown())


class FourteenthAdversarialRemediationTests(unittest.TestCase):
    """Thirteenth-review P1-1/P1-2/P1-3: atomic launch; exited-unwaited; shared kqueue."""

    def test_launch_on_reserved_slot_enriches_exact_proc_immediately(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        proc: subprocess.Popen[bytes] | None = None
        try:
            proc = reaper.launch_on_reserved_slot(
                slot,
                [sys.executable, "-c", "print('atomic-launch')"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                start_new_session=True,
            )
            self.assertIs(slot.proc, proc)
            self.assertFalse(slot.launch_in_progress)
        finally:
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_release_during_popen_interleaving_refuses_and_reaps_child(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        popen_started = threading.Event()
        popen_release = threading.Event()
        original_popen = subprocess.Popen
        launched_pid: list[int] = []

        def gated_popen(*args, **kwargs):
            popen_started.set()
            popen_release.wait(timeout=5.0)
            proc = original_popen(*args, **kwargs)
            launched_pid.append(proc.pid)
            return proc

        def try_release_during_launch() -> None:
            self.assertTrue(popen_started.wait(timeout=5.0))
            self.assertFalse(reaper.release_slot(slot))
            popen_release.set()

        release_thread = threading.Thread(target=try_release_during_launch)
        release_thread.start()
        proc: subprocess.Popen[bytes] | None = None
        try:
            with mock.patch("subprocess.Popen", side_effect=gated_popen):
                proc = reaper.launch_on_reserved_slot(
                    slot,
                    [sys.executable, "-c", "import time; time.sleep(30)"],
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    start_new_session=True,
                )
            release_thread.join(timeout=5.0)
            self.assertFalse(release_thread.is_alive())
            self.assertIs(slot.proc, proc)
        finally:
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_launch_bind_failure_after_slot_removed_reaps_exact_child(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        original_popen = subprocess.Popen
        captured: list[subprocess.Popen[bytes]] = []

        def popen_then_evict(*args, **kwargs):
            proc = original_popen(*args, **kwargs)
            captured.append(proc)
            with reaper._lock:
                if slot in reaper._slots:
                    reaper._slots.remove(slot)
            return proc

        with mock.patch("subprocess.Popen", side_effect=popen_then_evict):
            with self.assertRaises(budget_mod.LaunchBindingError):
                reaper.launch_on_reserved_slot(
                    slot,
                    [sys.executable, "-c", "import time; time.sleep(30)"],
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    start_new_session=True,
                )
        self.assertEqual(len(captured), 1)
        proc = captured[0]
        try:
            proc.wait(timeout=2.0)
        finally:
            with suppress(OSError):
                if proc.stdout is not None:
                    proc.stdout.close()
                if proc.stderr is not None:
                    proc.stderr.close()
        self.assertEqual(reaper.active_slot_count(), 0)

    def test_exited_unwaited_returncode_none_binding_refused_no_leak(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('fast-exit')"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        deadline = time.monotonic() + 2.0
        while time.monotonic() < deadline:
            if budget_mod._proc_exited_unwaited(proc):
                break
            time.sleep(0.01)
        try:
            self.assertIsNone(proc.returncode)
            self.assertTrue(budget_mod._proc_exited_unwaited(proc))
            with self.assertRaises(budget_mod.LaunchBindingError):
                reaper.bind_proc_to_reserved_slot(slot, proc)
            self.assertIsNone(slot.proc)
            self.assertEqual(reaper.active_slot_count(), 1)
        finally:
            with suppress(OSError):
                if proc.stdout is not None:
                    proc.stdout.close()
                if proc.stderr is not None:
                    proc.stderr.close()
            with suppress(ChildProcessError):
                os.waitpid(proc.pid, 0)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2.0)
            self.assertTrue(reaper.release_slot(slot))
            reaper.shutdown()

    def test_bind_proc_to_reserved_slot_enriches_exact_proc(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('explicit-bind')"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        try:
            reaper.bind_proc_to_reserved_slot(slot, proc)
            self.assertIs(slot.proc, proc)
        finally:
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_harness_reserve_popen_retain_binds_via_launch_bind_pending(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        nonce_before = slot.launch_nonce
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('harness')"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        self.assertIsNone(slot.proc)
        self.assertGreater(nonce_before, 0)
        try:
            self.assertTrue(
                reaper.retain_incomplete(
                    proc,
                    owned_pgid=proc.pid,
                    slot=slot,
                    monotonic_now=time.monotonic,
                )
            )
            self.assertIs(slot.proc, proc)
        finally:
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_close_pending_kqueue_bounded_constant_clock_reaper_path(self) -> None:
        import d9c_subprocess_budget as budget_mod

        clock = FakeClock(0.0)
        kq = mock.Mock()
        kq.close.side_effect = OSError("close failed")
        pending = budget_mod.PendingKqueueClose(kq, child_pid=12345)

        def noop_sleep(_duration: float) -> None:
            del _duration

        closed, stage_errors = budget_mod.close_pending_kqueue_bounded(
            pending,
            deadline_monotonic=1.0,
            monotonic_now=clock,
            sleeper=noop_sleep,
        )
        self.assertFalse(closed)
        stages = {entry["stage"] for entry in stage_errors}
        self.assertIn("clock_not_progressing", stages)

    def test_close_pending_kqueue_bounded_negligible_clock_lease_path(self) -> None:
        import d9c_subprocess_budget as budget_mod

        class NegligibleClock:
            def __init__(self) -> None:
                self.t = 0.0

            def __call__(self) -> float:
                return self.t

            def advance(self, delta: float) -> None:
                self.t += delta

        clock = NegligibleClock()
        kq = mock.Mock()
        kq.close.side_effect = [OSError("once"), None]
        pending = budget_mod.PendingKqueueClose(kq, child_pid=99)
        sleeps: list[float] = []

        def track_sleep(duration: float) -> None:
            sleeps.append(duration)
            clock.advance(0.001)

        closed, stage_errors = budget_mod.close_pending_kqueue_bounded(
            pending,
            deadline_monotonic=1.0,
            monotonic_now=clock,
            sleeper=track_sleep,
        )
        self.assertTrue(closed)
        self.assertTrue(pending.closed)
        self.assertTrue(sleeps)

    def test_lease_close_pending_registration_uses_shared_bounded_routine(self) -> None:
        import d9c_subprocess_budget as budget_mod
        from owned_process_group_lease import OwnedProcessGroupLease

        clock = FakeClock(0.0)
        kq = mock.Mock()
        kq.close.side_effect = OSError("close failed")
        pending = budget_mod.PendingKqueueClose(kq, child_pid=555)
        lease = OwnedProcessGroupLease.__new__(OwnedProcessGroupLease)
        lease.pending_kqueue_close = pending
        lease.reaper_slot = None
        lease.monotonic_now = clock
        lease.sleeper = lambda _d: None
        lease.stage_errors = []
        lease.retained_in_reaper = False
        lease._close_pending_registration_kqueue(
            pre_wait_deadline_monotonic=1.0,
        )
        self.assertTrue(lease.retained_in_reaper)
        stages = {entry["stage"] for entry in lease.stage_errors}
        self.assertIn("clock_not_progressing", stages)

    def test_release_slot_refuses_pending_kqueue_slot_and_keeps_registered(
        self,
    ) -> None:
        import d9c_subprocess_budget as budget_mod

        kq = mock.Mock()
        pending = budget_mod.PendingKqueueClose(kq, child_pid=12345)
        slot = budget_mod._ReaperSlot(pending_kqueue_close=pending)
        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        with reaper._lock:
            reaper._slots.append(slot)
        try:
            self.assertFalse(reaper.release_slot(slot))
            self.assertEqual(reaper.active_slot_count(), 1)
            self.assertTrue(pending.close())
            slot.pending_kqueue_close = None
            self.assertTrue(reaper.release_slot(slot))
        finally:
            reaper.shutdown()


class ThirteenthAdversarialRemediationTests(unittest.TestCase):
    def test_superseded_by_fifteenth(self) -> None:
        self.skipTest("superseded by FifteenthAdversarialRemediationTests")


class FifteenthAdversarialRemediationTests(unittest.TestCase):
    """Fourteenth-review P1-1/P1-3/P2: hold launch claim; update-only identity; no returncode mutation."""

    def test_launch_in_progress_held_until_retain_completes(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        seen: list[bool] = []
        real_enrich = reaper._enrich_slot_after_launch_locked
        real_retain = reaper._retain_and_reap_exact_proc_after_bind_failure
        fail_once = {"n": 0}

        def failing_enrich(s, proc, *, owned_pgid, anchor=None, identity_proven=False):
            fail_once["n"] += 1
            if fail_once["n"] == 1:
                raise budget_mod.LaunchBindingError("forced bind fail")
            return real_enrich(
                s,
                proc,
                owned_pgid=owned_pgid,
                anchor=anchor,
                identity_proven=identity_proven,
            )

        def tracking_retain(s, proc, *, monotonic_now=None):
            seen.append(s.launch_in_progress)
            return real_retain(s, proc, monotonic_now=monotonic_now)

        try:
            with mock.patch.object(
                reaper,
                "_enrich_slot_after_launch_locked",
                side_effect=failing_enrich,
            ):
                with mock.patch.object(
                    reaper,
                    "_retain_and_reap_exact_proc_after_bind_failure",
                    side_effect=tracking_retain,
                ):
                    with self.assertRaises(budget_mod.LaunchBindingError):
                        reaper.launch_on_reserved_slot(
                            slot,
                            [sys.executable, "-c", "print('x')"],
                            stdout=subprocess.PIPE,
                            stderr=subprocess.PIPE,
                            start_new_session=True,
                        )
            self.assertEqual(seen, [True])
            self.assertFalse(slot.launch_in_progress)
        finally:
            bound = getattr(slot, "proc", None)
            if bound is not None:
                with suppress(OSError):
                    if bound.stdout is not None:
                        bound.stdout.close()
                    if bound.stderr is not None:
                        bound.stderr.close()
                with suppress(ProcessLookupError, PermissionError):
                    os.killpg(bound.pid, signal.SIGKILL)
                with suppress(subprocess.TimeoutExpired):
                    bound.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=bound)

    def test_enrich_refuses_already_bound_slot(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        proc = subprocess.Popen(
            [sys.executable, "-c", "print('bound')"],
            start_new_session=True,
        )
        other = subprocess.Popen(
            [sys.executable, "-c", "print('other')"],
            start_new_session=True,
        )
        try:
            reaper.enrich_slot_after_launch(
                slot, proc, owned_pgid=None, identity_proven=False
            )
            with self.assertRaises(budget_mod.LaunchBindingError) as ctx:
                reaper.enrich_slot_after_launch(
                    slot, other, owned_pgid=None, identity_proven=False
                )
            self.assertIn("already bound", str(ctx.exception))
            reaper.update_slot_identity_after_launch(
                slot,
                proc,
                owned_pgid=proc.pid,
                identity_proven=True,
            )
            self.assertEqual(slot.owned_pgid, proc.pid)
        finally:
            for p in (proc, other):
                with suppress(OSError):
                    if p.stdout is not None:
                        p.stdout.close()
                    if p.stderr is not None:
                        p.stderr.close()
                with suppress(subprocess.TimeoutExpired):
                    p.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_cleanup_helper_refuses_mock_returncode_mutation(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 2.0,
            monotonic_now=time.monotonic,
        )
        proc = mock.Mock()
        proc.pid = 424242
        proc.returncode = None
        proc.stdout = None
        proc.stderr = None
        reaper.enrich_slot_after_launch(
            slot, proc, owned_pgid=None, identity_proven=False
        )
        try:
            with self.assertRaises(AssertionError) as ctx:
                _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            self.assertIn("refuses to mutate mock returncode", str(ctx.exception))
        finally:
            proc.returncode = 0
            with suppress(AssertionError):
                _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)
            reaper.shutdown()

    def test_partial_lease_uses_update_not_enrich(self) -> None:
        from owned_process_group_lease import OwnedProcessGroupLease

        enrich_calls: list[object] = []
        update_calls: list[object] = []

        def track_enrich(*_a, **_k):
            enrich_calls.append(True)
            raise AssertionError("enrich must not be used after launch bind")

        def track_update(*_a, **_k):
            update_calls.append(True)

        with mock.patch(
            "owned_process_group_lease._enrich_owned_client_reaper_slot",
            side_effect=track_enrich,
            create=True,
        ):
            with mock.patch(
                "owned_process_group_lease._update_owned_client_reaper_slot_identity",
                side_effect=track_update,
            ):
                slot = mock.Mock()
                slot.proc = mock.Mock()
                proc = mock.Mock()
                OwnedProcessGroupLease._partial_lease(
                    proc=proc,
                    owned_pgid=None,
                    anchor=None,
                    timeline=mock.Mock(),
                    monotonic_now=time.monotonic,
                    sleeper=time.sleep,
                    session_identity_verifier=lambda *_a, **_k: (True, None),
                    reaper_slot=slot,
                    identity_proven=False,
                )
        self.assertEqual(enrich_calls, [])
        self.assertEqual(update_calls, [True])


class SixteenthAdversarialRemediationTests(unittest.TestCase):
    """Fifteenth-review P1-a/P1-b: enrich refuses launch_in_progress; post-Popen always retain."""

    def test_enrich_refuses_foreign_bind_while_launch_in_progress(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        foreign = subprocess.Popen(
            [sys.executable, "-c", "print('foreign')"],
            start_new_session=True,
        )
        launched: list[subprocess.Popen[bytes]] = []
        barrier = threading.Event()
        proceed = threading.Event()

        def hold_after_popen() -> None:
            barrier.set()
            proceed.wait(timeout=5.0)

        reaper._after_popen_before_bind = hold_after_popen
        errors: list[BaseException] = []

        def launch() -> None:
            try:
                proc = reaper.launch_on_reserved_slot(
                    slot,
                    [sys.executable, "-c", "print('launch')"],
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    start_new_session=True,
                )
                launched.append(proc)
            except BaseException as exc:
                errors.append(exc)

        try:
            thread = threading.Thread(target=launch)
            thread.start()
            self.assertTrue(barrier.wait(timeout=5.0))
            self.assertTrue(slot.launch_in_progress)
            with self.assertRaises(budget_mod.LaunchBindingError) as ctx:
                reaper.enrich_slot_after_launch(
                    slot, foreign, owned_pgid=None, identity_proven=False
                )
            self.assertIn("launch in progress", str(ctx.exception))
            self.assertIsNone(slot.proc)
            proceed.set()
            thread.join(timeout=10.0)
            self.assertFalse(errors)
            self.assertEqual(len(launched), 1)
            self.assertIs(slot.proc, launched[0])
            self.assertFalse(slot.launch_in_progress)
        finally:
            reaper._after_popen_before_bind = None
            proceed.set()
            with suppress(subprocess.TimeoutExpired):
                foreign.wait(timeout=2)
            for proc in launched:
                with suppress(OSError):
                    if proc.stdout is not None:
                        proc.stdout.close()
                    if proc.stderr is not None:
                        proc.stderr.close()
                with suppress(subprocess.TimeoutExpired):
                    proc.wait(timeout=2)
            _cleanup_isolated_reaper_slot(
                reaper, slot, proc=launched[0] if launched else None
            )

    def test_post_popen_failure_outside_bind_retains_and_reaps_exact_child(
        self,
    ) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        retained: list[int] = []
        real_retain = reaper._retain_and_reap_exact_proc_after_bind_failure

        def tracking_retain(s, proc, *, monotonic_now=None):
            retained.append(proc.pid)
            self.assertTrue(s.launch_in_progress)
            return real_retain(s, proc, monotonic_now=monotonic_now)

        reaper._after_popen_before_bind = lambda: (_ for _ in ()).throw(
            RuntimeError("failure outside bind try")
        )
        try:
            with mock.patch.object(
                reaper,
                "_retain_and_reap_exact_proc_after_bind_failure",
                side_effect=tracking_retain,
            ):
                with self.assertRaises(RuntimeError) as ctx:
                    reaper.launch_on_reserved_slot(
                        slot,
                        [sys.executable, "-c", "print('orphan-guard')"],
                        stdout=subprocess.PIPE,
                        stderr=subprocess.PIPE,
                        start_new_session=True,
                    )
            self.assertIn("failure outside bind try", str(ctx.exception))
            self.assertEqual(len(retained), 1)
            self.assertFalse(slot.launch_in_progress)
            # Exact child retained then reaped; slot may still hold incomplete work
            # until public drain finishes.
            bound = getattr(slot, "proc", None)
            if bound is not None:
                with suppress(OSError):
                    if bound.stdout is not None:
                        bound.stdout.close()
                    if bound.stderr is not None:
                        bound.stderr.close()
                with suppress(subprocess.TimeoutExpired):
                    bound.wait(timeout=2)
            _cleanup_isolated_reaper_slot(reaper, slot, proc=bound)
            self.assertEqual(reaper.active_slot_count(), 0)
        finally:
            reaper._after_popen_before_bind = None
            reaper.shutdown()


class LaunchBindingFastExitRaceTests(unittest.TestCase):
    """Preserved make-check LaunchBindingError: own child exited before post-Popen bind.

    Independent review REJECTED 2e79a40: pre-bind proc.poll() reaped the zombie before
    identity verification. Do not accept ProcessLookupError as success.
    """

    def test_launch_binds_own_child_that_exits_before_bind(self) -> None:
        """Failing-first: /usr/bin/true exiting in the after-Popen window must still bind unreaped."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        # Deterministic race window used in diagnosis: sleep after Popen so true exits.
        reaper._after_popen_before_bind = lambda: time.sleep(0.05)
        proc: subprocess.Popen[bytes] | None = None
        try:
            proc = reaper.launch_on_reserved_slot(
                slot,
                ["/usr/bin/true"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                start_new_session=True,
            )
            self.assertIs(slot.proc, proc)
            self.assertFalse(slot.launch_in_progress)
            self.assertFalse(slot.incomplete)
            # Must remain unreaped through bind so identity verification can observe
            # the zombie (Darwin getpgid fails after poll/reap).
            self.assertIsNone(proc.returncode)
            os.kill(proc.pid, 0)
            owned_pgid = budget_mod._verify_owned_session(proc.pid)
            self.assertEqual(owned_pgid, proc.pid)
        finally:
            reaper._after_popen_before_bind = None
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_launch_still_binds_live_slow_child(self) -> None:
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        proc: subprocess.Popen[bytes] | None = None
        try:
            proc = reaper.launch_on_reserved_slot(
                slot,
                [sys.executable, "-c", "import time; time.sleep(30)"],
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                start_new_session=True,
            )
            self.assertIs(slot.proc, proc)
            self.assertIsNone(proc.poll())
            self.assertFalse(slot.incomplete)
        finally:
            _cleanup_isolated_reaper_slot(reaper, slot, proc=proc)

    def test_bind_proc_still_refuses_exited_unwaited_foreign_child(self) -> None:
        """Negative boundary: explicit foreign bind of exited-unwaited child stays refused."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._AutonomousReaper(start_daemon=False)
        slot = reaper.reserve_slot(
            admission_deadline_monotonic=time.monotonic() + 5.0,
            monotonic_now=time.monotonic,
        )
        proc = subprocess.Popen(
            ["/usr/bin/true"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        deadline = time.monotonic() + 2.0
        while time.monotonic() < deadline:
            if budget_mod._proc_exited_unwaited(proc):
                break
            time.sleep(0.01)
        try:
            self.assertTrue(budget_mod._proc_exited_unwaited(proc))
            with self.assertRaises(budget_mod.LaunchBindingError) as ctx:
                reaper.bind_proc_to_reserved_slot(slot, proc)
            self.assertIn("exited", str(ctx.exception))
            self.assertIsNone(slot.proc)
        finally:
            with suppress(OSError):
                if proc.stdout is not None:
                    proc.stdout.close()
                if proc.stderr is not None:
                    proc.stderr.close()
            with suppress(ChildProcessError):
                os.waitpid(proc.pid, 0)
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2.0)
            self.assertTrue(reaper.release_slot(slot))
            reaper.shutdown()

    def test_run_bounded_subprocess_forced_hook_true_e2e(self) -> None:
        """Production E2E: forced after-Popen exit window must still complete normally."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._REAPER
        prior = reaper._after_popen_before_bind
        reaper._after_popen_before_bind = lambda: time.sleep(0.05)
        try:
            before = reaper.active_slot_count()
            result = budget_mod.run_bounded_subprocess(
                ["/usr/bin/true"],
                hard_deadline_monotonic=time.monotonic() + 5.0,
                capture_output=True,
            )
            self.assertEqual(result.returncode, 0)
            self.assertTrue(result.reaped)
            self.assertIsNone(result.stop_reason)
            self.assertFalse(result.timeout)
            self.assertEqual(reaper.active_slot_count(), before)
            self.assertEqual(reaper.incomplete_slot_count(), 0)
        finally:
            reaper._after_popen_before_bind = prior

    def test_owned_process_group_lease_forced_hook_true_boundary(self) -> None:
        """OwnedProcessGroupLease: forced after-Popen exit must prove identity and finalize."""
        import d9c_subprocess_budget as budget_mod

        reaper = budget_mod._REAPER
        prior = reaper._after_popen_before_bind
        reaper._after_popen_before_bind = lambda: time.sleep(0.05)
        lease: OwnedProcessGroupLease | None = None
        try:
            before = reaper.active_slot_count()
            t0 = time.monotonic()
            timeline = D9cSupervisionTimeline.from_t0(t0)
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                stdout_path = tmp_path / "out.log"
                stderr_path = tmp_path / "err.log"
                with stdout_path.open("wb") as stdout_f, stderr_path.open("wb") as stderr_f:
                    lease = OwnedProcessGroupLease.launch(
                        ["/usr/bin/true"],
                        tmp_path,
                        _stable_env(),
                        stdout_f,
                        stderr_f,
                        timeline=timeline,
                        monotonic_now=time.monotonic,
                        sleeper=time.sleep,
                        admission_deadline_monotonic=time.monotonic() + 5.0,
                    )
            self.assertIsNotNone(lease)
            assert lease is not None
            self.assertTrue(lease.identity_proven)
            self.assertEqual(lease.owned_pgid, lease.proc.pid)
            self.assertIsNotNone(lease.anchor)
            lease._run_cleanup_once(abnormal=False, entry_monotonic=time.monotonic())
            self.assertTrue(lease.reaped)
            self.assertEqual(lease.returncode, 0)
            self.assertEqual(reaper.active_slot_count(), before)
        finally:
            reaper._after_popen_before_bind = prior
            if lease is not None and not lease.reaped:
                with suppress(BaseException):
                    lease._run_cleanup_once(
                        abnormal=True, entry_monotonic=time.monotonic()
                    )

    def test_owned_process_group_lease_refuses_reaped_child_identity(self) -> None:
        """Adjacent negative: reaping before verify must not be treated as success."""
        import d9c_subprocess_budget as budget_mod

        proc = subprocess.Popen(
            ["/usr/bin/true"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        try:
            self.assertEqual(proc.wait(timeout=2.0), 0)
            with self.assertRaises(subprocess.SubprocessError) as ctx:
                budget_mod._verify_owned_session(proc.pid)
            self.assertNotIsInstance(ctx.exception, ProcessLookupError)
            self.assertIn("vanished", str(ctx.exception).lower())
        finally:
            with suppress(OSError):
                if proc.stdout is not None:
                    proc.stdout.close()
                if proc.stderr is not None:
                    proc.stderr.close()

    def test_zombie_anchor_registration_close_failure_keeps_pending(self) -> None:
        """ESRCH zombie path must not suppress kqueue close failure or claim closed."""
        import errno
        import select

        import d9c_subprocess_budget as budget_mod

        if not hasattr(select, "kqueue"):
            self.skipTest("kqueue unavailable")

        proc = subprocess.Popen(
            ["/usr/bin/true"],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        time.sleep(0.05)
        try:
            self.assertIsNone(proc.returncode)
            os.kill(proc.pid, 0)

            class _FailCloseKqueue:
                def control(self, *args, **kwargs):
                    raise ProcessLookupError(errno.ESRCH, "No such process")

                def close(self):
                    raise OSError("close failed")

            with mock.patch.object(select, "kqueue", return_value=_FailCloseKqueue()):
                registration = budget_mod.register_darwin_process_exit_anchor(proc.pid)
            self.assertIsNone(registration.anchor)
            self.assertIsNotNone(registration.error)
            self.assertIsInstance(registration.error, ProcessLookupError)
            self.assertIsNotNone(registration.pending_kqueue_close)
            assert registration.pending_kqueue_close is not None
            self.assertFalse(registration.pending_kqueue_close.closed)
            # Drain pending ownership for test cleanup.
            with suppress(BaseException):
                registration.pending_kqueue_close.close()
        finally:
            with suppress(OSError):
                if proc.stdout is not None:
                    proc.stdout.close()
                if proc.stderr is not None:
                    proc.stderr.close()
            with suppress(subprocess.TimeoutExpired):
                proc.wait(timeout=2.0)

    def test_preflight_resources_survive_forced_post_popen_exit_window(self) -> None:
        """Exact preserved path: check_resources must not raise LaunchBindingError."""
        import d9c_subprocess_budget as budget_mod
        from d9c_live_attribution_probe import default_execution_preflight_deps
        from d9c_subprocess_budget import PreflightDeadline
        from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract
        from d9c_live_attribution_probe import load_probe_contract

        deadlines = d9c_supervision_deadlines_from_probe_contract(load_probe_contract())
        deadline = PreflightDeadline.from_deadlines(
            deadlines, started_monotonic=time.monotonic()
        )
        reaper = budget_mod._REAPER
        prior = reaper._after_popen_before_bind
        reaper._after_popen_before_bind = lambda: time.sleep(0.05)
        try:
            deps = default_execution_preflight_deps(preflight_deadline=deadline)
            ok, detail = deps.check_resources()
            self.assertIsInstance(ok, bool)
            self.assertIsInstance(detail, str)
            self.assertNotIn("exited child cannot bind", detail)
            self.assertNotIn("ProcessLookupError", detail)
        finally:
            reaper._after_popen_before_bind = prior

if __name__ == "__main__":
    unittest.main()
