#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit tests for optional complete-tree process cap in agent_supervisor."""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import time
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import (  # noqa: E402
    PROCESS_CENSUS_ARGV,
    ProcessCapSample,
    process_group_alive,
    query_process_census,
    run_supervised,
    wait_process_group_gone,
)
from nix_tree_attribution import (  # noqa: E402
    parse_ps_rows,
    plan_owned_client_cancel,
)

DRV_TOKEN = "c6x86xrqcx6f5sdcdcwyzcmk8phsy82i"


def _darwin_realistic_ps_ok() -> list:
    lines = [
        "PID PPID PGID COMM ARGS",
        f"5000 4999 5000 nix-build nix-build --check /nix/store/{DRV_TOKEN}-ghc-jvm-native-oracle-9.14.drv",
        f"5100 1 5100 nix-daemon nix-daemon --build-users-group nixbld builder {DRV_TOKEN}",
        "5101 5100 5100 bash bash -e /nix/store/…-builder.sh",
        "5102 5101 5100 clang clang -c /private/tmp/nix-build-…/source.c",
    ]
    return parse_ps_rows(lines)


class CompleteTreeProcessCapTests(unittest.TestCase):
    def test_default_callers_use_client_pgid_only(self) -> None:
        with mock.patch("agent_supervisor._descendant_count", return_value=3) as desc:
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                result = run_supervised(
                    argv=["/bin/echo", "ok"],
                    cwd=tmp_path,
                    env={"PATH": "/bin:/usr/bin"},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                    wall_seconds=5,
                    no_output_seconds=5,
                    max_processes=8,
                    max_log_bytes=1024 * 1024,
                )
            desc.assert_called()
            self.assertEqual(result.exit_code, 0)

    def test_injected_complete_tree_observation_drives_process_cap(self) -> None:
        samples = [
            ProcessCapSample(count=1),
            ProcessCapSample(count=4),
        ]

        def observer(_pid: int) -> ProcessCapSample:
            return samples.pop(0) if samples else ProcessCapSample(count=4)

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=2,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                process_cap_metric="complete_tree",
                process_cap_observer=observer,
            )
        self.assertEqual(result.stop_reason, "process-cap")
        self.assertGreaterEqual(result.max_processes, 4)

    def test_attribution_refused_fail_closed(self) -> None:
        def observer(_pid: int) -> ProcessCapSample:
            return ProcessCapSample(count=1, stop_reason="attribution-refused")

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                process_cap_metric="complete_tree",
                process_cap_observer=observer,
            )
        self.assertEqual(result.stop_reason, "attribution-refused")

    def test_attribution_unavailable_fail_closed_without_observer(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                process_cap_metric="complete_tree",
                process_cap_observer=None,
            )
        self.assertEqual(result.stop_reason, "attribution-unavailable")

    def test_attribution_error_fail_closed_on_observer_exception(self) -> None:
        def observer(_pid: int) -> ProcessCapSample:
            raise OSError("ps unavailable")

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                process_cap_metric="complete_tree",
                process_cap_observer=observer,
            )
        self.assertEqual(result.stop_reason, "attribution-error")

    def test_cancellation_reaps_owned_client_process_group(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=1,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                process_cap_metric="complete_tree",
                process_cap_observer=lambda _pid: ProcessCapSample(count=99),
            )
        self.assertEqual(result.stop_reason, "process-cap")
        self.assertIsNotNone(result.child_pid)
        self.assertFalse(process_group_alive(result.child_pid))
        self.assertTrue(wait_process_group_gone(result.child_pid, timeout=5))

    def test_cancel_plan_never_targets_external_pids(self) -> None:
        rows = _darwin_realistic_ps_ok()
        plan = plan_owned_client_cancel(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(plan.signal_pids, frozenset({5000}))
        self.assertIn(5100, plan.external_pids)
        self.assertIn(5102, plan.external_pids)
        self.assertFalse(plan.signal_pids & plan.external_pids)

    def test_completed_child_skips_observer_and_terminate(self) -> None:
        observer = mock.Mock(
            return_value=ProcessCapSample(count=99, stop_reason="attribution-refused")
        )
        completed = mock.Mock()
        completed.pid = 424242
        completed.poll = mock.Mock(return_value=0)
        completed.returncode = 0
        with mock.patch("agent_supervisor.terminate_process_group") as term:
            with mock.patch("agent_supervisor.subprocess.Popen", return_value=completed):
                with mock.patch("agent_supervisor.wait_process_group_gone"):
                    with tempfile.TemporaryDirectory() as tmp:
                        tmp_path = Path(tmp)
                        result = run_supervised(
                            argv=[sys.executable, "-c", "pass"],
                            cwd=tmp_path,
                            env={"PATH": "/bin:/usr/bin"},
                            stdout_path=tmp_path / "out.log",
                            stderr_path=tmp_path / "err.log",
                            wall_seconds=30,
                            no_output_seconds=30,
                            max_processes=1,
                            max_log_bytes=1024 * 1024,
                            poll_seconds=0.05,
                            process_cap_metric="complete_tree",
                            process_cap_observer=observer,
                        )
            self.assertEqual(result.exit_code, 0)
            self.assertIsNone(result.stop_reason)
            observer.assert_not_called()
            term.assert_not_called()

    def test_unknown_process_cap_metric_rejected_before_spawn(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            with self.assertRaises(ValueError):
                run_supervised(
                    argv=["/bin/sleep", "30"],
                    cwd=tmp_path,
                    env={"PATH": "/bin:/usr/bin"},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                    wall_seconds=30,
                    no_output_seconds=30,
                    max_processes=8,
                    max_log_bytes=1024 * 1024,
                    process_cap_metric="bogus_metric",
                )

    def test_complete_tree_invalid_observer_return_fail_closed(self) -> None:
        def observer(_pid: int) -> object:
            return {"count": 2}

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                process_cap_metric="complete_tree",
                process_cap_observer=observer,
            )
        self.assertEqual(result.stop_reason, "attribution-error")
        self.assertFalse(process_group_alive(result.child_pid))

    def test_complete_tree_invalid_count_fail_closed(self) -> None:
        def observer(_pid: int) -> ProcessCapSample:
            return ProcessCapSample(count=0)

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=30,
                no_output_seconds=30,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.05,
                process_cap_metric="complete_tree",
                process_cap_observer=observer,
            )
        self.assertEqual(result.stop_reason, "attribution-error")
        self.assertFalse(process_group_alive(result.child_pid))




class R01GroupLivenessTests(unittest.TestCase):
    """R01, Goal 0021. `process_group_alive` reported on the LEADER only.

    Its implementation is `ps -p <pid>`, which queries one process id. The
    function's name states a property about a process GROUP; `ps -p` is a proxy
    for the group's leader, and a leader can exit while its group keeps running.

    So a child that forks a same-group sleeper and exits zero produced
    `exit_code=0`, `stop_reason=None` and a report that the group was absent,
    while `ps` still listed the sleeper in that group -- runaway children
    surviving a successful agent completion, holding file handles and consuming
    resources outside accounting.

    Bounded twice: the sleeper carries its own short lifetime AND the group is
    killed in `finally`, so this cannot leave a stray even if it fails.
    """

    def test_a_live_group_member_is_not_reported_absent(self) -> None:
        leader = subprocess.Popen(
            [sys.executable, "-c",
             "import subprocess,sys;"
             "subprocess.Popen([sys.executable,'-c','import time;time.sleep(5)']);"
             "sys.exit(0)"],
            start_new_session=True,
        )
        pgid = os.getpgid(leader.pid)
        leader.wait(timeout=10)
        time.sleep(0.4)
        try:
            try:
                os.killpg(pgid, 0)
            except (ProcessLookupError, PermissionError):
                self.skipTest("the forked group did not outlive its leader here")
            self.assertTrue(
                process_group_alive(leader.pid),
                "the leader exited but a member of its group is still running; "
                "reporting the group absent is what lets runaways survive",
            )
        finally:
            try:
                os.killpg(pgid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError):
                pass

    def test_the_supervisor_does_not_return_success_with_an_orphan_alive(self) -> None:
        """H1, Goal 0021 review. The control that was MISSING.

        The first R01 control measured `process_group_alive` -- the proxy the
        finding names -- and not the supervisor. So repairing the predicate
        turned it green while the supervised path still returned exit_code=0,
        stop_reason=None with an orphan running. The finding is named "general
        supervisor can leave an ordinary child alive"; this asserts about the
        supervisor.
        """
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=[sys.executable, "-c",
                      "import subprocess,sys;"
                      "subprocess.Popen([sys.executable,'-c','import time;time.sleep(30)']);"
                      "sys.exit(0)"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=20,
                no_output_seconds=20,
                max_processes=8,
                max_log_bytes=1024 * 1024,
            )
            pid = result.child_pid
            self.assertIsNotNone(pid)
            assert pid is not None
            try:
                # M-B, review round 2. This asked `process_group_alive` -- the
                # very predicate under repair -- so a census that always answered
                # [] passed it. Ask the KERNEL instead: killpg(pid, 0) succeeds
                # while the group exists, and a `ps` row proves a live member.
                self.assertRaises(
                    (ProcessLookupError, PermissionError),
                    os.killpg, pid, 0,
                )
                self.assertIs(
                    result.group_cleanup_proven, True,
                    "the group is gone but the result does not say cleanup was "
                    "proven; a supervisor that cannot tell must not claim it did",
                )
            finally:
                try:
                    os.killpg(pid, signal.SIGKILL)
                except (ProcessLookupError, PermissionError):
                    pass

    def test_a_term_ignoring_child_is_reported_not_assumed_gone(self) -> None:
        """H1 / AC1's third named coverage, which had no test.

        A child that ignores SIGTERM must not yield a result claiming clean
        cleanup. Either it is gone, or `group_cleanup_proven` says it is not.
        """
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=[sys.executable, "-c",
                      "import signal,time,sys;"
                      "signal.signal(signal.SIGTERM, signal.SIG_IGN);"
                      "print('ready', flush=True);"
                      "time.sleep(30)"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=3,
                no_output_seconds=3,
                max_processes=8,
                max_log_bytes=1024 * 1024,
            )
            pid = result.child_pid
            self.assertIsNotNone(pid)
            assert pid is not None
            try:
                # M-B: this used to assert only INSIDE `if process_group_alive`,
                # so on any host where SIGKILL works it evaluated nothing at all
                # -- AC1's third named coverage was a check never observed
                # failing. Assert unconditionally, against the kernel: a child
                # that ignores TERM must be escalated to KILL and be gone, and
                # the result must say cleanup was proven.
                gone = False
                try:
                    os.killpg(pid, 0)
                except (ProcessLookupError, PermissionError):
                    gone = True
                self.assertTrue(
                    gone,
                    "a TERM-ignoring child outlived run_supervised; TERM was not "
                    "escalated to KILL",
                )
                self.assertIs(
                    result.group_cleanup_proven, True,
                    "the TERM-ignoring child was killed but the result does not "
                    "record cleanup as proven",
                )
            finally:
                try:
                    os.killpg(pid, signal.SIGKILL)
                except (ProcessLookupError, PermissionError):
                    pass

    def test_an_unprovable_census_is_reported_unproven_and_signals_nothing(self) -> None:
        """M-B, review round 2. The control for the LIE.

        The other two controls assert `group_cleanup_proven is True` on runs
        where cleanup genuinely succeeds, so a supervisor hardcoding True passes
        them both. This forces the one state where the honest answer is False --
        a census that cannot be taken -- and additionally asserts that NO signal
        is sent, because an unverified census must not authorise one.
        """
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            with mock.patch(
                "agent_supervisor.process_group_members",
                side_effect=FileNotFoundError("ps unavailable"),
            ):
                with mock.patch("agent_supervisor.terminate_process_group") as term:
                    result = run_supervised(
                        argv=["/bin/echo", "ok"],
                        cwd=tmp_path,
                        env={"PATH": "/bin:/usr/bin"},
                        stdout_path=tmp_path / "out.log",
                        stderr_path=tmp_path / "err.log",
                        wall_seconds=10,
                        no_output_seconds=10,
                        max_processes=8,
                        max_log_bytes=1024 * 1024,
                    )
            self.assertIs(
                result.group_cleanup_proven, False,
                "the census could not be taken, so cleanup is NOT proven; a "
                "supervisor that reports True here is claiming what it cannot see",
            )
            term.assert_not_called()

    def test_an_empty_group_is_still_reported_absent(self) -> None:
        """Positive control. Passes in both directions, so the fix cannot be
        'always return True'."""
        done = subprocess.Popen([sys.executable, "-c", "pass"], start_new_session=True)
        done.wait(timeout=10)
        time.sleep(0.3)
        self.assertFalse(process_group_alive(done.pid))


class _FakeCensusChild:
    """No processes, clocks or sleeps: communicate outcomes are explicit."""

    def __init__(self, *outcomes, kill_error=None, wait_error=None):
        self.pid = 424242
        self.returncode = None
        self.stdin = None
        self.stdout = mock.Mock()
        self.stderr = mock.Mock()
        self.outcomes = list(outcomes)
        self.communicate_timeouts = []
        self.wait_timeouts = []
        self.kill_count = 0
        self.kill_error = kill_error
        self.wait_error = wait_error

    def communicate(self, *, timeout):
        self.communicate_timeouts.append(timeout)
        outcome = self.outcomes.pop(0)
        if isinstance(outcome, BaseException):
            raise outcome
        out, err, self.returncode = outcome
        return out, err

    def kill(self):
        self.kill_count += 1
        if self.kill_error is not None:
            raise self.kill_error

    def wait(self, *, timeout):
        self.wait_timeouts.append(timeout)
        if self.wait_error is not None:
            raise self.wait_error
        self.returncode = -9
        return self.returncode


class ProcessCensusQueryTests(unittest.TestCase):
    """Deterministic controls for the owned observer child, not cap relaxation."""

    def invoke(self, child, callback, clock=None):
        with mock.patch("agent_supervisor.subprocess.Popen", return_value=child) as spawn:
            with mock.patch("agent_supervisor.time.monotonic", side_effect=clock or (lambda: 10.0)):
                with mock.patch("agent_supervisor.os.killpg") as group_signal:
                    with mock.patch("agent_supervisor.time.sleep") as sleep:
                        try:
                            return query_process_census(diagnostic_callback=callback)
                        finally:
                            spawn.assert_called_once_with(
                                list(PROCESS_CENSUS_ARGV), stdin=subprocess.DEVNULL,
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                env={"LC_ALL": "C"},
                            )
                            group_signal.assert_not_called()
                            sleep.assert_not_called()

    def assert_closed(self, child):
        child.stdout.close.assert_called_once_with()
        child.stderr.close.assert_called_once_with()

    def test_healthy_fixed_query_returns_exact_complete_bytes(self):
        child = _FakeCensusChild((b"123 1 123 50 start\n", b"", 0))
        records = []
        result = self.invoke(child, records.append, [10.0, 10.125])
        self.assertEqual(result, b"123 1 123 50 start\n")
        self.assertEqual(PROCESS_CENSUS_ARGV, ("/bin/ps", "-axo", "pid=,ppid=,pgid=,rss=,lstart="))
        self.assertEqual(child.communicate_timeouts, [2.0])
        self.assertEqual(child.kill_count, 0)
        self.assert_closed(child)
        self.assertEqual(len(records), 1)
        rec = records[0]
        self.assertEqual((rec.pid, rec.returncode, rec.elapsed_seconds), (424242, 0, 0.125))
        self.assertEqual((rec.stdout, rec.stderr), (result, b""))
        self.assertTrue(rec.output_complete and rec.reaped and rec.handles_closed)
        self.assertIsNone(rec.error)
        self.assertEqual(rec.cleanup_errors, ())

    def test_timeout_regression_naked_communicate_leaks_but_helper_reaps(self):
        failure = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 2, output=b"partial", stderr=b"warn")
        naked = _FakeCensusChild(failure)
        with self.assertRaises(subprocess.TimeoutExpired):
            naked.communicate(timeout=2)
        self.assertEqual(naked.kill_count, 0)
        self.assertIsNone(naked.returncode)
        naked.stdout.close.assert_not_called()

        child = _FakeCensusChild(failure, (b"partial plus drain", b"warn", -9))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, records.append)
        self.assertIs(caught.exception, failure)
        self.assertEqual(child.communicate_timeouts, [2.0, 1.0])
        self.assertEqual(child.kill_count, 1)
        self.assert_closed(child)
        self.assertEqual((records[0].stdout, records[0].stderr), (b"partial plus drain", b"warn"))
        self.assertFalse(records[0].output_complete)
        self.assertTrue(records[0].reaped and records[0].handles_closed)
        self.assertEqual(records[0].returncode, -9)

    def test_async_and_io_failures_preserve_exact_exception_after_cleanup(self):
        for failure in (KeyboardInterrupt("cancelled"), SystemExit(77), OSError("read failed")):
            with self.subTest(failure=type(failure).__name__):
                child = _FakeCensusChild(failure, (b"cancelled partial", b"", -9))
                records = []
                with self.assertRaises(type(failure)) as caught:
                    self.invoke(child, records.append)
                self.assertIs(caught.exception, failure)
                self.assertEqual(child.kill_count, 1)
                self.assert_closed(child)
                self.assertFalse(records[0].output_complete)
                self.assertTrue(records[0].reaped)

    def test_nonzero_query_never_returns_rows_and_does_not_signal_reaped_pid(self):
        child = _FakeCensusChild((b"unusable rows", b"ps failed", 7))
        records = []
        with self.assertRaises(subprocess.CalledProcessError) as caught:
            self.invoke(child, records.append)
        self.assertEqual((caught.exception.returncode, caught.exception.output, caught.exception.stderr),
                         (7, b"unusable rows", b"ps failed"))
        self.assertEqual(child.kill_count, 0)
        self.assertTrue(records[0].output_complete and records[0].reaped)
        self.assert_closed(child)

    def test_kill_failure_is_diagnostic_without_masking_query_failure(self):
        failure = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 2)
        child = _FakeCensusChild(failure, (b"partial", b"", 0), kill_error=PermissionError("kill refused"))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, records.append)
        self.assertIs(caught.exception, failure)
        self.assertTrue(records[0].reaped)
        self.assertFalse(records[0].output_complete)
        self.assertIn("kill refused", records[0].cleanup_errors[0])
        self.assert_closed(child)

    def test_cleanup_timeout_has_one_deadline_and_reports_unreaped(self):
        failure = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 2, output=b"first")
        cleanup_timeout = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 0.7, output=b"later partial")
        child = _FakeCensusChild(failure, cleanup_timeout, wait_error=TimeoutError("reap unavailable"))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, records.append, [100.0, 100.1, 100.4, 101.3, 101.4])
        self.assertIs(caught.exception, failure)
        self.assertAlmostEqual(child.communicate_timeouts[1], 0.7)
        self.assertEqual(child.wait_timeouts, [0.0])
        self.assertEqual(child.kill_count, 1)
        self.assertFalse(records[0].reaped or records[0].output_complete)
        self.assertIsNone(records[0].returncode)
        self.assertEqual(records[0].stdout, b"later partial")
        self.assertEqual(len(records[0].cleanup_errors), 2)
        self.assertIn("census cleanup failed", " ".join(failure.__notes__))
        self.assert_closed(child)

    def test_async_during_cleanup_still_attempts_bounded_reap_and_closes(self):
        failure = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 2, output=b"partial")
        child = _FakeCensusChild(failure, KeyboardInterrupt("cleanup interrupted"))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, records.append)
        self.assertIs(caught.exception, failure)
        self.assertEqual(child.wait_timeouts, [1.0])
        self.assertTrue(records[0].reaped)
        self.assertFalse(records[0].output_complete)
        self.assert_closed(child)

    def test_close_failure_keeps_original_query_error_and_closes_other_pipe(self):
        failure = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 2)
        child = _FakeCensusChild(failure, (b"", b"", -9))
        child.stdout.close.side_effect = OSError("stdout close failed")
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, records.append)
        self.assertIs(caught.exception, failure)
        self.assertFalse(records[0].handles_closed)
        self.assertIn("stdout.close", records[0].cleanup_errors[0])
        self.assert_closed(child)

    def test_healthy_query_with_close_failure_is_not_success(self):
        failure = OSError("close failed")
        child = _FakeCensusChild((b"rows", b"", 0))
        child.stdout.close.side_effect = failure
        records = []
        with self.assertRaises(OSError) as caught:
            self.invoke(child, records.append)
        self.assertIs(caught.exception, failure)
        self.assertFalse(records[0].handles_closed)
        self.assertEqual(child.kill_count, 0)
        self.assert_closed(child)

    def test_diagnostic_failure_cannot_mask_original_timeout(self):
        failure = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 2)
        child = _FakeCensusChild(failure, (b"", b"", -9))
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, mock.Mock(side_effect=RuntimeError("diagnostic sink failed")))
        self.assertIs(caught.exception, failure)
        self.assertIn("diagnostic sink failed", " ".join(failure.__notes__))
        self.assert_closed(child)

    def test_diagnostic_failure_after_healthy_query_propagates_after_close(self):
        failure = KeyboardInterrupt("diagnostic cancelled")
        child = _FakeCensusChild((b"rows", b"", 0))
        with self.assertRaises(KeyboardInterrupt) as caught:
            self.invoke(child, mock.Mock(side_effect=failure))
        self.assertIs(caught.exception, failure)
        self.assertEqual(child.kill_count, 0)
        self.assert_closed(child)

    def test_spawn_failure_has_no_owned_pid_and_preserves_exception(self):
        failure = FileNotFoundError("ps missing")
        records = []
        with mock.patch("agent_supervisor.subprocess.Popen", side_effect=failure):
            with self.assertRaises(FileNotFoundError) as caught:
                query_process_census(diagnostic_callback=records.append)
        self.assertIs(caught.exception, failure)
        self.assertIsNone(records[0].pid)
        self.assertIsNone(records[0].returncode)
        self.assertFalse(records[0].reaped or records[0].output_complete)
        self.assertTrue(records[0].handles_closed)

    def test_optional_diagnostic_does_not_control_cleanup_or_success(self):
        healthy = _FakeCensusChild((b"complete", b"", 0))
        self.assertEqual(self.invoke(healthy, None), b"complete")
        self.assert_closed(healthy)
        failure = subprocess.TimeoutExpired(list(PROCESS_CENSUS_ARGV), 2)
        failed = _FakeCensusChild(failure, (b"partial", b"", -9))
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(failed, None)
        self.assertIs(caught.exception, failure)
        self.assertEqual(failed.kill_count, 1)
        self.assert_closed(failed)


if __name__ == "__main__":
    unittest.main()
