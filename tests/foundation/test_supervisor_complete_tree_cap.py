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
    ProcessCapSample,
    process_group_alive,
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


if __name__ == "__main__":
    unittest.main()
