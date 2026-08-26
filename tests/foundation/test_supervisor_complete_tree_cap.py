#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit tests for optional complete-tree process cap in agent_supervisor."""
from __future__ import annotations

import sys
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


if __name__ == "__main__":
    unittest.main()
