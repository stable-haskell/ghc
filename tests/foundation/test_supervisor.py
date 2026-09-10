#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import os
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import (  # noqa: E402
    process_group_alive,
    run_supervised,
    terminate_process_group,
    wait_process_group_gone,
)


class SupervisorTests(unittest.TestCase):
    def test_success(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/echo", "hello"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=5,
                no_output_seconds=5,
                max_processes=8,
                max_log_bytes=1024 * 1024,
            )
            self.assertEqual(result.exit_code, 0)
            self.assertIsNone(result.stop_reason)
            self.assertIn("hello", result.stdout_path.read_text(encoding="utf-8"))

    def test_timeout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=1,
                no_output_seconds=5,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.stop_reason, "timeout")

    def test_no_output(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=10,
                no_output_seconds=1,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.stop_reason, "no-output")

    def test_log_cap(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sh", "-c", "while true; do echo FILL; done"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=5,
                no_output_seconds=5,
                max_processes=8,
                max_log_bytes=4096,
                poll_seconds=0.05,
            )
            self.assertEqual(result.stop_reason, "log-cap")
            self.assertGreater(result.log_bytes, 4096)

    def test_wait_process_group_gone_after_kill(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            proc = subprocess.Popen(
                ["/bin/sleep", "120"],
                cwd=str(tmp_path),
                start_new_session=True,
            )
            terminate_process_group(proc.pid)
            proc.wait(timeout=5)
            self.assertTrue(wait_process_group_gone(proc.pid, timeout=5))

    def test_sigterm_handler_pattern_reaps_child(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            runner = tmp_path / "runner.py"
            runner.write_text(
                f"""\
import signal
import sys
from pathlib import Path
sys.path.insert(0, {str(ROOT / "scripts")!r})
from agent_supervisor import run_supervised, terminate_process_group, wait_process_group_gone
child = None

def on_sig(signum, _frame):
    global child
    if child is not None:
        terminate_process_group(child)
        wait_process_group_gone(child)
    raise SystemExit(128 + signum)

signal.signal(signal.SIGTERM, on_sig)
run_supervised(
    ["/bin/sleep", "120"],
    Path({str(tmp_path)!r}),
    {{"PATH": "/bin:/usr/bin"}},
    Path("out.log"),
    Path("err.log"),
    30,
    60,
    8,
    1024,
    poll_seconds=0.1,
    on_child_started=lambda p: globals().__setitem__("child", p),
)
""",
                encoding="utf-8",
            )
            proc = subprocess.Popen(
                [sys.executable, str(runner)],
                cwd=str(tmp_path),
                start_new_session=True,
            )
            time.sleep(0.5)
            os.kill(proc.pid, signal.SIGTERM)
            self.assertEqual(proc.wait(timeout=10), 143)

    def test_process_cap(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            script = tmp_path / "fork.sh"
            script.write_text(
                "#!/bin/sh\nfor i in 1 2 3 4 5; do /bin/sleep 20 &\ndone\nwait\n",
                encoding="utf-8",
            )
            script.chmod(0o755)
            result = run_supervised(
                argv=["/bin/sh", str(script)],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=5,
                no_output_seconds=5,
                max_processes=2,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.stop_reason, "process-cap")

    def test_leader_exit_does_not_leave_a_group_child(self) -> None:
        """R01: a zero-exit leader must not leave a same-group sleeper alive."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            script = tmp_path / "fork_exit.sh"
            pidfile = tmp_path / "sleeper.pid"
            script.write_text(
                "#!/bin/sh\n"
                "/bin/sleep 20 &\n"
                f"echo $! > {pidfile}\n"
                "exit 0\n",
                encoding="utf-8",
            )
            script.chmod(0o755)
            result = run_supervised(
                argv=["/bin/sh", str(script)],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=8,
                no_output_seconds=8,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.exit_code, 0, result.stderr_path.read_text(encoding="utf-8"))
            self.assertIsNone(result.stop_reason)
            self.assertTrue(pidfile.is_file(), "child did not record its pid")
            sleeper = int(pidfile.read_text(encoding="utf-8").strip())
            still = False
            try:
                os.kill(sleeper, 0)
                still = True
            except (ProcessLookupError, PermissionError, OSError):
                still = False
            self.assertFalse(still, f"sleeper pid {sleeper} still alive after leader exit")
            self.assertFalse(process_group_alive(result.child_pid))


if __name__ == "__main__":
    unittest.main()
