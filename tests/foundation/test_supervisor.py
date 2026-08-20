#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import run_supervised  # noqa: E402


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


if __name__ == "__main__":
    unittest.main()
