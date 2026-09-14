#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""A timed-out command must not leave its grandchildren running.

Periodic review at c6d5c74d, finding L6: the Goal 0022 tests and scripts used
`subprocess.run(timeout=...)`, which kills only the direct child, so a
timed-out frontend left `clang` grandchildren behind. `scripts/procgroup.py`
kills the whole process group. The control shows the defect on
`subprocess.run` itself, so the positive test cannot pass by accident.
"""
from __future__ import annotations

import importlib.util
import os
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SPEC = importlib.util.spec_from_file_location("procgroup", ROOT / "scripts" / "procgroup.py")
procgroup = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(procgroup)


def alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        return False
    return True


def wait_gone(pid: int, seconds: float = 5.0) -> bool:
    deadline = time.monotonic() + seconds
    while time.monotonic() < deadline:
        if not alive(pid):
            return True
        time.sleep(0.05)
    return not alive(pid)


class TimeoutEndsTheProcessGroup(unittest.TestCase):
    def spawn_argv(self, pidfile: Path) -> list[str]:
        # A shell that starts a long-lived grandchild, records its pid, then waits.
        return [sys.executable, "-c",
                "import subprocess, sys, time\n"
                "p = subprocess.Popen(['sleep', '60'])\n"
                f"open({str(pidfile)!r}, 'w').write(str(p.pid))\n"
                "time.sleep(60)\n"]

    def grandchild(self, pidfile: Path) -> int:
        for _ in range(100):
            if pidfile.exists() and pidfile.read_text():
                return int(pidfile.read_text())
            time.sleep(0.05)
        raise AssertionError("the grandchild never started")

    def test_a_timeout_kills_the_grandchild(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            pidfile = Path(tmp) / "pid"
            with self.assertRaises(subprocess.TimeoutExpired):
                procgroup.run(self.spawn_argv(pidfile), timeout=1)
            pid = self.grandchild(pidfile)
            self.assertTrue(wait_gone(pid), f"grandchild {pid} survived the timeout")

    def test_subprocess_run_leaves_the_grandchild(self) -> None:
        """Control: the defect exists without the helper."""
        with tempfile.TemporaryDirectory() as tmp:
            pidfile = Path(tmp) / "pid"
            with self.assertRaises(subprocess.TimeoutExpired):
                subprocess.run(self.spawn_argv(pidfile), capture_output=True, text=True, timeout=1)
            pid = self.grandchild(pidfile)
            try:
                self.assertTrue(alive(pid), "subprocess.run already kills grandchildren; this control no longer shows the defect")
            finally:
                if alive(pid):
                    os.kill(pid, signal.SIGKILL)

    def test_a_normal_run_returns_output_and_status(self) -> None:
        r = procgroup.run([sys.executable, "-c", "import sys; print('out'); print('err', file=sys.stderr); sys.exit(3)"], timeout=30)
        self.assertEqual((r.returncode, r.stdout, r.stderr), (3, "out\n", "err\n"))


if __name__ == "__main__":
    unittest.main()
