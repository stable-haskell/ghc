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


class SetsidGrandchildDoesNotHangCleanup(unittest.TestCase):
    """IN-3: post-kill communicate must not block forever on a setsid pipe holder."""

    def setsid_hold_argv(self) -> list[str]:
        return [
            sys.executable,
            "-c",
            "import os, sys, time\n"
            "if os.fork() == 0:\n"
            "    os.setsid()\n"
            "    while True:\n"
            "        try:\n"
            "            sys.stdout.write('x' * 4096); sys.stdout.flush()\n"
            "        except BrokenPipeError:\n"
            "            os._exit(0)\n"
            "        time.sleep(0.05)\n"
            "time.sleep(120)\n",
        ]

    def test_timeout_returns_despite_setsid_grandchild(self) -> None:
        import concurrent.futures

        def call():
            return procgroup.run(self.setsid_hold_argv(), timeout=1)

        t0 = time.monotonic()
        pool = concurrent.futures.ThreadPoolExecutor(max_workers=1)
        try:
            fut = pool.submit(call)
            try:
                fut.result(timeout=8)
                self.fail("expected TimeoutExpired")
            except concurrent.futures.TimeoutError:
                self.fail(
                    "procgroup.run hung after killpg; post-kill communicate is unbounded"
                )
            except subprocess.TimeoutExpired:
                pass
            except procgroup.CaptureTruncatedError:
                # Oversized drain still fails closed (IF-4); must not hang.
                pass
        finally:
            pool.shutdown(wait=False, cancel_futures=True)
        self.assertLess(time.monotonic() - t0, 7.0)


class CaptureMustNotSilentlyTruncate(unittest.TestCase):
    """IF-4: overflow raises; differentials must not see clipped-equal streams."""

    def test_success_path_raises_when_stdout_exceeds_cap(self) -> None:
        old = procgroup.MAX_CAPTURE_BYTES
        procgroup.MAX_CAPTURE_BYTES = 64
        try:
            with self.assertRaises(procgroup.CaptureTruncatedError) as cm:
                procgroup.run(
                    [sys.executable, "-c", "print('x' * 200)"],
                    timeout=30,
                )
            self.assertEqual(cm.exception.stream, "stdout")
            self.assertGreater(cm.exception.size, 64)
        finally:
            procgroup.MAX_CAPTURE_BYTES = old

    def test_text_cap_counts_utf8_bytes_not_characters(self) -> None:
        """I3-7: three U+00E9 are under a 4-character reading and over 4 bytes."""
        old = procgroup.MAX_CAPTURE_BYTES
        procgroup.MAX_CAPTURE_BYTES = 4
        try:
            with self.assertRaises(procgroup.CaptureTruncatedError) as cm:
                procgroup._accept("ééé", text=True, stream="stdout")
            self.assertEqual(cm.exception.size, len("ééé".encode("utf-8")))
            self.assertGreater(cm.exception.size, 4)
            self.assertLess(len("ééé"), 4)
        finally:
            procgroup.MAX_CAPTURE_BYTES = old

    def test_truncated_streams_cannot_false_pass_a_compare(self) -> None:
        """Two oversize runs must not yield equal clipped strings."""
        old = procgroup.MAX_CAPTURE_BYTES
        procgroup.MAX_CAPTURE_BYTES = 32
        try:
            with self.assertRaises(procgroup.CaptureTruncatedError):
                procgroup.run(
                    [sys.executable, "-c", "print('A' * 100)"],
                    timeout=30,
                )
            with self.assertRaises(procgroup.CaptureTruncatedError):
                procgroup.run(
                    [sys.executable, "-c", "print('B' * 100)"],
                    timeout=30,
                )
        finally:
            procgroup.MAX_CAPTURE_BYTES = old


class BoundedReapDoesNotHangInExit(unittest.TestCase):
    """I2-10: final wait is bounded; unreaped child does not block forever."""

    def test_bounded_wait_raises_when_wait_times_out(self) -> None:
        class FakeProc:
            pid = 4242
            args = ["fake"]

            def wait(self, timeout=None):
                raise subprocess.TimeoutExpired(self.args, timeout)

        with self.assertRaises(procgroup.ProcessGroupNotReapedError) as cm:
            procgroup._bounded_wait(FakeProc())
        self.assertEqual(cm.exception.pid, 4242)

    def test_run_does_not_use_unbounded_context_manager_exit(self) -> None:
        src = (ROOT / "scripts" / "procgroup.py").read_text(encoding="utf-8")
        self.assertNotIn("with subprocess.Popen(", src)
        self.assertIn("ProcessGroupNotReapedError", src)


if __name__ == "__main__":
    unittest.main()
