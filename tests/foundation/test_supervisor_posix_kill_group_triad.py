#!/usr/bin/env python3
"""INV-QUAL-007 triad for POSIX kill(-child, SIGKILL) in supervisor.c."""

import shutil
import os
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SUP_C = REPO / "tools/supervisor/native/supervisor.c"


class SupervisorPosixKillGroupTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        clang = shutil.which("clang")
        if clang is None:
            raise RuntimeError("clang not found on PATH")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.bin_path = Path(cls._tmp.name) / "supervisor"
        subprocess.run(
            [
                clang,
                "-O2",
                "-std=c11",
                "-Wall",
                "-Werror",
                "-D_POSIX_C_SOURCE=200809L",
                "-I",
                str(SUP_C.parent),
                "-o",
                str(cls.bin_path),
                str(SUP_C),
            ],
            check=True,
            capture_output=True,
            text=True,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def setUp(self) -> None:
        # fd 0 is the supervisor control channel. Keep its writer alive
        # across the test, even when the test runner's own stdin is EOF.
        self.control, writer = os.pipe()
        self.addCleanup(os.close, self.control)
        self.addCleanup(os.close, writer)

    def test_negative_control_eof_cancels(self) -> None:
        proc = subprocess.run(
            [str(self.bin_path), "--timeout-ms", "2000", "--cpu-seconds", "0",
             "--", "/bin/sleep", "10"], stdin=subprocess.DEVNULL,
            capture_output=True, text=True, timeout=6)
        self.assertEqual(proc.returncode, 125, proc.stderr)
        self.assertIn("control stdin EOF", proc.stderr)

    def test_regression_no_implicit_killpg_under_posix_c11(self) -> None:
        src = SUP_C.read_text(encoding="utf-8")
        self.assertNotIn("killpg(child,", src)
        self.assertIn("kill(-child, SIGKILL)", src)
        self.assertTrue(self.bin_path.is_file())

    def test_positive_clean_subprocess_exits_zero(self) -> None:
        py = shutil.which("python3")
        assert py is not None
        res = subprocess.run(
            [
                str(self.bin_path),
                "--timeout-ms",
                "2000",
                "--cpu-seconds",
                "0",
                "--",
                py,
                "-c",
                "print('ok')",
            ],
            capture_output=True,
            text=True,
            check=False, stdin=self.control, timeout=10,
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "ok")

    def test_negative_timeout_kills_process_group_and_invalid_cli_refused(self) -> None:
        py = shutil.which("python3")
        assert py is not None
        pid_file = Path(self._tmp.name) / "grandchild.pid"
        code = (
            "import subprocess, sys, time; "
            f"p = subprocess.Popen([sys.executable, '-c', 'import time; time.sleep(30)']); "
            f"open({str(pid_file)!r}, 'w').write(str(p.pid)); "
            "time.sleep(30)"
        )
        res = subprocess.run(
            [
                str(self.bin_path),
                "--timeout-ms",
                "200",
                "--cpu-seconds",
                "0",
                "--",
                py,
                "-c",
                code,
            ],
            capture_output=True,
            text=True,
            check=False, stdin=self.control, timeout=10,
        )
        self.assertEqual(res.returncode, 124, res.stderr)
        if pid_file.is_file():
            gpid = int(pid_file.read_text(encoding="utf-8").strip())
            time.sleep(0.05)
            with self.assertRaises(ProcessLookupError):
                os.kill(gpid, 0)

        bad = subprocess.run(
            [
                str(self.bin_path),
                "--timeout-ms",
                "100",
                "--cpu-seconds",
                "0",
                "--",
                "relative/tool",
            ],
            capture_output=True,
            text=True,
            check=False, stdin=self.control, timeout=10,
        )
        self.assertEqual(bad.returncode, 126, bad.stderr)


if __name__ == "__main__":
    unittest.main()
