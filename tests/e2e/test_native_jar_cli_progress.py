# SPDX-License-Identifier: Apache-2.0
"""Pipe visibility of the real native CLI stage announcer, without FE/JVM work.

The maintained probe imports Main.announceProgress from JarMain.hs. Build it
with the native-jar-build package/include closure, both Haskell source files,
and -main-is NativeCliProgressProbe, in an owned output directory. Set
GHC_JVM_NATIVE_CLI_PROGRESS_PROBE to its absolute binary path. The caller must
use the normal complete-tree/resource guard for compilation and this test.

No source-string assertions or imitation announcer implements the positive
case. A release pipe holds the process alive between its two announcements.
The old putStrLn callback is a negative control only; it does not qualify an
old CLI. A missing compiled probe is a loud skip, never acceptance.
"""
from __future__ import annotations

import os
from pathlib import Path
import selectors
import subprocess
import sys
import tempfile
import time
import unittest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
sys.path.insert(0, str(ROOT / "tests" / "e2e"))
import jvm_sandbox  # noqa: E402
from agent_env import sanitize_env  # noqa: E402
from test_source_to_jar_demo import kill_group_and_reap  # noqa: E402

COMPILING = b"Compiling Main.hs\n"
LINKING = b"Linking Main.jar\n"
WAIT_SECONDS = 5


class NativeJarCliProgress(unittest.TestCase):
    def setUp(self) -> None:
        value = os.environ.get("GHC_JVM_NATIVE_CLI_PROGRESS_PROBE")
        if not value:
            self.skipTest("NOT ACCEPTANCE: bound native CLI progress probe is absent")
        assert value is not None
        self.probe = Path(value)
        self.assertTrue(self.probe.is_absolute() and self.probe.is_file())
        self.probe = self.probe.resolve(strict=True)
        self.tmp = tempfile.TemporaryDirectory(prefix="native-cli-progress-")
        self.addCleanup(self.tmp.cleanup)
        self.work = Path(self.tmp.name).resolve()
        self.home = self.work / "home"
        self.home.mkdir()
        profile = jvm_sandbox.profile(
            work=self.work, executable=self.probe,
            readable=jvm_sandbox.native_inputs(self.probe), jdk=None,
        )
        self.profile = self.work / "profile.sb"
        self.profile.write_text(profile, encoding="utf-8")

    def start(self, mode: str) -> subprocess.Popen:
        env = sanitize_env({"PATH": "/usr/bin:/bin", "LC_ALL": "C"})
        env.update(HOME=str(self.home), TMPDIR=str(self.work))
        proc = subprocess.Popen(
            ["/bin/sh", "-c", 'ulimit -t 60; exec "$@"', "sh",
             jvm_sandbox.SANDBOX_EXEC, "-f", str(self.profile),
             str(self.probe), "+RTS", "-M384m", "-RTS", mode],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            cwd=self.work, env=env, start_new_session=True, close_fds=True,
            bufsize=0,
        )
        self.addCleanup(self.close, proc)
        return proc

    @staticmethod
    def close(proc: subprocess.Popen) -> None:
        try:
            if proc.poll() is None:
                kill_group_and_reap(proc)
            else:
                proc.wait(timeout=WAIT_SECONDS)
        finally:
            for stream in (proc.stdin, proc.stdout, proc.stderr):
                if stream is not None:
                    stream.close()

    def read_exact(self, stream, expected: bytes) -> bytes:
        deadline = time.monotonic() + WAIT_SECONDS
        received = bytearray()
        with selectors.DefaultSelector() as ready:
            ready.register(stream, selectors.EVENT_READ)
            while len(received) < len(expected):
                remaining = deadline - time.monotonic()
                self.assertGreater(remaining, 0, f"pipe withheld {expected!r}")
                self.assertTrue(ready.select(remaining), f"pipe withheld {expected!r}")
                chunk = os.read(stream.fileno(), len(expected) - len(received))
                self.assertTrue(chunk, f"pipe closed after {bytes(received)!r}")
                received.extend(chunk)
        self.assertEqual(bytes(received), expected)
        return bytes(received)

    def release(self, proc: subprocess.Popen) -> None:
        assert proc.stdin is not None
        proc.stdin.write(b"release\n")
        proc.stdin.flush()

    def test_each_stage_visible_before_next_stage_or_exit(self) -> None:
        proc = self.start("announced")
        first = self.read_exact(proc.stdout, COMPILING)
        self.assertIsNone(proc.poll(), "first line must arrive while gate is closed")
        self.release(proc)
        second = self.read_exact(proc.stdout, LINKING)
        self.assertIsNone(proc.poll(), "second line must arrive before process exit")
        self.release(proc)
        out, err = proc.communicate(timeout=WAIT_SECONDS)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(first + second + out, COMPILING + LINKING)
        self.assertEqual(err, b"")

    def test_unflushed_control_withholds_until_exit(self) -> None:
        proc = self.start("unflushed-control")
        self.read_exact(proc.stderr, b"control reached gate\n")
        self.assertIsNone(proc.poll())
        with selectors.DefaultSelector() as ready:
            ready.register(proc.stdout, selectors.EVENT_READ)
            self.assertEqual(ready.select(0), [], "old callback unexpectedly flushed")
        self.release(proc)
        out, err = proc.communicate(timeout=WAIT_SECONDS)
        self.assertEqual(proc.returncode, 0)
        self.assertEqual(out, COMPILING + LINKING)
        self.assertEqual(err, b"")

    def test_closed_gate_preserves_visible_partial_output_and_failure(self) -> None:
        proc = self.start("announced")
        first = self.read_exact(proc.stdout, COMPILING)
        assert proc.stdin is not None
        proc.stdin.close()
        proc.stdin = None
        out, err = proc.communicate(timeout=WAIT_SECONDS)
        self.assertEqual(proc.returncode, 7)
        self.assertEqual(first + out, COMPILING)
        self.assertEqual(err, b"gate closed\n")

    def test_announcement_io_error_propagates(self) -> None:
        proc = self.start("closed-stdout")
        out, err = proc.communicate(timeout=WAIT_SECONDS)
        self.assertEqual(proc.returncode, 7)
        self.assertEqual(out, b"")
        self.assertEqual(err, b"announcement IO error\n")


if __name__ == "__main__":
    unittest.main(verbosity=2)
