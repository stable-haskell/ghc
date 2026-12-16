# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w311 slot 09): RTS fd-table / spawn / wait cluster.

Regression: PosixFdTable accepted negative fds in noteClosed/noteOpened/
noteAlias and lockFile, polluting the mirror (a recorded "closed" -3, a
lock held by fd -1); dup2(x,x) on an unknown-but-open x released x's file
lock and bumped its epoch despite being a kernel no-op; PosixSpawnOps
leaked created pipe parent ends on throw/refusal paths out of the spawn
try block (only child ends were closed in the finally).

Positive (+): ordinary alias/replace/close mirror semantics, shared vs
exclusive lock conflicts, per-profile wait-status decoding (exit 3,
signal+core, stop 20, continued encodings), Delay negative/overflow
parking without wrap-to-immediate, and a real /bin/sh spawn whose
parent pipe ends are published and reaped 0.

Negative (-): negative-fd mirror/lock calls fail closed with no table
pollution, signal-127 status is not "signaled" on either profile,
ProcessWaitOps rejects pid<=0 / wild options / handle<=0 inline with
EINVAL/EBADF, and a missing program answers -1 with failed_doing "exec",
errno ENOENT, and zero leaked recorded pipe fds.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "FdTableSpawnWaitW311Check.java"

REGS = ("reg-neg-lockfile", "reg-neg-note-closed", "reg-neg-note-opened",
        "reg-neg-note-alias-target", "reg-neg-note-alias-source",
        "reg-self-dup2-unknown-keeps-lock", "reg-spawn-missing-errno-cleanup")
POS = ("pos-alias-replace-close", "pos-lock-shared-exclusive",
       "pos-waitstatus-exit-signal-stop", "pos-waitstatus-continued",
       "pos-delay-negative-parks", "pos-delay-overflow-parks",
       "pos-spawn-pipes-published-reaped")
NEG = ("neg-waitstatus-signaled127", "neg-processwait-fail-closed")


def _run(cp):
    java = shutil.which("java")
    env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
    env.pop("JAVA_TOOL_OPTIONS", None)
    env.pop("GHCRTS", None)
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
         "-cp", cp, "ghcjvm.rts.FdTableSpawnWaitW311Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)


class FdTableSpawnWaitW311Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm" / "rts" / "PosixFdTable.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        work = Path(cls._tmp.name)
        cls.check_dir = cached_javac([CHECK], classpath=[RTS],
                                     cache_root=work / "cache")
        cls.out = _run(f"{cls.check_dir}{os.pathsep}{RTS}")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_regression(self):
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
        self.assertIn("w311-check PASS", self.out.stdout)
        for leg in REGS:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_positive(self):
        for leg in POS:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_negative(self):
        for leg in NEG:
            self.assertIn(f"ok {leg}", self.out.stdout)
        for leg in REGS:
            if leg.startswith("reg-neg"):
                self.assertIn(f"ok {leg}", self.out.stdout)

    def test_regression_sources(self):
        fd = (SRC / "PosixFdTable.java").read_text(encoding="utf-8")
        for sig in ("refuseNegativeFd", "fd != fromFd", "fd < 0"):
            self.assertIn(sig, fd, "PosixFdTable.java")
        spawn = (SRC / "PosixSpawnOps.java").read_text(encoding="utf-8")
        for sig in ("published", "if (!published)"):
            self.assertIn(sig, spawn, "PosixSpawnOps.java")


if __name__ == "__main__":
    unittest.main()
