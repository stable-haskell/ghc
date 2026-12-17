#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w302-s09: MVar waiter cleanup under killThread/throwTo.

Regression: a taker handed a value at put time (waiter polled, wake posted,
resume not run) killed in that window reported cancel LOST; the deferred
raise then committed with no restore funnel, losing the value to the dead
fiber (QSem signal-after-kill: next waiter blocked forever; conc007/conc034
exit-2 shapes). Positive: restore serves the next taker / refills the cell,
kill of a queued taker/putter unlinks cleanly, tryPut wakeup order intact.
Negative: stale-token cancel LOST, legit wake never restores (no double
ownership), double-kill restores exactly once, tryPut on FULL fails 0.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "MVarThrowToW302Check.java"

POSITIVE = (
    "pos-legit-wake-no-restore",
    "pos-kill-blocked-taker-next-served",
    "pos-kill-only-taker-tryput-fills",
    "pos-kill-blocked-putter",
)
NEGATIVE = (
    "neg-double-kill-restore-exactly-once",
    "neg-stale-token-cancel-lost",
    "neg-tryput-full-fails",
)
REGRESSION = (
    "reg-handedoff-kill: cancel REMOVED",
    "reg-handedoff-kill-restores-value",
    "reg-handedoff-kill-serves-next-taker",
)


def _run(classpath: str) -> subprocess.CompletedProcess:
    java = shutil.which("java") or (
        "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
    )
    return subprocess.run(
        [java, "-Xmx512m", "-cp", classpath, "ghcjvm.rts.MVarThrowToW302Check"],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=180,
    )


class W302MVarThrowToTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "MVar.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.classes = cached_javac([CHECK], classpath=[RTS_CLASSES])

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _out(self) -> str:
        proc = _run(f"{self.classes}{os.pathsep}{RTS_CLASSES}")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("mvar-throwto-w302-cases", proc.stdout)
        return proc.stdout

    def test_regression_handedoff_kill_restores(self):
        out = self._out()
        for leg in REGRESSION:
            self.assertIn(f"ok {leg}", out)

    def test_positive_kill_and_wakeup_order(self):
        out = self._out()
        for leg in POSITIVE:
            self.assertIn(f"ok {leg}", out)

    def test_negative_fail_closed(self):
        out = self._out()
        for leg in NEGATIVE:
            self.assertIn(f"ok {leg}", out)

    def test_sources_pinned(self):
        src = (RTS_SRC / "MVar.java").read_text(encoding="utf-8")
        self.assertIn("noteHandedOff(taker.fiber, this, encodedV", src)
        self.assertIn("handedOffCancel(fiber, token)", src)
        self.assertIn("recoverHandedOffIfThis(f)", src)
        arm = src[src.index("tryPutSyncSlow"):]
        self.assertIn("restorePending != null", arm[: arm.index("mvar-put")])
        uninstall = src[src.index("uninstallColdLocked"):]
        self.assertIn("serveRestorePendingIn(c);", uninstall[: uninstall.index("Object flat")])


if __name__ == "__main__":
    unittest.main()
