#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: W303 System.Timeout/T8343, threadDelay, forkOn.

Regression (failing-first): forkOn used signed floorMod, but native
scheduleThreadOn reduces the StgWord cpu unsigned (% enabled_capabilities),
so negative caps landed on the wrong capability (ForkOpsCheck
unsigned-cap-0). The REAL TimerService queue ordered by the ceiled-ms
projection first, stranding an early-nanos handle behind a later-nanos
head across a truncated-ms boundary (fireDue/hasDueFast probe only the
head: up to ~1ms late). A settled-but-listed TimeoutEntry still bound
nextDeadlineNanos, so the ingress could spin on a dead past deadline.

Positive (+): T8343 nested shape (outer timeout over inner timeout on a
blocked takeMVar resolves Just Nothing, queue clean after the outer
deadline passes), REAL delay# never-early then fires, VIRTUAL 500us
ceilings to 1ms, plain fork inherits cap/mask, dead entries pruned.
Negative (-): null/foreign/schedulerless fork refusals, null/schedulerless
delay# fail-closed, negative timeout falls back, cancel-after-fire false.
"""
from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
CLS = ROOT / ".build" / "jvm" / "rts"
CHECK = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "TimerForkW303Check.java"


class W303Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (CLS / "ghcjvm/rts/TimeoutOps.class").is_file():
            raise unittest.SkipTest("run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        work = Path(cls._tmp.name)
        cls.dir = cached_javac([CHECK], classpath=[CLS], cache_root=work / "cache")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _out(self) -> str:
        java = shutil.which("java")
        self.assertIsNotNone(java, "java not on PATH")
        r = subprocess.run(
            [java, "--enable-native-access=ALL-UNNAMED", "-cp",
             f"{self.dir}:{CLS}", "ghcjvm.rts.TimerForkW303Check"],
            capture_output=True, text=True, timeout=180)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("W303-OK", r.stdout)
        return r.stdout

    def _need(self, *names: str) -> None:
        out = self._out()
        for n in names:
            self.assertIn(f"PASS {n} ", out, n)
            self.assertNotIn(f"FAIL {n} ", out, n)

    def test_regression(self):
        self._need("forkon-unsigned-table", "real-queue-nanos-first",
                   "dead-entry-min-reset")

    def test_positive(self):
        self._need("nested-inner-just-nothing", "nested-outer-queue-clean",
                   "delay-real-never-early", "delay-real-fires-after-deadline",
                   "delay-virtual-ceiling-500us", "forkon-plain-inherits",
                   "dead-entry-pruned-on-fire")

    def test_negative(self):
        self._need("fork-null-parent-refused", "fork-foreign-refused",
                   "fork-schedulerless-refused", "delay-null-fiber-refused",
                   "delay-schedulerless-faults", "timeout-negative-fallback",
                   "timer-cancel-after-fire-false")

    def test_source_pins(self):
        fork = (RTS / "ForkOps.java").read_text(encoding="utf-8")
        self.assertIn("remainderUnsigned", fork)
        self.assertNotIn("Math.floorMod", fork)
        timer = (RTS / "TimerService.java").read_text(encoding="utf-8")
        self.assertIn("Note [REAL queue order is the nano deadline]", timer)
        timeout = (RTS / "TimeoutOps.java").read_text(encoding="utf-8")
        self.assertIn("Dead entries never bound the minimum", timeout)


if __name__ == "__main__":
    unittest.main()
