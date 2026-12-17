# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w311-08): RTS PromptTag/ContinuationOps/BcoOps/RaiseOps.

Regression: short/unmounted register banks (scheduled fibers: r.length==0)
escaped as raw ArrayIndexOutOfBoundsException from BcoOps.newBCO/mkApUpd0,
Ap0.run, ContinuationOps.control0 (after detach had already popped the
captured slice), resume, and Enter stages 0-3; applyHandler pushed a void
apply frame before validating the handler; BcoOps.newBCO reported bitmap
faults ahead of instrs/literals/arity faults, contrary to
Bco.dialectRefusal gate order. Fix: per-entry/per-stage bank guards fault
closed with zero stack mutation before publish/restore/detach, handler
validation precedes reserve+push, and the dialect shape gate runs before
bitmap decoding. Positive legs pin PromptTag identity, right/wrong-tag
control0 (missing-prompt GHC raise vs capture), clean BCO admission, and
RaiseOps mask/cache preservation; negative legs pin null-tag/bad-mask
FAULT (never the raise), null-payload raise refusal, and bad-label faults.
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
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PromptBcoW311Check.java"

POSITIVE = ("pos-tag-distinct", "pos-prompt", "pos-wrongtag-raises", "pos-righttag",
            "pos-bco-clean", "pos-raise", "pos-continue-resume")
REGRESSION = ("reg-missing-prompt", "reg-bco-shortbank", "reg-mkap-shortbank",
              "reg-ap0-shortbank", "reg-control0-shortbank", "reg-enter3-shortbank",
              "reg-enter2-shortbank", "reg-enter1-shortbank", "pos-enter-badlabel",
              "reg-bco-gateorder-instrs", "reg-bco-gateorder-arity",
              "reg-bco-gateorder-lits")
NEGATIVE = ("neg-nulltag-fault", "neg-badmask-fault", "neg-prompt-nulltag",
            "neg-prompt-badaction", "neg-handler-null-nostack",
            "neg-handler-string-nostack", "neg-bco-bitmap-only",
            "neg-raise-nullpayload", "neg-raise-nullfiber",
            "neg-continue-resume-label")


def _run_probe(check_dir: Path) -> subprocess.CompletedProcess:
    java = shutil.which("java") or (
        "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java")
    env = dict(os.environ)
    env.pop("GHCRTS", None)
    env.pop("JAVA_TOOL_OPTIONS", None)
    return subprocess.run(
        [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
         "-cp", f"{check_dir}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.PromptBcoW311Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=300, env=env)


class W311RtsPromptBcoTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "BcoOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.check_dir = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES],
            cache_root=Path(cls._tmp.name) / "cache")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _probe(self) -> subprocess.CompletedProcess:
        p = _run_probe(Path(self.check_dir))
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("w311-prompt-bco PASS", p.stdout)
        self.assertNotIn("FAIL ", p.stdout)
        return p

    def test_positive_and_regression(self):
        p = self._probe()
        for leg in POSITIVE + REGRESSION:
            self.assertIn(f"ok {leg}", p.stdout)

    def test_negative_fail_closed(self):
        p = self._probe()
        for leg in NEGATIVE:
            self.assertIn(f"ok {leg}", p.stdout)


if __name__ == "__main__":
    unittest.main()
