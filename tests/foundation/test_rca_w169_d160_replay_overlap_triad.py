# SPDX-License-Identifier: Apache-2.0
"""RCA w169 D-160 replay-overlap triad.

Regression
  ``DefectsFinishedWaveCheck`` used ``ofWord1Ref1Window(3, 4, 5)``: the
  window's ``lload(4)`` spans slots 4 and 5, so ``astore(5)`` split the
  wide slot and ``checkLocalFrameOverlap`` (89a66dc30) refused it.  The
  "distinct local verifies" leg now uses result slot 6.  See Note [D-160
  distinct result slot] in ``DefectsFinishedWaveCheck``.

Positive (+)
  ``ofWord1Ref1Window(3, 4, 6)`` verifies; the whole check is green.

Negative (-)
  ``ofWord1Ref1Window(3, 4, 5)`` refuses with "splits wide slot".
"""

from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME", "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVA = JAVA_HOME / "bin" / "java"
CP = os.pathsep.join(
    str(BUILD / part) for part in ("rts", "compiler", "compiler-test"))
SRC = ROOT / "jvm/compiler/test/ghcjvm/compiler/DefectsFinishedWaveCheck.java"


class D160ReplayOverlapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [str(BUILD / p) for p in ("rts", "compiler", "compiler-test")
                   if not (BUILD / p).is_dir()]
        if missing or not JAVA.is_file():
            raise unittest.SkipTest(f"missing build inputs: {missing}")
        proc = subprocess.run(
            [str(JAVA), "-Xverify:all", "-cp", CP,
             "ghcjvm.compiler.DefectsFinishedWaveCheck"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        cls.proc = proc
        cls.out = proc.stdout + proc.stderr

    def test_regression_check_green(self):
        self.assertEqual(self.proc.returncode, 0, self.out)
        self.assertRegex(self.out, r"checks=\d+\s+failures=0")

    def test_positive_distinct_slot_verifies(self):
        self.assertIn(
            "PASS D-160 ofWord1Ref1 stage on a distinct local verifies", self.out)
        self.assertIn("ofWord1Ref1Window(3, 4, 6)", SRC.read_text())

    def test_negative_aliased_slot_refuses(self):
        self.assertIn(
            "PASS D-160 ofWord1Ref1 result aliasing wide lload high half refuses",
            self.out)
        self.assertNotRegex(self.out, r"refusal misses")

    def test_source_has_note(self):
        self.assertIn("Note [D-160 distinct result slot]", SRC.read_text())


if __name__ == "__main__":
    unittest.main()
