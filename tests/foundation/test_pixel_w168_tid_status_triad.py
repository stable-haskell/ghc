# SPDX-License-Identifier: Apache-2.0
"""Pixel W168 ThreadIdStatus triad: resumed window needs max_locals 15.

Regression
  After ``4f8e17961`` enforced JVMS 2.6.1 wide-slot bounds
  (``slot + 1 < max_locals``), ``FinishedModuleThreadIdStatusCheck``
  failed ``bank-fed int-array restore verifies`` with ``wide slot outside
  max_locals at method(hs/u/M.b0): 13``: the resumed window executes
  ``lstore 13`` (slots 13..14) in a document declaring ``max_locals 14``.
  The fixtures now declare 15 (Note [ThreadIdStatus resumed max_locals]);
  ``FinishedModuleReplay`` stays strict.

Positive (+)
  ``max_locals 15`` verifies and replays; the whole suite reports
  ``failures=0``.

Negative (-)
  ``max_locals 14`` still refuses on ``lstore 13``, and the cast/feed/index
  refusal legs refuse for their own reasons.
"""

from __future__ import annotations

import os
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
SUITE = "ghcjvm.compiler.finished.FinishedModuleThreadIdStatusCheck"
SRC = (ROOT / "jvm/compiler/test/ghcjvm/compiler/finished"
       / "FinishedModuleThreadIdStatusCheck.java")


class TidStatusTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.proc = subprocess.run(
            [str(JAVA), "-Xverify:all", "-cp", CP, SUITE],
            cwd=str(ROOT), capture_output=True, text=True, timeout=600)
        cls.out = cls.proc.stdout + cls.proc.stderr

    def test_regression_resumed_restore_verifies(self):
        self.assertEqual(self.proc.returncode, 0, self.out)
        self.assertIn("PASS bank-fed int-array restore verifies", self.out)
        self.assertIn("failures=0", self.out)

    def test_positive_max_locals_15_verifies_and_replays(self):
        self.assertIn("PASS resumed with max_locals 15 replays", self.out)

    def test_negative_max_locals_14_refuses(self):
        self.assertIn(
            "PASS resumed lstore 13 with max_locals 14 refuses", self.out)

    def test_negative_intended_refusals_still_refuse(self):
        for row in ("forged long-array cast refuses",
                    "int-array cast without the bank feed refuses",
                    "int-array cast without an indexed iaload use refuses",
                    "int-array cast from an out-of-capacity bank index "
                    "refuses",
                    "word-fed ThreadId cast refuses"):
            with self.subTest(row=row):
                self.assertIn("PASS " + row, self.out)

    def test_contract_note_present(self):
        text = SRC.read_text()
        self.assertIn("Note [ThreadIdStatus resumed max_locals]", text)
        self.assertIn('RESUMED_LOCALS = "15"', text)


if __name__ == "__main__":
    unittest.main()
