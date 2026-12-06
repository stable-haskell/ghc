# SPDX-License-Identifier: Apache-2.0
"""Pixel W147 envelope-resume triad: nested/worker case-resume placement.

Regression
  Valid cgrun006-style strict/join/worker ``$wgo`` case-resume shapes
  (a two-save nested resume plus a zero-result one-save resume, exactly
  the producer idiom) used to fail the module-envelope gates
  (``REF case resume geometry disagrees`` /
  ``saved REF resume has the wrong pop/info count``).  The gates now
  admit the multi-save contract (see Note [Multi-save nested case
  resumes] in ``ModuleCodeWriter`` and ``FinishedModuleReplay``) and
  the synthetic group builds to HotSpot-verified bytecode.

Positive (+)
  The multi-save group builds, verifies, defines, and preserves the
  runtime Info banks; the neighbouring finished suites
  (FinishedModuleSpineCheck, FinishedModuleArrayCheck,
  DefectsFinishedWaveCheck) stay green. (FinishedModuleReplayCheck
  carries six pre-existing MVar-enter failures on clean master and
  is covered elsewhere.)

Negative (-)
  Malformed placements still refuse deterministically: duplicate or
  gapped resume labels, saved/incoming count overflow, formal/incoming
  mismatch, word-bank mixing, role flips, shared locals, payload gaps,
  missing republishes, and saved-vs-emitted count mismatches.
"""

from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
JAVA_HOME = Path(os.environ.get(
    "JAVA_HOME", "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3"))
JAVA = JAVA_HOME / "bin" / "java"
CP = os.pathsep.join(
    str(BUILD / part) for part in ("rts", "compiler", "compiler-test"))


def run_java(main_class, *args):
    proc = subprocess.run(
        [str(JAVA), "-Xverify:all", "-cp", CP, main_class, *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    return proc


class EnvelopeResumeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [str(BUILD / part)
                   for part in ("rts", "compiler", "compiler-test")
                   if not (BUILD / part).is_dir()]
        if missing or not JAVA.is_file():
            raise unittest.SkipTest(
                "missing build inputs (run $MAKE rts-build-fast "
                f"compiler-build-fast compiler-test-build-fast): {missing}")

    def test_regression_multi_save_group_builds_and_verifies(self):
        """Valid nested/worker resumes compile to verified bytecode."""
        proc = run_java("ghcjvm.compiler.finished.MultiSaveResumeCheck")
        self.assertEqual(
            proc.returncode, 0,
            "MultiSaveResumeCheck failed:\n" + proc.stdout + proc.stderr)
        self.assertIn("multi-save group class parses", proc.stdout)
        self.assertIn("multi-save group defines and links", proc.stdout)
        self.assertIn("two-save resume keeps two saved REFs", proc.stdout)
        self.assertIn(
            "zero-result resume keeps one saved REF", proc.stdout)

    def test_positive_finished_suites_stay_green(self):
        """Neighbouring envelope lanes still pass unmodified."""
        # FinishedModuleReplayCheck is intentionally absent: it carries
        # six pre-existing MVar-enter failures on clean master
        # (verified without this slice's changes), owned elsewhere.
        for main in ("ghcjvm.compiler.finished.FinishedModuleSpineCheck",
                     "ghcjvm.compiler.finished.FinishedModuleArrayCheck",
                     "ghcjvm.compiler.DefectsFinishedWaveCheck"):
            with self.subTest(suite=main):
                proc = run_java(main)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{main} failed:\n" + proc.stdout + proc.stderr)
                self.assertIn("failures=0", proc.stdout + proc.stderr)

    def test_negative_malformed_placements_refuse(self):
        """Malformed resume placements still fail closed."""
        proc = run_java("ghcjvm.compiler.finished.MultiSaveResumeCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for row in ("duplicate resume label refuses",
                    "gapped resume label refuses",
                    "saved count overflow refuses",
                    "incoming count overflow refuses",
                    "formal/incoming mismatch refuses",
                    "incoming word bank refuses",
                    "saved word bank refuses",
                    "function resume role refuses",
                    "shared saved local refuses",
                    "payload gap refuses",
                    "missing republish refuses",
                    "saved/emitted count mismatch refuses",
                    "saved overflow method-gate refuses",
                    "incoming overflow method-gate refuses",
                    "formal mismatch method-gate refuses",
                    "saved word bank method-gate refuses",
                    "function role method-gate refuses"):
            with self.subTest(row=row):
                self.assertIn("ok " + row, proc.stdout)

    def test_negative_contract_pins_present(self):
        """The widened gates keep their fail-closed pins in source."""
        writer = (ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
                  / "ModuleCodeWriter.java").read_text()
        replay = (ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
                  / "FinishedModuleReplay.java").read_text()
        self.assertIn("Note [Multi-save nested case resumes]", writer)
        self.assertIn("Note [Multi-save nested case resumes]", replay)
        self.assertIn("incomingR() > 63", writer)
        self.assertIn("savedR() > 63", writer)
        self.assertIn("checkMultiSavedRefPops", replay)


if __name__ == "__main__":
    sys.exit(unittest.main())
