# SPDX-License-Identifier: Apache-2.0
"""Pixel W164 finished-module replay triad: wide locals occupy two slots.

Regression
  Two new ``FinishedModuleReplayCheck`` legs failed on the pre-fix
  ``FinishedModuleReplay`` (``checks=289 failures=2`` with the source
  fix stashed): a standalone ``lstore``/``lload`` at
  ``max_locals - 1`` verified when it must refuse.  The generic
  ``checkSlot`` bound (``slot < max_locals``) admits the top local,
  but ``lload``/``lstore`` move a 64-bit word across TWO JVM local
  slots (JVMS 2.6.1), so the second half overflows the frame and only
  the HotSpot verifier -- at link time -- would reject it.  The scoped
  unboxed windows already pinned ``slot < max_locals - 1`` (e.g.
  ``isObserveWindow``); the generic gate now lifts the same invariant
  via ``checkWideSlot`` (see Note [Wide locals occupy two slots] in
  ``FinishedModuleReplay``), so both top-slot shapes refuse at verify
  before the Class-File API or the verifier ever sees them.

Positive (+)
  The penultimate wide slot still verifies, the narrow top local
  still verifies (the bound is wide-only, not a general off-by-one),
  and the neighbouring finished suites stay green with 0 failures
  (``FinishedModuleReplayCheck`` 289, ``MultiSaveResumeCheck`` 25,
  ``ModuleCodeWriterCheck`` 373).

Negative (-)
  Both top-slot wide shapes refuse deterministically, and the
  neighbouring slot/contract refusal legs (narrow overflow, small
  ``max_locals``, undefined branches, duplicate labels) keep refusing.
"""

from __future__ import annotations

import os
import re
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

WIDE_ROWS = (
    "wide lstore at max_locals-2 verifies",
    "wide lstore at max_locals-1 refuses",
    "wide lload at max_locals-1 refuses",
    "narrow astore at max_locals-1 verifies",
)

NEIGHBOUR_REFUSALS = (
    "slot outside max_locals refuses",
    "small max_locals refuses",
    "undefined goto refuses",
    "undefined ifne refuses",
    "duplicate label refuses",
)


def run_java(main_class, *args):
    proc = subprocess.run(
        [str(JAVA), "-Xverify:all", "-cp", CP, main_class, *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    return proc


class FinishedReplayWideSlotTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [str(BUILD / part)
                   for part in ("rts", "compiler", "compiler-test")
                   if not (BUILD / part).is_dir()]
        if missing or not JAVA.is_file():
            raise unittest.SkipTest(
                "missing build inputs (run $MAKE rts-build-fast "
                f"compiler-build-fast compiler-test-build-fast): {missing}")

    def test_regression_wide_top_slot_refuses(self):
        """The two pre-fix-accepted top-slot wide shapes now refuse."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(
            proc.returncode, 0,
            "FinishedModuleReplayCheck failed:\n" + proc.stdout + proc.stderr)
        m = re.search(r"checks=(\d+)\s+failures=0", proc.stdout + proc.stderr)
        self.assertIsNotNone(m, proc.stdout + proc.stderr)
        self.assertGreaterEqual(int(m.group(1)), 289)
        for row in WIDE_ROWS:
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)

    def test_positive_boundary_and_neighbours_green(self):
        """Boundary slots verify and neighbouring suites stay green."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for row in ("wide lstore at max_locals-2 verifies",
                    "narrow astore at max_locals-1 verifies",
                    "entry/resume pair verifies"):
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)
        for main, needle in (
                ("ghcjvm.compiler.finished.MultiSaveResumeCheck",
                 "checks=25 failures=0"),
                ("ghcjvm.compiler.finished.ModuleCodeWriterCheck",
                 "373 checks passed")):
            with self.subTest(suite=main):
                proc = run_java(main)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{main} failed:\n" + proc.stdout + proc.stderr)
                self.assertIn(needle, proc.stdout + proc.stderr)

    def test_negative_slot_neighbours_still_refuse(self):
        """Neighbouring slot/contract refusal legs keep failing closed."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for row in NEIGHBOUR_REFUSALS:
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)

    def test_negative_wide_gate_pins_present(self):
        """The wide-slot gate keeps its fail-closed pins in source."""
        replay = (ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
                  / "FinishedModuleReplay.java").read_text()
        self.assertIn("Note [Wide locals occupy two slots]", replay)
        self.assertIn("checkWideSlot", replay)
        self.assertIn("slot + 1 >= maxLocals", replay)


if __name__ == "__main__":
    sys.exit(unittest.main())
