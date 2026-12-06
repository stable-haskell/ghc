# SPDX-License-Identifier: Apache-2.0
"""Pixel W166 finished-module writer triad: local frame overlap + wide lanes.

Regression
  Four new ``FinishedModuleReplayCheck`` legs failed on the pre-fix
  ``FinishedModuleReplay`` (``checks=303 failures=4`` with the source
  fix stashed): the four frame-overlap probes (narrow access on either
  half of an in-bounds wide slot, neighbouring wide stores sharing a
  half) verified when they must refuse.  Each access is individually
  inside ``max_locals`` (the ``checkSlot``/``checkWideSlot`` bounds both
  pass), yet the combined frame is inconsistent: a narrow access reads
  or clobbers half a word and neighbouring wide windows share a slot,
  so only the HotSpot verifier -- at link time (JVMS 4.10) -- would
  reject it.  The fix adds ``checkLocalFrameOverlap`` (see Note [Wide
  locals occupy two slots] in ``FinishedModuleReplay``), so every
  overlap shape fails closed at verify before the Class-File API or the
  verifier ever sees it.  The four decode-level sibling spellings
  already refused before the fix, and the four constructed-op legs pin
  the new explicit verify-level ``dload``/``dstore``/``fload``/
  ``fstore`` gate (previously covered only by the generic unknown-lane
  refusal).

Positive (+)
  Same-start wide pairs (the normal ``lstore 2``/``lload 2``
  spill/reload shape) still verify, disjoint wide and narrow slots
  still verify, same narrow slot reuse still verifies, the penultimate
  wide slot and narrow top local from W164 still verify, and the
  neighbouring finished suites stay green with 0 failures
  (``FinishedModuleReplayCheck`` 303, ``MultiSaveResumeCheck`` 25,
  ``ModuleCodeWriterCheck`` 373).  ``ModuleCodeWriter`` emits no wide
  locals of its own (fixed narrow ``aload``/``iload`` slots outside
  replay) and replays every method through the same verify gate, so the
  writer audit is clean with no writer-side change.

Negative (-)
  All four overlap shapes refuse deterministically, all four sibling
  double/float lanes refuse at decode and at verify, and the
  neighbouring slot/contract refusal legs (narrow overflow, small
  ``max_locals``, undefined branches, duplicate labels, the two pinned
  nested-force window messages) keep refusing with unchanged messages.
  Operand-stack depth stays the producer's job per the documented
  replay contract (the ``ifeq``/``iflt`` branch probe is intentionally
  stack-empty at its edges), so no stack gate was added.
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

OVERLAP_REFUSALS = (
    "narrow iload on the low half of a wide slot refuses",
    "narrow iload on the high half of a wide slot refuses",
    "narrow astore on the high half of a wide slot refuses",
    "neighbouring wide stores sharing a half refuse",
)

OVERLAP_ACCEPTS = (
    "disjoint wide and narrow slots verify",
    "same narrow slot reuse verifies",
)

WIDE_LANES = (
    "unknown dload spelling refuses",
    "unknown dstore spelling refuses",
    "unknown fload spelling refuses",
    "unknown fstore spelling refuses",
    "constructed dload refuses at verify",
    "constructed fload refuses at verify",
    "constructed dstore refuses at verify",
    "constructed fstore refuses at verify",
)

NEIGHBOUR_REFUSALS = (
    "wide lstore at max_locals-1 refuses",
    "wide lload at max_locals-1 refuses",
    "slot outside max_locals refuses",
    "nested force capture scratch cannot alias the live long slot",
    "nested force applyWord reloads the unboxed word slot",
)


def run_java(main_class, *args):
    proc = subprocess.run(
        [str(JAVA), "-Xverify:all", "-cp", CP, main_class, *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    return proc


class FinishedWriterFrameTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [str(BUILD / part)
                   for part in ("rts", "compiler", "compiler-test")
                   if not (BUILD / part).is_dir()]
        if missing or not JAVA.is_file():
            raise unittest.SkipTest(
                "missing build inputs (run $MAKE rts-build-fast "
                f"compiler-build-fast compiler-test-build-fast): {missing}")

    def test_regression_overlap_and_wide_lanes_refuse(self):
        """The pre-fix-accepted sibling shapes now refuse at verify."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(
            proc.returncode, 0,
            "FinishedModuleReplayCheck failed:\n" + proc.stdout + proc.stderr)
        # The check count only grows as legs are added (304 after the
        # Pap.ofN leg); the 303 floor keeps every W166 leg required.
        summary = re.search(r"checks=(\d+) failures=0",
                            proc.stdout + proc.stderr)
        self.assertIsNotNone(summary, "no 'checks=N failures=0' summary")
        self.assertGreaterEqual(int(summary.group(1)), 303)
        for row in OVERLAP_REFUSALS + WIDE_LANES:
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)

    def test_positive_disjoint_and_neighbours_green(self):
        """Disjoint/reuse shapes verify and neighbouring suites stay green."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for row in OVERLAP_ACCEPTS + (
                "wide lstore at max_locals-2 verifies",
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

    def test_negative_neighbours_still_refuse(self):
        """Neighbouring slot/contract refusal legs keep failing closed."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for row in NEIGHBOUR_REFUSALS:
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)

    def test_negative_gate_pins_present(self):
        """The frame-overlap gate keeps its fail-closed pins in source."""
        replay = (ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
                  / "FinishedModuleReplay.java").read_text()
        self.assertIn("Note [Wide locals occupy two slots]", replay)
        self.assertIn("checkLocalFrameOverlap", replay)
        self.assertIn("local frame overlap at", replay)
        self.assertIn("double/float load is not admitted", replay)
        self.assertIn("double/float store is not admitted", replay)
        writer = (ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
                  / "ModuleCodeWriter.java").read_text()
        self.assertNotIn("dload", writer)
        self.assertNotIn("dstore", writer)


if __name__ == "__main__":
    sys.exit(unittest.main())
