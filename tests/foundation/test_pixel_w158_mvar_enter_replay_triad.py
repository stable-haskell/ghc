# SPDX-License-Identifier: Apache-2.0
"""Pixel W158 MVar-enter replay triad: exact enter-window enforcement.

Regression
  Six ``MVar enter`` refusal legs in ``FinishedModuleReplayCheck``
  failed on clean master (``checks=285 failures=6``): a stale-0
  terminal, an unpublished payload, a publish-root mismatch, a
  staging-slot-1 store, a reloaded-register mismatch, and a
  staged-register mismatch all verified when they must refuse.  The
  cause was an over-broad exemption: every cast passing the loose
  single-reference read window (reload, cast, unwrap) skipped the
  exact 19-op enter gate, leaving the stage equality, the publish
  root, and the ``RETURN`` status unchecked (see Note [MVar enter
  attempts keep their exact window] in ``FinishedModuleReplay``).
  The gate now exempts only reads without the enter stage prefix, so
  all six refuse and the valid window still verifies.

Positive (+)
  The exact enter window still verifies (19 ops), neighbouring
  finished suites (Spine, Array, ThreadIdStatus, ModuleCodeWriter)
  and ``MultiSaveResumeCheck`` stay green with 0 failures.

Negative (-)
  Each of the six mutated shapes still refuses deterministically,
  and the neighbouring enter refusal legs (bank bounds, Fiber
  receiver, REF bank, exact descriptors, cast ordering) keep refusing.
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

ENTER_REFUSALS = (
    "MVar enter rejects a stale-0 terminal",
    "MVar enter refuses an unpublished payload",
    "MVar enter refuses a publish-root mismatch",
    "MVar enter refuses staging slot 1",
    "MVar enter reloads its staged register",
    "MVar enter stages its reloaded register",
)


def run_java(main_class, *args):
    proc = subprocess.run(
        [str(JAVA), "-Xverify:all", "-cp", CP, main_class, *args],
        cwd=str(ROOT), capture_output=True, text=True, timeout=600)
    return proc


class MVarEnterReplayTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        missing = [str(BUILD / part)
                   for part in ("rts", "compiler", "compiler-test")
                   if not (BUILD / part).is_dir()]
        if missing or not JAVA.is_file():
            raise unittest.SkipTest(
                "missing build inputs (run $MAKE rts-build-fast "
                f"compiler-build-fast compiler-test-build-fast): {missing}")

    def test_regression_six_enter_refusals_pass(self):
        """The six previously-failing enter legs now refuse."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(
            proc.returncode, 0,
            "FinishedModuleReplayCheck failed:\n" + proc.stdout + proc.stderr)
        self.assertIn("failures=0", proc.stdout + proc.stderr)
        for row in ENTER_REFUSALS:
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)

    def test_positive_valid_window_and_neighbours_green(self):
        """The exact window verifies and neighbouring suites stay green."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for row in ("MVar enter full window verifies",
                    "MVar enter spans 19 ops",
                    "MVar allocation verifies",
                    "MVar put transfer verifies",
                    "MVar take transfer verifies",
                    "fork spawn verifies"):
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)
        for main in ("ghcjvm.compiler.finished.MultiSaveResumeCheck",
                     "ghcjvm.compiler.finished.FinishedModuleSpineCheck",
                     "ghcjvm.compiler.finished.FinishedModuleArrayCheck",
                     "ghcjvm.compiler.finished"
                     ".FinishedModuleThreadIdStatusCheck"):
            with self.subTest(suite=main):
                proc = run_java(main)
                self.assertEqual(
                    proc.returncode, 0,
                    f"{main} failed:\n" + proc.stdout + proc.stderr)
                self.assertIn("failures=0", proc.stdout + proc.stderr)

    def test_negative_enter_neighbours_still_refuse(self):
        """Neighbouring enter refusal legs keep failing closed."""
        proc = run_java("ghcjvm.compiler.finished.FinishedModuleReplayCheck")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for row in ("MVar enter refuses bank 64",
                    "MVar enter needs the Fiber receiver",
                    "MVar enter needs a bounded payload store",
                    "MVar enter needs the exact r0 descriptor",
                    "MVar enter needs the REF bank",
                    "R1 field read needs its cast first",
                    "putfield to R1.r0 refuses",
                    "MVar allocation needs its dup",
                    "MVar.read stays refused",
                    "MVar.tryPut stays refused"):
            with self.subTest(row=row):
                self.assertIn("PASS " + row, proc.stdout)

    def test_negative_contract_pins_present(self):
        """The narrowed exemption keeps its fail-closed pins in source."""
        replay = (ROOT / "jvm/compiler/src/ghcjvm/compiler/finished"
                  / "FinishedModuleReplay.java").read_text()
        self.assertIn("Note [MVar enter attempts keep their exact window]",
                      replay)
        self.assertIn("hasMVarEnterStagePrefix", replay)
        self.assertIn("r1ReadCastPositions", replay)
        self.assertIn("stageIx.value() != reloadIx.value()", replay)
        self.assertIn("root.slot() != stored.slot()", replay)
        self.assertIn("status.value() != 2", replay)


if __name__ == "__main__":
    sys.exit(unittest.main())
