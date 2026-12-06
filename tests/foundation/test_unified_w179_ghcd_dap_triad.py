# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ghcd DAP no-op stepping and scope references (w179).

Defects in ``native-hs/ghcd/GhcdDapEngine.hs``:

1. ``next`` / ``stepIn`` / ``stepOut`` on a thread with an empty stack changed
   nothing yet pushed a journal snapshot, so the epoch depth drifted and
   ``stepBack`` "restored" an identical state.
2. ``scopes`` for a frame id above 500 published a ``tid*1000+frameId``
   reference that aliases another frame's Registers range or the next
   thread's id, so ``variables`` answered the wrong data.

Fix: ``stepOutcome`` journals only a real move; ``scopes`` refuses frames
above ``maxScopedFrame`` (See Note [Slice 22 no-op steps and scope reference
range]).

Regression: the no-op step legs (session byte-identical, journal depth 0,
``stepBack`` refuses) and the over-range scopes refusal fail on the pre-fix
engine (7 legs) and pass now. Positive (+): real steps still journal once and
``stepBack`` restores; frame 500 still resolves with unambiguous references.
Negative (-): frame 501, unknown and zero frames refuse with the session
untouched.

The legs live in ``native-hs/ghcd/GhcdDapSteppingCheck.hs``, built here under
the strict warning flags. Prerequisite: pinned GHC 9.14 on ``PATH`` or
``PINNED_GHC``.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"
PINNED_GHC = os.environ.get("PINNED_GHC", "ghc")

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]
PACKAGE_FLAGS = [
    "-hide-all-packages",
    "-package", "base", "-package", "containers", "-package", "directory",
    "-package", "filepath", "-package", "time", "-package", "bytestring",
    "-package", "unix", "-package", "ghc", "-package", "ghc-boot",
]
INCLUDE_FLAGS = ["-inative-hs/ghcd", "-inative-hs/codegen", "-inative-hs/declscc"]

REGRESSION = [
    "noop-next-does-not-journal", "noop-stepin-does-not-journal",
    "noop-stepout-does-not-journal", "noop-step-session-byte-identical",
    "noop-stepback-after-noop-refuses", "neg-scopes-over-max-refused",
    "neg-scopes-over-max-names-range",
]
POSITIVE = [
    "noop-step-answers-stepped-false", "real-next-journals-once",
    "real-stepout-journals-once", "real-step-then-stepback-restores",
    "scopes-at-max-frame-resolves", "scopes-locals-ref-unambiguous",
]
NEGATIVE = [
    "neg-scopes-over-max-session-untouched",
    "neg-scopes-unknown-frame-still-refused", "neg-scopes-zero-frame-refused",
]


class UnifiedW179GhcdDapTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = shutil.which(PINNED_GHC) or PINNED_GHC
        cls.tmp = Path(tempfile.mkdtemp(prefix="w179-dap-"))
        exe = cls.tmp / "GhcdDapSteppingCheck"
        build = subprocess.run(
            [ghc, "--make", *STRICT_FLAGS, *PACKAGE_FLAGS, *INCLUDE_FLAGS,
             str(GHCD / "GhcdDapSteppingCheck.hs"),
             "-outputdir", str(cls.tmp / "obj"), "-o", str(exe)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            cwd=str(ROOT), timeout=900,
        )
        if build.returncode != 0:
            raise AssertionError(
                "w179 dap build failed:\n"
                + build.stderr.decode("utf-8", "replace")[-4000:]
            )
        run = subprocess.run(
            [str(exe)], stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            cwd=str(ROOT), timeout=300,
        )
        cls.returncode = run.returncode
        cls.output = (run.stdout + run.stderr).decode("utf-8", "replace")

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def _assert_legs(self, legs: list[str]) -> None:
        for leg in legs:
            self.assertIn(f"[PASS] {leg}\n", self.output + "\n")
            self.assertNotIn(f"[FAIL] {leg}", self.output)

    def test_regression_noop_steps_and_scope_range(self) -> None:
        self._assert_legs(REGRESSION)

    def test_positive_real_steps_and_max_frame(self) -> None:
        self._assert_legs(POSITIVE)

    def test_negative_out_of_range_refused(self) -> None:
        self._assert_legs(NEGATIVE)

    def test_no_leg_skipped_and_exit_clean(self) -> None:
        total = len(REGRESSION) + len(POSITIVE) + len(NEGATIVE)
        self.assertEqual(self.returncode, 0)
        self.assertIn(f"GhcdDapSteppingCheck: checks: {total}", self.output)
        self.assertIn("GhcdDapSteppingCheck: failures: 0", self.output)
        self.assertNotIn("[FAIL]", self.output)

    def test_engine_documents_fix(self) -> None:
        src = (GHCD / "GhcdDapEngine.hs").read_text(encoding="utf-8")
        self.assertIn(
            "Note [Slice 22 no-op steps and scope reference range]", src)


if __name__ == "__main__":
    unittest.main()
