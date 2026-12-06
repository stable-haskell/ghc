# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for pixel
``codeGen/should_run:cgrun056 [temurin-jar/opt]`` (w168-slot-10 RCA).

Defect: derived ``Eq`` on cgrun056's 9-constructor newtype emits nested
``dataToTagLarge#`` scrutinees. ``countTagScruts`` only counts
``tagToEnum#``, so the REF case lane admitted the body and the
finished-method gate failed with ``collection method bindings are not
distinct full identities``. Fix: ``ModuleRefCaseLower`` declines bodies
with more than one tag-read scrutinee when one is ``dataToTagLarge#``
(Note [Decline multi-dataToTag in REF case]).

Scope: the nested ``dataToTagSmall#`` derived-Eq pair stays admitted
because ``ModuleRefCaseLowerCheck`` ("tag worker is supported", owned by
another slice) pins it; the check binary is run here as the ``+`` leg.
The live cgrun056 jar run stays with the pixel campaign.
"""

from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "native-hs" / "plan" / "ModuleRefCaseLower.hs"
REFCASE_BIN = ROOT / ".build" / "native-cli" / "bin" / "ref-case-check"
NOTE = "Note [Decline multi-dataToTag in REF case]"
DECLINE = "REF dataToTagLarge scrutinee needs its unique suspend"


def source() -> str:
    return SRC.read_text(encoding="utf-8")


class RegressionTests(unittest.TestCase):
    def test_validate_source_declines_multi_large(self) -> None:
        text = source()
        self.assertIn("multiLargeDataToTag body", text)
        self.assertIn(f'"{DECLINE}', text)

    def test_large_operator_is_the_trigger(self) -> None:
        text = source()
        self.assertIn('"dataToTagLarge#" `elem` ops', text)
        self.assertIn("length ops > 1", text)

    def test_note_and_reference(self) -> None:
        text = source()
        self.assertIn(NOTE, text)
        self.assertIn("See Note [Decline multi-dataToTag in REF case]", text)


class PositiveTests(unittest.TestCase):
    def test_single_and_small_pair_stay_admitted(self) -> None:
        """The decline keys on Large only: tagToEnum# counting is untouched."""
        text = source()
        self.assertIn("countTagScruts body <= 1", text)
        self.assertIn("countTagTerminals body <= 1", text)
        self.assertNotIn('"dataToTagSmall#" `elem` ops', text)

    def test_ref_case_check_passes(self) -> None:
        if not (REFCASE_BIN.is_file() and os.access(REFCASE_BIN, os.X_OK)):
            self.skipTest("ref-case-check not built here")
        proc = subprocess.run([str(REFCASE_BIN)], cwd=str(ROOT), text=True,
                              stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                              stdin=subprocess.DEVNULL, timeout=600)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:])


class NegativeTests(unittest.TestCase):
    def test_decline_is_fail_closed_left(self) -> None:
        text = source()
        idx = text.index("(not (multiLargeDataToTag body))")
        self.assertIn("Left", text[idx:idx + 200])

    def test_decline_does_not_weaken_existing_refusals(self) -> None:
        text = source()
        for marker in ("REF tagToEnum terminal needs its unique method tail",
                       "REF tagToEnum scrutinee needs its unique dispatch"):
            self.assertIn(marker, text)


if __name__ == "__main__":
    unittest.main()
