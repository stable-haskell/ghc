#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Renamed-shape acceptance for the bounded algebraic family.

Pure-source controls (no heavy lease needed):
  python3 -B tests/e2e/test_native_algebraic_renamed_pipeline.py -v

The renamed fixture (Grove/Tip/Fork/depth) keeps the exact 1-field/2-field
tree + recursive pattern-match shape of cgrun007 with different spellings,
so the identity-generalized compiler gates must accept it. Capture,
envelope, JAR build, and execution are owed to the heavy owner (see the
fixture README and the absolute REQUEST); nothing here compiles or runs.
"""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FIXTURE_DIR = ROOT / "tests/e2e/fixtures/native-algebraic-next"
SOURCE = FIXTURE_DIR / "TreeHeightRenamed.hs"
GOLDEN = FIXTURE_DIR / "TreeHeightRenamed.stdout"

SOURCE_SHA256 = "71b29d81e68dd8b73c90014dc189486ecf011bb213c405e3333dd71546514185"
GOLDEN_SHA256 = "f0b5c2c2211c8d67ed15e75e656c7862d086e9245420892a7de62cd9ec582a06"


def _sha(data: bytes) -> str:
    import hashlib
    return hashlib.sha256(data).hexdigest()


class RenamedAlgebraicSourceControls(unittest.TestCase):
    def test_source_pinned(self) -> None:
        raw = SOURCE.read_bytes()
        self.assertEqual(_sha(raw), SOURCE_SHA256,
                         "renamed algebraic fixture source changed")

    def test_golden_matches_cgrun007_shape(self) -> None:
        raw = GOLDEN.read_bytes()
        self.assertEqual(_sha(raw), GOLDEN_SHA256,
                         "renamed golden changed (must stay byte-identical to cgrun007 '5')")
        self.assertEqual(raw, b"5\n")

    def test_renamed_spellings_present(self) -> None:
        text = SOURCE.read_text()
        for spelling in ("Grove", "Tip", "Fork", "depth", "our_grove"):
            self.assertIn(spelling, text)

    def test_old_spellings_absent(self) -> None:
        text = SOURCE.read_text()
        for spelling in ("Leaf", "Branch", "height", "Tree"):
            self.assertNotIn(spelling, text)

    def test_bounded_shape_preserved(self) -> None:
        text = SOURCE.read_text()
        # 1-field constructor arm, 2-field constructor arm, recursive match.
        self.assertIn("Tip _", text)
        self.assertIn("Fork g1 g2", text)
        self.assertIn("max (depth g1) (depth g2)", text)


if __name__ == "__main__":
    unittest.main()
