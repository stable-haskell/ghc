#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 015500Z adversarial review of 014500Z cause ID."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
PROGRESS = ROOT / "docs/progress/index.html"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-26T015500Z-0020-wire19-flags-fp-014500Z-cause-identification-review"
)


class Wire19014500ZCauseIdReview015500ZTests(unittest.TestCase):
    def test_review_keeps_fix_design_blocks_retry(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        f = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(f["p0_count"], 0)
        self.assertEqual(f["p1_count"], 2)
        self.assertIn("fix_permitted=true", f["verdict_summary"])
        self.assertIn("retry", f["verdict_summary"].lower())
        self.assertFalse(any(x.get("blocks_fix_design") for x in f["findings"]))
        self.assertTrue(any(x.get("blocks_retry") for x in f["findings"]))
        self.assertTrue(all(x.get("blocks_wire20") for x in f["findings"]))
        self.assertEqual(r["base_commit"][:7], "cee3899")

    def test_goal_and_progress_record_015500z(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        prog = PROGRESS.read_text(encoding="utf-8")
        self.assertIn("015500Z", goal)
        self.assertIn("015500Z", prog)
        self.assertIn("fix_permitted", goal)


if __name__ == "__main__":
    unittest.main()
