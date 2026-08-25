#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 002500Z 001500Z cause-identification review."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-26T002500Z-0020-wire19-flags-fp-001500Z-cause-identification-review"
)


class Wire19FlagsFp001500ZCauseIdReviewTests(unittest.TestCase):
    def test_review_keeps_fix_forbidden(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        self.assertFalse(r["ac6"])
        self.assertFalse(r["fix_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertTrue(r["p1_closed"])
        self.assertFalse(r["p1_equals_causal_identification"])
        self.assertFalse(r["cause_claimed"])
        self.assertEqual(r["causal_isolation_status"], "unknown")
        self.assertFalse(r["wire19_fps_reproduced"])
        self.assertFalse(r["exact_argv_recovered"])
        self.assertFalse(r["goal_or_adr_exception_for_unknown_cause"])
        self.assertTrue((EV / "README.md").is_file())
        self.assertTrue((EV / "findings.json").is_file())
        self.assertTrue((EV / "SHA256SUMS").is_file())

    def test_goal_records_002500z_hold(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("002500Z", text)
        self.assertIn("fix_permitted", text)
        self.assertIn("UNKNOWN", text)


if __name__ == "__main__":
    unittest.main()
