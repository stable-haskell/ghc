#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 012500Z 011500Z LBI-capture sufficiency review."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-26T012500Z-0020-wire19-flags-fp-011500Z-lbi-capture-sufficiency-review"
)


class Wire19LbiCaptureSufficiency012500ZTests(unittest.TestCase):
    def test_review_keeps_fix_forbidden(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        self.assertFalse(r["ac6"])
        self.assertFalse(r["fix_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["cause_claimed"])
        self.assertEqual(r["causal_isolation_status"], "unknown")
        self.assertFalse(r.get("wire19_fps_reproduced", True))
        self.assertTrue((EV / "README.md").is_file())
        self.assertTrue((EV / "findings.json").is_file())
        self.assertTrue((EV / "SHA256SUMS").is_file())

    def test_goal_records_012500z(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("012500Z", text)
        self.assertIn("UNKNOWN", text)


if __name__ == "__main__":
    unittest.main()
