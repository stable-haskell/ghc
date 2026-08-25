#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 235500Z flags-fp isolation-sufficiency review."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-25T235500Z-0020-wire19-flags-fp-causal-isolation-sufficiency-review"
)


class Wire19FlagsFpIsolationSufficiency235500ZTests(unittest.TestCase):
    def test_review_keeps_fix_forbidden(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        self.assertFalse(r["ac6"])
        self.assertFalse(r["fix_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertTrue(r["census_done"])
        self.assertTrue(r["algorithm_traced"])
        self.assertFalse(r["cause_claimed"])
        self.assertEqual(r["causal_isolation_status"], "unknown")
        self.assertFalse(r["goal_or_adr_exception_for_unknown_cause"])
        self.assertTrue((EV / "README.md").is_file())
        self.assertTrue((EV / "findings.json").is_file())
        self.assertTrue((EV / "SHA256SUMS").is_file())

    def test_p0_finding_present(self) -> None:
        f = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(f["p0_count"], 1)
        ids = {x["id"] for x in f["findings"]}
        self.assertIn("W19-ISO-ADV-P0-01", ids)

    def test_goal_records_235500z_hold(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("235500Z", text)
        self.assertIn("fix_permitted` false", text)
        self.assertIn("UNKNOWN", text)


if __name__ == "__main__":
    unittest.main()
