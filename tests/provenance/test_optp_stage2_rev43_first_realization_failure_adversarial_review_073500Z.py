#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 073500Z Rev43 first-realization failure adversarial review."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T073500Z-0020-rev43-first-realization-failure-adversarial-review"
)


class Rev43FirstRealizationFailureAdversarialReview073500ZTests(unittest.TestCase):
    def test_verdict_gates(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        v = r["verdict"]
        self.assertTrue(r["failure_accepted"])
        self.assertTrue(r["rev43_partial_success"])
        self.assertTrue(r["fix_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["first_realization_retry_permitted"])
        self.assertFalse(r["check_rebuild_permitted"])
        self.assertTrue(r["standing_auth_attempt_consumed"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["ac6"])
        self.assertFalse(r["goal_complete"])
        self.assertIn("build/lib/include", v["fix_permitted_scope"])

    def test_findings_counts(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        findings = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(r["p0_count"], 1)
        self.assertEqual(r["p1_count"], 3)
        self.assertEqual(len(findings), 4)
        ids = {f["id"] for f in findings}
        self.assertIn("REV43-FAIL-ADV-P1-01", ids)


if __name__ == "__main__":
    unittest.main()
