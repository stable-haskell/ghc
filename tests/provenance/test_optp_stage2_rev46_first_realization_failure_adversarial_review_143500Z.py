#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 143500Z Rev46 first-realization failure adversarial review."""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T143500Z-0020-rev46-first-realization-failure-adversarial-review"
)


class Rev46FirstRealizationFailureAdversarialReview143500ZTests(unittest.TestCase):
    def test_verdict_gates(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        self.assertTrue(r["failure_accepted"])
        self.assertTrue(r["rev46_partial_success"])
        self.assertTrue(r["fix_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertTrue(r["standing_auth_attempt_consumed"])
        self.assertFalse(r["wire20_permitted"])
        self.assertTrue(r["verdict"]["hsdirectoryconfig_production_cleared"])
        self.assertTrue(r["verdict"]["next_failure_class_isolated"])

    def test_findings_and_scope(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        findings = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(r["p0_count"], 1)
        self.assertEqual(r["p1_count"], 3)
        self.assertIn(".hs-incl", r["verdict"]["fix_permitted_scope"])
        self.assertIn("named-only", r["verdict"]["fix_permitted_scope"])
        self.assertEqual(len(findings), 4)


if __name__ == "__main__":
    unittest.main()
