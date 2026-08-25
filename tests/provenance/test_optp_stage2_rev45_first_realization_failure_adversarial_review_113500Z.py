#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 113500Z Rev45 first-realization failure adversarial review."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T113500Z-0020-rev45-first-realization-failure-adversarial-review"
)


class Rev45FirstRealizationFailureAdversarialReview113500ZTests(unittest.TestCase):
    def test_verdict_gates(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        self.assertTrue(r["failure_accepted"])
        self.assertTrue(r["rev45_partial_success"])
        self.assertTrue(r["fix_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertTrue(r["standing_auth_attempt_consumed"])
        self.assertFalse(r["wire20_permitted"])
        self.assertTrue(r["verdict"]["hstime_hscpp_and_c_compiler_production_cleared"])
        self.assertTrue(r["verdict"]["next_failure_class_isolated"])

    def test_findings_and_scope(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        findings = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(r["p0_count"], 1)
        self.assertEqual(r["p1_count"], 3)
        self.assertIn("build/ root", r["verdict"]["fix_permitted_scope"])


if __name__ == "__main__":
    unittest.main()
