#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 163500Z Rev47 first-realization success adversarial review."""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T163500Z-0020-rev47-first-realization-success-adversarial-review"
)


class Rev47FirstRealizationSuccessAdversarialReview163500ZTests(unittest.TestCase):
    def test_verdict_gates(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(r["success_accepted"])
        self.assertTrue(r["first_realization_succeeded"])
        self.assertTrue(r["check_rebuild_permitted"])
        self.assertFalse(r["check_rebuild_is_wire20"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["ac6"])
        self.assertFalse(r["goal_complete"])
        self.assertEqual(r["p0_count"], 0)
        self.assertEqual(c["next_permitted_action"],
                         "operator_authorized_supervised_rev47_same_drv_check_rebuild_only")

    def test_compare_protocol_and_findings(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        findings = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        proto = r["verdict"]["compare_protocol"]
        self.assertIn("rrrvffhf", proto["baseline_out"])
        self.assertIn("wire-19", proto["wire19_precedent"])
        self.assertEqual(len(findings["findings"]), 3)
        self.assertTrue(r["verdict"]["primop_hs_incl_production_cleared"])


if __name__ == "__main__":
    unittest.main()
