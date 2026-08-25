#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 084500Z Rev44 build/lib/include adversarial review."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T084500Z-0020-rev44-build-lib-include-materialize-adversarial-review"
)
REV44_SHA = (
    "a962967f282eb5de1b08289e44c5368fc3818c8d66d310171de02ceba1c7e5e9"
)


class Rev44BuildLibIncludeAdversarialReview084500ZTests(unittest.TestCase):
    def test_verdict_gates(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        v = r["verdict"]
        self.assertTrue(r["fix_accepted"])
        self.assertFalse(r["first_realization_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["check_rebuild_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["ac6"])
        self.assertTrue(v["operator_may_authorize_one_rev44_first_realization"])

    def test_helper_and_closures(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        self.assertEqual(r["helper_sha256"], REV44_SHA)
        self.assertEqual(r["p0_count"], 0)
        self.assertEqual(r["p1_count"], 2)
        ids = {c["id"] for c in r["closures"]}
        self.assertIn("REV43-FAIL-ADV-P1-01", ids)


if __name__ == "__main__":
    unittest.main()
