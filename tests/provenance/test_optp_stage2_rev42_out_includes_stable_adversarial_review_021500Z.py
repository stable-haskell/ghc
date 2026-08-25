#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 021500Z adversarial review of tested Rev42 fix."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T021500Z-0020-rev42-out-includes-stable-adversarial-review"
)
FIX_EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T020000Z-0020-p-det-optp-out-includes-stable"
)


class Rev42OutIncludesStableAdversarialReview021500ZTests(unittest.TestCase):
    def test_review_gates_retry_true_wire20_false(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        f = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(r["p0_count"], 0)
        self.assertEqual(r["p1_count"], 2)
        self.assertEqual(f["p0_count"], 0)
        self.assertEqual(f["p1_count"], 2)
        self.assertTrue(r["fix_accepted_for_retry_consideration"])
        self.assertTrue(r["retry_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertTrue(r["verdict"]["fix_accepted_for_retry_consideration"])
        self.assertTrue(r["verdict"]["retry_permitted"])
        self.assertFalse(r["verdict"]["wire20_permitted"])
        self.assertFalse(r["verdict"]["ac6"])
        self.assertFalse(r["verdict"]["goal_complete"])
        self.assertFalse(r["verdict"]["wire20_started_by_this_review"])
        self.assertFalse(r["verdict"]["standing_auth_retry_executed_by_this_review"])
        self.assertTrue(all(x.get("blocks_wire20") for x in f["findings"]))
        self.assertFalse(any(x.get("blocks_retry") for x in f["findings"]))
        self.assertIn("standing-auth", r["wire20_blocked_missing_prerequisite"])

    def test_review_pins_rev42_head_and_hygiene(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        c = json.loads((FIX_EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(r["base_commit"].startswith("4fffd35"))
        self.assertEqual(r["helper_revision"], 42)
        self.assertEqual(r["helper_sha256"], c["helper_sha256"])
        self.assertTrue(r["test_optp_out_stable_unmodified_vs_870c296"])
        self.assertTrue(
            (FIX_EV / "baseline-live-recipe-wired-failures-on-870c296.json").is_file()
        )

    def test_readme_states_gates(self) -> None:
        text = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("retry_permitted", text)
        self.assertIn("wire20_permitted", text)
        self.assertIn("**true**", text)
        self.assertIn("**false**", text)
        self.assertIn("Rev42", text)


if __name__ == "__main__":
    unittest.main()
