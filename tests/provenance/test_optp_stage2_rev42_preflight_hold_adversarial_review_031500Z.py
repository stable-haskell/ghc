#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 031500Z adversarial review of Rev42 check-rebuild preflight hold."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T031500Z-0020-rev42-check-rebuild-preflight-hold-adversarial-review"
)
PREFLIGHT = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T030000Z-0020-rev42-standing-auth-check-rebuild-preflight-hold"
)


class Rev42PreflightHoldAdversarialReview031500ZTests(unittest.TestCase):
    def test_review_gates_first_realization_and_hold(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        f = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(r["p0_count"], 0)
        self.assertEqual(r["p1_count"], 1)
        self.assertEqual(f["p0_count"], 0)
        self.assertEqual(f["p1_count"], 1)
        self.assertTrue(r["hold_no_launch_accepted"])
        self.assertTrue(r["first_realization_permitted"])
        self.assertTrue(r["check_rebuild_after_first_realization_permitted"])
        self.assertTrue(r["retry_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["ac6"])
        self.assertFalse(r["goal_complete"])
        v = r["verdict"]
        self.assertTrue(v["hold_no_launch_accepted"])
        self.assertTrue(v["first_realization_permitted"])
        self.assertTrue(v["check_rebuild_after_first_realization_permitted"])
        self.assertTrue(v["retry_permitted"])
        self.assertFalse(v["wire20_permitted"])
        self.assertFalse(v["ac6"])
        self.assertFalse(v["goal_complete"])
        self.assertFalse(v["wire20_started_by_this_review"])
        self.assertFalse(v["standing_auth_first_realization_executed_by_this_review"])
        self.assertFalse(v["standing_auth_check_rebuild_executed_by_this_review"])
        self.assertFalse(any(x.get("blocks_first_realization") for x in f["findings"]))
        self.assertTrue(all(x.get("blocks_wire20") for x in f["findings"]))

    def test_independent_checks_record_invalid_rev42_out(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        p = json.loads((PREFLIGHT / "preflight.json").read_text(encoding="utf-8"))
        checks = r["independent_checks_this_review"]
        self.assertFalse(checks["rev42_out_valid"])
        self.assertEqual(checks["rev42_out_check_validity_rc"], 1)
        self.assertFalse(checks["rev42_out_exists_on_disk"])
        self.assertTrue(checks["wire18_out_valid"])
        self.assertEqual(r["rev42_drv"], p["rev42_drv"])
        self.assertEqual(r["rev42_out"], p["rev42_out"])
        self.assertEqual(
            r["helper_sha256"],
            "8bfec1bbdfad7630e993472b25e328809180770e846c480ea179e6f7c3604ba3",
        )
        self.assertTrue(checks["head_is_b9f7ea4_or_descendant_with_030000Z"])
        self.assertFalse(checks["nix_build_launched"])
        self.assertFalse(checks["wire20_started"])

    def test_readme_states_key_gates(self) -> None:
        text = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("hold_no_launch_accepted", text)
        self.assertIn("first_realization_permitted", text)
        self.assertIn("wire20_permitted", text)
        self.assertIn("**true**", text)
        self.assertIn("**false**", text)
        self.assertIn("HOLD_NO_LAUNCH", text)


if __name__ == "__main__":
    unittest.main()
