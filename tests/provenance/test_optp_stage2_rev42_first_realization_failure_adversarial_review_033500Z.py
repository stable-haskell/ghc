#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 033500Z adversarial review of Rev42 first-realization failure."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T033500Z-0020-rev42-first-realization-failure-adversarial-review"
)
FAIL = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T032000Z-0020-rev42-first-realization-standing-auth"
)


class Rev42FirstRealizationFailureAdversarialReview033500ZTests(unittest.TestCase):
    def test_review_gates_fix_not_retry(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        f = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(r["p0_count"], 1)
        self.assertEqual(r["p1_count"], 4)
        self.assertEqual(f["p0_count"], 1)
        self.assertEqual(f["p1_count"], 4)
        self.assertTrue(r["failure_accepted"])
        self.assertTrue(r["fix_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["first_realization_retry_permitted"])
        self.assertFalse(r["check_rebuild_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["ac6"])
        self.assertFalse(r["goal_complete"])
        v = r["verdict"]
        self.assertTrue(v["failure_accepted"])
        self.assertTrue(v["fix_permitted"])
        self.assertFalse(v["retry_permitted"])
        self.assertFalse(v["first_realization_retry_permitted"])
        self.assertFalse(v["check_rebuild_permitted"])
        self.assertFalse(v["wire20_permitted"])
        self.assertFalse(v["ac6"])
        self.assertFalse(v["goal_complete"])
        self.assertFalse(v["wire20_started_by_this_review"])
        self.assertFalse(v["standing_auth_first_realization_executed_by_this_review"])
        self.assertFalse(v["standing_auth_retry_executed_by_this_review"])
        p0 = [x for x in f["findings"] if x["severity"] == "P0"]
        self.assertEqual(len(p0), 1)
        self.assertTrue(all(x.get("blocks_retry") for x in p0))
        self.assertTrue(all(x.get("blocks_wire20") for x in p0))
        blocks_wire20 = [
            x for x in f["findings"] if x["id"] != "REV42-FAIL-ADV-P1-03"
        ]
        self.assertTrue(all(x.get("blocks_wire20") for x in blocks_wire20))

    def test_independent_checks_match_032000Z_failure(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        m = json.loads((FAIL / "measurements.json").read_text(encoding="utf-8"))
        checks = r["independent_checks_this_review"]
        self.assertTrue(checks["head_is_94a2248_or_descendant_with_032000Z"])
        self.assertFalse(checks["rev42_out_valid"])
        self.assertEqual(checks["rev42_out_check_validity_rc"], 1)
        self.assertTrue(checks["rev42_out_exists_on_disk"])
        self.assertTrue(checks["forensics_hsbaseconfig_present"])
        self.assertTrue(checks["forensics_shadow_marker_empty_libffi"])
        self.assertEqual(checks["032000Z_done_exit"], 1)
        self.assertTrue(checks["032000Z_no_check"])
        self.assertFalse(checks["032000Z_wire20_started"])
        self.assertTrue(checks["032000Z_launch_verification_ok"])
        self.assertEqual(r["rev42_drv"], m["rev42_drv"])
        self.assertEqual(r["rev42_out"], m["rev42_out"])
        self.assertEqual(
            r["helper_sha256"],
            "8bfec1bbdfad7630e993472b25e328809180770e846c480ea179e6f7c3604ba3",
        )
        self.assertFalse(checks["nix_build_launched"])
        self.assertFalse(checks["wire20_started"])

    def test_readme_states_key_gates(self) -> None:
        text = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("fix_permitted", text)
        self.assertIn("retry_permitted", text)
        self.assertIn("wire20_permitted", text)
        self.assertIn("**true**", text)
        self.assertIn("**false**", text)
        self.assertIn("HsBaseConfig", text)


if __name__ == "__main__":
    unittest.main()
