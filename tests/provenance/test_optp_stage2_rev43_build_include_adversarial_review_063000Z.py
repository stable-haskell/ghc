#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""063000Z adversarial review of Rev43 build/include materialization."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T063000Z-0020-rev43-build-include-materialize-adversarial-review"
)
REV43_SHA = (
    "d0919f64ecab63599c5f574532e37aa8f39e6638243bf89d0b1978dcb5a77cf3"
)
REV42_SHA = (
    "8bfec1bbdfad7630e993472b25e328809180770e846c480ea179e6f7c3604ba3"
)
BASE_COMMIT = "e5587841a1d23b1775a9126b87c3a7fe19e42611"
MATERIALIZE_TEST = (
    "tests/provenance/test_optp_stage2_rev43_build_include_materialize_060000Z.py"
)
CHARACTERIZATION_TEST = (
    "tests/provenance/test_optp_stage2_rev43_build_include_characterization_060000Z.py"
)
ADVERSARIAL_TEST = (
    "tests/provenance/test_optp_stage2_rev43_build_include_adversarial_review_063000Z.py"
)


class Rev43BuildIncludeAdversarialReview063000ZTests(unittest.TestCase):
    def test_review_accepts_fix_holds_all_production_gates(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        f = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        self.assertEqual(r["helper_sha256"], REV43_SHA)
        self.assertEqual(r["prior_helper_sha256"], REV42_SHA)
        self.assertEqual(r["base_commit"], BASE_COMMIT)
        self.assertEqual(r["p0_count"], 0)
        self.assertEqual(r["p1_count"], 2)
        self.assertEqual(f["p0_count"], 0)
        self.assertEqual(f["p1_count"], 2)
        self.assertTrue(r["fix_accepted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["first_realization_permitted"])
        self.assertFalse(r["check_rebuild_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["production_build_permitted"])
        self.assertFalse(r["ac6"])
        self.assertFalse(r["goal_complete"])
        v = r["verdict"]
        self.assertTrue(v["fix_accepted"])
        self.assertFalse(v["retry_permitted"])
        self.assertFalse(v["first_realization_permitted"])
        self.assertFalse(v["check_rebuild_permitted"])
        self.assertFalse(v["wire20_permitted"])
        self.assertFalse(v["production_build_permitted"])
        self.assertFalse(v["ac6"])
        self.assertFalse(v["goal_complete"])
        self.assertFalse(v["wire20_started_by_this_review"])
        self.assertFalse(v["standing_auth_first_realization_executed_by_this_review"])
        self.assertFalse(v["standing_auth_retry_executed_by_this_review"])
        self.assertIn(MATERIALIZE_TEST, v["tests_pass"])
        self.assertIn(CHARACTERIZATION_TEST, v["tests_pass"])
        self.assertIn(ADVERSARIAL_TEST, v["tests_pass"])

    def test_findings_close_p1_03_and_address_p1_01_carry_forward_abi_ac6(self) -> None:
        f = json.loads((EV / "findings.json").read_text(encoding="utf-8"))
        closures = {c["id"]: c for c in f["closures"]}
        self.assertEqual(closures["REV42-FAIL-ADV-P1-03"]["status"], "closed_fact")
        self.assertEqual(closures["REV42-FAIL-ADV-P1-01"]["status"], "addressed")
        carry = {c["id"]: c for c in f["carry_forward"]}
        self.assertEqual(carry["ABI-src"]["status"], "open")
        self.assertEqual(carry["AC6"]["status"], "false")
        abi = next(x for x in f["findings"] if x["id"] == "REV43-ADV-P1-01")
        self.assertTrue(abi.get("blocks_wire20"))
        self.assertTrue(abi.get("blocks_ac6"))

    def test_independent_checks_no_production_build(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        checks = r["independent_checks_this_review"]
        self.assertEqual(checks["helper_sha256"], REV43_SHA)
        self.assertEqual(checks["prior_helper_sha256"], REV42_SHA)
        self.assertFalse(checks["rev42_out_valid"])
        self.assertTrue(checks["032000Z_forensics_hsbaseconfig_present"])
        self.assertTrue(checks["test_optp_out_stable_byte_identical_to_870c296"])
        self.assertFalse(checks["nix_build_launched"])
        self.assertFalse(checks["production_build_launched"])
        self.assertFalse(checks["wire20_started"])

    def test_readme_states_key_gates(self) -> None:
        text = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("fix_accepted", text)
        self.assertIn("production_build_permitted", text)
        self.assertIn("first_realization_permitted", text)
        self.assertIn("**true**", text)
        self.assertIn("**false**", text)
        self.assertIn("d0919f64", text)
        self.assertIn("closed_fact", text)


if __name__ == "__main__":
    unittest.main()
