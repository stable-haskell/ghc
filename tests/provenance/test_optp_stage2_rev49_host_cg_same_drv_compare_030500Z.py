#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""030500Z: same-drv host CG D12 compare — tokens equal; member unnamed."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PKG = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T015500Z-0020-rev49-host-cg-argv-same-drv-check-standing-auth-package"
)
REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T030500Z-0020-rev49-host-cg-argv-same-drv-compare-adversarial-review"
)


class Rev49HostCgSameDrvCompare030500ZTests(unittest.TestCase):
    def test_comparison_host_d12_equal_member_unnamed(self) -> None:
        cmp_ = json.loads((PKG / "comparison.json").read_text())
        self.assertTrue(cmp_["d12_comparison"]["tokens_equal"])
        self.assertEqual(cmp_["d12_comparison"]["class_diffs"], {})
        self.assertEqual(
            cmp_["d12_comparison"]["d12_token_sha256_both"],
            "2989fdb6d020981ec5cc31320e959767f892c57d20664fbf6aa71c46cb149fb1",
        )
        self.assertTrue(cmp_["hi_facts"]["host_flag_hash_equal"])
        self.assertEqual(
            cmp_["hi_facts"]["host_flag_hash_baseline"],
            "e1be0f6453b1decb51f5ebdefeb69580",
        )
        self.assertEqual(
            cmp_["hi_facts"]["host_flag_hash_check"],
            "e1be0f6453b1decb51f5ebdefeb69580",
        )
        self.assertFalse(cmp_["verdict"]["exact_member_named"])
        self.assertIsNone(cmp_["verdict"]["exact_member"])
        self.assertEqual(
            cmp_["verdict"]["remaining_evidence_gap"],
            "same_drv_nondeterminism_outside_host_componentsgraph_d12_tokens",
        )
        self.assertFalse(cmp_["verdict"]["ac6"])
        self.assertEqual(cmp_["pair"]["check_out"], "yw2v17c59hxrfkzi2gfl3yg1572j7l7d-ghc-jvm-native-oracle-9.14")
        self.assertEqual(cmp_["pair"]["baseline_out"], "3h1j8bps6mh9gj1ba3ah2a5jpbim2g78-ghc-jvm-native-oracle-9.14")
        self.assertTrue(cmp_["pair"]["baseline_preserved"])
        self.assertEqual(cmp_["pair"]["check_exit"], 1)

    def test_conclusion_and_review_accept(self) -> None:
        concl = json.loads((PKG / "conclusion.json").read_text())
        self.assertEqual(concl["outcome"], "CHECK_NONDET_SAMPLE_OBTAINED")
        self.assertTrue(concl["authorized_consumed"])
        self.assertFalse(concl["exact_member_named"])
        self.assertFalse(concl["ac6"])
        self.assertEqual(
            concl["remaining_evidence_gap"],
            "same_drv_nondeterminism_outside_host_componentsgraph_d12_tokens",
        )
        self.assertTrue((PKG / "AUTHORIZED.consumed").is_file())
        self.assertFalse((PKG / "AUTHORIZED").exists())
        review = json.loads((REVIEW / "review.json").read_text())
        self.assertEqual(review["verdict"], "ACCEPT")
        self.assertEqual(review["p0_count"], 0)
        self.assertFalse(review["exact_member_named"])
        self.assertFalse(review["ac6"])

    def test_primary_host_records_exist_and_share_module(self) -> None:
        cmp_ = json.loads((PKG / "comparison.json").read_text())
        base = ROOT / "oracle/0001/evidence" / cmp_["primary_host_records"]["baseline"]
        chk = PKG / cmp_["primary_host_records"]["check"]
        self.assertTrue(base.is_file())
        self.assertTrue(chk.is_file())
        b = json.loads(base.read_text())
        c = json.loads(chk.read_text())
        self.assertEqual(b["module"], c["module"])
        self.assertIn("ComponentsGraph", b["module"])
        self.assertIn("stage1/build/host/", b["exec_cwd"])
        self.assertIn("stage1/build/host/", c["exec_cwd"])


if __name__ == "__main__":
    unittest.main()
