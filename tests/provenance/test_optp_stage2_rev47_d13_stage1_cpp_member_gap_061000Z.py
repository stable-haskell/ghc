#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D13: production cpp member not uniquely identifiable; live argv gap."""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
D13 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth/"
    "deep-triage/diagnostics-d13"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T061000Z-0020-rev47-d13-stage1-cpp-member-gap"
)


class Rev47D13Stage1CppMemberGapTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.summary = json.loads((D13 / "d13-summary.json").read_text(encoding="utf-8"))
        cls.members = json.loads(
            (D13 / "member-compare/lbi-cpp-members.json").read_text(encoding="utf-8")
        )
        cls.logs = json.loads(
            (D13 / "member-compare/log-wrapper-search.json").read_text(encoding="utf-8")
        )
        cls.review = json.loads((REVIEW / "review.json").read_text(encoding="utf-8"))

    def test_member_not_uniquely_identified(self) -> None:
        conc = self.summary["member_level_conclusion"]
        self.assertFalse(conc["production_member_uniquely_identified"])
        self.assertEqual(
            conc["label"], "evidence_gap_live_stage1_componentsgraph_argv"
        )
        self.assertEqual(conc["lbi_visible_cpp_members_changed"], [])

    def test_lbi_cpp_members_raw_equal(self) -> None:
        self.assertTrue(self.members["all_lbi_cpp_path_members_equal"])
        eq = self.members["member_equal_raw"]
        for key in ("dash_I", "optP", "stubdir", "outputdir", "full_argv_bytes"):
            self.assertTrue(eq[key], key)

    def test_live_argv_absent_in_wrapper_and_stderr(self) -> None:
        for side in (
            "160000Z_stderr",
            "170000Z_stderr",
            "160000Z_wrapper",
            "170000Z_wrapper",
        ):
            row = self.logs[side]
            self.assertFalse(row["mentions_ComponentsGraph_hs"], side)
            self.assertFalse(row["mentions_dash_I_store"], side)

    def test_capture_proposal_not_implemented_and_gates_closed(self) -> None:
        prop = self.summary["smallest_capture_proposal"]
        self.assertFalse(prop["implement_now"])
        g = self.summary["gates"]
        self.assertFalse(g["fix_permitted"])
        self.assertFalse(g["heavy_build_permitted"])
        self.assertFalse(g["ac6"])
        self.assertTrue(self.review["verdict"]["d13_characterization_accepted"])
        self.assertFalse(
            self.review["verdict"]["production_member_uniquely_identified"]
        )
        self.assertFalse(self.review["verdict"]["fix_permitted"])


if __name__ == "__main__":
    unittest.main()
