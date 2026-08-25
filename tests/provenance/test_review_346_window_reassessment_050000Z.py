#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""050000Z review-346 window reassessment and Rev42/Rev43 gate facts."""
from __future__ import annotations

import hashlib
import json
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T050000Z-0020-review-346-window-reassessment"
)
HELPER = ROOT / "nix/optp_out_stable.py"
PROTECTED_TEST = ROOT / "tests/provenance/test_optp_out_stable.py"
ANCHOR = "870c296384e5853b920868c875b00b1ed149a5b7"
REV42_HELPER_SHA = (
    "8bfec1bbdfad7630e993472b25e328809180770e846c480ea179e6f7c3604ba3"
)


class Review346WindowReassessmentTests(unittest.TestCase):
    def test_report_records_50_commit_gate_and_review_346_verdict(self) -> None:
        report = json.loads((EV / "report.json").read_text(encoding="utf-8"))
        self.assertGreaterEqual(report["checks"]["commits_since_review_296"], 50)
        self.assertEqual(report["prior_review_tag"], "review-296")
        self.assertEqual(
            report["prior_review_commit"],
            "50be06020d09df1267c07a301415f018ee351d44",
        )
        self.assertTrue(report["verdict"]["may_place_review_346_tag"])
        self.assertTrue(report["verdict"]["tag_placement_requires_operator_authorization"])
        self.assertTrue(report["verdict"]["may_resume_feature_work_after_tag"])
        self.assertTrue(report["verdict"]["rev43_design_permitted_after_tag"])
        self.assertTrue(report["verdict"]["fix_permitted"])
        self.assertFalse(report["verdict"]["retry_permitted"])
        self.assertFalse(report["verdict"]["first_realization_permitted"])
        self.assertFalse(report["verdict"]["check_rebuild_permitted"])
        self.assertFalse(report["verdict"]["wire20_permitted"])
        self.assertFalse(report["verdict"]["goal_0020_may_complete"])
        self.assertTrue(report["checks"]["test_optp_out_stable_byte_identical_to_870c296"])
        self.assertFalse(report["checks"]["rev42_out_valid"])

    def test_independent_git_attribution_scan_clean(self) -> None:
        proc = subprocess.run(
            [
                "git",
                "log",
                "review-296..HEAD",
                "--format=%B",
            ],
            cwd=ROOT,
            check=True,
            capture_output=True,
            text=True,
        )
        lowered = proc.stdout.lower()
        self.assertNotIn("co-authored", lowered)
        self.assertNotIn("cursoragent", lowered)

    def test_test_optp_out_stable_byte_identical_to_870c296(self) -> None:
        live = hashlib.sha256(PROTECTED_TEST.read_bytes()).hexdigest()
        anchor = subprocess.run(
            ["git", "show", f"{ANCHOR}:tests/provenance/test_optp_out_stable.py"],
            cwd=ROOT,
            check=True,
            capture_output=True,
        )
        anchor_sha = hashlib.sha256(anchor.stdout).hexdigest()
        self.assertEqual(live, anchor_sha)

    def test_review_snapshot_records_rev42_helper_sha(self) -> None:
        report = json.loads((EV / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["checks"]["live_optp_helper_sha256"], REV42_HELPER_SHA)
        self.assertEqual(
            hashlib.sha256(
                subprocess.run(
                    ["git", "show", f"{report['final_commit']}:nix/optp_out_stable.py"],
                    cwd=ROOT,
                    check=True,
                    capture_output=True,
                ).stdout
            ).hexdigest(),
            REV42_HELPER_SHA,
        )

    def test_033500Z_p0_p1_do_not_block_rev43_design_after_tag(self) -> None:
        resolution = json.loads((EV / "report.json").read_text(encoding="utf-8"))[
            "033500Z_p0_p1_resolution"
        ]
        self.assertTrue(resolution["p0_discharged_for_tag"])
        self.assertTrue(resolution["p0_blocks_retry_wire20_ac6"])
        self.assertFalse(resolution["p1_block_rev43_design_after_tag"])
        self.assertTrue(
            json.loads((EV / "report.json").read_text(encoding="utf-8"))["verdict"][
                "rev43_design_permitted_after_tag"
            ]
        )


if __name__ == "__main__":
    unittest.main()
