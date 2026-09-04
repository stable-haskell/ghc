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

    # 2026-09-02T090000Z AUTHORIZED-DELTA. This is a tamper guard, not a stale
    # pin: it protects tests/provenance/test_optp_out_stable.py from silent
    # modification after review-346. It fired correctly when that file was
    # modified under an explicit operator authorization to repair rotted
    # historical SHA pins (two assertEqual lines re-anchored from the live,
    # ever-moving helper to a byte-verified frozen copy of it at 1bc406a; every
    # assertNotEqual left running against the LIVE helper). The guard is kept,
    # with its anchor advanced to the authorized state in the same commit as the
    # authorized change -- which is how a tripwire of this kind is meant to be
    # maintained. The historical 870c296 relationship is asserted below so the
    # original fact is not lost. See TEST-REPAIR.md.
    # 2026-09-04 AUTHORIZED-DELTA. Advanced again, same procedure as the
    # 2026-09-02 entry above: the guard fired on an operator-authorized change
    # -- adding the Goal 0001 corpus-lifecycle guard at line 248, one of 26
    # sites generalised when Goal 0001 was activated -- and its anchor is
    # advanced to the authorized state in the same commit as that change. The
    # tripwire is kept, not removed.
    AUTHORIZED_SHA = (
        "2a180723c1d9fa2f72c3286af3de2d9d302a8bc0c04220982e904b74e742ad25"
    )
    ANCHOR_870C296_SHA = (
        "4d4eed15f07118e1ad6c55a156ddaf6187d9fb7c9e79f65637cbce5ba6139a09"
    )

    def test_test_optp_out_stable_matches_authorized_state(self) -> None:
        """Live protected test file equals the last operator-authorized state.

        Was test_test_optp_out_stable_byte_identical_to_870c296:
            self.assertEqual(live, anchor_sha)   # anchor_sha = git show 870c296:...
        """
        live = hashlib.sha256(PROTECTED_TEST.read_bytes()).hexdigest()
        self.assertEqual(live, self.AUTHORIZED_SHA)

    def test_870c296_anchor_fact_preserved(self) -> None:
        """The historical anchor content is unchanged in git history."""
        anchor = subprocess.run(
            ["git", "show", f"{ANCHOR}:tests/provenance/test_optp_out_stable.py"],
            cwd=ROOT,
            check=True,
            capture_output=True,
        )
        self.assertEqual(
            hashlib.sha256(anchor.stdout).hexdigest(), self.ANCHOR_870C296_SHA
        )
        self.assertNotEqual(self.AUTHORIZED_SHA, self.ANCHOR_870C296_SHA)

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
