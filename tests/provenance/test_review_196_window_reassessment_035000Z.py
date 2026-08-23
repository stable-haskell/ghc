#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""035000Z review-196 window reassessment and 110000Z abort-class facts."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T035000Z-0020-review-196-window-reassessment"
)
H2010 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T110000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-retry"
)


class Review196WindowReassessmentTests(unittest.TestCase):
    def test_report_records_50_commit_gate_and_review_246(self) -> None:
        report = json.loads((EV / "report.json").read_text(encoding="utf-8"))
        self.assertGreaterEqual(report["checks"]["commits_since_review_196"], 50)
        self.assertTrue(report["verdict"]["may_place_review_246_tag"])
        self.assertTrue(report["verdict"]["tag_placement_requires_operator_authorization"])
        self.assertFalse(report["verdict"]["may_wire_semantic"])
        self.assertFalse(report["checks"]["h2010_falsifier_evaluated"])

    def test_h2010_abort_class_is_cap_miscalibration(self) -> None:
        report = json.loads((EV / "report.json").read_text(encoding="utf-8"))
        ac = report["h2010_abort_class"]
        self.assertEqual(ac["verdict"], "cap_miscalibration_not_supervision_defect")
        self.assertFalse(ac["supervision_failure_110000Z"])
        self.assertFalse(ac["falsifier_evaluated"])
        self.assertTrue(ac["operator_must_set_capture_no_output_budget"])
        m = json.loads((H2010 / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["retry"]["stop_reason"], "no-output")
        self.assertFalse(m["h2010_falsifier_evaluated"])

    def test_operator_decisions_documented(self) -> None:
        report = json.loads((EV / "report.json").read_text(encoding="utf-8"))
        ids = {d["id"] for d in report["operator_decisions_required"]}
        self.assertIn("OD-246-TAG", ids)
        self.assertIn("OD-H2010-CAP", ids)
        text = (EV / "h2010-no-output-abort-class-review.md").read_text(encoding="utf-8")
        self.assertIn("cap mis-calibration", text.lower())


if __name__ == "__main__":
    unittest.main()
