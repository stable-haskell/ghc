#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 032000Z Rev42 first-realization failure."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T032000Z-0020-rev42-first-realization-standing-auth"
)


class Rev42FirstRealizationStandingAuth032000ZTests(unittest.TestCase):
    def test_failure_gates_no_check_no_wire20(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(c["outcome"], "FAIL")
        self.assertEqual(c["done_exit"], 1)
        self.assertFalse(c["rev42_out_valid"])
        self.assertFalse(c["first_realization_succeeded"])
        self.assertFalse(c["check_rebuild_permitted_now"])
        self.assertFalse(c["wire20_permitted"])
        self.assertFalse(c["wire20_started"])
        self.assertFalse(c["fix_edited"])
        self.assertFalse(c["retry_launched"])
        self.assertTrue(c["fresh_review_requested"])
        self.assertTrue(m["not_wire_20"])
        self.assertFalse(m["checking_outputs_token_seen"])
        self.assertFalse(m["check_rebuild_launched"])
        self.assertEqual(m["supervise"]["done_exit"], 1)

    def test_failure_class_and_headers_present(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            c["failure_class"],
            "stage2_host_ghc_internal_hscpp_missing_generated_headers",
        )
        self.assertTrue(m["failure"]["headers_present_under_build_include"])
        self.assertIn("HsBaseConfig.h", m["failure"]["symptom"])
        self.assertEqual(m["failure"]["hypothesis_label"], "INFERENCE")
        self.assertFalse(m["failure"]["optp_out_stable_error_seen"])

    def test_launch_verification_and_logs(self) -> None:
        lv = json.loads((EV / "launch-verification.json").read_text(encoding="utf-8"))
        self.assertTrue(lv["ok"])
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("child_started", wrap)
        self.assertIn("done exit=1", wrap)
        self.assertIn("not_wire_20=true", wrap)
        self.assertNotIn("--check", wrap.split("argv=", 1)[-1].split("\n", 1)[0])
        err = (EV / "nix-build.stderr.log").read_text(encoding="utf-8")
        self.assertIn("building '", err)
        self.assertNotIn("checking outputs of", err)
        self.assertIn("HsBaseConfig.h", err)
        self.assertIn("ghc-internal", err)


if __name__ == "__main__":
    unittest.main()
