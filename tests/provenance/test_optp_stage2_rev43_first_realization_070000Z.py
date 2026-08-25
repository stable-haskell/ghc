#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 070000Z Rev43 first-realization failure."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T070000Z-0020-rev43-first-realization-standing-auth"
)


class Rev43FirstRealizationStandingAuth070000ZTests(unittest.TestCase):
    def test_failure_gates_no_check_no_wire20(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(c["outcome"], "FAIL")
        self.assertEqual(c["done_exit"], 1)
        self.assertFalse(c["rev43_out_valid"])
        self.assertFalse(c["first_realization_succeeded"])
        self.assertTrue(c["ghc_internal_completed"])
        self.assertTrue(c["standing_auth_attempt_consumed"])
        self.assertFalse(c["check_rebuild_permitted_now"])
        self.assertFalse(c["wire20_permitted"])
        self.assertFalse(c["wire20_started"])
        self.assertFalse(c["fix_edited"])
        self.assertFalse(c["retry_launched"])
        self.assertTrue(c["fresh_review_requested"])
        self.assertTrue(m["not_wire_20"])
        self.assertFalse(m["checking_outputs_token_seen"])
        self.assertFalse(m["check_rebuild_launched"])

    def test_failure_class_time_header_and_rev43_partial_success(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            c["failure_class"],
            "stage2_host_time_hscpp_missing_generated_headers_build_lib_include",
        )
        self.assertTrue(m["ghc_internal_completed"])
        self.assertTrue(m["failure"]["headers_present_under_build_lib_include"])
        self.assertTrue(m["failure"]["build_include_dir_absent"])
        self.assertIn("HsTimeConfig.h", m["failure"]["symptom"])
        self.assertIn("HsBaseConfig.h", m["failure"]["ghc_internal_headers_under_build_include"][0])
        self.assertEqual(m["failure"]["hypothesis_label"], "INFERENCE")
        self.assertFalse(m["failure"]["optp_out_stable_error_seen"])

    def test_launch_verification_and_rev43_drv(self) -> None:
        lv = json.loads((EV / "launch-verification.json").read_text(encoding="utf-8"))
        self.assertTrue(lv["ok"])
        pre = json.loads((EV / "preflight.json").read_text(encoding="utf-8"))
        self.assertIn("0apd2s2z", pre["rev43_drv"])
        self.assertIn("1rx48znv", pre["rev43_out"])
        self.assertEqual(
            pre["helper_sha256"],
            "d0919f64ecab63599c5f574532e37aa8f39e6638243bf89d0b1978dcb5a77cf3",
        )
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("child_started", wrap)
        self.assertIn("done exit=1", wrap)
        self.assertIn("not_wire_20=true", wrap)
        self.assertNotIn("--check", wrap.split("argv=", 1)[-1].split("\n", 1)[0])
        err = (EV / "nix-build.stderr.log").read_text(encoding="utf-8")
        self.assertIn("HsTimeConfig.h", err)
        self.assertIn("Completed    ghc-internal", err)


if __name__ == "__main__":
    unittest.main()
