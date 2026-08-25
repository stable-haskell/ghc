#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 090000Z Rev44 first-realization failure."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T090000Z-0020-rev44-first-realization-standing-auth"
)
FORENSICS = ROOT / ".cache/forensics/rev44-first-090000Z/wgnl1s17-incomplete"


class Rev44FirstRealizationStandingAuth090000ZTests(unittest.TestCase):
    def test_failure_gates_and_partial_success(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(c["outcome"], "FAIL")
        self.assertTrue(c["ghc_internal_completed"])
        self.assertTrue(c["hstimeconfig_class_cleared"])
        self.assertTrue(c["standing_auth_attempt_consumed"])
        self.assertFalse(c["check_rebuild_permitted_now"])
        self.assertFalse(c["wire20_permitted"])
        self.assertFalse(m["checking_outputs_token_seen"])
        self.assertGreaterEqual(m["time_modules_compiled_before_failure"], 14)

    def test_failure_class_hstime_c_compiler(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            c["failure_class"],
            "stage2_host_time_c_compiler_missing_hstime_header_source_lib_include",
        )
        self.assertEqual(m["failure"]["phase"], "C Compiler")
        self.assertIn("HsTime.h", m["failure"]["symptom"])
        self.assertTrue(m["failure"]["headers_present_source_lib_include"])
        self.assertTrue(m["failure"]["hstimeconfig_under_build_lib_include"])
        self.assertEqual(m["failure"]["prior_class_cleared"], "HsTimeConfig.h HsCpp (build/lib/include)")

    def test_launch_and_drv(self) -> None:
        lv = json.loads((EV / "launch-verification.json").read_text(encoding="utf-8"))
        self.assertTrue(lv["ok"])
        pre = json.loads((EV / "preflight.json").read_text(encoding="utf-8"))
        self.assertIn("rmfri7zw", pre["rev44_drv"])
        self.assertIn("wgnl1s17", pre["rev44_out"])
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("done exit=1", wrap)
        self.assertNotIn("--check", wrap.split("argv=", 1)[-1].split("\n", 1)[0])
        err = (EV / "nix-build.stderr.log").read_text(encoding="utf-8")
        self.assertIn("HsTime.h", err)
        self.assertIn("C Compiler", err)
        self.assertIn("Completed    ghc-internal", err)

    def test_forensics_headers_when_preserved(self) -> None:
        if not FORENSICS.is_dir():
            self.skipTest("090000Z forensics not preserved")
        hstime = FORENSICS / "stage2/src/time-1.15/lib/include/HsTime.h"
        hscfg = (
            FORENSICS
            / "stage2/build/host/aarch64-apple-darwin/time-1.15/build/lib/include/HsTimeConfig.h"
        )
        self.assertTrue(hstime.is_file())
        self.assertTrue(hscfg.is_file())


if __name__ == "__main__":
    unittest.main()
