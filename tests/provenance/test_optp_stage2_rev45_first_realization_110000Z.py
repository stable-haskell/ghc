#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 110000Z Rev45 first-realization failure."""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T110000Z-0020-rev45-first-realization-standing-auth"
)
FORENSICS = ROOT / ".cache/forensics/rev45-first-110000Z/2vr9lgrr-incomplete"
TIME_HOST_LOG = FORENSICS / "stage2/logs/host/aarch64-apple-darwin/time-1.15"
HSDIRECTORYCONFIG = (
    FORENSICS
    / "stage2/build/host/aarch64-apple-darwin/directory-1.3.10.0/build/HsDirectoryConfig.h"
)
HSTIME = FORENSICS / "stage2/src/time-1.15/lib/include/HsTime.h"
HEADER_SHA = (
    "8637973883d8c8288c3926ea77536a7a7ca5209aeccd0f076f05e2e1779857d8"
)
HSTIME_SHA = (
    "0d81dce4b10e23e9b075410b62fef871fac66b68976c98f913a3dfede37404bf"
)


class Rev45FirstRealizationStandingAuth110000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not FORENSICS.is_dir():
            raise unittest.SkipTest("110000Z forensics tree not preserved")
        if not TIME_HOST_LOG.is_file():
            raise unittest.SkipTest("110000Z forensics time host log not preserved")
        if not HSDIRECTORYCONFIG.is_file():
            raise unittest.SkipTest("110000Z forensics HsDirectoryConfig.h not preserved")

    def test_failure_gates_and_partial_success(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(c["outcome"], "FAIL")
        self.assertTrue(c["rev45_partial_success"])
        self.assertTrue(c["time_host_completed"])
        self.assertTrue(c["hstime_hscpp_and_c_compiler_cleared"])
        self.assertTrue(c["standing_auth_attempt_consumed"])
        self.assertFalse(c["check_rebuild_permitted_now"])
        self.assertFalse(c["wire20_permitted"])
        self.assertFalse(m["checking_outputs_token_seen"])
        self.assertGreaterEqual(m["time_host_modules_compiled"], 47)

    def test_failure_class_directory_hscpp(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            c["failure_class"],
            "stage2_host_directory_hscpp_missing_hsdirectoryconfig_build_root",
        )
        self.assertEqual(m["failure"]["phase"], "Haskell C pre-processor")
        self.assertIn("HsDirectoryConfig.h", m["failure"]["symptom"])
        self.assertFalse(m["failure"]["build_include_dir_exists"])
        self.assertFalse(m["failure"]["is_materialize_include_suffix"])
        self.assertEqual(m["failure"]["hsdirectoryconfig_sha256"], HEADER_SHA)

    def test_launch_and_drv(self) -> None:
        lv = json.loads((EV / "launch-verification.json").read_text(encoding="utf-8"))
        self.assertTrue(lv["ok"])
        pre = json.loads((EV / "preflight.json").read_text(encoding="utf-8"))
        self.assertIn("87drw9s2", pre["rev45_drv"])
        self.assertIn("2vr9lgrr", pre["rev45_out"])
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("done exit=1", wrap)
        self.assertNotIn("--check", wrap.split("argv=", 1)[-1].split("\n", 1)[0])
        err = (EV / "nix-build.stderr.log").read_text(encoding="utf-8")
        self.assertIn("HsDirectoryConfig.h", err)
        self.assertIn("Haskell C pre-processor", err)
        self.assertIn("Completed    time-1.15 (lib)", err)
        self.assertTrue(TIME_HOST_LOG.is_file())
        self.assertIn("CTimespec", TIME_HOST_LOG.read_text(encoding="utf-8"))

    def test_forensics_headers_match_recorded_hashes(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        hdr_digest = hashlib.sha256(HSDIRECTORYCONFIG.read_bytes()).hexdigest()
        self.assertEqual(hdr_digest, HEADER_SHA)
        self.assertEqual(m["failure"]["hsdirectoryconfig_sha256"], HEADER_SHA)
        self.assertTrue(HSTIME.is_file())
        hstime_digest = hashlib.sha256(HSTIME.read_bytes()).hexdigest()
        self.assertEqual(hstime_digest, HSTIME_SHA)
        self.assertEqual(m["failure"]["hstime_sha256"], HSTIME_SHA)
        build_include = (
            FORENSICS
            / "stage2/build/host/aarch64-apple-darwin/directory-1.3.10.0/build/include"
        )
        self.assertFalse(build_include.is_dir())


if __name__ == "__main__":
    unittest.main()
