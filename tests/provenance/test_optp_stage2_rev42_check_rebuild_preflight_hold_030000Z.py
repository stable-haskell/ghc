#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 030000Z Rev42 check-rebuild preflight hold."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T030000Z-0020-rev42-standing-auth-check-rebuild-preflight-hold"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T021500Z-0020-rev42-out-includes-stable-adversarial-review"
)
CHECK_SEM = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T112500Z-0020-p-det-optp-stage2-native-ghc-check-rebuild-standing-auth-wire-19/"
    "CHECK-SEMANTICS.md"
)


class Rev42StandingAuthCheckRebuildPreflightHold030000ZTests(unittest.TestCase):
    def test_hold_no_launch_and_gates(self) -> None:
        p = json.loads((EV / "preflight.json").read_text(encoding="utf-8"))
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        r = json.loads((REVIEW / "review.json").read_text(encoding="utf-8"))
        self.assertEqual(p["launch_decision"], "HOLD_NO_LAUNCH")
        self.assertEqual(c["launch_decision"], "HOLD_NO_LAUNCH")
        self.assertFalse(p["build_launched"])
        self.assertFalse(c["build_launched"])
        self.assertFalse(p["authorized_file_created"])
        self.assertFalse(p["wire20_started"])
        self.assertFalse(p["wire20_permitted"])
        self.assertFalse(c["wire20_permitted"])
        self.assertFalse(p["retry_permitted_consumed"])
        self.assertFalse(c["retry_permitted_consumed"])
        self.assertTrue(p["fresh_review_requested"])
        self.assertTrue(c["fresh_review_requested"])
        self.assertTrue(r["retry_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse((EV / "AUTHORIZED").exists())

    def test_rev42_out_invalid_and_drv_differs(self) -> None:
        p = json.loads((EV / "preflight.json").read_text(encoding="utf-8"))
        self.assertTrue(p["helper_sha_matches"])
        self.assertEqual(
            p["helper_sha256"],
            "8bfec1bbdfad7630e993472b25e328809180770e846c480ea179e6f7c3604ba3",
        )
        self.assertTrue(p["head"].startswith("3055597"))
        self.assertIn("jcw89klg", p["rev42_drv"])
        self.assertIn("qr3aa9a41", p["rev42_out"])
        self.assertFalse(p["rev42_out_valid"])
        self.assertFalse(p["rev42_out_exists_on_disk"])
        self.assertTrue(p["drv_differs_from_wire18"])
        self.assertTrue(p["wire18_out_valid"])
        self.assertTrue(p["check_rebuild_requires_valid_existing_output"])
        argv = p["immutable_intended_check_rebuild_argv_not_launched"]
        self.assertEqual(argv[0], "nix-build")
        self.assertIn("--check", argv)
        self.assertNotIn("--rebuild", argv)
        self.assertIn("substitute", argv)
        self.assertIn("false", argv)

    def test_check_semantics_authority_requires_existing_outputs(self) -> None:
        text = CHECK_SEM.read_text(encoding="utf-8")
        self.assertIn("must already exist", text)
        self.assertIn("checking outputs of", text)
        readme = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("HOLD_NO_LAUNCH", readme)
        self.assertIn("first realization", readme)
        self.assertIn("wire 20", readme.lower())


if __name__ == "__main__":
    unittest.main()
