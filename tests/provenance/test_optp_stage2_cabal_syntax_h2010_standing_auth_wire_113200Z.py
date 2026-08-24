#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""113200Z wire 7 factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T113200Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-7"
)


class StandingAuthWire113200ZTests(unittest.TestCase):
    def test_measurements_record_103000Z_unchanged_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["infrastructure_valid"])
        self.assertTrue(m["attempt"]["launch_verified"])
        self.assertEqual(
            m["wired_helper_sha256"],
            "2208328dc62b90141be29b01c4c03c8f71e0d6bf88d85d0f68717b283ea77a9b",
        )
        self.assertFalse(m["103000Z_fix_verified_in_production"])
        self.assertTrue(m["include_isrc_not_a_module_error"])
        self.assertFalse(m["h2010_falsifier_evaluated"])

    def test_captured_log_matches_wire6_class(self) -> None:
        log = (
            EV
            / "captured/4kanp7za1rnp5gy7ydm32nmhv1sshaba-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        text = log.read_text(encoding="utf-8")
        self.assertIn("is not a module name or a source file", text)
        self.assertIn("/Cabal-syntax/src", text)
        self.assertNotIn("OptPOutStableError", text)


if __name__ == "__main__":
    unittest.main()
