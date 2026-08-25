#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""122900Z wire 8 factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T122900Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-8"
)


class StandingAuthWire122900ZTests(unittest.TestCase):
    def test_measurements_record_h2010_falsifier_dest_root_not_writable(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["infrastructure_valid"])
        self.assertTrue(m["attempt"]["launch_verified"])
        self.assertEqual(
            m["wired_helper_sha256"],
            "8e49b028d10595fe9f91bda06b0fdba9a389988567e90a38aca8d2327f2819fe",
        )
        self.assertTrue(m["120900Z_fix_verified_in_production"])
        self.assertFalse(m["include_isrc_not_a_module_error"])
        self.assertTrue(m["h2010_falsifier_evaluated"])
        self.assertEqual(m["h2010_probe_branch"], "dest_root_not_writable")
        self.assertEqual(m["failure_class"], "h2010_ord1_dest_root_not_writable")

    def test_captured_log_shows_install_completed_before_abi_hash_failure(self) -> None:
        log = (
            EV
            / "captured/jxbgprfwdfxapc8q7mc1vb8xs18n0ysw-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        text = log.read_text(encoding="utf-8")
        self.assertIn("Installing library in", text)
        self.assertIn("[140 of 140]", text)


if __name__ == "__main__":
    unittest.main()
