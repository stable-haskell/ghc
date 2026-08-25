#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""090600Z wire 9 factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T090600Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-9"
)


class StandingAuthWire090600ZTests(unittest.TestCase):
    def test_measurements_record_cabal_syntax_and_hpc_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["infrastructure_valid"])
        self.assertTrue(m["attempt"]["launch_verified"])
        self.assertEqual(
            m["wired_helper_sha256"],
            "ef2a80fb9eed1c117238bc7dfdf8bb172332581a27697e3e5c2c5b8818ea5c33",
        )
        self.assertTrue(m["085500Z_fix_verified_in_production"])
        self.assertTrue(m["cabal_syntax_completed"])
        self.assertEqual(m["failure_class"], "downstream_hpc_main_hs_missing")

    def test_captured_logs_show_cabal_syntax_then_hpc_bin_failure(self) -> None:
        cabal = (
            EV
            / "captured/947g00875vccy3dm0m8r6babdzn0pag2-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        hpc = (
            EV
            / "captured/947g00875vccy3dm0m8r6babdzn0pag2-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/hpc-bin-0.69-hpc"
        )
        cabal_text = cabal.read_text(encoding="utf-8")
        hpc_text = hpc.read_text(encoding="utf-8")
        self.assertIn("[140 of 140]", cabal_text)
        self.assertIn("Installing library in", cabal_text)
        self.assertIn("Can't find app/Main.hs", hpc_text)
        self.assertIn("Configuring executable 'hpc'", hpc_text)


if __name__ == "__main__":
    unittest.main()
