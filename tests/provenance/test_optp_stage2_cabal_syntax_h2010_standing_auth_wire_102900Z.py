#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""102900Z wire 6 factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T102900Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-6"
)


class StandingAuthWire102900ZTests(unittest.TestCase):
    def test_measurements_record_src_not_a_module_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["infrastructure_valid"])
        self.assertTrue(m["attempt"]["launch_verified"])
        self.assertEqual(
            m["wired_helper_sha256"],
            "0c23b7388407c53af8f69d2d6d55c83967f137f4087521b518c4fd6e92650eb1",
        )
        self.assertFalse(m["ghcversion_equals_abs_error"])
        self.assertFalse(m["ghc_82272_modules_not_found"])
        self.assertTrue(m["include_isrc_not_a_module_error"])
        self.assertEqual(m["failure_class"], "include_src_not_a_module_attached")
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertAlmostEqual(m["attempt"]["wall_s"], 1857.5)

    def test_cabal_syntax_log_is_four_line_src_target(self) -> None:
        log = (
            EV
            / "captured/yada0jxhy5707rpipy5k7f2fz828yqky-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        text = log.read_text(encoding="utf-8")
        self.assertIn("is not a module name or a source file", text)
        self.assertIn("/Cabal-syntax/src", text)
        self.assertNotIn("OptPOutStableError", text)
        self.assertNotIn("GHC-82272", text)
        self.assertLessEqual(len(text.strip().splitlines()), 6)


if __name__ == "__main__":
    unittest.main()
