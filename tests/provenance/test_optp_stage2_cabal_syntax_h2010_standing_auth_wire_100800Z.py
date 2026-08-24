#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""100800Z wire 5 factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T100800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-5"
)


class StandingAuthWire100800ZTests(unittest.TestCase):
    def test_measurements_record_82272_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["infrastructure_valid"])
        self.assertTrue(m["attempt"]["launch_verified"])
        self.assertEqual(
            m["wired_helper_sha256"],
            "77d5aae845cf9a8c360e58f50e8d3835aa2cd6c61285af42e56134a88860955c",
        )
        self.assertFalse(m["ghcversion_equals_abs_error"])
        self.assertFalse(m["include_isrc_not_a_module_error"])
        self.assertEqual(m["failure_class"], "ghc_82272_modules_not_found_locally")
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertAlmostEqual(m["attempt"]["wall_s"], 2082.0)

    def test_cabal_syntax_log_has_82272_without_optp(self) -> None:
        log = (
            EV
            / "captured/9nf1byvgr7y0n33j4ypd0gaj2p0f1al1-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        text = log.read_text(encoding="utf-8")
        self.assertIn("cannot be found locally", text)
        self.assertIn("GHC-82272", text)
        self.assertNotIn("OptPOutStableError", text)
        self.assertGreater(len(text.strip().splitlines()), 100)


if __name__ == "__main__":
    unittest.main()
