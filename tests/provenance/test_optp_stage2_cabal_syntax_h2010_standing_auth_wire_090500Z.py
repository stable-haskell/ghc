#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""090500Z standing-auth wire 3 factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T090500Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-3"
)


class StandingAuthWire090500ZTests(unittest.TestCase):
    def test_measurements_record_ghcversion_equals_abs_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            m["wired_helper_sha256"],
            "11071dc8f12ee9b3e9ee9a64cd4beea5eafcd940f202612410d71c3b6ba0999e",
        )
        self.assertFalse(m["include_isrc_error"])
        self.assertFalse(m["package_env_equals_dash_error"])
        self.assertEqual(m["failure_class"], "ghcversion_file_equals_abs_joined")
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertAlmostEqual(m["attempt"]["wall_s"], 2066.0)

    def test_cabal_syntax_log_names_ghcversion_equals_abs(self) -> None:
        log = (
            EV
            / "captured/vylqy83kd4rdb7sjvczdbdakmbdxffja-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        text = log.read_text(encoding="utf-8")
        self.assertIn("Cabal-syntax/=/nix/", text)
        self.assertIn("ghcversion.h", text)
        self.assertNotIn("OptPOutStableError", text)
        self.assertEqual(len(text.strip().splitlines()), 4)


if __name__ == "__main__":
    unittest.main()
