#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""082400Z standing-auth wire 2 factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T082400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-2"
)


class StandingAuthWire082400ZTests(unittest.TestCase):
    def test_measurements_record_isrc_failure_after_package_env_fix(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            m["parent_commit"], "6660e1ce8817a7d162757a9ca07ee07300020950"
        )
        self.assertEqual(
            m["wired_helper_sha256"],
            "b8c58f6f51ce0d61cfb1b5fc59432d181fe9dadd0bf8b3be25bb09b1576b2d86",
        )
        self.assertFalse(m["package_env_equals_dash_error"])
        self.assertEqual(m["failure_class"], "include_dash_relative_absolutized")
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertAlmostEqual(m["attempt"]["wall_s"], 1664.7)

    def test_cabal_syntax_log_names_isrc_target(self) -> None:
        log = (
            EV
            / "captured/dg6z8sa98jb32di7vpyms1fdwf3d75gl-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        text = log.read_text(encoding="utf-8")
        self.assertIn("Cabal-syntax/-isrc", text)
        self.assertNotIn("OptPOutStableError", text)
        self.assertEqual(len(text.strip().splitlines()), 4)


if __name__ == "__main__":
    unittest.main()
