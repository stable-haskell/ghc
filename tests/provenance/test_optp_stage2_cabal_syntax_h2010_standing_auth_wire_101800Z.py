#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""101800Z wire 10 factual: 101500Z falsified; Cabal-syntax held."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T101800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-10"
)


class Wire10StandingAuthFactualTests(unittest.TestCase):
    def test_measurements_record_falsification(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["helper_sha256"], "2ac2acc0c74578dc9e30db6df68ff01e189ae92db27ce58ae69a7e36d4c0157b")
        self.assertTrue(m["101500Z_falsified"])
        self.assertTrue(m["cabal_syntax_140_140"])
        self.assertEqual(m["production_branch_class"], "no_out_optp")

    def test_captured_hpc_bin_log_matches_stderr(self) -> None:
        hpc = (EV / "captured/hpc-bin-0.69-hpc.log").read_text(encoding="utf-8")
        self.assertIn("Can't find app/Main.hs", hpc)
        self.assertIn("unused terminals: 1", hpc)


if __name__ == "__main__":
    unittest.main()
