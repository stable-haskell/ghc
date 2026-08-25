#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 011500Z LBI argv capture diagnostic."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-26T011500Z-0020-wire19-flags-fp-lbi-argv-capture"
)


class Wire19LbiArgvCapture011500ZTests(unittest.TestCase):
    def test_conclusion_lbi_recovered_no_match(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(c["lbi_argv_recovered"])
        self.assertTrue(c["baseline_check_lbi_argv_identical"])
        self.assertFalse(c["setup_replay_viable"])
        self.assertFalse(c["wire19_fps_reproduced"])
        self.assertFalse(c["cause_claimed"])
        self.assertFalse(c["differing_member_named"])
        self.assertFalse(c["fix_permitted"])
        self.assertEqual(c["causal_isolation_status"], "unknown")

    def test_argv_files_identical_across_sides(self) -> None:
        for pkg in ("ghc-prim", "base"):
            a = (EV / "captures/baseline" / f"{pkg}.argv.txt").read_text(
                encoding="utf-8"
            )
            b = (EV / "captures/check" / f"{pkg}.argv.txt").read_text(encoding="utf-8")
            self.assertEqual(a, b)
            self.assertIn("-optP-include", a)
            self.assertIn("1jsdhs6s", a)

    def test_repro_does_not_match_wire19(self) -> None:
        r = json.loads((EV / "micro/repro-results.json").read_text(encoding="utf-8"))
        self.assertFalse(r["any_wire19_match"])
        self.assertTrue(r["ghc_prim_baseline_argv_equals_check"])

    def test_goal_records_011500z(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("011500Z", text)
        self.assertIn("baseline≡check", text)
        self.assertIn("fix_permitted` false", text)


if __name__ == "__main__":
    unittest.main()
