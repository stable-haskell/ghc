#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 001500Z optP-include P1 + candidate argv isolation."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-26T001500Z-0020-wire19-flags-fp-optp-include-and-candidate-argv"
)


class Wire19OptPIncludeCandidateArgv001500ZTests(unittest.TestCase):
    def test_conclusion_p1_closed_cause_unknown(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(c["p1_closed"])
        self.assertFalse(c["cause_claimed"])
        self.assertEqual(c["causal_isolation_status"], "unknown")
        self.assertFalse(c["exact_argv_recovered"])
        self.assertFalse(c["wire19_fps_reproduced"])
        self.assertFalse(c["fix_permitted"])
        self.assertFalse(c["ac6"])
        self.assertFalse(c["live_recipe_edited"])

    def test_micro_p1_cabal_path_sensitivity(self) -> None:
        r = json.loads((EV / "micro/results.json").read_text(encoding="utf-8"))
        a = r["analysis"]
        self.assertTrue(a["p1_cabal_form_path_only_same_content_differs"])
        self.assertTrue(a["p1_cabal_form_content_change_differs"])
        self.assertTrue(a["p1_broken_bare_path_form_equal_across_paths"])
        self.assertFalse(a["any_wire19_match"])
        for key in (
            "dummy_base",
            "dummy_check",
            "prelude_base",
            "prelude_check",
        ):
            self.assertEqual(a["matched_wire19"][key], [])

    def test_inventory_records_missing_argv(self) -> None:
        inv = json.loads(
            (EV / "forensics/tree-inventory.json").read_text(encoding="utf-8")
        )
        self.assertTrue(inv["cabal_macros_ghc_prim_byte_identical"])
        self.assertIn("no preserved ghc response-file argv", " ".join(inv["missing"]))

    def test_goal_records_001500z(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("001500Z", text)
        self.assertIn("P1 closed", text)
        self.assertIn("fix_permitted` false", text)


if __name__ == "__main__":
    unittest.main()
