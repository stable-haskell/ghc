#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 234500Z flags-fp causal isolation evidence."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-25T234500Z-0020-wire19-flags-fp-causal-isolation"
)


class Wire19FlagsFpCausalIsolation234500ZTests(unittest.TestCase):
    def test_conclusion_unknown_no_fix(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertEqual(c["causal_isolation_status"], "unknown")
        self.assertFalse(c["cause_claimed"])
        self.assertFalse(c["fix_permitted"])
        self.assertFalse(c["ac6"])
        self.assertFalse(c["live_recipe_edited"])
        self.assertIn("-I / includePaths (micro)", c["proven_can_change_flags_fp"])
        self.assertIn(
            "setup-config sandbox package source path",
            c["falsified_as_hashed_cause"],
        )

    def test_micro_repeatability_and_falsifiers(self) -> None:
        r = json.loads((EV / "micro/results.json").read_text(encoding="utf-8"))
        a = r["analysis"]
        self.assertTrue(a["repeatability_A1_A2_equal"])
        self.assertTrue(a["ghcversion_equals_control"])
        self.assertTrue(a["prefixmap_equals_control"])
        self.assertTrue(a["importPaths_equals_control"])
        self.assertTrue(a["include_E1_E2_differ"])
        self.assertTrue(a["optP_D_G1_G2_differ"])
        self.assertFalse(a["matched_wire19_dummy_base"])
        self.assertFalse(a["matched_wire19_dummy_check"])

    def test_sample_fingerprints_recorded(self) -> None:
        samples = json.loads(
            (EV / "forensics/sample-fingerprints.json").read_text(encoding="utf-8")
        )
        dummy = next(s for s in samples if s["path"].endswith("ghc-prim-0.13.1/Dummy.hi"))
        self.assertEqual(
            dummy["baseline"]["flags fingerprint"],
            "d5aff65cbc0bec99e0c427408e493e15",
        )
        self.assertEqual(
            dummy["check"]["flags fingerprint"],
            "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
        )
        self.assertFalse(dummy["baseline"]["detailed_flags"])

    def test_goal_records_234500z(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("234500Z", text)
        self.assertIn("UNKNOWN", text)
        self.assertIn("fingerprintDynFlags", text)
        self.assertIn("fix_permitted` false", text)


if __name__ == "__main__":
    unittest.main()
