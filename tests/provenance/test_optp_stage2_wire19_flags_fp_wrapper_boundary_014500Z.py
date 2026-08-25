#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 014500Z Rev41 wrapper-boundary replay."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
PROGRESS = ROOT / "docs/progress/index.html"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-26T014500Z-0020-wire19-flags-fp-wrapper-boundary-replay"
)
WIRE19_DUMMY = {
    "base": "d5aff65cbc0bec99e0c427408e493e15",
    "check": "ad5e2fcd4a885e8dd6d8f3d6b5661d54",
}


class Wire19WrapperBoundary014500ZTests(unittest.TestCase):
    def test_conclusion_reproduces_dummy_pair_and_names_member(self) -> None:
        c = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(c["wrapper_replay_viable"])
        self.assertTrue(c["evidence_faithful_final_argv_identical"])
        self.assertTrue(c["wire19_fps_reproduced"])
        self.assertTrue(c["wire19_dummy_pair_reproduced"])
        self.assertTrue(c["differing_member_named"])
        self.assertTrue(c["cause_claimed"])
        self.assertEqual(c["causal_isolation_status"], "identified")
        self.assertEqual(c["helper_revision"], 41)
        self.assertTrue(c["helper_sha256"].startswith("84af39af"))
        self.assertTrue(c["fix_permitted"])
        self.assertFalse(c["retry_permitted"])
        self.assertFalse(c["wire20_permitted"])
        self.assertFalse(c["live_recipe_edited"])
        members = c["differing_iface_dynflags_members"]
        self.assertTrue(any("includes" in m["member"] for m in members))
        self.assertEqual(c["reproduced"]["dummy_base"], WIRE19_DUMMY["base"])
        self.assertEqual(c["reproduced"]["dummy_check"], WIRE19_DUMMY["check"])

    def test_path_subset_outdir_plus_I_matches_check(self) -> None:
        rows = json.loads((EV / "controls/path-subset.json").read_text(encoding="utf-8"))
        by = {r["case"]: r for r in rows}
        self.assertTrue(by["outdir_plus_I"]["match_check"])
        self.assertFalse(by["outdir_family"]["match_check"])
        self.assertFalse(by["I_plus_i"]["match_check"] if "I_plus_i" in by else True)
        # I-only case may be absent; outdir alone must fail check match
        self.assertEqual(by["outdir_plus_I"]["fp"], WIRE19_DUMMY["check"])

    def test_c5_full_remap_matches_dummy_pair(self) -> None:
        rows = json.loads((EV / "controls/one-var.json").read_text(encoding="utf-8"))
        by = {r["id"]: r for r in rows}
        self.assertEqual(
            by["C5_outputdir_string_base"]["flags_fingerprint"], WIRE19_DUMMY["base"]
        )
        self.assertEqual(
            by["C5_outputdir_string_check"]["flags_fingerprint"], WIRE19_DUMMY["check"]
        )
        self.assertIn("dummy_base", by["C5_outputdir_string_base"]["matched_wire19"])
        self.assertIn("dummy_check", by["C5_outputdir_string_check"]["matched_wire19"])

    def test_argv_compare_evidence_faithful_identical(self) -> None:
        cmp = json.loads((EV / "forensics/argv-compare.json").read_text(encoding="utf-8"))
        self.assertTrue(cmp["baseline_vs_check_evidence_faithful_final_identical"])
        self.assertTrue(cmp["shared_odir_fps_equal"])
        self.assertEqual(cmp["baseline_branch"], "h2010_library_make")


    def test_driver_emits_path_subset_and_strict_controls(self) -> None:
        src = (EV / "run_wrapper_replay.py").read_text(encoding="utf-8")
        self.assertIn("def path_subset_controls", src)
        self.assertIn("def strict_one_var_controls", src)
        self.assertIn('"path-subset.json"', src)
        self.assertIn('"strict-one-var.json"', src)
        self.assertIn('causal_isolation_status": "identified"', src)

    def test_goal_and_progress_record_014500z(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        prog = PROGRESS.read_text(encoding="utf-8")
        self.assertIn("014500Z", goal)
        self.assertIn("includes", goal)
        self.assertIn("014500Z", prog)
        self.assertIn("fix_permitted", prog)


if __name__ == "__main__":
    unittest.main()
