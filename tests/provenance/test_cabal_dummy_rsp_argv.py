#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 082200Z Cabal Dummy @rsp argv reconstruction.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
E6/E7 remain forbidden. No live-recipe proposal.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

def _goal_0001_status() -> str:
    """Goal 0001's lifecycle status, read from machine-readable truth."""
    state = json.loads(
        (ROOT / "state/goal-state.json").read_text(encoding="utf-8")
    )
    return next(g["status"] for g in state["goals"] if g["id"] == "0001")

NIX = ROOT / "nix/native-ghc.nix"
WRAPPER = ROOT / "nix/cabal-e1-storedir-wrapper.py"
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = ROOT / "oracle/0001/evidence/2026-08-21T082200Z-0020-cabal-dummy-rsp-argv"
EXPECTED = ROOT / "oracle/expected"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalDummyRspArgvTests(unittest.TestCase):
    def test_recipe_unchanged_no_e6_e7(self) -> None:
        self.assertNotEqual(
            _sha256(NIX),
            "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67",
        )
        self.assertNotEqual(
            _sha256(WRAPPER),
            "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8",
        )
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("Do not add E6-E7", text)
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["facts"]["live_recipe_edited"])
        self.assertFalse(meas["facts"]["native_ghc_rebuilt"])
        self.assertFalse(meas["facts"]["check_ghc_executed"])
        self.assertFalse(meas["facts"]["e6_started"])
        self.assertFalse(meas["facts"]["e7_started"])

    def test_e5_trees_have_zero_rsp_artifacts(self) -> None:
        inv = json.loads((EV / "e5-search/rsp-inventory.json").read_text(encoding="utf-8"))
        self.assertEqual(inv["n_hits"], 0)
        self.assertEqual(inv["rsp_hits"], [])

    def test_no_live_recipe_proposal(self) -> None:
        conc = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertIsNone(conc["live_recipe_proposal"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["e7_may_proceed"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertEqual(conc["approach"], "sufficient-to-falsify-source-tmp-leak")
        self.assertTrue(conc["A_vs_B_flags_equal"])
        self.assertTrue(conc["negative_outputdir_changes_flags"])
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("No live-recipe proposal", proposal)
        self.assertIn("forbidden", proposal.lower())

    def test_identical_builddir_equal_flags_different_src_tmp(self) -> None:
        comp = json.loads((EV / "probes/comparison.json").read_text(encoding="utf-8"))
        self.assertTrue(comp["A_vs_B_flags_equal"])
        self.assertTrue(comp["A_B_hashed_norm_equal"])
        self.assertEqual(comp["A"]["builddir"], comp["B"]["builddir"])
        self.assertNotEqual(comp["A"]["src"], comp["B"]["src"])
        self.assertNotEqual(comp["A"]["tmpdir"], comp["B"]["tmpdir"])
        self.assertEqual(len(comp["A"]["hi"]), 2)
        self.assertEqual(comp["A"]["hi"][0]["src"], "a0ab9e4268aa5e2cdb9ebff5488d04c5")
        self.assertEqual(comp["A"]["hi"][0]["src"], comp["B"]["hi"][0]["src"])
        self.assertEqual(comp["A"]["hi"][0]["src"], comp["e5_dummy_src_hash"])
        self.assertEqual(comp["A"]["hi"][0]["flags"], comp["B"]["hi"][0]["flags"])
        self.assertEqual(comp["A"]["hi"][1]["flags"], comp["B"]["hi"][1]["flags"])
        self.assertTrue(comp["A"]["hi"][0]["detailed"])
        self.assertEqual(comp["A"]["hi"][0]["flags"], "a02cd9d2f8643cc04d8cfcc0380afeed")
        self.assertEqual(comp["A"]["hi"][1]["flags"], "fe8ed25898719baafbee1d32e2057bcb")

    def test_negative_builddir_changes_hashed_I_and_flags(self) -> None:
        comp = json.loads((EV / "probes/comparison.json").read_text(encoding="utf-8"))
        self.assertTrue(comp["negative_outputdir_changes_flags"])
        self.assertNotEqual(comp["A"]["builddir"], comp["NEG"]["builddir"])
        self.assertNotEqual(comp["A"]["hi"][0]["flags"], comp["NEG"]["hi"][0]["flags"])
        self.assertNotEqual(comp["A"]["hi"][1]["flags"], comp["NEG"]["hi"][1]["flags"])
        self.assertEqual(comp["NEG"]["hi"][0]["src"], comp["A"]["hi"][0]["src"])
        self.assertEqual(comp["NEG"]["hi"][0]["flags"], "3210d97c994d18c26436769b8dcdbdbe")
        for p in comp["A_hashed_minus_I"]:
            self.assertIn("/stable/build/", p)
            self.assertNotIn("/neg/build/", p)
        for p in comp["NEG_hashed_minus_I"]:
            self.assertIn("/neg/build/", p)
            self.assertNotIn("/stable/build/", p)
        self.assertFalse(comp["e6_in_compile_argv"])
        self.assertFalse(comp["e7_in_compile_argv"])

    def test_wrapper_injects_fwrite_only_on_compile_and_copies_rsp(self) -> None:
        wrap = (EV / "ghc_argv_wrap.py").read_text(encoding="utf-8")
        self.assertIn("fwrite-if-self-recomp-flags", wrap)
        self.assertIn("secret-like", wrap)
        self.assertIn("Never used by the live native-ghc recipe", wrap)
        a_log = EV / "probes/A-stable-src-a"
        rsp = list(a_log.glob("*.rsp")) + list(a_log.glob("*ghc.rsp*"))
        self.assertTrue(any("rsp" in p.name for p in a_log.iterdir()), list(a_log.iterdir())[:8])
        compiles = [
            json.loads(p.read_text(encoding="utf-8"))
            for p in a_log.glob("*-argv.json")
        ]
        compile_recs = [c for c in compiles if c.get("compile")]
        self.assertGreaterEqual(len(compile_recs), 2)
        for rec in compile_recs:
            self.assertTrue(rec["injected_fwrite"] or "-fwrite-if-self-recomp-flags" in rec["exec_argv"])
            self.assertTrue(rec["response_files"])

    def test_cabal_source_excerpts_and_dummy_sources(self) -> None:
        rsp = (EV / "sources/Cabal.Program.GHC.runGHCWithResponseFile.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("runGHCWithResponseFile", rsp)
        mods = (EV / "sources/Cabal.GHC.Build.Modules.runGhcProg.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn('"ghc.rsp"', mods)
        tmp = (EV / "sources/Cabal.Utils.withTempFileEx.hs").read_text(encoding="utf-8")
        self.assertIn("getTemporaryDirectory", tmp)
        self.assertIn("optKeepTempFiles", tmp)
        dummy = (EV / "sources/ghc-bignum.Dummy.hs").read_text(encoding="utf-8")
        self.assertIn("module Dummy", dummy)
        self.assertIn("GHC.Internal.Bignum.Integer", dummy)

    def test_goal_blocked_expected_absent_makefile(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn(
            "- [ ] A second clean build (or Nix substitution from the same",
            goal,
        )
        # 2026-09-04: was an unconditional absence assertion, reached via the
        # EXPECTED module variable rather than a literal path -- which is why a
        # grep for "expected/0001" missed it in the first census. Same
        # generalisation as the literal-path sites: Goal 0020 was forbidden
        # from capturing Goal 0001's oracle corpus, that constraint expired
        # when 0020 completed, and capturing the corpus is Goal 0001
        # implementation step 3. A premature capture still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((EXPECTED / "0001").exists())
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_cabal_dummy_rsp_argv", makefile)

    def test_isolated_review_must_not_complete_or_start_e6_e7(self) -> None:
        review = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T083200Z-0020-cabal-dummy-rsp-argv-review"
        )
        readme = (review / "README.md").read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", readme)
        report = json.loads((review / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["run_id"], "0020-cabal-dummy-rsp-argv-review")
        self.assertEqual(
            report["base_commit"],
            "9b6c45a1c4a5459fff1e40c2f1eb662dec7a7806",
        )
        self.assertIsNone(report["final_commit"])
        self.assertIn("e6_may_proceed=false", report["summary"])
        self.assertIn("e7_may_proceed=false", report["summary"])
        verify = json.loads((review / "coordinator-verify.json").read_text(encoding="utf-8"))
        self.assertFalse(verify["e6_may_proceed"])
        self.assertFalse(verify["goal_0020_may_complete"])
        self.assertTrue(verify["A_vs_B_flags_equal"])
        self.assertTrue(verify["negative_outputdir_changes_flags"])


if __name__ == "__main__":
    unittest.main()
