#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 095500Z stage1 codesign forensic re-sign.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
E6/E7 remain forbidden. Re-sign is not a recipe. Original copy unchanged.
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
EXPECTED = ROOT / "oracle/expected"
EV = ROOT / "oracle/0001/evidence/2026-08-21T095500Z-0020-stage1-codesign-repair"
PRESERVED = ROOT / (
    ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
    "/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class Stage1CodesignRepairTests(unittest.TestCase):
    def test_recipe_unchanged_no_e6_e7(self) -> None:
        self.assertNotEqual(
            _sha256(NIX),
            "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67",
        )
        self.assertNotEqual(
            _sha256(WRAPPER),
            "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8",
        )
        self.assertIn("Do not add E6-E7", NIX.read_text(encoding="utf-8"))
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["facts"]["live_recipe_edited"])
        self.assertFalse(meas["facts"]["native_ghc_rebuilt"])
        self.assertFalse(meas["facts"]["check_stage2_ghc_executed"])
        self.assertFalse(meas["facts"]["e6_started"])
        self.assertFalse(meas["facts"]["e7_started"])
        self.assertTrue(meas["facts"]["original_copy_unchanged"])

    def test_no_live_recipe_proposal(self) -> None:
        conc = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertIsNone(conc["live_recipe_proposal"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["e7_may_proceed"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertTrue(conc["re_sign_is_forensic_enablement_not_recipe"])
        self.assertFalse(conc["opt_P_differs"])
        self.assertFalse(conc["stage1_identity_explains_e5_flags"])
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("No live-recipe proposal", proposal)
        self.assertIn("forensic enablement", proposal.lower())

    def test_killed_process_is_copy_ghc_codesigning(self) -> None:
        killed = json.loads((EV / "inspect/killed-process.json").read_text(encoding="utf-8"))
        self.assertEqual(killed["killed_executable"], "copy stage1 ghc")
        self.assertEqual(killed["procName"], "ghc")
        self.assertEqual(killed["parentProc"], "Python")
        self.assertEqual(killed["exception_signal"], "SIGKILL (Code Signature Invalid)")
        self.assertEqual(killed["termination"]["namespace"], "CODESIGNING")
        self.assertEqual(killed["termination"]["indicator"], "Invalid Page")
        self.assertTrue(killed["signing_kill"])
        self.assertTrue(killed["unlit_copy_valid"])
        cs = json.loads((EV / "inspect/codesign.json").read_text(encoding="utf-8"))
        self.assertFalse(cs["bins"]["ghc"]["copy"]["valid"])
        self.assertTrue(cs["bins"]["ghc"]["copy"]["invalid_signature"])
        self.assertTrue(cs["bins"]["ghc"]["orig"]["valid"])
        self.assertTrue(cs["bins"]["unlit"]["copy"]["valid"])

    def test_original_copy_tree_preserved(self) -> None:
        h = json.loads((EV / "duplicate/hashes.json").read_text(encoding="utf-8"))
        self.assertTrue(h["original_copy_unchanged"])
        self.assertEqual(
            h["original_copy_sha256_before"],
            "f1c6474fabb90eb4ddf4fe98afa01fc09b7bd8c8e87711778f92d17ffcfa567d",
        )
        self.assertEqual(h["original_copy_sha256_after_resign"], h["original_copy_sha256_before"])
        self.assertTrue(PRESERVED.is_file())
        self.assertEqual(_sha256(PRESERVED), h["original_copy_sha256_before"])
        self.assertEqual(h["resign_command"][:3], ["codesign", "--force", "--sign"])
        self.assertEqual(h["required_macho_resigned"], ["ghc"])
        self.assertTrue(h["verify_after"]["valid"])
        self.assertNotEqual(h["dup_sha256_before_resign"], h["dup_sha256_after_resign"])
        self.assertNotIn(str(PRESERVED), h["dup_ghc"])

    def test_dummy_and_empty_hi_byte_identical_opt_P_fingerprint0(self) -> None:
        orig_d = EV / "probes/orig/Dummy.hi"
        copy_d = EV / "probes/repaired-copy/Dummy.hi"
        self.assertEqual(
            _sha256(orig_d),
            "3f1508ecd3a37ae0495052b71bcc8ebe849cd248533802e911ede376d6950605",
        )
        self.assertEqual(_sha256(orig_d), _sha256(copy_d))
        orig_e = EV / "probes/orig/Empty.hi"
        copy_e = EV / "probes/repaired-copy/Empty.hi"
        self.assertEqual(
            _sha256(orig_e),
            "14518061995164eeb9a8a7d9789f87e2e65de0741be9c7595ff0c82369b02934",
        )
        self.assertEqual(_sha256(orig_e), _sha256(copy_e))
        dump_o = (EV / "probes/orig/Dummy.hi.iface.txt").read_text(encoding="utf-8")
        dump_c = (EV / "probes/repaired-copy/Dummy.hi.iface.txt").read_text(encoding="utf-8")
        self.assertIn("flags: fingerprint: 75f4fa6257601e31c86d08729aa96f93", dump_o)
        self.assertIn("flags: fingerprint: 75f4fa6257601e31c86d08729aa96f93", dump_c)
        self.assertIn("(00000000000000000000000000000000) []", dump_o)
        self.assertIn("(00000000000000000000000000000000) []", dump_c)
        self.assertIn("src hash: a0ab9e4268aa5e2cdb9ebff5488d04c5", dump_o)
        self.assertNotIn("no detailed info", dump_o)
        self.assertNotIn("no detailed info", dump_c)
        diff = json.loads((EV / "decoded/ifacedynflags-diff.json").read_text(encoding="utf-8"))
        dummy = next(x for x in diff["decoded"] if x["module"] == "Dummy.hi")
        self.assertTrue(dummy["all_ifacedynflags_equal"])
        self.assertTrue(dummy["flags_equal"])
        self.assertTrue(dummy["opt_P_fingerprint_equal"])
        self.assertTrue(dummy["hi_bytes_equal"])
        self.assertIsNone(dummy["first_differing_ifacedynflags_member"])
        orig = json.loads((EV / "probes/orig/Dummy-compile.json").read_text(encoding="utf-8"))
        copy = json.loads((EV / "probes/repaired-copy/Dummy-compile.json").read_text(encoding="utf-8"))
        self.assertEqual(orig["rc"], 0)
        self.assertEqual(copy["rc"], 0)
        self.assertEqual(orig["argv"][1:], copy["argv"][1:])
        self.assertEqual(orig["env_sha256"], copy["env_sha256"])
        self.assertIn("-fwrite-if-self-recomp-flags", orig["argv"])
        self.assertIn("/cabal-store/stage1/", orig["argv"][0])
        self.assertIn("dup-stage1-resign-9zx9g6p3", copy["argv"][0])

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
        self.assertIn("tests.provenance.test_stage1_codesign_repair", makefile)
        readme = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("No live-recipe proposal", readme)
        self.assertIn("byte-for-byte unchanged", readme)

    def test_isolated_review_must_not_complete_or_start_e6_e7(self) -> None:
        review = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T101200Z-0020-stage1-codesign-repair-review"
        )
        readme = (review / "README.md").read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", readme)
        report = json.loads((review / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["run_id"], "0020-stage1-codesign-repair-review")
        self.assertEqual(
            report["base_commit"],
            "e27c8247c1383d1dd2514427139c8b85430e6b5d",
        )
        self.assertIsNone(report["final_commit"])
        self.assertFalse(report["children_active"])
        self.assertIn("e6_may_proceed=false", report["summary"])
        self.assertIn("e7_may_proceed=false", report["summary"])
        verify = json.loads(
            (review / "coordinator-verify.json").read_text(encoding="utf-8")
        )
        self.assertFalse(verify["e6_may_proceed"])
        self.assertFalse(verify["e7_may_proceed"])
        self.assertFalse(verify["goal_0020_may_complete"])
        self.assertTrue(verify["original_copy_unchanged"])
        self.assertTrue(verify["dummy_hi_bytes_equal"])
        self.assertFalse(verify["opt_P_differs"])
        self.assertTrue(verify["re_sign_is_forensic_enablement_not_recipe"])
        self.assertEqual(
            verify["nix_native_ghc_sha256"],
            "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67",
        )


if __name__ == "__main__":
    unittest.main()
