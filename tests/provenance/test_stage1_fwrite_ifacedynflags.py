#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 093500Z stage1 fwrite IfaceDynFlags probes.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
E6/E7 remain forbidden. No live-recipe proposal. Copy compile SIGKILL.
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
EV = ROOT / "oracle/0001/evidence/2026-08-21T093500Z-0020-stage1-fwrite-ifacedynflags"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class Stage1FwriteIfaceDynFlagsTests(unittest.TestCase):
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
        self.assertFalse(meas["facts"]["check_stage2_ghc_executed"])
        self.assertFalse(meas["facts"]["e6_started"])
        self.assertFalse(meas["facts"]["e7_started"])

    def test_no_live_recipe_proposal(self) -> None:
        conc = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertIsNone(conc["live_recipe_proposal"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["e7_may_proceed"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertFalse(conc["goal_0001_may_unblock"])
        self.assertFalse(conc["two_sided_ifacedynflags_diff"])
        self.assertTrue(conc["orig_opt_P_is_fingerprint0"])
        self.assertFalse(conc["info_diffs_are_ifacedynflags_members"])
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("No live-recipe proposal", proposal)
        self.assertIn("forbidden", proposal.lower())

    def test_copy_compile_sigkill_orig_fwrite_dummy(self) -> None:
        copy = json.loads((EV / "probes/copy/compile.json").read_text(encoding="utf-8"))
        orig = json.loads((EV / "probes/orig/compile.json").read_text(encoding="utf-8"))
        self.assertEqual(orig["rc"], 0)
        self.assertTrue(orig["hi_exists"])
        self.assertEqual(copy["rc"], -9)
        self.assertEqual(copy["signal"], 9)
        self.assertFalse(copy["hi_exists"])
        self.assertEqual(copy.get("stdout") or "", "")
        self.assertEqual(copy.get("stderr") or "", "")
        self.assertFalse(copy["timeout"])
        self.assertEqual(orig["argv"][1:], copy["argv"][1:])
        self.assertEqual(orig["env_sha256"], copy["env_sha256"])
        self.assertNotEqual(orig["argv"][0], copy["argv"][0])
        self.assertIn("-fwrite-if-self-recomp-flags", orig["argv"])
        self.assertIn("/cabal-store/stage1/", orig["argv"][0])
        self.assertIn("/cabal-store/stage1/", copy["argv"][0])
        dummy = (EV / "probes/orig/Dummy.hi")
        self.assertTrue(dummy.is_file())
        self.assertFalse((EV / "probes/copy/Dummy.hi").exists())
        self.assertEqual(
            _sha256(dummy),
            "f4845cfc75c6f82a06cad34b268cbcb598a0578b2a6224421a0cefd8639931f4",
        )

    def test_orig_stored_opt_P_is_fingerprint0(self) -> None:
        dump = (EV / "probes/orig/Dummy.hi.iface.txt").read_text(encoding="utf-8")
        self.assertIn("flags: fingerprint: 25e3214229b542e9edb28f95b38334a8", dump)
        self.assertIn("src hash: a0ab9e4268aa5e2cdb9ebff5488d04c5", dump)
        self.assertIn("(00000000000000000000000000000000) []", dump)
        self.assertNotIn("no detailed info", dump)
        self.assertIn("Opt_ObjectDeterminism", dump)
        dyn = json.loads(
            (EV / "decoded/orig-dummy-ifacedynflags.json").read_text(encoding="utf-8")
        )
        self.assertTrue(dyn["has_detailed"])
        self.assertEqual(dyn["opt_P_signature"], "(00000000000000000000000000000000) []")
        self.assertEqual(dyn["src"], "a0ab9e4268aa5e2cdb9ebff5488d04c5")

    def test_info_diffs_are_topdir_paths_not_opt_P(self) -> None:
        info = json.loads((EV / "decoded/info-diff.json").read_text(encoding="utf-8"))
        self.assertEqual(info["n_keys"], 95)
        self.assertEqual(info["n_value_diffs"], 3)
        keys = {d["key"] for d in info["diffs"]}
        self.assertEqual(keys, {"unlit command", "LibDir", "Global Package DB"})
        orig_info = (EV / "probes/orig/info.txt").read_text(encoding="utf-8")
        copy_info = (EV / "probes/copy/info.txt").read_text(encoding="utf-8")
        self.assertIn(
            '("Haskell CPP flags","-E -undef -traditional -Wno-invalid-pp-token -Wno-unicode -Wno-trigraphs")',
            orig_info,
        )
        self.assertIn(
            '("Haskell CPP flags","-E -undef -traditional -Wno-invalid-pp-token -Wno-unicode -Wno-trigraphs")',
            copy_info,
        )
        self.assertIn(
            '("C compiler flags","--target=arm64-apple-darwin -Qunused-arguments")',
            orig_info,
        )
        self.assertIn(
            '("C compiler flags","--target=arm64-apple-darwin -Qunused-arguments")',
            copy_info,
        )
        self.assertEqual(
            _sha256(EV / "probes/orig/settings"),
            _sha256(EV / "probes/copy/settings"),
        )
        src = (EV / "sources/GHC.Settings.IO.toolSettings_opt_P_fingerprint.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("toolSettings_opt_P       = []", src)
        self.assertIn("toolSettings_opt_P_fingerprint   = fingerprint0", src)
        self.assertIn("toolSettings_opt_c       = cc_args", src)

    def test_copy_version_succeeds_and_stage2_not_executed(self) -> None:
        ver = json.loads((EV / "probes/copy/version.json").read_text(encoding="utf-8"))
        self.assertEqual(ver["rc"], 0)
        self.assertIn("9.14", ver["stdout"])
        run = (EV / "run_probes.py").read_text(encoding="utf-8")
        self.assertIn("Does not execute COPY/bin/ghc", run)
        self.assertIn("S1_REL", run)
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["facts"]["check_stage2_ghc_executed"])

    def test_interrupted_not_a_pair(self) -> None:
        note = (EV / "interrupted/README.md").read_text(encoding="utf-8")
        self.assertIn("not a comparison pair", note.lower())
        hashes = json.loads((EV / "interrupted/hashes.json").read_text(encoding="utf-8"))
        self.assertTrue(hashes["not_a_pair"])
        err = (EV / "interrupted/od.err").read_text(encoding="utf-8")
        self.assertIn("GHC.Internal.Bignum.Integer", err)
        orig_s1 = (EV / "interrupted/Dummy-orig-stage1.iface.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn("(00000000000000000000000000000000) []", orig_s1)
        self.assertIn("src hash: a0ab9e4268aa5e2cdb9ebff5488d04c5", orig_s1)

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
        self.assertIn("tests.provenance.test_stage1_fwrite_ifacedynflags", makefile)
        readme = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("No live-recipe proposal", readme)
        self.assertIn("SIGKILL", readme)

    def test_isolated_review_must_not_complete_or_start_e6_e7(self) -> None:
        review = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T094400Z-0020-stage1-fwrite-ifacedynflags-review"
        )
        readme = (review / "README.md").read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", readme)
        report = json.loads((review / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["run_id"], "0020-stage1-fwrite-ifacedynflags-review")
        self.assertEqual(
            report["base_commit"],
            "b6688223fb30bf536cd1293955f9bbeb71d86b61",
        )
        self.assertIsNone(report["final_commit"])
        self.assertFalse(report["children_active"])
        self.assertIn("e6_may_proceed=false", report["summary"])
        self.assertIn("e7_may_proceed=false", report["summary"])
        self.assertIn("MUST NOT complete Goal 0020", report["summary"])
        verify = json.loads(
            (review / "coordinator-verify.json").read_text(encoding="utf-8")
        )
        self.assertFalse(verify["e6_may_proceed"])
        self.assertFalse(verify["e7_may_proceed"])
        self.assertFalse(verify["goal_0020_may_complete"])
        self.assertFalse(verify["live_recipe_edited"])
        self.assertEqual(verify["copy_compile_signal"], 9)
        self.assertTrue(verify["orig_opt_P_is_fingerprint0"])
        self.assertFalse(verify["two_sided_ifacedynflags_diff"])
        self.assertEqual(
            verify["nix_native_ghc_sha256"],
            "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67",
        )


if __name__ == "__main__":
    unittest.main()
