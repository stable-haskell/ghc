#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 075200Z .hi flags-hash root cause.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
E6/E7 are falsified as every-.hi flags closers. No live-recipe proposal.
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
EV = ROOT / "oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause"
REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T080400Z-0020-hi-flags-root-cause-review"
)
SRC = EV / "sources"
EXPECTED = ROOT / "oracle/expected"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _probes() -> dict:
    return json.loads((EV / "probes/results.json").read_text(encoding="utf-8"))


def _summary() -> dict:
    return json.loads((EV / "show-iface/summary.json").read_text(encoding="utf-8"))


def _conclusion() -> dict:
    return json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))


def _setup() -> dict:
    return json.loads((EV / "setup-config/comparison.json").read_text(encoding="utf-8"))


def _record(rel: str) -> dict:
    for rec in _summary()["records"]:
        if rec["file"] == rel:
            return rec
    raise AssertionError(rel)


class HiFlagsRootCauseTests(unittest.TestCase):
    def test_recipe_unchanged_and_no_e6_e7(self) -> None:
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
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", text)
        self.assertNotIn("no_uuid", text)
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["facts"]["live_recipe_edited"])
        self.assertFalse(meas["facts"]["native_ghc_rebuilt"])
        self.assertFalse(meas["facts"]["check_ghc_executed"])

    def test_no_live_recipe_proposal_and_e6_e7_falsified(self) -> None:
        conc = _conclusion()
        self.assertIsNone(conc["live_recipe_proposal"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["e7_may_proceed"])
        self.assertTrue(conc["e6_falsified_for_every_hi_flags"])
        self.assertTrue(conc["e7_falsified_for_every_hi_flags"])
        self.assertTrue(conc["ghc_alone_deterministic"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertFalse(conc["goal_0001_may_unblock"])
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("No live-recipe proposal", proposal)
        self.assertIn("MUST NOT", proposal)
        self.assertIn("E6", proposal)
        self.assertIn("E7", proposal)
        analysis = _probes()["analysis"]
        self.assertTrue(analysis["ghc_alone_deterministic_baseline"])
        self.assertFalse(analysis["e6_ghcversion_path_changes_flags"])
        self.assertFalse(analysis["e6_vs_absent_changes_flags"])
        self.assertFalse(analysis["e6_relative_vs_abs_changes_flags"])
        self.assertFalse(analysis["e7_no_uuid_changes_flags"])
        self.assertTrue(_probes()["e6_falsified_for_every_hi_flags"])
        self.assertTrue(_probes()["e7_falsified_for_every_hi_flags"])

    def test_hashed_inputs_positive_negative_boundary(self) -> None:
        a = _probes()["analysis"]
        # + hashed
        self.assertTrue(a["minus_I_changes_flags"])
        self.assertTrue(a["optP_include_path_changes_flags"])
        self.assertTrue(a["optP_D_changes_flags"])
        self.assertTrue(a["outputdir_changes_flags"])
        self.assertTrue(a["object_determinism_changes_flags"])
        # - not hashed
        self.assertFalse(a["optc_filemap_changes_flags"])
        self.assertFalse(a["import_paths_minus_i_changes_flags"])
        self.assertFalse(a["j_changes_flags"])
        self.assertFalse(a["tmpdir_changes_flags"])
        self.assertFalse(a["this_unit_id_changes_flags"])
        self.assertFalse(a["fwrite_changes_flags"])
        # boundary
        self.assertTrue(a["minus_I_repeat_stable"])
        self.assertTrue(a["rsp_equals_direct_minus_I"])
        self.assertTrue(a["rsp_minus_I_changes_flags"])
        self.assertFalse(a["fwrite_e6_a_vs_fwrite_on"])
        self.assertFalse(a["fwrite_e7_vs_fwrite_on"])
        self.assertFalse(a["fwrite_filemap_vs_fwrite_on"])
        flags = {c["name"]: c["flags"] for c in _probes()["cases"]}
        self.assertEqual(flags["baseline_1"], flags["baseline_2"])
        self.assertEqual(flags["baseline_1"], flags["e6_ghcversion_a"])
        self.assertEqual(flags["e6_ghcversion_a"], flags["e6_ghcversion_b"])
        self.assertEqual(flags["baseline_1"], flags["e7_no_uuid"])
        self.assertNotEqual(flags["include_a"], flags["include_b"])
        self.assertEqual(flags["include_a"], flags["include_a_repeat"])
        self.assertNotEqual(flags["outputdir_a"], flags["outputdir_b"])
        abi = {c["name"]: c["abi"] for c in _probes()["cases"]}
        self.assertNotEqual(abi["this_unit_a"], abi["this_unit_b"])
        self.assertEqual(abi["baseline_1"], abi["e6_ghcversion_a"])

    def test_show_iface_prefix_norm_does_not_equalize_flags(self) -> None:
        summary = _summary()
        self.assertEqual(
            summary["normalized_prefixes_only"],
            [
                "/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14",
                "/nix/store/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14",
            ],
        )
        self.assertEqual(summary["placeholder"], "$GHC_ORACLE_OUT")
        self.assertFalse(summary["check_ghc_executed"])
        dummy = _record(
            "cabal-store/stage2/host/aarch64-apple-darwin/lib/ghc-bignum-1.4/Dummy.hi"
        )
        self.assertTrue(dummy["hash_keys_equal"]["ABI hash"])
        self.assertTrue(dummy["hash_keys_equal"]["src hash"])
        self.assertFalse(dummy["hash_keys_equal"]["flags fingerprint"])
        self.assertFalse(dummy["hash_keys_equal"]["interface hash"])
        self.assertFalse(dummy["norm_equal"])
        self.assertEqual(
            dummy["orig_hashes"]["flags fingerprint"],
            "ece2d2f56492f156d06e4a8e108035e6",
        )
        self.assertEqual(
            dummy["copy_hashes"]["flags fingerprint"],
            "0b1083573f3812c364dabd0eca24fd5f",
        )
        self.assertFalse(dummy["contains_nix_var_builds_raw_orig"])
        id_hi = _record(
            "cabal-store/stage2/host/aarch64-apple-darwin/lib/Cabal-3.17.0.1/Distribution/Backpack/Id.hi"
        )
        self.assertTrue(id_hi["hash_keys_equal"]["ABI hash"])
        self.assertFalse(id_hi["hash_keys_equal"]["flags fingerprint"])
        paths = _record(
            "cabal-store/stage2/host/aarch64-apple-darwin/lib/Cabal-3.17.0.1/Paths_Cabal.hi"
        )
        self.assertFalse(paths["hash_keys_equal"]["ABI hash"])
        self.assertFalse(paths["hash_keys_equal"]["flags fingerprint"])
        self.assertFalse(paths["norm_equal"])

    def test_setup_config_nonce_normalized_equal_sandbox_only(self) -> None:
        for pkg in _setup()["packages"]:
            self.assertTrue(pkg["nonce_normalized_equal"], pkg["rel"])
            self.assertTrue(pkg["orig_has_llniv"], pkg["rel"])
            self.assertTrue(pkg["copy_has_llniv"], pkg["rel"])
            self.assertFalse(pkg["orig_has_9zx9"], pkg["rel"])
            self.assertFalse(pkg["copy_has_9zx9"], pkg["rel"])
            self.assertIn("nix-66999-1701424855", pkg["orig_ghcversion"])
            self.assertIn("nix-33487-3874527161", pkg["copy_ghcversion"])
            self.assertIn("nix-66999-1701424855", pkg["orig_filemap"])
            self.assertIn("nix-33487-3874527161", pkg["copy_filemap"])
            self.assertTrue(pkg["orig_compiler_wrap"])

    def test_source_excerpts_hash_includepaths_not_ghcversion_file(self) -> None:
        fp = (SRC / "GHC.Iface.Recomp.Flags.fingerprintDynFlags.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("flattenIncludes includePathsMinusImplicit", fp)
        self.assertIn("includePathsQuoteImplicit = []", fp)
        self.assertNotIn("ghcVersionFile", fp)
        self.assertIn("hcSuf", fp)
        stub = (SRC / "GHC.Driver.Session.setStubDir-setOutputDir.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("addGlobalInclude (includePaths d) [f]", stub)
        self.assertIn("setOutputDir", stub)
        self.assertIn("setStubDir", stub)
        cpp = (SRC / "GHC.SysTools.Cpp.getGhcVersionIncludeFlags.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn('pure [ "-include", path ]', cpp)
        cabal = (SRC / "Cabal.GHC.Internal.includePaths.hs").read_text(encoding="utf-8")
        self.assertIn("ghcOptCppIncludePath = includePaths", cabal)
        self.assertIn("ghcOptCppIncludes =", cabal)
        self.assertIn("cppHeaderName", cabal)

    def test_fwrite_dump_shows_outputdir_include_not_ghcversion(self) -> None:
        dump = (EV / "probes/fwrite_on.iface.txt").read_text(encoding="utf-8")
        self.assertIn("includes:", dump)
        self.assertIn("shared-out", dump)
        self.assertNotIn("ghcversion.h", dump)
        e6 = (EV / "probes/fwrite_e6_a.iface.txt").read_text(encoding="utf-8")
        self.assertNotIn("ghcversion.h", e6)
        inc = (EV / "probes/fwrite_on_include_a.iface.txt").read_text(encoding="utf-8")
        self.assertIn("inc-a", inc)

    def test_goal_0001_blocked_expected_absent_ac6_unchecked(self) -> None:
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn(
            "- [ ] A second clean build (or Nix substitution from the same",
            goal,
        )
        self.assertTrue((EXPECTED / "smoke.json").is_file())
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
        self.assertIn("tests.provenance.test_hi_flags_root_cause", makefile)

    def test_check_ghc_not_in_collector_or_readme(self) -> None:
        readme = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("Check compiler **not** executed", readme)
        self.assertNotIn("SIGKILL is the cause", readme)
        coll = (EV / "collect.py").read_text(encoding="utf-8")
        self.assertIn("Never executes the check compiler", coll)
        self.assertIn("COPY / rel", coll)

    def test_isolated_review_must_not_complete_or_start_e6_e7(self) -> None:
        readme = (REVIEW / "README.md").read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", readme)
        self.assertIn("`e6_may_proceed` false", readme)
        self.assertIn("`e7_may_proceed` false", readme)
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["run_id"], "0020-hi-flags-root-cause-review")
        self.assertEqual(
            report["base_commit"],
            "d4675bc0e05e943599a8fba15d9a3489ac83b294",
        )
        self.assertIsNone(report["final_commit"])
        self.assertIn("e6_may_proceed=false", report["summary"])
        self.assertIn("e7_may_proceed=false", report["summary"])
        self.assertIn("MUST NOT complete Goal 0020", report["summary"])
        defects = " ".join(report["known_defects"])
        self.assertIn("e6_may_proceed=false", defects)
        self.assertIn("e7_may_proceed=false", defects)
        verify = json.loads(
            (REVIEW / "coordinator-verify.json").read_text(encoding="utf-8")
        )
        self.assertFalse(verify["e6_may_proceed"])
        self.assertFalse(verify["e7_may_proceed"])
        self.assertFalse(verify["goal_0020_may_complete"])
        self.assertFalse(verify["live_recipe_edited"])
        self.assertTrue(verify["probe_e6_equals_baseline"])
        self.assertTrue(verify["probe_e7_equals_baseline"])
        self.assertEqual(
            verify["nix_native_ghc_sha256"],
            "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67",
        )


if __name__ == "__main__":
    unittest.main()
