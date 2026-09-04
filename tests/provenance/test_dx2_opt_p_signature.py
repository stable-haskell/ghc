#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""DX2 P-DIAG-OPT-P-SIGNATURE characterization.

No compiler build. No live-recipe edit. E6/E7 stay forbidden.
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
FLAKE_LOCK = ROOT / "flake.lock"
EV = ROOT / "oracle/0001/evidence/2026-08-21T144500Z-0020-dx2-opt-p-signature"
E6 = ROOT / "oracle/0001/evidence/2026-08-21T075200Z-0020-hi-flags-root-cause"
DX1_RUN = ROOT / "oracle/0001/evidence/2026-08-21T133000Z-0020-dx1-stage2-fwrite-run"
PRE_PDET_NIX_SHA = "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67"
DX1_WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
PIN_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
FP0 = "(00000000000000000000000000000000) []"
IDENT_SIG = "(6460846d8b7714fe84f79ac41fdd5be8) []"
NEG_SIG = "(c0bbbbe42271aa8ede726e071fccbc41) []"
DUMMY_SRC = "a0ab9e4268aa5e2cdb9ebff5488d04c5"
STAGE1 = (
    "/nix/store/y7gqq93dpg27p2iz0svnhahbgqhrhq2y-ghc-jvm-native-oracle-9.14"
    "/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _conc() -> dict:
    return json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))


def _decoded() -> dict:
    return json.loads(
        (EV / "decoded/ifacedynflags.json").read_text(encoding="utf-8")
    )


def _hyp() -> dict:
    return json.loads((EV / "hypothesis.json").read_text(encoding="utf-8"))


class Dx2OptPSignatureTests(unittest.TestCase):
    def test_live_recipe_unchanged_no_e6_e7(self) -> None:
        self.assertNotEqual(_sha256(NIX), PRE_PDET_NIX_SHA)
        self.assertNotEqual(_sha256(WRAPPER), DX1_WRAP_SHA)
        nix = NIX.read_text(encoding="utf-8")
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("Do not add E6-E7", nix)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", nix)
        self.assertNotIn("no_uuid", nix)
        self.assertIn("Do not add E6-E7 knobs", wrap)
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["facts"]["live_recipe_edited"])
        self.assertFalse(meas["facts"]["native_ghc_rebuilt"])
        self.assertFalse(meas["facts"]["check_ghc_executed"])
        self.assertFalse(meas["facts"]["e6_started"])
        self.assertFalse(meas["facts"]["e7_started"])
        self.assertEqual(meas["compiler"], STAGE1)

    def test_source_addGhcVersionFile_does_not_call_addOptP(self) -> None:
        gv = (EV / "sources/GHC.Driver.Session.addGhcVersionFile.hs").read_text(
            encoding="utf-8"
        )
        optp = (EV / "sources/GHC.Driver.Session.addOptP.hs").read_text(
            encoding="utf-8"
        )
        sig = (EV / "sources/GHC.Driver.Session.opt_P_signature.hs").read_text(
            encoding="utf-8"
        )
        pipe = (
            EV / "sources/GHC.SysTools.Cpp.getGhcVersionIncludeFlags.hs"
        ).read_text(encoding="utf-8")
        pic = (EV / "sources/GHC.Driver.Session.picPOpts.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("ghcVersionFile = Just f", gv)
        self.assertNotIn("addOptP", gv)
        self.assertIn("toolSettings_opt_P_fingerprint = fingerprintStrings", optp)
        self.assertIn("toolSettings_opt_P_fingerprint $ toolSettings dflags", sig)
        self.assertIn('pure [ "-include", path ]', pipe)
        self.assertIn('["-U__PIC__", "-D__PIC__"]', pic)
        self.assertIn(PIN_REV, gv)
        self.assertIn(PIN_REV, optp)

    def test_ident_nonzero_matches_dx1_dummy_src(self) -> None:
        d = _decoded()
        self.assertEqual(d["ident_1"]["cpp_signature"], IDENT_SIG)
        self.assertEqual(d["ident_2"]["cpp_signature"], IDENT_SIG)
        self.assertNotEqual(IDENT_SIG, FP0)
        self.assertEqual(d["ident_1"]["src"], DUMMY_SRC)
        dx1 = (DX1_RUN / "dumps/first/Dummy_bignum.hi.iface.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn(f"src hash: {DUMMY_SRC}", dx1)
        ident = (EV / "probes/ident_1/Dummy.hi.iface.txt").read_text(encoding="utf-8")
        self.assertIn(f"signature:\n             {IDENT_SIG}", ident)
        self.assertNotIn("no detailed info", ident)
        self.assertIn("Opt_ObjectDeterminism", ident)

    def test_A_B_C_rsp_do_not_change_cpp_signature(self) -> None:
        """− ghcversion-file path/contents/omit; + ident repeat."""
        d = _decoded()
        conc = _conc()
        for name in (
            "ident_1",
            "ident_2",
            "A_path_a",
            "A_path_b",
            "B_contents_base",
            "B_contents_alt",
            "C_omit",
            "rsp_optP",
        ):
            self.assertEqual(d[name]["cpp_signature"], IDENT_SIG, name)
            self.assertEqual(d[name]["src"], DUMMY_SRC, name)
        self.assertFalse(conc["A_path_changes_cpp_signature"])
        self.assertFalse(conc["B_contents_change_cpp_signature"])
        self.assertTrue(conc["C_omit_equals_ident"])
        self.assertTrue(conc["rsp_equals_ident"])
        a = json.loads((EV / "probes/A_path_a/argv.json").read_text(encoding="utf-8"))
        b = json.loads((EV / "probes/A_path_b/argv.json").read_text(encoding="utf-8"))
        self.assertTrue(any(x.startswith("-ghcversion-file=") and "sandbox-a" in x for x in a))
        self.assertTrue(any(x.startswith("-ghcversion-file=") and "sandbox-b" in x for x in b))
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            meas["file_hashes"]["gv_a"], meas["file_hashes"]["gv_b"]
        )
        self.assertNotEqual(
            meas["file_hashes"]["ghcversion.h"],
            meas["file_hashes"]["ghcversion.alt.h"],
        )

    def test_NEG_optP_path_changes_signature_nooptP_is_fingerprint0(self) -> None:
        """+ hashed -optP path; − E6-negative replay without -optP."""
        d = _decoded()
        conc = _conc()
        self.assertEqual(d["NEG_optP_path"]["cpp_signature"], NEG_SIG)
        self.assertNotEqual(NEG_SIG, IDENT_SIG)
        self.assertEqual(d["NEG_optP_path"]["src"], DUMMY_SRC)
        self.assertTrue(conc["NEG_optP_path_changes_cpp_signature"])
        self.assertEqual(d["nooptP_gv_a"]["cpp_signature"], FP0)
        self.assertEqual(d["nooptP_gv_b"]["cpp_signature"], FP0)
        self.assertTrue(conc["nooptP_is_fingerprint0"])
        e6 = (E6 / "probes/fwrite_on.iface.txt").read_text(encoding="utf-8")
        self.assertIn(FP0, e6)
        self.assertEqual(conc["e6_fwrite_on_cpp_signature"], FP0)
        self.assertTrue(conc["e6_negative_lacked_optP_include"])
        self.assertTrue(conc["in_situ_condition_covered"])

    def test_preprocessor_v3_pipeline_include_not_hashed(self) -> None:
        v2 = (EV / "probes/verbose_A_v2/compile.stderr.txt").read_text(
            encoding="utf-8"
        )
        self.assertNotIn("systool:hs-cpp", v2)
        v3 = json.loads(
            (EV / "probes/verbose_A_XCPP_v3/preprocessor.json").read_text(
                encoding="utf-8"
            )
        )
        line = (EV / "probes/verbose_A_XCPP_v3/clang-E.txt").read_text(
            encoding="utf-8"
        )
        self.assertTrue(v3["include_cabal_macros"])
        self.assertTrue(v3["include_ghcversion_sandbox"])
        self.assertIn("cabal_macros.h", line)
        self.assertIn("sandbox/source/rts/include/ghcversion.h", line)
        self.assertIn("clang -E", line)
        # XCPP changes flags fingerprint via exts, not the cpp signature.
        d = _decoded()
        self.assertEqual(d["verbose_A_XCPP_v2"]["cpp_signature"], IDENT_SIG)
        self.assertNotEqual(d["verbose_A_XCPP_v2"]["flags"], d["ident_1"]["flags"])

    def test_ci_pattern_is_absolute_curdir_not_reproducibility(self) -> None:
        ci = json.loads((EV / "ci-ghcversion-file.json").read_text(encoding="utf-8"))
        self.assertTrue(ci["makefile_is_absolute_curdir"])
        self.assertEqual(
            ci["ci_job_85750584380"],
            "/Users/runner/work/ghc/ghc/rts/include/ghcversion.h",
        )
        self.assertIn(
            "/nix/var/nix/builds/",
            ci["dx1_sandbox_example"],
        )
        self.assertTrue(ci["hadrian_is_not_this_pin_driver"])
        self.assertTrue(ci["ci_success_is_not_reproducibility"])
        self.assertFalse(ci["dx1_nix_log_contains_dummy_optP_rsp"])
        mk = (EV / "sources/Makefile.STAGE2-ghcversion-file.mk").read_text(
            encoding="utf-8"
        )
        self.assertIn(
            "NORMALIZE_FP,$(CURDIR)/rts/include/ghcversion.h",
            mk,
        )
        hadrian = (EV / "sources/hadrian.Cabal.ghcVersionH.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn('let h = "rts/include/ghcversion.h"', hadrian)

    def test_no_live_recipe_e6_reopen_or_goal_completion(self) -> None:
        conc = _conc()
        hyp = _hyp()
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertEqual(hyp["experiment"], "DX2 P-DIAG-OPT-P-SIGNATURE")
        self.assertTrue(hyp["not_e6"])
        self.assertTrue(hyp["diagnosis_not_ac6_fix"])
        self.assertFalse(hyp["native_ghc_build"])
        self.assertFalse(hyp["live_recipe_edit"])
        self.assertIsNone(conc["live_recipe_proposal"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["e7_may_proceed"])
        self.assertFalse(conc["e6_reopen_evidence"])
        self.assertFalse(conc["ghcversion_file_hashed_into_opt_P_signature"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertFalse(conc["goal_0001_may_unblock"])
        self.assertIn("Do **not** reopen E6", proposal)
        self.assertNotIn("P-DET-GHCVERSION-REL", proposal)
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
        self.assertIn("tests.provenance.test_dx2_opt_p_signature", makefile)
        lock = json.loads(FLAKE_LOCK.read_text(encoding="utf-8"))
        locked = lock["nodes"]["ghc-src"]["locked"]
        self.assertEqual(locked["rev"], PIN_REV)
        self.assertEqual(locked["owner"], "stable-haskell")
        runner = (EV / "run_probes.py").read_text(encoding="utf-8")
        self.assertIn("d6gjiy0", runner)
        self.assertIn("FORBIDDEN", runner)
        self.assertIn(
            "/nix/store/y7gqq93dpg27p2iz0svnhahbgqhrhq2y-ghc-jvm-native-oracle-9.14",
            runner,
        )
        self.assertIn("cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc", runner)
