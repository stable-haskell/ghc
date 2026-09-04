#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""DX3 P-DIAG-OPTP-STRINGS: exact Dummy -optP fingerprints.

No compiler build. No live-recipe edit. E6/E7 stay forbidden.
"""
from __future__ import annotations

import hashlib
import importlib.util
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
EV = ROOT / "oracle/0001/evidence/2026-08-21T160000Z-0020-dx3-optp-strings"
PRE_PDET_NIX_SHA = "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67"
DX1_WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
PIN_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
Y = "/nix/store/y7gqq93dpg27p2iz0svnhahbgqhrhq2y-ghc-jvm-native-oracle-9.14"
D = "/nix/store/d6gjiy0ps6cadg9cxklif8dd7h7752ax-ghc-jvm-native-oracle-9.14"
FIRST_FP = "9711c37daff6e712ea20f13bdb59235e"
CHECK_FP = "b0625122fab652163853820b259a17cb"
DX2_FP = "6460846d8b7714fe84f79ac41fdd5be8"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load_fp():
    spec = importlib.util.spec_from_file_location(
        "dx3fp", EV / "fingerprint_strings.py"
    )
    if spec is None or spec.loader is None:
        raise AssertionError("fingerprint_strings.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _conc() -> dict:
    return json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))


def _cands() -> dict:
    return json.loads((EV / "candidates.json").read_text(encoding="utf-8"))


class Dx3OptPStringsTests(unittest.TestCase):
    def test_live_recipe_unchanged_no_e6_e7(self) -> None:
        self.assertNotEqual(_sha256(NIX), PRE_PDET_NIX_SHA)
        self.assertNotEqual(_sha256(WRAPPER), DX1_WRAP_SHA)
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("Do not add E6-E7", nix)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", nix)
        self.assertNotIn("no_uuid", nix)
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertNotIn("/output/stage2", wrap)
        meas = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(meas["facts"]["live_recipe_edited"])
        self.assertFalse(meas["facts"]["native_ghc_rebuilt"])
        self.assertFalse(meas["facts"]["e6_started"])

    def test_dx2_ident_validates_fingerprintStrings_impl(self) -> None:
        """+ GHC fingerprintStrings matches DX2 ident Dummy path."""
        fp = _load_fp()
        path = (
            "/var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/"
            "dx2-opt-p-rd2tgmbz/shared-out/autogen/cabal_macros.h"
        )
        self.assertEqual(fp.cabal_optp_fingerprint(path), DX2_FP)
        self.assertEqual(
            fp.fingerprint_strings([path, "-include"]),
            DX2_FP,
        )
        # − reversed order
        self.assertNotEqual(
            fp.fingerprint_strings(["-include", path]),
            DX2_FP,
        )

    def test_dummy_first_check_exact_out_paths(self) -> None:
        """+ y7/d6 E2 macros paths; − sandbox paths."""
        fp = _load_fp()
        y = (
            f"{Y}/stage2/build/host/aarch64-apple-darwin/"
            "ghc-bignum-1.4/build/autogen/cabal_macros.h"
        )
        d = (
            f"{D}/stage2/build/host/aarch64-apple-darwin/"
            "ghc-bignum-1.4/build/autogen/cabal_macros.h"
        )
        self.assertEqual(fp.cabal_optp_fingerprint(y), FIRST_FP)
        self.assertEqual(fp.cabal_optp_fingerprint(d), CHECK_FP)
        self.assertNotEqual(FIRST_FP, CHECK_FP)
        s1 = (
            "/nix/var/nix/builds/nix-65628-524483053/source/_build/stage2/"
            "build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen/"
            "cabal_macros.h"
        )
        s2 = (
            "/nix/var/nix/builds/nix-19665-1464732888/source/_build/stage2/"
            "build/host/aarch64-apple-darwin/ghc-bignum-1.4/build/autogen/"
            "cabal_macros.h"
        )
        self.assertNotEqual(fp.cabal_optp_fingerprint(s1), FIRST_FP)
        self.assertNotEqual(fp.cabal_optp_fingerprint(s2), CHECK_FP)
        conc = _conc()
        self.assertEqual(conc["named_first_list"], [y, "-include"])
        self.assertEqual(conc["named_check_list"], [d, "-include"])
        self.assertTrue(conc["exact_full_fingerprint_match_both_sides"])
        self.assertTrue(conc["root_is_out_derived_cabal_macros_path"])
        self.assertFalse(conc["sandbox_paths_match"])
        self.assertTrue(conc["macros_contents_equal"])

    def test_fwrite_dumps_and_includePaths_distinct(self) -> None:
        first = (EV / "fwrite/first_y7.Dummy.hi.iface.txt").read_text(
            encoding="utf-8"
        )
        check = (EV / "fwrite/check_d6.Dummy.hi.iface.txt").read_text(
            encoding="utf-8"
        )
        self.assertIn(f"({FIRST_FP}) []", first)
        self.assertIn(f"({CHECK_FP}) []", check)
        dump = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T133000Z-0020-dx1-stage2-fwrite-run"
            / "dumps/check/Dummy_bignum.hi.iface.txt"
        ).read_text(encoding="utf-8")
        self.assertIn(f"({CHECK_FP}) []", dump)
        self.assertIn("y7gqq93dpg27p2iz0svnhahbgqhrhq2y", dump)
        self.assertNotIn("d6gjiy0ps6cadg9cxklif8dd7h7752ax", dump)
        self.assertTrue(_conc()["includePaths_are_not_optP_strings"])

    def test_also_prim_maybe_paths_cabal(self) -> None:
        fp = _load_fp()
        cands = _cands()
        for row in cands["packages"]:
            self.assertTrue(row["first_exact"], row["module"])
            self.assertTrue(row["check_exact"], row["module"])
            self.assertFalse(row["sandbox_first_exact"], row["module"])
        self.assertFalse(cands["Id"]["single_macros_exact"])
        y = (
            f"{Y}/stage2/build/host/aarch64-apple-darwin/"
            "base-4.22.0.0/build/autogen/cabal_macros.h"
        )
        self.assertEqual(
            fp.cabal_optp_fingerprint(y),
            "fd40a0f41c66d81ab23e8d55264d6397",
        )

    def test_proposal_not_wired_goal_blocked(self) -> None:
        conc = _conc()
        hyp = json.loads((EV / "hypothesis.json").read_text(encoding="utf-8"))
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertEqual(hyp["experiment"], "DX3 P-DIAG-OPTP-STRINGS")
        self.assertFalse(hyp["live_recipe_edit"])
        self.assertTrue(hyp["not_e6"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["e7_may_proceed"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertIn("not wired", proposal.lower())
        self.assertIn("P-DET-OPTP-OUT-STABLE", proposal)
        self.assertNotIn("P-DET-GHCVERSION", proposal)
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-OPTP-OUT-STABLE", wrap)
        self.assertNotIn('exec "{real_ghc}" {OBJDET} {FWRITE}', wrap)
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
        self.assertIn("tests.provenance.test_dx3_optp_strings", makefile)
        lock = json.loads(FLAKE_LOCK.read_text(encoding="utf-8"))
        self.assertEqual(
            lock["nodes"]["ghc-src"]["locked"]["rev"],
            PIN_REV,
        )
        addoptp = (EV / "sources/GHC.Driver.Session.addOptP.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("toolSettings_opt_P_fingerprint = fingerprintStrings", addoptp)
        cabal = (EV / "sources/Cabal.Program.GHC.optP-include.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn('["-optP-include", "-optP" ++ u inc]', cabal)
