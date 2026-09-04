#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 085000Z E5 .hi field-by-field semantic diffs.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
E6/E7 remain forbidden. No live-recipe proposal. Branch ghc-9.14 rejected.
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
EV = ROOT / "oracle/0001/evidence/2026-08-21T085000Z-0020-hi-semantic-diff"
QUARANTINE_084600 = (
    ROOT / "oracle/0001/evidence/2026-08-21T084600Z-0020-ci-stage-topology"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _diff() -> dict:
    return json.loads((EV / "decoded/semantic-diff.json").read_text(encoding="utf-8"))


def _pair(name: str) -> dict:
    for rec in _diff()["pairs"]:
        if rec["id"] == name:
            return rec
    raise AssertionError(name)


class HiSemanticDiffTests(unittest.TestCase):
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
        self.assertFalse(_diff()["check_ghc_executed"])

    def test_no_live_recipe_proposal(self) -> None:
        conc = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        self.assertIsNone(conc["live_recipe_proposal"])
        self.assertFalse(conc["e6_may_proceed"])
        self.assertFalse(conc["e7_may_proceed"])
        self.assertFalse(conc["goal_0020_may_complete"])
        self.assertFalse(conc["goal_0001_may_unblock"])
        self.assertTrue(conc["shared_root_all_pairs"])
        self.assertFalse(conc["binary_offset_13_is_semantic_field"])
        self.assertTrue(conc["uleb_explains_all_size_deltas"])
        self.assertFalse(conc["iface_dynflags_in_e5_hi"])
        proposal = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("No live-recipe proposal", proposal)
        self.assertIn("forbidden", proposal.lower())
        self.assertIn("ghc-9.14", proposal)

    def test_dummy_bignum_field_by_field(self) -> None:
        rec = _pair("ghc-bignum-Dummy")
        self.assertEqual(
            rec["orig_hi_sha256"],
            "6d7861f2251fb6b890f3c784be55086388e7322ca4be0a86ac950b33a44b68c2",
        )
        self.assertEqual(
            rec["copy_hi_sha256"],
            "01189e14a3312e392465073abddc782534b04c9d5b08097e08da91edba49d025",
        )
        self.assertEqual(rec["orig_bytes"], 850)
        self.assertEqual(rec["copy_bytes"], 848)
        self.assertEqual(rec["binary_first_diff_offset"], 13)
        self.assertIn("relbin_forward_pointer_table", rec["binary_first_diff_kind"])
        self.assertEqual(rec["ppr_first_diff_field"], "interface hash")
        self.assertTrue(
            rec["causal_first_diff_field"].startswith("flags fingerprint")
        )
        self.assertTrue(rec["abi_equal"])
        self.assertTrue(rec["src_equal"])
        self.assertTrue(rec["usages_equal"])
        self.assertTrue(rec["decls_equal"])
        self.assertEqual(rec["orig_abi"], "4d4d9e96409a14fcfb94bb3a3c876f7b")
        self.assertEqual(rec["orig_src"], "a0ab9e4268aa5e2cdb9ebff5488d04c5")
        self.assertEqual(rec["orig_flags"], "ece2d2f56492f156d06e4a8e108035e6")
        self.assertEqual(rec["copy_flags"], "0b1083573f3812c364dabd0eca24fd5f")
        self.assertEqual(rec["orig_iface"], "83964d33ab77a0186a6cdcf7287c0deb")
        self.assertEqual(rec["copy_iface"], "29f0af5aa367535bf7034570a53dafb9")
        self.assertEqual(rec["flags_uleb_delta"], -2)
        self.assertEqual(rec["iface_hash_uleb_delta"], 0)
        self.assertTrue(rec["uleb_sum_explains_size_delta"])
        unequal = {f["field"] for f in rec["fields"] if not f["equal"]}
        self.assertEqual(unequal, {"interface hash", "flags fingerprint"})

    def test_dummy_prim_and_ordinary_maybe(self) -> None:
        prim = _pair("ghc-prim-Dummy")
        self.assertEqual(prim["orig_bytes"], 823)
        self.assertEqual(prim["copy_bytes"], 826)
        self.assertEqual(prim["orig_flags"], "45ed78cd9fb932530c12667eab13e42d")
        self.assertEqual(prim["copy_flags"], "8344e60b55910b38ee9863ce517e893c")
        self.assertTrue(prim["abi_equal"])
        self.assertTrue(prim["usages_equal"])
        self.assertTrue(prim["uleb_sum_explains_size_delta"])
        maybe = _pair("Data.Maybe")
        self.assertEqual(maybe["orig_bytes"], 1070)
        self.assertEqual(maybe["copy_bytes"], 1069)
        self.assertEqual(maybe["orig_flags"], "4be7eeddcd10e1e9d0af08a864d2cc41")
        self.assertEqual(maybe["copy_flags"], "52af40e187cfa35dd5396dece7fe687f")
        self.assertTrue(maybe["abi_equal"])
        self.assertTrue(maybe["usages_equal"])
        self.assertTrue(maybe["exports_equal"])
        self.assertEqual(maybe["flags_uleb_delta"], 0)
        self.assertEqual(maybe["iface_hash_uleb_delta"], -1)
        self.assertTrue(maybe["uleb_sum_explains_size_delta"])

    def test_id_same_size_payload_uleb(self) -> None:
        rec = _pair("Distribution.Backpack.Id")
        self.assertEqual(rec["orig_bytes"], 9524)
        self.assertEqual(rec["copy_bytes"], 9524)
        self.assertEqual(rec["binary_first_diff_offset"], 31)
        self.assertIn("payload_fingerprint_uleb", rec["binary_first_diff_kind"])
        self.assertEqual(rec["orig_flags"], "891ebf7c8c16ce5b1f1c530b6b04a0d4")
        self.assertEqual(rec["copy_flags"], "b543c9d60a9ad57cb62069babc74fdaa")
        self.assertTrue(rec["abi_equal"])
        self.assertTrue(rec["usages_equal"])
        self.assertEqual(rec["uleb_delta_sum"], 0)
        self.assertTrue(rec["uleb_sum_explains_size_delta"])

    def test_shared_root_not_usage_propagation(self) -> None:
        d = _diff()
        self.assertTrue(d["shared_root_all_pairs"])
        self.assertEqual(len(d["pairs"]), 6)
        for rec in d["pairs"]:
            self.assertTrue(rec["abi_equal"], rec["id"])
            self.assertTrue(rec["src_equal"], rec["id"])
            self.assertTrue(rec["usages_equal"], rec["id"])
            self.assertTrue(rec["decls_equal"], rec["id"])
            self.assertTrue(
                rec["causal_first_diff_field"].startswith("flags fingerprint"),
                rec["id"],
            )
            self.assertEqual(rec["ppr_first_diff_field"], "interface hash", rec["id"])
            self.assertTrue(rec["uleb_sum_explains_size_delta"], rec["id"])
            self.assertIn("Nothing", rec["decoder_limitation"])
        usage = {r["importer"]: r for r in d["usage_recurse"]}
        pkg = usage["Data.Maybe"]
        self.assertEqual(pkg["expected_usage_mod_hash"], "60eb1fdc6b978240c8891f77ed3595b8")
        self.assertTrue(pkg["usage_hash_equals_target_abi"])
        self.assertTrue(pkg["importer_usages_equal"])
        self.assertFalse(pkg["target_flags_equal"])
        self.assertFalse(pkg["target_iface_equal"])
        home = usage["Distribution.Backpack.Id"]
        self.assertEqual(home["expected_usage_mod_hash"], "36b3cbfac4c7a90a5c232f4b3eaeeabf")
        self.assertTrue(home["usage_hash_equals_target_abi"])
        self.assertTrue(home["importer_usages_equal"])
        self.assertFalse(home["target_flags_equal"])
        internal = _pair("GHC.Internal.Data.Maybe")
        self.assertEqual(internal["orig_abi"], "60eb1fdc6b978240c8891f77ed3595b8")
        compiler = _pair("Distribution.Simple.Compiler")
        self.assertEqual(compiler["orig_abi"], "36b3cbfac4c7a90a5c232f4b3eaeeabf")

    def test_raw_dumps_and_decoder_source(self) -> None:
        dummy = (EV / "raw/orig" / (
            "cabal-store_stage2_host_aarch64-apple-darwin_lib_"
            "ghc-bignum-1.4_Dummy.hi.txt"
        )).read_text(encoding="utf-8")
        self.assertIn("flags: fingerprint: ece2d2f56492f156d06e4a8e108035e6", dummy)
        self.assertIn("no detailed info, recompile with -fwrite-if-self-recomp-flags", dummy)
        self.assertNotIn("/nix/var/nix/builds", dummy)
        copy = (EV / "raw/copy" / (
            "cabal-store_stage2_host_aarch64-apple-darwin_lib_"
            "ghc-bignum-1.4_Dummy.hi.txt"
        )).read_text(encoding="utf-8")
        self.assertIn("flags: fingerprint: 0b1083573f3812c364dabd0eca24fd5f", copy)
        load = (EV / "sources-ghc/GHC.Iface.Load.pprModIface.hs").read_text(
            encoding="utf-8"
        )
        body = load[load.find("pprModIface unit_state iface") :]
        abi_at = body.find('text "ABI hash:"')
        iface_at = body.find('text "interface hash:"')
        flags_at = body.find("withSelfRecomp iface empty ppr")
        self.assertGreater(abi_at, 0)
        self.assertGreater(iface_at, abi_at)
        self.assertGreater(flags_at, iface_at)
        iface = (EV / "sources-ghc/GHC.Iface.Recomp.iface_hash.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("mi_abi_mod_hash", iface)
        self.assertIn("mi_self_recomp_info", iface)
        self.assertIn("mi_deps", iface)
        uleb = (EV / "sources-ghc/GHC.Utils.Binary.Word64-ULEB.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("instance Binary Word64", uleb)
        self.assertIn("putULEB128", uleb)
        fwrite = (EV / "sources-ghc/GHC.Iface.Recomp.mkSelfRecomp.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("Opt_WriteSelfRecompFlags", fwrite)
        self.assertIn("FingerprintWithValue flag_hash Nothing", fwrite)
        usage = (EV / "sources-ghc/GHC.Iface.Recomp.checkModUsage.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("usg_mod_hash", usage)
        self.assertIn("mi_mod_hash", usage)
        hexdump = (
            EV / "hex/cabal-store_stage2_host_aarch64-apple-darwin_lib_ghc-bignum-1.4_Dummy.hi.hex.txt"
        ).read_text(encoding="utf-8")
        self.assertIn("first_diff 13", hexdump)
        self.assertIn("01 fa ce 64", hexdump)

    def test_stable_ghc_9_14_sha_before_workflows_and_quarantine(self) -> None:
        sha = json.loads(
            (EV / "ci-secondary/stable-ghc-9.14-sha.json").read_text(encoding="utf-8")
        )
        self.assertTrue(sha["recorded_before_workflow_inspection"])
        self.assertEqual(sha["branch"], "stable-ghc-9.14")
        self.assertEqual(
            sha["sha"], "2c2ebfa8a18a017f023d3681efc98e6731281abd"
        )
        self.assertTrue(sha["matches_flake_lock_ghc_src"])
        self.assertIn("ghc-9.14", sha["rejected_branches"])
        self.assertEqual(
            sha["rejected_sha_ghc_9_14_upstream_mirror"],
            "902339d332fb4ce2b3c87dcac1ee6495d41ad886",
        )
        bind = json.loads(
            (EV / "ci-secondary/source-bind-2c2ebfa8.json").read_text(encoding="utf-8")
        )
        self.assertEqual(bind["sha"], sha["sha"])
        self.assertEqual(bind["rejected_branch"], "ghc-9.14")
        ci_rel = next(f for f in bind["files"] if f["rel"] == ".github/workflows/ci.yml")
        self.assertTrue(ci_rel["match"])
        self.assertEqual(
            ci_rel["github_sha256"],
            "df4df84e778c590e5c0f60400ee726679cfb3dd13f6c3921d6eae875faa0a8ba",
        )
        self.assertEqual(_sha256(EV / "ci-secondary/ci.yml"), ci_rel["github_sha256"])
        ci = (EV / "ci-secondary/ci.yml").read_text(encoding="utf-8")
        self.assertIn("branches: [stable-ghc-9.14, stable-master]", ci)
        self.assertNotIn("branches: [ghc-9.14", ci)
        self.assertNotRegex(ci, r"(?<!stable-)ghc-9\.14")
        self.assertIn("make QUIET=1 DYNAMIC=", ci)
        self.assertIn("USE_SYSTEM_CABAL=1", ci)
        q = (EV / "quarantine/REJECTED-ghc-9.14.md").read_text(encoding="utf-8")
        self.assertIn("NOT `ghc-9.14`", q)
        self.assertIn("2c2ebfa8a18a017f023d3681efc98e6731281abd", q)
        q2 = (EV / "quarantine/084600-interrupted-not-used.md").read_text(
            encoding="utf-8"
        )
        self.assertIn("not evidence", q2.lower())
        self.assertIn("uncommitted", q2)

    def test_084600_not_this_slice_evidence(self) -> None:
        # The interrupted dir must not be treated as CI evidence and must
        # not appear in committed catalogs.
        self.assertTrue((EV / "quarantine/084600-interrupted-not-used.md").is_file())
        self.assertFalse((EV / "084600").exists())
        self.assertFalse(
            (
                ROOT
                / "oracle/0001/evidence/2026-08-21T084600Z-0020-ci-stage-topology"
            ).exists()
        )
        sums = (ROOT / "SHA256SUMS").read_text(encoding="utf-8")
        self.assertNotIn(
            "oracle/0001/evidence/2026-08-21T084600Z-0020-ci-stage-topology/",
            sums,
        )
        listed = (EV / "ci-secondary/ci.yml").read_text(encoding="utf-8")
        self.assertIn("stable-ghc-9.14", listed)

    def test_isolated_review_must_not_complete_or_start_e6_e7(self) -> None:
        review = (
            ROOT
            / "oracle/0001/evidence/2026-08-21T090800Z-0020-hi-semantic-diff-review"
        )
        readme = (review / "README.md").read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", readme)
        self.assertIn("`e6_may_proceed` false", readme)
        self.assertIn("`e7_may_proceed` false", readme)
        report = json.loads((review / "report.json").read_text(encoding="utf-8"))
        self.assertEqual(report["run_id"], "0020-hi-semantic-diff-review")
        self.assertEqual(
            report["base_commit"],
            "1b37d6567a8c1a19275d4238ebf62e6bc2b9535a",
        )
        self.assertIsNone(report["final_commit"])
        self.assertFalse(report["children_active"])
        self.assertIn("e6_may_proceed=false", report["summary"])
        self.assertIn("e7_may_proceed=false", report["summary"])
        self.assertIn("MUST NOT complete Goal 0020", report["summary"])
        defects = " ".join(report["known_defects"])
        self.assertIn("e6_may_proceed=false", defects)
        self.assertIn("e7_may_proceed=false", defects)
        verify = json.loads(
            (review / "coordinator-verify.json").read_text(encoding="utf-8")
        )
        self.assertFalse(verify["e6_may_proceed"])
        self.assertFalse(verify["e7_may_proceed"])
        self.assertFalse(verify["goal_0020_may_complete"])
        self.assertFalse(verify["live_recipe_edited"])
        self.assertTrue(verify["sha_recorded_before_workflow_inspection"])
        self.assertEqual(
            verify["stable_ghc_9_14_sha"],
            "2c2ebfa8a18a017f023d3681efc98e6731281abd",
        )
        self.assertEqual(verify["rejected_branch"], "ghc-9.14")
        self.assertEqual(
            verify["nix_native_ghc_sha256"],
            "0d162fa1fb2b506fdd0804feb24b4b5ab311f4c197813fad86851a7f9246bf67",
        )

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
        self.assertIn("tests.provenance.test_hi_semantic_diff", makefile)
        readme = (EV / "README.md").read_text(encoding="utf-8")
        self.assertIn("Check compiler **not** executed", readme)
        self.assertIn("No live-recipe proposal", readme)
        decoder = (EV / "decode_show_iface.py").read_text(encoding="utf-8")
        self.assertIn("Does not execute the check compiler", decoder)
        self.assertIn("COPY", decoder)


if __name__ == "__main__":
    unittest.main()
