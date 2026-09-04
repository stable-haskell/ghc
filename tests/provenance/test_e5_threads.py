#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E5 P-DET-THREADS: THREADS=1 and enableParallelBuilding = false only.

Reviewed under review-96 / 0020-review-96 and the farm AC6 review.
Keep P-DET-HOST-GHC-FARM. Do not add --with-hc-pkg, CLI
--ghc-options -fobject-determinism, or E6-E7. Do not remove
cabal.project.common -j. Preserve 7kfih24k, wbjzpip6, r92vgm4a.
No compiler build in this module.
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
PATCH = ROOT / "nix/patch-cabal-projects.py"
MAKEFILE = ROOT / "Makefile"
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
INVARIANTS = ROOT / "docs/architecture/INVARIANTS.md"
PROPOSAL = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/proposal.md"
)
COMMON_J = (
    ROOT
    / "oracle/0001/evidence/2026-08-20T194000Z-0020-iface-determinism/sources"
    / "cabal.project.common.program-options"
)
REVIEW96 = (
    ROOT / "oracle/0001/evidence/2026-08-21T051400Z-0020-review-96/README.md"
)
FARM_AC6 = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T041600Z-0020-e4-host-ghc-farm-rebuild"
    / "comparison.json"
)
FARM_BUILD = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T032700Z-0020-e4-host-ghc-farm-build"
    / "measurements.json"
)
E5_BUILD = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T053800Z-0020-e5-threads-build"
    / "measurements.json"
)
E5_AC6 = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T062200Z-0020-e5-threads-rebuild"
    / "comparison.json"
)
E5_AC6_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T071000Z-0020-e5-threads-ac6-review"
    / "README.md"
)
E4_ALLBUILD = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T011900Z-0020-e4-object-determinism-build"
    / "measurements.json"
)
E4_GHC14 = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T013900Z-0020-e4-ghc14-compiler-build"
    / "measurements.json"
)
PRE_E5_NIX_SHA = "45801ec55f78bce5fcf0d56498e87fe8294ff34f5b8b6d3e101a6f80ce21ba38"
PRE_E5_WRAP_SHA = "c56eb455a930f394f0abc8075c9535bddf2cb1c16560110ecc36ea57cb0c0131"
DX1_WRAP_SHA = "13d3d587826d0442964b547ea76d5d36bba05f37e34c33bd3def61bd562a8ee8"
E1_WRAPPER_SHA = "e303a4a850c8cf504143f989d60a4e4cf46359757424281ce14db1f142816cb1"


class E5ThreadsTests(unittest.TestCase):
    def test_reviews_permit_threads_only(self) -> None:
        review = REVIEW96.read_text(encoding="utf-8")
        self.assertIn("review-96", review)
        self.assertIn("THREADS=1", review)
        self.assertIn("enableParallelBuilding = false", review)
        self.assertIn("batch E6", review)
        report = json.loads((REVIEW96.parent / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["e5_may_proceed"])
        self.assertFalse(report["goal_0020_may_complete"])
        self.assertFalse(report["goal_0001_may_unblock"])
        proposal = PROPOSAL.read_text(encoding="utf-8")
        self.assertIn("E5 P-DET-THREADS", proposal)
        self.assertIn("`THREADS=1` and `enableParallelBuilding = false`", proposal)
        self.assertIn("`-j` remains in `cabal.project.common`", proposal)

    def test_native_ghc_nix_sets_threads_1_and_serial_building(self) -> None:
        text = NIX.read_text(encoding="utf-8")
        self.assertIn("P-DET-THREADS", text)
        self.assertIn("enableParallelBuilding = false;", text)
        self.assertIn("THREADS=1", text)
        self.assertNotIn("THREADS=$NIX_BUILD_CORES", text)
        self.assertNotIn("enableParallelBuilding = true;", text)
        digest = hashlib.sha256(text.encode("utf-8")).hexdigest()
        self.assertNotEqual(digest, PRE_E5_NIX_SHA)

    def test_keeps_farm_and_forbids_hc_pkg_cli_flag_e6_e7(self) -> None:
        nix = NIX.read_text(encoding="utf-8")
        wrap = WRAPPER.read_text(encoding="utf-8")
        self.assertIn("P-DET-HOST-GHC-FARM", nix)
        self.assertIn("e4-host-ghc", nix)
        self.assertIn("P-DET-HOST-GHC-FARM", wrap)
        self.assertIn("apply_host_farm", wrap)
        self.assertIn("materialize_host_farm", wrap)
        self.assertNotIn("inject_object_determinism", wrap)
        self.assertNotIn("--with-hc-pkg", nix)
        self.assertIn("Do NOT pass --with-hc-pkg", wrap)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", nix)
        self.assertNotIn("no_uuid", nix)
        self.assertNotIn("no_uuid", wrap)
        self.assertNotIn("SOURCE_DATE_EPOCH", nix)
        self.assertNotIn("debug-prefix-map", nix)
        self.assertNotIn("debug-prefix-map", wrap)
        self.assertNotEqual(
            hashlib.sha256(WRAPPER.read_bytes()).hexdigest(), DX1_WRAP_SHA
        )
        self.assertNotEqual(
            hashlib.sha256(WRAPPER.read_bytes()).hexdigest(), PRE_E5_WRAP_SHA
        )
        self.assertNotIn(
            'exec "{real_ghc}" {OBJDET} {FWRITE}',
            WRAPPER.read_text(encoding="utf-8"),
        )
        self.assertIn("P-DET-OPTP-OUT-STABLE", WRAPPER.read_text(encoding="utf-8"))

    def test_does_not_remove_cabal_project_common_j(self) -> None:
        common = COMMON_J.read_text(encoding="utf-8")
        self.assertIn("ghc-options: -fhide-source-paths -j", common)
        patch = PATCH.read_text(encoding="utf-8")
        self.assertNotIn("fhide-source-paths", patch)
        self.assertNotIn("program-options", patch)
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("Do not patch the GHC Makefile", nix)
        # C3 comment may name cabal.project.common; package-wide -j text must remain (E5).
        self.assertIn("cabal.project.common -j text remains", nix)
        self.assertNotIn("STAGE1_CABAL_BUILD", nix)

    def test_prior_failures_and_ac6_unchecked(self) -> None:
        old = json.loads(E4_ALLBUILD.read_text(encoding="utf-8"))
        self.assertEqual(old["facts"]["drv"].split("/")[-1][:8], "7kfih24k")
        remap = json.loads(E4_GHC14.read_text(encoding="utf-8"))
        self.assertEqual(remap["facts"]["drv"].split("/")[-1][:8], "wbjzpip6")
        farm = json.loads(FARM_BUILD.read_text(encoding="utf-8"))
        self.assertEqual(farm["facts"]["drv"].split("/")[-1][:8], "r92vgm4a")
        self.assertTrue(farm["facts"]["e4_first_realization_succeeded"])
        cmp_ = json.loads(FARM_AC6.read_text(encoding="utf-8"))
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertTrue(cmp_["wrap_scripts_equal"])
        fixture = (
            ROOT
            / "tests/provenance/fixtures/e1-storedir/cabal-e1-storedir-wrapper.py"
        )
        self.assertEqual(
            hashlib.sha256(fixture.read_bytes()).hexdigest(), E1_WRAPPER_SHA
        )
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn("- [ ] A second clean build", goal)
        inv = INVARIANTS.read_text(encoding="utf-8")
        self.assertIn("Detached rebuild and hash comparison", inv)
        # 2026-09-04: was an unconditional absence assertion. That pinned a
        # historical fact about Goal 0020 -- which was forbidden from capturing
        # Goal 0001's oracle corpus -- as a live invariant. Goal 0020 is
        # complete; capturing that corpus is Goal 0001 implementation step 3
        # and the prerequisite for its E2/E4 experiments, so the unconditional
        # form blocked the work it was never meant to block. Generalised to the
        # invariant: the corpus may exist only once Goal 0001 has started. A
        # premature capture (0001 ready or blocked) still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((ROOT / "oracle/expected/0001").exists())
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_e5_threads", makefile)
        self.assertIn("tests.provenance.test_e4_host_ghc_farm", makefile)

    def test_e5_first_succeeds_and_ac6_fails_exact_hashes(self) -> None:
        first = json.loads(E5_BUILD.read_text(encoding="utf-8"))
        self.assertEqual(first["facts"]["drv"].split("/")[-1][:8], "0qpldayc")
        self.assertTrue(first["facts"]["e5_first_realization_succeeded"])
        self.assertTrue(first["facts"]["e5_threads_1_in_make_recipe"])
        self.assertTrue(first["facts"]["e5_enable_parallel_building_false"])
        self.assertIsNone(first["facts"]["ac6_second_build_reproduces"])
        cmp_ = json.loads(E5_AC6.read_text(encoding="utf-8"))
        self.assertEqual(cmp_["nix_derivation"].split("/")[-1][:8], "0qpldayc")
        self.assertTrue(cmp_["same_derivation"])
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertFalse(cmp_["binaries_equal"])
        self.assertFalse(cmp_["paths_hi_equal"])
        self.assertFalse(cmp_["dummy_hi_equal"])
        self.assertTrue(cmp_["wrap_scripts_equal"])
        self.assertEqual(cmp_["paths_hi_first_diff_offset"], 13)
        self.assertEqual(cmp_["dummy_hi_first_diff_offset"], 13)
        self.assertEqual(cmp_["binary_first_diff_offset"], 1864)
        self.assertTrue(cmp_["neither_embeds_sandbox_nonce"])
        self.assertFalse(cmp_["e6_started"])
        self.assertFalse(cmp_["e7_started"])
        self.assertIn("may not be deterministic", cmp_["nix_error"])
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn("- [ ] A second clean build", goal)
        # 2026-09-04: was an unconditional absence assertion. That pinned a
        # historical fact about Goal 0020 -- which was forbidden from capturing
        # Goal 0001's oracle corpus -- as a live invariant. Goal 0020 is
        # complete; capturing that corpus is Goal 0001 implementation step 3
        # and the prerequisite for its E2/E4 experiments, so the unconditional
        # form blocked the work it was never meant to block. Generalised to the
        # invariant: the corpus may exist only once Goal 0001 has started. A
        # premature capture (0001 ready or blocked) still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((ROOT / "oracle/expected/0001").exists())

    def test_isolated_e5_ac6_review_must_not_complete_or_start_e6(self) -> None:
        review = E5_AC6_REVIEW.read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", review)
        self.assertIn("MUST NOT proceed after this review", review)
        self.assertIn("0qpldayc", review)
        report = json.loads(
            (E5_AC6_REVIEW.parent / "report.json").read_text(encoding="utf-8")
        )
        self.assertEqual(report["p_det_threads_ac6_of_0qpldayc"], "failed")
        self.assertFalse(report["goal_0020_may_complete"])
        self.assertFalse(report["goal_0001_may_unblock"])
        self.assertFalse(report["e6_may_proceed"])
        self.assertFalse(report["e7_may_proceed"])
        self.assertEqual(
            report["base_commit"],
            "6e187c8a174c177b2baeebe9f9227bc3766a1a6c",
        )
        verify = json.loads(
            (E5_AC6_REVIEW.parent / "coordinator-verify.json").read_text(
                encoding="utf-8"
            )
        )
        self.assertTrue(verify["matches_committed_comparison"])
        self.assertEqual(
            verify["orig_bin_ghc_sha256"],
            "775adac590ba117b89332cc3e97514e954c74a46ac53138bea67be1ac540d046",
        )
        self.assertEqual(
            verify["forensic_check_bin_ghc_sha256"],
            "6ec02fac2f7fcb54ec88570659d254426aa285c56e84fdae69bc3e841a96bf75",
        )
        goal = GOAL.read_text(encoding="utf-8")
        self.assertIn("- [ ] A second clean build", goal)
        # 2026-09-04: was an unconditional absence assertion. That pinned a
        # historical fact about Goal 0020 -- which was forbidden from capturing
        # Goal 0001's oracle corpus -- as a live invariant. Goal 0020 is
        # complete; capturing that corpus is Goal 0001 implementation step 3
        # and the prerequisite for its E2/E4 experiments, so the unconditional
        # form blocked the work it was never meant to block. Generalised to the
        # invariant: the corpus may exist only once Goal 0001 has started. A
        # premature capture (0001 ready or blocked) still fails here.
        if _goal_0001_status() not in ("active", "complete"):
            self.assertFalse((ROOT / "oracle/expected/0001").exists())


if __name__ == "__main__":
    unittest.main()
