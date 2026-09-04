#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""E5 AC6 forensics: hashes/cmp/Mach-O only. Do not execute check ghc.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
SIGKILL of a copied invalid-path ghc is a limitation, not a root cause.
"""
from __future__ import annotations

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

GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
MAKEFILE = ROOT / "Makefile"
NIX = ROOT / "nix/native-ghc.nix"
FORENSICS = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T071800Z-0020-e5-threads-forensics"
)
E5_AC6 = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T062200Z-0020-e5-threads-rebuild"
    / "comparison.json"
)
E4_ALLBUILD = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T011900Z-0020-e4-object-determinism-build"
    / "measurements.json"
)
FARM_AC6 = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T041600Z-0020-e4-host-ghc-farm-rebuild"
    / "comparison.json"
)
FORENSICS_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-21T072400Z-0020-e5-threads-forensics-review"
    / "README.md"
)


class E5ThreadsForensicsTests(unittest.TestCase):
    def test_limitation_records_sigkill_not_as_root_cause(self) -> None:
        lim = json.loads((FORENSICS / "limitation.json").read_text(encoding="utf-8"))
        self.assertEqual(lim["kind"], "observed-limitation")
        self.assertTrue(lim["not_a_root_cause"])
        self.assertFalse(lim["this_slice_executed_check_ghc"])
        self.assertIn("SIGKILL", lim["event"])
        self.assertIn("llniv2pm", lim["iface_reader"])
        self.assertIn("does not explain the AC6 hash mismatch", lim["event"])
        readme = (FORENSICS / "README.md").read_text(encoding="utf-8")
        self.assertIn("observed limitation", readme.lower())
        self.assertNotIn("SIGKILL caused", readme)
        self.assertNotIn("SIGKILL is the cause", readme)

    def test_uses_known_good_ghc_only_to_read_hi(self) -> None:
        meas = json.loads((FORENSICS / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            meas["facts"]["iface_reader"],
            "/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14/bin/ghc",
        )
        self.assertFalse(meas["facts"]["check_ghc_executed"])
        self.assertTrue(meas["facts"]["hi_files_not_mutated"])
        self.assertFalse(meas["facts"]["e6_started"])
        self.assertFalse(meas["facts"]["e7_started"])

    def test_inventory_file_list_equal_and_content_differs(self) -> None:
        inv = json.loads((FORENSICS / "inventory.json").read_text(encoding="utf-8"))
        self.assertTrue(inv["file_list_equal"])
        self.assertGreater(inv["content_changed"], 0)
        self.assertGreater(inv["content_changed_by_suffix"].get(".hi", 0), 0)
        self.assertIn("bin/ghc", inv["changed_files_sample"])
        self.assertFalse(inv["rebuild_check_valid_in_nix_db"])
        self.assertEqual(
            inv["preserved_copy"],
            ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14",
        )
        self.assertEqual(inv["only_original"], 0)
        self.assertEqual(inv["only_rebuild"], 0)

    def test_hi_relbin_offset_13_and_magic(self) -> None:
        hi = json.loads((FORENSICS / "hi-header.json").read_text(encoding="utf-8"))
        self.assertGreater(hi["changed_hi"], 0)
        self.assertIn("13", hi["first_diff_offset_histogram"])
        self.assertGreater(hi["first_diff_offset_histogram"]["13"], 0)
        self.assertTrue(hi["magic_prefix_hex"].startswith("01face64"))
        paths = hi["paths_cabal"]
        self.assertEqual(paths["first_diff_offset"], 13)
        dummy = hi["dummy"]
        self.assertEqual(dummy["first_diff_offset"], 13)
        self.assertEqual(dummy["orig_abi"], dummy["check_abi"])
        self.assertNotEqual(dummy["orig_flags"], dummy["check_flags"])

    def test_macho_load_commands_and_codesign_recorded(self) -> None:
        macho = json.loads((FORENSICS / "mach-o.json").read_text(encoding="utf-8"))
        self.assertTrue(macho["load_command_types_equal"])
        self.assertEqual(macho["original"]["bytes"], macho["rebuild"]["bytes"])
        self.assertNotEqual(macho["original"]["sha256"], macho["rebuild"]["sha256"])
        self.assertEqual(macho["binary_first_diff_offset"], 1864)
        self.assertIn("lc_uuid", macho["original"])
        self.assertIn("code_signature_dataoff", macho["original"])
        self.assertIn("codesign", macho["original"])
        note = macho["note"].lower()
        self.assertNotIn("sigkill", note)
        self.assertIn("not independently proven as a cause", note)

    def test_wrap_identity_is_not_ac6(self) -> None:
        cmp_ = json.loads(E5_AC6.read_text(encoding="utf-8"))
        self.assertTrue(cmp_["wrap_scripts_equal"])
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertFalse(cmp_["binaries_equal"])
        emb = json.loads((FORENSICS / "embedded-paths.json").read_text(encoding="utf-8"))
        self.assertEqual(emb["orig_nonce_in_bin_ghc"], 0)
        self.assertEqual(emb["check_nonce_in_bin_ghc"], 0)
        self.assertGreater(emb["orig_hash_llniv2pm_in_bin_ghc"], 0)
        self.assertEqual(emb["check_hash_9zx9g6p3_in_bin_ghc"], 0)

    def test_prior_failures_ac6_unchecked_no_e6(self) -> None:
        old = json.loads(E4_ALLBUILD.read_text(encoding="utf-8"))
        self.assertEqual(old["facts"]["drv"].split("/")[-1][:8], "7kfih24k")
        farm = json.loads(FARM_AC6.read_text(encoding="utf-8"))
        self.assertFalse(farm["ac6_second_build_reproduces"])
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
        nix = NIX.read_text(encoding="utf-8")
        self.assertIn("THREADS=1", nix)
        self.assertNotIn("ghcversion-file=rts/include/ghcversion.h", nix)
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("tests.provenance.test_e5_threads_forensics", makefile)
        self.assertIn("tests.provenance.test_e5_threads", makefile)

    def test_isolated_forensics_review_must_not_complete_or_start_e6(self) -> None:
        review = FORENSICS_REVIEW.read_text(encoding="utf-8")
        self.assertIn("MUST NOT complete Goal 0020", review)
        self.assertIn("MUST NOT proceed after this review", review)
        self.assertIn("observed", review.lower())
        report = json.loads(
            (FORENSICS_REVIEW.parent / "report.json").read_text(encoding="utf-8")
        )
        self.assertEqual(report["p_det_threads_ac6_of_0qpldayc"], "failed")
        self.assertFalse(report["goal_0020_may_complete"])
        self.assertFalse(report["goal_0001_may_unblock"])
        self.assertFalse(report["e6_may_proceed"])
        self.assertFalse(report["e7_may_proceed"])
        self.assertFalse(report["check_ghc_execution_required"])
        self.assertFalse(report["sigkill_is_root_cause"])
        self.assertEqual(
            report["base_commit"],
            "a9fd04561cb583e61ea57b810974a9436e2dd74e",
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
