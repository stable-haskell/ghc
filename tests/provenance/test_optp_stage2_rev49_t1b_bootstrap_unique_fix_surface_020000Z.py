#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization: bootstrap Unique fix-surface study (020000Z).

Failing-first design evidence: Unique-flag wrapper does not close both
class A (local label spelling) and class B (stable external reloc swap).
Names C3 bootstrap -j1 coerce as the sole remaining wrapper-only candidate.
Does not edit nix/ production behavior. Does not permit heavy build by itself.
"""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface"
)
LOCUS_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-31T004000Z-0020-rev49-t1b-check-stage1-macho-locus-review"
)


class T1bBootstrapUniqueFixSurfaceTests(unittest.TestCase):
    def test_repro_rejects_object_determinism_and_supports_unique_flags(self) -> None:
        r = json.loads((EV / "repro-results.json").read_text(encoding="utf-8"))
        self.assertTrue(r["flags_supported"]["dinitial-unique"])
        self.assertTrue(r["flags_supported"]["dunique-increment"])
        self.assertFalse(r["flags_supported"]["object-determinism_in_show_options"])
        self.assertTrue(r["object_determinism_rejected"])
        self.assertIn("unrecognised flag", r["object_determinism_stderr_head"])
        self.assertEqual(
            r["sequential_diverge_unique_0_vs_999999"]["result"], "DIFFER"
        )
        self.assertTrue(
            r["sequential_diverge_unique_0_vs_999999"]["flags_affect_objects"]
        )

    def test_fixed_unique_flags_still_nondet_under_parallel(self) -> None:
        r = json.loads((EV / "repro-results.json").read_text(encoding="utf-8"))
        self.assertTrue(r["c_five_repeats_unique_fixed"]["any_differ"])
        self.assertTrue(r["summary"]["nondet_observed_with_fixed_unique_flags"])
        differ = [
            x
            for x in r["c_five_repeats_unique_fixed"]["runs"]
            if x.get("cmp_to_ref") == "DIFFER"
        ]
        self.assertGreaterEqual(len(differ), 1)

    def test_both_residual_classes_under_one_fixed_unique_config(self) -> None:
        c = json.loads(
            (EV / "residual-classification.json").read_text(encoding="utf-8")
        )
        self.assertTrue(c["classification"]["both_classes_present"])
        self.assertEqual(
            set(c["classification"]["classes_observed_under_one_fixed_unique_config"]),
            {"A", "B"},
        )
        self.assertFalse(
            c["verdict"]["wrapper_unique_flags_close_both_residual_classes"]
        )
        self.assertEqual(c["concurrency"]["j1_twice_fixed_unique"], "EQUAL")
        self.assertLessEqual(
            c["concurrency"]["j8_fixed_unique_attempts_until_differ"], 15
        )

    def test_nondet_pair_hub_shas_match_classification(self) -> None:
        c = json.loads(
            (EV / "residual-classification.json").read_text(encoding="utf-8")
        )
        hub_a = EV / "runs/nondet-pair/a/Hub.o"
        hub_b = EV / "runs/nondet-pair/b/Hub.o"
        self.assertTrue(hub_a.is_file())
        self.assertTrue(hub_b.is_file())
        import hashlib

        self.assertEqual(
            hashlib.sha256(hub_a.read_bytes()).hexdigest(),
            c["capture"]["hub_sha_a"],
        )
        self.assertEqual(
            hashlib.sha256(hub_b.read_bytes()).hexdigest(),
            c["capture"]["hub_sha_b"],
        )
        self.assertNotEqual(c["capture"]["hub_sha_a"], c["capture"]["hub_sha_b"])

    def test_candidates_reject_unique_flags_name_c3_j1(self) -> None:
        cand = json.loads((EV / "candidate-surfaces.json").read_text(encoding="utf-8"))
        conc = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        by_id = {x["id"]: x for x in cand["candidates"]}
        self.assertEqual(by_id["C1_bootstrap_unique_flags"]["status"], "REJECTED")
        self.assertEqual(by_id["C2_bootstrap_object_determinism"]["status"], "IMPOSSIBLE")
        self.assertEqual(
            by_id["C3_bootstrap_force_j1"]["status"], "NAMED_MINIMAL_CANDIDATE"
        )
        self.assertTrue(by_id["C3_bootstrap_force_j1"]["closes_class_A"])
        self.assertTrue(by_id["C3_bootstrap_force_j1"]["closes_class_B"])
        self.assertFalse(cand["unique_flag_wrapper_surface_exists"])
        self.assertTrue(cand["wrapper_only_surface_exists"])
        self.assertEqual(
            cand["named_minimal_change"]["exact_repository_location"],
            "nix/optp_out_stable.py::ghc_argv_after_transform",
        )
        self.assertEqual(conc["named_minimal_change_id"], "C3_bootstrap_force_j1")
        self.assertFalse(conc["unique_flag_wrapper_closes_both"])
        self.assertFalse(conc["implementation_permitted"])
        self.assertFalse(conc["heavy_build_permitted"])
        self.assertTrue(conc["did_not_edit_production_behavior"])

    def test_prior_locus_review_still_blocked_impl_before_surface(self) -> None:
        c = json.loads((LOCUS_REVIEW / "conclusion.json").read_text(encoding="utf-8"))
        self.assertFalse(c["implementation_permitted"])
        self.assertIsNone(c["minimal_permitted_fix"])


if __name__ == "__main__":
    unittest.main()
