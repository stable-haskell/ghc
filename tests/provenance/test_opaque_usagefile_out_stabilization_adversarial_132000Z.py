#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""132000Z: adversarial DO_NOT_IMPLEMENT for UsageFile $out stabilization."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T132000Z-0020-rev49-opaque-usagefile-out-stabilization-adversarial-review"
)
PARENT = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T114900Z-0020-rev49-opaque-iface-hash-usagefile-out-divergence"
)


class OpaqueUsageFileOutStabilizationAdversarial132000ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.review = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        cls.conclusion = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        cls.request = json.loads((EV / "request.json").read_text(encoding="utf-8"))
        cls.parent = json.loads(
            (PARENT / "characterization.json").read_text(encoding="utf-8")
        )

    def test_positive_verdict_is_do_not_implement(self) -> None:
        self.assertEqual(self.review["verdict"], "DO_NOT_IMPLEMENT")
        self.assertEqual(self.conclusion["verdict"], "DO_NOT_IMPLEMENT")
        self.assertFalse(self.review["implement_permitted"])
        self.assertFalse(self.review["rule14_permitted"])
        self.assertFalse(self.review["heavy_build_permitted"])
        self.assertIsNone(self.review["selected_candidate"])
        self.assertEqual(self.review["file_function_allowlist"], [])

    def test_positive_rejects_all_three_candidates_with_reasons(self) -> None:
        rejected = {c["id"]: c for c in self.review["rejected_candidates"]}
        self.assertEqual(
            set(rejected),
            {
                "C1_stabilize_dependent_header_path_before_mi_usages_hash",
                "C2_recompute_iface_hash_after_path_normalization",
                "C3_smaller_verified_locus",
            },
        )
        self.assertIn("REJECT", rejected["C1_stabilize_dependent_header_path_before_mi_usages_hash"]["verdict"])
        self.assertIn("rts-headers", rejected["C1_stabilize_dependent_header_path_before_mi_usages_hash"]["reason"])
        self.assertEqual(
            rejected["C2_recompute_iface_hash_after_path_normalization"]["verdict"],
            "REJECT",
        )
        self.assertIn("writeBinIface", rejected["C2_recompute_iface_hash_after_path_normalization"]["reason"])

    def test_positive_edge_labels_agreed_and_parent_unfixed(self) -> None:
        assess = self.review["nix_self_ref_edge_assessment"]
        self.assertEqual(assess["F1_F6"], "AGREE_FACT")
        self.assertEqual(assess["I1_I2"], "AGREE_INFERENCE")
        self.assertEqual(assess["H1"], "AGREE_HYPOTHESIS")
        self.assertFalse(self.parent["fix_proposed"])
        self.assertEqual(self.review["bound_head"], "d60b3cb")
        self.assertEqual(self.request["bound_head"], "d60b3cb")

    def test_negative_no_option_a_broaden_no_ac6_no_push(self) -> None:
        self.assertFalse(self.review["option_a_broadened"])
        self.assertFalse(self.review["ac6"])
        self.assertFalse(self.review["ac6_may_be_claimed"])
        self.assertFalse(self.review["push"])
        protected = " ".join(self.review["protected_surfaces"])
        self.assertIn("Paths_alex", protected)
        self.assertIn("Cabal-only", protected)

    def test_regression_rts_headers_suffix_not_materialized(self) -> None:
        """Code fact cited by review: rts-headers include suffix is not materialized."""
        import importlib.util

        path = ROOT / "nix" / "optp_out_stable.py"
        spec = importlib.util.spec_from_file_location("optp_out_stable", path)
        assert spec and spec.loader
        mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(mod)
        suffix = (
            "stage1/store/host/aarch64-apple-darwin/lib/"
            "rts-headers-1.0.3/include"
        )
        self.assertFalse(mod._is_materialize_include_suffix(suffix))
        self.assertFalse(mod._is_autogen_include_suffix(suffix))
        self.assertFalse(mod._is_stage2_package_dist_build_suffix(suffix))
        # Contrast: autogen still materializes (cabal_macros path).
        self.assertTrue(
            mod._is_autogen_include_suffix(
                "stage1/build/host/aarch64-apple-darwin/ghc-9.14/build/autogen"
            )
        )


if __name__ == "__main__":
    unittest.main()
