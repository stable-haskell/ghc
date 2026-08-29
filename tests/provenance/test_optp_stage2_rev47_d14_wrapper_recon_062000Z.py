#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D14: wrapper reconstruction cannot name stage1 cpp members."""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
D14 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth/"
    "deep-triage/diagnostics-d14"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T062000Z-0020-rev47-d14-wrapper-recon-stage1-gap"
)
CABAL_E1 = ROOT / "nix/cabal-e1-storedir-wrapper.py"


class Rev47D14WrapperReconStage1GapTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.summary = json.loads((D14 / "d14-summary.json").read_text(encoding="utf-8"))
        cls.e1 = json.loads((D14 / "recon/e1-rewrite.json").read_text(encoding="utf-8"))
        cls.cmp = json.loads((D14 / "recon/optp-compare.json").read_text(encoding="utf-8"))
        cls.review = json.loads((REVIEW / "review.json").read_text(encoding="utf-8"))
        cls.base = json.loads(
            (D14 / "recon/optp-counterfactual-baseline_rrrv.meta.json").read_text(
                encoding="utf-8"
            )
        )
        cls.check = json.loads(
            (D14 / "recon/optp-counterfactual-check_mbc1.meta.json").read_text(
                encoding="utf-8"
            )
        )

    def test_e1_rewrite_is_identity_on_ghc_lbi(self) -> None:
        self.assertTrue(self.e1["base_equal_input"])
        self.assertTrue(self.e1["check_equal_input"])
        self.assertTrue(self.e1["base_equal_check"])
        self.assertFalse(self.e1["applies_to_ghc_lbi_flags"])
        self.assertIn("e4-bootstrap-ghc", CABAL_E1.read_text(encoding="utf-8"))
        self.assertIn("--no-object-determinism", CABAL_E1.read_text(encoding="utf-8"))
        # Historical D14 fact: pre-Rev48 bootstrap was untouched; reconstruction
        # still cannot recover live argv from LBI alone.

    def test_optp_counterfactual_branch_split_not_production(self) -> None:
        self.assertEqual(self.base["branch_hint"]["branch"], "h2010_library_make")
        self.assertEqual(self.check["branch_hint"]["branch"], "no_out_optp")
        self.assertEqual(self.check["cpp"]["store_hash_counts"]["mbc1anad"], 0)
        self.assertTrue(self.summary["faithfulness"]["optp_transform_is_counterfactual_for_stage1"])

    def test_conclusion_unfaithful_keeps_logger_gap(self) -> None:
        c = self.summary["conclusion"]
        self.assertFalse(c["reconstruction_faithful"])
        self.assertFalse(c["production_member_named"])
        self.assertEqual(c["label"], "wrapper_cannot_reconstruct_live_stage1_mutation")
        self.assertTrue(c["keep_d13_capture_proposal"])
        g = self.summary["gates"]
        self.assertFalse(g["fix_permitted"])
        self.assertFalse(g["heavy_build_permitted"])
        self.assertFalse(g["multi_hour_argv_capture_build"])
        self.assertTrue(self.review["verdict"]["d14_characterization_accepted"])
        self.assertFalse(self.review["verdict"]["reconstruction_faithful"])
        self.assertFalse(self.review["verdict"]["fix_permitted"])


if __name__ == "__main__":
    unittest.main()
