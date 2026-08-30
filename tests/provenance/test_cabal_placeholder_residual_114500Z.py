#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""114500Z: Cabal placeholder closed Paths_Cabal residual; iface-hash-only remains."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T114500Z-0020-rev49-cabal-placeholder-same-drv-residual-characterization"
)


class CabalPlaceholderResidualCharacterizationTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.char = json.loads((EV / "characterization.json").read_text(encoding="utf-8"))
        cls.stage1 = json.loads(
            (EV / "stage1-show-iface-residual.json").read_text(encoding="utf-8")
        )
        cls.byte = json.loads((EV / "hi-byte-census.json").read_text(encoding="utf-8"))

    def test_positive_cabal_placeholder_invariant_both_outs(self) -> None:
        self.assertTrue(self.char["cabal_placeholder_invariant_holds_both_outputs"])
        inv = self.byte["cabal_placeholder_invariant"]
        self.assertEqual(inv["cabal_with_realization_hash"], 0)
        self.assertEqual(inv["cabal_with_eeee"], inv["cabal_artifact_count"])

    def test_positive_paths_cabal_hi_absent_from_stage1_changed(self) -> None:
        self.assertEqual(self.stage1["paths_cabal_hi_count"], 0)
        for row in self.char["cabal_utils_hi_equal"]:
            self.assertTrue(row["equal"], row)

    def test_negative_do_not_treat_tool_paths_as_cabal_residual(self) -> None:
        paths = self.stage1["paths_sample"]
        self.assertTrue(paths)
        for row in paths:
            self.assertFalse(row["is_paths_cabal"])
            self.assertIn(
                row["name"],
                {
                    "Paths_alex.hi",
                    "Paths_happy.hi",
                    "Paths_happy_lib.hi",
                    "Paths_hsc2hs.hi",
                },
            )

    def test_regression_smallest_class_is_stage1_interface_hash_only(self) -> None:
        self.assertEqual(
            self.char["smallest_verified_residual_class"]["id"],
            "stage1_interface_hash_only",
        )
        self.assertGreaterEqual(self.stage1["interface_hash_only_count"], 40)
        self.assertEqual(self.char["ac6"], False)

    def test_boundary_check_candidate_preservation_recorded(self) -> None:
        copy = Path(self.char["check_out_preserved_copy"])
        self.assertTrue(copy.is_dir(), copy)
        self.assertFalse(self.char["check_store_valid"])
        self.assertTrue(self.char["baseline_store_valid"])


if __name__ == "__main__":
    unittest.main()
