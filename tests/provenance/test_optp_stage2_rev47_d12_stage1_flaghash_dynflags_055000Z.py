#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""D12: stage1 flag-hash DynFlags field is fingerprintDynFlags cpp paths."""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
D12 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth/"
    "deep-triage/diagnostics-d12"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T055000Z-0020-rev47-d12-stage1-flaghash-dynflags-field"
)
CABAL_E1 = ROOT / "nix/cabal-e1-storedir-wrapper.py"
FLAGS_EXCERPT = D12 / "excerpts/ghc-9.8.4-fingerprintDynFlags.hs"
STUB_EXCERPT = D12 / "excerpts/setStubDir-adds-includePaths.txt"


class Rev47D12Stage1FlagHashDynFlagsFieldTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.summary = json.loads((D12 / "d12-summary.json").read_text(encoding="utf-8"))
        cls.probe = json.loads(
            (D12 / "local-probe/isolation-results.json").read_text(encoding="utf-8")
        )
        cls.review = json.loads((REVIEW / "review.json").read_text(encoding="utf-8"))

    def test_causal_field_is_cpp_path_strings(self) -> None:
        field = self.summary["causal_field"]
        self.assertEqual(field["label"], "fingerprintDynFlags_cpp_path_strings")
        joined = " ".join(field["members"])
        self.assertIn("includePathsMinusImplicit", joined)
        self.assertIn("opt_P_signature", joined)

    def test_local_probes_each_member_flips_flag_hash(self) -> None:
        for key in (
            "P1_stubdir_outputdir_only",
            "P3_optP_path_only",
            "P5_dash_I_path_only",
        ):
            self.assertTrue(self.probe[key]["differ"], key)
            self.assertNotEqual(self.probe[key]["a"], self.probe[key]["b"], key)

    def test_lbi_argv_identical_and_bootstrap_untouched(self) -> None:
        self.assertTrue(self.summary["lbi_render"]["raw_equal"])
        e1 = CABAL_E1.read_text(encoding="utf-8")
        self.assertIn("e4-bootstrap-ghc", e1)
        self.assertIn("--no-object-determinism", e1)
        flags = FLAGS_EXCERPT.read_text(encoding="utf-8")
        self.assertIn("opt_P_signature", flags)
        self.assertIn("flattenIncludes includePathsMinusImplicit", flags)
        stub = STUB_EXCERPT.read_text(encoding="utf-8")
        self.assertIn("addGlobalInclude", stub)

    def test_gates_closed_and_review_accepts(self) -> None:
        g = self.summary["gates"]
        self.assertFalse(g["fix_permitted"])
        self.assertFalse(g["heavy_build_permitted"])
        self.assertFalse(g["ac6"])
        self.assertTrue(self.review["verdict"]["d12_characterization_accepted"])
        self.assertEqual(
            self.review["verdict"]["causal_field_label"],
            "fingerprintDynFlags_cpp_path_strings",
        )
        self.assertFalse(self.review["verdict"]["fix_permitted"])
        self.assertFalse(self.review["verdict"]["production_member_uniquely_proven"])


if __name__ == "__main__":
    unittest.main()
