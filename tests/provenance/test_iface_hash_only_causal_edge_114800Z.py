#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""114800Z: first causal edge into stage1 interface_hash_only residual."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T114800Z-0020-rev49-stage1-iface-hash-only-causal-edge"
)


class IfaceHashOnlyCausalEdge114800ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.edge = json.loads((EV / "causal-edge.json").read_text(encoding="utf-8"))
        cls.dep = json.loads((EV / "dependency-map.json").read_text(encoding="utf-8"))
        cls.conclusion = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))

    def test_positive_first_edge_is_tool_paths_usage_hash(self) -> None:
        v = self.edge["verified_first_causal_edge"]
        self.assertEqual(v["label"], "FACT")
        self.assertIn("Paths_", v["statement"])
        self.assertGreaterEqual(v["paths_seeded_count"], 12)
        ex = v["downstream_example"]
        diffs = ex["paths_usage_hash_diffs"]
        self.assertTrue(diffs)
        self.assertTrue(any("Paths_happy_lib" in d["mod"] for d in diffs))
        self.assertNotEqual(diffs[0]["usage_orig"], diffs[0]["usage_check"])
        up = v["upstream_example"]
        self.assertFalse(up["byte_equal"])
        self.assertTrue(up["embeds_baseline_out"] or up["embeds_check_out"])

    def test_positive_dependency_map_separates_roots_from_propagation(self) -> None:
        self.assertEqual(self.dep["counts"]["interface_hash_only"], 40)
        self.assertEqual(self.dep["counts"]["true_roots"], 24)
        self.assertEqual(self.dep["counts"]["propagated_paths_usage"], 12)
        self.assertEqual(self.dep["counts"]["propagated_intra_hi"], 4)
        self.assertEqual(
            self.edge["true_root_count"]
            + self.edge["propagated_from_paths_usage_hash_count"]
            + self.edge["propagated_from_unequal_direct_hi_count"],
            40,
        )

    def test_negative_do_not_reclassify_producecode_as_opaque_root(self) -> None:
        roots = {r["rel"] for r in self.edge["true_roots"]}
        for rel in roots:
            self.assertNotIn("ProduceCode.hi", rel)
            self.assertFalse(rel.endswith("/Main.hi"))
        prop_paths = [
            r
            for r in self.edge["propagated"]
            if r["earliest_cause_class"] == "propagated_from_paths_usage_hash"
        ]
        self.assertTrue(any(r["rel"].endswith("ProduceCode.hi") for r in prop_paths))

    def test_regression_opaque_roots_earliest_field_is_interface_hash(self) -> None:
        self.assertEqual(
            self.edge["root_earliest_cause_counts"],
            {"opaque_interface_hash_only": 24},
        )
        ex = self.edge["remaining_opaque_true_roots"]["example"]
        self.assertEqual(ex["header_field_diffs"], ["interface_hash"])
        self.assertEqual(ex["import_usage_hash_diffs"], [])
        self.assertTrue(ex["addDependentFile_equal_after_path_norm"])
        self.assertTrue(ex["show_iface_equal_after_blanking_iface_hash_and_store_norm"])
        line = ex["first_differing_show_iface_line_after_store_norm"]
        self.assertIn("interface hash:", line["orig"])
        self.assertIn("interface hash:", line["check"])
        self.assertNotEqual(line["orig"], line["check"])

    def test_boundary_no_fix_proposed_and_tool_paths_non_goal(self) -> None:
        self.assertFalse(self.edge["fix_proposed"])
        self.assertFalse(self.conclusion["fix_proposed"])
        self.assertFalse(self.edge["ac6"])
        self.assertIn("Do not re-placeholder", self.edge["verified_first_causal_edge"]["non_goal"])
        self.assertIn("Paths_alex", self.edge["verified_first_causal_edge"]["non_goal"])


if __name__ == "__main__":
    unittest.main()
