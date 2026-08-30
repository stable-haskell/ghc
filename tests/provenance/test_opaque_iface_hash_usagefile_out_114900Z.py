#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""114900Z: opaque iface_hash explained by UsageFile $out-hash divergence."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T114900Z-0020-rev49-opaque-iface-hash-usagefile-out-divergence"
)
PARENT = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T114800Z-0020-rev49-stage1-iface-hash-only-causal-edge"
)


class OpaqueIfaceHashUsageFileOut114900ZTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.char = json.loads((EV / "characterization.json").read_text(encoding="utf-8"))
        cls.batch = json.loads((EV / "probe-batch.json").read_text(encoding="utf-8"))
        cls.census = json.loads((EV / "hi-byte-census.json").read_text(encoding="utf-8"))
        cls.conclusion = json.loads((EV / "conclusion.json").read_text(encoding="utf-8"))
        cls.parent_dep = json.loads(
            (PARENT / "dependency-map.json").read_text(encoding="utf-8")
        )

    def test_positive_noregs_hash_patch_equalizes_bytes(self) -> None:
        baseline = Path(self.char["baseline_out"])
        check = Path(self.char["check_out_preserved_copy"])
        rel = self.char["smallest_root"]["rel"]
        ao = (baseline / rel).read_bytes()
        ac = (check / rel).read_bytes()
        self.assertEqual(len(ao), len(ac))
        diffs: list[tuple[int, int]] = []
        i = 0
        while i < len(ao):
            if ao[i] != ac[i]:
                j = i
                while j < len(ao) and ao[j] != ac[j]:
                    j += 1
                diffs.append((i, j))
                i = j
            else:
                i += 1
        self.assertTrue(diffs)
        hs, he = diffs[0][0], diffs[-1][1]
        self.assertLessEqual(he, 80)
        self.assertEqual(ac[:hs] + ao[hs:he] + ac[he:], ao)

    def test_positive_subst_proof_all_cabal_store_opaque_roots(self) -> None:
        rows = self.batch["rows"]
        self.assertEqual(len(rows), 12)
        self.assertTrue(all(r["subst_matches_check_stored"] for r in rows))
        self.assertEqual(
            self.batch["baseline_out_hash"], self.char["baseline_out_hash"]
        )
        self.assertEqual(self.batch["check_out_hash"], self.char["check_out_hash"])
        noregs = next(r for r in rows if r["rel"].endswith("NoRegs.hi"))
        self.assertEqual(noregs["recompute_baseline"], noregs["recompute_check_as_is"])
        self.assertNotEqual(noregs["stored_check"], noregs["recompute_check_as_is"])
        self.assertEqual(noregs["recompute_subst"], noregs["stored_check"])

    def test_positive_written_usages_embed_baseline_not_check_out(self) -> None:
        self.assertTrue(self.census["all_check_embed_baseline_out_not_check_out"])
        o = self.char["baseline_out_hash"].encode("ascii")
        c = self.char["check_out_hash"].encode("ascii")
        check = Path(self.char["check_out_preserved_copy"])
        rel = self.char["smallest_root"]["rel"]
        blob = (check / rel).read_bytes()
        self.assertIn(o, blob)
        self.assertNotIn(c, blob)

    def test_negative_do_not_treat_as_decl_or_option_a_broadening(self) -> None:
        self.assertFalse(self.char["fix_proposed"])
        self.assertFalse(self.char["option_a_broadened"])
        self.assertFalse(self.char["heavy_build"])
        edge = self.char["proven_causal_edge"]
        self.assertIn("UsageFile", edge["field"])
        self.assertNotIn("Paths_", edge["field"])

    def test_regression_covers_parent_opaque_cabal_store_set(self) -> None:
        parent_cabal = {
            r
            for r in self.parent_dep["opaque_true_roots"]
            if r.startswith("cabal-store/")
        }
        batch_rels = {r["rel"] for r in self.batch["rows"]}
        self.assertEqual(parent_cabal, batch_rels)
        self.assertEqual(self.parent_dep["counts"]["true_roots"], 24)
        self.assertFalse(self.conclusion["ac6"])
        self.assertTrue(self.conclusion["independent_review_required_before_fix"])
        fact_ids = {f["id"] for f in self.char["facts"]}
        self.assertIn("F4_usagefile_out_subst_explains_check_hash", fact_ids)
        self.assertTrue((EV / "one-off-probe" / "ProbeIfaceHashUsageOut.hs").is_file())
        self.assertTrue((EV / "probe-outputs" / "NoRegs-subst.txt").is_file())


if __name__ == "__main__":
    unittest.main()
