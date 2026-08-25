#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of wire-19 hold population census.

No compiler build. No AC6. fix_permitted remains false while cause unknown.
"""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
CENSUS = (
    ROOT
    / "oracle/0001/evidence/2026-08-25T112500Z-0020-p-det-optp-stage2-native-ghc-check-rebuild-standing-auth-wire-19"
    / "forensics/census-hold"
)


class Wire19HoldCensusTests(unittest.TestCase):
    def test_hi_population_rates(self) -> None:
        s = json.loads((CENSUS / "hi-census-summary.json").read_text(encoding="utf-8"))
        self.assertEqual(s["population"]["changed_hi_dyn_hi"], 11367)
        self.assertEqual(s["population"]["parse_ok"], 11367)
        self.assertEqual(s["population"]["parse_failed_excluded"], 0)
        self.assertEqual(s["primary_class_counts"]["flags_fingerprint_class"], 7790)
        self.assertEqual(s["primary_class_counts"]["abi_or_src_changed"], 3577)
        self.assertEqual(s.get("interface_hash_only_count", 0), 0)
        self.assertEqual(s.get("raw_only_layout_count", 0), 0)
        self.assertEqual(s["paths_star"]["count"], 23)
        self.assertEqual(s["paths_star"]["primary_counts"]["abi_or_src_changed"], 23)
        self.assertFalse(s["ac6"])
        self.assertFalse(s["fix_permitted"])
        self.assertIn("never", s["w19_adv_p0_01_correction"].lower())
        self.assertTrue((CENSUS / "hi-census.ndjson.gz").is_file())
        self.assertTrue((CENSUS / "SHA256SUMS").is_file())

    def test_conclusion_rejects_uuid_and_nonce_ac6(self) -> None:
        c = json.loads((CENSUS / "conclusion.json").read_text(encoding="utf-8"))
        self.assertFalse(c["ac6_rejections"]["lc_uuid_codesig_only_sufficient"])
        self.assertFalse(c["ac6_rejections"]["sandbox_nonce_optp_sufficient"])
        self.assertEqual(c["causal_isolation"]["status"], "unknown")
        self.assertFalse(c["fix_permitted"])
        self.assertEqual(c["objects"]["payload_or_codegen"], 1631)
        self.assertEqual(c["macho_exec"]["uuid_and_or_codesig_only"], 17)

    def test_causal_and_label_artifacts(self) -> None:
        causal = (CENSUS / "causal-isolation.md").read_text(encoding="utf-8")
        self.assertIn("UNKNOWN", causal)
        self.assertIn("not sufficient for ac6", causal.lower())
        lab = json.loads((CENSUS / "label-reconcile.json").read_text(encoding="utf-8"))
        self.assertEqual(lab["binding_identity"], "drv_4wma2186")
        self.assertTrue(lab["reconcile"]["ancestry_facts"]["raw_logs_not_rewritten"])

    def test_goal_records_census_cause_unknown(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("census-hold", text)
        self.assertIn("7790", text)
        self.assertIn("3577", text)
        self.assertIn("UNKNOWN", text)
        self.assertIn("fix_permitted` false", text)


if __name__ == "__main__":
    unittest.main()
