#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization: stage1 Mach-O locus trace binds Message SRT swap + NoRegs uniques.

Read-only evidence 003000Z. Claims shared bootstrap 9.8.4 Unique nondet lever.
Does not permit implementation or heavy build by itself.
"""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-31T003000Z-0020-rev49-t1b-check-stage1-macho-locus-trace"
)
MECH_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T231000Z-0020-rev49-t1b-check-stage1-macho-mechanism-review"
)


class T1bCheckStage1MachoLocusTraceTests(unittest.TestCase):
    def test_summary_names_shared_bootstrap_unique_lever(self) -> None:
        s = json.loads((EV / "summary.json").read_text(encoding="utf-8"))
        self.assertEqual(s["kind"], "stage1-macho-locus-trace")
        self.assertTrue(s["classes_share_one_lever"])
        self.assertTrue(s["single_causal_lever_proven"])
        self.assertEqual(
            s["shared_causal_lever"],
            "bootstrap_ghc_9_8_4_unique_nondeterminism_in_stage1_codegen",
        )
        self.assertFalse(s["implementation_permitted"])
        self.assertFalse(s["heavy_build_permitted"])
        self.assertFalse(s["ac6"])
        self.assertFalse(s["instruction_bytes_differ_in_sample"])
        self.assertEqual(s["emitting_compiler"]["identity"], "ghc-9.8.4")
        self.assertFalse(s["emitting_compiler"]["object_determinism"])
        self.assertEqual(
            s["emitting_compiler"]["wrapper_flag"], "--no-object-determinism"
        )

    def test_message_o_srt_window_only_two_addrs_differ(self) -> None:
        s = json.loads((EV / "summary.json").read_text(encoding="utf-8"))
        m = s["message_o"]
        self.assertEqual(m["n_diff_bytes"], 2)
        self.assertTrue(m["section_payload_identical"])
        self.assertEqual(m["srt_info_symbol"], "_stg_SRT_16_info")
        self.assertEqual(m["swapped_payload_addrs"], ["0xaf50", "0xaf58"])
        self.assertIn("Set.toList", m["order_operation"])
        self.assertIn("nonDetCmpUnique", m["order_operation"])
        win = json.loads((EV / "message-srt-window.json").read_text(encoding="utf-8"))
        self.assertEqual(set(win["diff_addrs"]), {"0xaf50", "0xaf58"})
        self.assertEqual(
            {win["baseline"]["0xaf50"], win["baseline"]["0xaf58"]},
            set(m["swapped_targets"]),
        )

    def test_noregs_binds_showUnique_and_buildSRT_UniqSM(self) -> None:
        s = json.loads((EV / "summary.json").read_text(encoding="utf-8"))
        n = s["noregs_o"]
        self.assertEqual(n["n_diff_bytes"], 9)
        self.assertEqual(n["n_diff_in_strtab"], 9)
        self.assertIn("showUnique", n["printing_api"])
        self.assertIn("pprUniqueAlways", n["printing_api"])
        self.assertIn("mkSRTLabel", n["srt_label_api"])
        self.assertIn("UniqSM", n["srt_label_api"])

    def test_excerpts_contrast_984_ord_vs_914_stableNameCmp(self) -> None:
        ord984 = (
            EV / "ghc-9.8.4-excerpts/CLabel-Ord-IdLabel.hs"
        ).read_text(encoding="utf-8")
        name984 = (EV / "ghc-9.8.4-excerpts/Name-Ord-nonDet.hs").read_text(
            encoding="utf-8"
        )
        ord914 = (
            EV / "ghc-9.14-excerpts/CLabel-Ord-IdLabel-stableNameCmp.hs"
        ).read_text(encoding="utf-8")
        self.assertIn("compare a1 a2", ord984)
        self.assertNotIn("stableNameCmp", ord984)
        self.assertIn("nonDetCmpUnique", name984)
        self.assertIn("stableNameCmp", ord914)
        build = (EV / "ghc-9.8.4-excerpts/Build-buildSRT-UniqSM.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("UniqSM", build)
        self.assertIn("mkSRTLabel", build)
        ppr = (EV / "ghc-9.8.4-excerpts/CLabel-SRTLabel-ppr.hs").read_text(
            encoding="utf-8"
        )
        self.assertIn("pprUniqueAlways", ppr)
        self.assertIn("srt", ppr)

    def test_locus_separates_facts_and_inferences(self) -> None:
        locus = (EV / "locus.md").read_text(encoding="utf-8")
        self.assertIn("## Facts", locus)
        self.assertIn("## Inferences (not facts)", locus)
        self.assertIn("## Shared causal lever", locus)
        self.assertIn("bootstrap_ghc_9_8_4_unique_nondeterminism_in_stage1_codegen", locus)
        self.assertIn("Set.toList", locus)

    def test_prior_mechanism_review_still_forbade_impl_before_this_slice(self) -> None:
        conc = json.loads((MECH_REVIEW / "conclusion.json").read_text(encoding="utf-8"))
        self.assertFalse(conc["implementation_permitted"])
        self.assertFalse(conc["single_causal_lever_proven"])

    def test_locus_review_accepts_shared_lever_blocks_impl(self) -> None:
        review_dir = (
            ROOT
            / "oracle/0001/evidence/2026-08-31T004000Z-0020-rev49-t1b-check-stage1-macho-locus-review"
        )
        r = json.loads((review_dir / "review.json").read_text(encoding="utf-8"))
        c = json.loads((review_dir / "conclusion.json").read_text(encoding="utf-8"))
        self.assertEqual(r["verdict"], "ACCEPT-WITH-ERRATA")
        self.assertTrue(r["classes_share_one_lever"])
        self.assertTrue(r["single_causal_lever_proven"])
        self.assertFalse(r["implementation_permitted"])
        self.assertFalse(r["heavy_build_permitted"])
        self.assertTrue(r["message_locus_accepted"])
        self.assertTrue(r["noregs_locus_accepted"])
        self.assertIn("fix surface", c["next_evidence_gap"])


if __name__ == "__main__":
    unittest.main()
