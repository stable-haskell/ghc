#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization: stage1 Mach-O residual mechanism study (230500Z).

Binds read-only evidence that sampled stage1 .o section payloads are identical
and residuals split into unique-label spelling vs stable DATA reloc swaps.
No compiler build. Does not edit nix/. Does not claim AC6 or a single fix lever.
"""
from __future__ import annotations

import json
import unittest
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T230500Z-0020-rev49-t1b-check-stage1-macho-mechanism-study"
)
PRIOR_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T224000Z-0020-rev49-t1b-check-stage1-macho-residual-review"
)
MECH_REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T231000Z-0020-rev49-t1b-check-stage1-macho-mechanism-review"
)


def is_uniq_local(name: str) -> bool:
    if name.startswith(("_ghc", "_stg", "_rts", "_newCafe")):
        return False
    if name.startswith("_L"):
        return True
    if name.startswith("_i") and name.endswith("_str"):
        return True
    return False


def norm_sym_key(name: str, n_type: int, n_sect: int, n_desc: int, n_value: int):
    if is_uniq_local(name):
        suffix = name.rsplit("_", 1)[-1] if "_" in name[1:] else ""
        return ("UNIQ", suffix, n_type, n_sect, n_desc, n_value)
    return ("STABLE", name, n_type, n_sect, n_desc, n_value)


def classify_synthetic_objects(
    *,
    text_a: bytes,
    text_b: bytes,
    syms_a: list[tuple[str, int, int, int]],
    syms_b: list[tuple[str, int, int, int]],
    relocs_a: list[tuple[int, str]],
    relocs_b: list[tuple[int, str]],
) -> str:
    """Minimal seam: section bytes vs uniq-normalize vs stable reloc swap."""
    if text_a != text_b:
        return "section_payload_differs"
    ka = Counter(
        norm_sym_key(n, t, s, 0, v) for (n, t, s, v) in syms_a
    )
    kb = Counter(
        norm_sym_key(n, t, s, 0, v) for (n, t, s, v) in syms_b
    )
    if ka != kb:
        return "normalized_residual_other"

    def reloc_ms(relocs, syms):
        names = [n for (n, *_rest) in syms]
        out = []
        for addr, tgt in relocs:
            if is_uniq_local(tgt):
                # map through defining sym record
                match = next(s for s in syms if s[0] == tgt)
                out.append((addr, norm_sym_key(match[0], match[1], match[2], 0, match[3])))
            else:
                out.append((addr, ("STABLE", tgt)))
        return Counter(out)

    if reloc_ms(relocs_a, syms_a) != reloc_ms(relocs_b, syms_b):
        # detect pure pairwise stable swap on two addrs
        ma = {a: t for a, t in relocs_a if not is_uniq_local(t)}
        mb = {a: t for a, t in relocs_b if not is_uniq_local(t)}
        if set(ma) == set(mb) and sorted(ma.values()) == sorted(mb.values()) and ma != mb:
            return "stable_data_reloc_target_swap"
        return "normalized_residual_other"
    if relocs_a == relocs_b and [s[0] for s in syms_a] != [s[0] for s in syms_b]:
        return "equal_after_uniq_normalize"
    if relocs_a == relocs_b:
        return "equal_after_uniq_normalize"
    # normalized reloc multiset equal but order differs
    return "equal_after_uniq_normalize"


class T1bCheckStage1MachoMechanismStudyTests(unittest.TestCase):
    def test_summary_rejects_instruction_byte_root_and_blocks_impl(self) -> None:
        s = json.loads((EV / "summary.json").read_text(encoding="utf-8"))
        self.assertEqual(s["kind"], "stage1-macho-mechanism-study")
        self.assertFalse(s["ac6"])
        self.assertFalse(s["implementation_permitted"])
        self.assertFalse(s["heavy_build_permitted"])
        self.assertFalse(s["single_causal_lever_proven"])
        self.assertFalse(s["instruction_bytes_differ_in_sample"])
        self.assertFalse(s["uuid_codesig_only"])
        self.assertFalse(s["path_embed_root"])
        self.assertFalse(s["option_a_broadened"])
        self.assertFalse(s["t1b_altered"])
        self.assertEqual(s["section_payload_differs_count"], 0)
        self.assertEqual(
            s["section_payload_identical_count"], s["n_objects_studied"]
        )
        self.assertGreaterEqual(s["equal_after_uniq_normalize_count"], 10)
        self.assertGreaterEqual(s["stable_data_reloc_target_swap_count"], 1)
        self.assertEqual(
            s["dominant_observable_class"],
            "stage1_ncg_local_unique_label_spelling_nondet",
        )
        self.assertEqual(
            s["secondary_observable_class"],
            "stage1_data_reloc_stable_target_pair_swap",
        )

    def test_message_o_is_two_byte_stable_reloc_swap(self) -> None:
        s = json.loads((EV / "summary.json").read_text(encoding="utf-8"))
        m = s["message_o"]
        self.assertEqual(m["n_diff_bytes"], 2)
        self.assertTrue(m["section_payload_identical"])
        self.assertTrue(m["nlist_identical"])
        self.assertTrue(m["strtab_identical"])
        self.assertEqual(m["class_"], "stable_data_reloc_target_swap")
        swaps = m["stable_addr_swaps"]
        self.assertEqual(len(swaps), 2)
        names = {swaps[0]["target_a"], swaps[0]["target_b"]}
        self.assertEqual(
            names,
            {
                "_ghcizm9zi14_GHCiziFFI_zdfBinaryFFIType_closure",
                "_ghcizm9zi14_GHCiziRemoteTypes_zdfBinaryRemoteRef_closure",
            },
        )

    def test_noregs_o_strtab_only_unique_spelling(self) -> None:
        s = json.loads((EV / "summary.json").read_text(encoding="utf-8"))
        n = s["noregs_o"]
        self.assertEqual(n["n_diff_bytes"], 9)
        self.assertEqual(n["n_diff_in_strtab"], 9)
        self.assertEqual(n["n_diff_in_nlist"], 0)
        self.assertTrue(n["section_payload_identical"])
        self.assertEqual(n["class_"], "equal_after_uniq_normalize")

    def test_sample_rows_never_claim_section_payload_diff(self) -> None:
        rows = json.loads((EV / "samples.json").read_text(encoding="utf-8"))["rows"]
        self.assertGreaterEqual(len(rows), 15)
        for r in rows:
            self.assertTrue(r["section_payload_identical"])
            self.assertNotEqual(r["class_"], "section_payload_differs")

    def test_prior_review_still_blocks_implementation(self) -> None:
        conc = json.loads((PRIOR_REVIEW / "conclusion.json").read_text(encoding="utf-8"))
        self.assertFalse(conc["implementation_permitted"])
        self.assertFalse(conc["heavy_build_permitted"])

    def test_mechanism_review_blocks_until_single_lever(self) -> None:
        r = json.loads((MECH_REVIEW / "review.json").read_text(encoding="utf-8"))
        conc = json.loads((MECH_REVIEW / "conclusion.json").read_text(encoding="utf-8"))
        self.assertEqual(r["verdict"], "ACCEPT-WITH-ERRATA")
        self.assertFalse(r["implementation_permitted"])
        self.assertFalse(r["heavy_build_permitted"])
        self.assertFalse(r["single_causal_lever_proven"])
        self.assertFalse(r["codegen_payload_root"])
        self.assertFalse(r["instruction_bytes_differ_in_sample"])
        self.assertEqual(
            r["smallest_root_class"],
            "stage1_macho_symtab_reloc_metadata_nondet",
        )
        self.assertEqual(
            r["dominant_observable_class"],
            "stage1_ncg_local_unique_label_spelling_nondet",
        )
        self.assertEqual(
            r["secondary_observable_class"],
            "stage1_data_reloc_stable_target_pair_swap",
        )
        self.assertFalse(conc["implementation_permitted"])
        self.assertIn("shares one causal root", conc["next_evidence_gap"])

    def test_next_evidence_gap_names_reloc_vs_uniq_split(self) -> None:
        gap = (EV / "next-evidence-gap.md").read_text(encoding="utf-8")
        self.assertIn("stable `__DATA,__data` reloc target pair-swap", gap)
        self.assertIn("unique local-label spelling", gap)
        self.assertIn("implementation_permitted", gap)
        mech = (EV / "mechanism.md").read_text(encoding="utf-8")
        self.assertIn("## Facts (labeled)", mech)
        self.assertIn("## Hypotheses (not decisions)", mech)

    def test_synthetic_classifier_distinguishes_classes(self) -> None:
        text = b"\x00" * 32
        # unique spelling only at same addr
        syms_a = [("_LcAAA_info", 0x0E, 1, 0x10), ("_foo", 0x0F, 1, 0x20)]
        syms_b = [("_LcBBB_info", 0x0E, 1, 0x10), ("_foo", 0x0F, 1, 0x20)]
        self.assertEqual(
            classify_synthetic_objects(
                text_a=text,
                text_b=text,
                syms_a=syms_a,
                syms_b=syms_b,
                relocs_a=[(0, "_foo")],
                relocs_b=[(0, "_foo")],
            ),
            "equal_after_uniq_normalize",
        )
        # stable reloc swap
        self.assertEqual(
            classify_synthetic_objects(
                text_a=text,
                text_b=text,
                syms_a=[("_foo", 0x0F, 1, 0x20)],
                syms_b=[("_foo", 0x0F, 1, 0x20)],
                relocs_a=[(0x10, "_A_closure"), (0x18, "_B_closure")],
                relocs_b=[(0x10, "_B_closure"), (0x18, "_A_closure")],
            ),
            "stable_data_reloc_target_swap",
        )
        # real payload diverge
        self.assertEqual(
            classify_synthetic_objects(
                text_a=b"\x01",
                text_b=b"\x02",
                syms_a=[],
                syms_b=[],
                relocs_a=[],
                relocs_b=[],
            ),
            "section_payload_differs",
        )


if __name__ == "__main__":
    unittest.main()
