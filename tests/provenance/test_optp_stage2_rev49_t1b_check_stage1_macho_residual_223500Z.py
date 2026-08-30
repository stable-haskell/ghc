#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization: T1b --check stage1 Mach-O residual is not UUID-only.

Binds 223500Z characterization + 224000Z residual review.
No compiler build. Does not edit nix/. Does not claim AC6.
implementation_permitted remains false until a single causal lever is proven.
"""
from __future__ import annotations

import hashlib
import json
import struct
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CHAR = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T223500Z-0020-rev49-t1b-check-stage1-macho-residual-characterization"
)
REVIEW = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T224000Z-0020-rev49-t1b-check-stage1-macho-residual-review"
)
CHECK_PKG = (
    ROOT
    / "oracle/0001/evidence/2026-08-30T211000Z-0020-rev49-t1b-allowlist-same-drv-nix-build-check-package"
)


def _mask_uuid_region(blob: bytes, uuid_raw: bytes) -> bytes:
    out = bytearray(blob)
    idx = 0
    while True:
        j = bytes(out).find(uuid_raw, idx)
        if j < 0:
            break
        for k in range(16):
            out[j + k] = 0
        idx = j + 16
    return bytes(out)


def classify_synthetic_pair(a: bytes, b: bytes, uuid_a: bytes, uuid_b: bytes) -> str:
    """Minimal seam: UUID-mask equality vs residual payload drift."""
    if a == b:
        return "identical"
    if len(a) != len(b):
        return "size_differs"
    ma = _mask_uuid_region(a, uuid_a)
    mb = _mask_uuid_region(b, uuid_b)
    # also mask the other uuid bytes if present
    ma = _mask_uuid_region(ma, uuid_b)
    mb = _mask_uuid_region(mb, uuid_a)
    if ma == mb:
        return "uuid_and_or_codesig_only"
    return "payload_or_codegen"


class T1bCheckStage1MachoResidualCharacterizationTests(unittest.TestCase):
    def test_summary_rejects_uuid_only_as_root(self) -> None:
        s = json.loads((CHAR / "summary.json").read_text(encoding="utf-8"))
        self.assertEqual(s["kind"], "stage1-macho-residual-characterization")
        self.assertFalse(s["ac6"])
        self.assertFalse(s["option_a_broadened"])
        self.assertFalse(s["t1b_altered"])
        self.assertEqual(s["sample_o_uuid_codesig_only"], 0)
        self.assertEqual(s["sample_o_store_path_embed_diff"], 0)
        self.assertEqual(s["sample_o_scratch_hash_present"], 0)
        self.assertEqual(s["ar_zero_date_equal_count"], 0)
        self.assertGreaterEqual(s["n_stage1_o_differ"], 1900)
        self.assertEqual(
            s["hypothesis"],
            "stage1_object_payload_or_codegen_nondet_beyond_uuid",
        )
        kinds = s["sample_o_kind_counts"]
        self.assertNotIn("uuid_and_or_codesig_only", kinds)
        self.assertGreaterEqual(kinds.get("payload_or_codegen", 0), 30)

    def test_sample_o_rows_have_no_scratch_embed(self) -> None:
        rows = json.loads((CHAR / "sample-o.json").read_text(encoding="utf-8"))["rows"]
        self.assertGreaterEqual(len(rows), 30)
        for r in rows:
            self.assertFalse(r.get("has_scratch_a"))
            self.assertFalse(r.get("has_scratch_b"))
            self.assertNotEqual(r["kind"], "uuid_and_or_codesig_only")
            self.assertNotEqual(r.get("path_class"), "store_path_embed_diff")

    def test_check_package_conclusion_t1b_closed_stage1_hi_equal(self) -> None:
        c = json.loads((CHECK_PKG / "conclusion.json").read_text(encoding="utf-8"))
        self.assertTrue(c["t1b_sticky_closed"])
        self.assertTrue(c["paths_star_hi_all_equal"])
        self.assertTrue(c["stage1_hi_all_equal"])
        self.assertFalse(c["ac6"])
        self.assertEqual(c["exit_code"], 1)

    def test_residual_review_forbids_implementation(self) -> None:
        r = json.loads((REVIEW / "review.json").read_text(encoding="utf-8"))
        conc = json.loads((REVIEW / "conclusion.json").read_text(encoding="utf-8"))
        self.assertEqual(r["verdict"], "ACCEPT-WITH-ERRATA")
        self.assertFalse(r["implementation_permitted"])
        self.assertIsNone(r["minimal_permitted_fix"])
        self.assertFalse(r["heavy_build_permitted"])
        self.assertFalse(r["uuid_codesig_only"])
        self.assertFalse(r["path_embed_root"])
        self.assertTrue(r["codegen_payload_root"])
        self.assertEqual(
            r["smallest_root_class"],
            "stage1_object_payload_or_codegen_nondet_beyond_uuid",
        )
        self.assertFalse(conc["implementation_permitted"])
        self.assertFalse(conc["ac6"])
        self.assertIn("Option A Cabal eeee placeholder", r["protected_surfaces"])
        self.assertIn("T1/T1b TOOL_PATHS_BASENAMES allowlist", r["protected_surfaces"])

    def test_synthetic_classifier_distinguishes_uuid_only_from_payload(self) -> None:
        """Failing-first seam: payload drift must not classify as UUID-only."""
        uuid_a = bytes.fromhex("00112233445566778899aabbccddeeff")
        uuid_b = bytes.fromhex("ffeeddccbbaa99887766554433221100")
        # fake macho-ish blobs with uuid embedded mid-file
        prefix = b"\xcf\xfa\xed\xfe" + b"\x00" * 60
        suffix_same = b"PAYLOAD_IDENTICAL_REGION_0123456789"
        a_uuid_only = prefix + uuid_a + suffix_same
        b_uuid_only = prefix + uuid_b + suffix_same
        self.assertEqual(
            classify_synthetic_pair(a_uuid_only, b_uuid_only, uuid_a, uuid_b),
            "uuid_and_or_codesig_only",
        )
        a_payload = prefix + uuid_a + suffix_same + b"LABEL_A"
        b_payload = prefix + uuid_b + suffix_same + b"LABEL_B"
        self.assertEqual(
            classify_synthetic_pair(a_payload, b_payload, uuid_a, uuid_b),
            "payload_or_codegen",
        )
        # size drift
        self.assertEqual(
            classify_synthetic_pair(a_uuid_only, a_uuid_only + b"x", uuid_a, uuid_a),
            "size_differs",
        )

    def test_root_cause_separates_facts_and_hypotheses(self) -> None:
        rc = (CHAR / "root-cause.md").read_text(encoding="utf-8")
        self.assertIn("## Facts", rc)
        self.assertIn("## Hypotheses (not decisions)", rc)
        self.assertIn("UUID/codesig-only", rc)
        self.assertIn("AC6", rc)
        self.assertIn("Option A", rc)


if __name__ == "__main__":
    unittest.main()
