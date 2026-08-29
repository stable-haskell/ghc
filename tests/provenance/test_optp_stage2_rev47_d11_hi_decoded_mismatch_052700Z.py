#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first D11 characterization: decoded .hi drift rrrvffhf vs mbc1anad.

Pins the leading AC6 mismatch observable from committed 170000Z show-iface
dumps. Does not authorize a recipe fix or heavy rebuild.
"""

from __future__ import annotations

import importlib.util
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T170000Z-0020-rev47-same-drv-check-rebuild-standing-auth"
)
D11 = EV / "deep-triage" / "diagnostics-d11" / "d11-summary.json"
SCRIPT = EV / "run_diagnostics_d11.py"
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-29T052700Z-0020-rev47-d11-hi-decoded-mismatch-characterization"
)


def _load_d11_mod():
    spec = importlib.util.spec_from_file_location("d11", SCRIPT)
    if spec is None or spec.loader is None:
        raise AssertionError(SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class Rev47D11HiDecodedMismatchCharacterizationTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not D11.is_file():
            raise unittest.SkipTest("D11 summary missing; run run_diagnostics_d11.py")
        cls.summary = json.loads(D11.read_text(encoding="utf-8"))
        cls.by_id = {t["id"]: t for t in cls.summary["targets"]}

    def test_strip_helper_drops_only_hash_lines(self) -> None:
        mod = _load_d11_mod()
        sample = (
            "interface Foo\n"
            "  ABI hash: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\n"
            "  flag hash: bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\n"
            "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\n"
            "  getBinDir :: IO FilePath\n"
            "  usages: [import  -/  Bar cccccccccccccccccccccccccccccccc\n"
        )
        body = mod.strip_hash_lines(sample)
        self.assertEqual(
            body,
            [
                "interface Foo",
                "  getBinDir :: IO FilePath",
                "  usages: [import  -/  Bar cccccccccccccccccccccccccccccccc",
            ],
        )

    def test_stage1_componentsgraph_flag_hash_only_equal_body(self) -> None:
        t = self.by_id["stage1_Cabal_ComponentsGraph"]
        body = t["body_compare"]
        self.assertTrue(body["body_equal_after_hash_strip_and_store_norm"])
        self.assertEqual(body["remaining_diff_count"], 0)
        self.assertEqual(body["remaining_store_path_string_diffs"], 0)
        differing = t["header_field_compare"]["differing"]
        self.assertIn("flag hash", differing)
        # ABI/src must not appear as header diffs for this representative.
        for k in ("ABI hash", "src hash", "interface hash"):
            self.assertNotIn(k, differing)

    def test_lib_componentsgraph_usage_cascade_not_store_paths(self) -> None:
        t = self.by_id["lib_Cabal_ComponentsGraph"]
        body = t["body_compare"]
        hdr = t["header_field_compare"]
        self.assertFalse(body["body_equal_after_hash_strip_and_store_norm"])
        self.assertEqual(body["remaining_other_lines"], 0)
        self.assertEqual(body["remaining_store_path_string_diffs"], 0)
        self.assertGreater(body["remaining_usage_or_import_fp_lines"], 0)
        self.assertEqual(
            body["remaining_diff_count"],
            body["remaining_usage_or_import_fp_lines"],
        )
        for k in ("ABI hash", "interface hash", "orphan-like hash"):
            self.assertIn(k, hdr["differing"])
        for k in ("src hash", "flags: fingerprint", "opt hash"):
            self.assertIn(k, hdr["equal"])

    def test_paths_cabal_equal_body_src_abi_drift(self) -> None:
        t = self.by_id["lib_Paths_Cabal"]
        body = t["body_compare"]
        hdr = t["header_field_compare"]["differing"]
        self.assertTrue(body["body_equal_after_hash_strip_and_store_norm"])
        self.assertEqual(body["remaining_diff_count"], 0)
        for k in ("ABI hash", "interface hash", "src hash"):
            self.assertIn(k, hdr)
        self.assertNotIn("flags: fingerprint", hdr)

    def test_census_leading_patterns_and_gates(self) -> None:
        c = self.summary["census_facts"]
        self.assertEqual(c["primary_class_counts"]["flags_fingerprint_class"], 3473)
        self.assertEqual(c["primary_class_counts"]["abi_or_src_changed"], 3905)
        self.assertEqual(c["flags_fingerprint_only_iface_stable"], 2937)
        self.assertEqual(c["abi_or_src_with_src_flags_stable_abi_iface_orphan"], 3858)
        self.assertEqual(c["abi_or_src_with_src_hash_in_differing_fields"], 11)
        g = self.summary["gates"]
        self.assertFalse(g["ac6"])
        self.assertFalse(g["fix_permitted"])
        self.assertFalse(g["retry_permitted"])
        self.assertFalse(g["wire20_permitted"])
        self.assertFalse(g["characterization_sufficient_for_fix"])
        self.assertFalse(g["heavy_build_permitted"])
        lead = self.summary["leading_cause_characterization"]
        self.assertEqual(
            lead["label"], "hi_fingerprint_hash_drift_with_equal_printed_core"
        )
        self.assertIn("mbc1anad", " ".join(lead["not_supported_as_leading"]))

    def test_review_package_keeps_fix_closed(self) -> None:
        review = json.loads((REVIEW / "review.json").read_text(encoding="utf-8"))
        self.assertTrue(review["verdict"]["d11_characterization_accepted"])
        self.assertFalse(review["verdict"]["fix_permitted"])
        self.assertFalse(review["verdict"]["retry_permitted"])
        self.assertFalse(review["verdict"]["wire20_permitted"])
        self.assertFalse(review["verdict"]["heavy_build_permitted"])
        self.assertFalse(review["verdict"]["ac6"])


if __name__ == "__main__":
    unittest.main()
