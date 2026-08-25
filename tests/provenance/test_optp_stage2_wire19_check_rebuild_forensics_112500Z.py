#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of wire-19 check-rebuild nondeterminism + forensics.

No compiler build. Does not edit nix/native-ghc.nix. Does not claim AC6.
No wire 20. No fix decision.
"""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GOAL = ROOT / "goals/0020-native-ghc-reproducible-oracle-provenance.md"
EV = (
    ROOT
    / "oracle/0001/evidence/2026-08-25T112500Z-0020-p-det-optp-stage2-native-ghc-check-rebuild-standing-auth-wire-19"
)
BASELINE_GHC = "d48ea7725e436d3e66f6854d10206024fc43154f0c406e8cb9bfef31fa2c8a7f"
CHECK_GHC = "c6627d615a0cdee86373f956d0b584198e6d210d29c6731fccc1d32ac37eb60f"
BASELINE_NAR = "sha256:1ppavbj533acx7bawvfyk6nsxqa5jxxxmgi3f60a65prxpdzhz5k"
CHECK_NAR32 = "095gbjndijkvk5vjvyjiwk9rd8xpzc1ka113gxb7wplhmchrrwq6"
DRV = "4wma2186y8iigv06dwscv0a2xld4587n-ghc-jvm-native-oracle-9.14.drv"
OUT_BASE = "1jsdhs6s2wzq7ip8j4qc8ka66ahh39vy-ghc-jvm-native-oracle-9.14"
OUT_CHECK = "vpfkzw57j6m2diqwrziyjzgwqyn08f0b-ghc-jvm-native-oracle-9.14"


class Wire19CheckRebuildForensicsTests(unittest.TestCase):
    def test_supervise_and_nix_proved_nondeterminism(self) -> None:
        log = (EV / "nix-build.stderr.log").read_text(encoding="utf-8", errors="replace")
        self.assertIn("checking outputs of", log)
        self.assertIn(DRV, log)
        self.assertIn("may not be deterministic", log)
        self.assertIn(OUT_BASE, log)
        done = (EV / "supervise.stdout").read_text(encoding="utf-8", errors="replace")
        self.assertIn("done exit=1", done)
        self.assertIn("wall=2562.4s", done)
        dec = json.loads((EV / "decision.json").read_text(encoding="utf-8"))
        self.assertEqual(dec["status"], "done")
        self.assertFalse(dec["result"]["ac6"])
        self.assertTrue(dec["result"]["real_check_rebuild"])
        self.assertEqual(dec["result"]["kind"], "nix_proved_nondeterminism")
        self.assertFalse(dec["next"]["retry_permitted"])
        self.assertFalse(dec["next"]["fix_decision_permitted"])

    def test_identities_and_comparison(self) -> None:
        cmp_ = json.loads((EV / "comparison.json").read_text(encoding="utf-8"))
        self.assertFalse(cmp_["ac6_second_build_reproduces"])
        self.assertEqual(cmp_["original"]["binary_sha256_ghc"], BASELINE_GHC)
        self.assertEqual(cmp_["rebuild"]["binary_sha256_ghc"], CHECK_GHC)
        self.assertEqual(cmp_["original"]["nix_store_query_hash"], BASELINE_NAR)
        self.assertEqual(cmp_["rebuild"]["nix_hash_path_base32"], CHECK_NAR32)
        self.assertIn(OUT_CHECK, cmp_["rebuild"]["out"])
        self.assertEqual(cmp_["file_compare"]["changed"], 13556)
        self.assertEqual(cmp_["file_compare"]["changed_by_suffix"][".hi"], 11367)
        self.assertTrue(cmp_["bin_ghc"]["diff_only_uuid_and_codesig"])
        self.assertEqual(cmp_["bin_ghc"]["total_diff_bytes"], 1069)
        self.assertFalse(cmp_["bin_ghc"]["unique_ascii_strings_differ"])
        emb = json.loads((EV / "forensics/embedded-paths.json").read_text(encoding="utf-8"))
        self.assertEqual(emb["original_nonces"], [])
        self.assertEqual(emb["rebuild_nonces"], [])
        self.assertEqual(emb["hi_with_nonce_count"], 0)
        macho = json.loads((EV / "forensics/mach-o.json").read_text(encoding="utf-8"))
        self.assertEqual(macho["total_diff_bytes"], 1069)
        self.assertEqual(macho["payload_outside_uuid_and_codesig_diff_bytes"], 0)
        self.assertFalse(macho["check_ghc_executed"])

    def test_hi_sample_flags_fp_class(self) -> None:
        hi = json.loads((EV / "forensics/hi-header.json").read_text(encoding="utf-8"))
        dummy = next(p for p in hi["sample_semantic"] if p["path"].endswith("Dummy.hi") and "ghc-prim" in p["path"])
        self.assertTrue(dummy["abi_equal"])
        self.assertFalse(dummy["flags_fp_equal"])
        self.assertFalse(dummy["iface_hash_equal"])
        self.assertEqual(
            set(dummy["differing_fields"]),
            {"flags fingerprint", "interface hash"},
        )
        self.assertEqual(dummy["binary_first_diff_offset"], 13)
        self.assertTrue(dummy["ppr_equal_except_iface_and_flags_fp"])

    def test_goal_records_wire19_failure_not_ac6(self) -> None:
        text = GOAL.read_text(encoding="utf-8")
        self.assertIn("vpfkzw57", text)
        self.assertIn("may not be deterministic", text)
        self.assertIn("AC6 false", text)
        self.assertIn("No wire 20", text)
        self.assertIn("adversarial review", text.lower())
        self.assertIn(
            "A second clean build (or Nix substitution from the same\n"
            "      derivation identity) reproduces the binary SHA-256 or the Nix\n"
            "      output hash.",
            text,
        )
        self.assertIn("- [ ] A second clean build", text)

    def test_root_cause_separates_facts_and_hypotheses(self) -> None:
        rc = (EV / "root-cause.md").read_text(encoding="utf-8")
        self.assertIn("## Facts", rc)
        self.assertIn("## Hypotheses (not decisions)", rc)
        self.assertIn("LC_UUID", rc)
        self.assertIn("flags fingerprint", rc)
        self.assertIn("No fix decision", rc)


if __name__ == "__main__":
    unittest.main()
