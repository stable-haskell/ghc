#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""073400Z standing-auth H2010 wire factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T073400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire"
)


class StandingAuthWire073400ZTests(unittest.TestCase):
    def test_measurements_record_package_env_failure_before_h2010_gate(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(
            m["parent_commit"], "736c4897663a0b6b7eac26c84b6184516bcb34b8"
        )
        self.assertEqual(
            m["wired_helper_sha256"],
            "e7282a3d6ab975028b281392c0a05f478661b3041fbd4fffd977242d3927912e",
        )
        self.assertEqual(m["attempt"]["supervise_exit"], 1)
        self.assertIsNone(m["attempt"]["stop_reason"])
        self.assertAlmostEqual(m["attempt"]["wall_s"], 1882.1)
        self.assertTrue(m["rts_threaded_debug_completed"])
        self.assertTrue(m["h2010_stage2_host_cabal_syntax_reached"])
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertFalse(m["optp_out_stable_error_in_cabal_syntax_log"])
        self.assertFalse(m["optp_shadow_rel_trace_in_cabal_syntax_log"])
        self.assertEqual(m["stage2_host_cabal_syntax_log_lines"], 4)
        self.assertEqual(m["failure_package"], "host:Cabal-syntax-3.17.0.0")
        self.assertEqual(m["failure_class"], "package_env_absolutized_sentinel")
        self.assertFalse(m["rebuild_used"])
        self.assertTrue(m["recipe_restored"])
        self.assertFalse(m["preflight"]["fully_idle_host_claimed"])

    def test_cabal_syntax_log_names_package_env_equals_dash(self) -> None:
        log = (
            EV
            / "captured/w5dazzd4ldvsc1zidnqshl2n0x5fzcwq-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
        )
        self.assertTrue(log.is_file())
        text = log.read_text(encoding="utf-8")
        self.assertIn("Cabal-syntax/=-", text)
        self.assertNotIn("OptPOutStableError", text)
        self.assertNotIn("OptPShadowRelTrace", text)
        self.assertEqual(len(text.strip().splitlines()), 4)

    def test_rts_threaded_debug_completed(self) -> None:
        log = (
            EV
            / "captured/w5dazzd4ldvsc1zidnqshl2n0x5fzcwq-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/rts-1.0.3-threaded-debug"
        )
        text = log.read_text(encoding="utf-8")
        self.assertIn("Installing internal library threaded-debug", text)
        self.assertNotIn("FileExistsError", text)

    def test_diagnosis_and_orphan_docs(self) -> None:
        diag = (EV / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("unevaluated", diag.lower())
        self.assertIn("Cabal-syntax/=-", diag)
        self.assertIn("e7282a3d", diag)
        orphan = (EV / "orphan-cleanup.md").read_text(encoding="utf-8")
        self.assertIn("75384", orphan)
        self.assertIn("75385", orphan)


if __name__ == "__main__":
    unittest.main()
