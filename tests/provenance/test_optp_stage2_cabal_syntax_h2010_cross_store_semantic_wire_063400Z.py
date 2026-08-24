#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""063400Z H2010 cross-store semantic wire factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T063400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-cross-store-semantic-wire"
)


class CrossStoreSemanticWire063400ZTests(unittest.TestCase):
    def test_measurements_record_rts_fileexists_before_h2010(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["parent_commit"], "84487ec434850633b58b07edb22191d488d8ac02")
        self.assertEqual(
            m["wired_helper_sha256"],
            "2c780da1d0384297513a1b24cd1c92f260f3b106584e3855aa0e8876f493ebf3",
        )
        self.assertEqual(m["attempt"]["supervise_exit"], 1)
        self.assertIsNone(m["attempt"]["stop_reason"])
        self.assertEqual(m["attempt"]["wall_s"], 1215.0)
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertFalse(m["h2010_stage2_host_cabal_syntax_reached"])
        self.assertFalse(m["stage2_host_cabal_syntax_log_present"])
        self.assertTrue(m["stage1_host_cabal_syntax_completed"])
        self.assertEqual(m["failure_package"], "host:rts-1.0.3-threaded-debug")
        self.assertEqual(m["failure_exception"], "FileExistsError")
        self.assertEqual(
            m["failure_class"],
            "unique_rsp_path_mkdir_FileExistsError_non_dir_shadow",
        )
        self.assertFalse(m["rebuild_used"])
        self.assertTrue(m["recipe_restored"])
        self.assertFalse(m["preflight"]["fully_idle_host_claimed"])
        self.assertEqual(m["preflight"]["ppid1_one_core_pids"], [44488, 47476])

    def test_rts_threaded_debug_log_names_fileexists_at_unique_rsp_path(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        log = (
            EV
            / "captured/plgjvy5hynp8hqf44lhkz2qvhh3a457l-ghc-jvm-native-oracle-9.14"
            / "stage2/logs/host/aarch64-apple-darwin/rts-1.0.3-threaded-debug"
        )
        self.assertTrue(log.is_file())
        text = log.read_text(encoding="utf-8")
        self.assertIn("FileExistsError", text)
        self.assertIn("unique_rsp_path", text)
        self.assertIn("source/rts/.p-det-optp-out-stable", text)
        self.assertEqual(
            m["rts_threaded_debug_log_sha256"],
            "eb368d73872797e8f64f44828f75b9f52970a7888df3baa728aee2aff746da67",
        )

    def test_diagnosis_and_preflight_document_unevaluated_h2010(self) -> None:
        diag = (EV / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("unevaluated", diag.lower())
        self.assertIn("FileExistsError", diag)
        self.assertIn("rel_has_store_hash", diag)
        pre = (EV / "preflight.md").read_text(encoding="utf-8")
        self.assertIn("not claim a fully idle host", pre.lower())
        self.assertIn("4.87", pre)
        self.assertIn("44488", pre)
        orphan = (EV / "orphan-cleanup.md").read_text(encoding="utf-8")
        self.assertIn("45872", orphan)
        self.assertIn("no capture orphans", orphan.lower())

    def test_supervise_uses_3600_no_output_14400_wall(self) -> None:
        text = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertIn("NO_OUTPUT = 3600", text)
        self.assertIn("WALL = 14400", text)
        self.assertIn("run_supervised", text)
        self.assertIn("terminate_process_group", text)


if __name__ == "__main__":
    unittest.main()
