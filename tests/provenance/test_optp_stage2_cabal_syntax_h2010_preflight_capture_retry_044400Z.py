#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""044400Z H2010 preflight capture retry factual tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T044400Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-preflight-capture-retry"
)


class CapturePreflightRetry044400ZTests(unittest.TestCase):
    def test_measurements_record_stage2_failure_not_cap(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["retry"]["stop_reason"], None)
        self.assertEqual(m["retry"]["nix_exit"], 1)
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertTrue(m["stage2_host_cabal_syntax_build_failed"])
        self.assertEqual(m["stage2_host_cabal_syntax_exit_code"], 2)
        self.assertFalse(m["preflight"]["fully_idle_host_claimed"])
        self.assertTrue(m["preflight"]["burner_28_loop_groups_absent"])

    def test_preflight_documents_not_fully_idle(self) -> None:
        text = (EV / "preflight.md").read_text(encoding="utf-8")
        self.assertIn("not claim a fully idle host", text.lower())
        self.assertIn("7–8", text)
        self.assertIn("20% → 45%", text)

    def test_supervise_uses_3600_no_output_14400_wall(self) -> None:
        text = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertIn("NO_OUTPUT = 3600", text)
        self.assertIn("WALL = 14400", text)
        self.assertIn("run_supervised", text)


if __name__ == "__main__":
    unittest.main()
