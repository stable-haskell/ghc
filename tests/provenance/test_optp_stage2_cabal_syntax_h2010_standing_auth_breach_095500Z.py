#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""095500Z wire 4 infrastructure-invalid supervision breach tests."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T095500Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-4"
)


class SupervisionBreach095500ZTests(unittest.TestCase):
    def test_measurements_record_infrastructure_invalid(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["infrastructure_invalid"])
        self.assertEqual(m["failure_class"], "supervision_breach_orphan_nix")
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertEqual(m["attempt"]["nix_child_pid"], 32638)
        self.assertEqual(m["attempt"]["nix_orphan_ppid"], 1)
        self.assertEqual(m["attempt"]["stop_reason"], "supervision_breach")

    def test_logs_stop_at_child_started_without_heartbeat(self) -> None:
        wrap = (EV / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("child_started pid=32638", wrap)
        self.assertNotIn("heartbeat", wrap)
        self.assertNotIn("done exit=", wrap)

    def test_stderr_log_preserved(self) -> None:
        err = EV / "nix-build.stderr.log"
        self.assertTrue(err.is_file())
        self.assertGreater(err.stat().st_size, 80000)


if __name__ == "__main__":
    unittest.main()
