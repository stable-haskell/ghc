#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""107000Z supervision defect: agent_supervisor reference + recorded facts."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T107000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-wire"
)
AGENT_SUPERVISOR = ROOT / "scripts/agent_supervisor.py"


class EvidenceSuperviseNoOutputTests(unittest.TestCase):
    def test_107000Z_measurements_record_supervision_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["supervision_failure"])
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertEqual(m["attempt1"]["supervisor_python_pid"], 31207)
        self.assertEqual(m["attempt1"]["nix_build_child_pid"], 31218)
        self.assertGreater(
            m["attempt1"]["silence_after_last_heartbeat_s"], m["no_output_cap_s"]
        )

    def test_107000Z_supervise_script_has_documented_readline_defect(self) -> None:
        text = (
            EV / "supervise_nix_build.attempt1-broken.py"
        ).read_text(encoding="utf-8")
        self.assertIn("proc.stdout.readline()", text)

    def test_fixed_h2010_supervise_delegates_to_agent_supervisor(self) -> None:
        text = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertIn("run_supervised", text)
        self.assertNotIn("readline()", text)

    def test_agent_supervisor_polls_without_blocking_readline(self) -> None:
        text = AGENT_SUPERVISOR.read_text(encoding="utf-8")
        self.assertIn("poll_seconds", text)
        self.assertIn("time.sleep(poll_seconds)", text)
        self.assertNotIn("readline()", text)


if __name__ == "__main__":
    unittest.main()
