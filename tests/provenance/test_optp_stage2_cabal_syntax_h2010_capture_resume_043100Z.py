#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""043100Z H2010 capture resume: wall timeout facts and OD-H2010-CAP."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-24T043100Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-resume"
)


class CaptureResume043100ZTests(unittest.TestCase):
    def test_measurements_record_wall_timeout_with_3600_no_output(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["no_output_cap_s"], 3600)
        self.assertEqual(m["wall_cap_s"], 14400)
        self.assertEqual(m["resume"]["stop_reason"], "timeout")
        self.assertEqual(m["resume"]["supervise_exit"], 124)
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertFalse(m["orphan_cleanup_required"])
        self.assertFalse(m["rebuild_used"])
        self.assertIn("OD-H2010-CAP", m["operator_decisions"])

    def test_supervise_uses_agent_supervisor_and_3600(self) -> None:
        text = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertIn("run_supervised", text)
        self.assertIn("NO_OUTPUT = 3600", text)
        self.assertIn("WALL = 14400", text)
        self.assertNotIn("readline()", text)

    def test_authorized_records_cap_decision(self) -> None:
        auth = (EV / "AUTHORIZED").read_text(encoding="utf-8")
        self.assertIn("3600", auth)
        self.assertIn("594d9b63", auth)
        self.assertIn("No --rebuild", auth)

    def test_host_starvation_finding_recorded(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["host_starvation_contaminated"])
        self.assertFalse(m["intrinsic_four_hour_requirement_claimed"])
        hs = m["host_starvation"]
        self.assertEqual(hs["cabal_pid"], 20364)
        self.assertEqual(hs["idle_percent"], 0)
        self.assertGreaterEqual(hs["unrelated_zw3rk_vnc_burner_command_processes_ge"], 86)
        self.assertFalse(hs["burner_kill_performed"])
        text = (EV / "host-starvation.md").read_text(encoding="utf-8")
        self.assertIn("host-starvation contaminated", text)
        self.assertIn("20364", text)
        self.assertIn("MUST-NOT", text)


if __name__ == "__main__":
    unittest.main()
