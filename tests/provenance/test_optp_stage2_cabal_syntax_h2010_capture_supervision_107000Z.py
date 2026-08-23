#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""107000Z capture supervision defect: documented facts + retry gate (fail-first)."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T107000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-wire"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T108000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-capture-supervision-review"
)
AGENT_SUPERVISOR = ROOT / "scripts/agent_supervisor.py"


class CaptureSupervision107000ZTests(unittest.TestCase):
    def test_measurements_record_supervision_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["supervision_failure"])
        self.assertEqual(
            m["supervision_failure_class"],
            "blocking_readline_no_output_cap_bypass",
        )
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertEqual(m["attempt1"]["silence_after_last_heartbeat_s"], 2634)
        self.assertEqual(m["no_output_cap_s"], 1200)
        a1 = m["attempt1"]
        self.assertEqual(a1["supervisor_python_pid"], 31207)
        self.assertEqual(a1["nix_build_child_pid"], 31218)
        self.assertEqual(a1["operator_sigterm_target_pid"], 31207)
        self.assertEqual(a1["orphaned_nix_child_pid"], 31218)
        self.assertEqual(a1["orphan_reparented_to_pid"], 1)
        self.assertIn("did_not_prevent_orphan", a1["killpg_outcome"])
        a2 = m["attempt2_unauthorized"]
        self.assertEqual(a2["supervisor_python_pid"], 47855)
        self.assertEqual(a2["nix_build_child_pid"], 47861)
        self.assertFalse(a2["capture_realization"])

    def test_107000Z_supervise_documents_blocking_readline_defect(self) -> None:
        text = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertIn("proc.stdout.readline()", text)
        self.assertIn("NO_OUTPUT = 1200", text)

    def test_retry_gate_supervise_must_delegate_to_agent_supervisor(self) -> None:
        """Fail-first: passes only after supervisor fix authorizes capture retry."""
        text = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertTrue(AGENT_SUPERVISOR.is_file())
        self.assertIn("run_supervised", text)
        self.assertNotIn("proc.stdout.readline()", text)

    def test_108000Z_review_blocks_retry_until_supervisor_fixed(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertFalse(report["may_retry_capture"])
        self.assertFalse(report["may_wire_semantic"])
        self.assertIn("blocking readline", report["verdict"].lower())


if __name__ == "__main__":
    unittest.main()
