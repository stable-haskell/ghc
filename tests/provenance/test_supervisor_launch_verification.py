#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Regression: launch-verification cannot be hand-promoted or accept vanished supervision."""
from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from verify_supervisor_launch import (  # noqa: E402
    audit_launch_verification_file,
    audit_launch_verification_record,
)

WIRE10 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T101800Z-0020-p-det-optp-stage2-cabal-syntax-h2010-standing-auth-capture-wire-10"
)
WIRE11 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T111800Z-0020-p-det-optp-stage2-hpc-bin-relative-main-abs-standing-auth-wire-11"
)


class SupervisorLaunchVerificationFailFirstTests(unittest.TestCase):
    def test_hand_promoted_note_rejected(self) -> None:
        wrap = WIRE11 / "wrapper.log"
        text = wrap.read_text(encoding="utf-8")
        record = {
            "ok": True,
            "heartbeat_seen": True,
            "note": "supervisor exited after delegating",
        }
        ok, reason = audit_launch_verification_record(
            record, wrap_text=text, stdout_text=text, mode="launch"
        )
        self.assertFalse(ok)
        self.assertEqual(reason, "forbidden_keys:note")

    def test_ok_true_without_heartbeat_in_logs_rejected(self) -> None:
        text = WIRE11 / "wrapper.log"
        body = text.read_text(encoding="utf-8")
        record = {
            "ok": True,
            "heartbeat_seen": True,
            "supervisor_pid": 95229,
            "nix_child_pid": 95231,
            "nix_ppid": 95229,
            "wrapper_bytes": 469,
            "stderr_bytes": 123305,
            "min_wait_s": 0.0,
            "mode": "launch",
        }
        ok, reason = audit_launch_verification_record(
            record, wrap_text=body, stdout_text=body, mode="launch"
        )
        self.assertFalse(ok)
        self.assertEqual(reason, "no_heartbeat_in_logs")

    def test_wire11_audit_fails(self) -> None:
        if not (WIRE11 / "launch-verification.json").is_file():
            self.skipTest("wire 11 launch-verification not present")
        result = audit_launch_verification_file(WIRE11, mode="launch")
        self.assertFalse(result["ok"])
        self.assertIn(
            result["reason"],
            (
                "no_heartbeat_in_logs",
                "forbidden_keys:note",
                "record_ok_false",
                "hand_promoted_note",
                "missing_child_started",
            ),
        )

    def test_wire11_logs_have_no_done_footer(self) -> None:
        wrap = (WIRE11 / "wrapper.log").read_text(encoding="utf-8")
        self.assertIn("child_started", wrap)
        self.assertNotIn("heartbeat", wrap)
        self.assertNotIn("done exit=", wrap)
        self.assertEqual(len(wrap.encode("utf-8")), 469)

    def test_wire10_committed_launch_verification_audits(self) -> None:
        result = audit_launch_verification_file(WIRE10, mode="complete")
        self.assertTrue(result["ok"], result)


class SupervisorLaunchVerificationEvidenceTests(unittest.TestCase):
    def test_wire11_measurements_classified_infrastructure_invalid(self) -> None:
        mpath = WIRE11 / "measurements.json"
        if not mpath.is_file():
            self.skipTest("wire 11 measurements pending commit")
        m = json.loads(mpath.read_text(encoding="utf-8"))
        self.assertEqual(m["wire_class"], "infrastructure_invalid")
        self.assertFalse(m["semantically_valid"])
        self.assertTrue(m["hand_promoted_launch_verification"])


if __name__ == "__main__":
    unittest.main()
