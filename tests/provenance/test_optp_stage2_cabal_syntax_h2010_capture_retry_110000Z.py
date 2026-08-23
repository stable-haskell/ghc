#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""110000Z H2010 capture retry: factual measurements and supervision outcome."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T110000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-retry"
)
PRIOR = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T107000Z-0020-p-det-optp-stage2-cabal-syntax-h2010-probe-shadow-rel-capture-wire"
)


class CaptureRetry110000ZTests(unittest.TestCase):
    def test_measurements_record_no_output_abort_without_supervision_failure(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["supervision_failure"])
        self.assertEqual(m["retry"]["stop_reason"], "no-output")
        self.assertEqual(m["retry"]["supervise_exit"], 124)
        self.assertFalse(m["h2010_falsifier_evaluated"])
        self.assertFalse(m["orphan_cleanup_required"])
        self.assertEqual(m["no_output_cap_s"], 1200)
        self.assertEqual(m["wired_helper_sha256"], m["live_helper_retained_sha256"])

    def test_prior_107000Z_attempt1_broken_script_unchanged(self) -> None:
        broken = PRIOR / "supervise_nix_build.attempt1-broken.py"
        text = broken.read_text(encoding="utf-8")
        self.assertIn("proc.stdout.readline()", text)
        self.assertTrue((PRIOR / "wrapper.attempt1.log").is_file())
        self.assertTrue((PRIOR / "nix-build.attempt1.log").is_file())

    def test_retry_supervise_uses_agent_supervisor(self) -> None:
        text = (EV / "supervise_nix_build.py").read_text(encoding="utf-8")
        self.assertIn("run_supervised", text)
        self.assertNotIn("readline()", text)
        self.assertIn("wait_process_group_gone", text)

    def test_diagnosis_states_ord1_unevaluated(self) -> None:
        diag = (EV / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("unevaluated", diag)
        self.assertIn("no-output cap", diag)
        self.assertIn("no orphans", diag)


if __name__ == "__main__":
    unittest.main()
