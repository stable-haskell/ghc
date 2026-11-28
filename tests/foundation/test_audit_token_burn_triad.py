# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for scripts/audit_token_burn.py."""

from __future__ import annotations

import datetime
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import audit_token_burn as atb  # noqa: E402


class AuditTokenBurnTriadTest(unittest.TestCase):
    """Positive, negative, and regression tests for the token-burn watchdog."""

    def test_positive_clean_optimal_setup_zero_warnings(self):
        rep = {
            "coordinators": {
                "tier1_neon": {"turns_2h": 4, "rate_2h": 2.0, "invoke_subagent_6h": 0},
                "tier2_hydrogen": {"turns_2h": 24, "rate_2h": 12.0, "invoke_subagent_6h": 0},
            },
            "muse": {"live_muse_count": 9, "wrong_model": [], "no_session_log": []},
            "tier2_tmux": {"task_count": 1, "per_slot_scripts": 0},
        }
        self.assertEqual(atb.evaluate_findings(rep), [])

    def test_negative_detects_burn_subagent_thrash_and_model_drift(self):
        rep = {
            "coordinators": {
                "tier1_neon": {"turns_2h": 4, "rate_2h": 2.0, "invoke_subagent_6h": 1},
                "tier2_hydrogen": {"turns_2h": 120, "rate_2h": 60.0, "invoke_subagent_6h": 0},
            },
            "muse": {
                "live_muse_count": 4,
                "wrong_model": ["muse exec --model other"],
                "no_session_log": ["muse exec --no-session-log"],
            },
            "tier2_tmux": {"task_count": 6, "per_slot_scripts": 4},
            "perf_freshness": {"latest_id": "2026-11-25-wave40", "age_hours": 72.0},
        }
        warns = atb.evaluate_findings(rep)
        joined = "\n".join(warns)
        self.assertIn("invoke_subagent", joined)
        self.assertIn("BURN tier2_hydrogen", joined)
        self.assertIn("non-muse-spark-1.3", joined)
        self.assertIn("--no-session-log", joined)
        self.assertIn("LOW_CONCURRENCY", joined)
        self.assertIn("THRASH tier2_tmux", joined)
        self.assertIn("STALE_PERF", joined)

    def test_regression_transcript_ps_and_tmux_parsers(self):
        now = 1_800_000_000.0
        iso_recent = datetime.datetime.fromtimestamp(
            now - 1800, tz=datetime.timezone.utc).isoformat()
        iso_old = datetime.datetime.fromtimestamp(
            now - 10800, tz=datetime.timezone.utc).isoformat()
        with tempfile.TemporaryDirectory() as td:
            tp = Path(td) / "transcript.jsonl"
            tp.write_text(
                "\n".join([
                    json.dumps({"type": "PLANNER_RESPONSE", "created_at": iso_recent, "tool_calls": []}),
                    json.dumps({"type": "PLANNER_RESPONSE", "created_at": iso_old,
                                "tool_calls": [{"name": "invoke_subagent"}]}),
                    "not-json-line",
                ]) + "\n",
                encoding="utf-8",
            )
            st = atb.audit_transcript(tp, now=now)
            self.assertEqual(st["turns_2h"], 1)
            self.assertEqual(st["turns_6h"], 2)
            self.assertEqual(st["invoke_subagent_6h"], 1)
        ps = atb.audit_muse_ps_lines([
            "100 muse exec --yolo --model muse-spark-1.3 --prompt-file a.md",
            "101 timeout -k 30 2400 muse exec --yolo --model muse-spark-1.3 --prompt-file a.md",
            "102 /path/muse-kill-trap/bin/muse exec --model muse-spark-1.3",
        ])
        self.assertEqual(ps["live_muse_count"], 1)
        tx = atb.audit_tmux_task_bar("run_slot1.sh\nauto · Gemini 4 Hydrogen · high · 5 task(s) · /tasks")
        self.assertEqual(tx["task_count"], 5)
        self.assertEqual(tx["per_slot_scripts"], 1)


if __name__ == "__main__":
    unittest.main()
