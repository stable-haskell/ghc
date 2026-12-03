#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad tests (regression / positive / negative) for clickable prettified
Muse session logs on ``RUNNING <prompt>`` worktree tags in project-dashboard.html.
"""

from __future__ import annotations

import json
import sqlite3
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import dashboard_chrome as dc
from scripts import muse_session_log as msl
from scripts import render_project_dashboard as rpd


def _seed_muse_home(tmpdir: Path, repo: Path, wt_name: str,
                    jsonl_lines: list[str]) -> Path:
    mhome = tmpdir / "muse_home"
    mhome.mkdir(parents=True, exist_ok=True)
    log_path = mhome / "sessions" / "s1" / "session.jsonl"
    log_path.parent.mkdir(parents=True, exist_ok=True)
    log_path.write_text("\n".join(jsonl_lines) + "\n", encoding="utf-8")

    db = mhome / "session-index.db"
    con = sqlite3.connect(str(db))
    con.execute(
        "CREATE TABLE sessions ("
        "session_id TEXT, workspace_root TEXT, session_log_path TEXT, "
        "provider_id TEXT, model_id TEXT, git_branch TEXT, title TEXT, "
        "created_at_us INTEGER, updated_at_us INTEGER)"
    )
    ws = str((repo.resolve() / ".worktrees" / wt_name))
    con.execute(
        "INSERT INTO sessions VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)",
        ("sess-001", ws, str(log_path), "meta", "muse-spark-1.3",
         "wt-branch", "Test lane", 1700000000000000, 1700000100000000),
    )
    con.commit()
    con.close()
    return mhome


class TestMuseSessionLogViewerTriad(unittest.TestCase):
    # --- Regression ---

    def test_regression_running_worktree_tag_is_clickable_and_wired(self) -> None:
        ctx = {
            "worktrees": [
                {
                    "path": str(REPO / ".worktrees" / "wt-bignum-arith-ops-p0"),
                    "branch": "perf/bignum-arith",
                    "head": "deadbeef1",
                    "running": True,
                    "task": "perf-bignum-arith-and-ops-p0_v55.prompt",
                    "dirty": True,
                    "ahead": 1,
                }
            ],
            "remotes": {"hosts": [], "probed": False},
            "queue": {},
        }
        html = rpd.render_worktrees(ctx)
        self.assertIn('<a href="#" class="t-tags muse-log-btn"', html)
        self.assertNotIn('<button type="button" class="t-tags muse-log-btn"', html)
        self.assertIn('data-worktree="wt-bignum-arith-ops-p0"', html)
        self.assertIn('data-task="perf-bignum-arith-and-ops-p0_v55.prompt"', html)
        self.assertIn("perf-bignum-arith-and-ops-p0_v55.prompt", html)

        js = dc.live_client_js()
        self.assertIn(".muse-log-btn", js)
        self.assertIn("/api/muse/session-log", js)
        self.assertIn("museLogOpen", js)
        self.assertIn("museRenderRich", js)
        self.assertIn("Timeline", js)
        self.assertIn("Terminal", js)
        self.assertIn('j.agent_name||"Muse"', js)
        css = dc.chrome_css()
        self.assertIn("#museLogRich.ml-d1", css)
        self.assertIn("#museLogRich.ml-d3", css)

    # --- Positive (+) ---

    def test_positive_prettify_muse_session_and_truncation(self) -> None:
        events = [
            json.dumps({
                "recorded_at": 1700000001000000,
                "payload_type": "runtime.session",
                "payload": {"kind": "run", "event": {
                    "kind": "started", "prompt": "Fix BigNat mul hot path"}},
            }),
            json.dumps({
                "recorded_at": 1700000002000000,
                "payload_type": "runtime.session",
                "payload": {"kind": "run", "event": {
                    "kind": "reasoning_summary_committed",
                    "text": "Inspecting BigNatOps.java multiply loop"}},
            }),
            json.dumps({
                "recorded_at": 1700000003000000,
                "payload_type": "runtime.session",
                "payload": {"kind": "run", "event": {
                    "kind": "assistant_tool_calls_committed",
                    "tool_calls": [{
                        "name": "bash",
                        "args": json.dumps({"command": "git status --short"}),
                    }]}},
            }),
            json.dumps({
                "recorded_at": 1700000004000000,
                "payload_type": "runtime.session",
                "payload": {"kind": "run", "event": {
                    "kind": "tool_result_batch_committed",
                    "results": [{
                        "text": json.dumps({
                            "command": "git status --short",
                            "exit_code": 0,
                            "output": "M BigNatOps.java",
                        })
                    }]}},
            }),
            json.dumps({
                "recorded_at": 1700000005000000,
                "payload_type": "runtime.session",
                "payload": {"kind": "run", "event": {
                    "kind": "assistant_message_committed",
                    "phase": "final",
                    "text": "All 12 checks green."}},
            }),
            json.dumps({
                "recorded_at": 1700000006000000,
                "payload_type": "runtime.session",
                "payload": {"kind": "run", "event": {
                    "kind": "model_completed",
                    "model": "muse-spark-1.3",
                    "usage": {"input_tokens": 1200, "output_tokens": 80}}},
            }),
        ]
        with tempfile.TemporaryDirectory() as td:
            mhome = _seed_muse_home(Path(td), REPO, "wt-bignum-arith-ops-p0", events)
            code, payload = msl.muse_session_log_response(
                "wt-bignum-arith-ops-p0",
                task="perf-bignum.prompt",
                repo=REPO,
                full=True,
                muse_home=mhome,
            )
            self.assertEqual(code, 200)
            self.assertTrue(payload["ok"])
            self.assertEqual(payload["agent_name"], "Muse")
            self.assertEqual(payload["model"], "muse-spark-1.3")
            self.assertEqual(payload["turns"], 1)
            self.assertEqual(payload["tool_calls"], 1)
            self.assertFalse(payload["truncated"])
            self.assertIn("=== PROMPT ===", payload["log"])
            self.assertIn("THINKING:", payload["log"])
            self.assertIn("MUSE (final):", payload["log"])
            self.assertIn("bash(command='git status --short')", payload["log"])
            self.assertIn("exit=0", payload["log"])
            self.assertIn("All 12 checks green.", payload["log"])
            evs = payload["events"]
            kinds = [e["k"] for e in evs]
            self.assertEqual(
                kinds, ["prompt", "thinking", "tool_pair", "assistant", "telemetry"]
            )
            tp = evs[2]
            self.assertEqual(tp["tool"], "bash")
            self.assertEqual(tp["exit"], 0)
            self.assertIn("BigNatOps.java", tp["out"])

            # Truncation preserves PROMPT + newest tail
            code2, payload2 = msl.muse_session_log_response(
                "wt-bignum-arith-ops-p0",
                repo=REPO,
                full=False,
                max_events=2,
                muse_home=mhome,
            )
            self.assertEqual(code2, 200)
            self.assertTrue(payload2["truncated"])
            self.assertIn("=== PROMPT ===", payload2["log"])
            self.assertIn("All 12 checks green.", payload2["log"])
            self.assertIn("earlier events omitted", payload2["log"])

    # --- Negative (-) ---

    def test_negative_traversal_missing_and_corrupt_jsonl_fail_closed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            mhome = _seed_muse_home(
                Path(td), REPO, "wt-corrupt",
                ["{not json", "123", json.dumps({"payload_type": "other"})],
            )
            for bad in ("", "..", "../etc/passwd", "a/b", "wt with space"):
                code, payload = msl.muse_session_log_response(
                    bad, repo=REPO, muse_home=mhome)
                self.assertEqual(code, 400, f"expected 400 for {bad!r}")
                self.assertFalse(payload["ok"])

            code_404, payload_404 = msl.muse_session_log_response(
                "wt-nonexistent-xyz", repo=REPO, muse_home=mhome)
            self.assertEqual(code_404, 404)
            self.assertFalse(payload_404["ok"])

            # Corrupt JSONL lines are skipped cleanly without raising
            code_c, payload_c = msl.muse_session_log_response(
                "wt-corrupt", repo=REPO, muse_home=mhome)
            self.assertEqual(code_c, 200)
            self.assertTrue(payload_c["ok"])
            self.assertIn("no conversation events", payload_c["log"])


if __name__ == "__main__":
    unittest.main()
