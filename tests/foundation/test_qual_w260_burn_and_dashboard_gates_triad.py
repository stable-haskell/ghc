# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w260 burn + dashboard gates.

Positive (+): a valid synthetic dashboard tree passes the unified gate
quickly, ``muse-ember-1.1`` workers are model-pure, and freshness
advisories survive.

Negative (-): corrupt JS fails the gate closed; missing dashboards fail
closed fast instead of hanging; partial/malformed transcripts (truncated
final line, non-object JSON lines, non-string timestamps, unreadable
file) never crash ``audit_token_burn``.

Regression: the full gate spawns exactly ONE ``node`` invocation for all
7 HTML pages (was one batched invocation PER page, unbounded worst-case
timeout sum), and non-object transcript lines are skipped, not crashed on.
"""

from __future__ import annotations

import datetime
import hashlib
import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import audit_token_burn as atb  # noqa: E402
import check_all_dashboards as gate  # noqa: E402

NOW = 1_800_000_000.0


def _iso(ts: float) -> str:
    return datetime.datetime.fromtimestamp(
        ts, tz=datetime.timezone.utc).isoformat()


def _nav_html() -> str:
    links = "".join(
        f'<a href="{h}">{h}</a>' for h in gate.EXPECTED_NAV_HREFS)
    return (f'<nav class="cockpit-nav">{links}</nav>')


def _fixture_html(extra: str = "") -> str:
    return ("<html><body>" + _nav_html()
            + "<script>var a = 1;</script><script>var b = 2;</script>"
            + "<table><tr><td>ok</td></tr></table>"
            + extra + "</body></html>")


def _fixture_tree(root: Path) -> Path:
    reports = root / "docs" / "reports"
    testing = root / "docs" / "testing"
    reports.mkdir(parents=True)
    testing.mkdir(parents=True)
    catalog = {"schema": 1, "tests": [{"id": f"t{i}"} for i in range(5)]}
    (testing / "testsuite-catalog.json").write_text(
        json.dumps(catalog), encoding="utf-8")
    digest = hashlib.sha256(
        (testing / "testsuite-catalog.json").read_bytes()).hexdigest()
    variants = [{"key": k} for k in gate.VARIANT_ORDER] or [{"key": "stock"}]
    project = {
        "tracks": [],
        "todo": {"open_items": []},
        "remotes": {"probed": True},
        "ground_truth_audit": {
            "full_100_non_done": [], "done_below_100": [],
            "done_todo_contradictions": [],
        },
    }
    payloads = {
        "project-dashboard.json": project,
        "estimation-dashboard.json": {"rows": []},
        "flagship-dashboard.json": {"variants": variants, "apps": []},
        "stackage-dashboard.json": {"variants": variants, "packages": []},
        "testsuite-pixel-normal.json": {
            "schema": 1, "catalog_sha256": digest, "runs": [{"run_id": "r"}],
        },
        "remediation-backlog.json": {"items": []},
        "stackage-matrix-runs.json": {},
        "flagship-apps-status.json": {},
    }
    for name, payload in payloads.items():
        (reports / name).write_text(json.dumps(payload), encoding="utf-8")
    (reports / "perf-history.json").write_text(
        json.dumps({"snapshots": []}), encoding="utf-8")
    for page in gate.HTML_PAGES:
        extra = ("<b>80.0%</b><span>4 / 5 catalog tests</span>"
                 if page == "testsuite-pixel-normal.html" else "")
        (reports / page).write_text(_fixture_html(extra), encoding="utf-8")
    return reports


def _run_gate(root: Path, env: dict | None = None,
              timeout: int = 60) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPTS / "check_all_dashboards.py"),
         "--repo-root", str(root)],
        capture_output=True, text=True, timeout=timeout, env=env)


def _fake_node_dir(parent: Path, counter: Path) -> Path:
    bindir = parent / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    shim = bindir / "node"
    shim.write_text(
        "#!/usr/bin/env python3\n"
        "import sys\n"
        f"open({str(counter)!r}, 'a').write('x\\n')\n"
        "data = sys.stdin.read() if '-e' in sys.argv else ''\n"
        "sys.stdout.write('[]' if '-e' in sys.argv else '')\n"
        "raise SystemExit(0)\n",
        encoding="utf-8")
    shim.chmod(0o755)
    return bindir


class PositiveTest(unittest.TestCase):
    def test_valid_fixture_tree_passes_fast(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            _fixture_tree(root)
            start = time.monotonic()
            proc = _run_gate(root, timeout=60)
            elapsed = time.monotonic() - start
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("check_all_dashboards OK (6 dashboards", proc.stdout)
        self.assertLess(elapsed, 60)

    def test_ember_and_spark_workers_are_model_pure(self):
        ps = atb.audit_muse_ps_lines([
            "100 muse exec --yolo --model muse-ember-1.1 --prompt-file a.md",
            "101 muse exec --yolo --model muse-spark-1.3 --prompt-file b.md",
        ])
        self.assertEqual(ps["live_muse_count"], 2)
        self.assertEqual(ps["wrong_model"], [])

    def test_freshness_advisories_preserved(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            reports = _fixture_tree(root)
            old = time.time() - 100 * 3600
            os.utime(reports / "perf-history.json", (old, old))
            errors, warnings = gate.audit_repo(root)
            self.assertEqual(errors, [], warnings)
            self.assertTrue(any("perf-history.json is" in w
                                and "freshness" in w for w in warnings),
                            warnings)
            strict_errors, strict_warnings = gate.audit_repo(
                root, strict_freshness=True)
            self.assertEqual(strict_warnings, [])
            self.assertTrue(any("freshness" in e for e in strict_errors))

    def test_valid_transcript_counts(self):
        with tempfile.TemporaryDirectory() as td:
            tp = Path(td) / "transcript.jsonl"
            tp.write_text("\n".join([
                json.dumps({"type": "PLANNER_RESPONSE",
                            "created_at": _iso(NOW - 60), "tool_calls": []}),
                json.dumps({"type": "PLANNER_RESPONSE",
                            "created_at": _iso(NOW - 10000),
                            "tool_calls": [{"name": "invoke_subagent"}]}),
            ]) + "\n", encoding="utf-8")
            st = atb.audit_transcript(tp, now=NOW)
        self.assertEqual(
            (st["turns_2h"], st["turns_6h"], st["invoke_subagent_6h"]),
            (1, 2, 1))
        self.assertTrue(st["present"])


class NegativeTest(unittest.TestCase):
    @unittest.skipUnless(shutil.which("node"), "node required for JS gate")
    def test_corrupt_js_fails_gate_closed(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            reports = _fixture_tree(root)
            page = reports / "perf-dashboard.html"
            page.write_text(
                _fixture_html("<script>var = broken(</script>"),
                encoding="utf-8")
            proc = _run_gate(root, timeout=60)
        self.assertNotEqual(proc.returncode, 0, proc.stdout)
        self.assertIn("JS syntax error", proc.stdout)

    def test_missing_dashboards_fail_closed_fast(self):
        with tempfile.TemporaryDirectory() as td:
            start = time.monotonic()
            proc = _run_gate(Path(td), timeout=30)
            elapsed = time.monotonic() - start
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unreadable", proc.stdout)
        self.assertLess(elapsed, 30)

    def test_partial_and_malformed_transcript_never_crashes(self):
        lines = [
            json.dumps({"type": "PLANNER_RESPONSE",
                        "created_at": _iso(NOW - 60), "tool_calls": []}),
            '["PLANNER_RESPONSE"]',
            '"PLANNER_RESPONSE"',
            "null PLANNER_RESPONSE",
            json.dumps({"type": "PLANNER_RESPONSE", "created_at": 123,
                        "tool_calls": []}),
            json.dumps({"type": "PLANNER_RESPONSE",
                        "created_at": {"bad": 1}, "tool_calls": "nope"}),
            '{"type": "PLANNER_RESPONSE", "created_at": "2026-',
        ]
        with tempfile.TemporaryDirectory() as td:
            tp = Path(td) / "transcript.jsonl"
            tp.write_text("\n".join(lines) + "\n", encoding="utf-8")
            st = atb.audit_transcript(tp, now=NOW)
        self.assertTrue(st["present"])
        self.assertEqual(st["turns_2h"], 1)
        self.assertEqual(st["turns_6h"], 1)

    def test_perf_freshness_malformed_never_crashes(self):
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "perf-history.json"
            p.write_text(json.dumps({"snapshots": [
                {"id": "bad", "timestamp": 123},
                {"id": "bad2", "timestamp": {"x": 1}},
                {"id": "good", "timestamp": _iso(NOW - 3600)},
            ]}), encoding="utf-8")
            fresh = atb.audit_perf_freshness(p, now=NOW)
        self.assertEqual(fresh["latest_id"], "good")
        self.assertEqual(fresh["age_hours"], 1.0)

    @unittest.skipIf(hasattr(os, "geteuid") and os.geteuid() == 0,
                     "root ignores file permissions")
    def test_unreadable_transcript_is_absent_not_crash(self):
        with tempfile.TemporaryDirectory() as td:
            tp = Path(td) / "transcript.jsonl"
            tp.write_text(json.dumps(
                {"type": "PLANNER_RESPONSE",
                 "created_at": _iso(NOW - 60)}) + "\n", encoding="utf-8")
            tp.chmod(0)
            try:
                st = atb.audit_transcript(tp, now=NOW)
            finally:
                tp.chmod(0o644)
        self.assertFalse(st["present"])
        self.assertEqual(st["turns_2h"], 0)


class RegressionTest(unittest.TestCase):
    def test_gate_spawns_exactly_one_node_invocation(self):
        with tempfile.TemporaryDirectory() as td:
            root = Path(td) / "repo"
            _fixture_tree(root)
            counter = Path(td) / "node-calls.txt"
            bindir = _fake_node_dir(Path(td), counter)
            env = dict(os.environ)
            env["PATH"] = str(bindir) + os.pathsep + env.get("PATH", "")
            proc = _run_gate(root, env=env, timeout=60)
            calls = counter.read_text(encoding="utf-8").count("x") \
                if counter.exists() else 0
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertEqual(
            calls, 1,
            f"expected single batched node invocation, got {calls}: "
            f"{proc.stdout}")

    def test_missing_transcript_is_absent_not_crash(self):
        st = atb.audit_transcript(Path("/nonexistent/transcript.jsonl"),
                                  now=NOW)
        self.assertFalse(st["present"])


if __name__ == "__main__":
    unittest.main()
