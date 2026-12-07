# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for fleet_wave_runner (Slice B1)."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import fleet_wave_runner as fwr  # noqa: E402


def make_task(task_id, owned, branch="feat/x", priority=0, prompt_file="/tmp/p.md"):
    """Build a minimal valid backlog task dict."""
    return {
        "id": task_id,
        "branch": branch,
        "sparse_dirs": ["src"],
        "prompt_file": prompt_file,
        "prompt": None,
        "verify_cmd": "make check",
        "owned_paths": list(owned),
        "priority": priority,
    }


def write_backlog_lines(tmpdir, lines):
    """Write raw lines to a backlog file and return its path."""
    path = Path(tmpdir) / "backlog.jsonl"
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return str(path)


class FakeProc:
    """Minimal Popen stand-in with canned exit code and output."""

    def __init__(self, returncode=0, output=""):
        self._rc = returncode
        self._output = output
        self.terminated = False
        self.killed = False

    def poll(self):
        return self._rc

    def communicate(self, timeout=None):
        return (self._output, "")

    def terminate(self):
        self.terminated = True

    def wait(self, timeout=None):
        return self._rc

    def kill(self):
        self.killed = True


def make_runner(tmpdir, **over):
    """Build a FleetWaveRunner rooted in *tmpdir* with sane defaults."""
    kw = {
        "backlog_path": str(Path(tmpdir) / "backlog.jsonl"),
        "worktree_root": str(Path(tmpdir) / "worktrees"),
        "golden_build": str(Path(tmpdir) / "golden-build"),
        "provider_state": str(Path(tmpdir) / "provider_state.json"),
        "max_slots": 2,
        "low_watermark": 6,
        "harvest_batch": 4,
        "auto_harvest": False,
        "slot_timeout_s": 60,
        "poll_interval_s": 0.0,
        "dry_run": False,
    }
    kw.update(over)
    return fwr.FleetWaveRunner(**kw)


class PositiveTests(unittest.TestCase):
    """+ valid inputs exercise the repaired/new behavior end to end."""

    def test_backlog_load_sorts_by_priority(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = write_backlog_lines(tmp, [
                json.dumps({"id": "b", "branch": "feat/b", "prompt_file": "/tmp/p.md",
                            "owned_paths": ["src/b"], "priority": 1}),
                json.dumps({"id": "a", "branch": "feat/a", "prompt_file": "/tmp/p.md",
                            "owned_paths": ["src/a"], "priority": 9}),
            ])
            tasks = fwr.load_backlog(path)
            self.assertEqual([t["id"] for t in tasks], ["a", "b"])

    def test_sliding_window_refills_to_max_slots(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=2)
            r.pending = [
                make_task("t1", ["src/a"]),
                make_task("t2", ["src/b"]),
                make_task("t3", ["src/c"]),
            ]
            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True):
                launched = r.try_refill("muse", _spawn=lambda *a, **k: FakeProc(0, "ok"))
            self.assertEqual(launched, 2)
            self.assertEqual(len(r.active), 2)
            self.assertEqual([t["id"] for t in r.pending], ["t3"])

    def test_instant_refill_after_finish(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=2)
            r.pending = [make_task("t3", ["src/c"])]
            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True):
                r.launch_task(make_task("t1", ["src/a"]), "muse",
                              _spawn=lambda *a, **k: FakeProc(0, "ok"))
                r.launch_task(make_task("t2", ["src/b"]), "muse",
                              _spawn=lambda *a, **k: FakeProc(0, "ok"))
                # Both slots finish; reap frees them...
                reaped = r.reap_finished()
                self.assertEqual(len(reaped), 2)
                # ...and the waiter refills immediately without a wave barrier.
                launched = r.try_refill("muse", _spawn=lambda *a, **k: FakeProc(0, "ok"))
            self.assertEqual(launched, 1)
            self.assertIn("t3", r.active)

    def test_disjoint_guard_defers_overlap(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=2)
            r.pending = [
                make_task("t2", ["src/a/sub"]),
                make_task("t3", ["src/other"]),
            ]
            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True):
                r.launch_task(make_task("t1", ["src/a"]), "muse",
                              _spawn=lambda *a, **k: FakeProc(0, "ok"))
                launched = r.try_refill("muse", _spawn=lambda *a, **k: FakeProc(0, "ok"))
            self.assertEqual(launched, 1)
            self.assertIn("t3", r.active)
            self.assertEqual([t["id"] for t in r.pending], ["t2"])

    def test_provider_command_shapes(self):
        task = make_task("t1", ["src/a"], prompt_file="/tmp/p1.md")
        muse_cmd = fwr.build_provider_command("muse", task, 3600)
        self.assertEqual(muse_cmd[:2], ["timeout", "3600"])
        self.assertIn("muse-spark-1.3", muse_cmd)
        self.assertIn("--parallel-tool-calls", muse_cmd)
        self.assertIn("--reasoning-effort", muse_cmd)
        self.assertIn("/tmp/p1.md", muse_cmd)
        claude_cmd = fwr.build_provider_command("claude", task, 60)
        self.assertIn("sonnet-5.5", claude_cmd)
        self.assertEqual(claude_cmd[:2], ["timeout", "60"])
        grok_cmd = fwr.build_provider_command("grok", task, 60)
        self.assertIn("grok-4.7", grok_cmd)
        inline = make_task("t2", ["src/b"], prompt_file=None)
        inline["prompt_file"] = None
        inline["prompt"] = "do work"
        muse_inline = fwr.build_provider_command("muse", inline, 60)
        self.assertIn("do work", muse_inline)

    def test_warm_clone_uses_cow_cp(self):
        with tempfile.TemporaryDirectory() as tmp:
            golden = Path(tmp) / "golden"
            golden.mkdir()
            (golden / "obj.o").write_text("x", encoding="utf-8")
            wt = Path(tmp) / "wt1"
            wt.mkdir()
            seen = {}

            def fake_run(cmd, **kw):
                seen["cmd"] = list(cmd)
                dest = Path(cmd[-1])
                dest.mkdir(parents=True, exist_ok=True)
                proc = mock.Mock()
                proc.returncode = 0
                return proc

            with mock.patch.object(fwr.subprocess, "run", side_effect=fake_run):
                ok = fwr.warm_clone_build(str(golden), str(wt))
            self.assertTrue(ok)
            self.assertEqual(seen["cmd"][:2], ["/bin/cp", "-Rc"])

    def test_warm_clone_skips_missing_golden(self):
        with tempfile.TemporaryDirectory() as tmp:
            ok = fwr.warm_clone_build(
                str(Path(tmp) / "nope"), str(Path(tmp) / "wt"))
            self.assertFalse(ok)

    def test_failback_after_hourly_window(self):
        with tempfile.TemporaryDirectory() as tmp:
            state = str(Path(tmp) / "provider_state.json")
            fwr.save_provider_state(state, "claude", 1000.0)
            got = fwr.resolve_active_provider(state, now=1000.0 + 3600.0 + 1.0)
            self.assertEqual(got, "muse")
            reloaded = fwr.load_provider_state(state)
            self.assertEqual(reloaded["active_provider"], "muse")

    def test_failback_not_before_window(self):
        with tempfile.TemporaryDirectory() as tmp:
            state = str(Path(tmp) / "provider_state.json")
            fwr.save_provider_state(state, "grok", 5000.0)
            got = fwr.resolve_active_provider(state, now=5000.0 + 60.0)
            self.assertEqual(got, "grok")

    def test_quota_signatures_detected(self):
        self.assertTrue(fwr.is_quota_failure("HTTP 429 too many requests"))
        self.assertTrue(fwr.is_quota_failure("Quota exhausted for today"))
        self.assertTrue(fwr.is_quota_failure("insufficient credits, please top up"))
        self.assertTrue(fwr.is_quota_failure("RATE LIMIT hit"))
        self.assertFalse(fwr.is_quota_failure("build succeeded ok"))

    def test_cascade_order(self):
        self.assertEqual(fwr.cascade_next("muse"), "claude")
        self.assertEqual(fwr.cascade_next("claude"), "grok")
        self.assertIsNone(fwr.cascade_next("grok"))

    def test_low_watermark_notifies_once(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, low_watermark=6)
            r.pending = [make_task("t1", ["src/a"])]
            calls = []
            with mock.patch.object(fwr, "notify_coordinator",
                                   side_effect=lambda msg: calls.append(msg) or True):
                first = r.maybe_notify_or_harvest()
                second = r.maybe_notify_or_harvest()
            self.assertIn("notify-low", first)
            self.assertEqual(second, "")
            self.assertEqual(len(calls), 1)

    def test_harvest_batch_notifies(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, harvest_batch=2, auto_harvest=False,
                            low_watermark=0)
            r.pending = [make_task("t%d" % i, ["src/%d" % i]) for i in range(5)]
            r.finished_since_harvest = 2
            with mock.patch.object(fwr, "notify_coordinator", return_value=True) as n:
                events = r.maybe_notify_or_harvest()
            self.assertIn("notify-batch", events)
            n.assert_called_once()
            self.assertEqual(r.finished_since_harvest, 0)

    def test_auto_harvest_runs_script(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, harvest_batch=1, auto_harvest=True,
                            low_watermark=0)
            r.pending = [make_task("t1", ["src/a"])]
            r.finished_since_harvest = 1
            fake_script = ROOT / "scripts" / "fleet_harvest.py"
            with mock.patch.object(fwr, "run_harvest", return_value=(True, "ok")) as h, \
                    mock.patch.object(fwr, "notify_coordinator") as n, \
                    mock.patch.object(fwr, "REPO_ROOT", ROOT):
                have_script = fake_script.is_file()
                events = r.maybe_notify_or_harvest()
                if have_script:
                    h.assert_called_once()
                    self.assertIn("harvested", events)
                    n.assert_not_called()
                else:
                    self.assertIn("notify-batch", events)

    def test_dry_run_main(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = write_backlog_lines(tmp, [
                json.dumps({"id": "t1", "branch": "feat/a",
                            "prompt_file": "/tmp/p.md", "owned_paths": ["src/a"]}),
            ])
            rc = fwr.main(["--backlog", path, "--dry-run",
                           "--worktree-root", str(Path(tmp) / "wt")])
            self.assertEqual(rc, 0)


class NegativeTests(unittest.TestCase):
    """- corrupt, out-of-range, and adversarial inputs fail closed."""

    def test_malformed_backlog_refused(self):
        bad_cases = [
            ['not json at all'],
            [json.dumps({"branch": "feat/a", "prompt_file": "/tmp/p.md",
                         "owned_paths": ["src/a"]})],
            [json.dumps({"id": "t1", "prompt_file": "/tmp/p.md",
                         "owned_paths": ["src/a"]})],
            [json.dumps({"id": "t1", "branch": "feat/a",
                         "owned_paths": ["src/a"]})],
            [json.dumps({"id": "t1", "branch": "feat/a",
                         "prompt_file": "/tmp/p.md", "owned_paths": "src/a"})],
            [json.dumps({"id": "t1", "branch": "feat/a",
                         "prompt_file": "/tmp/p.md", "owned_paths": [".."]})],
            [json.dumps({"id": "t1", "branch": "feat/a",
                         "prompt_file": "/tmp/p.md", "owned_paths": ["src/a"],
                         "priority": "high"})],
        ]
        for lines in bad_cases:
            with tempfile.TemporaryDirectory() as tmp:
                path = write_backlog_lines(tmp, lines)
                with self.assertRaises(fwr.BacklogError, msg=str(lines)):
                    fwr.load_backlog(path)

    def test_duplicate_id_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = write_backlog_lines(tmp, [
                json.dumps({"id": "t1", "branch": "feat/a",
                            "prompt_file": "/tmp/p.md", "owned_paths": ["src/a"]}),
                json.dumps({"id": "t1", "branch": "feat/b",
                            "prompt_file": "/tmp/p.md", "owned_paths": ["src/b"]}),
            ])
            with self.assertRaises(fwr.BacklogError):
                fwr.load_backlog(path)

    def test_missing_backlog_refused(self):
        with self.assertRaises(fwr.BacklogError):
            fwr.load_backlog("/nonexistent/backlog.jsonl")

    def test_main_malformed_backlog_exits_2(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = write_backlog_lines(tmp, ["{bad json"])
            rc = fwr.main(["--backlog", path, "--dry-run"])
            self.assertEqual(rc, 2)

    def test_max_slots_out_of_range(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError):
                make_runner(tmp, max_slots=0)
            with self.assertRaises(ValueError):
                make_runner(tmp, max_slots=17)
            with self.assertRaises(SystemExit):
                fwr.parse_args(["--max-slots", "0"])
            with self.assertRaises(SystemExit):
                fwr.parse_args(["--max-slots", "99"])

    def test_unknown_provider_rejected(self):
        with self.assertRaises(ValueError):
            fwr.build_provider_command("nope", make_task("t", ["src/a"]), 60)
        self.assertIsNone(fwr.cascade_next("nope"))

    def test_corrupt_provider_state_fails_closed_to_muse(self):
        with tempfile.TemporaryDirectory() as tmp:
            state = Path(tmp) / "ps.json"
            state.write_text("{corrupt", encoding="utf-8")
            loaded = fwr.load_provider_state(str(state))
            self.assertEqual(loaded["active_provider"], "muse")
            unknown = Path(tmp) / "unknown.json"
            unknown.write_text(json.dumps({"active_provider": "zzz"}), encoding="utf-8")
            self.assertEqual(fwr.load_provider_state(str(unknown))["active_provider"], "muse")
            self.assertEqual(fwr.resolve_active_provider(str(unknown)), "muse")

    def test_notify_empty_message_and_no_pane(self):
        self.assertFalse(fwr.notify_coordinator(""))
        self.assertFalse(fwr.notify_coordinator("hi", _resolve=lambda: None))
        failing = mock.Mock(return_value=mock.Mock(returncode=1))
        self.assertFalse(
            fwr.notify_coordinator("hi", _resolve=lambda: "%9", _run=failing))

    def test_run_harvest_missing_script(self):
        ok, out = fwr.run_harvest("/nonexistent/fleet_harvest.py")
        self.assertFalse(ok)
        self.assertEqual(out, "")

    def test_harvest_triage_detection(self):
        self.assertTrue(fwr.harvest_output_needs_triage("2 tasks need MANUAL triage"))
        self.assertTrue(fwr.harvest_output_needs_triage("harvest failed"))
        self.assertFalse(fwr.harvest_output_needs_triage("all harvested cleanly"))

    def test_overlapping_tasks_never_concurrent(self):
        pending = [make_task("t2", ["src/a/deep"])]
        active = [make_task("t1", ["src/a"])]
        self.assertTrue(fwr.task_conflicts(pending[0], active))
        self.assertIsNone(fwr.find_launchable_index(pending, active))

    def test_create_worktree_rejects_empty_branch(self):
        self.assertFalse(fwr.create_worktree("/tmp", "   ", "/tmp/wt-x", []))


class RegressionTests(unittest.TestCase):
    """Regression pins for defects caught while building this slice."""

    def test_prefix_overlap_not_just_equality(self):
        # An equality-only guard would admit src/a alongside src/a/b and
        # let two workers share files. Prefix containment must conflict.
        self.assertTrue(fwr.paths_overlap(["src/a"], ["src/a/b"]))
        self.assertTrue(fwr.paths_overlap(["src/a/b"], ["src/a"]))
        self.assertFalse(fwr.paths_overlap(["src/a"], ["src/ab"]))
        self.assertFalse(fwr.paths_overlap(["src/a"], ["src/b"]))

    def test_quota_failure_retries_same_task_on_fallback(self):
        # The interrupted task must be retried on the fallback provider,
        # not dropped: active slot is replaced, pending is untouched.
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=2)
            task = make_task("t1", ["src/a"])
            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True):
                r.launch_task(task, "muse",
                              _spawn=lambda *a, **k: FakeProc(1, "HTTP 429 quota exceeded"))
                self.assertIn("t1", r.active)
                before = [t["id"] for t in r.pending]
                reaped = r.reap_finished()
            self.assertEqual(len(reaped), 1)
            self.assertIn("cascade:claude", reaped[0][1])
            self.assertIn("t1", r.active)
            self.assertEqual(r.active["t1"].provider, "claude")
            self.assertEqual([t["id"] for t in r.pending], before)
            state = fwr.load_provider_state(r.provider_state)
            self.assertEqual(state["active_provider"], "claude")

    def test_full_cascade_muse_claude_grok(self):
        # 429 on muse -> claude, 429 on claude -> grok, then grok succeeds.
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            task = make_task("t1", ["src/a"])
            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True):
                r.launch_task(task, "muse",
                              _spawn=lambda *a, **k: FakeProc(1, "rate limit hit"))
                r.reap_finished()
                self.assertEqual(r.active["t1"].provider, "claude")
                # Simulate the relaunched claude worker also hitting quota.
                r.active["t1"].process = FakeProc(1, "Error 429 exhausted")
                reaped = r.reap_finished()
                self.assertIn("cascade:grok", reaped[0][1])
                self.assertEqual(r.active["t1"].provider, "grok")
                r.active["t1"].process = FakeProc(0, "done ok")
                done = r.reap_finished()
                self.assertEqual(done[0][1], "done")
                self.assertNotIn("t1", r.active)
                self.assertEqual(r.finished_total, 1)

    def test_low_watermark_debounced_single_event(self):
        # Repeated polls below the watermark must emit exactly one event,
        # never a per-poll wakeup storm to the coordinator pane.
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, low_watermark=6)
            r.pending = [make_task("t1", ["src/a"])]
            calls = []
            with mock.patch.object(
                    fwr, "notify_coordinator",
                    side_effect=lambda msg: calls.append(msg) or True):
                for _ in range(5):
                    r.maybe_notify_or_harvest()
            self.assertEqual(len(calls), 1)

    def test_terminal_provider_failure_recorded_not_lost(self):
        # A non-quota nonzero exit is a real failure: slot frees, counter
        # advances, harvest batch accounting sees it.
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True):
                r.launch_task(make_task("t1", ["src/a"]), "grok",
                              _spawn=lambda *a, **k: FakeProc(3, "compile error"))
                done = r.reap_finished()
            self.assertEqual(done[0][1], "failed")
            self.assertEqual(r.finished_total, 1)
            self.assertEqual(r.finished_since_harvest, 1)

    def test_slots_alias_cwd_and_auto_harvest_branches(self):
        # Regression: --slots must alias --max-slots, launch_task must pass
        # cwd=worktree, and auto_harvest must forward finished branch names.
        ns = fwr.parse_args(["--slots", "12"])
        self.assertEqual(ns.max_slots, 12)
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, harvest_batch=1, auto_harvest=True, low_watermark=0)
            seen_kw = {}

            def cap_spawn(*a, **k):
                seen_kw.update(k)
                return FakeProc(0, "ok")

            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True), \
                    mock.patch.object(fwr, "run_harvest", return_value=(True, "ok")) as rh, \
                    mock.patch.object(fwr, "REPO_ROOT", ROOT):
                self.assertTrue(r.launch_task(make_task("t1", ["src/a"], branch="feat/w180-x"), "muse", _spawn=cap_spawn))
                self.assertEqual(seen_kw.get("cwd"), str(r.worktree_for(make_task("t1", ["src/a"], branch="feat/w180-x"))))
                r.reap_finished()
                r.maybe_notify_or_harvest()
                if (ROOT / "scripts" / "fleet_harvest.py").is_file():
                    self.assertIn("feat/w180-x", rh.call_args.kwargs.get("branches", []))


if __name__ == "__main__":
    unittest.main()
