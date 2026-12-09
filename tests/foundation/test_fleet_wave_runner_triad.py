# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for fleet_wave_runner (Slice B1)."""

from __future__ import annotations

import contextlib
import json
import os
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


@contextlib.contextmanager
def fast_launch():
    """Patch all worktree prep + warm-clone so launches never touch git."""
    with mock.patch.object(fwr, "create_worktree", return_value=True), \
            mock.patch.object(fwr, "warm_clone_build", return_value=True), \
            mock.patch.object(fwr, "recycle_pool_slot", return_value=True), \
            mock.patch.object(fwr, "init_pool_slot", return_value=True), \
            mock.patch.object(fwr, "is_pool_slot_valid", return_value=True):
        yield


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
            with fast_launch():
                launched = r.try_refill("muse", _spawn=lambda *a, **k: FakeProc(0, "ok"))
            self.assertEqual(launched, 2)
            self.assertEqual(len(r.active), 2)
            self.assertEqual([t["id"] for t in r.pending], ["t3"])

    def test_instant_refill_after_finish(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=2)
            r.pending = [make_task("t3", ["src/c"])]
            with fast_launch():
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
            with fast_launch():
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
        self.assertIn("muse-ember-1.1", muse_cmd)
        self.assertIn("--parallel-tool-calls", muse_cmd)
        self.assertIn("--reasoning-effort", muse_cmd)
        self.assertIn("medium", muse_cmd)
        self.assertIn("/tmp/p1.md", muse_cmd)
        hi_task = make_task("t1h", ["src/a"], prompt_file="/tmp/p1.md")
        hi_task["model"] = "muse-spark-1.3"
        hi_task["reasoning_effort"] = "high"
        hi_cmd = fwr.build_provider_command("muse", hi_task, 1800)
        self.assertIn("muse-spark-1.3", hi_cmd)
        self.assertIn("high", hi_cmd)
        bad_effort = make_task("t1b", ["src/a"], prompt_file="/tmp/p1.md")
        bad_effort["reasoning_effort"] = "bogus"
        with self.assertRaises(ValueError):
            fwr.build_provider_command("muse", bad_effort, 60)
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

    def test_max_slots_default_is_twenty(self):
        # Local fleet runs 20-24 concurrent muse lanes (default 20, cap 24;
        # heavy ghc/make builds serialize behind the build lock or offload to linux-9).
        self.assertEqual(fwr.parse_args([]).max_slots, 20)
        with tempfile.TemporaryDirectory() as tmp:
            r = fwr.FleetWaveRunner(
                backlog_path=str(Path(tmp) / "backlog.jsonl"),
                worktree_root=str(Path(tmp) / "worktrees"),
                golden_build=str(Path(tmp) / "golden-build"),
                provider_state=str(Path(tmp) / "provider_state.json"),
            )
            self.assertEqual(r.max_slots, 20)
            self.assertEqual(len(r._free_slots), 20)
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError):
                make_runner(tmp, max_slots=0)
            with self.assertRaises(ValueError):
                make_runner(tmp, max_slots=25)
        with self.assertRaises(SystemExit):
            fwr.parse_args(["--max-slots", "0"])
        with self.assertRaises(SystemExit):
            fwr.parse_args(["--max-slots", "25"])
        self.assertEqual(fwr.parse_args(["--max-slots", "24"]).max_slots, 24)
        self.assertEqual(fwr.parse_args(["--max-slots", "1"]).max_slots, 1)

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
                make_runner(tmp, max_slots=25)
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
            with fast_launch():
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
            with fast_launch():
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
            with fast_launch():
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

            with fast_launch(), \
                    mock.patch.object(fwr, "run_harvest", return_value=(True, "ok")) as rh, \
                    mock.patch.object(fwr, "REPO_ROOT", ROOT):
                self.assertTrue(r.launch_task(make_task("t1", ["src/a"], branch="feat/w180-x"), "muse", _spawn=cap_spawn))
                self.assertEqual(seen_kw.get("cwd"), str(r.worktree_for(make_task("t1", ["src/a"], branch="feat/w180-x"))))
                r.reap_finished()
                r.maybe_notify_or_harvest()
                if (ROOT / "scripts" / "fleet_harvest.py").is_file():
                    self.assertIn("feat/w180-x", rh.call_args.kwargs.get("branches", []))


class S2PositiveTests(unittest.TestCase):
    """+ Speed S2: warm pool reuse, SIGTERM isolation, daemon, status."""

    def test_pool_mode_defaults_on(self):
        ns = fwr.parse_args([])
        self.assertTrue(ns.pool_mode)
        self.assertEqual(ns.pool_root, fwr.DEFAULT_POOL_ROOT)
        self.assertEqual(ns.status_file, fwr.DEFAULT_STATUS_JSON)
        self.assertTrue(fwr.parse_args(["--pool-mode"]).pool_mode)
        self.assertFalse(fwr.parse_args(["--no-pool-mode"]).pool_mode)

    def test_pool_slot_naming(self):
        self.assertEqual(str(fwr.pool_slot_path("/p", 0)), "/p/slot-01")
        self.assertEqual(str(fwr.pool_slot_path("/p", 9)), "/p/slot-10")

    def test_warm_pool_reuse_without_second_worktree_add(self):
        # A valid slot recycles via checkout -f -B + clean + sparse-set;
        # `git worktree add` must never run for an existing slot.
        with tempfile.TemporaryDirectory() as tmp:
            slot = Path(tmp) / "slot-01"
            slot.mkdir()
            seen = []

            def fake_run(cmd, **kw):
                seen.append(list(cmd))
                proc = mock.Mock()
                proc.returncode = 0
                return proc

            ok = fwr.recycle_pool_slot("/repo", slot, "feat/s2",
                                       ["src", "lib"], _run=fake_run)
            self.assertTrue(ok)
            flat = [" ".join(c) for c in seen]
            self.assertTrue(any("checkout" in c and "-f" in c and "-B" in c
                                and "feat/s2" in c and "HEAD" in c for c in flat),
                            msg=str(flat))
            self.assertTrue(any("clean" in c and "-fdx" in c and "-e" in c
                                and ".build" in c for c in flat), msg=str(flat))
            self.assertTrue(any("sparse-checkout" in c and "set" in c
                                and "--cone" in c for c in flat), msg=str(flat))
            self.assertFalse(any("worktree" in c and "add" in c for c in flat),
                             msg=str(flat))

    def test_ensure_pool_parallel_init(self):
        with tempfile.TemporaryDirectory() as tmp:
            pool = str(Path(tmp) / "pool")
            calls = []

            def fake_init(rr, wt):
                calls.append(str(wt))
                Path(wt).mkdir(parents=True, exist_ok=True)
                return True

            ok = fwr.ensure_pool_slots("/repo", pool, 4, _init=fake_init)
            self.assertTrue(ok)
            self.assertEqual(len(calls), 4)
            for i in range(4):
                self.assertTrue(Path(fwr.pool_slot_path(pool, i)).is_dir())

    def test_worker_popen_uses_start_new_session(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            seen = {}

            def fake_popen(*a, **k):
                seen.update(k)
                proc = FakeProc(0, "ok")
                proc.pid = 4242
                return proc

            with fast_launch(), \
                    mock.patch.object(fwr.subprocess, "Popen",
                                      side_effect=fake_popen) as popen:
                # Force the production Popen branch (no injected _spawn).
                r._default_spawn = None
                self.assertTrue(r.launch_task(make_task("t1", ["src/a"]), "muse"))
                popen.assert_called_once()
            self.assertTrue(seen.get("start_new_session") is True)

    def test_daemonize_detaches_with_start_new_session(self):
        with tempfile.TemporaryDirectory() as tmp:
            log = str(Path(tmp) / "wave_runner.log")
            seen = {}

            def fake_popen(cmd, **kw):
                seen["cmd"] = list(cmd)
                seen.update(kw)
                proc = mock.Mock()
                proc.pid = 7777
                return proc

            rc = fwr.daemonize_runner(
                ["--daemon", "--backlog", "b.jsonl"], log, _popen=fake_popen)
            self.assertEqual(rc, 0)
            self.assertTrue(seen.get("start_new_session") is True)
            self.assertEqual(seen.get("stdin"), subprocess.DEVNULL)
            self.assertNotIn("--daemon", seen["cmd"])
            self.assertTrue(Path(log).exists())

    def test_status_json_written_on_launch_and_reap(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            with fast_launch():
                self.assertTrue(r.launch_task(make_task("t1", ["src/a"]), "muse",
                                              _spawn=lambda *a, **k: FakeProc(0, "ok")))
            payload = json.loads(Path(r.status_path).read_text(encoding="utf-8"))
            self.assertEqual(payload["active_slots"], ["t1"])
            self.assertEqual(payload["provider"], "muse")
            self.assertIn("updated_at", payload)
            self.assertFalse(Path(str(r.status_path) + ".tmp").exists())
            # Reap to completion; counters and slots update atomically.
            done = r.reap_finished()
            self.assertEqual(done[0][1], "done")
            payload2 = json.loads(Path(r.status_path).read_text(encoding="utf-8"))
            self.assertEqual(payload2["active_slots"], [])
            self.assertEqual(payload2["completed"], 1)
            self.assertEqual(payload2["finished_total"], 1)


class S2NegativeTests(unittest.TestCase):
    """- Speed S2: corrupt slots and git failures fail closed."""

    def test_corrupt_slot_file_refused(self):
        # A regular file at the slot path is never a worktree.
        with tempfile.TemporaryDirectory() as tmp:
            slot = Path(tmp) / "slot-01"
            slot.write_text("corrupt", encoding="utf-8")
            self.assertFalse(fwr.is_pool_slot_valid(slot))
            self.assertFalse(fwr.recycle_pool_slot("/repo", slot, "feat/x", ["src"]))

    def test_missing_slot_dir_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            slot = Path(tmp) / "slot-99"
            self.assertFalse(fwr.is_pool_slot_valid(slot))

    def test_pool_recycle_git_failure_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            slot = Path(tmp) / "slot-01"
            slot.mkdir()

            def fake_run(cmd, **kw):
                proc = mock.Mock()
                # rev-parse passes, checkout fails.
                if "rev-parse" in list(cmd):
                    proc.returncode = 0
                else:
                    proc.returncode = 1
                return proc

            self.assertFalse(fwr.recycle_pool_slot("/repo", slot, "feat/x",
                                                   ["src"], _run=fake_run))
            self.assertFalse(fwr.init_pool_slot("/repo", Path(tmp) / "fresh",
                                                _run=fake_run))

    def test_launch_refuses_corrupt_pool_slot(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            # Occupy slot-01 with a corrupt file before launch.
            r.pool_root.mkdir(parents=True, exist_ok=True)
            (r.pool_slot(0)).write_text("corrupt", encoding="utf-8")
            launched_calls = []
            with mock.patch.object(fwr, "warm_clone_build", return_value=True):
                ok = r.launch_task(make_task("t1", ["src/a"]), "muse",
                                   _spawn=lambda *a, **k: launched_calls.append(1)
                                   or FakeProc(0, "ok"))
            self.assertFalse(ok)
            self.assertEqual(launched_calls, [])
            self.assertNotIn("t1", r.active)

    def test_status_write_never_raises(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            # Point the status path at a directory: write must fail closed.
            r.status_path = Path(tmp)
            self.assertFalse(r.write_status())


class S2RegressionTests(unittest.TestCase):
    """Regression pins for the 43-minute startup + SIGTERM kill defects."""

    def test_second_task_reuses_pool_without_worktree_add(self):
        # The exact S2 defect: 15 sequential `worktree add` + `checkout`
        # calls cost 43 minutes. Two back-to-back pool launches must not
        # call `worktree add` for the already-valid slot.
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            slot = r.pool_slot(0)
            slot.mkdir(parents=True)
            with mock.patch.object(fwr, "warm_clone_build", return_value=True), \
                    mock.patch.object(fwr.subprocess, "run") as run:
                proc = mock.Mock()
                proc.returncode = 0
                run.return_value = proc
                self.assertTrue(r.launch_task(make_task("t1", ["src/a"]), "muse",
                                              _spawn=lambda *a, **k: FakeProc(0, "ok")))
                first_cmds = [" ".join(map(str, c.args[0])) for c in run.call_args_list]
                self.assertFalse(any("worktree" in c and "add" in c for c in first_cmds),
                                 msg=str(first_cmds))
                r.reap_finished()
                # Slot directory persists after finish (never deleted).
                self.assertTrue(slot.is_dir())
                self.assertTrue(r.launch_task(make_task("t2", ["src/b"]), "muse",
                                              _spawn=lambda *a, **k: FakeProc(0, "ok")))
                all_cmds = [" ".join(map(str, c.args[0])) for c in run.call_args_list]
                self.assertFalse(any("worktree" in c and "add" in c for c in all_cmds),
                                 msg=str(all_cmds))
                self.assertTrue(any("checkout" in c and "-B" in c for c in all_cmds),
                                msg=str(all_cmds))

    def test_cascade_keeps_pool_slot_and_counts(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1)
            with fast_launch():
                r.launch_task(make_task("t1", ["src/a"]), "muse",
                              _spawn=lambda *a, **k: FakeProc(1, "429 quota hit"))
                slot_path = r.active["t1"].worktree
                reaped = r.reap_finished()
            self.assertIn("cascade:claude", reaped[0][1])
            self.assertIn("t1", r.active)
            self.assertEqual(r.active["t1"].provider, "claude")
            self.assertEqual(Path(slot_path).name, Path(r.active["t1"].worktree).name)
            payload = json.loads(Path(r.status_path).read_text(encoding="utf-8"))
            self.assertEqual(payload["active_slots"], ["t1"])
            self.assertEqual(payload["provider"], "claude")

    def test_no_pool_mode_still_cleans_up(self):
        with tempfile.TemporaryDirectory() as tmp:
            r = make_runner(tmp, max_slots=1, pool_mode=False)
            with mock.patch.object(fwr, "create_worktree", return_value=True), \
                    mock.patch.object(fwr, "warm_clone_build", return_value=True), \
                    mock.patch.object(fwr, "remove_worktree",
                                      return_value=True) as rm:
                r.launch_task(make_task("t1", ["src/a"]), "muse",
                              _spawn=lambda *a, **k: FakeProc(0, "ok"))
                wt = str(r.active["t1"].worktree)
                r.reap_finished()
                rm.assert_called_once()
                self.assertIn(wt, str(rm.call_args))
            # Pool mode never calls remove_worktree.
            with tempfile.TemporaryDirectory() as tmp2:
                r2 = make_runner(tmp2, max_slots=1, pool_mode=True)
                with fast_launch(), \
                        mock.patch.object(fwr, "remove_worktree",
                                          return_value=True) as rm2:
                    r2.launch_task(make_task("t1", ["src/a"]), "muse",
                                   _spawn=lambda *a, **k: FakeProc(0, "ok"))
                    r2.reap_finished()
                    rm2.assert_not_called()

    def test_cone_sparse_dirs_skips_files_and_failed_launch_does_not_starve(self):
        # Regression: top-level files like "Makefile" in sparse_dirs made
        # `git sparse-checkout set --cone` fail, and try_refill aborted the
        # entire refill loop, starving idle pool slots.
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp) / "repo"
            repo.mkdir()
            (repo / "Makefile").write_text("all:\n", encoding="utf-8")
            (repo / "scripts").mkdir()
            slot = Path(tmp) / "slot"
            slot.mkdir()
            seen_cmds = []

            def fake_run(cmd, **kw):
                seen_cmds.append(list(cmd))
                proc = mock.Mock()
                proc.returncode = 0
                return proc

            self.assertTrue(
                fwr.recycle_pool_slot(repo, slot, "feat/x", ["scripts", "Makefile"], _run=fake_run)
            )
            sparse_cmds = [c for c in seen_cmds if "sparse-checkout" in c]
            self.assertEqual(len(sparse_cmds), 1)
            self.assertIn("scripts", sparse_cmds[0])
            self.assertNotIn("Makefile", sparse_cmds[0])

            r = make_runner(tmp, max_slots=2)
            r.pending = [make_task("bad", ["src/a"]), make_task("good", ["src/b"])]
            with mock.patch.object(
                r,
                "launch_task",
                side_effect=lambda task, provider, _spawn=None: (
                    False if task["id"] == "bad" else bool(r.active.setdefault(
                        task["id"], fwr.ActiveSlot(task, provider, Path(tmp), None)
                    ))
                ),
            ):
                launched = r.try_refill("muse")
            self.assertEqual(launched, 1)
            self.assertIn("good", r.active)
            self.assertEqual([t["id"] for t in r.pending], ["bad"])

    def test_regression_dashboard_includes_build_fleet_pool_worktrees(self) -> None:
        import render_project_dashboard as rpd
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            wt_legacy = root / ".worktrees" / "wt-old"
            wt_pool = root / ".build" / "fleet" / "pool_w184" / "slot-01"
            wt_muse = root / ".muse" / "worktrees" / "sub-1"
            for d in (wt_legacy, wt_pool, wt_muse):
                d.mkdir(parents=True)
            porcelain = (
                f"worktree {root}\nHEAD 111111111\nbranch refs/heads/master\n\n"
                f"worktree {wt_legacy}\nHEAD 222222222\nbranch refs/heads/feat/old\n\n"
                f"worktree {wt_pool}\nHEAD 333333333\nbranch refs/heads/feat/w184\n\n"
                f"worktree {wt_muse}\nHEAD 444444444\nbranch refs/heads/feat/sub\n\n"
                "worktree /tmp/scratch-wt\nHEAD 555555555\nbranch refs/heads/feat/tmp\n\n"
            )
            def fake_run(cmd, **kw):
                if cmd[:3] == ["git", "worktree", "list"]:
                    return porcelain
                if cmd[:3] == ["git", "rev-parse", "--git-common-dir"]:
                    return str(root / ".git")
                if cmd[:3] == ["git", "rev-parse", "--short=9"]:
                    return "111111111"
                return ""
            with mock.patch.object(rpd, "_run", side_effect=fake_run):
                kept = rpd.collect_worktrees(root)
            paths = {str(Path(e["path"]).resolve()) for e in kept}
            self.assertIn(str(wt_pool), paths)
            self.assertIn(str(wt_legacy), paths)
            self.assertNotIn(str(wt_muse), paths)
            self.assertFalse(any(p.startswith("/tmp/") for p in paths))

    def test_cockpit_includes_tmp_fleet_wave_pools_and_excludes_scratch_triad(self):
        """INV-QUAL-007 triad: /tmp/w<N>_pool and /tmp/w<N>_worktrees are
        included in Project Cockpit while arbitrary /tmp/scratch-wt stays excluded."""
        import render_project_dashboard as rpd

        with tempfile.TemporaryDirectory() as td:
            root = Path(td).resolve()
            (root / ".git").mkdir()
            porcelain = (
                f"worktree {root}\nHEAD 111111111\nbranch refs/heads/master\n\n"
                "worktree /tmp/w194_pool/slot-01\nHEAD 222222222\nbranch refs/heads/feat/w194-01\n\n"
                "worktree /private/tmp/w196_worktrees/slot-02\nHEAD 333333333\nbranch refs/heads/feat/w196-02\n\n"
                "worktree /tmp/fleet_pool/slot-03\nHEAD 444444444\nbranch refs/heads/feat/fleet-03\n\n"
                "worktree /tmp/scratch-wt\nHEAD 555555555\nbranch refs/heads/feat/tmp\n\n"
                "worktree /private/tmp/pytest-of-user/wt\nHEAD 666666666\nbranch refs/heads/feat/test\n\n"
            )
            def fake_run(cmd, **kw):
                if cmd[:3] == ["git", "worktree", "list"]:
                    return porcelain
                if cmd[:3] == ["git", "rev-parse", "--git-common-dir"]:
                    return str(root / ".git")
                if cmd[:3] == ["git", "rev-parse", "--short=9"]:
                    return "111111111"
                return ""
            with mock.patch.object(rpd, "_run", side_effect=fake_run):
                kept = rpd.collect_worktrees(root)
            raw_paths = {e["path"] for e in kept}
            # Regression + Positive (+): wave pool/worktree roots under /tmp
            self.assertIn("/tmp/w194_pool/slot-01", raw_paths)
            self.assertIn("/private/tmp/w196_worktrees/slot-02", raw_paths)
            self.assertIn("/tmp/fleet_pool/slot-03", raw_paths)
            # Negative (-): arbitrary /tmp scratch worktrees remain excluded
            self.assertNotIn("/tmp/scratch-wt", raw_paths)
            self.assertNotIn("/private/tmp/pytest-of-user/wt", raw_paths)


class NeonAuditSpeedupTriadTests(unittest.TestCase):
    """INV-QUAL-007 (+/-/regression) tests for Speedup (2) runner bottlenecks."""

    def test_positive_validate_preserves_model_and_effort_and_hot_reload(self):
        with tempfile.TemporaryDirectory() as tmp:
            bp = write_backlog_lines(tmp, [
                json.dumps({
                    "id": "t1", "branch": "b1", "prompt_file": "/tmp/p1.md",
                    "owned_paths": ["src/a"], "priority": 5,
                    "model": "muse-spark-1.3", "reasoning_effort": "high",
                })
            ])
            r = make_runner(tmp, backlog_path=bp, max_slots=2)
            r.load()
            self.assertEqual(r.pending[0].get("model"), "muse-spark-1.3")
            self.assertEqual(r.pending[0].get("reasoning_effort"), "high")
            # Append a second task after initial load -> hot reload picks it up cleanly.
            Path(bp).write_text(
                Path(bp).read_text(encoding="utf-8") +
                json.dumps({"id": "t2", "branch": "b2", "prompt_file": "/tmp/p2.md",
                            "owned_paths": ["src/b"], "priority": 9}) + "\n",
                encoding="utf-8",
            )
            added = r.reload_backlog_if_changed()
            self.assertEqual(added, 1)
            self.assertEqual([t["id"] for t in r.pending], ["t2", "t1"])

    def test_positive_notify_uses_wake_coordinator_and_nix_env_preloaded(self):
        seen = {}

        def fake_run(cmd, **kw):
            seen["cmd"] = list(cmd)
            return mock.Mock(returncode=0)

        self.assertTrue(fwr.notify_coordinator("hi", _run=fake_run, slot="w260-01"))
        self.assertIn("wake_coordinator.py", " ".join(seen["cmd"]))
        self.assertIn("emit", seen["cmd"])

        with tempfile.TemporaryDirectory() as td:
            jbin = Path(td) / "bin"
            jbin.mkdir()
            jc = jbin / "javac"
            jc.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            jc.chmod(0o755)
            called = []
            env = fwr.resolve_worker_nix_env(
                ROOT, base_env={"JAVA_HOME": str(td), "PATH": str(jbin)},
                _run=lambda *a, **k: called.append(1),
            )
            self.assertEqual(called, [])
            self.assertEqual(env["JAVA_HOME"], str(td))

    def test_negative_invalid_effort_or_corrupt_hot_reload_fails_safely(self):
        with tempfile.TemporaryDirectory() as tmp:
            bp = write_backlog_lines(tmp, [
                json.dumps({"id": "t1", "branch": "b1", "prompt_file": "/tmp/p1.md",
                            "owned_paths": ["src/a"]})
            ])
            r = make_runner(tmp, backlog_path=bp, max_slots=1)
            r.load()
            Path(bp).write_text("{corrupt json\n", encoding="utf-8")
            self.assertEqual(r.reload_backlog_if_changed(), 0)
            self.assertEqual([t["id"] for t in r.pending], ["t1"])
            with self.assertRaises(fwr.BacklogError):
                fwr.validate_task({
                    "id": "bad", "branch": "b", "prompt_file": "/tmp/p",
                    "owned_paths": ["src/a"], "reasoning_effort": "bogus",
                }, 1)

    def test_regression_no_git_fetch_origin_and_no_exhausted_cascade_on_zero_rc(self):
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp) / "repo"
            (repo / "src").mkdir(parents=True)
            slot = Path(tmp) / "slot"
            slot.mkdir()
            cmds = []

            def fake_run(cmd, **kw):
                cmds.append(list(cmd))
                return mock.Mock(returncode=0)

            self.assertTrue(fwr.recycle_pool_slot(repo, slot, "w260-01", ["src"], _run=fake_run))
            self.assertFalse(any("fetch" in c for c in cmds), f"unexpected fetch: {cmds}")
            # rc=0 output containing "exhausted" must NOT trigger quota cascade!
            r = make_runner(tmp, max_slots=1)
            with fast_launch():
                r.launch_task(make_task("t1", ["src/a"]), "muse",
                              _spawn=lambda *a, **k: FakeProc(0, "pattern match exhausted"))
                self.assertEqual(r.handle_finished_slot("t1", "Quota exhausted", 0), "done")
                self.assertFalse(fwr.is_quota_failure("pattern match exhausted"))


if __name__ == "__main__":
    unittest.main()
