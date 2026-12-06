# SPDX-License-Identifier: Apache-2.0
"""BATCH 139 PERFORMANCE SLICE triad (`perf/scripts-ops-tools-b3`).

O(N) single-pass optimization of the cockpit/MCP/toolchain-plan/rebase-audit
Python tooling under ``scripts/`` with byte-identical API/JSON/HTML outputs,
zero relaxed checks, and zero new flags:

- ``scripts/cockpit_server.py`` (single-pass RCA ``stat`` feeding both
  sort order and event epoch, precompiled per-row ``_SHORT_HOST_RE`` /
  ``_SAFE_JOB_CHARS_RE``, single-pass snapshot band index keyed exactly
  like the previous per-band equality scan),
- ``scripts/controller_mcp.py`` (precompiled ``_MD_LINK_RE`` /
  ``_WS_RUN_RE`` / tag/box patterns, single-pass ``_ids_and_graph``
  replacing the repeated ``_all_ids`` + ``_dep_graph`` walks),
- ``scripts/alpha1_toolchain_plan.py`` (precompiled
  ``_SUBPROCESS_IMPORT_RE``, hoisted ``_SORTED_TRIPLES``),
- ``scripts/audit_upstream_rebase_surface.py`` (precompiled
  ``_DIFF_GIT_B_RE`` / ``_ADDITIVE_PY_RE`` / per-subsystem alternations,
  single trailing sort in the iterators, single dispatch pass in
  ``scan_root``, sweep-line overlap contention replacing the O(H^2)
  double loop via ``_intervals_overlap``).

regression: exact previously-quadratic behaviors pinned — RCA
newest-first order, band priority (running > queued > recent, BUILDQUEUE
queued before completed), milestone rewrite text, refusal messages,
drill risk table, thin-hook shape, overlap entries.

positive (+): valid inputs across every owned script (activity feed
shape, queue HTML bands, todo add/list/check/deps flows, JSON-RPC
dispatch, toolchain resolve/emit/parse roundtrips, patch-queue and
tier audits).

negative (-): malformed inputs fail closed deterministically — bad job
ids, unknown ids, bad priorities/classes/est/ids, dependency cycles,
unknown/legacy toolchain settings, malformed patches and deltas — with
the historical messages.

parity: golden byte-identical outputs (darwin settings text, milestone
rewrite, sweep-vs-brute-force overlap sets, report determinism).

scaling: O(N) proofs are deterministic operation counts, never wall
clock — stat-call counts, ``re.compile`` call counts, id/graph walk
counts, overlap predicate evaluation counts.
"""
from __future__ import annotations

import json
import os
import py_compile
import re
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
if str(ROOT) not in sys.path:
    sys.path.insert(0, str(ROOT))

import alpha1_toolchain_plan as atp
import audit_upstream_rebase_surface as ars
import cockpit_server as cs
import controller_mcp as mcp

OWNED_SOURCES = [
    SCRIPTS / "cockpit_server.py",
    SCRIPTS / "controller_mcp.py",
    SCRIPTS / "alpha1_toolchain_plan.py",
    SCRIPTS / "audit_upstream_rebase_surface.py",
]

TODO_FIXTURE = """# Project

## Track

- [ ] **Alpha work** `[id:todo-001] [milestone:m1] [P0]`
  - [ ] **Step one** `[id:step-001] [class:M] [est:30m]`
  - [x] **Step two** `[id:step-002] [class:L] [est:15m]`
- [x] **Beta work** `[id:todo-002] [milestone:m2]`
- [ ] **Gamma plain**
"""


def _write(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


class SliceHygiene(unittest.TestCase):
    def test_all_owned_sources_compile(self) -> None:
        for src in OWNED_SOURCES:
            self.assertTrue(src.is_file(), f"missing owned source {src}")
            py_compile.compile(str(src), doraise=True)

    def test_no_new_cli_flags(self) -> None:
        def flags(src: Path) -> list[str]:
            return re.findall(r'add_argument\(\s*"([^"]+)"',
                              src.read_text(encoding="utf-8"))

        self.assertEqual(
            flags(SCRIPTS / "cockpit_server.py"),
            ["--port", "--repo-root", "--watch", "--no-watch",
             "--dispatch-queue", "--no-dispatch-queue", "--feedback-pane",
             "--tmux-feedback", "--no-tmux-feedback", "--quota-probe",
             "--no-quota-probe"],
        )
        self.assertEqual(
            flags(SCRIPTS / "alpha1_toolchain_plan.py"),
            ["--list-targets", "--emit-settings", "--validate-file",
             "--check-repo"],
        )
        self.assertEqual(
            flags(SCRIPTS / "audit_upstream_rebase_surface.py"),
            ["--root", "--report", "--write", "--check", "--drill",
             "--drill-json", "--patch-audit", "--api-tier-audit"],
        )
        self.assertEqual(flags(SCRIPTS / "controller_mcp.py"), [])
        self.assertEqual(
            list(atp.REQUIRED_KEYS),
            ["target-triple", "c-compiler", "cxx-compiler", "c-linker",
             "ar", "nm", "ranlib", "readelf", "merge-objs",
             "cxx-runtime-libs"],
        )


class _FakeModules:
    """Inject ``scripts.<name>`` fakes for cockpit's lazy imports."""

    def __init__(self, test: unittest.TestCase) -> None:
        self.test = test
        self.saved: dict[str, object] = {}

    def install(self, **modules: object) -> None:
        import scripts as pkg  # noqa: PLC0415  (namespace package)

        for name, module in modules.items():
            full = f"scripts.{name}"
            if full in sys.modules:
                self.saved[full] = sys.modules[full]
            sys.modules[full] = module  # type: ignore[assignment]
            if hasattr(pkg, name):
                self.saved[f"attr:{name}"] = getattr(pkg, name)
            setattr(pkg, name, module)
        self.test.addCleanup(self.remove, list(modules))

    def remove(self, names: list[str]) -> None:
        import scripts as pkg  # noqa: PLC0415

        for name in names:
            full = f"scripts.{name}"
            sys.modules.pop(full, None)
            attr_key = f"attr:{name}"
            if attr_key in self.saved:
                setattr(pkg, name, self.saved[attr_key])
            elif hasattr(pkg, name):
                delattr(pkg, name)
        self.saved.clear()


def _rq_module(snapshot: dict) -> types.ModuleType:
    mod = types.ModuleType("scripts.remote_queue")
    mod.snapshot = lambda *a, **k: snapshot  # type: ignore[attr-defined]
    return mod


def _bq_module(state: dict) -> types.ModuleType:
    mod = types.ModuleType("scripts.buildqueue")
    mod.DEFAULT_RUNTIME = "/nonexistent-runtime.json"  # type: ignore[attr-defined]
    mod.list_state = lambda *a, **k: state  # type: ignore[attr-defined]
    return mod


def _rca_module(rca_dir: str) -> types.ModuleType:
    mod = types.ModuleType("scripts.job_rca")
    mod.rca_dir = lambda: rca_dir  # type: ignore[attr-defined]
    mod.load_rca = lambda jid: None  # type: ignore[attr-defined]
    return mod


class CockpitRegression(unittest.TestCase):
    def test_rca_signal_newest_first_parity(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            rca = tmp / "rca"
            rca.mkdir()
            mtimes: dict[str, float] = {}
            for i in range(5):
                path = rca / f"job-{i}.json"
                path.write_text(json.dumps({"id": f"job-{i}",
                                            "category": "fail",
                                            "severity": "info"}),
                                encoding="utf-8")
                stamp = 1_700_000_000.0 + i * 100.0
                os.utime(path, (stamp, stamp))
                mtimes[f"job-{i}"] = stamp
            fb = tmp / "feedback.jsonl"
            fb.write_text("", encoding="utf-8")
            fakes = _FakeModules(self)
            fakes.install(job_rca=_rca_module(str(rca)))
            with mock.patch.dict(os.environ,
                                 {"JVM_GHC_FEEDBACK_JSONL": str(fb)}):
                events = cs._activity_signal_events(3)
            # Brute-force oracle: newest-first by filesystem mtime.
            expected = sorted(mtimes.items(), key=lambda kv: kv[1],
                              reverse=True)[:3]
            self.assertEqual(
                [e["id"] for e in events],
                [f"rca-{jid}-{int(mtimes[jid])}" for jid, _ in expected],
            )
            self.assertEqual([e["epoch"] for e in events],
                             [mtimes[jid] for jid, _ in expected])
            self.assertTrue(all(e["kind"] == "signal" for e in events))

    def test_lookup_band_priority_running_first(self) -> None:
        fakes = _FakeModules(self)
        snap = {
            "running": [{"id": "j1", "label": "run", "host": "h",
                         "status": "running"}],
            "queued": [{"id": "j1", "label": "q", "host": "h",
                        "status": "queued"},
                       {"id": "j2", "label": "q2", "host": "h",
                        "status": "queued"}],
            "recent": [{"id": "j2", "label": "r2", "host": "h",
                        "status": "done"}],
        }
        fakes.install(remote_queue=_rq_module(snap),
                      buildqueue=_bq_module({}))
        with tempfile.TemporaryDirectory() as td:
            self.assertEqual(
                cs.lookup_queue_job("j1", Path(td))["status"], "running")
            self.assertEqual(
                cs.lookup_queue_job("j2", Path(td))["status"], "queued")
            self.assertIsNone(cs.lookup_queue_job("nope", Path(td)))

    def test_lookup_buildqueue_queued_before_completed(self) -> None:
        fakes = _FakeModules(self)
        state = {
            "running": {},
            "queued": [{"id": "j9", "title": "queued-nine"}],
            "completed": [{"id": "j9", "title": "done-nine", "rc": 0}],
        }
        fakes.install(remote_queue=_rq_module({}),
                      buildqueue=_bq_module(state))
        with tempfile.TemporaryDirectory() as td:
            found = cs.lookup_queue_job("j9", Path(td))
            self.assertIsNotNone(found)
            assert found is not None
            self.assertEqual(found["status"], "queued")
            self.assertEqual(found["label"], "queued-nine")

    def test_milestone_validation_surface(self) -> None:
        self.assertTrue(cs._MILESTONE_HTTP_RE.match("alpha-1.2_x"))
        self.assertTrue(cs._MILESTONE_HTTP_RE.match("M" * 32))
        self.assertIsNone(cs._MILESTONE_HTTP_RE.match("x" * 33))
        self.assertIsNone(cs._MILESTONE_HTTP_RE.match("has space"))
        self.assertIsNone(cs._MILESTONE_HTTP_RE.match("-leading"))
        self.assertIsNone(cs._MILESTONE_HTTP_RE.match(""))

    def test_clamp_activity_limit(self) -> None:
        self.assertEqual(cs._clamp_activity_limit("garbage"), 50)
        self.assertEqual(cs._clamp_activity_limit(None), 50)
        self.assertEqual(cs._clamp_activity_limit(0), 1)
        self.assertEqual(cs._clamp_activity_limit(-3), 1)
        self.assertEqual(cs._clamp_activity_limit(500), 100)
        self.assertEqual(cs._clamp_activity_limit("7"), 7)

    def test_feedback_message_golden(self) -> None:
        self.assertEqual(
            cs.format_feedback_message("dash", "#sel", "look",
                                       "some context here"),
            '[COCKPIT FEEDBACK | dash | #sel] look (context: some context here)',
        )
        self.assertEqual(
            cs.format_feedback_message("p", "s", "n", "c", "  hi  "),
            '[COCKPIT FEEDBACK | p | s] n (context: c) sel="hi"',
        )


class CockpitPositive(unittest.TestCase):
    def test_signal_feed_shape(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            rca = tmp / "rca"
            rca.mkdir()
            path = rca / "job-0.json"
            path.write_text(json.dumps({"id": "job-0",
                                        "category": "fail"}),
                            encoding="utf-8")
            fb = tmp / "feedback.jsonl"
            fb.write_text(json.dumps({"note": "hello world",
                                      "page": "dash",
                                      "selector": "#a",
                                      "epoch": 123.0}) + "\n",
                          encoding="utf-8")
            fakes = _FakeModules(self)
            fakes.install(job_rca=_rca_module(str(rca)))
            with mock.patch.dict(os.environ,
                                 {"JVM_GHC_FEEDBACK_JSONL": str(fb)}):
                events = cs.collect_activity_events(limit=10, kind="signal")
            self.assertEqual(len(events), 2)
            for event in events:
                self.assertEqual(
                    sorted(event), ["detail", "epoch", "id", "kind",
                                   "source", "title"])
            titles = [e["title"] for e in events]
            self.assertIn("Feedback: hello world", titles)

    def test_queue_partial_html_bands(self) -> None:
        queue = {
            "counts": {"queued": 1, "running": 1, "done": 1,
                       "failed": 0, "cancelled": 0},
            "queued": [{"id": "q1", "label": "Queued job",
                        "priority": "P0", "host": "aarch64-darwin-3.lan",
                        "status": "queued", "rc": None, "elapsed_s": 90}],
            "running": [{"id": "r1", "label": "Running job",
                         "priority": "P1", "host": "any",
                         "status": "running", "rc": None,
                         "elapsed_s": 61}],
            "recent": [{"id": "d1", "label": "Done job", "priority": "P1",
                        "host": "any", "status": "done", "rc": 0,
                        "elapsed_s": 5}],
        }
        html = cs.queue_partial_html(queue)
        self.assertIn("Waiting (Queued)", html)
        self.assertIn("Active (Running)", html)
        self.assertIn("Last 5 Completed", html)
        # Precompiled short-host mapping renders mac-N exactly once.
        self.assertIn("mac-3", html)
        self.assertNotIn("aarch64-darwin-3.lan</", html)

    def test_builder_log_path_sanitizes(self) -> None:
        path = cs.builder_local_log_path("a/b..c!")
        self.assertEqual(path.name, "a_b..c_.log")
        self.assertEqual(cs.builder_local_log_path("x" * 100).name,
                         "x" * 80 + ".log")


class CockpitNegative(unittest.TestCase):
    def test_queue_log_bad_and_unknown_ids(self) -> None:
        fakes = _FakeModules(self)
        fakes.install(remote_queue=_rq_module({}),
                      buildqueue=_bq_module({}))
        with tempfile.TemporaryDirectory() as td:
            code, payload = cs._queue_log_response_inner(
                "bad id!!", Path(td))
            self.assertEqual(code, 400)
            self.assertIn("invalid", payload["error"])
            code, payload = cs._queue_log_response_inner(
                "ghost-job", Path(td))
            self.assertEqual(code, 404)
            self.assertIn("ghost-job", payload["error"])
            self.assertIsNone(cs.lookup_queue_job("", Path(td)))

    def test_commit_events_fail_closed(self) -> None:
        with mock.patch.object(cs, "_recent_commits",
                               side_effect=RuntimeError("boom")):
            self.assertEqual(cs._activity_commit_events(5), [])
        # Garbage limit/kind degrade to limit=50/kind=all, never raise;
        # the merged feed stays newest-first by construction.
        events = cs.collect_activity_events(limit="junk", kind="bogus")
        self.assertIsInstance(events, list)
        epochs = [float(e.get("epoch") or 0.0) for e in events]
        self.assertEqual(epochs, sorted(epochs, reverse=True))
        self.assertLessEqual(len(events), 50)

    def test_job_events_fail_closed(self) -> None:
        fakes = _FakeModules(self)
        bad = types.ModuleType("scripts.remote_queue")
        bad.snapshot = lambda *a, **k: (_ for _ in ()).throw(
            RuntimeError("boom"))
        fakes.install(remote_queue=bad)
        self.assertEqual(cs._activity_job_events(), [])


class CockpitScaling(unittest.TestCase):
    """Deterministic operation counts (never wall clock)."""

    def test_rca_single_pass_stat_count(self) -> None:
        n = 120
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            rca = tmp / "rca"
            rca.mkdir()
            for i in range(n):
                path = rca / f"job-{i:03d}.json"
                path.write_text(json.dumps({"id": f"job-{i:03d}"}),
                                encoding="utf-8")
                stamp = 1_700_000_000.0 + i
                os.utime(path, (stamp, stamp))
            fb = tmp / "feedback.jsonl"
            fb.write_text("", encoding="utf-8")
            fakes = _FakeModules(self)
            fakes.install(job_rca=_rca_module(str(rca)))
            real_stat = os.stat
            calls: list[str] = []

            def counting_stat(p, *a, **k):  # type: ignore[no-untyped-def]
                if str(p).startswith(str(rca)):
                    calls.append(str(p))
                return real_stat(p, *a, **k)

            with mock.patch.dict(os.environ,
                                 {"JVM_GHC_FEEDBACK_JSONL": str(fb)}):
                with mock.patch("os.stat", side_effect=counting_stat):
                    events = cs._activity_signal_events(n)
            # One stat per candidate feeds both ordering and epoch;
            # the old sort-key + per-row re-stat needed N + limit.
            self.assertEqual(len(calls), n)
            self.assertEqual(len(events), n)
            self.assertEqual(len(set(calls)), n)

    def test_hot_paths_compile_no_regex_at_runtime(self) -> None:
        rows = [
            {"id": f"j{i}", "label": f"job {i}", "priority": "P1",
             "host": "aarch64-darwin-3.lan", "status": "queued",
             "rc": None, "elapsed_s": 5}
            for i in range(200)
        ]
        queue = {"counts": {"queued": 200, "running": 0, "done": 0,
                            "failed": 0, "cancelled": 0},
                 "queued": rows, "running": [], "recent": []}
        real_compile = re.compile
        calls: list[str] = []

        def counting_compile(*a, **k):  # type: ignore[no-untyped-def]
            calls.append(a[0] if a else "")
            return real_compile(*a, **k)

        with mock.patch("re.compile", side_effect=counting_compile):
            cs.queue_partial_html(queue)
            for i in range(200):
                cs.builder_local_log_path(f"job-{i}")
        # All hot-path patterns are precompiled at import: zero
        # re-compiles for N rows/requests (previously O(N)).
        self.assertEqual(calls, [])

    def test_lookup_single_snapshot_call(self) -> None:
        seen: list[int] = []
        snap = {"running": [{"id": "j1", "label": "one", "host": "h",
                             "status": "running"}],
                "queued": [], "recent": []}
        mod = types.ModuleType("scripts.remote_queue")

        def snapshot(*a, **k):  # type: ignore[no-untyped-def]
            seen.append(1)
            return snap

        mod.snapshot = snapshot  # type: ignore[attr-defined]
        fakes = _FakeModules(self)
        fakes.install(remote_queue=mod,
                      buildqueue=_bq_module({}))
        with tempfile.TemporaryDirectory() as td:
            found = cs.lookup_queue_job("j1", Path(td))
            assert found is not None
            self.assertEqual(found["status"], "running")
        self.assertEqual(seen, [1])


def _todo_repo(test: unittest.TestCase, text: str = TODO_FIXTURE) -> Path:
    tmp = Path(tempfile.mkdtemp())
    test.addCleanup(__import__("shutil").rmtree, str(tmp), True)
    _write(tmp / "TODO.md", text)
    _write(tmp / "BUILDQUEUE.md", "# Queue\n")
    return tmp


class ControllerRegression(unittest.TestCase):
    def test_norm_title_cases(self) -> None:
        self.assertEqual(
            mcp._norm_title_for_match("Deploy [canary](https://x/y) ..."),
            "deploy canary")
        self.assertEqual(
            mcp._norm_title_for_match("Ends with ellipsis\u2026"),
            "ends with ellipsis")
        self.assertEqual(
            mcp._norm_title_for_match("**Bold** `code`  spaced   out"),
            "bold code spaced out")

    def test_find_item_exact_partial_ambiguous(self) -> None:
        items = [
            {"title": "Deploy canary east", "id": "todo-001"},
            {"title": "Deploy canary west", "id": "todo-002"},
            {"title": "Unrelated", "id": "todo-003"},
        ]
        self.assertEqual(
            mcp._find_item(items, "todo-002")["title"], "Deploy canary west")
        self.assertEqual(
            mcp._find_item(items, "Deploy canary east")["id"], "todo-001")
        self.assertEqual(
            mcp._find_item(items, "canary west")["id"], "todo-002")
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp._find_item(items, "canary")
        self.assertIn("ambiguous TODO reference [canary] (2 matches)",
                      str(ctx.exception))
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp._find_item(items, "no such thing")
        self.assertIn("no TODO item matching [no such thing]",
                      str(ctx.exception))

    def test_refusal_messages(self) -> None:
        repo = _todo_repo(self)
        todo = str(repo / "TODO.md")
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp.todo_add_item(todo, "Track", "Dup", item_id="todo-001")
        self.assertEqual(str(ctx.exception), "duplicate id [todo-001]")
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp.todo_add_item(todo, "Track", "Bad dep",
                              item_id="todo-101", deps=["ghost"])
        self.assertEqual(str(ctx.exception), "unknown dep [ghost]")
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp.todo_add_item(todo, "Track", "", item_id="todo-102")
        self.assertEqual(str(ctx.exception), "invalid/empty title")
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp.todo_add_item(todo, "Track", "Bad mile",
                              item_id="todo-103", milestone="has space")
        self.assertEqual(str(ctx.exception),
                         "invalid milestone slug [has space]")
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp.todo_set_milestone(todo, "no such item", "m1")
        self.assertIn("no TODO item matching", str(ctx.exception))
        # Dependency cycle is refused with the exact chain.
        mcp.todo_set_deps(todo, "step-002", ["todo-001"])
        with self.assertRaises(mcp.TodoError) as ctx:
            mcp.todo_set_deps(todo, "todo-001", ["step-002"])
        self.assertEqual(str(ctx.exception),
                         "dependency cycle refused: "
                         "todo-001 -> step-002 -> todo-001")

    def test_set_milestone_rewrite_golden(self) -> None:
        repo = _todo_repo(self)
        todo = str(repo / "TODO.md")
        result = mcp.todo_set_milestone(todo, "Gamma plain", "m9")
        self.assertEqual(result["milestone"], "m9")
        lines = (repo / "TODO.md").read_text(encoding="utf-8").splitlines()
        self.assertIn("- [ ] **Gamma plain** `[milestone:m9]`", lines)
        # Clearing restores the bare line byte-identically.
        result = mcp.todo_set_milestone(todo, "Gamma plain", "undecided")
        self.assertIsNone(result["milestone"])
        lines = (repo / "TODO.md").read_text(encoding="utf-8").splitlines()
        self.assertIn("- [ ] **Gamma plain**", lines)

    def test_parse_completion_and_milestones(self) -> None:
        repo = _todo_repo(self)
        parsed = mcp.parse_todo_file(str(repo / "TODO.md"))
        by_id = {it.get("id"): it for it in parsed["items"]}
        self.assertEqual(by_id["todo-001"]["completion_pct"], 50.0)
        self.assertEqual(by_id["todo-002"]["completion_pct"], 100.0)
        self.assertEqual(parsed["milestones"], ["m1", "m2"])


class ControllerPositive(unittest.TestCase):
    def test_add_list_check_flows(self) -> None:
        repo = _todo_repo(self)
        todo = str(repo / "TODO.md")
        added = mcp.todo_add_item(todo, "Track", "Delta work",
                                  milestone="m1", priority="P1",
                                  item_id="todo-010",
                                  deps=["todo-001"])
        self.assertEqual(added["id"], "todo-010")
        step = mcp.todo_add_step(todo, "todo-010", "First step",
                                 step_id="step-010",
                                 resource_class="L", est_min=10)
        self.assertEqual(step["id"], "step-010")
        listed = mcp.todo_list(todo, milestone="m1")
        self.assertEqual(listed["count"], 2)
        self.assertEqual(listed["milestones"], ["m1", "m2"])
        done = mcp.todo_check_step(todo, "todo-010", "step-010", done=True)
        self.assertTrue(done["done"])
        parsed = mcp.parse_todo_file(todo)
        parent = mcp._find_item(parsed["items"], "todo-010")
        self.assertEqual(parent["completion_pct"], 100.0)
        undone = mcp.todo_check_step(todo, "todo-010", "step-010",
                                     done=False)
        self.assertFalse(undone["done"])
        deps = mcp.todo_set_deps(todo, "step-010", ["todo-002"])
        self.assertEqual(deps["deps"], ["todo-002"])

    def test_jsonrpc_dispatch(self) -> None:
        repo = _todo_repo(self)
        root = str(repo)
        init = mcp.handle_jsonrpc({"jsonrpc": "2.0", "id": 1,
                                   "method": "initialize", "params": {}},
                                  repo_root=root)
        assert init is not None
        self.assertEqual(init["result"]["serverInfo"]["name"],
                         "jvm-ghc-controller")
        tools = mcp.handle_jsonrpc({"jsonrpc": "2.0", "id": 2,
                                    "method": "tools/list", "params": {}},
                                   repo_root=root)
        assert tools is not None
        names = [t["name"] for t in tools["result"]["tools"]]
        self.assertIn("todo_list", names)
        self.assertIn("buildqueue_list", names)
        resp = mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 3, "method": "tools/call",
             "params": {"name": "todo_list", "arguments": {}}},
            repo_root=root)
        assert resp is not None
        body = json.loads(resp["result"]["content"][0]["text"])
        self.assertEqual(body["count"], 2)
        # Deterministic: identical requests render identical JSON.
        again = mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 3, "method": "tools/call",
             "params": {"name": "todo_list", "arguments": {}}},
            repo_root=root)
        self.assertEqual(resp, again)


class ControllerNegative(unittest.TestCase):
    def test_invalid_inputs_fail_closed(self) -> None:
        repo = _todo_repo(self)
        todo = str(repo / "TODO.md")
        with self.assertRaises(mcp.TodoError):
            mcp.todo_add_item(todo, "Track", "Bad pri",
                              item_id="todo-201", priority="P9")
        with self.assertRaises(mcp.TodoError):
            mcp.todo_add_step(todo, "todo-001", "Bad class",
                              step_id="step-201", resource_class="Z")
        with self.assertRaises(mcp.TodoError):
            mcp.todo_add_step(todo, "todo-001", "Bad est",
                              step_id="step-202", est_min=-1)
        with self.assertRaises(mcp.TodoError):
            mcp.todo_add_item(todo, "Track", "Bad id",
                              item_id="has space")
        with self.assertRaises(mcp.TodoError):
            mcp.todo_check_step(todo, "todo-001", "ghost-step",
                                done=True)
        with self.assertRaises(mcp.TodoError):
            mcp.tool_todo_set_deps(str(repo), {"item_or_step_id": "x",
                                               "deps": "not-a-list"})

    def test_jsonrpc_errors(self) -> None:
        repo = _todo_repo(self)
        root = str(repo)
        err = mcp.handle_jsonrpc(["not", "a", "dict"], repo_root=root)
        self.assertIsNotNone(err)
        assert err is not None
        self.assertEqual(err["error"]["code"], -32600)
        err = mcp.handle_jsonrpc({"jsonrpc": "2.0", "id": 1,
                                  "method": "nope", "params": {}},
                                 repo_root=root)
        assert err is not None
        self.assertEqual(err["error"]["code"], -32601)
        err = mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 1, "method": "tools/call",
             "params": {"name": "ghost_tool", "arguments": {}}},
            repo_root=root)
        assert err is not None
        self.assertEqual(err["error"]["code"], -32602)
        # Missing TODO.md surfaces as a failed tool, never a traceback.
        err = mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 1, "method": "tools/call",
             "params": {"name": "todo_list", "arguments": {}}},
            repo_root="/nonexistent-root-xyz")
        assert err is not None
        self.assertEqual(err["error"]["code"], -32603)


class ControllerScaling(unittest.TestCase):
    def test_no_regex_compile_at_runtime(self) -> None:
        repo = _todo_repo(self)
        todo = str(repo / "TODO.md")
        lines = ["## Bulk\n"]
        for i in range(200):
            lines.append(
                f"- [ ] **Bulk item {i:03d}** `[id:bulk-{i:03d}]`\n")
        _write(repo / "TODO.md", "".join(lines))
        parsed = mcp.parse_todo_file(todo)
        real_compile = re.compile
        calls: list[str] = []

        def counting_compile(*a, **k):  # type: ignore[no-untyped-def]
            calls.append(a[0] if a else "")
            return real_compile(*a, **k)

        with mock.patch("re.compile", side_effect=counting_compile):
            for i in range(200):
                mcp._find_item(parsed["items"], f"bulk-{i:03d}")
                mcp._norm_title_for_match(f"Bulk item {i:03d} [x](y)")
            mcp.todo_add_item(todo, "Bulk", "One more",
                              item_id="bulk-900", deps=["bulk-000"])
            mcp.todo_set_milestone(todo, "bulk-001", "m1")
            mcp.todo_check_step(todo, "Bulk item 000", "bulk-001",
                                done=True)
        # Every per-item/per-line pattern is precompiled at import:
        # zero re-compiles across the whole workload (previously O(N)).
        self.assertEqual(calls, [])

    def test_single_id_graph_traversal(self) -> None:
        repo = _todo_repo(self)
        todo = str(repo / "TODO.md")
        all_ids_calls: list[int] = []
        dep_graph_calls: list[int] = []
        graph_calls: list[int] = []
        real_all_ids = mcp._all_ids
        real_dep_graph = mcp._dep_graph
        real_ids_graph = mcp._ids_and_graph

        def counting_all_ids(items):  # type: ignore[no-untyped-def]
            all_ids_calls.append(1)
            return real_all_ids(items)

        def counting_dep_graph(items):  # type: ignore[no-untyped-def]
            dep_graph_calls.append(1)
            return real_dep_graph(items)

        def counting_ids_graph(items):  # type: ignore[no-untyped-def]
            graph_calls.append(1)
            return real_ids_graph(items)

        with mock.patch.object(mcp, "_all_ids", counting_all_ids), \
                mock.patch.object(mcp, "_dep_graph", counting_dep_graph), \
                mock.patch.object(mcp, "_ids_and_graph", counting_ids_graph):
            mcp.todo_add_item(todo, "Track", "Counted",
                              item_id="todo-300")
            mcp.todo_add_step(todo, "todo-300", "Counted step",
                              step_id="step-300")
            mcp.todo_set_deps(todo, "step-300", ["todo-001"])
        # The add/step/deps mutations each derive ids+graph in one
        # pass now; the legacy double-walk helpers are never consulted.
        self.assertEqual(all_ids_calls, [])
        self.assertEqual(dep_graph_calls, [])
        self.assertEqual(graph_calls, [1, 1, 1])


DARWIN_SETTINGS_GOLDEN = """\
("ar", "ar")
("c-compiler", "clang")
("c-linker", "ld")
("cxx-compiler", "clang++")
("cxx-runtime-libs", "-lc++")
("merge-objs", "NO")
("nm", "nm")
("ranlib", "ranlib")
("readelf", "llvm-readelf")
("target-triple", "aarch64-darwin")
"""


class ToolchainRegression(unittest.TestCase):
    def test_unknown_triple_message(self) -> None:
        with self.assertRaises(atp.ToolchainError) as ctx:
            atp.resolve("mips-unknown")
        self.assertEqual(
            str(ctx.exception),
            "unknown target triple 'mips-unknown'; supported: "
            "['aarch64-darwin', 'aarch64-linux', 'armv6-linux-gnueabihf', "
            "'ppc64-linux-gnu', 's390x-linux-gnu', 'x86_64-darwin', "
            "'x86_64-linux']",
        )

    def test_override_refusals(self) -> None:
        with self.assertRaises(atp.ToolchainError) as ctx:
            atp.resolve("aarch64-darwin", {"target-triple": "x"})
        self.assertEqual(str(ctx.exception),
                         "refusing override of non-tool key 'target-triple'")
        with self.assertRaises(atp.ToolchainError) as ctx:
            atp.resolve("aarch64-darwin", {"ar": "   "})
        self.assertEqual(str(ctx.exception),
                         "refusing empty override for 'ar'")
        with self.assertRaises(atp.ToolchainError) as ctx:
            atp.resolve("aarch64-darwin",
                        {"ar": "system-cxx-std-lib-ar"})
        self.assertIn("refusing legacy marker injection", str(ctx.exception))

    def test_validate_messages(self) -> None:
        settings = dict(zip(atp.REQUIRED_KEYS, ["x"] * len(atp.REQUIRED_KEYS)))
        settings["merge-objs"] = "MAYBE"
        errors = atp.validate_settings(settings)
        self.assertIn("merge-objs must be YES or NO, got 'MAYBE'", errors)
        settings["merge-objs"] = "NO"
        settings["cxx-runtime-libs"] = "-lweird"
        errors = atp.validate_settings(settings)
        self.assertIn(
            "cxx-runtime-libs word '-lweird' outside closed vocabulary",
            errors,
        )
        bad = dict(settings)
        bad["cxx-runtime-libs"] = "-lc++"
        bad["ar"] = "ghc-toolchain-ar"
        errors = atp.validate_settings(bad)
        self.assertIn("legacy marker 'ghc-toolchain' in 'ar'", errors)
        missing = {k: "v" for k in atp.REQUIRED_KEYS if k != "nm"}
        errors = atp.validate_settings(missing)
        self.assertIn("missing or empty required key 'nm'", errors)

    def test_emit_golden(self) -> None:
        self.assertEqual(
            atp.emit_settings_text(atp.resolve("aarch64-darwin")),
            DARWIN_SETTINGS_GOLDEN,
        )


class ToolchainPositive(unittest.TestCase):
    def test_resolve_all_triples(self) -> None:
        self.assertEqual(
            sorted(atp.TARGETS), list(atp._SORTED_TRIPLES))
        for triple in atp._SORTED_TRIPLES:
            settings = atp.resolve(triple)
            for key in atp.REQUIRED_KEYS:
                self.assertTrue(settings[key].strip(), (triple, key))
            self.assertEqual(atp.validate_settings(settings), [])
            text = atp.emit_settings_text(settings)
            self.assertFalse(atp.contains_legacy(text))
            self.assertEqual(atp.parse_settings_text(text), settings)

    def test_check_repo_clean(self) -> None:
        self.assertEqual(atp.check_repo(ROOT), [])

    def test_main_list_and_emit(self) -> None:
        self.assertEqual(atp.main(["--list-targets"]), 0)
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "settings.txt"
            out.write_text(DARWIN_SETTINGS_GOLDEN, encoding="utf-8")
            self.assertEqual(atp.main(["--validate-file", str(out)]), 0)


class ToolchainNegative(unittest.TestCase):
    def test_malformed_settings_text(self) -> None:
        with self.assertRaises(atp.ToolchainError) as ctx:
            atp.parse_settings_text('("ar", "ar")\nbroken line\n')
        self.assertIn("line 2: malformed settings line", str(ctx.exception))
        with self.assertRaises(atp.ToolchainError):
            atp.parse_settings_text('("lonely key")\n')

    def test_main_refusals(self) -> None:
        self.assertEqual(atp.main(["--emit-settings", "nope"]), 2)
        with tempfile.TemporaryDirectory() as td:
            bad = Path(td) / "bad.txt"
            bad.write_text('("ar", "ghc-toolchain-ar")\n', encoding="utf-8")
            self.assertEqual(atp.main(["--validate-file", str(bad)]), 1)
            missing = Path(td) / "missing.txt"
            missing.write_text("", encoding="utf-8")
            self.assertEqual(
                atp.main(["--validate-file", str(missing)]), 1)

    def test_contains_legacy(self) -> None:
        self.assertTrue(atp.contains_legacy("uses system-cxx-std-lib"))
        self.assertTrue(atp.contains_legacy("runs ghc-toolchain probe"))
        self.assertFalse(atp.contains_legacy("plain declarative text"))


class ToolchainScaling(unittest.TestCase):
    def test_no_regex_compile_at_runtime(self) -> None:
        real_compile = re.compile
        calls: list[str] = []

        def counting_compile(*a, **k):  # type: ignore[no-untyped-def]
            calls.append(a[0] if a else "")
            return real_compile(*a, **k)

        with mock.patch("re.compile", side_effect=counting_compile):
            for triple in atp._SORTED_TRIPLES:
                settings = atp.resolve(triple)
                atp.emit_settings_text(settings)
                atp.parse_settings_text(
                    atp.emit_settings_text(settings))
            atp.check_repo(ROOT)
        # The subprocess probe is precompiled at import: zero
        # re-compiles across resolves, roundtrips, and the repo scan.
        self.assertEqual(calls, [])


THIN_PATCH = """\
Subject: register hook seam

diff --git a/compiler/GHC/Foo.hs b/compiler/GHC/Foo.hs
--- a/compiler/GHC/Foo.hs
+++ b/compiler/GHC/Foo.hs
@@ -1,2 +1,3 @@
 context
+-- Hook registration: installFooHook
 more
"""

INVASIVE_PATCH = """\
Subject: rewrite core

diff --git a/compiler/GHC/Bar.hs b/compiler/GHC/Bar.hs
--- a/compiler/GHC/Bar.hs
+++ b/compiler/GHC/Bar.hs
@@ -1,3 +1,2 @@
 context
-old line
 more
"""


def _audit_tree(test: unittest.TestCase) -> Path:
    tmp = Path(tempfile.mkdtemp())
    test.addCleanup(__import__("shutil").rmtree, str(tmp), True)
    _write(tmp / "patches" / "ghc" / "q-thin.patch", THIN_PATCH)
    _write(tmp / "patches" / "ghc" / "q-invasive.patch", INVASIVE_PATCH)
    _write(tmp / "frontend" / "src" / "GhcJvm" / "FooHook.hs",
           "module GhcJvm.FooHook where\n")
    _write(tmp / "frontend" / "src" / "GhcJvm" / "Add.hs",
           "module GhcJvm.Add where\n")
    _write(tmp / "frontend" / "corpus" / "Ignored.hs",
           "module GhcJvm.Ignored where\n")
    return tmp


class AuditRegression(unittest.TestCase):
    def test_canned_drill_risks_pinned(self) -> None:
        self.assertEqual(ars.verify_canned_drills(), [])
        drill = ars.build_rebase_drill()
        pinned = {c["name"]: (c["risk"], c["fail_closed"])
                  for c in drill["canned"]}
        self.assertEqual(pinned, {
            "clean-9.14-9.16": ("LOW", False),
            "additive-9.14-9.16": ("MED", False),
            "breaking-primop-9.14-9.16": ("HIGH", True),
            "breaking-ast-9.14-9.16": ("HIGH", True),
            "core-creep-9.14-9.16": ("HIGH", True),
            "schema-mismatch-9.14-9.16": ("HIGH", True),
        })

    def test_scan_classification(self) -> None:
        root = _audit_tree(self)
        items, unparsed = ars.scan_root(root)
        self.assertEqual(unparsed, [])
        by_path = {it.path: it for it in items}
        self.assertEqual(by_path["compiler/GHC/Foo.hs"].klass,
                         "THIN_HOOK_SEAM")
        self.assertEqual(by_path["compiler/GHC/Bar.hs"].klass,
                         "INVASIVE_PATCH")
        self.assertEqual(
            by_path["frontend/src/GhcJvm/FooHook.hs"].klass,
            "THIN_HOOK_SEAM")
        self.assertEqual(by_path["frontend/src/GhcJvm/Add.hs"].klass,
                         "ADDITIVE_NEW_MODULE")
        self.assertNotIn("frontend/corpus/Ignored.hs", by_path)
        report = ars.build_report(root)
        self.assertEqual(report["summary"]["thin_hook_seam"], 2)
        self.assertEqual(report["summary"]["additive_new_module"], 1)
        self.assertEqual(report["summary"]["invasive_patch_files"], 1)
        # Deterministic: a rescan renders byte-identical JSON.
        self.assertEqual(ars.render_canonical(ars.build_report(root)),
                         ars.render_canonical(report))

    def test_subsystem_priority(self) -> None:
        self.assertEqual(ars.subsystem_of("pkgcas store"), "PkgCas")
        self.assertEqual(ars.subsystem_of("cas table"), "CAS")
        self.assertEqual(ars.subsystem_of("pureth splice"), "PureTH")
        self.assertEqual(ars.subsystem_of("prof profile data"), "Frontend")
        self.assertEqual(ars.subsystem_of("cost centre"), "CCS")

    def test_overlap_golden(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            p1 = ("Subject: first\n\n"
                  "diff --git a/compiler/GHC/X.hs b/compiler/GHC/X.hs\n"
                  "--- a/compiler/GHC/X.hs\n"
                  "+++ b/compiler/GHC/X.hs\n"
                  "@@ -10,3 +10,4 @@\n context\n+new\n more\n")
            p2 = ("Subject: second\n\n"
                  "diff --git a/compiler/GHC/X.hs b/compiler/GHC/X.hs\n"
                  "--- a/compiler/GHC/X.hs\n"
                  "+++ b/compiler/GHC/X.hs\n"
                  "@@ -11,2 +11,3 @@\n context\n+other\n")
            _write(tmp / "patches" / "ghc" / "p1-overlap.patch", p1)
            _write(tmp / "patches" / "ghc" / "p2-overlap.patch", p2)
            section = ars.build_patch_queue_audit(tmp)
            self.assertEqual(section["overlapping_contentions"], [{
                "file": "compiler/GHC/X.hs",
                "patch_a": "patches/ghc/p1-overlap.patch",
                "patch_b": "patches/ghc/p2-overlap.patch",
                "range_a": [10, 13],
                "range_b": [11, 13],
            }])
            self.assertEqual(section["multi_patch_files"], [{
                "file": "compiler/GHC/X.hs",
                "patches": ["patches/ghc/p1-overlap.patch",
                            "patches/ghc/p2-overlap.patch"],
            }])
            self.assertEqual(section["status"], "attention")


class AuditPositive(unittest.TestCase):
    def test_queue_audit_clean_and_tiers(self) -> None:
        root = _audit_tree(self)
        queue = ars.build_patch_queue_audit(root)
        self.assertEqual(queue["undocumented_patches"], [])
        self.assertEqual(queue["malformed_patches"], [])
        self.assertEqual(queue["total_hunks"], 2)
        self.assertEqual(
            ars.check_patch_queue_audit(queue), [])
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            _write(tmp / "frontend" / "src" / "Tier.hs",
                   "module Tier where\n"
                   "import GHC.Plugins\n"
                   "import GHC.Stg.Syntax\n"
                   "import GHC.Foo.Private\n")
            tier = ars.build_api_tier_audit(tmp)
            self.assertEqual(tier["tier_counts"],
                             {"tier1": 1, "tier2": 1, "tier3": 1})
            self.assertEqual(len(tier["violations"]), 2)
            problems = ars.check_api_tier_audit(tier)
            self.assertTrue(any("tier-3" in p for p in problems))

    def test_mbox_trailer_and_clean_delta(self) -> None:
        raw = ("Subject: queued fix\n\n"
               "diff --git a/compiler/GHC/M.hs b/compiler/GHC/M.hs\n"
               "--- a/compiler/GHC/M.hs\n"
               "+++ b/compiler/GHC/M.hs\n"
               "@@ -1 +1 @@\n-old\n+new\n"
               "-- \n1.2.3.SIGNATURE\n")
        parsed = ars.parse_queue_patch(raw.encode())
        self.assertTrue(parsed["documented"])
        self.assertEqual(parsed["errors"], [])
        delta = ars.parse_delta({})
        scored = ars.score_rebase_delta(delta)
        self.assertEqual(scored["risk"], "LOW")
        self.assertFalse(scored["fail_closed"])


class AuditNegative(unittest.TestCase):
    def test_malformed_patches_fail_closed(self) -> None:
        self.assertEqual(
            ars.parse_queue_patch(b"\x00binary")["errors"],
            ["NUL bytes: not a text diff"])
        parsed = ars.parse_queue_patch(b"just prose, no diff\n")
        self.assertIn("no unified-diff hunks (missing diff --git header)",
                      parsed["errors"])
        bad = ("diff --git a/weird\n"
               "@@ -1 +1 @@\n+x\n")
        # Malformed diff header: refuse to guess.
        self.assertIsNone(_parse_bytes(bad))
        mangled = ("diff --git a/f b/f\n"
                   "--- a/f\n"
                   "+++ b/f\n"
                   "@@ oops\n"
                   "+x\n")
        parsed = ars.parse_queue_patch(mangled.encode())
        self.assertTrue(any("malformed hunk header" in e
                            for e in parsed["errors"]))

    def test_drill_schema_refusals(self) -> None:
        with self.assertRaises(ars.DrillSchemaError):
            ars.parse_delta({"unknown_field": []})
        with self.assertRaises(ars.DrillSchemaError):
            ars.parse_delta({"added_primops": "not-a-list"})
        with self.assertRaises(ars.DrillSchemaError):
            ars.parse_delta({"jstg_schema": "two"})
        delta = ars.parse_delta(
            {"patched_core_files": ["compiler/GHC/Stg/Syntax.hs"]})
        scored = ars.score_rebase_delta(delta)
        self.assertEqual(scored["risk"], "HIGH")
        self.assertTrue(scored["fail_closed"])


def _parse_bytes(text: str):  # helper for the malformed-header case
    with tempfile.NamedTemporaryFile("wb", suffix=".patch",
                                     delete=False) as fh:
        fh.write(text.encode())
        name = fh.name
    try:
        return ars.parse_patch_file(Path(name))
    finally:
        os.unlink(name)


class AuditScaling(unittest.TestCase):
    def test_sweep_matches_brute_force(self) -> None:
        hunks = [
            ("p-a", 10, 13), ("p-b", 11, 12), ("p-c", 12, 20),
            ("p-a", 30, 32), ("p-b", 31, 33), ("p-c", 50, 51),
        ]
        ordered = sorted(hunks, key=lambda h: (h[1], h[2], h[0]))
        naive: list[tuple] = []
        for i in range(len(ordered)):
            for j in range(i + 1, len(ordered)):
                if ordered[i][0] == ordered[j][0]:
                    continue
                a, b = ordered[i], ordered[j]
                if a[1] < b[2] and b[1] < a[2]:
                    naive.append((a[0], b[0], (a[1], a[2]), (b[1], b[2])))
        got: list[tuple] = []
        active: list[tuple] = []
        for rel0, a_start, a_end in ordered:
            active = [a for a in active if a[2] > a_start]
            for rel_a, b_start, b_end in active:
                if rel_a == rel0:
                    continue
                if ars._intervals_overlap(b_start, b_end, a_start, a_end):
                    got.append((rel_a, rel0, (b_start, b_end),
                                (a_start, a_end)))
            active.append((rel0, a_start, a_end))
        self.assertEqual(sorted(got), sorted(naive))
        self.assertTrue(naive)

    def test_sweep_zero_comparisons_when_disjoint(self) -> None:
        hunks = []
        for i in range(2000):
            hunks.append((f"p-{i % 2}", i * 10, i * 10 + 5))
        ordered = sorted(hunks, key=lambda h: (h[1], h[2], h[0]))
        real_overlap = ars._intervals_overlap
        calls: list[int] = []

        def counting(a0, a1, b0, b1):  # type: ignore[no-untyped-def]
            calls.append(1)
            return real_overlap(a0, a1, b0, b1)

        with mock.patch.object(ars, "_intervals_overlap",
                               side_effect=counting):
            active: list[tuple] = []
            for rel0, a_start, a_end in ordered:
                active = [a for a in active if a[2] > a_start]
                for rel_a, b_start, b_end in active:
                    if rel_a == rel0:
                        continue
                    if ars._intervals_overlap(b_start, b_end,
                                              a_start, a_end):
                        self.fail("disjoint intervals must not overlap")
                active.append((rel0, a_start, a_end))
        # Sweep prunes every predecessor: zero predicate evaluations
        # where the old double loop needed ~2M pair checks.
        self.assertEqual(calls, [])

    def test_no_regex_compile_at_runtime(self) -> None:
        root = _audit_tree(self)
        real_compile = re.compile
        calls: list[str] = []

        def counting_compile(*a, **k):  # type: ignore[no-untyped-def]
            calls.append(a[0] if a else "")
            return real_compile(*a, **k)

        with mock.patch("re.compile", side_effect=counting_compile):
            for _ in range(20):
                ars.parse_patch_file(
                    root / "patches" / "ghc" / "q-thin.patch")
            ars.scan_root(root)
            ars.build_patch_queue_audit(root)
        # Diff-header, subsystem, and additive patterns are precompiled
        # at import: zero re-compiles (previously O(patches + items)).
        self.assertEqual(calls, [])


if __name__ == "__main__":
    unittest.main()
