#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane 79 triad: BUILDQUEUE.md ground truth + auto-refill + controller MCP.

Positive (+): queue parses/validates, enqueue->list->complete round-trip
preserves prose, refill prefers explicit P0>P1>P2 then standing rules and
skips hot darwin-1, all 11 MCP tools work end-to-end (incl. stdio loop).

Negative (-): bad method/tool/params fail closed without touching files.

Regression: real repo TODO.md parses with zero errors; BUILDQUEUE.md validates.
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO = os.path.dirname(
    os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
)
SCRIPTS = os.path.join(REPO, "scripts")
sys.path.insert(0, SCRIPTS)

import buildqueue
import controller_mcp
from buildqueue import QueueError
from controller_mcp import TodoError


def _write_json(path, obj):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as fh:
        json.dump(obj, fh)


def _fixture_reports(root, perf_age_h=100.0, stock_age_h=100.0,
                     stackage_pending=True, flagship_pending=True):
    rep = os.path.join(root, "docs", "reports")
    now = buildqueue._utcnow()
    old_perf = (now - buildqueue.datetime.timedelta(hours=perf_age_h)).strftime(
        "%Y-%m-%dT%H:%M:%SZ"
    )
    old_stock = (now - buildqueue.datetime.timedelta(hours=stock_age_h)).isoformat()
    _write_json(os.path.join(rep, "perf-history.json"),
                {"snapshots": [{"id": "s1", "timestamp": old_perf}]})
    cells = {}
    if stackage_pending:
        cells["Foo\x00ghc-ng-ncg"] = {"status": "PENDING"}
    else:
        cells["Foo\x00ghc-ng-ncg"] = {"status": "PASS"}
    _write_json(os.path.join(rep, "stackage-matrix-runs.json"), {"cells": cells})
    _write_json(
        os.path.join(rep, "flagship-apps-status.json"),
        {"apps": [{"name": "cabal-install",
                   "status": "probed-pass" if flagship_pending else "pass"}]},
    )
    _write_json(os.path.join(rep, "ghc-stock-runtests.json"),
                {"generated_at_utc": old_stock})
    _write_json(os.path.join(rep, "project-live-remotes.json"), {
        "probed": True,
        "hosts": [
            {"host": "aarch64-darwin-1.lan", "state": "idle", "loadavg": 1.0},
            {"host": "aarch64-darwin-3.lan", "state": "idle"},
            {"host": "aarch64-darwin-4.lan", "state": "busy"},
            {"host": "aarch64-darwin-5.lan", "state": "idle"},
        ],
    })


MINI_QUEUE = """# Mini Queue

Some prose that must survive every mutation.

## Queued

- [ ] **low job** `[id:q-low] [P2] [host:any] [timeout:60s] [cmd:echo low]`
- [ ] **high job** `[id:q-high] [P0] [host:any] [timeout:60s] [cmd:echo high]`
- [ ] **mid job** `[id:q-mid] [P1] [host:any] [timeout:60s] [cmd:echo mid]`
- [ ] **pinned job** `[id:q-pin] [P0] [host:aarch64-darwin-4.lan] [timeout:60s] [cmd:echo pin]`

## Standing Auto-Refill

- [ ] **perf-freshness** — prose here.
  `[rule:perf-freshness] [host:aarch64-darwin-3.lan] [cooldown:8h] [priority:P1] [timeout:3600s] [preset:perf-freshness-snapshot]`
- [ ] **stackage-next-shard** — prose here.
  `[rule:stackage-next-shard] [host:any] [cooldown:15m] [priority:P1] [timeout:3600s] [preset:stackage-next-shard]`
- [ ] **flagship-next-app** — prose here.
  `[rule:flagship-next-app] [host:any] [cooldown:15m] [priority:P2] [timeout:3600s] [preset:flagship-next-app]`
- [ ] **stock-runtests-refresh** — prose here.
  `[rule:stock-runtests-refresh] [host:any] [cooldown:24h] [priority:P2] [timeout:3600s] [preset:stock-runtests-refresh]`

## Completed (Recent)

<!-- none yet -->
"""

MINI_TODO = """# Mini TODO

## Test Section

- [ ] **Alpha track** `[id:alpha] [milestone:m1] [P1]`
  - [ ] **Alpha step one** `[id:alpha-s1] [class:M] [est:30m]`
  - [x] **Alpha step two** `[id:alpha-s2] [class:L] [est:15m]`
- [ ] **Beta track** `[id:beta] [P2]`

## Other Section

- [x] **Done track** `[id:done1]`
"""


class Lane79Triad(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.mkdtemp(prefix="lane79-")
        self.repo = os.path.join(self.tmp, "repo")
        os.makedirs(self.repo)
        self.queue = os.path.join(self.repo, "BUILDQUEUE.md")
        self.todo = os.path.join(self.repo, "TODO.md")
        with open(self.queue, "w", encoding="utf-8") as fh:
            fh.write(MINI_QUEUE)
        with open(self.todo, "w", encoding="utf-8") as fh:
            fh.write(MINI_TODO)
        _fixture_reports(self.repo)
        self.runtime = os.path.join(self.tmp, "runtime.json")
        self._old_rt = os.environ.get("JVM_GHC_BUILDQUEUE_RUNTIME")
        os.environ["JVM_GHC_BUILDQUEUE_RUNTIME"] = self.runtime

    def tearDown(self):
        if self._old_rt is None:
            os.environ.pop("JVM_GHC_BUILDQUEUE_RUNTIME", None)
        else:
            os.environ["JVM_GHC_BUILDQUEUE_RUNTIME"] = self._old_rt
        shutil.rmtree(self.tmp, ignore_errors=True)

    # -- Positive (+) ----------------------------------------------------

    def test_real_buildqueue_validates(self):
        self.assertEqual(buildqueue.validate_queue(
            os.path.join(REPO, "BUILDQUEUE.md")), [])

    def test_enqueue_list_complete_round_trip_preserves_prose(self):
        with open(self.queue, encoding="utf-8") as fh:
            before = fh.readlines()
        job = buildqueue.enqueue(
            "round trip job", cmd="echo hello", priority="P1",
            host="any", timeout_s=600, job_id="q-rt",
            queue_path=self.queue, runtime_path=self.runtime,
        )
        self.assertEqual(job["id"], "q-rt")
        state = buildqueue.list_state(self.queue, self.runtime)
        self.assertIn("q-rt", [j["id"] for j in state["queued"]])
        done = buildqueue.complete(
            "q-rt", host="aarch64-darwin-3.lan", rc=0, dur="90s",
            finished="2026-11-29T00:00:00Z",
            queue_path=self.queue, runtime_path=self.runtime,
        )
        self.assertEqual(done["rc"], 0)
        with open(self.queue, encoding="utf-8") as fh:
            after = fh.readlines()

        def _unmanaged(lines):
            out = []
            section = None
            for ln in lines:
                hm = buildqueue.HEADING_RE.match(ln.strip())
                if hm and hm.group(1) == "##":
                    section = hm.group(2).strip()
                if section in ("Queued", "Completed (Recent)") and \
                        buildqueue._parse_checkbox(ln, 0):
                    continue
                out.append(ln)
            return out

        self.assertEqual(_unmanaged(before), _unmanaged(after))
        self.assertEqual(buildqueue.validate_queue(self.queue), [])
        state = buildqueue.list_state(self.queue, self.runtime)
        self.assertEqual([j["id"] for j in state["completed"]], ["q-rt"])
        self.assertEqual(state["completed"][0]["finished"], "2026-11-29T00:00:00Z")

    def test_refill_prefers_explicit_priority_then_standing(self):
        first = buildqueue.pick_next_for_host(
            "aarch64-darwin-3.lan", queue_path=self.queue,
            runtime_path=self.runtime, repo_root=self.repo)
        self.assertEqual(first["id"], "q-high")  # P0 beats P1/P2
        other = buildqueue.pick_next_for_host(
            "aarch64-darwin-5.lan", queue_path=self.queue,
            runtime_path=self.runtime, repo_root=self.repo)
        self.assertEqual(other["id"], "q-high")  # host:any is eligible
        darwin4 = buildqueue.pick_next_for_host(
            "aarch64-darwin-4.lan", queue_path=self.queue,
            runtime_path=self.runtime, repo_root=self.repo)
        self.assertEqual(darwin4["id"], "q-high")  # FIFO among P0
        # Host affinity: q-pin is only for darwin-4; darwin-3 never sees it first.
        self.assertNotEqual(darwin4["id"], "q-pin")

    def test_refill_falls_back_to_standing_when_empty(self):
        empty = os.path.join(self.repo, "EMPTYQUEUE.md")
        shutil.copy(self.queue, empty)
        for jid in ("q-low", "q-high", "q-mid", "q-pin"):
            buildqueue.cancel(jid, queue_path=empty, runtime_path=self.runtime)
        pick = buildqueue.pick_next_for_host(
            "aarch64-darwin-3.lan", queue_path=empty,
            runtime_path=self.runtime, repo_root=self.repo)
        self.assertIsNotNone(pick)
        self.assertEqual(pick["rule"], "perf-freshness")  # first applicable rule
        self.assertEqual(pick["host"], "aarch64-darwin-3.lan")
        state = buildqueue.list_state(empty, self.runtime)
        self.assertEqual(len(state["queued"]), 1)  # synthesized + persisted
        self.assertEqual(buildqueue.validate_queue(empty), [])

    def test_refill_skips_hot_darwin1(self):
        self.assertIsNone(buildqueue.pick_next_for_host(
            "aarch64-darwin-1.lan", loadavg=6.0, queue_path=self.queue,
            runtime_path=self.runtime, repo_root=self.repo))
        self.assertIsNone(buildqueue.pick_next_for_host(
            "aarch64-darwin-1.lan", loadavg=9.5, queue_path=self.queue,
            runtime_path=self.runtime, repo_root=self.repo))
        ok = buildqueue.pick_next_for_host(
            "aarch64-darwin-1.lan", loadavg=5.9, queue_path=self.queue,
            runtime_path=self.runtime, repo_root=self.repo)
        self.assertIsNotNone(ok)

    def test_auto_refill_dry_run_and_persist(self):
        remotes = os.path.join(self.repo, "docs", "reports",
                               "project-live-remotes.json")
        res = buildqueue.auto_refill(
            remotes, self.queue, self.runtime, self.repo, dry_run=True)
        self.assertTrue(res["dry_run"])
        self.assertIn("aarch64-darwin-3.lan", res["picks"])
        self.assertNotIn("aarch64-darwin-4.lan", res["picks"])  # busy host skipped
        self.assertEqual(len(buildqueue.parse_queue_file(self.queue)["queued"]), 4)
        empty = os.path.join(self.repo, "EMPTY2.md")
        shutil.copy(self.queue, empty)
        for jid in ("q-low", "q-high", "q-mid", "q-pin"):
            buildqueue.cancel(jid, queue_path=empty, runtime_path=self.runtime)
        res2 = buildqueue.auto_refill(
            remotes, empty, self.runtime, self.repo, dry_run=False)
        self.assertFalse(res2["dry_run"])
        self.assertIsNotNone(res2["picks"]["aarch64-darwin-3.lan"])
        self.assertGreaterEqual(
            len(buildqueue.parse_queue_file(empty)["queued"]), 1)

    def test_mcp_initialize_and_tools_list(self):
        resp = controller_mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 1, "method": "initialize"}, self.repo)
        self.assertEqual(resp["result"]["protocolVersion"], "2024-11-05")
        self.assertIn("tools", resp["result"]["capabilities"])
        notif = controller_mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "method": "notifications/initialized"}, self.repo)
        self.assertIsNone(notif)
        resp = controller_mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 2, "method": "tools/list"}, self.repo)
        tools = resp["result"]["tools"]
        self.assertEqual(len(tools), 11)
        names = [t["name"] for t in tools]
        for want in ("buildqueue_list", "buildqueue_enqueue", "buildqueue_cancel",
                     "buildqueue_hosts", "buildqueue_auto_refill", "todo_list",
                     "todo_set_milestone", "todo_add_item", "todo_add_step",
                     "todo_check_step", "todo_set_deps"):
            self.assertIn(want, names)
        for t in tools:  # every tool carries a valid JSON-Schema inputSchema
            schema = t["inputSchema"]
            self.assertEqual(schema["type"], "object")
            self.assertIsInstance(schema.get("properties", {}), dict)
            for req in schema.get("required", []):
                self.assertIn(req, schema["properties"])

    def _call(self, name, args, req_id=10):
        resp = controller_mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": req_id, "method": "tools/call",
             "params": {"name": name, "arguments": args}}, self.repo)
        self.assertNotIn("error", resp, msg=f"{name}: {resp}")
        return json.loads(resp["result"]["content"][0]["text"])

    def test_mcp_buildqueue_and_todo_tools_end_to_end(self):
        out = self._call("buildqueue_enqueue",
                         {"title": "mcp job", "cmd": "echo mcp",
                          "priority": "P1", "host": "any", "timeout_s": 300})
        self.assertEqual(out["id"], "bq-001")
        listed = self._call("buildqueue_list", {})
        self.assertIn("bq-001", [j["id"] for j in listed["queued"]])
        hosts = self._call("buildqueue_hosts", {})
        self.assertTrue(hosts["probed"])
        self.assertEqual(len(hosts["hosts"]), 4)
        dry = self._call("buildqueue_auto_refill", {"dry_run": True})
        self.assertIn("aarch64-darwin-3.lan", dry["picks"])
        cancelled = self._call("buildqueue_cancel", {"job_id": "bq-001"})
        self.assertEqual(cancelled["id"], "bq-001")

        added = self._call("todo_add_item",
                           {"section": "Test Section", "title": "Gamma track",
                            "milestone": "m2", "priority": "P0", "item_id": "gamma"})
        self.assertEqual(added["id"], "gamma")
        step = self._call("todo_add_step",
                          {"parent_title_or_id": "gamma", "step_title": "Gamma step",
                           "step_id": "gamma-s1", "resource_class": "M", "est_min": 45})
        self.assertEqual(step["id"], "gamma-s1")
        checked = self._call("todo_check_step",
                             {"parent_title_or_id": "gamma",
                              "step_title_or_id": "gamma-s1", "done": True})
        self.assertTrue(checked["done"])
        listed = self._call("todo_list", {"milestone": "m2", "include_done": True})
        self.assertEqual(listed["count"], 1)
        self.assertEqual(listed["items"][0]["completion_pct"], 100.0)
        ms = self._call("todo_set_milestone",
                        {"title_or_id": "gamma", "milestone": "m3"})
        self.assertEqual(ms["milestone"], "m3")
        cleared = self._call("todo_set_milestone",
                             {"title_or_id": "gamma", "milestone": "undecided"})
        self.assertIsNone(cleared["milestone"])
        deps = self._call("todo_set_deps",
                          {"item_or_step_id": "gamma-s1", "deps": ["alpha-s1"]})
        self.assertEqual(deps["deps"], ["alpha-s1"])

    def test_mcp_stdio_subprocess_round_trip(self):
        reqs = "\n".join([
            json.dumps({"jsonrpc": "2.0", "id": 1, "method": "initialize"}),
            json.dumps({"jsonrpc": "2.0", "id": 2, "method": "tools/list"}),
            json.dumps({"jsonrpc": "2.0", "id": 3, "method": "tools/call",
                        "params": {"name": "todo_list", "arguments": {}}}),
            json.dumps({"jsonrpc": "2.0", "id": 4, "method": "bogus"}),
        ]) + "\n"
        proc = subprocess.run(
            [sys.executable, os.path.join(SCRIPTS, "controller_mcp.py")],
            input=reqs, capture_output=True, text=True, timeout=120,
            cwd=REPO,
        )
        self.assertEqual(proc.returncode, 0, msg=proc.stderr)
        lines = [ln for ln in proc.stdout.splitlines() if ln.strip()]
        self.assertEqual(len(lines), 4)
        init = json.loads(lines[0])
        self.assertIn("protocolVersion", init["result"])
        tools = json.loads(lines[1])
        self.assertEqual(len(tools["result"]["tools"]), 11)
        listed = json.loads(lines[2])
        payload = json.loads(listed["result"]["content"][0]["text"])
        self.assertGreater(payload["count"], 0)  # real repo TODO.md
        err = json.loads(lines[3])
        self.assertEqual(err["error"]["code"], -32601)

    # -- Negative (-) ------------------------------------------------------

    def _snapshot(self):
        with open(self.queue, "rb") as fh:
            q = fh.read()
        with open(self.todo, "rb") as fh:
            t = fh.read()
        return q, t

    def _assert_unmodified(self, before):
        with open(self.queue, "rb") as fh:
            self.assertEqual(fh.read(), before[0])
        with open(self.todo, "rb") as fh:
            self.assertEqual(fh.read(), before[1])

    def test_invalid_method_and_unknown_tool(self):
        before = self._snapshot()
        resp = controller_mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 1, "method": "nope"}, self.repo)
        self.assertEqual(resp["error"]["code"], -32601)
        resp = controller_mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 2, "method": "tools/call",
             "params": {"name": "nope_tool", "arguments": {}}}, self.repo)
        self.assertEqual(resp["error"]["code"], -32602)
        self._assert_unmodified(before)

    def test_invalid_enqueue_params_fail_closed(self):
        before = self._snapshot()
        for args in (
            {"title": "bad prio", "cmd": "echo x", "priority": "P9"},
            {"title": "bad host", "cmd": "echo x", "host": "mars.lan"},
            {"title": "", "cmd": "echo x"},
            {"title": "no cmd"},
            {"title": "bad timeout", "cmd": "echo x", "timeout_s": 99999},
            {"title": "dup", "cmd": "echo x"},
        ):
            if args.get("title") == "dup":
                # duplicate ids are refused; clean up so the file is untouched
                buildqueue.enqueue(
                    "first", cmd="echo x", job_id="dup-1",
                    queue_path=self.queue, runtime_path=self.runtime)
                with self.assertRaises(QueueError):
                    buildqueue.enqueue(
                        "second", cmd="echo y", job_id="dup-1",
                        queue_path=self.queue, runtime_path=self.runtime)
                buildqueue.cancel("dup-1", queue_path=self.queue,
                                  runtime_path=self.runtime)
                continue
            resp = controller_mcp.handle_jsonrpc(
                {"jsonrpc": "2.0", "id": 8, "method": "tools/call",
                 "params": {"name": "buildqueue_enqueue", "arguments": args}},
                self.repo)
            self.assertEqual(resp["error"]["code"], -32602, msg=args)
        with self.assertRaises(QueueError):
            buildqueue.enqueue("t", cmd="echo x", priority="P5",
                               queue_path=self.queue, runtime_path=self.runtime)
        with self.assertRaises(QueueError):
            buildqueue.enqueue("t", cmd="echo x", host="nope",
                               queue_path=self.queue, runtime_path=self.runtime)
        with self.assertRaises(QueueError):
            buildqueue.enqueue("t", cmd="echo x", timeout_s=10**9,
                               queue_path=self.queue, runtime_path=self.runtime)
        with self.assertRaises(QueueError):
            buildqueue.enqueue("t", preset="no-such-preset",
                               queue_path=self.queue, runtime_path=self.runtime)
        self._assert_unmodified(before)

    def test_invalid_todo_params_fail_closed(self):
        before = self._snapshot()
        bad_calls = [
            ("todo_set_milestone",
             {"title_or_id": "alpha", "milestone": "bad slug!!"}),
            ("todo_add_item", {"section": "Test Section", "title": "Dup",
                               "item_id": "alpha"}),
            ("todo_add_step", {"parent_title_or_id": "nope", "step_title": "S"}),
            ("todo_check_step", {"parent_title_or_id": "alpha",
                                 "step_title_or_id": "nope-step"}),
            ("todo_set_deps", {"item_or_step_id": "nope-id", "deps": []}),
            ("todo_set_deps", {"item_or_step_id": "alpha", "deps": ["ghost"]}),
        ]
        for name, args in bad_calls:
            resp = controller_mcp.handle_jsonrpc(
                {"jsonrpc": "2.0", "id": 20, "method": "tools/call",
                 "params": {"name": name, "arguments": args}}, self.repo)
            self.assertEqual(resp["error"]["code"], -32602, msg=(name, args))
        self._assert_unmodified(before)

    def test_dependency_cycle_refused(self):
        self._call("todo_add_item",
                   {"section": "Test Section", "title": "Node A", "item_id": "node-a"})
        self._call("todo_add_item",
                   {"section": "Test Section", "title": "Node B", "item_id": "node-b"})
        self._call("todo_set_deps", {"item_or_step_id": "node-a", "deps": ["node-b"]})
        resp = controller_mcp.handle_jsonrpc(
            {"jsonrpc": "2.0", "id": 30, "method": "tools/call",
             "params": {"name": "todo_set_deps",
                        "arguments": {"item_or_step_id": "node-b",
                                      "deps": ["node-a"]}}}, self.repo)
        self.assertEqual(resp["error"]["code"], -32602)
        self.assertIn("cycle", resp["error"]["message"])
        with open(self.todo, encoding="utf-8") as fh:
            text = fh.read()
        # the first edge (node-a -> node-b) landed; the cyclic edge must not have
        self.assertIn("[deps:node-b]", text)
        self.assertNotIn("[deps:node-a]", text)
        parsed = controller_mcp.parse_todo_file(self.todo)
        graph = controller_mcp._dep_graph(parsed["items"])
        controller_mcp._check_no_cycle(graph)  # still acyclic

    # -- Regression --------------------------------------------------------

    def test_real_todo_parses_with_zero_errors(self):
        real = os.path.join(REPO, "TODO.md")
        out = controller_mcp.todo_list(real, include_done=True)
        self.assertGreater(out["count"], 0)
        self.assertIn("alpha.1", out["milestones"])


def _preset_segments(cmd):
    """Split a preset shell command on ``&&`` into segments.

    Returns a list of ``(kind, argv)`` where ``kind`` is ``"make"``
    (argv = target list) or ``"python"`` (argv after ``python3
    scripts/<name>.py``).  Anything else is ``("other", raw)``.
    """
    import shlex as _shlex

    segments = []
    for raw in cmd.split("&&"):
        argv = _shlex.split(raw.strip())
        if not argv:
            continue
        if argv[0] == "make":
            segments.append(("make", argv[1:]))
        elif (len(argv) >= 3 and argv[0] == "python3"
                and argv[1].startswith("scripts/")
                and argv[1].endswith(".py")):
            segments.append(("python", argv))
        else:
            segments.append(("other", argv))
    return segments


def _preset_python_argv(cmd):
    """``(script, args)`` pairs for every python segment of a preset."""
    out = []
    for kind, argv in _preset_segments(cmd):
        if kind == "python":
            out.append((argv[1], argv[2:]))
    return out


class PresetCliValidityTest(unittest.TestCase):
    """INV-QUAL-007 triad: every PRESETS command runs verbatim remotely.

    Regression (was exit 2, now valid): ``flagship-next-app`` lacked
    the required ``--check`` (the script prints help and exits 2
    without it); ``perf-freshness-snapshot`` lacked the required
    ``--out``; the stackage shard presets lacked a package selector
    (``--shard`` alone exits 2 with ``need one of --all, --packages,
    or --wave``); the ``stock`` presets drove the JVM-harness admitted
    controller (which knows no ``stock`` target) instead of the
    zero-Hadrian stock runners.

    Positive (``+``): every python segment names an existing
    ``scripts/*.py`` entry point and its flags parse with that
    script's real parser; the shard presets additionally pass the
    script's own ``--dry-run`` selection end to end.

    Negative (``-``): ``make`` chains order ``rts-build-fast`` before
    ``compiler-build-fast`` (enforced by
    ``scripts/jvm_module_build_fast.py``); ``stock``-named presets
    never route through ``ghc_testsuite_run.py``; the flagship script
    still refuses to run without ``--check``.
    """

    # -- Positive --------------------------------------------------------

    def test_every_python_segment_names_a_real_script(self):
        for name, cmd in buildqueue.PRESETS.items():
            for script, _args in _preset_python_argv(cmd):
                path = os.path.join(REPO, script)
                self.assertTrue(os.path.isfile(path),
                                msg=(name, script))
                self.assertTrue(script.startswith("scripts/"), msg=name)

    def test_python_segments_parse_with_real_parsers(self):
        import run_nofib as nofib_mod
        import run_native_vs_jvm_bench as bench_mod
        import run_stock_ghc_testsuite as stock_mod
        import run_upstream_runtests as runtests_mod
        import run_stackage_matrix as stackage_mod

        for name, cmd in buildqueue.PRESETS.items():
            for script, args in _preset_python_argv(cmd):
                base = os.path.basename(script)
                if base == "run_nofib.py":
                    parsed = nofib_mod.build_parser().parse_args(args)
                    self.assertIn(parsed.jvm, ("temurin", "graal"))
                elif base == "run_native_vs_jvm_bench.py":
                    parsed = bench_mod.build_parser().parse_args(args)
                    out = str(parsed.out)
                    self.assertTrue(os.path.isabs(out), msg=(name, out))
                    self.assertNotIn(REPO, os.path.realpath(out),
                                     msg=(name, out))
                elif base == "run_stock_ghc_testsuite.py":
                    parsed = stock_mod.parser().parse_args(args)
                    self.assertTrue(parsed.run, msg=name)
                elif base == "run_upstream_runtests.py":
                    parsed = runtests_mod.parse_args(args)
                    self.assertEqual(
                        runtests_mod.validate_variant_target(parsed.target),
                        parsed.target, msg=name)
                    runtests_mod.validate_way(
                        runtests_mod.normalize_way(parsed.way))
                elif base == "run_stackage_matrix.py":
                    # No parser builder: the parser lives in main(),
                    # whose ``--dry-run`` exercises parse, the
                    # ``--all``/``--shard`` validation, and selection
                    # with no side effects beyond stdout.
                    import io as _io2
                    from contextlib import redirect_stdout as _redir2
                    _buf = _io2.StringIO()
                    with _redir2(_buf):
                        self.assertEqual(
                            stackage_mod.main(args + ["--dry-run"]), 0,
                            msg=name)
                elif base == "run_flagship_real_builds.py":
                    self.assertIn("--check", args, msg=name)
                else:  # pragma: no cover - new script, extend the cases
                    self.fail("no parser pinned for preset script %r (%s)"
                              % (script, name))

    def test_stackage_shard_presets_select_end_to_end(self):
        # The script's own ``--dry-run`` exercises parse, the
        # ``--all``/``--shard`` validation, and package selection
        # without executing any build.
        for name in ("stackage-matrix-shard-1-4", "stackage-matrix-shard-2-4",
                     "stackage-next-shard"):
            cmd = buildqueue.PRESETS[name]
            for _script, args in _preset_python_argv(cmd):
                proc = subprocess.run(
                    [sys.executable, os.path.join(
                        REPO, "scripts", "run_stackage_matrix.py")]
                    + args + ["--dry-run"],
                    capture_output=True, text=True, cwd=REPO, timeout=300,
                    check=False)
                self.assertEqual(proc.returncode, 0, msg=(name, proc.stderr))
                self.assertIn("dry-run:", proc.stdout, msg=name)

    # -- Negative --------------------------------------------------------

    def test_make_chains_order_rts_before_compiler(self):
        for name, cmd in buildqueue.PRESETS.items():
            for kind, argv in _preset_segments(cmd):
                if kind != "make":
                    continue
                if ("rts-build-fast" in argv
                        and "compiler-build-fast" in argv):
                    self.assertLess(argv.index("rts-build-fast"),
                                    argv.index("compiler-build-fast"),
                                    msg=name)

    def test_stock_presets_use_zero_hadrian_stock_runners(self):
        for name, cmd in buildqueue.PRESETS.items():
            if "stock" not in name:
                continue
            scripts = [s for s, _a in _preset_python_argv(cmd)]
            self.assertTrue(scripts, msg=name)
            for script in scripts:
                self.assertNotIn("ghc_testsuite_run", script, msg=name)
                self.assertIn(os.path.basename(script),
                              ("run_upstream_runtests.py",
                               "run_stock_ghc_testsuite.py"),
                              msg=(name, script))

    def test_flagship_script_still_requires_check(self):
        # The preset carries ``--check`` because the script refuses to
        # run without it (help + exit 2, no side effects).
        import run_flagship_real_builds as flagship_mod
        import io as _io
        from contextlib import redirect_stdout as _redirect

        buf = _io.StringIO()
        with _redirect(buf):
            self.assertEqual(flagship_mod.main([]), 2)


class WrapBqCmdNixRegressionTest(unittest.TestCase):
    """Lane 89: remote presets run inside ``nix develop --offline``.

    Regression (was rc=1/2 in 4-17s): presets ran on a bare remote
    login shell without Nix ``ghc``/``javac``/``java``/``python3`` and
    without ``--hc``/``--ghc-src``. The wrapper must auto-``cd`` into
    the checkout, extend ``PATH`` with the Nix profile, prefer
    ``nix develop --offline`` (falling back to bare ``bash -lc`` when
    ``nix`` is absent), and keep ``PYTHONUNBUFFERED=1`` plus the
    ``REMOTE_QUEUE_DONE`` trailer.
    """

    def test_wrap_prefers_nix_develop_offline(self):
        wrapped = buildqueue._wrap_bq_cmd(
            "bq-001", "python3 scripts/run_nofib.py --speed fast",
            3600, "/tmp/jvm-ghc-events/builders/bq-001.log")
        self.assertIn("nix develop --offline", wrapped)
        self.assertIn("bash -lc", wrapped)  # bare fallback stays present

    def test_wrap_keeps_auto_cd_path_streaming_and_trailer(self):
        wrapped = buildqueue._wrap_bq_cmd(
            "bq-004", "make rts-build-fast", 60,
            "/tmp/jvm-ghc-events/builders/bq-004.log")
        self.assertIn("/private/tmp/jvm-ghc-pixel", wrapped)
        self.assertIn("/nix/var/nix/profiles/default/bin", wrapped)
        self.assertIn("export PYTHONUNBUFFERED=1;", wrapped)
        self.assertIn("REMOTE_QUEUE_DONE", wrapped)
        self.assertIn("id=bq-004", wrapped)

    def test_wrapped_stock_preset_parses_with_real_parser(self):
        import run_upstream_runtests as runtests_mod
        for _script, args in _preset_python_argv(
                buildqueue.PRESETS["stock-stable-ghc-delta-rca"]):
            parsed = runtests_mod.parse_args(args)
            self.assertEqual(parsed.target, "stock-stable-ghc")
            self.assertEqual(parsed.way, "normal")
            self.assertEqual(parsed.threads, 4)
            self.assertTrue(parsed.hc)  # no longer bare: never rc=1
            self.assertTrue(parsed.ghc_src)


if __name__ == "__main__":
    unittest.main()
