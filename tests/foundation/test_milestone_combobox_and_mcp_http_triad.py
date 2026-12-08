#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane 78B triad: milestone combobox + ``POST /mcp`` + BUILDQUEUE auto-refill.

Positive (+): ``POST /api/todo/milestone`` assigns a freetext milestone and
the last item leaving a milestone auto-deletes it from ``<datalist>`` and
filter pills; ``POST /mcp`` serves initialize/tools.list (11 tools)/tools.call
over HTTP; the rendered TODO section carries the datalist, combobox inputs,
static pills, and the filter bar.

Negative (-): invalid slugs and unknown titles/lines fail closed ``400``
without touching ``TODO.md``; malformed MCP JSON is ``400`` and unknown
methods are ``-32601``.

Regression: ``file://`` mode hides ``.todo-ms-input`` (CSS default +
``data-live`` gate, zero network calls) and shows ``.todo-ms-static``; the
inline JS lints clean via ``check_dashboard_js``.
"""

import json
import os
import sys
import tempfile
import threading
import time
import unittest
import urllib.request
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))

import cockpit_server  # noqa: E402
from cockpit_server import CockpitState  # noqa: E402

MINI_TODO = """# Test TODO

## Test Section

- [ ] **Alpha widget** `[id:alpha] [milestone:alpha.2] [P1]`
- [ ] **Beta gadget** `[id:beta] [milestone:beta.1] [P2]`
- [ ] **Plain thing** `[id:plain]`

## Other Section

- [x] **Done track** `[id:done1]`
"""

MINI_QUEUE = """# Test Queue

Prose that must survive every mutation.

## Queued

- [ ] **bq job one** `[id:bq-001] [P1] [host:any] [timeout:60s] [cmd:echo one]`

## Standing Auto-Refill

## Completed (Recent)

- [x] **bq job old** `[id:bq-000] [P1] [host:any] [timeout:60s] [cmd:echo old] [rc:0]`
"""


def _post(base, path, payload=None, raw=None, ctype="application/json"):
    data = raw if raw is not None else json.dumps(payload).encode()
    req = urllib.request.Request(base + path, data=data, method="POST",
                                 headers={"Content-Type": ctype})
    try:
        with urllib.request.urlopen(req, timeout=20) as resp:
            return resp.status, resp.read()
    except urllib.error.HTTPError as exc:
        return exc.code, exc.read()


def _get(base, path):
    with urllib.request.urlopen(base + path, timeout=20) as resp:
        return resp.status, resp.read()


class Lane78bTriad(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="lane78b-")
        self.root = Path(self.tmp.name)
        (self.root / "TODO.md").write_text(MINI_TODO, encoding="utf-8")
        (self.root / "BUILDQUEUE.md").write_text(MINI_QUEUE,
                                                 encoding="utf-8")
        (self.root / "docs" / "reports").mkdir(parents=True)
        self._saved_env = dict(os.environ)
        os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = str(
            self.root / "remote-queue.json")
        os.environ["JVM_GHC_BUILDQUEUE_RUNTIME"] = str(
            self.root / "buildqueue-runtime.json")
        # Restore even when the server setup below raises (tearDown
        # never runs then): cleanups run LIFO, so clear() runs first.
        self.addCleanup(os.environ.update, self._saved_env)
        self.addCleanup(os.environ.clear)
        with open(self.root / "buildqueue-runtime.json", "w",
                  encoding="utf-8") as fh:
            json.dump({"running": {
                "bq-run-9": {"host": "aarch64-darwin-3.lan",
                             "label": "running job nine"}}}, fh)
        self.state = CockpitState(self.root, dispatch_queue=False,
                                  no_tmux_feedback=True)
        # Keep the milestone POST hermetic: skip the background full
        # dashboard refresh (it targets the throwaway repo root).
        self._real_refresh = cockpit_server.request_refresh
        cockpit_server.request_refresh = lambda state: True
        from http.server import ThreadingHTTPServer
        cockpit_server.CockpitHandler.state = self.state
        self.server = ThreadingHTTPServer(
            ("127.0.0.1", 0), cockpit_server.CockpitHandler)
        self.base = ("http://127.0.0.1:%d"
                     % self.server.server_address[1])
        self.thread = threading.Thread(target=self.server.serve_forever,
                                       kwargs={"poll_interval": 0.05},
                                       daemon=True)
        self.thread.start()
        cockpit_server._refresh_queue_snapshot(self.state)

    def tearDown(self):
        try:
            self.server.shutdown()
            self.server.server_close()
            self.thread.join(timeout=10)
            cockpit_server.request_refresh = self._real_refresh
        finally:
            # Env restore must run even when server teardown raises,
            # or the stripped vars leak (and a cleared PATH breaks
            # every later subprocess, e.g. ``git worktree list``).
            os.environ.clear()
            os.environ.update(self._saved_env)
        self.tmp.cleanup()

    # -- positive (+) --------------------------------------------------------

    def test_milestone_assign_and_autodelete(self):
        status, body = _post(self.base, "/api/todo/milestone",
                             {"title": "Beta gadget",
                              "milestone": "beta.1"})
        self.assertEqual(status, 200, body)
        data = json.loads(body)
        self.assertEqual(
            data, {"ok": True, "milestone": "beta.1",
                   "milestones": ["alpha.2", "beta.1"]})
        status, body = _post(self.base, "/api/todo/milestone",
                             {"title": "Plain thing",
                              "milestone": "alpha.2"})
        self.assertEqual(status, 200, body)
        # Move the last item off beta.1 back to ""/undecided.
        status, body = _post(self.base, "/api/todo/milestone",
                             {"title": "Beta gadget", "milestone": ""})
        self.assertEqual(status, 200, body)
        data = json.loads(body)
        self.assertEqual(data["milestone"], "undecided")
        self.assertEqual(data["milestones"], ["alpha.2"])
        text = (self.root / "TODO.md").read_text(encoding="utf-8")
        self.assertNotIn("[milestone:beta.1]", text)
        self.assertIn("[milestone:alpha.2]", text)

    def test_milestone_line_fallback_and_render_autodelete(self):
        lines = (self.root / "TODO.md").read_text(
            encoding="utf-8").splitlines()
        plain_line = next(i + 1 for i, ln in enumerate(lines)
                          if "Plain thing" in ln)
        status, body = _post(self.base, "/api/todo/milestone",
                             {"line": plain_line, "milestone": "gamma.9"})
        self.assertEqual(status, 200, body)
        self.assertEqual(json.loads(body)["milestone"], "gamma.9")
        from render_project_dashboard import (
            collect_todo, render_open_todos)
        ctx = {"todo": collect_todo(self.root)}
        section = render_open_todos(ctx)
        self.assertIn('id="todo-milestones-list"', section)
        self.assertIn("<option value=\"gamma.9\">", section)
        self.assertIn("data-ms-filter=\"gamma.9\"", section)
        self.assertIn("class=\"todo-ms-input\"", section)
        self.assertIn("todo-ms-static", section)
        self.assertIn('data-todo-line="%d"' % plain_line, section)
        # Clearing the only gamma.9 item auto-deletes it everywhere.
        status, _ = _post(self.base, "/api/todo/milestone",
                          {"title": "Plain thing",
                           "milestone": "undecided"})
        self.assertEqual(status, 200)
        section2 = render_open_todos({"todo": collect_todo(self.root)})
        self.assertNotIn("gamma.9", section2)
        self.assertIn('data-ms-filter="undecided"', section2)

    def test_mcp_initialize_list_call_over_http(self):
        status, body = _post(self.base, "/mcp",
                             {"jsonrpc": "2.0", "id": 1,
                              "method": "initialize", "params": {}})
        self.assertEqual(status, 200, body)
        data = json.loads(body)
        self.assertEqual(data["result"]["serverInfo"]["name"],
                         "jvm-ghc-controller")
        status, body = _post(self.base, "/mcp",
                             {"jsonrpc": "2.0", "id": 2,
                              "method": "tools/list", "params": {}})
        self.assertEqual(status, 200, body)
        tools = json.loads(body)["result"]["tools"]
        self.assertEqual(len(tools), 11)
        names = {t["name"] for t in tools}
        self.assertTrue({"buildqueue_list", "buildqueue_enqueue",
                         "buildqueue_cancel", "buildqueue_hosts",
                         "buildqueue_auto_refill", "todo_list",
                         "todo_set_milestone", "todo_add_item",
                         "todo_add_step", "todo_check_step",
                         "todo_set_deps"} <= names)
        status, body = _post(self.base, "/mcp",
                             {"jsonrpc": "2.0", "id": 3,
                              "method": "tools/call",
                              "params": {"name": "buildqueue_list",
                                         "arguments": {}}})
        self.assertEqual(status, 200, body)
        queued = json.loads(json.loads(body)["result"]["content"][0]["text"])
        self.assertIn("bq-001", [j["id"] for j in queued["queued"]])
        status, body = _post(self.base, "/mcp",
                             {"jsonrpc": "2.0", "id": 4,
                              "method": "tools/call",
                              "params": {"name": "todo_list",
                                         "arguments": {}}})
        self.assertEqual(status, 200, body)
        # A notification returns 204 No Content.
        status, body = _post(self.base, "/mcp",
                             {"jsonrpc": "2.0",
                              "method": "notifications/initialized",
                              "params": {}})
        self.assertEqual(status, 204, body)
        self.assertEqual(body, b"")

    def test_queue_reflects_buildqueue_ground_truth(self):
        status, body = _get(self.base, "/api/queue")
        self.assertEqual(status, 200)
        snap = json.loads(body)
        queued_ids = [r["id"] for r in snap["queued"]]
        recent_ids = [r["id"] for r in snap["recent"]]
        running_ids = [r["id"] for r in snap["running"]]
        self.assertIn("bq-001", queued_ids)
        self.assertIn("bq-000", recent_ids)
        self.assertIn("bq-run-9", running_ids)
        status, frag = _get(self.base, "/partials/queue")
        self.assertEqual(status, 200)
        # The partial renders human labels (ids only ride the cancel
        # button); the JSON snapshot above already pinned the ids.
        for label in ("bq job one", "bq job old", "running job nine"):
            self.assertIn(label, frag.decode("utf-8"))

    # -- negative (-) --------------------------------------------------------

    def test_milestone_rejections_leave_todo_untouched(self):
        before = (self.root / "TODO.md").read_bytes()
        for bad in ("bad space", "../evil", "x" * 33, "[cmd:evil]"):
            status, _ = _post(self.base, "/api/todo/milestone",
                              {"title": "Alpha widget", "milestone": bad})
            self.assertEqual(status, 400, bad)
        status, _ = _post(self.base, "/api/todo/milestone",
                          {"title": "No Such Item", "milestone": "alpha.2"})
        self.assertEqual(status, 400)
        status, _ = _post(self.base, "/api/todo/milestone",
                          {"line": 9999, "milestone": "alpha.2"})
        self.assertEqual(status, 400)
        status, _ = _post(self.base, "/api/todo/milestone",
                          {"title": "Alpha widget"})
        self.assertEqual(status, 400)
        self.assertEqual((self.root / "TODO.md").read_bytes(), before)

    def test_mcp_rejections(self):
        status, _ = _post(self.base, "/mcp", raw=b"{not json",
                          ctype="application/json")
        self.assertEqual(status, 400)
        status, body = _post(self.base, "/mcp",
                             {"jsonrpc": "2.0", "id": 7,
                              "method": "bogus/method", "params": {}})
        self.assertEqual(status, 200, body)
        self.assertEqual(json.loads(body)["error"]["code"], -32601)
        status, body = _post(self.base, "/mcp",
                             {"jsonrpc": "2.0", "id": 8,
                              "method": "tools/call",
                              "params": {"name": "no_such_tool",
                                         "arguments": {}}})
        self.assertEqual(status, 200, body)
        self.assertEqual(json.loads(body)["error"]["code"], -32602)

    # -- regression ----------------------------------------------------------

    def test_file_mode_hides_combobox_and_js_lints_clean(self):
        import render_project_dashboard as rpd
        self.assertEqual(
            rpd._infer_open_todo_milestone("Post-alpha.1 Wave 2 Distant",
                                           "- [ ] **Foo**"),
            "undecided")
        section = rpd.render_open_todos(
            {"todo": rpd.collect_todo(self.root)})
        self.assertIn('id="todo-milestones-list"', section)
        self.assertIn('class="todo-ms-input"', section)
        self.assertIn("todo-ms-static", section)
        # file:// default: combobox hidden, static pill shown; live only
        # under [data-live="1"] (zero network calls without the attribute:
        # send() returns before fetch when data-live is absent).
        self.assertIn(".todo-ms-input { display: none;", rpd.CSS)
        self.assertIn('[data-live="1"] .todo-ms-input', rpd.CSS)
        self.assertIn('[data-live="1"] .todo-ms-static', rpd.CSS)
        self.assertIn("getAttribute('data-live')!=='1')return", rpd.JS)
        from check_dashboard_js import lint_html_js
        shell = ("<html><head><style>" + rpd.CSS + "</style></head><body>"
                 + section + "<script>" + rpd.JS + "</script>"
                 + "</body></html>")
        self.assertEqual(lint_html_js(shell, label="lane78b-shell"), [])


if __name__ == "__main__":
    unittest.main()
