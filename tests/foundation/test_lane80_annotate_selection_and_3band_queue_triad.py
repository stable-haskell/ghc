#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 80 INV-QUAL-007 triad: deferred reload, select-to-annotate, 3-band queue.

Positive (+):
- POST /api/feedback with ``selected_text`` logs ``selected_text`` to the
  JSONL sink (capped at 240 chars) and includes ``sel="..."`` in the
  formatted ``[COCKPIT FEEDBACK | ...]`` tmux message.
- ``queue_partial_html()`` and ``render_queue_panel()`` render all 3 bands
  in exact order (``Waiting (Queued)`` < ``Active (Running)`` <
  ``Last 5 Completed``), cap ``Last 5 Completed`` at 5 even with 12 recent
  items, order waiting jobs ``P0 > P1 > P2``, and render
  ``failed (rc=124)`` / ``done (rc=0)`` explicitly.
- All 7 rendered dashboards carry ``#annotateSelBtn`` select-to-annotate
  logic and ``isBusy()`` / ``__cockpitPendingReload`` reload deferral.

Negative (-):
- ``file://`` mode triggers zero network calls, zero ``#annotateSelBtn``
  activation (guarded before the pill code, pill requires
  ``data-live="1"``), and zero emoji across CSS/JS/all 7 dashboards.
- Empty/whitespace/non-string ``selected_text`` is omitted cleanly (no
  ``selected_text`` key in JSONL, no empty ``sel=""`` noise in messages).

Regression:
- ``test_dashboard_chrome_triad``,
  ``test_cockpit_annotate_and_smooth_nav_triad`` (fast tests),
  ``check_all_dashboards.py``, and ``check_dashboard_js.py`` stay green.
"""

from __future__ import annotations

import importlib.util
import json
import os
import re
import socket
import subprocess
import sys
import tempfile
import threading
import time
import unittest
import urllib.error
import urllib.request
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
REPORTS = REPO / "docs" / "reports"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


cockpit = _load("cockpit_server")
chrome = _load("dashboard_chrome")
render = _load("render_project_dashboard")

PAGES = (
    ("project", "project-dashboard.html"),
    ("perf", "perf-dashboard.html"),
    ("testsuite", "testsuite-pixel-normal.html"),
    ("estimation", "estimation-dashboard.html"),
    ("flagship", "flagship-dashboard.html"),
    ("stackage", "stackage-dashboard.html"),
    ("guide", "ghc-ng-architecture.html"),
)

_EMOJI_RE = re.compile(
    "["
    "\U0001F000-\U0001FAFF"
    "\u2600-\u27BF"
    "\u2B00-\u2BFF"
    "\uFE0F"
    "\u200D"
    "]"
)
_EXTERNAL_TAG_RE = re.compile(
    r"<(?:link[^>]+href|script[^>]+src)\s*=\s*[\"']https?://", re.IGNORECASE
)


def _read(page_file: str) -> str:
    return (REPORTS / page_file).read_text(encoding="utf-8")


def _serve(**kwargs):
    kwargs.setdefault("watch", False)
    kwargs.setdefault("dispatch_queue", False)
    kwargs.setdefault("no_tmux_feedback", True)
    server, stop = cockpit.build_server(REPO, 0, **kwargs)
    port = server.server_address[1]
    thread = threading.Thread(
        target=server.serve_forever, kwargs={"poll_interval": 0.05},
        daemon=True)
    thread.start()
    deadline = time.time() + 10.0
    while time.time() < deadline:
        try:
            with socket.create_connection(("127.0.0.1", port), timeout=1):
                break
        except OSError:
            time.sleep(0.05)
    return server, stop, thread, port


def _stop(server, stop, thread) -> None:
    try:
        stop.set()
        server.shutdown()
        thread.join(timeout=10)
    finally:
        server.server_close()


def _http(port: int, path: str, *, method: str = "GET",
          body: bytes | None = None,
          headers: dict | None = None):
    url = f"http://127.0.0.1:{port}{path}"
    req = urllib.request.Request(url, data=body, method=method,
                                 headers=headers or {})
    try:
        with urllib.request.urlopen(req, timeout=15) as resp:
            return (resp.status, resp.read(),
                    resp.headers.get("Content-Type", ""))
    except urllib.error.HTTPError as exc:
        return (exc.code, exc.read(), "")


def _lane80_queue() -> dict:
    recent = []
    for i in range(12):
        if i % 3 == 0:
            recent.append({"id": "job-r%02d" % i, "label": "recent-%02d" % i,
                           "host": "h%d.lan" % i, "status": "done",
                           "priority": "P1", "rc": 0, "elapsed_s": 61})
        elif i % 3 == 1:
            recent.append({"id": "job-r%02d" % i, "label": "recent-%02d" % i,
                           "host": "h%d.lan" % i, "status": "failed",
                           "priority": "P1", "rc": 124, "elapsed_s": 62})
        else:
            recent.append({"id": "job-r%02d" % i, "label": "recent-%02d" % i,
                           "host": "h%d.lan" % i, "status": "cancelled",
                           "priority": "P1", "rc": 130, "elapsed_s": 63})
    return {
        "counts": {"queued": 3, "running": 1, "done": 9,
                   "failed": 2, "cancelled": 1},
        "queued": [
            {"id": "job-w2", "label": "wait-p2", "host": "a.lan",
             "status": "queued", "priority": "P2", "rc": None,
             "elapsed_s": 5},
            {"id": "job-w1", "label": "wait-p1", "host": "a.lan",
             "status": "queued", "priority": "P1", "rc": None,
             "elapsed_s": 6},
            {"id": "job-w0", "label": "wait-p0", "host": "a.lan",
             "status": "queued", "priority": "P0", "rc": None,
             "elapsed_s": 7},
        ],
        "running": [
            {"id": "job-a0", "label": "active-job", "host": "b.lan",
             "status": "running", "priority": "P0", "rc": None,
             "elapsed_s": 75},
        ],
        "recent": recent,
    }


class Lane80PositiveTest(unittest.TestCase):
    """Positive (+): selected_text delivery, 3-band queue, chrome tokens."""

    def test_feedback_selected_text_logged_and_messaged(self) -> None:
        fd, sink = tempfile.mkstemp(prefix="feedback-lane80-",
                                    suffix=".jsonl")
        os.close(fd)
        old = os.environ.get("JVM_GHC_FEEDBACK_JSONL")
        calls: list[list[str]] = []
        real_run = subprocess.run

        def _fake_run(cmd, **kwargs):
            calls.append(list(cmd))
            result = mock.Mock()
            result.returncode = 0
            return result

        server, stop, thread, port = _serve(no_tmux_feedback=False)
        # Set only after the server is up: a raising _serve must not
        # leave the var mutated with no try/finally entered yet.
        os.environ["JVM_GHC_FEEDBACK_JSONL"] = sink
        try:
            long_sel = "s" * 300
            payload = {"page": "project-dashboard.html",
                       "selector": "div#gantt-tip",
                       "text_snippet": "gantt looks off",
                       "attrs": {"id": "gantt-tip"},
                       "note": "nudge the bar left",
                       "selected_text": long_sel,
                       "url": "http://127.0.0.1/x/project-dashboard.html",
                       "viewport": "1440x900",
                       "gantt": "zoom=1 scroll=0,0"}
            with mock.patch.object(cockpit.subprocess, "run",
                                   side_effect=_fake_run):
                with mock.patch.object(cockpit.time, "sleep",
                                       return_value=None):
                    status, body, _ = _http(
                        port, "/api/feedback", method="POST",
                        body=json.dumps(payload).encode("utf-8"),
                        headers={"Content-Type": "application/json"})
            self.assertEqual(status, 200)
            resp = json.loads(body.decode("utf-8"))
            self.assertEqual(
                resp, {"ok": True, "delivered": True, "logged": True})
            self.assertEqual(len(calls), 2)
            literal = calls[0][calls[0].index("-l") + 1]
            self.assertIn("[COCKPIT FEEDBACK | project-dashboard.html | "
                          "div#gantt-tip]", literal)
            self.assertIn("nudge the bar left", literal)
            self.assertIn('sel="%s"' % ("s" * 240), literal)
            lines = Path(sink).read_text(
                encoding="utf-8").strip().splitlines()
            self.assertEqual(len(lines), 1)
            record = json.loads(lines[0])
            self.assertEqual(record["selected_text"], "s" * 240)
            self.assertEqual(record["note"], "nudge the bar left")
        finally:
            _stop(server, stop, thread)
            if old is None:
                os.environ.pop("JVM_GHC_FEEDBACK_JSONL", None)
            else:
                os.environ["JVM_GHC_FEEDBACK_JSONL"] = old
            try:
                os.unlink(sink)
            except OSError:
                pass

    def test_format_feedback_message_sel_variants(self) -> None:
        with_sel = cockpit.format_feedback_message(
            "p.html", "div#x", "note", "ctx", "  highlighted  ")
        self.assertIn('sel="highlighted"', with_sel)
        self.assertIn("[COCKPIT FEEDBACK | p.html | div#x]", with_sel)
        plain = cockpit.format_feedback_message("p.html", "div#x", "n", "c")
        self.assertNotIn("sel=", plain)

    def test_queue_partial_and_static_render_three_bands(self) -> None:
        queue = _lane80_queue()
        partial = cockpit.queue_partial_html(queue)
        static = render.render_queue_panel(queue)
        self.assertIn("queue-cancel", partial)
        self.assertIn("/api/queue/cancel", partial)
        self.assertNotIn("queue-cancel", static)
        for html_text in (partial, static):
            with self.subTest(renderer=html_text[:60]):
                iw = html_text.index("Waiting (Queued)")
                ia = html_text.index("Active (Running)")
                il = html_text.index("Last 5 Completed")
                self.assertLess(iw, ia)
                self.assertLess(ia, il)
                self.assertIn('title="rc=124">failed</span>', html_text)
                self.assertIn('title="rc=0">done</span>', html_text)
                self.assertIn(">cancelled</span>", html_text)
                waiting = html_text[iw:ia]
                self.assertLess(waiting.index("wait-p0"),
                                waiting.index("wait-p1"))
                self.assertLess(waiting.index("wait-p1"),
                                waiting.index("wait-p2"))
                active = html_text[ia:il]
                self.assertIn("active-job", active)
                self.assertIn("dot g", active)
                done = html_text[il:]
                for i in range(5):
                    self.assertIn("recent-%02d" % i, done)
                for i in range(5, 12):
                    self.assertNotIn("recent-%02d" % i, done)

    def test_queue_empty_bands_show_muted_lines(self) -> None:
        empty = {"counts": {}, "queued": [], "running": [], "recent": []}
        for html_text in (cockpit.queue_partial_html(empty),
                          render.render_queue_panel(empty)):
            self.assertIn("Waiting (Queued)", html_text)
            self.assertIn("Active (Running)", html_text)
            self.assertIn("Last 5 Completed", html_text)
            self.assertIn("No waiting builds", html_text)
            self.assertIn("No active builds", html_text)
            self.assertIn("No completed builds yet", html_text)
            self.assertIn("Elapsed / RC", html_text)

    def test_all_dashboards_carry_lane80_chrome(self) -> None:
        live = chrome.live_client_js()
        for token in ("isBusy", "__cockpitPendingReload", "has-update",
                      "Update ready", "data-annotate", "annotatePopover",
                      "selectionchange", "focusout", "Last 5 Completed",
                      "No waiting builds", "No active builds",
                      'title="rc=', '>done</span>', '>failed</span>'):
            self.assertIn(token, live)
        annotate = chrome.annotate_client_js()
        for token in ("annotateSelBtn", "Annotate", "getBoundingClientRect",
                      "selected_text", "data-live", "data-annotate",
                      "mouseup", "__cockpitMaybeFlushReload"):
            self.assertIn(token, annotate)
        self.assertIn("annotateSelBtn", chrome.chrome_css())
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html_text = _read(page_file)
                for token in ("annotateSelBtn", "isBusy",
                              "__cockpitPendingReload", "has-update",
                              "Waiting (Queued)", "Active (Running)",
                              "Last 5 Completed", 'title="rc=',
                              '>done</span>', '>failed</span>',
                              "No waiting builds", "No active builds"):
                    self.assertIn(token, html_text)


class Lane80NegativeTest(unittest.TestCase):
    """Negative (-): silent file://, clean omission of blank selections."""

    def test_file_mode_zero_network_zero_pill_zero_emoji(self) -> None:
        for js_fn in (chrome.live_client_js, chrome.annotate_client_js):
            with self.subTest(js=js_fn.__name__):
                js = js_fn()
                guard = js.index('location.protocol==="file:"')
                self.assertLess(guard, js.index("fetch("))
                self.assertLess(guard, js.index("annotateSelBtn")
                                if "annotateSelBtn" in js
                                else js.index("EventSource")
                                if "EventSource" in js else len(js))
                self.assertNotIn("https://", js)
                self.assertNotIn("http://", js.replace("http://127", ""))
        annotate = chrome.annotate_client_js()
        self.assertIn('data-live")==="1"', annotate)
        self.assertNotRegex(chrome.chrome_css(), _EMOJI_RE)
        self.assertNotRegex(chrome.live_client_js(), _EMOJI_RE)
        self.assertNotRegex(chrome.annotate_client_js(), _EMOJI_RE)
        self.assertNotIn("\U0001F4DD", chrome.annotate_client_js())
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html_text = _read(page_file)
                self.assertNotRegex(html_text, _EMOJI_RE)
                self.assertIsNone(
                    _EXTERNAL_TAG_RE.search(html_text))

    def test_blank_selected_text_omitted_cleanly(self) -> None:
        self.assertNotIn("sel=", cockpit.format_feedback_message(
            "p.html", "div#x", "n", "c", "   "))
        self.assertNotIn("sel=", cockpit.format_feedback_message(
            "p.html", "div#x", "n", "c", ""))
        fd, sink = tempfile.mkstemp(prefix="feedback-lane80-neg-",
                                    suffix=".jsonl")
        os.close(fd)
        old = os.environ.get("JVM_GHC_FEEDBACK_JSONL")
        server, stop, thread, port = _serve()
        # Set only after the server is up (see positive test above).
        os.environ["JVM_GHC_FEEDBACK_JSONL"] = sink
        try:
            for sel in ("   ", "", 123, None):
                with self.subTest(selected_text=repr(sel)):
                    payload = {"page": "p.html", "selector": "div#x",
                               "note": "note here", "selected_text": sel}
                    status, body, _ = _http(
                        port, "/api/feedback", method="POST",
                        body=json.dumps(payload).encode("utf-8"),
                        headers={"Content-Type": "application/json"})
                    self.assertEqual(status, 200)
            records = [json.loads(line) for line in
                       Path(sink).read_text(
                           encoding="utf-8").strip().splitlines()]
            self.assertEqual(len(records), 4)
            for record in records:
                self.assertNotIn("selected_text", record)
        finally:
            _stop(server, stop, thread)
            if old is None:
                os.environ.pop("JVM_GHC_FEEDBACK_JSONL", None)
            else:
                os.environ["JVM_GHC_FEEDBACK_JSONL"] = old
            try:
                os.unlink(sink)
            except OSError:
                pass


class Lane80RegressionTest(unittest.TestCase):
    """Regression: prior triads and dashboard gates stay green."""

    def _run_suite(self, dotted: str) -> None:
        suite = unittest.TestLoader().loadTestsFromName(dotted)
        self.assertGreater(suite.countTestCases(), 0,
                           "%s has no tests" % dotted)
        result = unittest.TextTestRunner(verbosity=0).run(suite)
        self.assertTrue(result.wasSuccessful(),
                        "%s: %d failures, %d errors"
                        % (dotted, len(result.failures),
                           len(result.errors)))

    def test_dashboard_chrome_triad_stays_green(self) -> None:
        self._run_suite("tests.foundation.test_dashboard_chrome_triad")

    def test_cockpit_annotate_triad_stays_green(self) -> None:
        self._run_suite(
            "tests.foundation.test_cockpit_annotate_and_smooth_nav_triad")

    def test_check_all_dashboards_stays_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "check_all_dashboards.py")],
            cwd=str(REPO), capture_output=True, text=True, timeout=600)
        self.assertEqual(
            proc.returncode, 0,
            "check_all_dashboards.py failed:\n%s\n%s"
            % (proc.stdout[-2000:], proc.stderr[-2000:]))

    def test_check_dashboard_js_stays_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "check_dashboard_js.py")],
            cwd=str(REPO), capture_output=True, text=True, timeout=600)
        self.assertEqual(
            proc.returncode, 0,
            "check_dashboard_js.py failed:\n%s\n%s"
            % (proc.stdout[-2000:], proc.stderr[-2000:]))


if __name__ == "__main__":
    unittest.main()
