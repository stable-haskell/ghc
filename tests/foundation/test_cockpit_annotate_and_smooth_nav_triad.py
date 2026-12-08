#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 77 INV-QUAL-007 triad: zero-flicker LIVE, smooth nav, HTMX partials.

Positive (+):
- POST /api/feedback logs a valid JSONL record and invokes two-call
  bracketed-paste-safe tmux send-keys (-l then C-m) with the formatted
  [COCKPIT FEEDBACK | ...] payload.
- GET /partials/queue and POST /api/queue/cancel work end-to-end (JSON and
  HX-Request partial modes, Cancel buttons for queued jobs).
- All 7 rendered dashboards carry @view-transition, the [data-live="1"]
  CSS rule, #annotateBtn (SVG only, zero emoji, #themeBtn still pinned
  last before </nav></div>), and the annotate client JS.

Negative (-):
- POST /api/feedback rejects empty note, invalid JSON, and oversized
  (> 16 KiB) bodies with 400/413.
- Missing tmux still logs the JSONL annotation cleanly (logged: true,
  delivered: false, never crashes).
- Under file://, data-live is never set and zero network requests or
  /static/htmx.min.js loads occur.

Regression:
- test_dashboard_chrome_triad, test_remote_queue_and_live_panel_triad
  (fast classes), and check_all_dashboards.py all pass 100% green.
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
STATIC_HTMX = SCRIPTS / "static" / "htmx.min.js"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


cockpit = _load("cockpit_server")
chrome = _load("dashboard_chrome")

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


class AnnotatePositiveTest(unittest.TestCase):
    """Positive (+): feedback delivery, queue partials, dashboard chrome."""

    def test_feedback_logs_jsonl_and_sends_two_call_tmux(self) -> None:
        fd, sink = tempfile.mkstemp(prefix="feedback-test-", suffix=".jsonl")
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
            payload = {"page": "project-dashboard.html",
                       "selector": "div#gantt-tip",
                       "text_snippet": "gantt looks off",
                       "attrs": {"id": "gantt-tip"},
                       "note": "nudge the bar left",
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
            # Two-call bracketed-paste-safe tmux delivery.
            self.assertEqual(len(calls), 2)
            self.assertEqual(
                calls[0][:6], ["timeout", "5", "tmux", "send-keys",
                               "-t", "%2"])
            self.assertIn("-l", calls[0])
            literal = calls[0][calls[0].index("-l") + 1]
            self.assertIn("[COCKPIT FEEDBACK | project-dashboard.html | "
                          "div#gantt-tip]", literal)
            self.assertIn("nudge the bar left", literal)
            self.assertEqual(calls[1],
                             ["timeout", "5", "tmux", "send-keys",
                              "-t", "%2", "C-m"])
            # One valid JSONL record on disk.
            lines = Path(sink).read_text(
                encoding="utf-8").strip().splitlines()
            self.assertEqual(len(lines), 1)
            record = json.loads(lines[0])
            self.assertEqual(record["page"], "project-dashboard.html")
            self.assertEqual(record["selector"], "div#gantt-tip")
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

    def test_queue_partial_and_cancel_end_to_end(self) -> None:
        import sys as _sys
        fd, state = tempfile.mkstemp(prefix="rq-l77-", suffix=".json")
        os.close(fd)
        try:
            os.unlink(state)
        except OSError:
            pass
        old = os.environ.get("JVM_GHC_REMOTE_QUEUE_FILE")
        os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = state
        try:
            proc = subprocess.run(
                [_sys.executable, str(SCRIPTS / "remote_queue.py"),
                 "--state-file", state, "enqueue", "--label", "lane77job",
                 "--cmd", "echo hi"],
                cwd=str(REPO), capture_output=True, text=True, timeout=60)
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            job_id = json.loads(proc.stdout)["id"]
            server, stop, thread, port = _serve()
            try:
                status, body, ctype = _http(port, "/partials/queue")
                self.assertEqual(status, 200)
                self.assertIn("text/html", ctype)
                text = body.decode("utf-8")
                self.assertIn("Remote Build Queue", text)
                self.assertIn("lane77job", text)
                self.assertIn("/api/queue/cancel", text)
                self.assertIn(job_id, text)
                # JSON cancel mode.
                status, body, _ = _http(
                    port, "/api/queue/cancel", method="POST",
                    body=json.dumps({"id": job_id}).encode("utf-8"),
                    headers={"Content-Type": "application/json"})
                self.assertEqual(status, 200)
                self.assertEqual(json.loads(body.decode("utf-8"))["ok"],
                                 True)
                # A second cancel of the same (now terminal) job fails
                # closed in partial mode.
                status, body, _ = _http(
                    port, "/partials/queue")
                self.assertEqual(status, 200)
                text_after = body.decode("utf-8")
                self.assertIn("Queued (0)", text_after)
                self.assertIn(">cancelled</span>", text_after)
                self.assertNotIn("queue-cancel", text_after)
                status, body, ctype = _http(
                    port, "/api/queue/cancel", method="POST",
                    body=f"id={job_id}".encode("utf-8"),
                    headers={"Content-Type":
                             "application/x-www-form-urlencoded",
                             "HX-Request": "true"})
                self.assertEqual(status, 400)
                self.assertIn("Cancel refused", body.decode("utf-8"))
            finally:
                _stop(server, stop, thread)
        finally:
            if old is None:
                os.environ.pop("JVM_GHC_REMOTE_QUEUE_FILE", None)
            else:
                os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = old
            try:
                os.unlink(state)
            except OSError:
                pass

    def test_static_htmx_served_locally(self) -> None:
        self.assertTrue(STATIC_HTMX.is_file(), "htmx shim missing")
        server, stop, thread, port = _serve()
        try:
            status, body, ctype = _http(port, "/static/htmx.min.js")
            self.assertEqual(status, 200)
            self.assertIn("text/javascript", ctype)
            self.assertEqual(body, STATIC_HTMX.read_bytes())
        finally:
            _stop(server, stop, thread)

    def test_all_rendered_dashboards_carry_lane77_chrome(self) -> None:
        css = chrome.chrome_css()
        self.assertIn("@view-transition", css)
        self.assertIn("navigation: auto", css)
        self.assertIn('[data-live="1"]', css)
        self.assertIn('id="annotateBtn"', chrome.render_cockpit_nav(
            "project"))
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html_text = _read(page_file)
                self.assertIn("@view-transition", html_text)
                self.assertIn('[data-live="1"]', html_text)
                self.assertIn('id="annotateBtn"', html_text)
                self.assertIn("ico-annotate", html_text)
                self.assertIn("annotatePopover", html_text)
                self.assertIn("Sent to session", html_text)
                self.assertIn("/static/htmx.min.js", html_text)
                self.assertNotRegex(html_text, _EMOJI_RE)
                self.assertIsNone(_EXTERNAL_TAG_RE.search(html_text))
                match = re.search(
                    r'<div class="cockpit-nav-wrap">(.*?)</nav></div>',
                    html_text, re.DOTALL)
                self.assertIsNotNone(match)
                block = match.group(1)
                self.assertLess(block.index('id="liveBadge"'),
                                block.index('id="annotateBtn"'))
                self.assertLess(block.index('id="annotateBtn"'),
                                block.index('id="redactBtn"'))
                self.assertLess(block.index('id="redactBtn"'),
                                block.index('id="themeBtn"'))
                self.assertTrue(block.rstrip().endswith("</button>"))


class AnnotateNegativeTest(unittest.TestCase):
    """Negative (-): fail-closed feedback, offline tmux, silent file://."""

    def test_feedback_rejects_empty_invalid_and_oversized(self) -> None:
        server, stop, thread, port = _serve()
        try:
            cases = [
                ( {"note": "   "}, 400),
                ( {"page": "x.html"}, 400),
                ( {"note": 123}, 400),
            ]
            for payload, want in cases:
                with self.subTest(payload=payload):
                    status, _, _ = _http(
                        port, "/api/feedback", method="POST",
                        body=json.dumps(payload).encode("utf-8"),
                        headers={"Content-Type": "application/json"})
                    self.assertEqual(status, want)
            status, _, _ = _http(
                port, "/api/feedback", method="POST",
                body=b"{not json",
                headers={"Content-Type": "application/json"})
            self.assertEqual(status, 400)
            big = {"note": "x" * (16 * 1024 + 1)}
            status, _, _ = _http(
                port, "/api/feedback", method="POST",
                body=json.dumps(big).encode("utf-8"),
                headers={"Content-Type": "application/json"})
            self.assertEqual(status, 413)
        finally:
            _stop(server, stop, thread)

    def test_missing_tmux_still_logs_cleanly(self) -> None:
        fd, sink = tempfile.mkstemp(prefix="feedback-offline-",
                                    suffix=".jsonl")
        os.close(fd)
        old = os.environ.get("JVM_GHC_FEEDBACK_JSONL")
        server, stop, thread, port = _serve(no_tmux_feedback=False)
        # Set only after the server is up (see positive test above).
        os.environ["JVM_GHC_FEEDBACK_JSONL"] = sink
        try:
            payload = {"page": "perf-dashboard.html",
                       "selector": "svg#loss-svg",
                       "text_snippet": "flat line",
                       "attrs": {},
                       "note": "offline note"}
            with mock.patch.object(cockpit, "send_feedback_to_tmux",
                                   return_value=False) as spy:
                status, body, _ = _http(
                    port, "/api/feedback", method="POST",
                    body=json.dumps(payload).encode("utf-8"),
                    headers={"Content-Type": "application/json"})
            self.assertEqual(status, 200)
            resp = json.loads(body.decode("utf-8"))
            self.assertEqual(resp, {"ok": True, "delivered": False,
                                    "logged": True})
            self.assertTrue(spy.called)
            record = json.loads(Path(sink).read_text(
                encoding="utf-8").strip())
            self.assertEqual(record["note"], "offline note")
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

    def test_file_mode_sets_no_data_live_and_zero_network(self) -> None:
        for js_fn in (chrome.live_client_js, chrome.annotate_client_js,
                      chrome.theme_toggle_js):
            with self.subTest(js=js_fn.__name__):
                js = js_fn()
                guard = js.index('location.protocol==="file:"')
                self.assertLess(
                    guard, js.index("fetch("),
                    "%s fetches on file:// path" % js_fn.__name__)
                self.assertNotIn("https://", js)
                self.assertNotIn("http://", js.replace("http://127", ""))
        self.assertNotIn("/static/htmx.min.js", chrome.live_client_js()
                         .split('location.protocol==="file:"')[0])
        live = chrome.live_client_js()
        self.assertLess(
            live.index('location.protocol==="file:"'),
            live.index("/static/htmx.min.js"))
        live_return = live.index('location.protocol==="file:"')
        self.assertLess(live_return, live.index("EventSource"))
        for _, page_file in PAGES:
            with self.subTest(page=page_file):
                html_text = _read(page_file)
                self.assertIsNone(
                    _EXTERNAL_TAG_RE.search(html_text))
                self.assertNotIn('src="https://', html_text)
                self.assertNotIn("src='https://", html_text)


class AnnotateRegressionTest(unittest.TestCase):
    """Regression: existing triads and dashboard gates stay green."""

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

    def test_remote_queue_fast_classes_stay_green(self) -> None:
        for dotted in (
                "tests.foundation.test_remote_queue_and_live_panel_triad"
                ".QueuePositiveTest.test_priority_order_p0_first_then_p1",
                "tests.foundation.test_remote_queue_and_live_panel_triad"
                ".QueueNegativeTest.test_file_mode_stays_silent_with_zero_network_calls",
                "tests.foundation.test_remote_queue_and_live_panel_triad"
                ".QueuePositiveTest.test_cockpit_api_queue_and_live_carry_queue"):
            with self.subTest(test=dotted):
                self._run_suite(dotted)

    def test_check_all_dashboards_stays_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "check_all_dashboards.py")],
            cwd=str(REPO), capture_output=True, text=True, timeout=600)
        self.assertEqual(
            proc.returncode, 0,
            "check_all_dashboards.py failed:\n%s\n%s"
            % (proc.stdout[-2000:], proc.stderr[-2000:]))


if __name__ == "__main__":
    unittest.main()
