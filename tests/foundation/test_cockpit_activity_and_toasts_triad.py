#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 101 INV-QUAL-007 triad: cockpit Live Activity & Signals Log + toasts.

Positive (+):
- ``GET /api/activity`` returns ``{ok, events, count}`` with the
  ``id``/``kind``/``title``/``detail``/``epoch`` schema, newest-first
  ordering, ``limit`` clamped to 1..100, and ``kind`` filtering
  (``commit``/``job``/``signal``).
- SSE new-event diffing: a connect-time snapshot re-diffed immediately
  yields zero backlog events; one queue state change diffs to exactly one
  new event, and a live ``/events`` stream carries it as
  ``event: activity`` (no backlog spam on connect).
- Rendered ``docs/reports/project-dashboard.html`` carries the
  ``#activity-panel`` card (filter chips ``All``/``Commits``/``Jobs``/
  ``Signals``, ``#activity-list`` with static ``data-activity-id`` rows),
  ``#cockpit-toast-stack`` plus the ``#toastMuteBtn`` mute toggle, and
  ``live_client_js`` wires ``s.addEventListener("activity", ...)`` behind
  the ``file://`` protocol guard.

Negative (-):
- Corrupt/missing ``remote-queue.json``, RCA files, and
  ``cockpit-feedback.jsonl`` fail closed: ``collect_activity_events``
  never raises and ``GET /api/activity`` stays ``200`` with a safe
  empty/partial list, never ``500``.
- Out-of-range ``limit`` (``-5``, ``99999``, ``abc``) clamps safely and
  unknown ``kind`` degrades to ``all``.
- The ``file://`` protocol guard precedes every ``EventSource``/``fetch``
  live hook (including the new ``/api/activity`` fetch and the
  ``"activity"`` listener).

Regression:
- ``scripts/check_dashboard_js.py`` passes on all shipped dashboards,
  the three touched scripts byte-compile, ``render_project_dashboard.py
  --check`` stays green, and the new activity/toast JS carries zero raw
  ``NaN``/``isNaN`` tokens and zero warning-sign glyphs.
"""

from __future__ import annotations

import contextlib
import importlib.util
import json
import os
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

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
REPORTS = REPO / "docs" / "reports"

QUEUE_ENV = "JVM_GHC_REMOTE_QUEUE_FILE"
RCA_ENV = "JVM_GHC_BUILDER_RCA_DIR"
FEEDBACK_ENV = "JVM_GHC_FEEDBACK_JSONL"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


cockpit = _load("cockpit_server")
chrome = _load("dashboard_chrome")


@contextlib.contextmanager
def isolated_activity_env():
    """Hermetic queue/RCA/feedback files (restored afterwards)."""
    tmp = Path(tempfile.mkdtemp(prefix="lane101-activity-"))
    queue_path = tmp / "remote-queue.json"
    rca_dir = tmp / "rca"
    rca_dir.mkdir(parents=True, exist_ok=True)
    feedback_path = tmp / "cockpit-feedback.jsonl"
    old = {k: os.environ.get(k) for k in
           (QUEUE_ENV, RCA_ENV, FEEDBACK_ENV)}
    try:
        os.environ[QUEUE_ENV] = str(queue_path)
        os.environ[RCA_ENV] = str(rca_dir)
        os.environ[FEEDBACK_ENV] = str(feedback_path)
        yield {"queue": queue_path, "rca": rca_dir,
               "feedback": feedback_path}
    finally:
        for key, val in old.items():
            if val is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = val


def _write_queue_state(path: Path, jobs: list) -> None:
    path.write_text(json.dumps({"schema_version": 1,
                                "updated_at": time.time(),
                                "jobs": jobs}),
                    encoding="utf-8")


def _running_job(job_id: str) -> dict:
    return {"id": job_id, "label": "Lane 101 probe " + job_id,
            "priority": "P1", "host_affinity": "any",
            "assigned_host": "aarch64-darwin-3.lan",
            "status": "running", "cmd": "echo probe",
            "remote_log": None}


class ActivityApiPositiveTest(unittest.TestCase):
    """Positive (+): /api/activity schema, ordering, limit, kind filter."""

    @classmethod
    def setUpClass(cls) -> None:
        cls._env_ctx = isolated_activity_env()
        cls._env = cls._env_ctx.__enter__()
        cls.server, cls.stop = cockpit.build_server(
            REPO, 0, False, dispatch_queue=False, quota_probe=False)
        cls.port = cls.server.server_address[1]
        cls.thread = threading.Thread(
            target=cls.server.serve_forever, kwargs={"poll_interval": 0.05},
            daemon=True)
        cls.thread.start()
        deadline = time.time() + 10.0
        while time.time() < deadline:
            try:
                with socket.create_connection(("127.0.0.1", cls.port),
                                              timeout=1):
                    break
            except OSError:
                time.sleep(0.05)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.server.shutdown()
        cls.thread.join(timeout=10)
        cls.server.server_close()
        cls._env_ctx.__exit__(None, None, None)

    def _get_activity(self, query: str = "") -> tuple[int, dict]:
        url = f"http://127.0.0.1:{self.port}/api/activity{query}"
        try:
            with urllib.request.urlopen(url, timeout=15) as resp:
                return (resp.status,
                        json.loads(resp.read().decode("utf-8")))
        except urllib.error.HTTPError as exc:
            return (exc.code, json.loads(exc.read().decode("utf-8")))

    def test_api_activity_schema_and_ordering(self) -> None:
        status, payload = self._get_activity("?limit=10")
        self.assertEqual(status, 200)
        self.assertTrue(payload.get("ok"))
        events = payload.get("events")
        self.assertIsInstance(events, list)
        self.assertEqual(payload.get("count"), len(events))
        self.assertLessEqual(len(events), 10)
        for event in events:
            with self.subTest(event=event.get("id")):
                for key in ("id", "kind", "title", "detail", "epoch"):
                    self.assertIn(key, event)
                self.assertIn(event["kind"],
                              ("commit", "job", "signal"))
        epochs = [float(e["epoch"]) for e in events]
        self.assertEqual(epochs, sorted(epochs, reverse=True),
                         "activity feed must be newest-first")

    def test_api_activity_limit_clamped(self) -> None:
        _, huge = self._get_activity("?limit=500")
        self.assertLessEqual(len(huge["events"]), 100)
        _, zero = self._get_activity("?limit=0")
        self.assertEqual(zero["count"], len(zero["events"]))
        self.assertLessEqual(len(zero["events"]), 1)
        _, neg = self._get_activity("?limit=-5")
        self.assertLessEqual(len(neg["events"]), 1)
        _, bad = self._get_activity("?limit=abc")
        self.assertLessEqual(len(bad["events"]), 50)
        _, default = self._get_activity()
        self.assertEqual(len(bad["events"]), len(default["events"]))

    def test_api_activity_kind_filter(self) -> None:
        _write_queue_state(self._env["queue"],
                           [_running_job("lane101-kind-probe")])
        try:
            _, commits = self._get_activity("?limit=50&kind=commit")
            self.assertGreater(len(commits["events"]), 0)
            self.assertTrue(
                all(e["kind"] == "commit"
                    for e in commits["events"]))
            _, jobs = self._get_activity("?limit=50&kind=job")
            self.assertTrue(all(e["kind"] == "job"
                                for e in jobs["events"]))
            self.assertTrue(any(e["id"] == "job-lane101-kind-probe-running"
                                for e in jobs["events"]))
            _, unknown = self._get_activity("?limit=50&kind=bogus")
            _, everything = self._get_activity("?limit=50")
            self.assertEqual(len(unknown["events"]),
                             len(everything["events"]))
        finally:
            try:
                self._env["queue"].unlink()
            except OSError:
                pass


class ActivityDiffPositiveTest(unittest.TestCase):
    """Positive (+): SSE new-event diffing (0 backlog, 1 event on change)."""

    def test_diff_empty_on_unchanged_snapshot(self) -> None:
        with isolated_activity_env():
            known = [str(e.get("id") or "")
                     for e in cockpit.collect_activity_events(limit=50)]
            fresh = cockpit._diff_activity_events(
                known, cockpit.collect_activity_events(limit=50))
            self.assertEqual(fresh, [])

    def test_diff_exactly_one_event_on_queue_change(self) -> None:
        with isolated_activity_env() as env:
            known = [str(e.get("id") or "") for e in
                     cockpit.collect_activity_events(limit=50,
                                                     kind="job")]
            _write_queue_state(env["queue"],
                               [_running_job("lane101-diff-probe")])
            current = cockpit.collect_activity_events(limit=50,
                                                      kind="job")
            fresh = cockpit._diff_activity_events(known, current)
            self.assertEqual(len(fresh), 1)
            self.assertEqual(fresh[0]["kind"], "job")
            self.assertEqual(fresh[0]["id"],
                             "job-lane101-diff-probe-running")

    def test_live_sse_pushes_activity_without_backlog(self) -> None:
        with isolated_activity_env() as env:
            server, _stop = cockpit.build_server(
                REPO, 0, False, dispatch_queue=False, quota_probe=False)
            thread = threading.Thread(
                target=server.serve_forever,
                kwargs={"poll_interval": 0.05}, daemon=True)
            thread.start()
            try:
                port = server.server_address[1]
                url = f"http://127.0.0.1:{port}/events"
                req = urllib.request.Request(
                    url, headers={"Accept": "text/event-stream"})
                deadline = time.time() + 25.0
                with urllib.request.urlopen(req, timeout=25) as resp:
                    self.assertEqual(resp.status, 200)
                    first_data = b""
                    while time.time() < deadline:
                        line = resp.readline()
                        if not line:
                            break
                        if line.startswith(b"event: activity"):
                            self.fail("activity backlog pushed on connect: "
                                      + line.decode("utf-8", "replace"))
                        if line.startswith(b"data:"):
                            first_data = line
                            break
                    self.assertTrue(first_data.startswith(b"data:"),
                                    "no live heartbeat frame received")
                    _write_queue_state(
                        env["queue"], [_running_job("lane101-live-probe")])
                    got = None
                    while time.time() < deadline:
                        line = resp.readline()
                        if not line:
                            break
                        if not line.startswith(b"event: activity"):
                            continue
                        data_line = resp.readline()
                        self.assertTrue(
                            data_line.startswith(b"data:"),
                            "activity event missing data frame")
                        got = json.loads(
                            data_line.split(b"data:", 1)[1].strip()
                            .decode("utf-8"))
                        break
                self.assertIsNotNone(got, "no event: activity after change")
                assert got is not None
                ids = [str(e.get("id") or "")
                       for e in got.get("events", [])]
                self.assertIn("job-lane101-live-probe-running", ids)
            finally:
                server.shutdown()
                thread.join(timeout=10)
                server.server_close()


class ActivityRenderPositiveTest(unittest.TestCase):
    """Positive (+): rendered panel, toast stack, mute toggle, wiring."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.html = (REPORTS / "project-dashboard.html").read_text(
            encoding="utf-8")
        cls.js = chrome.live_client_js()

    def test_activity_panel_with_filter_chips(self) -> None:
        self.assertIn('id="activity-panel"', self.html)
        self.assertIn('id="activity-list"', self.html)
        self.assertIn("Live Activity", self.html)
        for key in ("all", "commit", "job", "signal"):
            self.assertIn('data-activity-filter="%s"' % key, self.html)
        self.assertIn("data-activity-id=", self.html)

    def test_toast_stack_and_mute_toggle(self) -> None:
        self.assertIn('id="cockpit-toast-stack"', self.html)
        self.assertIn('id="toastMuteBtn"', self.html)
        self.assertIn("ghc_jvm_toast_mute", self.js)
        self.assertIn("cockpit-toast-stack", self.js)
        self.assertIn("toastMuteBtn", self.js)
        # Max 4 visible toasts, 7s auto-dismiss, click-x to dismiss.
        self.assertIn("childNodes.length>=4", self.js)
        self.assertIn("toastArm(el,7000)", self.js)
        self.assertIn('textContent="x"', self.js)

    def test_activity_event_listener_wired(self) -> None:
        self.assertIn('s.addEventListener("activity",', self.js)
        self.assertIn("/api/activity", self.js)
        self.assertIn("patchActivity", self.js)
        self.assertIn("toastShow", self.js)


class ActivityNegativeTest(unittest.TestCase):
    """Negative (-): corrupt/missing inputs fail closed, never 500."""

    def test_corrupt_inputs_fail_closed(self) -> None:
        with isolated_activity_env() as env:
            env["queue"].write_text("not json{{{", encoding="utf-8")
            (env["rca"] / "broken.json").write_text(
                "{{{corrupt", encoding="utf-8")
            env["feedback"].write_text(
                "this is not json\n{\"half\": true\n",
                encoding="utf-8")
            events = cockpit.collect_activity_events(limit=50)
            self.assertIsInstance(events, list)
            kinds = {str(e.get("kind")) for e in events
                     if isinstance(e, dict)}
            self.assertTrue(kinds <= {"commit", "job", "signal"})
            self.assertFalse(any(str(e.get("kind")) == "job"
                                 for e in events
                                 if isinstance(e, dict)),
                             "corrupt queue must yield zero job events")
            server, _stop = cockpit.build_server(
                REPO, 0, False, dispatch_queue=False, quota_probe=False)
            thread = threading.Thread(
                target=server.serve_forever,
                kwargs={"poll_interval": 0.05}, daemon=True)
            thread.start()
            try:
                url = (f"http://127.0.0.1:{server.server_address[1]}"
                       "/api/activity?limit=10")
                with urllib.request.urlopen(url, timeout=15) as resp:
                    self.assertEqual(resp.status, 200)
                    payload = json.loads(resp.read().decode("utf-8"))
                self.assertTrue(payload.get("ok"))
                self.assertIsInstance(payload.get("events"), list)
            finally:
                server.shutdown()
                thread.join(timeout=10)
                server.server_close()

    def test_missing_inputs_fail_closed(self) -> None:
        with isolated_activity_env() as env:
            for path in (env["queue"], env["feedback"]):
                try:
                    path.unlink()
                except OSError:
                    pass
            events = cockpit.collect_activity_events(limit=10)
            self.assertIsInstance(events, list)
            server, _stop = cockpit.build_server(
                REPO, 0, False, dispatch_queue=False, quota_probe=False)
            thread = threading.Thread(
                target=server.serve_forever,
                kwargs={"poll_interval": 0.05}, daemon=True)
            thread.start()
            try:
                url = (f"http://127.0.0.1:{server.server_address[1]}"
                       "/api/activity?limit=10&kind=signal")
                with urllib.request.urlopen(url, timeout=15) as resp:
                    self.assertEqual(resp.status, 200)
            finally:
                server.shutdown()
                thread.join(timeout=10)
                server.server_close()

    def test_limit_and_kind_edge_cases(self) -> None:
        with isolated_activity_env():
            self.assertLessEqual(
                len(cockpit.collect_activity_events(limit=-5)), 1)
            self.assertLessEqual(
                len(cockpit.collect_activity_events(limit=99999)), 100)
            self.assertEqual(
                len(cockpit.collect_activity_events(limit="abc")),
                len(cockpit.collect_activity_events(limit=50)))
            sized = cockpit.collect_activity_events(limit=7)
            self.assertLessEqual(len(sized), 7)
            bogus = cockpit.collect_activity_events(limit=50,
                                                    kind="nope")
            everything = cockpit.collect_activity_events(limit=50)
            self.assertEqual(len(bogus), len(everything))

    def test_file_protocol_guard_precedes_live_hooks(self) -> None:
        js = chrome.live_client_js()
        guard = js.index('location.protocol==="file:"')
        ret = js.index("return", guard)
        for token in ('EventSource("/events")', 'fetch("/api/activity',
                      'addEventListener("activity"'):
            self.assertLess(ret, js.index(token),
                            "%s reachable on file:// path" % token)
        http_guard = ('if(location.protocol!=="http:"&&'
                      'location.protocol!=="https:")return;')
        self.assertIn(http_guard, js)
        self.assertLess(js.index(http_guard),
                        js.index('EventSource("/events")'))


class ActivityRegressionTest(unittest.TestCase):
    """Regression: lint, compile, render gates and JS hygiene stay green."""

    def _run(self, argv: list, timeout: int) -> subprocess.CompletedProcess:
        return subprocess.run(argv, cwd=str(REPO), capture_output=True,
                              text=True, timeout=timeout)

    def test_dashboard_js_lint_passes(self) -> None:
        proc = self._run([sys.executable,
                          "scripts/check_dashboard_js.py"], 300)
        self.assertEqual(proc.returncode, 0,
                         "check_dashboard_js failed:\n%s\n%s"
                         % (proc.stdout[-2000:], proc.stderr[-2000:]))
        self.assertIn("js-lint OK", proc.stdout)

    def test_touched_scripts_byte_compile(self) -> None:
        for script in ("scripts/cockpit_server.py",
                       "scripts/dashboard_chrome.py",
                       "scripts/render_project_dashboard.py"):
            with self.subTest(script=script):
                proc = self._run(
                    [sys.executable, "-m", "py_compile", script], 120)
                self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])

    def test_project_dashboard_check_green(self) -> None:
        proc = self._run(
            [sys.executable, "scripts/render_project_dashboard.py",
             "--check"], 600)
        self.assertEqual(proc.returncode, 0,
                         "render --check failed:\n%s\n%s"
                         % (proc.stdout[-4000:], proc.stderr[-4000:]))

    def test_activity_js_hygiene(self) -> None:
        js = chrome.live_client_js()
        self.assertNotIn("isNaN", js)
        self.assertNotIn("NaN", js)
        self.assertNotIn("⚠", js)
        html = (REPORTS / "project-dashboard.html").read_text(
            encoding="utf-8")
        self.assertNotIn("⚠", html)
        self.assertNotIn(">NaN</td>", html)
        panel = html.split('id="activity-panel"')[1].split("</div>")[0]
        self.assertNotIn("isNaN", panel)


if __name__ == "__main__":
    unittest.main()
