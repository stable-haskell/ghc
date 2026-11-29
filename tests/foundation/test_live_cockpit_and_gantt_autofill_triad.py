#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 69 INV-QUAL-007 triad: live local cockpit server + Gantt git-log gap auto-fill.

Positive (+): ``cockpit_server.py`` on an ephemeral ``127.0.0.1:0`` port
serves ``GET /api/live`` (200, valid JSON with ``head`` /
``live_muse_count`` / ``dashboard_mtimes``), serves
``GET /docs/reports/project-dashboard.html`` (200), and the Gantt git-log
fallback fills trailing gaps after ``estimate-calibration.json`` with
``est_stars == 0``.

Negative (-): path traversal is refused with 403/404, non-batch commits
(e.g. ``dashboards: refresh``) are excluded from the Gantt fallback, and
``file://`` mode stays silent with zero network calls.

Regression: re-rendering all 7 dashboards via
``scripts/refresh_all_dashboards.py`` keeps ``check_all_dashboards.py``,
``check_dashboard_js.py`` and ``test_dashboard_chrome_triad`` green.
"""

from __future__ import annotations

import importlib.util
import json
import socket
import subprocess
import sys
import threading
import time
import unittest
import urllib.error
import urllib.request
from pathlib import Path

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
render_project = _load("render_project_dashboard")

DASHBOARD_FILES = (
    "project-dashboard.html",
    "perf-dashboard.html",
    "testsuite-pixel-normal.html",
    "estimation-dashboard.html",
    "flagship-dashboard.html",
    "stackage-dashboard.html",
    "ghc-ng-architecture.html",
)


def _calibration_records() -> list[dict]:
    try:
        data = json.loads(
            (REPORTS / "estimate-calibration.json").read_text(
                encoding="utf-8"))
    except (OSError, ValueError):
        return []
    records = data.get("records") if isinstance(data, dict) else None
    return records if isinstance(records, list) else []


class LiveCockpitPositiveTest(unittest.TestCase):
    """Positive (+): live server routes and honest git-log fallback bars."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.server, cls.stop = cockpit.build_server(REPO, 0, watch=False)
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
        cls.stop.set()
        cls.server.shutdown()
        cls.thread.join(timeout=10)
        cls.server.server_close()

    def _get(self, path: str) -> tuple[int, bytes, str]:
        url = f"http://127.0.0.1:{self.port}{path}"
        try:
            with urllib.request.urlopen(url, timeout=15) as resp:
                return (resp.status, resp.read(),
                        resp.headers.get("Content-Type", ""))
        except urllib.error.HTTPError as exc:
            return (exc.code, exc.read(), "")

    def test_api_live_returns_fast_valid_json(self) -> None:
        start = time.time()
        status, body, ctype = self._get("/api/live")
        elapsed_ms = (time.time() - start) * 1000.0
        self.assertEqual(status, 200)
        self.assertIn("application/json", ctype)
        payload = json.loads(body.decode("utf-8"))
        for key in ("head", "recent_commits", "live_muse_count",
                    "worktree_count", "remotes", "dashboard_mtimes",
                    "refreshing"):
            self.assertIn(key, payload)
        self.assertTrue(payload["head"])
        self.assertIsInstance(payload["recent_commits"], list)
        self.assertLessEqual(len(payload["recent_commits"]), 5)
        self.assertIsInstance(payload["live_muse_count"], int)
        self.assertGreaterEqual(payload["live_muse_count"], 0)
        for name in DASHBOARD_FILES:
            self.assertIn(name, payload["dashboard_mtimes"])
        self.assertLess(elapsed_ms, 5000,
                        f"/api/live too slow: {elapsed_ms:.0f}ms")

    def test_static_dashboard_served(self) -> None:
        status, body, ctype = self._get(
            "/docs/reports/project-dashboard.html")
        self.assertEqual(status, 200)
        self.assertIn("text/html", ctype)
        text = body.decode("utf-8")
        self.assertIn("cockpit-nav", text)

    def test_root_redirects_to_project_dashboard(self) -> None:
        import http.client
        conn = http.client.HTTPConnection("127.0.0.1", self.port,
                                          timeout=15)
        conn.request("GET", "/")
        resp = conn.getresponse()
        self.assertEqual(resp.status, 302)
        self.assertIn("project-dashboard.html",
                      resp.getheader("Location", ""))
        conn.close()

    def test_sse_streams_live_heartbeat(self) -> None:
        url = f"http://127.0.0.1:{self.port}/events"
        req = urllib.request.Request(url,
                                     headers={"Accept": "text/event-stream"})
        with urllib.request.urlopen(req, timeout=20) as resp:
            self.assertEqual(resp.status, 200)
            self.assertIn("text/event-stream",
                          resp.headers.get("Content-Type", ""))
            first = b""
            deadline = time.time() + 12.0
            while time.time() < deadline:
                chunk = resp.read(1)
                if not chunk:
                    break
                first += chunk
                if b"data:" in first and b"\n" in first.split(
                        b"data:", 1)[1]:
                    break
        self.assertIn(b"data:", first)
        line = first.split(b"data:", 1)[1].split(b"\n")[0]
        payload = json.loads(line.decode("utf-8"))
        self.assertTrue(payload.get("head") or payload.get("reload"))

    def test_gantt_git_log_fallback_fills_trailing_gap(self) -> None:
        import datetime
        anchor = int(datetime.datetime.now(
            datetime.timezone.utc).timestamp())
        records = _calibration_records()
        calibrated = render_project.collect_past_work_items(
            records, anchor)
        fallback = render_project.collect_git_log_fallback_items(
            REPO, anchor, records, calibrated)
        for bar in fallback:
            with self.subTest(bar=bar.get("id")):
                self.assertEqual(bar.get("source"), "git-log-fallback")
                self.assertEqual(bar.get("est_stars"), 0)
                self.assertEqual(bar.get("est_min"), 0)
                self.assertEqual(bar.get("actual_min"), 15)
                self.assertTrue(bar.get("is_past"))
                self.assertLess(bar["start_min"], bar["end_min"])
                self.assertLessEqual(bar["end_min"], 0)
        if fallback:
            # First-fit discipline (independent oracle): every fallback bar
            # takes the lowest-index Local lane with no bar ending after its
            # start (among calibrated + earlier fallback bars), unless every
            # Local lane is busy (pool saturation, mirroring the calibrated
            # first-fit default). Zero same-lane overlap is NOT required:
            # the calibrated set itself saturates all 6 Local lanes under
            # real fleet concurrency.
            local_lanes = [f"Local-{i + 1}" for i in range(6)]
            occupied: dict[str, list[tuple[int, int]]] = {
                lane: [] for lane in local_lanes}
            for bar in calibrated:
                if str(bar.get("lane")) in occupied:
                    occupied[str(bar.get("lane"))].append(
                        (int(bar["start_min"]), int(bar["end_min"])))
            for bar in sorted(
                    fallback,
                    key=lambda b: (int(b["start_min"]), int(b["end_min"]),
                                   str(b["id"]))):
                start, end = int(bar["start_min"]), int(bar["end_min"])
                self.assertIn(bar["lane"], local_lanes)
                free = [lane for lane in local_lanes
                        if all(e <= start for (_, e) in occupied[lane])]
                if free:
                    self.assertEqual(
                        bar["lane"], free[0],
                        f"{bar['id']} not first-fit: {free[0]} free")
                occupied[bar["lane"]].append((start, end))
            newest = max(int(b["end_min"]) for b in calibrated + fallback)
            self.assertLess(-newest, 8 * 60,
                            "8-hour blank hole before Now survives fallback")


class LiveCockpitNegativeTest(unittest.TestCase):
    """Negative (-): traversal refused, refresh commits excluded, file:// silent."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.server, cls.stop = cockpit.build_server(REPO, 0, watch=False)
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
        cls.stop.set()
        cls.server.shutdown()
        cls.thread.join(timeout=10)
        cls.server.server_close()

    def test_remote_daemon_takes_stop_as_second_arg(self) -> None:
        # Regression: build_server() passes (state, stop) positionally, so
        # the daemon's second parameter must be the stop event (a swapped
        # order silently killed the remote-refresh thread with TypeError).
        import inspect
        params = list(inspect.signature(cockpit.remote_daemon).parameters)
        self.assertEqual(params[0], "state")
        self.assertEqual(params[1], "stop")

    def test_path_traversal_refused(self) -> None:
        import http.client
        for evil in ("/../../etc/passwd",
                     "/docs/../../etc/passwd",
                     "/docs/reports/../../../etc/passwd"):
            with self.subTest(path=evil):
                conn = http.client.HTTPConnection("127.0.0.1", self.port,
                                                  timeout=15)
                conn.request("GET", evil)
                resp = conn.getresponse()
                resp.read()
                self.assertIn(resp.status, (403, 404),
                              f"{evil} -> {resp.status}")
                conn.close()

    def test_non_batch_commits_excluded_from_fallback(self) -> None:
        import datetime
        anchor = int(datetime.datetime.now(
            datetime.timezone.utc).timestamp())
        epoch = anchor - 60
        fake_log = (
            "a" * 40 + f"\x1f{epoch}\x1f"
            "dashboards: refresh all 7 cockpit tabs\n"
            + "b" * 40 + f"\x1f{epoch}\x1f"
            "docs: refresh dashboard prose\n"
            + "c" * 40 + f"\x1f{epoch}\x1f"
            "Batch 99 Slot 1 real uncalibrated work\n")
        real_run = render_project._run
        render_project._run = lambda cmd, **kw: fake_log  # noqa: E731
        try:
            bars = render_project.collect_git_log_fallback_items(
                REPO, anchor, [], [])
        finally:
            render_project._run = real_run
        self.assertEqual(len(bars), 1)
        self.assertIn("Batch 99 Slot 1", bars[0]["title"])
        self.assertEqual(bars[0].get("source"), "git-log-fallback")

    def test_file_mode_stays_silent_with_zero_network_calls(self) -> None:
        js = chrome.live_client_js()
        file_guard = js.index('location.protocol==="file:"')
        ret = js.index("return", file_guard)
        fetch_at = js.index("fetch(")
        sse_at = js.index("EventSource")
        self.assertLess(ret, fetch_at,
                        "fetch reachable on file:// path")
        self.assertLess(ret, sse_at,
                        "EventSource reachable on file:// path")


class LiveCockpitRegressionTest(unittest.TestCase):
    """Regression: full refresh keeps every dashboard gate green."""

    def _run(self, argv: list[str], timeout: int) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            argv, cwd=str(REPO), capture_output=True, text=True,
            timeout=timeout)

    def test_refresh_all_dashboards_and_gates_green(self) -> None:
        proc = self._run(
            [sys.executable, "scripts/refresh_all_dashboards.py"], 1500)
        self.assertEqual(
            proc.returncode, 0,
            "refresh_all_dashboards.py failed:\n%s\n%s"
            % (proc.stdout[-4000:], proc.stderr[-4000:]))
        for script, marker in (
                ("scripts/check_all_dashboards.py", None),
                ("scripts/check_dashboard_js.py", "js-lint OK")):
            with self.subTest(script=script):
                gate = self._run([sys.executable, script], 600)
                self.assertEqual(
                    gate.returncode, 0,
                    f"{script} failed:\n{gate.stdout[-2000:]}\n"
                    f"{gate.stderr[-2000:]}")
                if marker is not None:
                    self.assertIn(marker, gate.stdout)

    def test_dashboard_chrome_triad_stays_green(self) -> None:
        suite = unittest.TestLoader().loadTestsFromName(
            "tests.foundation.test_dashboard_chrome_triad")
        self.assertGreater(suite.countTestCases(), 0)
        result = unittest.TextTestRunner(verbosity=0).run(suite)
        self.assertTrue(result.wasSuccessful(),
                        "test_dashboard_chrome_triad: %d failures, %d errors"
                        % (len(result.failures), len(result.errors)))

    def test_rendered_html_carries_live_badge_everywhere(self) -> None:
        for name in DASHBOARD_FILES:
            with self.subTest(page=name):
                html = (REPORTS / name).read_text(encoding="utf-8")
                self.assertIn('id="liveBadge"', html)
                self.assertIn("cockpit-scroll", html,
                              f"{name} missing live client JS")


if __name__ == "__main__":
    unittest.main()
