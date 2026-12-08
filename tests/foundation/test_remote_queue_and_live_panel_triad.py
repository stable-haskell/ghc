#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 76 INV-QUAL-007 triad: server-owned Remote Build & Test Queue + live panel.

Positive (+):
- ``enqueue`` P2 then P0 then P1 -> ``dispatch-once --dry-run`` assigns P0
  first, then P1, honoring ``host_affinity`` (a ``darwin-3``-pinned job only
  lands on ``darwin-3``, ``"any"`` lands on any ``idle`` host, and
  ``active``/``offline`` hosts are never double-booked).
- ``complete --rc 0`` / ``--rc 1`` transitions ``running -> done|failed``
  and retains recent history.
- ``cockpit_server.py`` ``GET /api/queue`` and ``GET /api/live`` return
  valid queue JSON (``--no-dispatch-queue``), and ``/events`` ``live``
  payloads carry ``remotes`` + ``queue`` for in-place DOM patching.
- Rendered ``docs/reports/project-dashboard.html`` carries
  ``#remote-queue-panel`` and
  ``data-remote-host="aarch64-darwin-3.lan"`` (cards + table rows with
  ``.remote-state-pill`` / ``.remote-detail`` hooks).

Negative (-):
- Invalid priority (``P9``), unknown host (``evil.lan``), empty label/cmd,
  negative or excessive ``timeout_s``, and cancelling a non-existent job
  all fail closed with non-zero exit and leave the queue unchanged.
- Concurrent ``enqueue`` calls stay atomic under ``flock`` with zero lost
  jobs or corrupted JSON.
- ``file://`` mode stays silent: the ``location.protocol === "file:"``
  guard returns before any ``fetch(`` / ``EventSource`` / patch helper.

Regression:
- ``test_dashboard_chrome_triad`` (full suite), the fast
  ``test_live_cockpit_and_gantt_autofill_triad`` server classes, and
  ``scripts/check_all_dashboards.py`` all stay green, so ``file://`` stays
  zero-network and zero-emoji.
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

STATE_ENV_VAR = "JVM_GHC_REMOTE_QUEUE_FILE"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


cockpit = _load("cockpit_server")
chrome = _load("dashboard_chrome")
remote_queue = _load("remote_queue")


@contextlib.contextmanager
def isolated_queue_file():
    """A fresh absent queue path exported via the env var (restored after)."""
    fd, path = tempfile.mkstemp(prefix="remote-queue-test-", suffix=".json")
    os.close(fd)
    try:
        os.unlink(path)
    except OSError:
        pass
    old = os.environ.get(STATE_ENV_VAR)
    try:
        os.environ[STATE_ENV_VAR] = path
        yield path
    finally:
        if old is None:
            os.environ.pop(STATE_ENV_VAR, None)
        else:
            os.environ[STATE_ENV_VAR] = old
        try:
            os.unlink(path)
        except OSError:
            pass


def _rq(*argv: str, state_file: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(SCRIPTS / "remote_queue.py"),
         "--state-file", state_file, *argv],
        cwd=str(REPO), capture_output=True, text=True, timeout=60)


def _enqueue(state_file: str, label: str, cmd: str = "echo hi",
             host: str = "any", priority: str = "P1") -> dict:
    proc = _rq("enqueue", "--label", label, "--cmd", cmd, "--host", host,
               "--priority", priority, state_file=state_file)
    assert proc.returncode == 0, (
        f"enqueue failed: {proc.stdout[-1000:]} {proc.stderr[-1000:]}")
    return json.loads(proc.stdout)


def _write_remotes(hosts: list[dict]) -> str:
    fd, path = tempfile.mkstemp(prefix="remotes-test-", suffix=".json")
    os.close(fd)
    Path(path).write_text(json.dumps({"hosts": hosts, "probed": True}),
                           encoding="utf-8")
    return path


IDLE_HOSTS = [
    {"host": "aarch64-darwin-1.lan", "state": "idle", "detail": "q idle",
     "progress_pct": None, "eta": ""},
    {"host": "aarch64-darwin-3.lan", "state": "idle", "detail": "q idle",
     "progress_pct": None, "eta": ""},
    {"host": "aarch64-darwin-4.lan", "state": "active",
     "detail": "run_full_testsuite_matrix", "progress_pct": 12.0, "eta": ""},
    {"host": "aarch64-darwin-5.lan", "state": "offline", "detail": "SSH down",
     "progress_pct": None, "eta": ""},
]


class QueuePositiveTest(unittest.TestCase):
    """Positive (+): priority order, affinity, completion, server API, HTML."""

    def test_priority_order_p0_first_then_p1(self) -> None:
        fd, state = tempfile.mkstemp(prefix="rq-prio-", suffix=".json")
        os.close(fd)
        os.unlink(state)
        try:
            _enqueue(state, "low", priority="P2")
            _enqueue(state, "urgent", priority="P0")
            _enqueue(state, "mid", priority="P1")
            remotes = _write_remotes([dict(IDLE_HOSTS[0])])
            try:
                proc = _rq("dispatch-once", "--remotes-json", remotes,
                           "--dry-run", state_file=state)
                self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
                plan = json.loads(proc.stdout)
                self.assertTrue(plan["dry_run"])
                self.assertEqual(len(plan["assignments"]), 1)
                self.assertEqual(plan["assignments"][0]["id"], "job-0002")
                self.assertEqual(
                    plan["assignments"][0]["host"],
                    "aarch64-darwin-1.lan")
            finally:
                os.unlink(remotes)
        finally:
            try:
                os.unlink(state)
            except OSError:
                pass

    def test_affinity_honored_and_busy_hosts_never_booked(self) -> None:
        fd, state = tempfile.mkstemp(prefix="rq-aff-", suffix=".json")
        os.close(fd)
        os.unlink(state)
        try:
            job_a = _enqueue(state, "bulk", priority="P2")
            job_b = _enqueue(state, "normal", priority="P1")
            job_c = _enqueue(state, "darwin3-only", host="aarch64-darwin-3.lan",
                             priority="P0")
            remotes = _write_remotes([dict(h) for h in IDLE_HOSTS])
            try:
                proc = _rq("dispatch-once", "--remotes-json", remotes,
                           "--dry-run", state_file=state)
                self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
                plan = json.loads(proc.stdout)
                by_host = {a["host"]: a["id"]
                           for a in plan["assignments"]}
                # darwin-1 (first idle): P0 job is darwin-3-only, so P1 wins.
                self.assertEqual(by_host.get("aarch64-darwin-1.lan"),
                                 job_b["id"])
                # darwin-3: affinity-pinned P0 wins over the P2 bulk job.
                self.assertEqual(by_host.get("aarch64-darwin-3.lan"),
                                 job_c["id"])
                # active/offline hosts are never double-booked.
                self.assertNotIn("aarch64-darwin-4.lan", by_host)
                self.assertNotIn("aarch64-darwin-5.lan", by_host)
                assigned = set(by_host.values())
                self.assertNotIn(job_a["id"], assigned)
            finally:
                os.unlink(remotes)
        finally:
            try:
                os.unlink(state)
            except OSError:
                pass

    def test_complete_rc0_done_rc1_failed_and_recent_kept(self) -> None:
        with isolated_queue_file() as state:
            self.assertEqual(_enqueue(state, "one")["id"], "job-0001")
            self.assertEqual(_enqueue(state, "two")["id"], "job-0002")
            launched: list[tuple[str, dict, str]] = []

            def _fake_launch(state_file: str, job: dict,
                             host: str) -> bool:
                launched.append((state_file, job, host))
                return True

            hosts = [dict(IDLE_HOSTS[0]), dict(IDLE_HOSTS[1])]
            got = remote_queue.dispatch_once(hosts, state_file=state,
                                             launcher=_fake_launch)
            self.assertEqual(len(got), 2)
            self.assertEqual(len(launched), 2)
            snap = remote_queue.snapshot(state)
            self.assertEqual(snap["counts"]["running"], 2)
            proc = _rq("complete", "--id", "job-0001", "--rc", "0",
                       state_file=state)
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            self.assertEqual(json.loads(proc.stdout)["status"], "done")
            proc = _rq("complete", "--id", "job-0002", "--rc", "1",
                       state_file=state)
            self.assertEqual(proc.returncode, 0, proc.stderr[-500:])
            self.assertEqual(json.loads(proc.stdout)["status"], "failed")
            snap = remote_queue.snapshot(state)
            self.assertEqual(snap["counts"]["done"], 1)
            self.assertEqual(snap["counts"]["failed"], 1)
            self.assertEqual(snap["counts"]["running"], 0)
            recent_ids = [r["id"] for r in snap["recent"]]
            self.assertIn("job-0001", recent_ids)
            self.assertIn("job-0002", recent_ids)

    def test_cockpit_api_queue_and_live_carry_queue(self) -> None:
        server, stop = cockpit.build_server(REPO, 0, watch=False,
                                            dispatch_queue=False)
        port = server.server_address[1]
        thread = threading.Thread(
            target=server.serve_forever, kwargs={"poll_interval": 0.05},
            daemon=True)
        thread.start()
        try:
            deadline = time.time() + 10.0
            while time.time() < deadline:
                try:
                    with socket.create_connection(("127.0.0.1", port),
                                                  timeout=1):
                        break
                except OSError:
                    time.sleep(0.05)

            def _get(path: str):
                url = f"http://127.0.0.1:{port}{path}"
                try:
                    with urllib.request.urlopen(url, timeout=15) as resp:
                        return (resp.status, resp.read(),
                                resp.headers.get("Content-Type", ""))
                except urllib.error.HTTPError as exc:
                    return (exc.code, exc.read(), "")

            status, body, ctype = _get("/api/queue")
            self.assertEqual(status, 200)
            self.assertIn("application/json", ctype)
            queue = json.loads(body.decode("utf-8"))
            for key in ("counts", "running", "queued", "recent"):
                self.assertIn(key, queue)
            for key in ("queued", "running", "done", "failed",
                        "cancelled"):
                self.assertIn(key, queue["counts"])
            status, body, _ = _get("/api/live")
            self.assertEqual(status, 200)
            payload = json.loads(body.decode("utf-8"))
            self.assertIn("queue", payload)
            self.assertIn("counts", payload["queue"])
        finally:
            stop.set()
            server.shutdown()
            thread.join(timeout=10)
            server.server_close()

    def test_sse_live_payload_carries_remotes_and_queue(self) -> None:
        server, stop = cockpit.build_server(REPO, 0, watch=False,
                                            dispatch_queue=False)
        port = server.server_address[1]
        thread = threading.Thread(
            target=server.serve_forever, kwargs={"poll_interval": 0.05},
            daemon=True)
        thread.start()
        try:
            deadline = time.time() + 10.0
            while time.time() < deadline:
                try:
                    with socket.create_connection(("127.0.0.1", port),
                                                  timeout=1):
                        break
                except OSError:
                    time.sleep(0.05)
            url = f"http://127.0.0.1:{port}/events"
            req = urllib.request.Request(
                url, headers={"Accept": "text/event-stream"})
            with urllib.request.urlopen(req, timeout=20) as resp:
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
            payload = json.loads(
                first.split(b"data:", 1)[1].split(b"\n")[0].decode("utf-8"))
            self.assertEqual(payload.get("type"), "live")
            self.assertIn("remotes", payload)
            self.assertIn("queue", payload)
            self.assertIsInstance(payload["remotes"], list)
            self.assertIn("counts", payload["queue"])
        finally:
            stop.set()
            server.shutdown()
            thread.join(timeout=10)
            server.server_close()

    def test_rendered_dashboard_carries_queue_panel(self) -> None:
        html_text = (REPORTS / "project-dashboard.html").read_text(
            encoding="utf-8")
        self.assertIn('id="remote-queue-panel"', html_text)
        self.assertIn("Remote Build Queue", html_text)
        self.assertIn('data-remote-host="aarch64-darwin-3.lan"', html_text)
        for host in ("aarch64-darwin-1.lan", "aarch64-darwin-3.lan",
                     "aarch64-darwin-4.lan", "aarch64-darwin-5.lan"):
            with self.subTest(host=host):
                self.assertEqual(
                    html_text.count(f'data-remote-host="{host}"'), 1,
                    f"{host} must appear exactly once (card only, no duplicate table)")
        self.assertIn("remote-state-pill", html_text)
        self.assertIn('class="remote-detail mono" title="', html_text)
        scripts_dir = str(Path(__file__).resolve().parents[2] / "scripts")
        if scripts_dir not in sys.path:
            sys.path.insert(0, scripts_dir)
        import render_project_dashboard as rpd
        self.assertEqual(
            rpd._summarize_remote_detail(
                "-B -u /nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src/"
                "testsuite/driver/runtests.py --config-file /nix/store/foo"
            ),
            "runtests.py · GHC 9.14 testsuite",
        )
        self.assertEqual(
            rpd._summarize_remote_detail(
                "scripts/run_native_vs_jvm_bench.py --tier all --mode warm "
                "--opt O1 --jvm both --compiler all"
            ),
            "bench: tier=all warm O1 both",
        )
        self.assertEqual(
            rpd._summarize_remote_detail("reachable, queue idle"),
            "reachable, queue idle",
        )
        for pill in ("Running (", "Queued (", "Recent Done ("):
            self.assertIn(pill, html_text)
        self.assertIn("Priority", html_text)
        # The old combined "Elapsed / RC" column was deliberately split
        # per band (dashboard queue redesign dropping cryptic "RC n/a";
        # RC now rides in the Status cell as "failed (rc=N)"). Assert all
        # three replacement headers instead of the removed combined one.
        for header in ("<th>Wait</th>", "<th>Elapsed</th>",
                       "<th>Duration</th>"):
            self.assertIn(header, html_text)


class QueueNegativeTest(unittest.TestCase):
    """Negative (-): invalid inputs fail closed; concurrency stays atomic."""

    def test_invalid_inputs_fail_closed_and_queue_unchanged(self) -> None:
        fd, state = tempfile.mkstemp(prefix="rq-neg-", suffix=".json")
        os.close(fd)
        os.unlink(state)
        try:
            cases = [
                ("enqueue", "--label", "x", "--cmd", "echo hi",
                 "--priority", "P9"),
                ("enqueue", "--label", "x", "--cmd", "echo hi",
                 "--host", "evil.lan"),
                ("enqueue", "--label", "", "--cmd", "echo hi"),
                ("enqueue", "--label", "x", "--cmd", ""),
                ("enqueue", "--label", "   ", "--cmd", "echo hi"),
                ("enqueue", "--label", "x", "--cmd", "echo hi",
                 "--timeout-s", "0"),
                ("enqueue", "--label", "x", "--cmd", "echo hi",
                 "--timeout-s", "-5"),
                ("enqueue", "--label", "x", "--cmd", "echo hi",
                 "--timeout-s", "99999"),
                ("cancel", "--id", "job-4242"),
                ("complete", "--id", "job-4242", "--rc", "0"),
            ]
            for argv in cases:
                with self.subTest(argv=argv):
                    proc = _rq(*argv, state_file=state)
                    self.assertNotEqual(
                        proc.returncode, 0, f"{argv} must fail closed")
            # A queued job cannot be completed without running first.
            _enqueue(state, "stuck")
            proc = _rq("complete", "--id", "job-0001", "--rc", "0",
                       state_file=state)
            self.assertNotEqual(proc.returncode, 0)
            snap = remote_queue.snapshot(state)
            self.assertEqual(snap["counts"]["queued"], 1)
            self.assertEqual(snap["counts"]["running"], 0)
            # A dry-run against an unreadable remotes file fails closed.
            proc = _rq("dispatch-once", "--remotes-json",
                       "/nonexistent/rq-remotes.json", "--dry-run",
                       state_file=state)
            self.assertNotEqual(proc.returncode, 0)
        finally:
            try:
                os.unlink(state)
            except OSError:
                pass

    def test_concurrent_enqueue_stays_atomic(self) -> None:
        fd, state = tempfile.mkstemp(prefix="rq-conc-", suffix=".json")
        os.close(fd)
        os.unlink(state)
        try:
            import concurrent.futures
            total = 8 * 5

            def _one(n: int) -> str:
                proc = _rq("enqueue", "--label", f"job-{n:03d}",
                           "--cmd", f"echo {n}", state_file=state)
                assert proc.returncode == 0, proc.stderr[-500:]
                return json.loads(proc.stdout)["id"]

            with concurrent.futures.ThreadPoolExecutor(
                    max_workers=8) as pool:
                ids = list(pool.map(_one, range(total)))
            self.assertEqual(len(set(ids)), total,
                             "concurrent enqueues lost or duped jobs")
            with open(state, encoding="utf-8") as fh:
                stored = json.load(fh)
            self.assertEqual(len(stored["jobs"]), total)
        finally:
            try:
                os.unlink(state)
            except OSError:
                pass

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
        # The in-place patch helpers must only exist past the guard.
        self.assertLess(ret, js.index("patchRemotes"))
        self.assertLess(ret, js.index("patchQueue"))
        self.assertLess(ret, js.index("patchLive"))


class QueueRegressionTest(unittest.TestCase):
    """Regression: chrome triad, fast cockpit classes, dashboard gates."""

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

    def test_live_cockpit_fast_server_classes_stay_green(self) -> None:
        for dotted in (
                "tests.foundation.test_live_cockpit_and_gantt_autofill_triad"
                ".LiveCockpitNegativeTest.test_file_mode_stays_silent_with_zero_network_calls",
                "tests.foundation.test_live_cockpit_and_gantt_autofill_triad"
                ".LiveCockpitNegativeTest.test_path_traversal_refused",
                "tests.foundation.test_live_cockpit_and_gantt_autofill_triad"
                ".LiveCockpitPositiveTest.test_api_live_returns_fast_valid_json",
                "tests.foundation.test_live_cockpit_and_gantt_autofill_triad"
                ".LiveCockpitPositiveTest.test_static_dashboard_served",
                "tests.foundation.test_live_cockpit_and_gantt_autofill_triad"
                ".LiveCockpitPositiveTest.test_root_redirects_to_project_dashboard",
                "tests.foundation.test_live_cockpit_and_gantt_autofill_triad"
                ".LiveCockpitPositiveTest.test_sse_streams_live_heartbeat"):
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
