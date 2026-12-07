#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad tests (+ / - / regression) for event-driven cockpit wakeup.

Covers the ``remote_wake`` event in ``scripts/cockpit_server.py`` and the
best-effort wake push in ``scripts/remote_queue.py``:

- Regression: ``remote_daemon`` wakes in ``< 0.5s`` when
  ``state.remote_wake.set()`` is called (with ``interval=60.0``), instead
  of blocking for the full 60s poll fallback.
- Positive: ``watch_daemon`` detects writes to
  ``.build/fleet/status.json`` and the active ``remote-queue.json``,
  triggering ``request_refresh`` + ``state.remote_wake.set()``.
- Positive: ``POST /api/wake`` on a local ephemeral-port server sets
  ``remote_wake``, bumps ``state.gen``, and returns ``200 {"ok": true}``.
- Positive: ``cmd_enqueue`` / ``cmd_complete`` still return ``0`` with
  wake pushes disabled (hooks never slow down or fail queue commands).
- Negative: ``_notify_cockpit_wake`` returns ``False`` cleanly (never
  raises) on an unreachable port or with ``GHC_JVM_NO_COCKPIT_WAKE=1``.

100% hermetic: zero live SSH, no dependence on port 8787 (ephemeral
ports + closed-port refusal only). ``probe_remotes`` and
``request_refresh`` are stubbed wherever a background daemon would
otherwise touch the network or spawn the refresh driver.
"""

from __future__ import annotations

import json
import os
import socket
import sys
import tempfile
import threading
import time
import types
import unittest
import urllib.request
from http.server import ThreadingHTTPServer
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import cockpit_server as cockpit
from scripts import remote_queue as rq


def _free_port() -> int:
    """An ephemeral port that is closed (connection-refused) right now."""
    sock = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    sock.bind(("127.0.0.1", 0))
    port = sock.getsockname()[1]
    sock.close()
    return port


def _wait_until(pred, timeout_s: float = 10.0,
                step_s: float = 0.02) -> bool:
    """Poll *pred* until true or the deadline; never raises."""
    deadline = time.monotonic() + timeout_s
    while time.monotonic() < deadline:
        try:
            if pred():
                return True
        except Exception:
            pass
        time.sleep(step_s)
    try:
        return bool(pred())
    except Exception:
        return False


class RemoteDaemonWakeRegressionTest(unittest.TestCase):
    """Regression: ``remote_wake`` interrupts the 45s/60s poll fallback."""

    def test_remote_daemon_wakes_in_under_half_second(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            state = cockpit.CockpitState(Path(tmp))
            stop = threading.Event()
            ticks: list[float] = []
            with mock.patch.object(
                    cockpit, "probe_remotes",
                    lambda s: ticks.append(time.monotonic())):
                worker = threading.Thread(
                    target=cockpit.remote_daemon,
                    args=(state, stop), kwargs={"interval": 60.0},
                    daemon=True)
                worker.start()
                try:
                    # First tick runs immediately (probe-first ordering).
                    self.assertTrue(
                        _wait_until(lambda: len(ticks) >= 1),
                        "remote_daemon never ran its first tick")
                    # The daemon is now parked in the 60s fallback wait:
                    # one wake must trigger the second tick in < 0.5s.
                    t0 = time.monotonic()
                    state.remote_wake.set()
                    self.assertTrue(
                        _wait_until(lambda: len(ticks) >= 2),
                        "remote_daemon ignored remote_wake "
                        "(would block the full 60s)")
                    elapsed = ticks[1] - t0
                    self.assertLess(
                        elapsed, 0.5,
                        f"wake took {elapsed:.3f}s; want < 0.5s")
                finally:
                    stop.set()
                    state.remote_wake.set()
                    worker.join(timeout=10)
                    self.assertFalse(
                        worker.is_alive(),
                        "remote_daemon did not honor stop")

    def test_remote_daemon_stop_still_honored(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            state = cockpit.CockpitState(Path(tmp))
            stop = threading.Event()
            with mock.patch.object(
                    cockpit, "probe_remotes", lambda s: None):
                worker = threading.Thread(
                    target=cockpit.remote_daemon,
                    args=(state, stop), kwargs={"interval": 60.0},
                    daemon=True)
                worker.start()
                try:
                    time.sleep(0.1)
                    stop.set()
                    worker.join(timeout=10)
                    self.assertFalse(worker.is_alive())
                finally:
                    stop.set()


class WatchDaemonFleetQueueTest(unittest.TestCase):
    """Positive: fleet/queue file writes refresh + wake immediately."""

    def test_watch_detects_fleet_and_queue_writes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            repo = Path(tmp)
            queue_file = repo / "remote-queue.json"
            env = {rq.STATE_ENV_VAR: str(queue_file)}
            with mock.patch.dict(os.environ, env, clear=False):
                state = cockpit.CockpitState(repo)
                # Sanity: helper observes the absent-files baseline.
                fleet_mtime, queue_mtime = (
                    cockpit._fleet_and_queue_mtimes(repo))
                self.assertIsNone(fleet_mtime)
                self.assertIsNone(queue_mtime)

                refresh_calls: list[float] = []
                stop = threading.Event()
                with mock.patch.object(
                        cockpit, "request_refresh",
                        lambda s: refresh_calls.append(time.time())
                        or True):
                    watcher = threading.Thread(
                        target=cockpit.watch_daemon,
                        args=(state, stop),
                        kwargs={"poll": 0.05, "debounce": 0},
                        daemon=True)
                    gen0 = state.gen
                    watcher.start()
                    try:
                        time.sleep(0.15)
                        fleet = (repo / ".build" / "fleet"
                                 / "status.json")
                        fleet.parent.mkdir(parents=True, exist_ok=True)
                        fleet.write_text(
                            json.dumps({"hosts": []}),
                            encoding="utf-8")
                        queue_file.write_text(json.dumps({
                            "schema_version": 1,
                            "updated_at": time.time(),
                            "jobs": [],
                        }), encoding="utf-8")
                        self.assertTrue(
                            _wait_until(state.remote_wake.is_set),
                            "watch_daemon did not set remote_wake "
                            "on queue-file change")
                        self.assertTrue(
                            _wait_until(lambda: len(refresh_calls) >= 1),
                            "watch_daemon did not request_refresh "
                            "on fleet/queue change")
                        self.assertTrue(
                            _wait_until(lambda: state.gen > gen0),
                            "watch_daemon did not bump gen "
                            "on fleet/queue change")
                    finally:
                        stop.set()
                        watcher.join(timeout=10)
                        self.assertFalse(watcher.is_alive())

    def test_fleet_and_queue_mtimes_missing_is_none(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "no-such-queue.json"
            with mock.patch.dict(
                    os.environ, {rq.STATE_ENV_VAR: str(missing)},
                    clear=False):
                fleet_mtime, queue_mtime = (
                    cockpit._fleet_and_queue_mtimes(Path(tmp)))
                self.assertIsNone(fleet_mtime)
                self.assertIsNone(queue_mtime)


class ApiWakeHandlerTest(unittest.TestCase):
    """Positive: ``POST /api/wake`` wakes, bumps gen, answers 200."""

    def _serve(self, state: cockpit.CockpitState):
        handler = type("_WakeTestHandler", (cockpit.CockpitHandler,),
                       {"state": state})
        server = ThreadingHTTPServer(("127.0.0.1", 0), handler)
        thread = threading.Thread(
            target=server.serve_forever,
            kwargs={"poll_interval": 0.02}, daemon=True)
        thread.start()
        return server, thread

    def _post(self, port: int, payload: object | None) -> tuple:
        url = f"http://127.0.0.1:{port}/api/wake"
        data = (json.dumps(payload).encode("utf-8")
                if payload is not None else b"")
        req = urllib.request.Request(
            url, data=data,
            headers={"Content-Type": "application/json"}, method="POST")
        with urllib.request.urlopen(req, timeout=10) as resp:
            return resp.status, json.loads(
                resp.read().decode("utf-8"))

    def test_post_wake_sets_event_bumps_gen_returns_ok(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            state = cockpit.CockpitState(Path(tmp))
            refresh_calls: list[str] = []
            with mock.patch.object(
                    cockpit, "request_refresh",
                    lambda s: refresh_calls.append("x") or True):
                server, thread = self._serve(state)
                try:
                    port = server.server_address[1]
                    gen0 = state.gen
                    status, body = self._post(port, {"reason": "enqueue"})
                    self.assertEqual(status, 200)
                    self.assertEqual(
                        body, {"ok": True, "reason": "enqueue"})
                    self.assertTrue(state.remote_wake.is_set())
                    self.assertEqual(state.gen, gen0 + 1)
                    self.assertEqual(len(refresh_calls), 1)
                finally:
                    server.shutdown()
                    thread.join(timeout=10)
                    server.server_close()

    def test_post_wake_empty_body_still_wakes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            state = cockpit.CockpitState(Path(tmp))
            with mock.patch.object(
                    cockpit, "request_refresh", lambda s: True):
                server, thread = self._serve(state)
                try:
                    port = server.server_address[1]
                    gen0 = state.gen
                    status, body = self._post(port, None)
                    self.assertEqual(status, 200)
                    self.assertEqual(body, {"ok": True, "reason": ""})
                    self.assertTrue(state.remote_wake.is_set())
                    self.assertEqual(state.gen, gen0 + 1)
                finally:
                    server.shutdown()
                    thread.join(timeout=10)
                    server.server_close()

    def test_post_wake_unknown_reason_skips_refresh(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            state = cockpit.CockpitState(Path(tmp))
            refresh_calls: list[str] = []
            with mock.patch.object(
                    cockpit, "request_refresh",
                    lambda s: refresh_calls.append("x") or True):
                server, thread = self._serve(state)
                try:
                    port = server.server_address[1]
                    status, body = self._post(port, {"reason": "nudge"})
                    self.assertEqual(status, 200)
                    self.assertEqual(body, {"ok": True, "reason": "nudge"})
                    self.assertTrue(state.remote_wake.is_set())
                    self.assertEqual(refresh_calls, [])
                finally:
                    server.shutdown()
                    thread.join(timeout=10)
                    server.server_close()


class NotifyCockpitWakeNegativeTest(unittest.TestCase):
    """Negative: wake push fails closed, never raises, never blocks."""

    def test_unreachable_port_returns_false(self) -> None:
        port = _free_port()
        t0 = time.monotonic()
        result = rq._notify_cockpit_wake(
            "enqueue", url=f"http://127.0.0.1:{port}/api/wake",
            timeout_s=0.5)
        self.assertFalse(result)
        self.assertLess(time.monotonic() - t0, 5.0,
                        "wake push must never stall enqueue/complete")

    def test_opt_out_env_returns_false_without_network(self) -> None:
        with mock.patch.dict(
                os.environ, {"GHC_JVM_NO_COCKPIT_WAKE": "1"},
                clear=False):
            with mock.patch("urllib.request.urlopen") as fake_open:
                self.assertFalse(rq._notify_cockpit_wake("enqueue"))
                fake_open.assert_not_called()

    def test_garbage_url_and_timeout_never_raise(self) -> None:
        for url in ("ht!tp://::bogus", "", "http://127.0.0.1:9/x"):
            with self.subTest(url=url):
                self.assertFalse(rq._notify_cockpit_wake(
                    "complete", url=url, timeout_s=0.2))
        port = _free_port()
        self.assertFalse(rq._notify_cockpit_wake(
            "complete",
            url=f"http://127.0.0.1:{port}/api/wake",
            timeout_s="bogus"))  # type: ignore[arg-type]


class QueueHookWakeTest(unittest.TestCase):
    """Positive: enqueue/complete hooks never fail or slow the queue."""

    def _enqueue_args(self, state_file: Path) -> types.SimpleNamespace:
        return types.SimpleNamespace(
            label="wake-hook-job", cmd="echo hi", host="any",
            priority="P1", timeout_s=60, skip_preflight=True,
            quiet_on_success=False, state_file=str(state_file))

    def test_enqueue_and_complete_succeed_with_wake_disabled(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            state_file = Path(tmp) / "remote-queue.json"
            with mock.patch.dict(
                    os.environ,
                    {rq.STATE_ENV_VAR: str(state_file),
                     "GHC_JVM_NO_COCKPIT_WAKE": "1"},
                    clear=False):
                rc = rq.cmd_enqueue(self._enqueue_args(state_file))
                self.assertEqual(rc, 0)
                state = json.loads(
                    state_file.read_text(encoding="utf-8"))
                job_id = state["jobs"][0]["id"]
                # Flip to running so complete accepts it.
                with rq._locked_state(state_file, exclusive=True) as guard:
                    for job in guard.state["jobs"]:
                        if job.get("id") == job_id:
                            job["status"] = "running"
                            job["started_at"] = time.time()
                            job["assigned_host"] = "any"
                    guard.commit(guard.state)
                complete_args = types.SimpleNamespace(
                    id=job_id, rc=0, state_file=str(state_file))
                self.assertEqual(rq.cmd_complete(complete_args), 0)

    def test_enqueue_still_succeeds_when_cockpit_down(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            state_file = Path(tmp) / "remote-queue.json"
            port = _free_port()
            with mock.patch.dict(
                    os.environ,
                    {rq.STATE_ENV_VAR: str(state_file),
                     "GHC_JVM_COCKPIT_WAKE_URL":
                         f"http://127.0.0.1:{port}/api/wake"},
                    clear=False):
                t0 = time.monotonic()
                rc = rq.cmd_enqueue(self._enqueue_args(state_file))
                self.assertEqual(rc, 0)
                self.assertLess(time.monotonic() - t0, 5.0)


if __name__ == "__main__":
    unittest.main()
