#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 81 INV-QUAL-007 triad: BUILDQUEUE idle dispatch + job log viewer.

Regression:
- ``BUILDQUEUE.md`` ``## Queued`` jobs are actually claimed and dispatched
  onto idle remote Macs (the bug: N queued jobs sat idle while
  ``darwin-3``/``darwin-5`` were idle), while respecting the
  ``darwin-1`` loadavg >= 6.0 guard and never double-booking a busy host.

Positive (+):
- ``GET /api/queue/log?id=<known_id>`` returns 200 with local cached log
  content and metadata (id/label/host/status/rc/cmd/remote_log/source).
- ``render_queue_panel`` emits ``.q-log-btn`` on Active and Completed rows.
- ``isBusy()`` in ``dashboard_chrome.live_client_js`` checks
  ``#jobLogModal`` so SSE never reloads while a log is open.

Negative (-):
- ``GET /api/queue/log?id=../../etc/passwd``, missing ``id``, and unknown
  ``id`` fail closed with 400/404 and zero file leakage.
"""

from __future__ import annotations

import importlib.util
import json
import os
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


buildqueue = _load("buildqueue")
cockpit = _load("cockpit_server")
chrome = _load("dashboard_chrome")
render = _load("render_project_dashboard")
remote_queue = _load("remote_queue")

MINI_QUEUE = """# Mini Queue

## Queued

- [ ] **low job** `[id:q-low] [P2] [host:any] [timeout:60s] [cmd:echo low]`
- [ ] **high job** `[id:q-high] [P0] [host:any] [timeout:60s] [cmd:echo high]`
- [ ] **pinned job** `[id:q-pin] [P1] [host:aarch64-darwin-5.lan] [timeout:60s] [cmd:echo pin]`
- [ ] **preset job** `[id:q-pre] [P1] [host:any] [timeout:60s] [preset:stock-runtests-refresh]`

## Standing Auto-Refill

## Completed (Recent)
"""


def _write(path: Path, text: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def _idle(host: str, loadavg=None) -> dict:
    entry: dict = {"host": host, "state": "idle"}
    if loadavg is not None:
        entry["loadavg"] = loadavg
    return entry


class BuildqueueDispatchTest(unittest.TestCase):
    """Regression: queued BUILDQUEUE jobs reach idle hosts."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="lane81-bq-"))
        self.queue = self.tmp / "BUILDQUEUE.md"
        self.runtime = self.tmp / "runtime.json"
        _write(self.queue, MINI_QUEUE)
        # Isolate the server-owned remote queue: empty state file.
        fd, rq_path = tempfile.mkstemp(prefix="lane81-rq-",
                                       suffix=".json")
        os.close(fd)
        Path(rq_path).write_text(
            json.dumps({"schema_version": 1, "jobs": []}),
            encoding="utf-8")
        self.rq_path = rq_path
        self.old_rq = os.environ.get("JVM_GHC_REMOTE_QUEUE_FILE")
        os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = rq_path
        self.old_logs = os.environ.get("JVM_GHC_BUILDER_LOGS")
        os.environ["JVM_GHC_BUILDER_LOGS"] = str(self.tmp / "logs")

    def tearDown(self) -> None:
        if self.old_rq is None:
            os.environ.pop("JVM_GHC_REMOTE_QUEUE_FILE", None)
        else:
            os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = self.old_rq
        if self.old_logs is None:
            os.environ.pop("JVM_GHC_BUILDER_LOGS", None)
        else:
            os.environ["JVM_GHC_BUILDER_LOGS"] = self.old_logs
        try:
            os.unlink(self.rq_path)
        except OSError:
            pass

    def _hosts(self, **over) -> list[dict]:
        hosts = [_idle("aarch64-darwin-3.lan"),
                 _idle("aarch64-darwin-5.lan"),
                 {"host": "aarch64-darwin-4.lan", "state": "offline"},
                 _idle("aarch64-darwin-1.lan", loadavg=1.0)]
        for h in hosts:
            if h["host"] in over:
                h.update(over[h["host"]])
        return hosts

    def test_dry_run_claims_queued_onto_idle_hosts(self) -> None:
        """4 queued jobs + 3 idle Macs -> 3 planned assignments, no SSH."""
        plans = buildqueue.dispatch_idle_hosts(
            self._hosts(), str(self.queue), str(self.runtime),
            str(REPO), dry_run=True)
        self.assertEqual(len(plans), 3)
        by_host = {p["host"]: p["id"] for p in plans}
        # P0 first on darwin-3, pinned job only fits darwin-5.
        self.assertEqual(by_host["aarch64-darwin-3.lan"], "q-high")
        self.assertEqual(by_host["aarch64-darwin-5.lan"], "q-pin")
        self.assertTrue(all(p["dry_run"] for p in plans))
        # Dry run mutates nothing: no runtime file, queue untouched.
        self.assertFalse(self.runtime.exists())
        parsed = buildqueue.parse_queue_file(str(self.queue))
        self.assertEqual(len(parsed["queued"]), 4)

    def test_never_double_books_busy_host(self) -> None:
        """A host with a running job (either backend) gets no new job."""
        claimed = buildqueue.claim(
            "q-high", "aarch64-darwin-3.lan", str(self.queue),
            str(self.runtime))
        self.assertEqual(claimed["host"], "aarch64-darwin-3.lan")
        plans = buildqueue.dispatch_idle_hosts(
            self._hosts(), str(self.queue), str(self.runtime),
            str(REPO), dry_run=True)
        hosts = {p["host"] for p in plans}
        self.assertNotIn("aarch64-darwin-3.lan", hosts)
        ids = [p["id"] for p in plans]
        self.assertNotIn("q-high", ids)

    def test_remote_queue_running_blocks_host(self) -> None:
        """A ``running`` job in remote-queue.json also blocks that host."""
        state = {"schema_version": 1, "jobs": [{
            "id": "job-0001", "label": "other", "cmd": "echo hi",
            "host_affinity": "any", "priority": "P1", "status": "running",
            "assigned_host": "aarch64-darwin-5.lan", "remote_log": None,
            "enqueued_at": 0.0, "started_at": 0.0, "finished_at": None,
            "rc": None, "timeout_s": 60}]}
        Path(self.rq_path).write_text(json.dumps(state), encoding="utf-8")
        plans = buildqueue.dispatch_idle_hosts(
            self._hosts(), str(self.queue), str(self.runtime),
            str(REPO), dry_run=True)
        hosts = {p["host"] for p in plans}
        self.assertNotIn("aarch64-darwin-5.lan", hosts)

    def test_darwin1_hot_load_guard(self) -> None:
        """darwin-1 at loadavg >= 6.0 is skipped; cool darwin-1 dispatches."""
        hot = self._hosts(**{"aarch64-darwin-1.lan": {"loadavg": 9.5},
                             "aarch64-darwin-3.lan": {"state": "offline"},
                             "aarch64-darwin-5.lan": {"state": "offline"}})
        self.assertEqual(buildqueue.dispatch_idle_hosts(
            hot, str(self.queue), str(self.runtime), str(REPO),
            dry_run=True), [])
        cool = self._hosts(**{"aarch64-darwin-1.lan": {"loadavg": 1.0},
                              "aarch64-darwin-3.lan": {"state": "offline"},
                              "aarch64-darwin-5.lan": {"state": "offline"}})
        plans = buildqueue.dispatch_idle_hosts(
            cool, str(self.queue), str(self.runtime), str(REPO),
            dry_run=True)
        self.assertEqual(len(plans), 1)
        self.assertEqual(plans[0]["host"], "aarch64-darwin-1.lan")

    def test_real_claim_and_complete_round_trip_with_launcher(self) -> None:
        """Non-dry-run claims via injected launcher (no SSH) then completes."""
        launched: list = []

        def _fake(job, host, rlog, qf, rf, rd):
            launched.append((job["id"], host, rlog))
            return True

        plans = buildqueue.dispatch_idle_hosts(
            [_idle("aarch64-darwin-3.lan")],
            str(self.queue), str(self.runtime), str(REPO),
            dry_run=False, launcher=_fake)
        self.assertEqual(len(plans), 1)
        self.assertFalse(plans[0]["dry_run"])
        jid, host, rlog = launched[0]
        self.assertEqual(host, "aarch64-darwin-3.lan")
        rt = buildqueue.load_runtime(str(self.runtime))
        self.assertIn(jid, rt.get("running", {}))
        done = buildqueue.complete(
            jid, host, 0, "7s", None, str(self.queue), str(self.runtime))
        self.assertEqual(done["rc"], 0)
        rt2 = buildqueue.load_runtime(str(self.runtime))
        self.assertNotIn(jid, rt2.get("running", {}))

    def test_parse_done_trailer(self) -> None:
        tail = ("building...\n"
                "REMOTE_QUEUE_DONE id=q-high rc=3\n"
                "trailing\n")
        self.assertEqual(buildqueue._parse_done_rc(tail, "q-high"), 3)
        self.assertIsNone(buildqueue._parse_done_rc("no trailer\n", "q-high"))
        self.assertIsNone(
            buildqueue._parse_done_rc("REMOTE_QUEUE_DONE id=other rc=0\n",
                                      "q-high"))


class QueueLogEndpointTest(unittest.TestCase):
    """Positive (+) and negative (-) for GET /api/queue/log."""

    def _restore_test_env(self) -> None:
        for key, old in (("JVM_GHC_BUILDER_LOGS", self.old_logs),
                         ("JVM_GHC_REMOTE_QUEUE_FILE", self.old_rq),
                         ("JVM_GHC_BUILDQUEUE_RUNTIME", self.old_rt)):
            if old is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = old

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="lane81-log-"))
        self.old_logs = os.environ.get("JVM_GHC_BUILDER_LOGS")
        os.environ["JVM_GHC_BUILDER_LOGS"] = str(self.tmp / "logs")
        self.old_rq = os.environ.get("JVM_GHC_REMOTE_QUEUE_FILE")
        fd, rq_path = tempfile.mkstemp(prefix="lane81-log-rq-",
                                       suffix=".json")
        os.close(fd)
        self.rq_path = rq_path
        os.environ["JVM_GHC_REMOTE_QUEUE_FILE"] = rq_path
        self.old_rt = os.environ.get("JVM_GHC_BUILDQUEUE_RUNTIME")
        os.environ["JVM_GHC_BUILDQUEUE_RUNTIME"] = str(
            self.tmp / "runtime.json")
        # File setup below can raise; restore even then (tearDown
        # never runs when setUp fails).
        self.addCleanup(self._restore_test_env)
        self.repo = self.tmp / "repo"
        (self.repo / "BUILDQUEUE.md").parent.mkdir(parents=True,
                                                   exist_ok=True)
        _write(self.repo / "BUILDQUEUE.md", MINI_QUEUE)

    def tearDown(self) -> None:
        self._restore_test_env()
        try:
            os.unlink(self.rq_path)
        except OSError:
            pass

    def _seed_remote_done(self, jid="job-0007"):
        state = {"schema_version": 1, "jobs": [{
            "id": jid, "label": "nightly bench", "cmd": "echo bench",
            "host_affinity": "any", "priority": "P1", "status": "failed",
            "assigned_host": "aarch64-darwin-3.lan",
            "remote_log": f"/tmp/jvm-ghc-events/builders/{jid}.log",
            "enqueued_at": 1.0, "started_at": 2.0, "finished_at": 9.0,
            "rc": 3, "timeout_s": 60}]}
        Path(self.rq_path).write_text(json.dumps(state), encoding="utf-8")
        return jid

    def test_negative_path_traversal_missing_unknown(self) -> None:
        code, payload = cockpit.queue_log_response(
            "../../etc/passwd", self.repo)
        self.assertEqual(code, 400)
        self.assertFalse(payload["ok"])
        code, payload = cockpit.queue_log_response("", self.repo)
        self.assertEqual(code, 400)
        code, payload = cockpit.queue_log_response(
            "no-such-job-zzz", self.repo)
        self.assertEqual(code, 404)
        self.assertFalse(payload["ok"])
        # Zero file leakage: no error message echoes file contents.
        blob = json.dumps(payload)
        self.assertNotIn("root:", blob)

    def test_positive_local_cache_served_with_metadata(self) -> None:
        jid = self._seed_remote_done()
        logdir = Path(os.environ["JVM_GHC_BUILDER_LOGS"])
        logdir.mkdir(parents=True, exist_ok=True)
        (logdir / f"{jid}.log").write_text(
            "line1\nline2 bench output\n", encoding="utf-8")
        code, payload = cockpit.queue_log_response(jid, self.repo)
        self.assertEqual(code, 200)
        self.assertTrue(payload["ok"])
        self.assertEqual(payload["id"], jid)
        self.assertEqual(payload["host"], "aarch64-darwin-3.lan")
        self.assertEqual(payload["status"], "failed")
        self.assertEqual(payload["rc"], 3)
        self.assertIn("echo bench", payload["cmd"])
        self.assertTrue(payload["remote_log"].endswith(f"{jid}.log"))
        self.assertIn("line2 bench output", payload["log"])
        self.assertEqual(payload["source"], "local")


class QueuePanelButtonsTest(unittest.TestCase):
    """Positive (+): Log buttons on Active/Completed rows + isBusy guard."""

    def test_render_queue_panel_log_buttons(self) -> None:
        queue = {
            "counts": {"running": 1, "queued": 1, "done": 1,
                       "failed": 0, "cancelled": 0},
            "running": [{"id": "job-1", "label": "active build",
                         "host": "aarch64-darwin-3.lan",
                         "status": "running", "rc": None, "elapsed_s": 5,
                         "remote_log": "/tmp/jvm-ghc-events/builders/"
                                       "job-1.log"}],
            "queued": [{"id": "job-2", "label": "waiting build",
                        "priority": "P1", "host": "any",
                        "status": "queued", "rc": None, "elapsed_s": None}],
            "recent": [{"id": "job-0", "label": "failed build",
                        "host": "aarch64-darwin-5.lan",
                        "status": "failed", "rc": 2, "elapsed_s": 9,
                        "remote_log": "/tmp/jvm-ghc-events/builders/"
                                      "job-0.log"}],
        }
        html = render.render_queue_panel(queue)
        self.assertIn('class="q-log-btn"', html)
        self.assertIn('data-job-id="job-1"', html)
        self.assertIn('data-job-id="job-0"', html)
        # Waiting rows keep no Log button (no log exists yet).
        self.assertNotIn('data-job-id="job-2"', html)
        # Remote paths ride along as title fallback hints.
        self.assertIn("/tmp/jvm-ghc-events/builders/job-1.log", html)
        self.assertIn('title="rc=2">failed</span>', html)

    def test_cockpit_partial_log_buttons(self) -> None:
        queue = {
            "counts": {"running": 1, "queued": 0, "done": 1,
                       "failed": 0, "cancelled": 0},
            "running": [{"id": "job-9", "label": "run",
                         "host": "aarch64-darwin-4.lan",
                         "status": "running", "rc": None,
                         "elapsed_s": 3,
                         "remote_log": "/tmp/jvm-ghc-events/builders/"
                                       "job-9.log"}],
            "queued": [],
            "recent": [{"id": "job-8", "label": "old",
                        "host": "aarch64-darwin-4.lan",
                        "status": "done", "rc": 0, "elapsed_s": 4,
                        "remote_log": None}],
        }
        html = cockpit.queue_partial_html(queue)
        self.assertIn('class="q-log-btn"', html)
        self.assertIn('data-job-id="job-9"', html)
        self.assertIn('data-job-id="job-8"', html)

    def test_live_client_js_modal_and_isbusy(self) -> None:
        js = chrome.live_client_js()
        for token in ("jobLogModal", "q-log-btn", "data-open",
                      "jobLogOpen", "jobLogHide", "jobLogShow",
                      "jobLogEnsure", "/api/queue/log",
                      "getElementById(\"jobLogModal\")"):
            self.assertIn(token, js)
        busy = js.split("function isBusy()", 1)[1]
        self.assertIn("jobLogModal", busy.split("function ", 1)[0])

    def test_log_button_escapes_hostile_ids(self) -> None:
        html = cockpit._queue_log_button('"><script>alert(1)</script>',
                                         '/tmp/x.log')
        self.assertNotIn("<script>", html)
        self.assertIn("&quot;", html)


if __name__ == "__main__":
    unittest.main()