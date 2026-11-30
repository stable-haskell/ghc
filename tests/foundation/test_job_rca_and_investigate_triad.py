# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Lane 85 job RCA + Investigate."""

from __future__ import annotations

import inspect
import json
import re
import socket
import sys
import threading
import time
import unittest
import urllib.error
import urllib.request
from http.server import ThreadingHTTPServer
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

import buildqueue as bq  # noqa: E402
import cockpit_server as cockpit  # noqa: E402
import dashboard_chrome as chrome  # noqa: E402
import job_rca as rca  # noqa: E402
import remote_queue as rq  # noqa: E402
import render_project_dashboard as rpd  # noqa: E402

# Exact failing-first reproducer shape: rc=0 trailer on top of swallowed
# per-check failures (the job-0062 false-green incident).
JOB0062_LOG = (
    "PASS SparkAccountingCheck\n"
    "FAIL_OR_MISSING StackCheck rc=1\n"
    "FAIL_OR_MISSING ThrowToAbortRetryCheck rc=1\n"
    "java.lang.ClassNotFoundException: com.example.BenchMain\n"
    "REMOTE_QUEUE_DONE id=job-0062 rc=0\n"
)

FAKE_JOB = {
    "id": "job-0062",
    "label": "bench-tier1",
    "host": "aarch64-darwin-3.lan",
    "status": "failed",
    "rc": 1,
    "cmd": "python3 run_bench.py --tier 1",
    "remote_log": "/tmp/jvm-ghc-events/builders/job-0062.log",
}


def _serve(state: cockpit.CockpitState
           ) -> tuple[ThreadingHTTPServer, threading.Thread, int]:
    cockpit.CockpitHandler.state = state
    server = ThreadingHTTPServer(("127.0.0.1", 0),
                                 cockpit.CockpitHandler)
    port = server.server_address[1]
    thread = threading.Thread(target=server.serve_forever,
                              kwargs={"poll_interval": 0.05},
                              daemon=True)
    thread.start()
    deadline = time.time() + 10.0
    while time.time() < deadline:
        try:
            with socket.create_connection(("127.0.0.1", port), timeout=1):
                break
        except OSError:
            time.sleep(0.05)
    return server, thread, port


def _stop(server: ThreadingHTTPServer, thread: threading.Thread) -> None:
    server.shutdown()
    thread.join(timeout=10)
    server.server_close()


def _post(port: int, path: str, payload: dict) -> tuple[int, dict]:
    body = json.dumps(payload).encode("utf-8")
    req = urllib.request.Request(
        f"http://127.0.0.1:{port}{path}", data=body,
        headers={"Content-Type": "application/json"}, method="POST")
    try:
        with urllib.request.urlopen(req, timeout=15) as resp:
            return resp.status, json.loads(resp.read().decode("utf-8"))
    except urllib.error.HTTPError as exc:
        raw = exc.read().decode("utf-8", errors="replace")
        try:
            return exc.code, json.loads(raw)
        except ValueError:
            return exc.code, {"ok": False, "raw": raw}


def _get(port: int, path: str) -> tuple[int, dict]:
    with urllib.request.urlopen(f"http://127.0.0.1:{port}{path}",
                                 timeout=15) as resp:
        return resp.status, json.loads(resp.read().decode("utf-8"))


class JobRcaRegressionTest(unittest.TestCase):
    """Regression: the job-0062 false-green must stay detected."""

    def test_regression_job0062_false_green_detected(self) -> None:
        got = rca.analyze_log_text("job-0062", 0, JOB0062_LOG)
        self.assertTrue(got["masked_failure"])
        self.assertEqual(got["severity"], "warn")
        self.assertEqual(got["category"], "masked-test-failure")
        self.assertGreaterEqual(got["fail_count"], 3)
        self.assertIn("StackCheck", got["summary"])
        self.assertIn("ThrowToAbortRetryCheck", got["summary"])
        self.assertIn("pipefail", got["prevention"])
        # Round-trip through the on-disk store.
        with unittest.mock.patch.dict(
                __import__("os").environ,
                {"JVM_GHC_BUILDER_RCA_DIR": "/tmp/job-rca-test-unused"}):
            import tempfile
            with tempfile.TemporaryDirectory() as tmp:
                path = rca.save_rca("job-0062", got, rca_dir=tmp)
                self.assertIsNotNone(path)
                back = rca.load_rca("job-0062", rca_dir=tmp)
                self.assertEqual(back, got)

    def test_regression_quotas_panel_before_kpi_strip(self) -> None:
        ctx = rpd.build_context(ROOT, probe=False)
        html_text = rpd.render_html(ctx)
        qpos = html_text.find('id="agent-quotas-panel"')
        kpos = html_text.find("Executive KPI Strip")
        self.assertGreaterEqual(qpos, 0, "quotas panel missing")
        self.assertGreaterEqual(kpos, 0, "KPI strip missing")
        self.assertLess(qpos, kpos,
                        "quotas panel must render before the KPI strip")

    def test_regression_annotate_zindex_above_modal(self) -> None:
        css = chrome.chrome_css()
        sel = re.search(r"#annotateSelBtn\s*\{[^}]*z-index:\s*(\d+)",
                        css)
        pop = re.search(r"\.annotate-popover\s*\{[^}]*z-index:\s*(\d+)",
                        css)
        self.assertIsNotNone(sel, "annotateSelBtn z-index missing")
        self.assertIsNotNone(pop, "annotatePopover z-index missing")
        self.assertGreater(int(sel.group(1)), 10003)
        self.assertGreater(int(pop.group(1)), 10003)
        js = chrome.live_client_js() + chrome.annotate_client_js()
        self.assertIn("ev.target===m", js)
        self.assertIn("#annotateSelBtn,#annotatePopover", js)
        self.assertIn("stopPropagation", js)


class JobRcaInvestigatePositiveTest(unittest.TestCase):
    """Positive (+): investigate flow, on-the-fly RCA, live log streaming."""

    def test_positive_investigate_known_job(self) -> None:
        state = cockpit.CockpitState(ROOT, no_tmux_feedback=True)
        server, thread, port = _serve(state)
        try:
            with mock.patch.object(cockpit, "lookup_queue_job",
                                   return_value=dict(FAKE_JOB)):
                with mock.patch.object(cockpit, "log_feedback",
                                       return_value=Path("/tmp/x.jsonl")
                                       ) as logged:
                    status, payload = _post(port, "/api/queue/investigate",
                                            {"id": "job-0062"})
            self.assertEqual(status, 200)
            self.assertTrue(payload.get("ok"))
            self.assertEqual(payload.get("id"), "job-0062")
            self.assertTrue(payload.get("logged"))
            self.assertFalse(payload.get("delivered"))
            self.assertTrue(logged.called)
            record = logged.call_args[0][0]
            self.assertEqual(record["id"], "job-0062")
            self.assertEqual(record["kind"], "job-investigate")
            self.assertIn("log_tail", record)
        finally:
            _stop(server, thread)

    def test_positive_queue_log_includes_rca(self) -> None:
        state = cockpit.CockpitState(ROOT)
        server, thread, port = _serve(state)
        try:
            job = dict(FAKE_JOB)
            job["status"] = "done"
            job["rc"] = 0
            job["host"] = None
            job["remote_log"] = None
            with mock.patch.object(cockpit, "lookup_queue_job",
                                   return_value=job):
                saved = rca.analyze_log_text(
                    "job-0062", 0,
                    "PASS SparkAccountingCheck\n"
                    "FAIL_OR_MISSING StackCheck rc=1\n")
                with mock.patch.object(cockpit, "_rca_for_log_text",
                                       return_value=saved):
                    status, payload = _get(
                        port, "/api/queue/log?id=job-0062")
            self.assertEqual(status, 200)
            self.assertIn("rca", payload)
            self.assertTrue(payload["rca"]["masked_failure"])
        finally:
            _stop(server, thread)

    def test_positive_wrap_remote_cmd_unbuffered(self) -> None:
        src = inspect.getsource(rq._wrap_remote_cmd)
        self.assertIn("PYTHONUNBUFFERED=1", src)
        job = {"id": "job-0007", "label": "t", "cmd": "python3 x.py",
               "timeout_s": 60,
               "remote_log": "/tmp/jvm-ghc-events/builders/job-0007.log"}
        self.assertIn("PYTHONUNBUFFERED=1",
                      rq._wrap_remote_cmd(job, "/tmp/state.json"))
        bq_src = inspect.getsource(bq._wrap_bq_cmd)
        self.assertIn("PYTHONUNBUFFERED=1", bq_src)


class JobRcaNegativeTest(unittest.TestCase):
    """Negative (-): bad ids fail closed; clean rc=0 stays clean."""

    def test_negative_investigate_rejects_bad_ids(self) -> None:
        state = cockpit.CockpitState(ROOT, no_tmux_feedback=True)
        server, thread, port = _serve(state)
        try:
            for bad in ("../evil", "../../etc/passwd", "", "job id!",
                        "x" * 81):
                status, _ = _post(port, "/api/queue/investigate",
                                  {"id": bad})
                self.assertEqual(status, 400, f"id {bad!r} not rejected")
            with mock.patch.object(cockpit, "lookup_queue_job",
                                   return_value=None):
                status, payload = _post(port, "/api/queue/investigate",
                                        {"id": "job-9999"})
            self.assertEqual(status, 404)
            self.assertFalse(payload.get("ok", True))
        finally:
            _stop(server, thread)

    def test_negative_clean_rc0_not_masked(self) -> None:
        got = rca.analyze_log_text(
            "job-0001", 0,
            "PASS SparkAccountingCheck\n"
            "PASS ThrowToAbortRetryCheck\n"
            "REMOTE_QUEUE_DONE id=job-0001 rc=0\n")
        self.assertFalse(got["masked_failure"])
        self.assertEqual(got["severity"], "ok")
        self.assertEqual(got["category"], "clean")
        self.assertIsNone(rca.load_rca("../evil"))
        self.assertIsNone(rca.save_rca("../evil", got))


if __name__ == "__main__":
    unittest.main()
