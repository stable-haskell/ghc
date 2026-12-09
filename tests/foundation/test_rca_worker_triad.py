# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 + / - / regression triad for Lane 91 auto RCA worker."""

from __future__ import annotations

import json
import os
import socket
import sys
import tempfile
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

import cockpit_server as cockpit  # noqa: E402
import dashboard_chrome as chrome  # noqa: E402
import job_log_store as jls  # noqa: E402
import job_rca as rca  # noqa: E402
import rca_worker as rw  # noqa: E402
from check_dashboard_js import lint_file  # noqa: E402

FAKE_LOG = (
    "PASS SparkAccountingCheck\n"
    "FAIL_OR_MISSING StackCheck rc=1\n"
    "FAIL_OR_MISSING ThrowToAbortRetryCheck rc=1\n"
    "REMOTE_QUEUE_DONE id=job-9101 rc=0\n"
)

AGENT_OUT = (
    "forensics complete\n"
    "```json\n"
    + json.dumps({
        "category": "masked-test-failure",
        "summary": "Harness swallowed per-check failures with "
                   "FAIL_OR_MISSING, exiting rc=0.",
        "likely_files": ["scripts/run_bench.py"],
        "suggested_fix": "Accumulate check exit codes and exit nonzero "
                         "on any failure.",
        "prevention": "Use set -o pipefail and assert every check result.",
    })
    + "\n```\n"
)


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


class _IsoDir:
    """Isolated RCA/log/queue dirs via env overrides (auto-teardown)."""

    def __init__(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        base = Path(self.tmp.name)
        self.rca = base / "rca"
        self.logs = base / "logs"
        self.queue = base / "fix-queue.jsonl"
        self.patch = mock.patch.dict(os.environ, {
            rca.RCA_DIR_ENV: str(self.rca),
            "JVM_GHC_BUILDER_LOGS": str(self.logs),
            rw.FIX_QUEUE_ENV: str(self.queue),
        })

    def __enter__(self) -> "_IsoDir":
        self.patch.start()
        self.rca.mkdir(parents=True, exist_ok=True)
        self.logs.mkdir(parents=True, exist_ok=True)
        return self

    def __exit__(self, *exc) -> None:
        self.patch.stop()
        self.tmp.cleanup()


def _seed_log(job_id: str) -> None:
    jls.save_full_log(job_id, FAKE_LOG.encode("utf-8"))


class RcaWorkerPositiveTest(unittest.TestCase):
    """Positive (+): dry-run prompt, JSON extraction, write-back."""

    def test_positive_dry_run_builds_readonly_prompt(self) -> None:
        with _IsoDir():
            _seed_log("job-9101")
            res = rw.trigger_rca("job-9101", ROOT, dry_run=True)
            self.assertTrue(res.get("ok"))
            self.assertEqual(res.get("status"), "planned")
            cmd = res["cmd"]
            self.assertIn("muse-ember-1.1", " ".join(cmd))
            self.assertIn("300", cmd)
            prompt = Path(res["prompt_path"]).read_text(encoding="utf-8")
        # Log tail is embedded so the agent can do real forensics.
        self.assertIn("FAIL_OR_MISSING StackCheck", prompt)
        # Read-only forensics: no edits, no heavy builds.
        self.assertIn("NO code edits", prompt)
        self.assertIn("NO builds", prompt)
        for field in ("category", "summary", "likely_files",
                      "suggested_fix", "prevention"):
            self.assertIn(field, prompt)

    def test_positive_agent_json_writeback_and_fix_queue(self) -> None:
        with _IsoDir() as iso:
            _seed_log("job-9102")
            heur = rca.analyze_log_text("job-9102", 0, FAKE_LOG)
            rca.save_rca("job-9102", heur)
            proc = mock.Mock(stdout=AGENT_OUT, returncode=0)
            with mock.patch.object(rw.subprocess, "run",
                                   return_value=proc):
                with mock.patch.object(
                        rw, "_lookup_job",
                        return_value={"id": "job-9102",
                                      "label": "bench-tier1",
                                      "host": "darwin-3",
                                      "status": "failed"}):
                    res = rw.run_diagnosis("job-9102", ROOT)
            self.assertTrue(res.get("ok"))
            self.assertTrue(res.get("agent_parsed"))
            saved = rca.load_rca("job-9102")
            self.assertIsNotNone(saved)
            assert saved is not None
            self.assertEqual(saved.get("source"), "muse-rca")
            self.assertIn("swallowed", saved.get("agent_summary", ""))
            self.assertIn("scripts/run_bench.py",
                          saved.get("likely_files", []))
            self.assertIn("Accumulate", saved.get("suggested_fix", ""))
            fixes = rw.list_fixes()
            self.assertEqual(len(fixes), 1)
            self.assertEqual(fixes[0]["job_id"], "job-9102")
            self.assertEqual(fixes[0]["category"],
                             "masked-test-failure")
            self.assertIn("Accumulate", fixes[0]["suggested_fix"])
            self.assertIn("scripts/run_bench.py",
                          fixes[0]["likely_files"])
            self.assertTrue(iso.queue.is_file())


class RcaWorkerNegativeTest(unittest.TestCase):
    """Negative (-): bad ids, malformed LLM, concurrency cap."""

    def test_negative_bad_job_ids_fail_closed(self) -> None:
        with _IsoDir():
            for bad in ("../evil", "../../etc/passwd", "", "job id!",
                        "x" * 81):
                res = rw.trigger_rca(bad, ROOT, dry_run=True)
                self.assertFalse(res.get("ok"), f"id {bad!r} accepted")
            self.assertIsNone(rca.load_rca("../evil"))
            self.assertFalse(rw.valid_job_id("../evil"))

    def test_negative_malformed_llm_degrades_to_heuristic(self) -> None:
        with _IsoDir():
            _seed_log("job-9103")
            heur = rca.analyze_log_text("job-9103", 0, FAKE_LOG)
            rca.save_rca("job-9103", heur)
            proc = mock.Mock(stdout="NOT JSON (((garbage", returncode=0)
            with mock.patch.object(rw.subprocess, "run",
                                   return_value=proc):
                with mock.patch.object(rw, "_lookup_job",
                                       return_value=None):
                    res = rw.run_diagnosis("job-9103", ROOT)
            self.assertTrue(res.get("ok"))
            self.assertFalse(res.get("agent_parsed"))
            saved = rca.load_rca("job-9103")
            self.assertIsInstance(saved, dict)
            assert saved is not None
            self.assertNotEqual(saved.get("source"), "muse-rca")
            self.assertEqual(saved.get("category"),
                             "masked-test-failure")
            # No fix spec queued for an unparsed agent reply.
            self.assertEqual(rw.list_fixes(), [])

    def test_negative_concurrency_cap(self) -> None:
        with _IsoDir() as iso:
            ok1, _ = rw._acquire_slot("job-a", iso.rca)
            ok2, _ = rw._acquire_slot("job-b", iso.rca)
            self.assertTrue(ok1 and ok2)
            res = rw.trigger_rca("job-c", ROOT)
            self.assertTrue(res.get("ok"))
            self.assertEqual(res.get("status"), "at_capacity")
            # Same job is never RCA'd twice concurrently.
            again, reason = rw._acquire_slot("job-a", iso.rca)
            self.assertFalse(again)
            self.assertEqual(reason, "already_in_flight")
            rw._release_slot("job-a", iso.rca)
            rw._release_slot("job-b", iso.rca)

    def test_negative_sweep_never_raises(self) -> None:
        with _IsoDir():
            with mock.patch.object(rw, "_import",
                                   side_effect=RuntimeError("boom")):
                res = rw.sweep(ROOT)
        self.assertTrue(res.get("ok"))
        self.assertEqual(res.get("triggered"), [])


class RcaWorkerRegressionTest(unittest.TestCase):
    """Regression: dashboard JS gate + investigate endpoint shape."""

    def test_regression_dashboard_js_gate(self) -> None:
        target = ROOT / "docs" / "reports" / "project-dashboard.html"
        self.assertTrue(target.is_file(), "project-dashboard.html missing")
        self.assertEqual(lint_file(target), [])

    def test_regression_rca_banner_renders_agent_fields(self) -> None:
        js = chrome.live_client_js()
        self.assertIn("jobLogRca", js)
        self.assertIn("suggested_fix", js)
        self.assertIn("likely_files", js)
        self.assertIn("Muse RCA", js)
        self.assertIn('source==="muse-rca"', js)

    def test_regression_investigate_triggers_rca(self) -> None:
        state = cockpit.CockpitState(ROOT, no_tmux_feedback=True)
        server, thread, port = _serve(state)
        try:
            fake = {"id": "job-9104", "label": "t",
                    "host": "darwin-3", "status": "failed", "rc": 1,
                    "cmd": "x", "remote_log": None}
            with mock.patch.object(cockpit, "lookup_queue_job",
                                   return_value=dict(fake)):
                with mock.patch.object(cockpit, "log_feedback",
                                       return_value=Path("/tmp/x.jsonl")):
                    # The handler resolves rca_worker via either the
                    # top-level or the scripts.* module path; stub both
                    # so no real `muse` spawn escapes the test.
                    stub = {"ok": True, "status": "triggered",
                            "job_id": "job-9104"}
                    patches = [mock.patch.object(
                        rw, "trigger_rca", return_value=dict(stub))]
                    try:
                        import scripts.rca_worker as _srw
                        patches.append(mock.patch.object(
                            _srw, "trigger_rca",
                            return_value=dict(stub)))
                    except ImportError:
                        pass
                    with patches[0]:
                        if len(patches) > 1:
                            with patches[1]:
                                status, payload = _post(
                                    port, "/api/queue/investigate",
                                    {"id": "job-9104"})
                        else:
                            status, payload = _post(
                                port, "/api/queue/investigate",
                                {"id": "job-9104"})
            self.assertEqual(status, 200)
            self.assertTrue(payload.get("ok"))
            self.assertIn("rca_triggered", payload)
            self.assertTrue(payload.get("rca_triggered"))
        finally:
            _stop(server, thread)


if __name__ == "__main__":
    unittest.main()
