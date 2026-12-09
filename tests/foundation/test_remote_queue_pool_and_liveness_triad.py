#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad tests (+ / - / regression) for Slice A1 in ``scripts/remote_queue.py``.

1. Dynamic Mac pool (``--host mac-pool`` / ``--host any-mac``):
   ``select_pool_host`` picks an idle candidate with the most free disk,
   keeps the job queued when every pool host is busy, and refuses
   fail-closed when every idle candidate fails the 30 GiB disk floor.
2. Smart watchdog liveness: ``probe_job_liveness`` suppresses
   ``[STUCK JOB WATCHDOG]`` when either the log grew recently or the
   bounded remote ``ps`` probe shows worker processes; it alerts only on a
   genuine stall (or an unreachable host with a stale log).
3. Pixel ``rc == 1`` non-crash completion: ``detect_pixel_junit_completion``
   classifies ``rc == 1`` + produced ``junit.xml`` as
   ``completed_with_test_failures`` (no RCA escalation) and invokes the
   ingest hook; genuine crashes (``rc == 124``/``rc == 2``/no junit) still
   escalate.

All SSH/disk/log/hook interactions are mocked or local-tempfile based:
zero live network calls.
"""

from __future__ import annotations

import json
import os
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import remote_queue as rq


POOL3 = "aarch64-darwin-3.lan"
POOL4 = "aarch64-darwin-4.lan"
POOL5 = "aarch64-darwin-5.lan"


def _make_state_file(tmpdir: Path, jobs: list) -> Path:
    sf = tmpdir / "remote-queue.json"
    sf.write_text(json.dumps({
        "schema_version": 1,
        "updated_at": 1700000000.0,
        "jobs": jobs,
    }), encoding="utf-8")
    return sf


def _queued(job_id: str, label: str, affinity: str,
            priority: str = "P1") -> dict:
    return {
        "id": job_id, "label": label, "cmd": "echo hi",
        "host_affinity": affinity, "priority": priority,
        "status": "queued", "assigned_host": None, "remote_log": None,
        "enqueued_at": 1.0, "started_at": None, "finished_at": None,
        "rc": None, "timeout_s": 600,
    }


def _running(job_id: str, host: str, started_ago_s: float = 60.0) -> dict:
    return {
        "id": job_id, "label": "busy-work", "cmd": "echo hi",
        "host_affinity": host, "priority": "P1",
        "status": "running", "assigned_host": host,
        "remote_log": "/tmp/jvm-ghc-events/builders/%s.log" % job_id,
        "enqueued_at": 1.0, "started_at": time.time() - started_ago_s,
        "finished_at": None, "rc": None, "timeout_s": 3600,
    }


def _fresh_log(tmpdir: Path, name: str = "job.log") -> str:
    p = tmpdir / name
    p.write_text("line 1\nline 2\n", encoding="utf-8")
    return str(p)


def _stale_log(tmpdir: Path, name: str = "job.log",
               age_s: float = 3600.0) -> str:
    p = _fresh_log(tmpdir, name)
    stale = time.time() - age_s
    os.utime(p, (stale, stale))
    return str(p)


ACTIVE_PS = ("root  101  0.0  bash scripts/runtests.sh\n"
             "root  202  9.1  jvm-unknown-java worker --cap 3\n")
IDLE_PS = ("root    1  0.0  /sbin/launchd\n"
           "root   50  0.0  sshd: worker@pts/0\n")


class TestPoolSelectionTriad(unittest.TestCase):
    # --- Regression ---

    def test_regression_pool_job_stays_queued_when_all_pool_hosts_busy(self) -> None:
        """Busy pool keeps the mac-pool job queued for a later dispatch."""
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [
                _running("job-0001", POOL3),
                _running("job-0002", POOL4),
                _running("job-0003", POOL5),
                _queued("job-0004", "pixel-suite", "mac-pool"),
            ]
            sf = _make_state_file(tmp, jobs)
            hosts = [
                {"host": POOL3, "state": "idle", "disk_avail_gb": 60.0},
                {"host": POOL4, "state": "idle", "disk_avail_gb": 70.0},
                {"host": POOL5, "state": "idle", "disk_avail_gb": 80.0},
            ]
            launched: list = []
            with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": ""}):
                assigned = rq.dispatch_once(
                    hosts, state_file=sf,
                    launcher=lambda _sf, j, h: launched.append((j["id"], h))
                    or True,
                )
            self.assertEqual(assigned, [])
            self.assertEqual(launched, [])
            st = json.loads(sf.read_text(encoding="utf-8"))
            by_id = {j["id"]: j for j in st["jobs"]}
            self.assertEqual(by_id["job-0004"]["status"], "queued")
            self.assertEqual(by_id["job-0004"]["host_affinity"], "mac-pool")
            self.assertIsNone(by_id["job-0004"]["assigned_host"])

    def test_regression_explicit_pool_probe_prefers_most_free_disk(self) -> None:
        """Reproduces naive first-host routing: the fullest disk must win."""
        state = {"jobs": []}
        probes = {POOL3: 44.0, POOL4: 80.0, POOL5: 60.0}
        host, reason = rq.select_pool_host(
            state, [POOL3, POOL4, POOL5],
            disk_probe_fn=lambda h: probes[h])
        self.assertEqual(host, POOL4)
        self.assertEqual(reason, "")

    # --- Positive (+) ---

    def test_positive_pool_prefers_most_free_and_breaks_ties(self) -> None:
        state = {"jobs": []}
        probes = {POOL3: 50.0, POOL4: 50.0, POOL5: 40.0}
        first, _ = rq.select_pool_host(
            state, [POOL4, POOL3, POOL5],
            disk_probe_fn=lambda h: probes[h])
        second, _ = rq.select_pool_host(
            state, [POOL3, POOL4, POOL5],
            disk_probe_fn=lambda h: probes[h])
        # Deterministic tie-break: lexicographically smallest wins.
        self.assertEqual(first, POOL3)
        self.assertEqual(second, POOL3)

    def test_positive_pool_dispatch_resolves_when_a_host_frees(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [
                _running("job-0001", POOL4),
                _running("job-0002", POOL5),
                _queued("job-0003", "pixel-suite", "mac-pool"),
            ]
            sf = _make_state_file(tmp, jobs)
            hosts = [
                {"host": POOL3, "state": "idle", "disk_avail_gb": 55.0},
                {"host": POOL4, "state": "idle", "disk_avail_gb": 70.0},
                {"host": POOL5, "state": "idle", "disk_avail_gb": 70.0},
            ]
            launched: list = []
            with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": ""}):
                assigned = rq.dispatch_once(
                    hosts, state_file=sf,
                    launcher=lambda _sf, j, h: launched.append((j["id"], h))
                    or True,
                )
            self.assertEqual(len(assigned), 1)
            self.assertEqual(assigned[0]["id"], "job-0003")
            self.assertEqual(assigned[0]["host"], POOL3)
            st = json.loads(sf.read_text(encoding="utf-8"))
            by_id = {j["id"]: j for j in st["jobs"]}
            self.assertEqual(by_id["job-0003"]["status"], "running")
            self.assertEqual(by_id["job-0003"]["assigned_host"], POOL3)

    def test_positive_pool_env_override_and_any_mac_alias(self) -> None:
        with mock.patch.dict(os.environ,
                             {"REMOTE_MAC_POOL": POOL5 + " , " + POOL3}):
            self.assertEqual(rq.mac_pool_candidates(), [POOL5, POOL3])
        with mock.patch.dict(os.environ, {"REMOTE_MAC_POOL": "   "}):
            self.assertEqual(rq.mac_pool_candidates(),
                             list(rq.MAC_POOL_DEFAULT))
        # Both aliases validate and route to pool hosts only.
        self.assertIsNone(rq._validate_enqueue("l", "true", "mac-pool",
                                               "P1", 60))
        self.assertIsNone(rq._validate_enqueue("l", "true", "any-mac",
                                               "P1", 60))
        self.assertTrue(rq._pool_eligible("mac-pool", POOL3))
        self.assertTrue(rq._pool_eligible("any-mac", POOL5))
        # w254-03: darwin-1 joined MAC_POOL_HOSTS, so the default pool
        # routes there too (narrow with REMOTE_MAC_POOL to avoid it).
        self.assertTrue(rq._pool_eligible("mac-pool",
                                          "aarch64-darwin-1.lan"))
        self.assertFalse(rq._pool_eligible("any", POOL3))

    # --- Negative (-) ---

    def test_negative_pool_all_idle_low_disk_refuses_fail_closed(self) -> None:
        state = {"jobs": []}
        probes = {POOL3: 3.0, POOL4: 12.5, POOL5: 29.9}
        host, reason = rq.select_pool_host(
            state, [POOL3, POOL4, POOL5],
            disk_probe_fn=lambda h: probes[h])
        self.assertIsNone(host)
        self.assertIn("fail-closed", reason)
        self.assertIn("disk", reason.lower())
        self.assertIn("30.0", reason)

    def test_negative_pool_unknown_or_invalid_probes_fail_closed(self) -> None:
        state = {"jobs": []}
        host, reason = rq.select_pool_host(
            state, [POOL3, POOL4], disk_probe_fn=lambda h: None)
        self.assertIsNone(host)
        self.assertIn("fail-closed", reason)
        # Invalid probe values (NaN / negative / boolean / junk) skip too.
        bad = {POOL3: float("nan"), POOL4: "junk"}
        host2, reason2 = rq.select_pool_host(
            state, [POOL3, POOL4], disk_probe_fn=lambda h: bad[h])
        self.assertIsNone(host2)
        self.assertIn("fail-closed", reason2)
        # Invalid state / empty pool never raises, always refuses.
        host3, reason3 = rq.select_pool_host({}, [])
        self.assertIsNone(host3)
        self.assertIn("refusing", reason3)
        # Busy + healthy still reports busy (not a disk refusal).
        busy_state = {"jobs": [_running("job-0001", POOL3)]}
        host4, reason4 = rq.select_pool_host(
            busy_state, [POOL3], disk_probe_fn=lambda h: 99.0)
        self.assertIsNone(host4)
        self.assertIn("busy", reason4)
        # Bogus host affinity keeps failing closed at enqueue.
        problem = rq._validate_enqueue("l", "true", "macpool", "P1", 60)
        self.assertIsNotNone(problem)


class TestWatchdogLivenessTriad(unittest.TestCase):
    # --- Regression ---

    def test_regression_healthy_long_pixel_run_never_wakes_neon(self) -> None:
        """130-minute pixel run with a growing log + active workers: silent."""
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            log = _fresh_log(tmp)
            job = _running("job-0101", POOL3, started_ago_s=7800.0)
            job["label"] = "pixel-full-matrix"
            self.assertGreater(time.time() - float(job["started_at"]),
                               rq.STUCK_JOB_THRESHOLD_S)
            res = rq.probe_job_liveness(
                job, log, remote_ps_fn=lambda j: ACTIVE_PS,
                stall_threshold_s=900)
            self.assertFalse(res["should_alert"])
            self.assertTrue(res["alive"])
            self.assertFalse(res["stuck"])
            self.assertIn("last_liveness_check", job)
            self.assertFalse(job["last_liveness_check"]["should_alert"])

    # --- Positive (+) ---

    def test_positive_either_signal_of_life_suppresses_alert(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            # Fresh log alone suppresses, even with an idle remote box.
            job_a = _running("job-0201", POOL3, started_ago_s=7800.0)
            res_a = rq.probe_job_liveness(
                job_a, _fresh_log(tmp, "a.log"),
                remote_ps_fn=lambda j: IDLE_PS)
            self.assertFalse(res_a["should_alert"])
            self.assertTrue(res_a["log_grew"])
            self.assertFalse(res_a["remote_active"])
            # Active remote workers alone suppress, even with a stale log.
            job_b = _running("job-0202", POOL4, started_ago_s=7800.0)
            res_b = rq.probe_job_liveness(
                job_b, _stale_log(tmp, "b.log"),
                remote_ps_fn=lambda j: ACTIVE_PS)
            self.assertFalse(res_b["should_alert"])
            self.assertFalse(res_b["log_grew"])
            self.assertTrue(res_b["remote_active"])
            # Every known worker marker counts as activity.
            for marker in ("runtests", "jvm-unknown", "ghc", "java",
                           "make", "nix"):
                self.assertTrue(rq._ps_shows_activity("pid 9 " + marker))

    def test_positive_liveness_threshold_default_is_15m(self) -> None:
        self.assertEqual(rq.WATCHDOG_STALL_THRESHOLD_S, 900)
        self.assertEqual(rq.STUCK_JOB_THRESHOLD_S, 7200)
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            job = _running("job-0203", POOL3)
            log = _fresh_log(tmp, "c.log")
            res = rq.probe_job_liveness(job, log,
                                        remote_ps_fn=lambda j: IDLE_PS)
            self.assertFalse(res["should_alert"])

    # --- Negative (-) ---

    def test_negative_genuine_stall_alerts(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            job = _running("job-0301", POOL3, started_ago_s=7800.0)
            res = rq.probe_job_liveness(
                job, _stale_log(tmp, "s.log"),
                remote_ps_fn=lambda j: IDLE_PS)
            self.assertTrue(res["should_alert"])
            self.assertTrue(res["stuck"])
            self.assertFalse(res["alive"])
            self.assertTrue(job["last_liveness_check"]["should_alert"])

    def test_negative_unreachable_host_with_stale_log_alerts(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            job = _running("job-0302", POOL4, started_ago_s=7800.0)
            # Probe returning None means unreachable.
            res_none = rq.probe_job_liveness(
                job, _stale_log(tmp, "u1.log"),
                remote_ps_fn=lambda j: None)
            self.assertTrue(res_none["should_alert"])
            self.assertTrue(res_none["remote_unreachable"])
            # Probe raising means unreachable too.
            def _boom(_j):
                raise OSError("ssh timed out")
            res_boom = rq.probe_job_liveness(
                job, _stale_log(tmp, "u2.log"), remote_ps_fn=_boom)
            self.assertTrue(res_boom["should_alert"])
            self.assertTrue(res_boom["remote_unreachable"])
            # Missing log file is unknown growth, not a crash.
            res_missing = rq.probe_job_liveness(
                job, str(tmp / "does-not-exist.log"),
                remote_ps_fn=lambda j: IDLE_PS)
            self.assertIsNone(res_missing["log_grew"])
            self.assertTrue(res_missing["should_alert"])


class TestPixelCompletionTriad(unittest.TestCase):
    # --- Regression ---

    def test_regression_pixel_rc1_with_junit_is_not_a_crash(self) -> None:
        """Exact prior false-escalation shape: rc=1 + junit line in the log."""
        job = {"id": "job-0401", "label": "pixel-nightly",
               "host_affinity": POOL3, "assigned_host": POOL3}
        log = ("[pixel] Ran 41 tests\n"
               "junit '/private/tmp/jvm-ghc-pixel/run-9/junit.xml'\n")
        calls: list = []

        def _hook(host, remote_junit, job_id, label):
            calls.append((host, remote_junit, job_id, label))
            return True

        res = rq.detect_pixel_junit_completion(job, 1, log, hook_fn=_hook)
        self.assertTrue(res["pixel"])
        self.assertEqual(res["outcome"], "completed_with_test_failures")
        self.assertFalse(res["should_escalate"])
        self.assertEqual(res["junit_path"],
                         "/private/tmp/jvm-ghc-pixel/run-9/junit.xml")
        self.assertTrue(res["hook_invoked"])
        self.assertEqual(calls, [(POOL3,
                                 "/private/tmp/jvm-ghc-pixel/run-9/junit.xml",
                                 "job-0401", "pixel-nightly")])

    # --- Positive (+) ---

    def test_positive_pixel_metadata_path_and_ingest_args(self) -> None:
        job = {"id": "job-0402", "label": "nightly-matrix",
               "host_affinity": "mac-pool", "assigned_host": POOL4,
               "pixel_junit": "/private/tmp/px/junit.xml"}
        seen: list = []

        def _hook(host, remote_junit, job_id, label):
            seen.append({"host": host, "remote_junit": remote_junit,
                         "job_id": job_id, "label": label})
            return True

        res = rq.detect_pixel_junit_completion(job, 1, "", hook_fn=_hook)
        self.assertEqual(res["outcome"], "completed_with_test_failures")
        self.assertFalse(res["should_escalate"])
        self.assertEqual(res["junit_path"], "/private/tmp/px/junit.xml")
        self.assertEqual(seen, [{"host": POOL4,
                                 "remote_junit": "/private/tmp/px/junit.xml",
                                 "job_id": "job-0402",
                                 "label": "nightly-matrix"}])

    def test_positive_pixel_complete_marks_done_not_failed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jobs = [dict(_queued("job-0403", "pixel-suite", POOL3),
                         status="running", assigned_host=POOL3,
                         started_at=time.time() - 10.0,
                         pixel_junit="/private/tmp/px/junit.xml")]
            sf = _make_state_file(tmp, jobs)
            import argparse as _argparse
            args = _argparse.Namespace(id="job-0403", rc="1",
                                       state_file=str(sf))
            with mock.patch.object(rq, "_default_pixel_ingest_hook",
                                   return_value=False):
                self.assertEqual(rq.cmd_complete(args), 0)
            st = json.loads(sf.read_text(encoding="utf-8"))
            hit = {j["id"]: j for j in st["jobs"]}["job-0403"]
            # w254-03: pixel rc=1 with junit.xml completes explicitly as
            # done_with_failures (terminal, never a clean done).
            self.assertEqual(hit["status"], "done_with_failures")
            self.assertEqual(hit["pixel_outcome"],
                             "completed_with_test_failures")
            self.assertEqual(hit["pixel_junit_path"],
                             "/private/tmp/px/junit.xml")

    def test_positive_default_ingest_skips_when_script_absent(self) -> None:
        # When scripts/pixel_auto_ingest.py is absent under REPO_ROOT, must no-op.
        with tempfile.TemporaryDirectory() as tmp, \
                mock.patch.object(rq, "REPO", Path(tmp)):
            self.assertFalse(rq._default_pixel_ingest_hook(
                POOL3, "/private/tmp/px/junit.xml", "job-0404", "pixel-x"))

    # --- Negative (-) ---

    def test_negative_genuine_crashes_still_escalate(self) -> None:
        job = {"id": "job-0501", "label": "pixel-nightly",
               "host_affinity": POOL3, "assigned_host": POOL3}
        calls: list = []
        # rc=1 with NO junit.xml anywhere: still a crash.
        res_no_junit = rq.detect_pixel_junit_completion(
            job, 1, "Ran 3 tests, worker died\n",
            hook_fn=lambda *a: calls.append(a) or True)
        self.assertEqual(res_no_junit["outcome"], "failed")
        self.assertTrue(res_no_junit["should_escalate"])
        self.assertFalse(res_no_junit["hook_invoked"])
        # Timeout and build-failure codes escalate even with junit metadata.
        rich = dict(job, pixel_junit="/private/tmp/px/junit.xml")
        for rc in (124, 2, 137):
            res = rq.detect_pixel_junit_completion(
                rich, rc, "junit '/private/tmp/px/junit.xml'\n",
                hook_fn=lambda *a: calls.append(a) or True)
            self.assertTrue(res["should_escalate"],
                            "rc=%r must escalate" % (rc,))
            self.assertFalse(res["hook_invoked"])
        self.assertEqual(calls, [])
        # Non-pixel rc=1 without junit also escalates normally.
        plain = {"id": "job-0502", "label": "bench-build",
                 "host_affinity": POOL3}
        res_plain = rq.detect_pixel_junit_completion(plain, 1, "boom\n")
        self.assertFalse(res_plain["pixel"])
        self.assertTrue(res_plain["should_escalate"])


class TestCockpitWatchdogLivenessWiringTriad(unittest.TestCase):
    """INV-QUAL-007 triad: cockpit_server._watchdog_check_running_jobs wires probe_job_liveness."""

    def _make_state(self, elapsed_s: float = 9000.0):
        import threading
        import types
        from scripts import cockpit_server as cs
        st = types.SimpleNamespace(
            lock=threading.Lock(),
            remotes=[{"host": POOL3, "state": "busy"}],
            queue={"running": [{
                "id": "job-9901",
                "host": POOL3,
                "label": "d3-p0-pixel-temurin-opt",
                "elapsed_s": elapsed_s,
                "timeout_s": 7200,
            }]},
            watchdog_idle_ticks={},
            watchdog_alerted=set(),
            dispatch_queue=True,
            no_tmux_feedback=False,
            feedback_pane="jvm-ghc-neon-supervisor",
        )
        return cs, st

    def test_regression_alive_long_pixel_job_suppresses_watchdog_alert(self) -> None:
        cs, st = self._make_state()
        sent: list = []
        with mock.patch.object(rq, "probe_job_liveness",
                               return_value={"should_alert": False, "reason": "remote_ps_active"}), \
                mock.patch.object(cs, "send_feedback_to_tmux",
                                  side_effect=lambda m, p: sent.append((m, p))):
            cs._watchdog_check_running_jobs(st)
        self.assertEqual(sent, [])
        self.assertNotIn("job-9901", st.watchdog_alerted)

    def test_positive_stalled_job_alerts_once_with_liveness_reason(self) -> None:
        cs, st = self._make_state()
        sent: list = []
        with mock.patch.object(rq, "probe_job_liveness",
                               return_value={"should_alert": True, "reason": "log_stale_and_remote_idle"}), \
                mock.patch.object(cs, "send_feedback_to_tmux",
                                  side_effect=lambda m, p: sent.append((m, p))):
            cs._watchdog_check_running_jobs(st)
            cs._watchdog_check_running_jobs(st)
        self.assertEqual(len(sent), 1)
        self.assertIn("[STUCK JOB WATCHDOG | job-9901 |", sent[0][0])
        self.assertIn("liveness=log_stale_and_remote_idle", sent[0][0])

    def test_negative_liveness_probe_exception_fails_closed_to_alert(self) -> None:
        cs, st = self._make_state()
        sent: list = []
        with mock.patch.object(rq, "probe_job_liveness", side_effect=RuntimeError("ssh boom")), \
                mock.patch.object(cs, "send_feedback_to_tmux",
                                  side_effect=lambda m, p: sent.append((m, p))):
            cs._watchdog_check_running_jobs(st)
        self.assertEqual(len(sent), 1)
        self.assertIn("job-9901", st.watchdog_alerted)

    def test_regression_default_remote_ps_probe_reads_cockpit_host_key(self) -> None:
        fake_proc = mock.Mock(returncode=0, stdout="1234 10.0 01:10 python3 runtests.py\n")
        with mock.patch.object(rq.subprocess, "run", return_value=fake_proc) as mrun:
            out = rq._default_remote_ps_probe({"id": "job-9902", "host": POOL3})
        self.assertIn("runtests.py", out or "")
        self.assertEqual(mrun.call_args[0][0][3], POOL3)


if __name__ == "__main__":
    unittest.main()
