#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: fail-closed and atomic hardening for scripts tooling.

Covers ``scripts/remote_queue.py``, ``scripts/buildqueue.py``,
``scripts/lint_ghc_quality.py`` and ``scripts/audit_flag_sprawl.py``:
crash-atomic state/artifact writes (a crash mid-write must leave the
previous complete file, never a torn one), corrupt JSON/lock/manifest
recovery that fails closed instead of silently accepting bad input, and
the never-raises dispatcher contract on corrupt queue entries.

Regression (exact reproducers that failed before this slice):
- ``buildqueue.validate_queue`` raised ``UnicodeDecodeError`` on a
  non-UTF-8 queue file instead of returning a fail-closed error list.
- ``buildqueue.complete`` raised a bare ``ValueError`` on a bad
  ``[finished:...]`` stamp instead of ``QueueError`` (traceback, exit 1).
- ``remote_queue.dispatch_once`` raised ``ValueError`` on a corrupt
  ``enqueued_at`` entry despite its documented never-raises contract.
- ``lint_ghc_quality --baseline`` silently ignored a corrupt baseline
  file instead of failing closed.
- queue/registry/report writers truncated the live file in place, so a
  crash between truncate and write left a torn file behind.

Positive (+):
- valid enqueue/cancel/complete round trips keep human prose intact,
  concurrent enqueues lose zero jobs, valid baselines still suppress,
  and write/check round trips stay byte-deterministic with no stray
  temp files left behind.

Negative (-):
- corrupt, invalid, adversarial, malformed, or racy inputs (bad JSON
  state, unknown job ids, bad priorities/hosts/labels/timeouts,
  undecodable queue bytes, bad rc/dur/finished values, corrupt or
  missing baselines) are rejected with a clean non-zero exit or
  ``QueueError`` while the on-disk state stays byte-identical.
"""

from __future__ import annotations

import argparse
import importlib.util
import json
import os
import subprocess
import sys
import tempfile
import threading
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    sys.modules[name] = mod  # dataclasses need a registered module
    spec.loader.exec_module(mod)
    return mod


remote_queue = _load("remote_queue")
buildqueue = _load("buildqueue")
lint = _load("lint_ghc_quality")
audit = _load("audit_flag_sprawl")

sys.modules.setdefault("remote_queue", remote_queue)
sys.modules.setdefault("buildqueue", buildqueue)
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))


def _rq_ns(**kw):
    base = {
        "label": "job",
        "cmd": "echo hi",
        "host": "any",
        "priority": "P1",
        "timeout_s": 60,
        "state_file": None,
    }
    base.update(kw)
    return argparse.Namespace(**base)


MINI_QUEUE = """# Mini intake queue (prose must survive mutations)

## Queued

- [ ] **seed job** `[id:seed-1] [P1] [host:any] [timeout:60s] [cmd:echo seed]`

## Standing Auto-Refill

## Completed (Recent)

<!-- none yet -->
"""


def _write_queue(path: Path) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(MINI_QUEUE, encoding="utf-8")


class RemoteQueueAtomicityTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="scripts-tooling-audit-"))
        self.state = str(self.tmp / "remote-queue.json")

    def tearDown(self) -> None:
        import shutil
        shutil.rmtree(str(self.tmp), ignore_errors=True)

    def _enqueue(self, label="job", **kw):
        kw.setdefault("state_file", self.state)
        return remote_queue.cmd_enqueue(_rq_ns(label=label, **kw))

    # -- Positive (+) --------------------------------------------------
    def test_enqueue_list_cancel_round_trip(self) -> None:
        """Valid enqueue/list/cancel cycle keeps well-formed state."""
        self.assertEqual(self._enqueue(label="alpha"), 0)
        snap = remote_queue.snapshot(self.state)
        self.assertEqual(snap["counts"]["queued"], 1)
        self.assertEqual(snap["queued"][0]["label"], "alpha")
        job_id = snap["queued"][0]["id"]
        ns = argparse.Namespace(id=job_id, state_file=self.state)
        self.assertEqual(remote_queue.cmd_cancel(ns), 0)
        snap = remote_queue.snapshot(self.state)
        self.assertEqual(snap["counts"]["cancelled"], 1)
        # State file parses as JSON and carries the schema version.
        data = json.loads(Path(self.state).read_text(encoding="utf-8"))
        self.assertEqual(data["schema_version"], 1)
        self.assertIsInstance(data["jobs"], list)

    def test_concurrent_enqueues_lose_no_jobs(self) -> None:
        """Concurrent enqueues stay atomic with zero lost jobs."""
        n = 8
        results = [None] * n

        def _worker(i: int) -> None:
            results[i] = remote_queue.cmd_enqueue(
                _rq_ns(label="w-%d" % i, state_file=self.state))

        threads = [threading.Thread(target=_worker, args=(i,))
                   for i in range(n)]
        for thread in threads:
            thread.start()
        for thread in threads:
            thread.join()
        self.assertEqual(results, [0] * n)
        data = json.loads(Path(self.state).read_text(encoding="utf-8"))
        ids = [job["id"] for job in data["jobs"]]
        self.assertEqual(len(ids), n)
        self.assertEqual(len(set(ids)), n)

    def test_no_stray_temp_files_after_writes(self) -> None:
        """Committed writes leave no temp files behind."""
        self._enqueue(label="tidy")
        leftovers = [p.name for p in self.tmp.iterdir()
                     if p.suffix == ".tmp" or ".rq-" in p.name]
        self.assertEqual(leftovers, [])

    # -- Regression ------------------------------------------------------
    def test_fsync_failure_leaves_original_state_intact(self) -> None:
        """A crash mid-write never tears the live state file.

        Reproducer: with the old truncate-in-place writer, failing
        between truncate and write corrupted the queue; with the atomic
        rename writer the previous complete state survives untouched.
        """
        self._enqueue(label="before")
        before = Path(self.state).read_bytes()
        with mock.patch.object(remote_queue.os, "fsync",
                              side_effect=OSError("injected crash")):
            rc = self._enqueue(label="after-crash")
        self.assertEqual(rc, 2)
        self.assertEqual(Path(self.state).read_bytes(), before)
        # The failed write left no temp files behind either.
        leftovers = [p.name for p in self.tmp.iterdir()
                     if p.suffix == ".tmp"]
        self.assertEqual(leftovers, [])
        # The queue still works afterwards.
        self.assertEqual(self._enqueue(label="recovered"), 0)
        self.assertEqual(remote_queue.snapshot(self.state)
                         ["counts"]["queued"], 2)

    def test_dispatch_never_raises_on_corrupt_entries(self) -> None:
        """Corrupt queue entries never crash the dispatcher.

        Reproducer: ``dispatch_once`` raised ``ValueError`` on a garbage
        ``enqueued_at`` stamp despite its never-raises contract.
        """
        hosts = [{"host": "aarch64-darwin-3.lan", "state": "idle"}]
        # Corrupt JSON state: fail closed with no assignments, no raise.
        Path(self.state).write_text('{"broken', encoding="utf-8")
        self.assertEqual(
            remote_queue.dispatch_once(hosts, state_file=self.state,
                                       dry_run=True), [])
        # Garbage timestamp plus a non-dict entry: still no raise, and
        # the well-formed job remains assignable.
        state = {
            "schema_version": 1,
            "updated_at": 0.0,
            "jobs": [
                "junk-entry",
                {"id": "job-0001", "label": "good", "cmd": "true",
                 "host_affinity": "any", "priority": "P0",
                 "status": "queued", "assigned_host": None,
                 "remote_log": None, "enqueued_at": "bogus",
                 "started_at": None, "finished_at": None, "rc": None,
                 "timeout_s": 60},
            ],
        }
        Path(self.state).write_text(json.dumps(state), encoding="utf-8")
        plans = remote_queue.dispatch_once(hosts, state_file=self.state,
                                           dry_run=True)
        self.assertEqual(len(plans), 1)
        self.assertEqual(plans[0]["id"], "job-0001")

    # -- Negative (-) ----------------------------------------------------
    def test_invalid_inputs_fail_closed(self) -> None:
        """Bad ids, priorities, hosts, and labels exit non-zero cleanly."""
        self.assertEqual(self._enqueue(label="ok"), 0)
        before = Path(self.state).read_bytes()
        bad = [
            _rq_ns(label="", state_file=self.state),
            _rq_ns(label="x", cmd="", state_file=self.state),
            _rq_ns(label="x", priority="P9", state_file=self.state),
            _rq_ns(label="x", host="evil.invalid",
                   state_file=self.state),
            _rq_ns(label="x", timeout_s=-5, state_file=self.state),
        ]
        for ns in bad:
            self.assertEqual(remote_queue.cmd_enqueue(ns), 2)
        self.assertEqual(Path(self.state).read_bytes(), before)
        cancel_ns = argparse.Namespace(id="job-9999",
                                       state_file=self.state)
        self.assertEqual(remote_queue.cmd_cancel(cancel_ns), 2)
        complete_ns = argparse.Namespace(id="job-9999", rc=0,
                                         state_file=self.state)
        self.assertEqual(remote_queue.cmd_complete(complete_ns), 2)
        # Corrupt state: enqueue refuses and leaves bytes identical.
        Path(self.state).write_text('{"broken', encoding="utf-8")
        corrupt_before = Path(self.state).read_bytes()
        self.assertEqual(self._enqueue(label="nope"), 2)
        self.assertEqual(Path(self.state).read_bytes(), corrupt_before)
        # Read-only views fail closed to an empty queue, never raising.
        self.assertEqual(remote_queue.snapshot(self.state)["counts"],
                         {"queued": 0, "running": 0, "done": 0,
                          "failed": 0, "cancelled": 0})


class BuildqueueFailClosedTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="scripts-tooling-audit-"))
        self.queue = str(self.tmp / "BUILDQUEUE.md")
        self.runtime = str(self.tmp / "runtime.json")
        _write_queue(Path(self.queue))

    def tearDown(self) -> None:
        import shutil
        shutil.rmtree(str(self.tmp), ignore_errors=True)

    # -- Regression ------------------------------------------------------
    def test_non_utf8_queue_fails_closed(self) -> None:
        """Undecodable queue bytes return errors instead of raising.

        Reproducer: ``validate_queue`` let ``UnicodeDecodeError``
        escape on non-UTF-8 input instead of failing closed.
        """
        bad = self.tmp / "bad.md"
        bad.write_bytes(b"## Queued\n- [ ] **t** `[id:x]` \xff\xfe\n")
        errors = buildqueue.validate_queue(str(bad))
        self.assertTrue(errors)
        self.assertTrue(any("cannot read queue file" in err
                            for err in errors))
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "buildqueue.py"), "validate",
             "--queue-file", str(bad)],
            cwd=str(REPO), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 1)
        self.assertIn("cannot read queue file", proc.stderr)

    def test_complete_bad_finished_raises_queue_error(self) -> None:
        """A malformed finished stamp is a QueueError, not a traceback.

        Reproducer: ``complete`` raised a bare ``ValueError`` on a bad
        ``[finished:...]`` value (CLI traceback, exit 1).
        """
        with self.assertRaises(buildqueue.QueueError) as ctx:
            buildqueue.complete("seed-1", finished="not-a-date",
                                queue_path=self.queue,
                                runtime_path=self.runtime)
        self.assertIn("finished", str(ctx.exception))
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "buildqueue.py"), "complete",
             "--id", "seed-1", "--finished", "not-a-date",
             "--queue-file", self.queue,
             "--runtime-file", self.runtime],
            cwd=str(REPO), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 2)
        self.assertIn("finished", proc.stderr)

    # -- Positive (+) ----------------------------------------------------
    def test_enqueue_complete_round_trip_preserves_prose(self) -> None:
        """Valid enqueue/complete keeps prose and records history."""
        job = buildqueue.enqueue("extra job", cmd="echo extra",
                                 queue_path=self.queue,
                                 runtime_path=self.runtime)
        self.assertTrue(job["id"].startswith("bq-"))
        text = Path(self.queue).read_text(encoding="utf-8")
        self.assertIn("Mini intake queue (prose must survive mutations)",
                      text)
        done = buildqueue.complete(job["id"], host="any", rc=0,
                                   dur="61s", finished="2026-01-02T03:04:05Z",
                                   queue_path=self.queue,
                                   runtime_path=self.runtime)
        self.assertEqual(done["rc"], 0)
        text = Path(self.queue).read_text(encoding="utf-8")
        self.assertIn("[rc:0]", text)
        self.assertIn("[dur:61s]", text)
        self.assertIn("2026-01-02T03:04:05Z", text)
        # No stray temp files from the atomic queue rewrite.
        leftovers = [p.name for p in self.tmp.iterdir()
                     if p.suffix == ".tmp"]
        self.assertEqual(leftovers, [])

    def test_runtime_round_trip_and_corrupt_tolerance(self) -> None:
        """Runtime state saves/loads; corrupt bytes reset cleanly."""
        buildqueue.save_runtime({"running": {"j": {"host": "h"}}},
                                self.runtime)
        self.assertEqual(buildqueue.load_runtime(self.runtime)["running"],
                         {"j": {"host": "h"}})
        Path(self.runtime).write_text("{broken", encoding="utf-8")
        self.assertEqual(buildqueue.load_runtime(self.runtime),
                         {"running": {}})

    # -- Negative (-) ----------------------------------------------------
    def test_bad_rc_and_dur_fail_closed(self) -> None:
        """Invalid rc/dur values are refused without touching the file."""
        before = Path(self.queue).read_bytes()
        with self.assertRaises(buildqueue.QueueError):
            buildqueue.complete("seed-1", rc="bogus",
                                queue_path=self.queue,
                                runtime_path=self.runtime)
        with self.assertRaises(buildqueue.QueueError):
            buildqueue.complete("seed-1", dur="10x",
                                queue_path=self.queue,
                                runtime_path=self.runtime)
        with self.assertRaises(buildqueue.QueueError):
            buildqueue.enqueue("", cmd="echo x",
                               queue_path=self.queue,
                               runtime_path=self.runtime)
        with self.assertRaises(buildqueue.QueueError):
            buildqueue.cancel("missing-id",
                              queue_path=self.queue,
                              runtime_path=self.runtime)
        self.assertEqual(Path(self.queue).read_bytes(), before)


class LintBaselineAndArtifactsTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="scripts-tooling-audit-"))

    def tearDown(self) -> None:
        import shutil
        shutil.rmtree(str(self.tmp), ignore_errors=True)

    def _run(self, *args: str, cwd: Path | None = None):
        return subprocess.run(
            [sys.executable, str(SCRIPTS / "lint_ghc_quality.py"), *args],
            cwd=str(cwd or REPO), capture_output=True, text=True,
            timeout=120)

    # -- Regression ------------------------------------------------------
    def test_corrupt_baseline_fails_closed(self) -> None:
        """A corrupt baseline exits 2 instead of silent acceptance.

        Reproducer: ``--baseline`` with invalid JSON was silently
        ignored, running the gate with zero suppressions applied.
        """
        root = self.tmp / "root"
        (root / "sub").mkdir(parents=True)
        (root / "A.hs").write_text("fine = 1\n", encoding="utf-8")
        corrupt = self.tmp / "base.json"
        corrupt.write_text("{invalid json", encoding="utf-8")
        proc = self._run(str(root), "--baseline", str(corrupt),
                         "--check")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("baseline", proc.stderr)
        missing = self.tmp / "missing.json"
        proc = self._run(str(root), "--baseline", str(missing),
                         "--check")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("baseline", proc.stderr)

    # -- Positive (+) ----------------------------------------------------
    def test_valid_baseline_still_suppresses(self) -> None:
        """A well-formed baseline keeps suppressing legacy findings."""
        root = self.tmp / "root"
        root.mkdir(parents=True)
        (root / "Legacy.hs").write_text("bad xs = head xs\n",
                                        encoding="utf-8")
        base = self.tmp / "base.json"
        base.write_text(json.dumps({"suppress": [
            {"path": "Legacy.hs", "name": "head"}]}), encoding="utf-8")
        proc = self._run(str(root), "--baseline", str(base), "--check")
        self.assertEqual(proc.returncode, 0)
        proc = self._run(str(root), "--check")
        self.assertEqual(proc.returncode, 1)

    def test_json_and_report_artifacts_are_complete(self) -> None:
        """Artifact writes stay complete with no temp files left over."""
        root = self.tmp / "root"
        root.mkdir(parents=True)
        (root / "A.hs").write_text("fine = 1\n", encoding="utf-8")
        payload = self.tmp / "out.json"
        report = self.tmp / "out.md"
        proc = self._run(str(root), "--json", str(payload),
                         "--report", str(report))
        self.assertEqual(proc.returncode, 0)
        data = json.loads(payload.read_text(encoding="utf-8"))
        self.assertIn("findings", data)
        self.assertIn("summary", data)
        self.assertIn("notes", data)
        self.assertIn("## Summary",
                      report.read_text(encoding="utf-8"))
        leftovers = [p.name for p in self.tmp.iterdir()
                     if p.suffix == ".tmp"]
        self.assertEqual(leftovers, [])


class AuditWriteAtomicTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="scripts-tooling-audit-"))

    def tearDown(self) -> None:
        import shutil
        shutil.rmtree(str(self.tmp), ignore_errors=True)

    # -- Positive (+) ----------------------------------------------------
    def test_write_then_check_round_trip(self) -> None:
        """Registry write/check round trips deterministically."""
        root = self.tmp / "root"
        (root / "scripts").mkdir(parents=True)
        (root / "scripts" / "demo.py").write_text(
            "print('hello')\n", encoding="utf-8")
        (root / "Makefile").write_text("help:\n\t@echo hello\n",
                                       encoding="utf-8")
        reg = self.tmp / "reg.json"
        rep = self.tmp / "rep.md"
        self.assertEqual(audit.cmd_write(root, reg, rep), 0)
        self.assertEqual(audit.cmd_check(root, reg), 0)
        again_reg = self.tmp / "reg2.json"
        again_rep = self.tmp / "rep2.md"
        self.assertEqual(audit.cmd_write(root, again_reg, again_rep), 0)
        self.assertEqual(reg.read_bytes(), again_reg.read_bytes())
        self.assertEqual(rep.read_bytes(), again_rep.read_bytes())

    # -- Regression ------------------------------------------------------
    def test_write_crash_leaves_previous_registry_intact(self) -> None:
        """A failed registry write never tears the previous file.

        Reproducer: the old direct ``write_text`` truncated the live
        registry before writing, so a mid-write crash destroyed it.
        """
        root = self.tmp / "root"
        (root / "scripts").mkdir(parents=True)
        (root / "scripts" / "demo.py").write_text(
            "print('hello')\n", encoding="utf-8")
        reg = self.tmp / "reg.json"
        rep = self.tmp / "rep.md"
        self.assertEqual(audit.cmd_write(root, reg, rep), 0)
        before = reg.read_bytes()
        with mock.patch.object(audit.os, "fsync",
                              side_effect=OSError("injected crash")):
            with self.assertRaises(OSError):
                audit.cmd_write(root, reg, rep)
        self.assertEqual(reg.read_bytes(), before)
        leftovers = [p.name for p in self.tmp.iterdir()
                     if p.suffix == ".tmp"]
        self.assertEqual(leftovers, [])


if __name__ == "__main__":
    unittest.main()
