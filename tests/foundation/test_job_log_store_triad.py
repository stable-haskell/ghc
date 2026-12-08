#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 84 INV-QUAL-007 triad: full compressed job-log archive (zstd/gzip).

Positive (+):
- ``save_full_log`` + ``read_cached_log`` round-trip with zstd (when
  installed) and gzip fallback; full retrieval (``tail_lines=None``,
  ``truncated=False``) and tail retrieval (``tail_lines=50``,
  ``truncated=True``, ``total_lines=200``).
- ``GET /api/queue/log?id=<id>`` returns the tail by default while
  ``?full=1`` returns the full log.

Negative (-):
- Path traversal ids (``../x``), corrupt ``.log.zst``/``.log.gz`` files,
  and missing files fail closed without exceptions.

Regression:
- ``prune_expired_logs`` deletes files with mtime older than 7 days
  (``now - 8*86400``) while preserving fresh files (``now - 2*86400``).
"""

from __future__ import annotations

import gzip
import importlib.util
import json
import os
import shutil
import sys
import tempfile
import time
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))


def _load(name: str):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


jls = _load("job_log_store")
cockpit = _load("cockpit_server")

MINI_QUEUE = """# Mini Queue

## Queued

## Standing Auto-Refill

## Completed (Recent)
"""


def _lines(n: int) -> bytes:
    return "".join(f"line-{i:04d} payload\n" for i in range(n)).encode()


class RoundTripTest(unittest.TestCase):
    """Positive (+): save/read round-trip, full vs tail."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="lane84-jls-"))
        self.old_logs = os.environ.get("JVM_GHC_BUILDER_LOGS")
        os.environ["JVM_GHC_BUILDER_LOGS"] = str(self.tmp)

    def tearDown(self) -> None:
        if self.old_logs is None:
            os.environ.pop("JVM_GHC_BUILDER_LOGS", None)
        else:
            os.environ["JVM_GHC_BUILDER_LOGS"] = self.old_logs

    def _round_trip(self, jid: str, raw: bytes) -> None:
        dest = jls.save_full_log(jid, raw, self.tmp)
        self.assertTrue(dest.is_file())
        full, path, total, trunc = jls.read_cached_log(
            jid, tail_lines=None, log_dir=self.tmp)
        self.assertEqual(total, 200)
        self.assertFalse(trunc)
        assert full is not None
        self.assertEqual(full.encode(), raw)
        tail, _, total2, trunc2 = jls.read_cached_log(
            jid, tail_lines=50, log_dir=self.tmp)
        self.assertEqual(total2, 200)
        self.assertTrue(trunc2)
        assert tail is not None
        tlines = tail.splitlines()
        self.assertEqual(len(tlines), 50)
        self.assertTrue(tlines[0].startswith("line-0150"))

    def test_round_trip_native_backend(self) -> None:
        raw = _lines(200)
        dest = jls.save_full_log("rt-job-1", raw, self.tmp)
        # Backend depends on PATH: zstd when available, else gzip.
        if shutil.which("zstd"):
            self.assertTrue(str(dest).endswith(".log.zst"))
        else:
            self.assertTrue(str(dest).endswith(".log.gz"))
        self._round_trip("rt-job-2", raw)

    def test_round_trip_gzip_fallback(self) -> None:
        raw = _lines(200)
        real_which = shutil.which
        try:
            shutil.which = lambda _n: None  # type: ignore[assignment]
            dest = jls.save_full_log("gz-job-1", raw, self.tmp)
        finally:
            shutil.which = real_which  # type: ignore[assignment]
        self.assertTrue(str(dest).endswith(".log.gz"))
        # Force gzip read even if zstd exists: remove any .zst shadow.
        zst = self.tmp / "gz-job-1.log.zst"
        try:
            zst.unlink()
        except OSError:
            pass
        text, path, total, trunc = jls.read_cached_log(
            "gz-job-1", tail_lines=None, log_dir=self.tmp)
        self.assertEqual(total, 200)
        self.assertFalse(trunc)
        assert text is not None
        self.assertEqual(text.encode(), raw)


class QueueLogFullEndpointTest(unittest.TestCase):
    """Positive (+): ``?full=1`` vs default tail over the real endpoint."""

    def _restore_test_env(self) -> None:
        for key, old in (("JVM_GHC_BUILDER_LOGS", self.old_logs),
                         ("JVM_GHC_REMOTE_QUEUE_FILE", self.old_rq),
                         ("JVM_GHC_BUILDQUEUE_RUNTIME", self.old_rt)):
            if old is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = old

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="lane84-full-"))
        self.old_logs = os.environ.get("JVM_GHC_BUILDER_LOGS")
        os.environ["JVM_GHC_BUILDER_LOGS"] = str(self.tmp / "logs")
        self.old_rq = os.environ.get("JVM_GHC_REMOTE_QUEUE_FILE")
        fd, rq_path = tempfile.mkstemp(prefix="lane84-rq-",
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
        self.repo.mkdir(parents=True, exist_ok=True)
        (self.repo / "BUILDQUEUE.md").write_text(
            MINI_QUEUE, encoding="utf-8")
        self.jid = "job-0042"
        state = {"schema_version": 1, "jobs": [{
            "id": self.jid, "label": "big bench", "cmd": "echo bench",
            "host_affinity": "any", "priority": "P1", "status": "done",
            "assigned_host": "aarch64-darwin-3.lan",
            "remote_log": f"/tmp/jvm-ghc-events/builders/{self.jid}.log",
            "enqueued_at": 1.0, "started_at": 2.0, "finished_at": 9.0,
            "rc": 0, "timeout_s": 60}]}
        Path(self.rq_path).write_text(json.dumps(state), encoding="utf-8")
        (Path(os.environ["JVM_GHC_BUILDER_LOGS"])).mkdir(
            parents=True, exist_ok=True)
        jls.save_full_log(self.jid, _lines(600),
                           Path(os.environ["JVM_GHC_BUILDER_LOGS"]))

    def tearDown(self) -> None:
        self._restore_test_env()
        try:
            os.unlink(self.rq_path)
        except OSError:
            pass

    def test_default_tail_truncated_and_full_returns_all(self) -> None:
        code, tail = cockpit.queue_log_response(self.jid, self.repo)
        self.assertEqual(code, 200)
        self.assertTrue(tail["ok"])
        self.assertTrue(tail["truncated"])
        self.assertEqual(tail["total_lines"], 600)
        self.assertEqual(len(str(tail["log"]).splitlines()), 400)
        self.assertIn(tail["compressed"], ("zstd", "gzip", "none"))
        self.assertIn("size_bytes", tail)
        code2, full = cockpit.queue_log_response(
            self.jid, self.repo, full=True)
        self.assertEqual(code2, 200)
        self.assertFalse(full["truncated"])
        self.assertEqual(full["total_lines"], 600)
        self.assertEqual(len(str(full["log"]).splitlines()), 600)
        self.assertIn("line-0000", str(full["log"]))


class FailClosedTest(unittest.TestCase):
    """Negative (-): traversal, corrupt archives, missing files."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="lane84-neg-"))

    def test_traversal_ids_fail_closed(self) -> None:
        for bad in ("../x", "..\\x", "/etc/passwd", "", "a" * 81,
                    "bad id!"):
            text, path, total, trunc = jls.read_cached_log(
                bad, log_dir=self.tmp)
            self.assertIsNone(text)
            self.assertIsNone(path)
            self.assertEqual(total, 0)
            self.assertFalse(trunc)
        with self.assertRaises(ValueError):
            jls.save_full_log("../x", b"data", self.tmp)
        self.assertIsNone(
            jls.archive_remote_log("../x", "h", "/tmp/r.log", REPO,
                                   self.tmp))

    def test_corrupt_archives_fail_closed(self) -> None:
        (self.tmp / "c1.log.gz").write_bytes(b"not-a-gzip!!")
        text, _, _, _ = jls.read_cached_log("c1", log_dir=self.tmp)
        self.assertIsNone(text)
        (self.tmp / "c2.log.zst").write_bytes(b"not-a-zstd!!")
        text2, _, _, _ = jls.read_cached_log("c2", log_dir=self.tmp)
        # With zstd present the corrupt frame fails; without zstd the
        # reader skips to the next candidate (none) -> also None.
        self.assertIsNone(text2)
        (self.tmp / "c3.log").write_bytes(b"plain fallback\n")
        text3, path3, total3, _ = jls.read_cached_log(
            "c3", log_dir=self.tmp)
        self.assertIsNotNone(text3)
        self.assertEqual(total3, 1)

    def test_missing_file_and_gzip_magic(self) -> None:
        text, path, total, trunc = jls.read_cached_log(
            "no-such-job-zzz", log_dir=self.tmp)
        self.assertIsNone(text)
        self.assertIsNone(path)
        self.assertEqual((total, trunc), (0, False))
        # Honest gzip bytes still decode via the gzip path.
        (self.tmp / "g9.log.gz").write_bytes(
            gzip.compress(b"hello\nworld\n"))
        text4, _, total4, _ = jls.read_cached_log("g9", log_dir=self.tmp)
        self.assertEqual(total4, 2)
        assert text4 is not None
        self.assertIn("world", text4)


class PruneRegressionTest(unittest.TestCase):
    """Regression: 7-day TTL prunes stale archives, keeps fresh ones."""

    def test_prune_expired_keeps_fresh(self) -> None:
        d = Path(tempfile.mkdtemp(prefix="lane84-prune-"))
        old = d / "old.log.zst"
        old_gz = d / "old2.log.gz"
        fresh = d / "fresh.log.zst"
        old.write_bytes(b"x")
        old_gz.write_bytes(b"y")
        fresh.write_bytes(b"z")
        now = time.time()
        stale = now - 8 * 86400
        young = now - 2 * 86400
        os.utime(old, (stale, stale))
        os.utime(old_gz, (stale, stale))
        os.utime(fresh, (young, young))
        removed = jls.prune_expired_logs(d, jls.TTL_SECONDS)
        self.assertEqual(removed, 2)
        self.assertFalse(old.exists())
        self.assertFalse(old_gz.exists())
        self.assertTrue(fresh.exists())
        self.assertEqual(jls.TTL_SECONDS, 7 * 86400)


if __name__ == "__main__":
    unittest.main()
