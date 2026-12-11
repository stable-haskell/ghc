# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W294 triad: N/N shard-triple auto-ingest + supervisor stale check.

Regression: a 2/3-finished triple (and a store with no pixel check)
previously waited forever with no ingest and no alert.
(+) 3/3 done/done_with_failures shards -> fetch, matrix ingest with
    --from-runtests-shard xN --no-runtests-summary, render-html, and
    analyze_pixel_clusters --check, each >=300s; fresh store is silent.
(-) Duplicate/missing/failed shards, malformed labels, corrupt store,
    and a failing ingest step fail closed (stderr + wake, never silent).
No Java is compiled here, so _jvm_test_cache.cached_javac is unneeded.
"""
from __future__ import annotations

import contextlib
import importlib.util
import io
import json
import shutil
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


pai = _load("pixel_auto_ingest")
rq = _load("remote_queue")
sd = _load("supervisor_daemon")
COMMIT = "abc1234def"
XML = ('<?xml version="1.0"?><testsuite tests="1">'
       '<testcase classname="normal" name="t1(normal)"/></testsuite>\n')


def shard(k, status="done", n=3, commit=COMMIT, junit=True):
    job = {"id": "job-%d" % k, "status": status,
           "label": "pixel-temurin-jar-normal-shard-%d-%d-%s" % (k, n, commit),
           "assigned_host": "aarch64-darwin-%d.lan" % (2 + k),
           "cmd": "pixel.sh --out-dir /tmp/r/shard-%d/pixel-out" % k}
    if junit:
        job["pixel_junit_path"] = "/tmp/r/shard-%d/pixel-out/junit.xml" % k
    return job


def triple():
    return [shard(1), shard(2, "done_with_failures"), shard(3)]


class TripleCase(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="w294-"))
        self.addCleanup(shutil.rmtree, self.tmp, ignore_errors=True)
        self.store = self.tmp / "docs" / "reports" / "testsuite-pixel-normal.json"
        src = self.tmp / "junit.xml"
        src.write_text(XML, encoding="utf-8")
        self._src = src
        self.calls = []

    def _fetch(self, host, remote, dest):
        Path(dest).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(self._src, dest)

    def _run(self, argv, timeout_s):
        self.calls.append((list(argv), timeout_s))
        return (1, "boom") if any("ingest" == a for a in argv) and \
            getattr(self, "fail_ingest", False) else (0, "")

    def _go(self, jobs):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            res = pai.run_complete_shard_triples(
                jobs, self.tmp / "out", self.store, self.tmp / "catalog.json",
                runner=self._run, fetch_fn=self._fetch,
                wake_fn=lambda *a: self.calls.append(("wake", a)))
        return res, err.getvalue()

    # regression: partial triple must not ingest (was: silent forever)
    def test_regression_partial_and_stale(self):
        self.assertEqual(pai.find_complete_shard_triples(triple()[:2]), [])
        self.assertEqual(rq.find_complete_shard_triples(triple()[:2]), [])
        old = {"runs": [{"target": "temurin-jar", "way": "normal",
                         "commit": COMMIT, "timestamp": "2000-01-01T00:00:00+00:00"}]}
        warns = sd.check_stale_pixel(old, now_epoch=2_000_000_000)
        self.assertTrue(any(w.startswith("STALE_PIXEL") for w in warns))

    # positive: complete triple ingests end-to-end (fake fetch/runner only)
    def test_positive_complete_triple(self):
        res, err = self._go(triple())
        self.assertEqual(len(res), 1)
        self.assertTrue(res[0]["ok"], err)
        self.assertEqual(rq.find_complete_shard_triples(triple())[0]["n"], 3)
        flat = [a for argv, _ in self.calls if isinstance(argv, list) for a in argv]
        self.assertEqual(flat.count("--from-runtests-shard"), 3)
        for need in ("--no-runtests-summary", "--target", "temurin-jar",
                     "--way", "normal", "--commit", COMMIT, "--out",
                     "render-html", "--check"):
            self.assertIn(need, flat)
        self.assertTrue(all(t >= 300 for argv, t in self.calls
                            if isinstance(argv, list)))

    # negative: malformed/duplicate/failed/corrupt/failing paths fail closed
    def test_negative_fail_closed(self):
        dup = triple() + [shard(1)]
        self.assertEqual(pai.find_complete_shard_triples(dup), [])
        bad = triple()
        bad[2] = shard(3, "failed")
        self.assertEqual(pai.find_complete_shard_triples(bad), [])
        self.assertIsNone(pai.parse_shard_label("pixel-x-normal-shard-4-3-abc1234"))
        self.assertIsNone(pai.parse_shard_label("not-a-shard"))
        self.assertTrue(sd.check_stale_pixel({"runs": "x"}, now_epoch=0))
        self.assertTrue(sd.check_stale_pixel(None, now_epoch=0))
        fresh = {"runs": [{"target": "temurin-jar", "way": "normal",
                           "commit": COMMIT + "0000",
                           "timestamp": "2999-01-01T00:00:00+00:00"}]}
        self.assertEqual(sd.check_stale_pixel(fresh, now_epoch=0), [])
        self.assertTrue(sd.find_uningested_shard_triples(triple(), {"runs": []}))
        self.assertEqual(sd.find_uningested_shard_triples(triple(), fresh), [])
        self.fail_ingest = True
        res, err = self._go(triple())
        self.assertFalse(res[0]["ok"])
        self.assertIn("FAILED", err)
        self.assertTrue(any(c[0] == "wake" for c in self.calls))


if __name__ == "__main__":
    unittest.main()
