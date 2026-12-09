#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (+ / - / regression) for ``tests/foundation/_jvm_test_cache.py``
and ``last_refusal_reason`` in ``scripts/remote_queue.py``.
"""

from __future__ import annotations

import json
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import remote_preflight as rp
from scripts import remote_queue as rq
from tests.foundation import _jvm_test_cache as jtc


class JvmTestCacheTriadTest(unittest.TestCase):
    def test_positive_cache_hit_skips_recompilation(self) -> None:
        if shutil.which("javac") is None and not os.environ.get("JAVA_HOME"):
            self.skipTest("no javac on PATH or JAVA_HOME")
        with tempfile.TemporaryDirectory(prefix="jvm-cache-pos-") as td:
            root = Path(td)
            src = root / "Hello.java"
            src.write_text("public class Hello { public static int v() { return 42; } }\n", encoding="utf-8")
            cache = root / "cache"
            d1 = jtc.cached_javac([src], cache_root=cache)
            self.assertTrue((d1 / "Hello.class").is_file())
            self.assertTrue((d1 / ".stamp.json").is_file())
            import unittest.mock as _mock
            with _mock.patch("subprocess.run", side_effect=AssertionError("cache hit must not invoke javac")):
                d2 = jtc.cached_javac([src], cache_root=cache)
            self.assertEqual(d1, d2)

    def test_negative_missing_or_invalid_java_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="jvm-cache-neg-") as td:
            root = Path(td)
            with self.assertRaises(ValueError):
                jtc.cached_javac([], cache_root=root / "cache")
            with self.assertRaises(ValueError):
                jtc.cached_javac([root / "NoSuch.java"], cache_root=root / "cache")
            if shutil.which("javac") is not None or os.environ.get("JAVA_HOME"):
                bad = root / "Broken.java"
                bad.write_text("public class Broken { invalid syntax !!! }\n", encoding="utf-8")
                with self.assertRaises(RuntimeError):
                    jtc.cached_javac([bad], cache_root=root / "cache")

    def test_regression_bans_slow_git_log_s_in_new_triads(self) -> None:
        with tempfile.TemporaryDirectory(prefix="jvm-cache-reg-") as td:
            bad_test = Path(td) / "test_bad_triad.py"
            bad_test.write_text(
                'cmd = ["git", "log", "--reverse", "-S", "MARKER", "--", "foo.py"]\n',
                encoding="utf-8",
            )
            good_test = Path(td) / "test_good_triad.py"
            good_test.write_text('cmd = ["git", "log", "-n", "5", "--oneline"]\n', encoding="utf-8")
            hits = jtc.find_banned_git_log_s([bad_test, good_test])
            self.assertEqual(len(hits), 1)
            self.assertIn("test_bad_triad.py", hits[0][0])


class RemoteQueueRefusalReasonTriadTest(unittest.TestCase):
    def test_regression_job1705_refusal_reason_persisted_when_blocked(self) -> None:
        """Negative + regression: when _launch refuses a job, remote-queue.json records last_refusal_reason."""
        with tempfile.TemporaryDirectory(prefix="rq-refusal-") as td:
            sf = Path(td) / "remote-queue.json"
            state = {
                "next_id": 2,
                "jobs": [
                    {
                        "id": "job-1",
                        "priority": "P0",
                        "label": "verify-native-stuff",
                        "cmd": "echo verify native-verify-run",
                        "host_affinity": "x86_64-linux-9",
                        "status": "queued",
                        "assigned_host": None,
                        "started_at": None,
                    }
                ],
            }
            sf.write_text(json.dumps(state), encoding="utf-8")
            # Force _launch refusal via fake caps_probe showing has_native_oracle=False
            hosts = [{"host": "x86_64-linux-9", "state": "idle", "disk_avail_gb": 500.0}]
            assigned = rq.dispatch_once(
                hosts,
                state_file=str(sf),
                caps_probe_fn=lambda h: {
                    "reachable": True,
                    "os_arch": "x86_64-linux",
                    "has_native_oracle": False,
                    "disk_avail_gb": 500.0,
                },
            )
            self.assertEqual(assigned, [])
            saved = json.loads(sf.read_text(encoding="utf-8"))
            job = saved["jobs"][0]
            self.assertEqual(job["status"], "queued")
            self.assertIn("has_native_oracle", job.get("last_refusal_reason", ""))
            self.assertIsInstance(job.get("last_refusal_at"), float)

    def test_positive_bootstrap_native_ghc_allowed_without_existing_oracle(self) -> None:
        ok, missing = rp.host_satisfies_job(
            {"reachable": True, "os_arch": "x86_64-linux", "has_native_oracle": False},
            {
                "label": "linux9-p0-goal0037-build-native914-perf-flagships",
                "cmd": "cd /build/jvm-ghc-linux9-clean && nix build -L .#native-ghc -o /build/linux9-native-ghc",
            },
        )
        self.assertTrue(ok)
        self.assertEqual(missing, [])
