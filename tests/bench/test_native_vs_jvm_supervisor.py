# SPDX-License-Identifier: Apache-2.0
"""Supervisor tests: RSS units, exit/signal, cleanup, output limits, daemons."""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

HARNESS = Path(__file__).resolve().parents[2] / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

from collectors import (  # noqa: E402
    classify_wait,
    normalize_rss,
    run_supervised,
    split_daemon_accounting,
    truncate_bytes,
)


class RssNormalizationTests(unittest.TestCase):
    def test_darwin_reports_bytes(self) -> None:
        self.assertEqual(normalize_rss(123456, "darwin"), 123456)

    def test_linux_reports_kib(self) -> None:
        self.assertEqual(normalize_rss(1024, "linux"), 1024 * 1024)

    def test_unknown_platform_rejected(self) -> None:
        with self.assertRaises(ValueError):
            normalize_rss(10, "plan9")


class ExitSignalTests(unittest.TestCase):
    def test_exit_status_classified(self) -> None:
        kind, code, sig = classify_wait(3)
        self.assertEqual((kind, code, sig), ("exit", 3, None))

    def test_signal_death_distinguished_from_exit(self) -> None:
        kind, code, sig = classify_wait(-signal.SIGTERM)
        self.assertEqual(kind, "signal")
        self.assertIsNone(code)
        self.assertEqual(sig, signal.SIGTERM)

    def test_real_signal_stays_signal(self) -> None:
        result = run_supervised(
            [sys.executable, "-c", "import os; os.kill(os.getpid(), 15)"],
            timeout_s=30.0,
        )
        self.assertEqual(result.exit_kind, "signal")
        self.assertEqual(result.signal_number, signal.SIGTERM)
        self.assertIsNone(result.exit_code)


class OutputLimitTests(unittest.TestCase):
    def test_truncation_flagged(self) -> None:
        data, truncated = truncate_bytes(b"abcdef", 4)
        self.assertEqual(data, b"abcd")
        self.assertTrue(truncated)

    def test_exact_fit_not_truncated(self) -> None:
        data, truncated = truncate_bytes(b"abcd", 4)
        self.assertEqual(data, b"abcd")
        self.assertFalse(truncated)

    def test_supervised_stdout_bounded(self) -> None:
        result = run_supervised(
            [sys.executable, "-c", "import sys; sys.stdout.write('x' * 100000)"],
            timeout_s=30.0,
            stdout_limit=1024,
        )
        self.assertEqual(result.exit_kind, "exit")
        self.assertEqual(result.exit_code, 0)
        self.assertLessEqual(len(result.stdout), 1024)
        self.assertTrue(result.stdout_truncated)


class CleanupTests(unittest.TestCase):
    def test_timeout_kills_descendant_group(self) -> None:
        marker = Path(tempfile.gettempdir()) / f"bench-grandchild-{os.getpid()}"
        if marker.exists():
            marker.unlink()
        script = (
            "import subprocess, sys, os, time, pathlib; "
            "subprocess.Popen([sys.executable, '-c', "
            "\"import time, os, pathlib; "
            "pathlib.Path(os.environ['BENCH_MARKER']).write_text(str(os.getpid())); "
            "time.sleep(60)\"]); "
            "time.sleep(60)"
        )
        env = dict(os.environ, BENCH_MARKER=str(marker))
        result = run_supervised(
            [sys.executable, "-c", script], timeout_s=3.0, env=env
        )
        self.assertEqual(result.exit_kind, "timeout")
        self.assertTrue(result.censored)
        self.assertTrue(marker.exists(), "grandchild did not start before timeout")
        grandchild_pid = int(marker.read_text(encoding="utf-8").strip())
        # Give the kill a moment, then check no descendant survives.
        time.sleep(0.5)
        alive = True
        try:
            os.kill(grandchild_pid, 0)
        except ProcessLookupError:
            alive = False
        if marker.exists():
            marker.unlink()
        self.assertFalse(alive, "descendant process group survived the supervisor")

    def test_clean_exit_needs_no_kill(self) -> None:
        result = run_supervised(
            [sys.executable, "-c", "print('hello')"], timeout_s=30.0
        )
        self.assertEqual(result.exit_kind, "exit")
        self.assertEqual(result.exit_code, 0)
        self.assertFalse(result.censored)
        self.assertIn(b"hello", result.stdout)


class DaemonSeparationTests(unittest.TestCase):
    def test_client_and_server_costs_stay_separate(self) -> None:
        session = split_daemon_accounting(
            500_000_000,
            {
                "queue_ns": 1_000_000,
                "service_ns": 400_000_000,
                "cpu_delta_ns": 350_000_000,
                "frontend_child_cpu_ns": 50_000_000,
                "requests_completed": 1,
            },
        )
        self.assertEqual(session.client_latency_ns, 500_000_000)
        self.assertEqual(session.server_service_ns, 400_000_000)
        self.assertTrue(session.is_complete())
        # Client latency never stands in for server work.
        self.assertNotEqual(
            session.client_latency_ns, session.server_service_ns
        )

    def test_missing_server_spans_are_null_never_zero(self) -> None:
        session = split_daemon_accounting(10, {})
        self.assertIsNone(session.server_service_ns)
        self.assertIsNone(session.server_queue_ns)
        self.assertFalse(session.is_complete())


if __name__ == "__main__":
    unittest.main()
