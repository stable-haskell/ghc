#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Lane 109 INV-QUAL-007 triad: silent-on-success / high-context-on-failure.

Regression:
- A successful wrapped command used to spray its full chatter into logs,
  polluting logs/context/memory. It must now emit exactly one summary
  line on stdout. Conversely a failing run must carry its own context
  (command, cwd, exit, elapsed, env, tails, saved log path) instead of
  relying on incidentally logged lines.

Positive (+):
- Success: rc 0, single summary line, full log file still saved.
- ``--show-warnings`` surfaces captured warning/error lines + summary.
- Liveness ``.`` heartbeat fires while running; ``--no-heartbeat`` hushes it.
- Non-zero exit propagates; remote_queue ``--quiet-on-success`` is opt-in
  and leaves legacy jobs byte-identical.

Negative (-):
- Empty command, bad ``--heartbeat-secs`` / ``--tail-lines`` fail closed
  with exit 2; unspawnable commands fail closed with a packet (no crash);
  huge failing output keeps the packet bounded while the full log is saved.
"""

from __future__ import annotations

import importlib.util
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
RUNNER = SCRIPTS / "quiet_runner.py"


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


remote_queue = _load("remote_queue")


def _run(*argv: str, cwd: str | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(RUNNER), *argv],
        capture_output=True, text=True, timeout=120,
        cwd=cwd or str(REPO))


class RegressionQuietRunner(unittest.TestCase):
    """Success is silent (one line); failure carries its own context."""

    def test_success_emits_single_summary_line_only(self) -> None:
        with tempfile.TemporaryDirectory(prefix="qrs-") as tmp:
            proc = _run("--no-heartbeat", "--log-dir", tmp, "--label", "reg",
                        "--", "bash", "-lc",
                        "echo line1; echo line2; echo line3 >&2")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            lines = proc.stdout.splitlines()
            self.assertEqual(len(lines), 1, proc.stdout)
            self.assertTrue(lines[0].startswith("quiet-runner: ok [reg]"),
                            lines[0])
            self.assertIn("elapsed=", lines[0])
            for spam in ("line1", "line2", "line3"):
                self.assertNotIn(spam, proc.stdout)
                self.assertNotIn(spam, proc.stderr)

    def test_failure_packet_needs_no_incidental_context(self) -> None:
        with tempfile.TemporaryDirectory(prefix="qrf-") as tmp:
            proc = _run("--no-heartbeat", "--log-dir", tmp, "--label", "regf",
                        "--", "bash", "-lc", "exit 3")
            self.assertEqual(proc.returncode, 3)
            pkt = proc.stderr
            for field in ("quiet-runner: FAIL [regf]", "command:",
                          "cwd:", "exit: 3", "elapsed:", "env:",
                          "log:", "--- stdout", "--- stderr"):
                self.assertIn(field, pkt, pkt)


class QuietRunnerPositive(unittest.TestCase):
    """Valid inputs across the repaired code path."""

    def test_success_saves_full_log(self) -> None:
        with tempfile.TemporaryDirectory(prefix="qrp-") as tmp:
            proc = _run("--no-heartbeat", "--log-dir", tmp, "--label", "pos",
                        "--", "bash", "-lc", "echo hello-product; echo oops >&2")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            logs = list(Path(tmp).glob("*.log"))
            self.assertEqual(len(logs), 1)
            blob = logs[0].read_text(encoding="utf-8", errors="replace")
            self.assertIn("hello-product", blob)
            self.assertIn("oops", blob)

    def test_show_warnings_surfaces_captured_lines(self) -> None:
        proc = _run("--no-heartbeat", "--show-warnings", "--label", "warn",
                    "--", "bash", "-lc",
                    "echo all good; echo 'WARNING: disk nearly full' >&2")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("WARNING: disk nearly full", proc.stdout)
        self.assertTrue(proc.stdout.strip().splitlines()[-1].startswith(
            "quiet-runner: ok [warn]"), proc.stdout)
        self.assertIn("warnings=1", proc.stdout)

    def test_heartbeat_dots_then_hushed(self) -> None:
        loud = _run("--heartbeat-secs", "0.1", "--label", "hb",
                    "--", "bash", "-lc", "sleep 0.7")
        self.assertEqual(loud.returncode, 0, loud.stderr)
        self.assertIn(".", loud.stderr)
        self.assertEqual(len(loud.stdout.splitlines()), 1)
        quiet = _run("--no-heartbeat", "--label", "hb",
                     "--", "bash", "-lc", "sleep 0.2")
        self.assertEqual(quiet.returncode, 0, quiet.stderr)
        self.assertNotIn(".", quiet.stderr)

    def test_exit_code_propagates(self) -> None:
        proc = _run("--no-heartbeat", "--label", "rc",
                    "--", "bash", "-lc", "echo boom >&2; exit 7")
        self.assertEqual(proc.returncode, 7)
        self.assertIn("exit: 7", proc.stderr)
        self.assertIn("boom", proc.stderr)

    def test_remote_queue_quiet_flag_opt_in(self) -> None:
        fd, state = tempfile.mkstemp(prefix="qr109-", suffix=".json")
        os.close(fd)
        try:
            Path(state).write_text(json.dumps({"schema_version": 1, "jobs": []}),
                                   encoding="utf-8")
            base = ["--state-file", state, "enqueue", "--label", "q",
                    "--cmd", "echo hi"]
            self.assertEqual(remote_queue.main([*base]), 0)
            plain = remote_queue._wrap_remote_cmd(
                {"cmd": "echo hi", "label": "q", "timeout_s": 60,
                 "remote_log": "/tmp/x.log"}, state)
            self.assertNotIn("quiet_runner", plain)
            self.assertEqual(
                remote_queue.main([*base, "--quiet-on-success"]), 0)
            st = json.loads(Path(state).read_text(encoding="utf-8"))
            flagged = [j for j in st["jobs"] if j.get("quiet_on_success")]
            self.assertEqual(len(flagged), 1)
            wrapped = remote_queue._wrap_remote_cmd(
                {**flagged[0], "remote_log": "/tmp/x.log"}, state)
            self.assertIn("scripts/quiet_runner.py", wrapped)
            self.assertIn("echo hi", wrapped)
        finally:
            try:
                os.unlink(state)
            except OSError:
                pass

    def test_remote_queue_legacy_job_without_flag_stays_legacy(self) -> None:
        wrapped = remote_queue._wrap_remote_cmd(
            {"cmd": "echo hi", "label": "q", "timeout_s": 60,
             "remote_log": "/tmp/x.log"}, "/tmp/nope.json")
        self.assertNotIn("quiet_runner", wrapped)


class QuietRunnerNegative(unittest.TestCase):
    """Malformed, unspawnable, and flooding inputs fail closed."""

    def test_empty_command_refused(self) -> None:
        proc = _run("--no-heartbeat", "--label", "empty", "--")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("refusing empty command", proc.stderr)

    def test_bad_heartbeat_refused(self) -> None:
        for bad in ("0", "-3"):
            proc = _run("--heartbeat-secs", bad, "--label", "hb",
                        "--", "true")
            self.assertEqual(proc.returncode, 2, bad)
            self.assertIn("heartbeat-secs", proc.stderr)

    def test_bad_tail_lines_refused(self) -> None:
        proc = _run("--tail-lines", "-1", "--label", "t",
                    "--", "true")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("tail-lines", proc.stderr)

    def test_unspawnable_command_packet_no_crash(self) -> None:
        with tempfile.TemporaryDirectory(prefix="qrn-") as tmp:
            proc = _run("--no-heartbeat", "--log-dir", tmp, "--label", "nosuch",
                        "--", "/nonexistent-qr-binary-xyz", "--flag")
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("quiet-runner: FAIL [nosuch]", proc.stderr)
            self.assertIn("spawn failed", proc.stderr)

    def test_huge_failure_output_packet_stays_bounded(self) -> None:
        with tempfile.TemporaryDirectory(prefix="qrh-") as tmp:
            proc = _run("--no-heartbeat", "--log-dir", tmp, "--label", "huge",
                        "--tail-lines", "20",
                        "--", "bash", "-lc",
                        "yes FLOODLINE | head -c 2000000; echo ERR >&2; exit 9")
            self.assertEqual(proc.returncode, 9)
            self.assertLess(len(proc.stderr.encode("utf-8")), 200_000,
                            len(proc.stderr))
            self.assertIn("FLOODLINE", proc.stderr)
            logs = list(Path(tmp).glob("*.log"))
            self.assertEqual(len(logs), 1)
            self.assertGreater(logs[0].stat().st_size, 1_000_000)

    def test_secret_env_never_leaks_into_packet(self) -> None:
        env_backup = dict(os.environ)
        os.environ["JVM_GHC_FAKE_TOKEN_XYZ"] = "super-secret-value"
        try:
            mod = _load("quiet_runner")
            snap = mod.relevant_env()
        finally:
            os.environ.clear()
            os.environ.update(env_backup)
        self.assertNotIn("JVM_GHC_FAKE_TOKEN_XYZ", snap)
        self.assertNotIn("super-secret-value", " ".join(snap.values()))


if __name__ == "__main__":
    unittest.main()
