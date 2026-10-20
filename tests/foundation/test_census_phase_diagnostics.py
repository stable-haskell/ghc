#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Phase attribution with fake owned children only; never query the host."""
from __future__ import annotations

from dataclasses import asdict
from pathlib import Path
import subprocess
import sys
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import agent_supervisor as sup

ROW = b"42 1 42 10 Mon Oct 19 09:00:00 2026 /SECRET/host-arguments\n"


class Clock:
    def __init__(self):
        self.value = 100.0
        self.calls = 0

    def now(self):
        self.calls += 1
        return self.value

    def advance(self, seconds):
        self.value += seconds


class Pipe:
    def __init__(self, clock, failure=None):
        self.clock, self.failure = clock, failure
        self.closed, self.attempts = False, 0

    def close(self):
        self.attempts += 1
        self.clock.advance(.03)
        if self.failure is not None:
            raise self.failure
        self.closed = True


class Child:
    def __init__(self, clock, *outcomes, kill_error=None, wait_error=None):
        self.clock = clock
        self.pid, self.returncode = 424242, None
        self.stdin = None
        self.stdout, self.stderr = Pipe(clock), Pipe(clock)
        self.outcomes = list(outcomes)
        self.communicate_timeouts, self.wait_timeouts = [], []
        self.kills = 0
        self.kill_error, self.wait_error = kill_error, wait_error

    def communicate(self, *, timeout):
        self.communicate_timeouts.append(timeout)
        delay, value = self.outcomes.pop(0)
        self.clock.advance(delay)
        if isinstance(value, BaseException):
            raise value
        out, err, self.returncode = value
        return out, err

    def kill(self):
        self.kills += 1
        self.clock.advance(.1)
        if self.kill_error is not None:
            raise self.kill_error

    def wait(self, *, timeout):
        self.wait_timeouts.append(timeout)
        self.clock.advance(.1)
        if self.wait_error is not None:
            raise self.wait_error
        self.returncode = -9
        return self.returncode


class CensusPhaseDiagnostics(unittest.TestCase):
    def invoke(self, clock, child=None, *, full=False, phase=None, diagnostic=None, spawn_error=None):
        def spawned(*args, **kwargs):
            clock.advance(.25)
            if spawn_error is not None:
                raise spawn_error
            return child

        entry = sup.query_full_process_census if full else sup.query_process_census
        with mock.patch.object(sup.subprocess, "Popen", side_effect=spawned) as spawn, \
                mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.os, "killpg") as group_signal, \
                mock.patch.object(sup.time, "sleep") as sleep:
            try:
                return entry(diagnostic_callback=diagnostic, phase_callback=phase)
            finally:
                spawn.assert_called_once_with(
                    list(sup.FULL_PROCESS_CENSUS_ARGV if full else sup.PROCESS_CENSUS_ARGV),
                    stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                    env={"LC_ALL": "C"})
                group_signal.assert_not_called()
                sleep.assert_not_called()

    def closed(self, child):
        self.assertEqual((child.stdout.attempts, child.stderr.attempts), (1, 1))
        self.assertTrue(child.stdout.closed and child.stderr.closed)

    def test_success_numeric_and_full_durations_and_postclose_order(self):
        for full in [False, True]:
            with self.subTest(full=full):
                clock = Clock()
                child = Child(clock, (.5, (ROW, b"SECRET-stderr", 0)))
                order, observations = [], []

                def diagnostic(record):
                    self.closed(child)
                    clock.advance(.4)
                    order.append("diagnostic")

                def phase(record):
                    self.closed(child)
                    order.append("phase")
                    observations.append(record)
                    clock.advance(9)  # Total must exclude this callback itself.

                self.assertEqual(self.invoke(clock, child, full=full, phase=phase, diagnostic=diagnostic), ROW)
                self.assertEqual(order, ["diagnostic", "phase"])
                rec = observations[0]
                self.assertEqual((rec.query, rec.pid, rec.returncode), ("full" if full else "numeric", 424242, 0))
                for name, expected in [("popen_seconds", .25), ("communicate_seconds", .5),
                                       ("close_seconds", .06), ("diagnostic_seconds", .4), ("total_seconds", 1.21)]:
                    self.assertAlmostEqual(getattr(rec, name), expected)
                self.assertIsNone(rec.kill_seconds)
                self.assertIsNone(rec.drain_seconds)
                self.assertIsNone(rec.reap_seconds)
                self.assertTrue(rec.reaped and rec.handles_closed)
                self.assertIsNone(rec.error_type)
                self.assertNotIn("SECRET", repr(asdict(rec)))
                self.assertEqual(child.communicate_timeouts, [2.0])
                self.assertEqual(child.kills, 0)

    def test_default_off_preserves_exact_clock_calls_and_bytes(self):
        for full, diagnostic, expected_calls in [(False, None, 1), (False, mock.Mock(), 2),
                                                   (True, None, 2), (True, mock.Mock(), 2)]:
            with self.subTest(full=full, diagnostic=diagnostic is not None):
                clock = Clock()
                child = Child(clock, (.5, (ROW, b"", 0)))
                self.assertEqual(self.invoke(clock, child, full=full, diagnostic=diagnostic), ROW)
                self.assertEqual(clock.calls, expected_calls)
                self.closed(child)

    def test_timeout_drain_and_fallback_reap_share_unchanged_cleanup_deadline(self):
        clock = Clock()
        failure = subprocess.TimeoutExpired(list(sup.PROCESS_CENSUS_ARGV), 2, output=b"SECRET-partial")
        later = subprocess.TimeoutExpired(list(sup.PROCESS_CENSUS_ARGV), .9, output=b"SECRET-later")
        child = Child(clock, (2.3, failure), (.6, later))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(clock, child, phase=records.append)
        self.assertIs(caught.exception, failure)
        self.assertEqual(child.communicate_timeouts[0], 2.0)
        self.assertAlmostEqual(child.communicate_timeouts[1], .9)
        self.assertAlmostEqual(child.wait_timeouts[0], .3)
        self.assertEqual(child.kills, 1)
        self.closed(child)
        rec = records[0]
        for name, expected in [("popen_seconds", .25), ("communicate_seconds", 2.3),
                               ("kill_seconds", .1), ("drain_seconds", .6),
                               ("reap_seconds", .1), ("close_seconds", .06), ("total_seconds", 3.41)]:
            self.assertAlmostEqual(getattr(rec, name), expected)
        self.assertIsNone(rec.diagnostic_seconds)
        self.assertEqual(rec.error_type, "TimeoutExpired")
        self.assertEqual(rec.cleanup_steps_failed, ("drain/reap",))
        self.assertNotIn("SECRET", repr(asdict(rec)))

    def test_completed_timeout_drain_has_no_separate_wait_phase(self):
        clock = Clock()
        failure = subprocess.TimeoutExpired(list(sup.PROCESS_CENSUS_ARGV), 2)
        child = Child(clock, (2, failure), (.2, (b"SECRET", b"", -9)))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(clock, child, phase=records.append)
        self.assertIs(caught.exception, failure)
        self.assertAlmostEqual(records[0].drain_seconds, .2)
        self.assertIsNone(records[0].reap_seconds)
        self.assertEqual(child.wait_timeouts, [])
        self.closed(child)

    def test_spawn_failure_reports_pid_none_and_unattempted_phases(self):
        for full in [False, True]:
            clock, records = Clock(), []
            failure = PermissionError("SECRET-spawn-error")
            with self.subTest(full=full), self.assertRaises(PermissionError) as caught:
                self.invoke(clock, full=full, phase=records.append, spawn_error=failure)
            self.assertIs(caught.exception, failure)
            rec = records[0]
            self.assertIsNone(rec.pid)
            self.assertIsNone(rec.returncode)
            self.assertFalse(rec.reaped)
            self.assertTrue(rec.handles_closed)
            self.assertAlmostEqual(rec.popen_seconds, .25)
            self.assertIsNone(rec.communicate_seconds)
            self.assertIsNone(rec.close_seconds)
            self.assertIsNone(rec.drain_seconds)
            self.assertEqual(rec.error_type, "PermissionError")
            self.assertNotIn("SECRET", repr(asdict(rec)))

    def test_nonzero_status_and_full_malformed_rows_still_refuse(self):
        clock, records = Clock(), []
        child = Child(clock, (.5, (ROW, b"SECRET", 7)))
        with self.assertRaises(subprocess.CalledProcessError) as caught:
            self.invoke(clock, child, full=True, phase=records.append)
        self.assertEqual(caught.exception.returncode, 7)
        self.assertEqual(caught.exception.output, ROW)
        self.assertEqual(records[0].error_type, "CalledProcessError")
        self.assertEqual(child.kills, 0)
        child = Child(clock, (.5, (b"bad SECRET row", b"", 0)))
        with self.assertRaises(sup.SupervisorStop) as caught:
            self.invoke(clock, child, full=True, phase=records.append)
        self.assertEqual(caught.exception.code, "census-malformed-rows")
        self.assertEqual(records[-1].error_type, "SupervisorStop")
        self.assertNotIn("SECRET", repr(asdict(records[-1])))

    def test_phase_callback_failure_after_success_propagates_after_close(self):
        clock = Clock()
        child = Child(clock, (.5, (ROW, b"", 0)))
        failure = KeyboardInterrupt("phase sink failed")

        def phase(record):
            self.closed(child)
            raise failure

        with self.assertRaises(KeyboardInterrupt) as caught:
            self.invoke(clock, child, phase=phase)
        self.assertIs(caught.exception, failure)
        self.assertEqual(child.kills, 0)

    def test_existing_diagnostic_failure_keeps_precedence_over_phase_failure(self):
        clock = Clock()
        child = Child(clock, (.5, (ROW, b"", 0)))
        original = RuntimeError("original diagnostic failure")
        records = []

        def diagnostic(record):
            self.closed(child)
            clock.advance(.4)
            raise original

        def phase(record):
            self.closed(child)
            records.append(record)
            raise OSError("SECRET-phase-sink")

        with self.assertRaises(RuntimeError) as caught:
            self.invoke(clock, child, phase=phase, diagnostic=diagnostic)
        self.assertIs(caught.exception, original)
        self.assertAlmostEqual(records[0].diagnostic_seconds, .4)
        self.assertEqual(records[0].error_type, "RuntimeError")
        self.assertIn("census phase diagnostic callback failed: OSError", original.__notes__)
        self.assertNotIn("SECRET", repr(original.__notes__))

    def test_original_query_failure_survives_both_callback_failures(self):
        clock = Clock()
        original = subprocess.TimeoutExpired(list(sup.PROCESS_CENSUS_ARGV), 2)
        child = Child(clock, (2, original), (.2, (b"", b"", -9)))
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(clock, child, diagnostic=mock.Mock(side_effect=RuntimeError("old callback")),
                        phase=mock.Mock(side_effect=ValueError("SECRET-new callback")))
        self.assertIs(caught.exception, original)
        self.closed(child)
        self.assertIn("census diagnostic callback failed: RuntimeError('old callback')", original.__notes__)
        self.assertIn("census phase diagnostic callback failed: ValueError", original.__notes__)

    def test_cleanup_and_close_errors_are_categories_and_never_replace_query_failure(self):
        clock, records = Clock(), []
        original = subprocess.TimeoutExpired(list(sup.PROCESS_CENSUS_ARGV), 2)
        child = Child(clock, (2, original), (.6, TimeoutError("SECRET-drain")),
                      kill_error=PermissionError("SECRET-kill"), wait_error=TimeoutError("SECRET-reap"))
        child.stdout.failure = OSError("SECRET-close")
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(clock, child, phase=records.append)
        self.assertIs(caught.exception, original)
        rec = records[0]
        self.assertFalse(rec.reaped or rec.handles_closed)
        self.assertEqual(rec.cleanup_steps_failed, ("kill", "drain/reap", "reap", "stdout.close"))
        self.assertEqual((child.stdout.attempts, child.stderr.attempts), (1, 1))
        self.assertNotIn("SECRET", repr(asdict(rec)))
        self.assertAlmostEqual(rec.reap_seconds, .1)

    def test_close_failure_after_healthy_query_is_still_failure(self):
        clock, records = Clock(), []
        failure = OSError("SECRET-close")
        child = Child(clock, (.5, (ROW, b"", 0)))
        child.stdout.failure = failure
        with self.assertRaises(OSError) as caught:
            self.invoke(clock, child, phase=records.append)
        self.assertIs(caught.exception, failure)
        self.assertEqual(records[0].error_type, "OSError")
        self.assertFalse(records[0].handles_closed)
        self.assertEqual(child.stderr.attempts, 1)

    def test_existing_diagnostic_dataclass_shapes_remain_unchanged(self):
        self.assertEqual(list(sup.CensusQueryDiagnostic.__dataclass_fields__),
                         ["pid", "elapsed_seconds", "returncode", "stdout", "stderr", "output_complete",
                          "reaped", "handles_closed", "error", "cleanup_errors"])
        self.assertEqual(list(sup.FullCensusQueryDiagnostic.__dataclass_fields__),
                         ["pid", "elapsed_seconds", "returncode", "stdout_bytes", "stderr_bytes", "stdout_sha256",
                          "stderr_sha256", "rows", "numeric_rows", "last_numeric_pid", "numeric_rows_complete",
                          "output_complete", "reaped", "handles_closed", "error", "cleanup_errors"])


if __name__ == "__main__":
    unittest.main()
