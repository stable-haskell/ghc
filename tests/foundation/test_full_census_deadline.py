#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Caller-elected census budgets with fake clocks/children; no host queries."""
from dataclasses import asdict
from pathlib import Path
import math
import subprocess
import sys
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
from test_census_phase_diagnostics import Clock, Child, ROW, sup


class FullCensusDeadline(unittest.TestCase):
    def invoke(self, clock, child, *, budget=5.0, deadline=110.0,
               diagnostic=None, spawn_delay=0.25, **options):
        def spawn(*args, **kwargs):
            clock.advance(spawn_delay)
            return child

        records = [] if diagnostic is None else None
        callback = records.append if records is not None else diagnostic
        with mock.patch.object(sup.subprocess, "Popen", side_effect=spawn) as started, \
                mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.os, "killpg") as group_signal, \
                mock.patch.object(sup.time, "sleep") as sleep:
            try:
                result = sup.query_full_process_census(
                    timeout_seconds=budget, deadline_monotonic=deadline,
                    diagnostic_callback=callback, **options)
                return result, records
            finally:
                started.assert_called_once_with(
                    list(sup.FULL_PROCESS_CENSUS_ARGV), stdin=subprocess.DEVNULL,
                    stdout=subprocess.PIPE, stderr=subprocess.PIPE, env={"LC_ALL": "C"})
                group_signal.assert_not_called()
                sleep.assert_not_called()

    def test_opt_in_five_seconds_has_per_row_selected_deadline(self):
        clock = Clock()
        child = Child(clock, (2.4, (ROW, b"", 0)))
        result, rows = self.invoke(clock, child)
        self.assertEqual(result, ROW)
        self.assertEqual(child.communicate_timeouts, [4.75])
        self.assertEqual(child.kills, 0)
        row = rows[0]
        self.assertIsInstance(row, sup.FullCensusQueryDiagnostic)
        self.assertIsInstance(row, sup.FullCensusDeadlineQueryDiagnostic)
        self.assertEqual(row.requested_timeout_seconds, 5.0)
        self.assertEqual(row.effective_timeout_seconds, 4.75)
        self.assertEqual(row.query_deadline_monotonic, 105.0)
        self.assertEqual(row.job_deadline_monotonic, 110.0)
        self.assertTrue(row.numeric_rows_complete and row.output_complete)
        self.assertTrue(row.reaped and row.handles_closed)
        self.assertNotIn("SECRET", repr(asdict(row)))

    def test_nearer_job_cutoff_dominates_and_includes_spawn_time(self):
        clock = Clock()
        child = Child(clock, (.1, (ROW, b"", 0)))
        result, rows = self.invoke(clock, child, deadline=100.75)
        self.assertEqual(result, ROW)
        self.assertEqual(child.communicate_timeouts, [.5])
        self.assertEqual(rows[0].query_deadline_monotonic, 100.75)
        self.assertEqual(rows[0].effective_timeout_seconds, .5)

    def test_cutoff_expiring_during_spawn_stops_and_cleans_owned_child(self):
        clock = Clock()
        child = Child(clock, (.1, (ROW, b"", -9)))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(clock, child, deadline=100.1, diagnostic=records.append)
        self.assertEqual(caught.exception.timeout, 0.0)
        self.assertEqual(child.kills, 1)
        self.assertEqual(len(child.communicate_timeouts), 1)  # cleanup only
        self.assertLessEqual(child.communicate_timeouts[0], 1.0)
        self.assertFalse(records[0].output_complete)
        self.assertEqual(records[0].effective_timeout_seconds, 0.0)
        self.assertEqual(records[0].error, "TimeoutExpired")
        self.assertTrue(child.stdout.closed and child.stderr.closed)

    def test_opt_in_timeout_preserves_original_error_and_one_second_cleanup(self):
        clock = Clock()
        original = subprocess.TimeoutExpired(list(sup.FULL_PROCESS_CENSUS_ARGV), 4.75,
                                             output=b"SECRET-partial")
        drain = subprocess.TimeoutExpired(list(sup.FULL_PROCESS_CENSUS_ARGV), .9,
                                          output=b"SECRET-drain")
        child = Child(clock, (4.75, original), (.6, drain))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(clock, child, diagnostic=records.append)
        self.assertIs(caught.exception, original)
        self.assertEqual(child.communicate_timeouts[0], 4.75)
        self.assertAlmostEqual(child.communicate_timeouts[1], .9)
        self.assertAlmostEqual(child.wait_timeouts[0], .3)
        self.assertEqual(child.kills, 1)
        row = records[0]
        self.assertEqual(row.error, "TimeoutExpired")
        self.assertFalse(row.output_complete or row.numeric_rows_complete)
        self.assertTrue(row.reaped and row.handles_closed)
        self.assertEqual(row.cleanup_errors, ("drain/reap",))
        self.assertNotIn("SECRET", repr(asdict(row)))

    def test_diagnostic_failure_cannot_replace_timeout(self):
        clock = Clock()
        original = subprocess.TimeoutExpired(list(sup.FULL_PROCESS_CENSUS_ARGV), 4.75)
        child = Child(clock, (4.75, original), (.1, (b"", b"", -9)))
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(clock, child, diagnostic=mock.Mock(side_effect=ValueError("sink")))
        self.assertIs(caught.exception, original)
        self.assertTrue(child.stdout.closed and child.stderr.closed)
        self.assertIn("census diagnostic callback failed", " ".join(original.__notes__))

    def test_success_delivered_after_selected_cutoff_is_not_a_snapshot(self):
        clock = Clock()
        child = Child(clock, (5.0, (ROW, b"", 0)))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired):
            self.invoke(clock, child, diagnostic=records.append)
        self.assertEqual(child.communicate_timeouts, [4.75])
        self.assertEqual(child.kills, 0)  # already reaped, never signal its old PID
        self.assertEqual(records[0].error, "TimeoutExpired")
        self.assertFalse(records[0].output_complete or records[0].numeric_rows_complete)
        self.assertTrue(records[0].reaped and records[0].handles_closed)

    def test_spawn_failure_records_selection_without_owning_a_pid(self):
        clock, records = Clock(), []
        original = PermissionError("SECRET-spawn")
        with mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.subprocess, "Popen", side_effect=original) as spawn:
            with self.assertRaises(PermissionError) as caught:
                sup.query_full_process_census(timeout_seconds=5.0, deadline_monotonic=110.0,
                                             diagnostic_callback=records.append)
        self.assertIs(caught.exception, original)
        spawn.assert_called_once()
        self.assertIsNone(records[0].pid)
        self.assertIsNone(records[0].effective_timeout_seconds)
        self.assertEqual(records[0].query_deadline_monotonic, 105.0)
        self.assertFalse(records[0].reaped or records[0].output_complete)
        self.assertTrue(records[0].handles_closed)
        self.assertNotIn("SECRET", repr(asdict(records[0])))

    def test_empty_malformed_and_nonzero_results_still_refuse(self):
        for raw, status, expected in [(b"", 0, sup.SupervisorStop),
                                      (b"bad SECRET row", 0, sup.SupervisorStop),
                                      (ROW, 7, subprocess.CalledProcessError)]:
            with self.subTest(raw=raw, status=status):
                clock = Clock()
                child = Child(clock, (.1, (raw, b"", status)))
                with self.assertRaises(expected):
                    self.invoke(clock, child)
                self.assertTrue(child.stdout.closed and child.stderr.closed)

    def test_invalid_opt_in_is_refused_before_spawn(self):
        invalid = [dict(timeout_seconds=value, deadline_monotonic=110.0,
                        diagnostic_callback=mock.Mock())
                   for value in (True, False, 0, -1, 2, 4, 6, math.inf, math.nan, "5")]
        invalid += [dict(timeout_seconds=5.0, deadline_monotonic=value,
                         diagnostic_callback=mock.Mock())
                    for value in (None, True, False, 0, -1, 100, math.inf, math.nan, "110", 10**1000)]
        invalid += [dict(timeout_seconds=5.0, deadline_monotonic=110.0),
                    dict(deadline_monotonic=110.0)]
        clock = Clock()
        with mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.subprocess, "Popen") as spawn:
            for options in invalid:
                with self.subTest(options=options), self.assertRaises(ValueError):
                    sup.query_full_process_census(**options)
            spawn.assert_not_called()

    def test_numeric_public_api_rejects_opt_in(self):
        with mock.patch.object(sup.subprocess, "Popen") as spawn:
            with self.assertRaises(TypeError):
                sup.query_process_census(timeout_seconds=5.0, deadline_monotonic=110.0)
            spawn.assert_not_called()

    def test_private_numeric_core_cannot_acquire_the_full_budget(self):
        with mock.patch.object(sup.subprocess, "Popen") as spawn:
            with self.assertRaises(ValueError):
                sup._query_process_census(sup.PROCESS_CENSUS_ARGV,
                                          _full_deadline_monotonic=110.0,
                                          _timeout_selected=mock.Mock())
            spawn.assert_not_called()

    def test_default_full_record_has_original_shape_bytes_and_clock_count(self):
        clock = Clock()
        child = Child(clock, (.1, (ROW, b"", 0)))
        rows = []
        with mock.patch.object(sup.subprocess, "Popen", return_value=child), \
                mock.patch.object(sup.time, "monotonic", side_effect=clock.now):
            self.assertEqual(sup.query_full_process_census(diagnostic_callback=rows.append), ROW)
        self.assertIs(type(rows[0]), sup.FullCensusQueryDiagnostic)
        self.assertEqual(len(asdict(rows[0])), 16)
        self.assertEqual(child.communicate_timeouts, [2.0])
        self.assertEqual(clock.calls, 2)


if __name__ == "__main__":
    unittest.main()
