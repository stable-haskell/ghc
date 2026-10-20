#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Census environment isolation with fake children only; no host queries."""
from pathlib import Path
import subprocess
import sys
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
from test_census_phase_diagnostics import Child, Clock, ROW, sup


# Synthetic canaries, never values taken from the user's environment.
PARENT_ENV = {
    "API_KEY": "census-test-api-canary",
    "SSH_AUTH_SOCK": "/test/credential-agent.sock",
    "AWS_SECRET_ACCESS_KEY": "census-test-cloud-canary",
    "PATH": "/test/untrusted-bin",
    "LC_ALL": "tr_TR.UTF-8",
    "LANG": "tr_TR.UTF-8",
    "TZ": "UTC",
}


class CensusEnvironment(unittest.TestCase):
    def success(self, *, full=False, deadline=False):
        clock = Clock()
        child = Child(clock, (.1, (ROW, b"", 0)))
        records = []
        options = {"diagnostic_callback": records.append}
        if deadline:
            options.update(timeout_seconds=5.0, deadline_monotonic=110.0)
        entry = sup.query_full_process_census if full else sup.query_process_census
        with mock.patch.dict(sup.os.environ, PARENT_ENV, clear=True), \
                mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.subprocess, "Popen", return_value=child) as spawn, \
                mock.patch.object(sup.os, "killpg") as group_signal:
            self.assertEqual(entry(**options), ROW)
            spawn.assert_called_once_with(
                list(sup.FULL_PROCESS_CENSUS_ARGV if full else sup.PROCESS_CENSUS_ARGV),
                stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                env={"LC_ALL": "C"})
            self.assertEqual(dict(sup.os.environ), PARENT_ENV)
            group_signal.assert_not_called()
        self.assertEqual(child.kills, 0)
        self.assertTrue(child.stdout.closed and child.stderr.closed)
        self.assertTrue(records[0].reaped and records[0].handles_closed)
        self.assertEqual(child.communicate_timeouts, [5.0 if deadline else 2.0])

    def test_numeric_query_has_only_explicit_c_locale(self):
        self.success()

    def test_full_query_has_only_explicit_c_locale(self):
        self.success(full=True)

    def test_opt_in_full_query_keeps_environment_and_deadline(self):
        self.success(full=True, deadline=True)

    def test_environment_is_fresh_per_query_and_parent_is_unchanged(self):
        clock = Clock()
        children = [Child(clock, (.1, (ROW, b"", 0))) for _ in range(2)]
        observed = []

        def spawn(*args, **kwargs):
            env = kwargs.get("env")
            observed.append(None if env is None else dict(env))
            if env is not None:
                env["MUTATED_BY_TEST"] = "not-shared"
            return children[len(observed) - 1]

        with mock.patch.dict(sup.os.environ, PARENT_ENV, clear=True), \
                mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.subprocess, "Popen", side_effect=spawn):
            for _ in children:
                self.assertEqual(sup.query_process_census(), ROW)
            self.assertEqual(dict(sup.os.environ), PARENT_ENV)
        self.assertEqual(observed, [{"LC_ALL": "C"}, {"LC_ALL": "C"}])
        self.assertTrue(all(c.stdout.closed and c.stderr.closed for c in children))

    def test_timeout_keeps_original_error_and_owned_child_cleanup(self):
        clock = Clock()
        original = subprocess.TimeoutExpired(list(sup.PROCESS_CENSUS_ARGV), 2.0)
        child = Child(clock, (2.0, original), (.1, (b"", b"", -9)))
        with mock.patch.dict(sup.os.environ, PARENT_ENV, clear=True), \
                mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.subprocess, "Popen", return_value=child) as spawn, \
                mock.patch.object(sup.os, "killpg") as group_signal:
            with self.assertRaises(subprocess.TimeoutExpired) as caught:
                sup.query_process_census()
            self.assertIs(caught.exception, original)
            self.assertEqual(spawn.call_args.kwargs.get("env"), {"LC_ALL": "C"})
            self.assertEqual(dict(sup.os.environ), PARENT_ENV)
            group_signal.assert_not_called()
        self.assertEqual(child.kills, 1)
        self.assertEqual(child.communicate_timeouts[0], 2.0)
        self.assertLessEqual(child.communicate_timeouts[1], 1.0)
        self.assertTrue(child.stdout.closed and child.stderr.closed)

    def test_spawn_failure_propagates_without_a_child(self):
        original = PermissionError("synthetic spawn denial")
        records = []
        with mock.patch.dict(sup.os.environ, PARENT_ENV, clear=True), \
                mock.patch.object(sup.subprocess, "Popen", side_effect=original) as spawn, \
                mock.patch.object(sup.os, "killpg") as group_signal:
            with self.assertRaises(PermissionError) as caught:
                sup.query_process_census(diagnostic_callback=records.append)
            self.assertIs(caught.exception, original)
            self.assertEqual(spawn.call_args.kwargs.get("env"), {"LC_ALL": "C"})
            self.assertEqual(dict(sup.os.environ), PARENT_ENV)
            group_signal.assert_not_called()
        self.assertIsNone(records[0].pid)
        self.assertTrue(records[0].handles_closed)

    def test_unapproved_query_is_rejected_before_spawn(self):
        with mock.patch.object(sup.subprocess, "Popen") as spawn:
            with self.assertRaises(ValueError):
                sup._query_process_census(("ps", "-axo", "pid="))
            spawn.assert_not_called()

    def test_malformed_full_result_still_refuses_and_closes_pipes(self):
        clock = Clock()
        child = Child(clock, (.1, (b"not a census row\n", b"", 0)))
        with mock.patch.object(sup.time, "monotonic", side_effect=clock.now), \
                mock.patch.object(sup.subprocess, "Popen", return_value=child) as spawn:
            with self.assertRaises(sup.SupervisorStop) as caught:
                sup.query_full_process_census()
            self.assertEqual(caught.exception.code, "census-malformed-rows")
            self.assertEqual(spawn.call_args.kwargs.get("env"), {"LC_ALL": "C"})
        self.assertTrue(child.stdout.closed and child.stderr.closed)


if __name__ == "__main__":
    unittest.main()
