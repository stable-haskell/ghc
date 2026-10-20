#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import os
import hashlib
import signal
import subprocess
import sys
import tempfile
import time
import unittest
from unittest import mock
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import (  # noqa: E402
    FULL_PROCESS_CENSUS_ARGV,
    PROCESS_CENSUS_ARGV,
    SupervisorStop,
    query_full_process_census,
    query_process_census,
    process_group_alive,
    run_supervised,
    terminate_process_group,
    wait_process_group_gone,
)


class _FullCensusChild:
    def __init__(self, *replies, wait_error=None):
        self.pid = 424242
        self.returncode = None
        self.stdin = None
        self.stdout, self.stderr = mock.Mock(), mock.Mock()
        self.replies = list(replies)
        self.communicate_timeouts = []
        self.wait_timeouts = []
        self.kill_count = 0
        self.wait_error = wait_error

    def communicate(self, *, timeout):
        self.communicate_timeouts.append(timeout)
        reply = self.replies.pop(0)
        if isinstance(reply, BaseException):
            raise reply
        out, err, self.returncode = reply
        return out, err

    def kill(self):
        self.kill_count += 1

    def wait(self, *, timeout):
        self.wait_timeouts.append(timeout)
        if self.wait_error:
            raise self.wait_error
        self.returncode = -9
        return -9


class FullProcessCensusTests(unittest.TestCase):
    ROW = b"123 1 123 50 Sun Oct 18 08:00:00 2026 /owned/tool SECRET-ARGV\n"

    def invoke(self, child, callback=None, clock=None, full=True):
        entry = query_full_process_census if full else query_process_census
        argv = FULL_PROCESS_CENSUS_ARGV if full else PROCESS_CENSUS_ARGV
        with mock.patch("agent_supervisor.subprocess.Popen", return_value=child) as spawn:
            with mock.patch("agent_supervisor.time.monotonic", side_effect=clock or (lambda: 10.0)):
                with mock.patch("agent_supervisor.os.killpg") as group_signal:
                    try:
                        return entry(diagnostic_callback=callback)
                    finally:
                        spawn.assert_called_once_with(
                            list(argv), stdin=subprocess.DEVNULL,
                            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                            env={"LC_ALL": "C"},
                        )
                        group_signal.assert_not_called()
                        child.stdout.close.assert_called_once_with()
                        child.stderr.close.assert_called_once_with()

    def test_exact_full_argv_and_metadata_only_complete_success(self):
        child = _FullCensusChild((self.ROW, b"SECRET-STDERR", 0))
        records = []
        self.assertEqual(self.invoke(child, records.append, [10.0, 10.125]), self.ROW)
        self.assertEqual(FULL_PROCESS_CENSUS_ARGV, (
            "/bin/ps", "-ww", "-eo", "pid=,ppid=,pgid=,rss=,lstart=,command=",
        ))
        rec = records[0]
        self.assertEqual((rec.pid, rec.elapsed_seconds, rec.returncode), (424242, 0.125, 0))
        self.assertEqual((rec.rows, rec.numeric_rows, rec.last_numeric_pid), (1, 1, 123))
        self.assertEqual((rec.stdout_bytes, rec.stderr_bytes), (len(self.ROW), 13))
        self.assertEqual(rec.stdout_sha256, hashlib.sha256(self.ROW).hexdigest())
        self.assertTrue(rec.numeric_rows_complete and rec.output_complete and rec.reaped and rec.handles_closed)
        self.assertIsNone(rec.error)
        self.assertEqual(child.communicate_timeouts, [2.0])
        self.assertEqual(child.kill_count, 0)
        self.assertFalse(hasattr(rec, "stdout") or hasattr(rec, "stderr"))
        self.assertNotIn("SECRET", repr(rec))

    def test_numeric_api_keeps_its_argv_raw_diagnostic_and_default(self):
        child = _FullCensusChild((b"unchanged numeric bytes", b"numeric stderr", 0))
        records = []
        self.assertEqual(self.invoke(child, records.append, full=False), b"unchanged numeric bytes")
        self.assertEqual(PROCESS_CENSUS_ARGV, ("/bin/ps", "-axo", "pid=,ppid=,pgid=,rss=,lstart="))
        self.assertEqual(records[0].stdout, b"unchanged numeric bytes")
        self.assertEqual(records[0].stderr, b"numeric stderr")

    def test_no_callback_keeps_hash_diagnostics_off(self):
        child = _FullCensusChild((self.ROW, b"", 0))
        with mock.patch("agent_supervisor.hashlib.sha256") as digest:
            self.assertEqual(self.invoke(child), self.ROW)
        digest.assert_not_called()

    def test_timeout_partial_never_returns_rows_and_preserves_first_error(self):
        failure = subprocess.TimeoutExpired(list(FULL_PROCESS_CENSUS_ARGV), 2, output=self.ROW)
        child = _FullCensusChild(failure, (self.ROW + b"SECRET-PARTIAL", b"SECRET-ERR", -9))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, records.append)
        self.assertIs(caught.exception, failure)
        self.assertEqual(child.communicate_timeouts, [2.0, 1.0])
        self.assertEqual(child.kill_count, 1)
        rec = records[0]
        self.assertFalse(rec.output_complete or rec.numeric_rows_complete)
        self.assertTrue(rec.reaped and rec.handles_closed)
        self.assertEqual(rec.error, "TimeoutExpired")
        self.assertNotIn("SECRET", repr(rec))

    def test_nonzero_status_is_not_a_snapshot(self):
        child = _FullCensusChild((self.ROW, b"SECRET-ERROR", 7))
        records = []
        with self.assertRaises(subprocess.CalledProcessError) as caught:
            self.invoke(child, records.append)
        self.assertEqual(caught.exception.returncode, 7)
        self.assertFalse(records[0].numeric_rows_complete)
        self.assertEqual(records[0].error, "CalledProcessError")
        self.assertEqual(child.kill_count, 0)

    def test_malformed_empty_or_missing_rows_fail_closed(self):
        for row in (b"", b"truncated\n", b"x 1 123 50 Sun Oct 18 08:00:00 2026 tool\n", self.ROW + b"missing\n"):
            with self.subTest(row=row):
                child = _FullCensusChild((row, b"", 0))
                records = []
                with self.assertRaises(SupervisorStop) as caught:
                    self.invoke(child, records.append)
                self.assertEqual(caught.exception.code, "census-malformed-rows")
                self.assertFalse(records[0].numeric_rows_complete)

    def test_cleanup_has_one_remaining_deadline_and_reports_unreaped(self):
        first = subprocess.TimeoutExpired(list(FULL_PROCESS_CENSUS_ARGV), 2, output=self.ROW)
        later = subprocess.TimeoutExpired(list(FULL_PROCESS_CENSUS_ARGV), 0.7, output=b"SECRET-PARTIAL")
        child = _FullCensusChild(first, later, wait_error=TimeoutError("SECRET-REAP"))
        records = []
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, records.append, [100.0, 100.1, 100.4, 101.3, 101.4])
        self.assertIs(caught.exception, first)
        self.assertAlmostEqual(child.communicate_timeouts[1], 0.7)
        self.assertEqual(child.wait_timeouts, [0.0])
        self.assertFalse(records[0].reaped or records[0].output_complete)
        self.assertEqual(records[0].cleanup_errors, ("drain/reap", "reap"))
        self.assertNotIn("SECRET", repr(records[0]))

    def test_close_failure_is_not_success_and_other_pipe_closes(self):
        child = _FullCensusChild((self.ROW, b"", 0))
        first = OSError("SECRET-CLOSE")
        child.stdout.close.side_effect = first
        records = []
        with self.assertRaises(OSError) as caught:
            self.invoke(child, records.append)
        self.assertIs(caught.exception, first)
        self.assertFalse(records[0].handles_closed)
        self.assertEqual(records[0].cleanup_errors, ("stdout.close",))
        self.assertNotIn("SECRET", repr(records[0]))

    def test_callback_failure_after_success_occurs_after_cleanup(self):
        child = _FullCensusChild((self.ROW, b"", 0))
        first = RuntimeError("diagnostic sink failed")
        with self.assertRaises(RuntimeError) as caught:
            self.invoke(child, mock.Mock(side_effect=first))
        self.assertIs(caught.exception, first)

    def test_callback_failure_cannot_replace_timeout_or_malformed_rows(self):
        first = subprocess.TimeoutExpired(list(FULL_PROCESS_CENSUS_ARGV), 2)
        child = _FullCensusChild(first, (b"partial", b"", -9))
        with self.assertRaises(subprocess.TimeoutExpired) as caught:
            self.invoke(child, mock.Mock(side_effect=RuntimeError("callback")))
        self.assertIs(caught.exception, first)
        self.assertIn("callback", " ".join(first.__notes__))
        child = _FullCensusChild((b"bad row", b"", 0))
        with self.assertRaises(SupervisorStop):
            self.invoke(child, mock.Mock(side_effect=RuntimeError("callback")))

    def test_spawn_failure_has_metadata_and_no_owned_pid(self):
        first = FileNotFoundError("SECRET-PATH")
        records = []
        with mock.patch("agent_supervisor.subprocess.Popen", side_effect=first):
            with self.assertRaises(FileNotFoundError) as caught:
                query_full_process_census(diagnostic_callback=records.append)
        self.assertIs(caught.exception, first)
        self.assertIsNone(records[0].pid)
        self.assertTrue(records[0].handles_closed)
        self.assertFalse(records[0].reaped or records[0].output_complete)
        self.assertNotIn("SECRET", repr(records[0]))

    def test_private_core_refuses_an_unfixed_command_without_spawning(self):
        import agent_supervisor
        with mock.patch("agent_supervisor.subprocess.Popen") as spawn:
            with self.assertRaises(ValueError):
                agent_supervisor._query_process_census(("/bin/echo", "untrusted"))
        spawn.assert_not_called()


class SupervisorTests(unittest.TestCase):
    def test_success(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/echo", "hello"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=5,
                no_output_seconds=5,
                max_processes=8,
                max_log_bytes=1024 * 1024,
            )
            self.assertEqual(result.exit_code, 0)
            self.assertIsNone(result.stop_reason)
            self.assertIn("hello", result.stdout_path.read_text(encoding="utf-8"))

    def test_timeout(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=1,
                no_output_seconds=5,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.stop_reason, "timeout")

    def test_no_output(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sleep", "30"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=10,
                no_output_seconds=1,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.stop_reason, "no-output")

    def test_log_cap(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            result = run_supervised(
                argv=["/bin/sh", "-c", "while true; do echo FILL; done"],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=5,
                no_output_seconds=5,
                max_processes=8,
                max_log_bytes=4096,
                poll_seconds=0.05,
            )
            self.assertEqual(result.stop_reason, "log-cap")
            self.assertGreater(result.log_bytes, 4096)

    def test_wait_process_group_gone_after_kill(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            proc = subprocess.Popen(
                ["/bin/sleep", "120"],
                cwd=str(tmp_path),
                start_new_session=True,
            )
            terminate_process_group(proc.pid)
            proc.wait(timeout=5)
            self.assertTrue(wait_process_group_gone(proc.pid, timeout=5))

    def test_sigterm_handler_pattern_reaps_child(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            runner = tmp_path / "runner.py"
            runner.write_text(
                f"""\
import signal
import sys
from pathlib import Path
sys.path.insert(0, {str(ROOT / "scripts")!r})
from agent_supervisor import run_supervised, terminate_process_group, wait_process_group_gone
child = None

def on_sig(signum, _frame):
    global child
    if child is not None:
        terminate_process_group(child)
        wait_process_group_gone(child)
    raise SystemExit(128 + signum)

signal.signal(signal.SIGTERM, on_sig)
run_supervised(
    ["/bin/sleep", "120"],
    Path({str(tmp_path)!r}),
    {{"PATH": "/bin:/usr/bin"}},
    Path("out.log"),
    Path("err.log"),
    30,
    60,
    8,
    1024,
    poll_seconds=0.1,
    on_child_started=lambda p: globals().__setitem__("child", p),
)
""",
                encoding="utf-8",
            )
            proc = subprocess.Popen(
                [sys.executable, str(runner)],
                cwd=str(tmp_path),
                start_new_session=True,
            )
            time.sleep(0.5)
            os.kill(proc.pid, signal.SIGTERM)
            self.assertEqual(proc.wait(timeout=10), 143)

    def test_process_cap(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            script = tmp_path / "fork.sh"
            script.write_text(
                "#!/bin/sh\nfor i in 1 2 3 4 5; do /bin/sleep 20 &\ndone\nwait\n",
                encoding="utf-8",
            )
            script.chmod(0o755)
            result = run_supervised(
                argv=["/bin/sh", str(script)],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=5,
                no_output_seconds=5,
                max_processes=2,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.stop_reason, "process-cap")

    def test_leader_exit_does_not_leave_a_group_child(self) -> None:
        """R01: a zero-exit leader must not leave a same-group sleeper alive."""
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            script = tmp_path / "fork_exit.sh"
            pidfile = tmp_path / "sleeper.pid"
            script.write_text(
                "#!/bin/sh\n"
                "/bin/sleep 20 &\n"
                f"echo $! > {pidfile}\n"
                "exit 0\n",
                encoding="utf-8",
            )
            script.chmod(0o755)
            result = run_supervised(
                argv=["/bin/sh", str(script)],
                cwd=tmp_path,
                env={"PATH": "/bin:/usr/bin"},
                stdout_path=tmp_path / "out.log",
                stderr_path=tmp_path / "err.log",
                wall_seconds=8,
                no_output_seconds=8,
                max_processes=8,
                max_log_bytes=1024 * 1024,
                poll_seconds=0.1,
            )
            self.assertEqual(result.exit_code, 0, result.stderr_path.read_text(encoding="utf-8"))
            self.assertIsNone(result.stop_reason)
            self.assertTrue(pidfile.is_file(), "child did not record its pid")
            sleeper = int(pidfile.read_text(encoding="utf-8").strip())
            still = False
            try:
                os.kill(sleeper, 0)
                still = True
            except (ProcessLookupError, PermissionError, OSError):
                still = False
            self.assertFalse(still, f"sleeper pid {sleeper} still alive after leader exit")
            self.assertFalse(process_group_alive(result.child_pid))


class RawOutputProgressTests(unittest.TestCase):
    """Use a deterministic clock and owned regular files; launch no tool."""

    def invoke(self, action=None, *, initial=b"", finish=5, limit=1024,
               watch=True, wall=30, process_cap=24, observer=None, on_stop=None):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            raw = [root / "compiler.stdout", root / "compiler.stderr"]
            for path in raw:
                path.write_bytes(initial)
            out, err = root / "outer.stdout", root / "outer.stderr"
            clock = [0.0]
            child = mock.Mock(pid=424242, returncode=None)

            def poll():
                if child.returncode is None and clock[0] >= finish:
                    child.returncode = 0
                return child.returncode

            def stop(_pid):
                child.returncode = -15
                if on_stop:
                    on_stop(raw)

            def sleep(_seconds):
                clock[0] += 1
                if action:
                    action(int(clock[0]), raw, out, err)

            child.poll.side_effect = poll
            with mock.patch("agent_supervisor.subprocess.Popen", return_value=child):
                with mock.patch("agent_supervisor.time.monotonic", side_effect=lambda: clock[0]):
                    with mock.patch("agent_supervisor.time.sleep", side_effect=sleep):
                        with mock.patch("agent_supervisor._descendant_count", return_value=1):
                            with mock.patch("agent_supervisor.process_group_members", return_value=[]):
                                with mock.patch("agent_supervisor.terminate_process_group", side_effect=stop):
                                    kwargs = {"progress_output_paths": raw} if watch else {}
                                    if observer is not None:
                                        kwargs.update(process_cap_metric="complete_tree",
                                                      process_cap_observer=observer)
                                    return run_supervised(
                                        ["/owned/fake-tool"], root, {}, out, err,
                                        wall_seconds=wall, no_output_seconds=1.5,
                                        max_processes=process_cap, max_log_bytes=limit,
                                        poll_seconds=1, **kwargs,
                                    )

    @staticmethod
    def append(path, data=b"x"):
        with path.open("ab") as handle:
            handle.write(data)

    def test_raw_only_growth_prevents_original_false_no_output(self):
        def grow(step, raw, _out, _err):
            self.append(raw[step % 2])
        result = self.invoke(grow)
        self.assertIsNone(result.stop_reason)
        self.assertEqual((result.exit_code, result.log_bytes), (0, 5))

    def test_stalled_raw_and_outer_still_stop(self):
        self.assertEqual(self.invoke(finish=10).stop_reason, "no-output")

    def test_old_bytes_and_repeated_sampling_are_not_progress(self):
        result = self.invoke(initial=b"existing", finish=10)
        self.assertEqual((result.stop_reason, result.wall_seconds), ("no-output", 2))
        self.assertEqual(result.log_bytes, 16)

    def test_growth_then_stall_stops_from_last_growth(self):
        def once(step, raw, _out, _err):
            if step == 1:
                self.append(raw[0])
        result = self.invoke(once, finish=10)
        self.assertEqual((result.stop_reason, result.wall_seconds), ("no-output", 3))

    def test_controller_heartbeat_does_not_reset_explicit_raw_clock(self):
        def heartbeat(_step, _raw, out, err):
            self.append(out, b"poll")
            self.append(err, b"status")
        result = self.invoke(heartbeat, finish=10)
        self.assertEqual((result.stop_reason, result.wall_seconds), ("no-output", 2))
        self.assertEqual(result.log_bytes, 20)

    def test_default_outer_progress_behavior_is_unchanged(self):
        def grow(_step, _raw, out, _err):
            self.append(out)
        self.assertIsNone(self.invoke(grow, watch=False).stop_reason)

    def test_raw_and_outer_bytes_both_count_against_same_cap(self):
        def grow(_step, raw, out, _err):
            self.append(raw[0], b"123")
            self.append(out, b"45")
        result = self.invoke(grow, limit=4)
        self.assertEqual((result.stop_reason, result.log_bytes), ("log-cap", 5))

    def test_final_raw_growth_cannot_escape_log_cap_on_exit(self):
        def grow(step, raw, _out, _err):
            if step == 5:
                self.append(raw[0], b"oversized")
            else:
                self.append(raw[0])
        self.assertEqual(self.invoke(grow, limit=10).stop_reason, "log-cap")

    def test_raw_growth_does_not_bypass_wall_or_process_caps(self):
        def grow(_step, raw, _out, _err):
            self.append(raw[0])
        self.assertEqual(self.invoke(grow, wall=1).stop_reason, "timeout")
        self.assertEqual(self.invoke(grow, process_cap=0).stop_reason, "process-cap")

    def test_raw_progress_keeps_complete_tree_unknown_refusal(self):
        from agent_supervisor import ProcessCapSample
        def unknown(_pid):
            return ProcessCapSample(count=1, stop_reason="attribution-error")
        result = self.invoke(observer=unknown)
        self.assertEqual(result.stop_reason, "attribution-error")
        self.assertTrue(result.group_cleanup_proven)

    def test_final_identity_error_does_not_replace_first_stop(self):
        def remove(raw):
            raw[0].unlink()
        self.assertEqual(self.invoke(finish=10, on_stop=remove).stop_reason, "no-output")

    def test_identity_change_at_normal_exit_is_not_accepted(self):
        def replace(step, raw, _out, _err):
            if step == 1:
                raw[0].unlink()
        self.assertEqual(self.invoke(replace, finish=1).stop_reason, "output-path-error")

    def test_raw_shrink_refuses(self):
        def shrink(_step, raw, _out, _err):
            raw[0].write_bytes(b"")
        self.assertEqual(self.invoke(shrink, initial=b"old").stop_reason,
                         "output-path-error")

    def test_raw_disappearance_refuses(self):
        def remove(_step, raw, _out, _err):
            raw[0].unlink()
        self.assertEqual(self.invoke(remove).stop_reason, "output-path-error")

    def test_raw_symlink_replacement_refuses(self):
        def replace(_step, raw, _out, _err):
            raw[0].unlink()
            raw[0].symlink_to(raw[1])
        self.assertEqual(self.invoke(replace).stop_reason, "output-path-error")

    def test_raw_regular_identity_replacement_refuses(self):
        def replace(_step, raw, _out, _err):
            replacement = raw[0].with_suffix(".replacement")
            replacement.write_bytes(b"fresh")
            replacement.replace(raw[0])
        self.assertEqual(self.invoke(replace).stop_reason, "output-path-error")

    def test_raw_stat_error_refuses(self):
        original = Path.lstat
        def fail(path, *args, **kwargs):
            if path.name == "compiler.stderr" and path.stat().st_size:
                raise PermissionError("owned raw unavailable")
            return original(path, *args, **kwargs)
        def grow(_step, raw, _out, _err):
            self.append(raw[1])
        with mock.patch.object(Path, "lstat", fail):
            self.assertEqual(self.invoke(grow).stop_reason, "output-path-error")

    def test_invalid_admission_never_launches(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            a, b = root / "raw", root / "other"
            a.write_bytes(b"")
            b.symlink_to(a)
            variants = [[], [root / "absent"], [b], [root], [Path("relative")],
                        [a, a], [a, b]]
            hardlink = root / "hardlink"
            os.link(a, hardlink)
            variants.append([a, hardlink])
            for paths in variants:
                with self.subTest(paths=paths):
                    with mock.patch("agent_supervisor.subprocess.Popen") as launch:
                        with self.assertRaises(SupervisorStop) as caught:
                            run_supervised(["fake"], root, {}, root / "out", root / "err",
                                           30, 10, 24, 1024,
                                           progress_output_paths=paths)
                        self.assertEqual(caught.exception.code, "output-path-error")
                        launch.assert_not_called()

    def test_outer_hardlink_alias_refuses_without_truncating_raw(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            raw, out = root / "raw", root / "out"
            raw.write_bytes(b"preserve")
            os.link(raw, out)
            with mock.patch("agent_supervisor.subprocess.Popen") as launch:
                with self.assertRaises(SupervisorStop):
                    run_supervised(["fake"], root, {}, out, root / "err",
                                   30, 10, 24, 1024, progress_output_paths=[raw])
                launch.assert_not_called()
            self.assertEqual(raw.read_bytes(), b"preserve")

    def test_outer_alias_and_stable_policy_are_refused_before_launch(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            raw = root / "raw"
            raw.touch()
            for options in [
                {"progress_output_paths": [root / "out"]},
                {"progress_output_paths": [raw], "cleanup_policy": "stable_owned_client",
                 "process_cap_metric": "complete_tree"},
            ]:
                with self.subTest(options=options):
                    with mock.patch("agent_supervisor.subprocess.Popen") as launch:
                        with self.assertRaises(SupervisorStop):
                            run_supervised(["fake"], root, {}, root / "out", root / "err",
                                           30, 10, 24, 1024, **options)
                        launch.assert_not_called()


if __name__ == "__main__":
    unittest.main()
