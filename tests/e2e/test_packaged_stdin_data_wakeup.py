# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Additive parked DATA wakeup regression; original EOF-after-feed test unchanged.

The existing frozen Main.hs observes threadStatus# == BlockedOnRead before
RDY and waits on fd0 without consuming data. This stronger host protocol keeps
stdin OPEN after writing x, until exact wakeup:ok LF AND successful process
completion. Only then may cleanup close the pipe. This proves return before
EOF, not byte consumption. The historical 1916911e JAR does not qualify this
new assertion. Native-reference success alone does not qualify the installed
compiler or copied-JAR wakeup behavior; retain those results separately.

Reuse the original fresh native-FIRST/nonthreaded GHC-O1, installed native CLI,
recorded JDK, copied plain JAR, clean environment, sandbox and owned cleanup
setup. The native reference alone uses the existing qualified tool binding for
the pinned GHC's libiconv and compiler tools; installed compilation and JAR
execution retain their original clean environments. The trusted controller
requires the existing outer heavy lease and complete-tree caps; profile
existence does not admit execution. The authenticated native driver applies
per-stage sandboxes, while native GHC and runtime children retain their own
profiles. No worker,
source, golden, normalizer, RTS, compiler or protected-test mutation.

After qualification admission, select exactly:
  GHC_JVM_WAKEUP_COMPILER=native GHC_JVM_WAKEUP_INSTALL_HOME=<qualified-prefix>
  GHC_JVM_DEMO_CMD=<qualified-prefix>/bin/jvm-unknown-java25-ghc
  GHC_JVM_WAKEUP_NATIVE_GHC=<pinned-GHC>
  GHC_JVM_WAKEUP_COMPILER_PROFILE=<absolute-caller-bound-compiler.sb>
  <pinned-python> -B tests/e2e/test_packaged_stdin_data_wakeup.py \
    PackagedStdinDataWakeup.test_data_wakeup_before_eof
Pure controls select DataWakeupProtocolCheck and start no child or filesystem IO.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import resource
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path
from unittest.mock import patch

PROTECTED = Path(__file__).with_name("test_packaged_stdin_wakeup.py")
PROTECTED_SHA256 = "1a56a5244d38d5544169e3019c399db935250c36dda2027f73284d39812529e9"
if hashlib.sha256(PROTECTED.read_bytes()).hexdigest() != PROTECTED_SHA256:
    raise RuntimeError("frozen parked-wakeup helper changed; review its dependency")
SPEC = importlib.util.spec_from_file_location("ghc_jvm_stdin_wakeup_for_data_regression", PROTECTED)
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)


def _data_protocol(test, proc, out_tap, err_tap, observed, note, *,
                   clock=time.monotonic, pause=time.sleep,
                   marker_timeout=base.MARKER_TIMEOUT, exit_timeout=base.EXIT_TIMEOUT):
    """One fixed protocol over an already owned child; never closes stdin."""
    test.assertIsNotNone(proc.stdin, "stdin must be the owned live pipe")
    test.assertFalse(proc.stdin.closed, "stdin already closed before park")
    deadline = clock() + marker_timeout
    while base.RDY_NEEDLE not in err_tap.snapshot():
        test.assertIsNone(proc.poll(), "child exited without a park-gated RDY")
        test.assertLess(clock(), deadline, "park-gated RDY timeout with stdin open")
        pause(base.POLL_SLICE)
    observed["rdy_observed_at"] = clock()
    note("marker", "park-gated RDY; stdin open")
    test.assertFalse(proc.stdin.closed, "stdin closed before data feed")
    test.assertEqual(out_tap.snapshot(), b"", "stdout before data feed")
    observed["prefeed_stdout_bytes"] = 0
    observed["feed_at"] = clock()
    test.assertEqual(proc.stdin.write(base.FEED_BYTE), len(base.FEED_BYTE), "short data feed")
    proc.stdin.flush()
    test.assertFalse(proc.stdin.closed, "data feed closed stdin")
    note("feed", "one x byte flushed; stdin remains open")

    # One shared post-feed deadline bounds output observation AND process exit.
    deadline = clock() + exit_timeout
    while True:
        data = out_tap.snapshot()
        test.assertTrue(base.WAKEUP_OUT.startswith(data), "wrong wakeup bytes")
        if data == base.WAKEUP_OUT:
            break
        status = proc.poll()
        test.assertTrue(status is None or status == 0, "child failed before data wakeup")
        test.assertFalse(proc.stdin.closed, "stdin closed while awaiting data wakeup")
        test.assertLess(clock(), deadline, "data wakeup timeout while stdin remains open")
        pause(base.POLL_SLICE)
    observed["wakeup_observed_at"] = clock()
    observed["first_stdout_at"] = out_tap.first_at()
    test.assertIsNotNone(observed["first_stdout_at"], "missing stdout timestamp")
    test.assertLess(observed["rdy_observed_at"], observed["feed_at"])
    test.assertLessEqual(observed["feed_at"], observed["first_stdout_at"])
    note("wakeup", "exact wakeup:ok LF observed BEFORE stdin close")
    test.assertFalse(proc.stdin.closed, "stdin closed before successful completion")
    remaining = deadline - clock()
    test.assertGreater(remaining, 0, "data wakeup exhausted process-exit budget")
    status = proc.wait(timeout=remaining)
    observed["exit_observed_at"] = clock()
    observed["returncode"] = status
    observed["stdin_open_at_exit"] = not proc.stdin.closed
    test.assertEqual(status, 0, "child did not complete successfully before EOF")
    test.assertTrue(observed["stdin_open_at_exit"], "EOF preceded successful process completion")
    test.assertEqual(out_tap.snapshot(), base.WAKEUP_OUT, "trailing wakeup bytes")
    test.assertIn(base.RDY_NEEDLE, err_tap.snapshot())
    note("exit", "rc=0 while stdin STILL OPEN")


def _close_after_reap(proc, complete, observed, note, *, reap=base.kill_group_and_reap,
                      clock=time.monotonic):
    """Failure cleanup reaps its owned child before introducing EOF."""
    try:
        if complete:
            if proc.poll() != 0 or not observed.get("stdin_open_at_exit"):
                raise AssertionError("successful protocol lacks reaped/open-stdin evidence")
        elif proc.poll() is None:
            reap(proc)
    finally:
        observed["stdin_close_phase"] = "after-successful-process-exit" if complete else "failure-cleanup"
        if proc.stdin is not None:
            proc.stdin.close()
        observed["stdin_close_at"] = clock()
        observed["stdin_closed"] = proc.stdin is None or proc.stdin.closed
        if not observed["stdin_closed"]:
            raise AssertionError("owned stdin close did not complete")
        note("stdin-close", observed["stdin_close_phase"])


def _verify_drained(test, proc, out_tap, err_tap, pumps_stopped):
    test.assertTrue(pumps_stopped, "owned output pumps did not stop")
    test.assertEqual(proc.poll(), 0, "final owned child status changed")
    test.assertEqual(out_tap.snapshot(), base.WAKEUP_OUT, "late or trailing wakeup bytes")
    test.assertIn(base.RDY_NEEDLE, err_tap.snapshot())


def _close_output_streams(proc, pumps_stopped):
    """Close captured output only after the reaped child's pumps release it."""
    if not pumps_stopped:
        return "skipped-pump-active"
    if proc.poll() is None:
        return "skipped-child-live"
    streams = (proc.stdout, proc.stderr)
    for stream in streams:
        if stream is None or stream.closed:
            continue
        try:
            stream.close()
        except (OSError, ValueError):
            # Keep collecting both pipe closes and preserve an existing
            # protocol/cleanup failure for the owner to report.
            pass
    return ("closed" if all(stream is None or stream.closed for stream in streams)
            else "close-failed")


class PackagedStdinDataWakeup(unittest.TestCase):
    maxDiff = 4096

    def test_data_wakeup_before_eof(self):
        if base.COMPILER_MODE != "native":
            self.skipTest("NOT ACCEPTANCE: explicit GHC_JVM_WAKEUP_COMPILER=native required")
        # Keep the frozen helper and its assertions intact. Only the exact
        # native-reference compile receives the already qualified native tools;
        # those linker flags must not leak into installed compilation or runs.
        from tests.e2e import native_oracle_tools, test_native_installed_cli_basics

        run = base.procgroup.run
        compiler_argv = base.compiler_argv
        native_sandboxed_argv = base.native_sandboxed_argv
        cli = test_native_installed_cli_basics.need_native_cmd(self, base.log_root())
        self.assertEqual(cli, (Path(base.INSTALL_HOME) / "bin/jvm-unknown-java25-ghc").resolve())

        def role_argv(argv, profile):
            # The authenticated native driver applies its own per-stage
            # sandboxes. Darwin cannot nest those inside a whole-CLI sandbox.
            # Native GHC, profile builders and JVM probes retain their sandbox.
            if argv and Path(argv[0]).is_absolute() and Path(argv[0]).resolve() == cli:
                return list(argv)
            return compiler_argv(argv, profile)

        native_prefix = base.compiler_argv(
            [str(base.PINNED_GHC), "--make", "-O1", "-fforce-recomp", "-rtsopts"],
            Path(base.COMPILER_PROFILE) if base.COMPILER_PROFILE else None,
        )

        def run_with_native_tools(argv, **kwargs):
            if argv[:len(native_prefix)] == native_prefix:
                env = kwargs["env"]
                native_env, record = native_oracle_tools.sealed_native_env_with_tools(
                    self, Path(base.INSTALL_HOME) / "bin/jvm-unknown-java25-ghc",
                    Path(env["TMPDIR"]), Path(env["HOME"]),
                )
                kwargs["env"] = native_env
                (base.log_root() / "native-tool-record.json").write_text(
                    json.dumps(record, sort_keys=True, indent=2, default=str) + "\n",
                    encoding="utf-8",
                )
            return run(argv, **kwargs)

        def native_profile_with_tools(test, logdir, binary, cwd, env, profile):
            # Profile construction invokes otool too. Bind the same qualified
            # native tools as the reference compile; keep the program's run
            # environment and the frozen profile/cleanup protocol unchanged.
            native_env, record = native_oracle_tools.sealed_native_env_with_tools(
                test, cli, Path(env["TMPDIR"]), Path(env["HOME"]),
            )
            (logdir / "native-profile-tools.json").write_text(
                json.dumps(record, sort_keys=True, indent=2, default=str) + "\n",
                encoding="utf-8",
            )
            return native_sandboxed_argv(test, logdir, binary, cwd, native_env, profile)

        with (patch.object(base.procgroup, "run", side_effect=run_with_native_tools),
              patch.object(base, "compiler_argv", side_effect=role_argv),
              patch.object(base, "native_sandboxed_argv", side_effect=native_profile_with_tools)):
            base.PackagedStdinWakeup.test_01_park_gated_wakeup(self)

    def _live_pipe_run(self, logdir, exec_argv, elsewhere, run_env, events, t0):
        def note(kind, detail=""):
            events.append(f"{time.monotonic() - t0:9.3f}s {kind} {detail}")
        proc = subprocess.Popen(exec_argv, cwd=str(elsewhere), env=run_env,
                                stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                stderr=subprocess.PIPE, start_new_session=True)
        self.addCleanup(lambda: base.kill_group_and_reap(proc) if proc.poll() is None else proc.poll())
        self.assertIsNotNone(proc.stdout)
        self.assertIsNotNone(proc.stderr)
        out_tap, err_tap = base.StreamTap(), base.StreamTap()
        pumps = [threading.Thread(target=base._pump, args=(stream, tap), daemon=True)
                 for stream, tap in [(proc.stdout, out_tap), (proc.stderr, err_tap)]]
        for thread in pumps:
            thread.start()
        observed = {"protocol": "park-data-complete-before-EOF", "complete": False}
        try:
            _data_protocol(self, proc, out_tap, err_tap, observed, note)
            observed["data_and_exit_before_eof"] = True
        finally:
            try:
                _close_after_reap(proc, observed.get("data_and_exit_before_eof", False), observed, note)
                observed["input_cleanup_completed"] = True
            finally:
                for thread in pumps:
                    thread.join(timeout=base.procgroup.CLEANUP_TIMEOUT)
                observed["pumps_stopped"] = all(not thread.is_alive() for thread in pumps)
                observed["output_stream_close"] = _close_output_streams(
                    proc, observed["pumps_stopped"])
                note("output-streams", observed["output_stream_close"])
                try:
                    if observed.get("data_and_exit_before_eof") and observed.get("input_cleanup_completed"):
                        _verify_drained(self, proc, out_tap, err_tap, observed["pumps_stopped"])
                        self.assertEqual(observed["output_stream_close"], "closed",
                                         "owned output streams did not close after drain")
                        observed["complete"] = True
                finally:
                    base.write_run_log(logdir, "run", argv=exec_argv, cwd=elsewhere,
                                       returncode=proc.poll(), stdout=out_tap.snapshot(), stderr=err_tap.snapshot(),
                                       events=events, env=run_env)
                    (logdir / "run.stdin-protocol.json").write_text(json.dumps(observed, indent=2) + "\n")
        return out_tap.snapshot(), err_tap.snapshot()


# In-memory process/pipe doubles. They model the decisive causal difference:
# an EOF-dependent child cannot produce bytes or exit while stdin stays open.
class _Clock:
    def __init__(self): self.at = 0.0
    def __call__(self): self.at += 0.001; return self.at
    def pause(self, seconds): self.at += seconds


class _Pipe:
    def __init__(self, proc): self.proc, self.closed = proc, False
    def write(self, data):
        if self.closed: raise ValueError("closed pipe")
        self.proc.trace.append("write")
        self.proc.fed = data == base.FEED_BYTE
        self.proc.feed_at = self.proc.clock()
        return 0 if self.proc.short else len(data)
    def flush(self): self.proc.trace.append("flush")
    def close(self): self.proc.trace.append("close"); self.closed = True


class _Process:
    def __init__(self, *, eof_only=False, marker=True, before=False, data=None,
                 status=0, hangs=False, short=False):
        self.clock, self.trace = _Clock(), []
        self.eof_only, self.marker, self.before = eof_only, marker, before
        self.data = base.WAKEUP_OUT if data is None else data
        self.status, self.hangs, self.short = status, hangs, short
        self.fed, self.delivered, self.feed_at, self.returncode = False, False, None, None
        self.stdin = _Pipe(self)
    def poll(self): return self.returncode
    def wait(self, timeout):
        if self.hangs or self.eof_only and not self.stdin.closed:
            raise subprocess.TimeoutExpired("mock-owned-child", timeout)
        if not self.eof_only:
            assert not self.stdin.closed
        self.trace.append("wait-closed" if self.stdin.closed else "wait-open")
        self.returncode = self.status
        return self.returncode


class _Tap:
    def __init__(self, proc, stderr=False): self.proc, self.stderr = proc, stderr
    def snapshot(self):
        p = self.proc
        if self.stderr: return base.RDY_NEEDLE if p.marker else b""
        if p.before: return base.WAKEUP_OUT
        if p.fed and (not p.eof_only or p.stdin.closed):
            p.delivered = True
            return p.data
        return b""
    def first_at(self): return self.proc.feed_at + 0.001 if self.proc.delivered else None


class DataWakeupProtocolCheck(unittest.TestCase):
    def protocol(self, proc):
        observed = {}
        _data_protocol(self, proc, _Tap(proc), _Tap(proc, True), observed,
                       lambda *_: None, clock=proc.clock, pause=proc.clock.pause,
                       marker_timeout=0.1, exit_timeout=0.1)
        return observed

    def test_open_pipe_data_and_exit_positive(self):
        p = _Process(); evidence = self.protocol(p)
        self.assertFalse(p.stdin.closed)
        self.assertTrue(evidence["stdin_open_at_exit"])
        self.assertEqual(p.trace, ["write", "flush", "wait-open"])
        _close_after_reap(p, True, evidence, lambda *_: None, clock=p.clock)
        self.assertEqual(p.trace[-1], "close")
        self.assertGreater(evidence["stdin_close_at"], evidence["exit_observed_at"])
        self.assertGreater(evidence["stdin_close_at"], evidence["wakeup_observed_at"])

    def test_eof_dependent_parent_false_positive_refuses(self):
        p = _Process(eof_only=True)
        with self.assertRaisesRegex(AssertionError, "data wakeup timeout"):
            self.protocol(p)
        self.assertFalse(p.stdin.closed)
        # The historical close-after-feed protocol could unblock this double.
        p.stdin.close()
        self.assertEqual(_Tap(p).snapshot(), base.WAKEUP_OUT)
        self.assertEqual(p.wait(timeout=0.1), 0)  # old close-after-feed could pass

    def test_prefeed_stdout_refuses(self):
        with self.assertRaisesRegex(AssertionError, "stdout before data feed"):
            self.protocol(_Process(before=True))

    def test_missing_marker_refuses_without_feed(self):
        p = _Process(marker=False)
        with self.assertRaisesRegex(AssertionError, "RDY timeout"):
            self.protocol(p)
        self.assertFalse(p.fed)

    def test_wrong_output_refuses(self):
        with self.assertRaisesRegex(AssertionError, "wrong wakeup bytes"):
            self.protocol(_Process(data=b"wrong"))

    def test_late_output_after_exit_is_not_accepted(self):
        p = _Process(); self.protocol(p)
        p.data += b"late"
        with self.assertRaisesRegex(AssertionError, "late or trailing"):
            _verify_drained(self, p, _Tap(p), _Tap(p, True), True)

    def test_nonzero_exit_refuses(self):
        with self.assertRaisesRegex(AssertionError, "complete successfully"):
            self.protocol(_Process(status=7))

    def test_no_exit_before_eof_refuses(self):
        p = _Process(hangs=True)
        with self.assertRaises(subprocess.TimeoutExpired): self.protocol(p)
        self.assertFalse(p.stdin.closed)

    def test_already_closed_input_refuses(self):
        p = _Process(); p.stdin.close()
        with self.assertRaisesRegex(AssertionError, "already closed"):
            self.protocol(p)

    def test_short_feed_refuses(self):
        with self.assertRaisesRegex(AssertionError, "short data feed"):
            self.protocol(_Process(short=True))

    def test_failure_reaps_before_close(self):
        p = _Process(eof_only=True); evidence = {}
        def reap(child):
            self.assertFalse(child.stdin.closed)
            child.trace.append("reap"); child.returncode = -9
        _close_after_reap(p, False, evidence, lambda *_: None, reap=reap, clock=p.clock)
        self.assertEqual(p.trace, ["reap", "close"])
        self.assertEqual(evidence["stdin_close_phase"], "failure-cleanup")

    def test_cleanup_reap_error_still_closes_and_refuses(self):
        p = _Process(); evidence = {}
        def reap(_): raise RuntimeError("owned reap failed")
        with self.assertRaisesRegex(RuntimeError, "owned reap failed"):
            _close_after_reap(p, False, evidence, lambda *_: None, reap=reap, clock=p.clock)
        self.assertTrue(p.stdin.closed)

    def test_only_stronger_actual_selector_is_discovered(self):
        self.assertEqual(unittest.defaultTestLoader.getTestCaseNames(PackagedStdinDataWakeup),
                         ["test_data_wakeup_before_eof"])
        self.assertEqual(base.FIXTURE_SHA256, "b825eb1bcf3cfaa1541bca155fd7c0f1a13fb667ba0d4d032561573a9015fd9f")


class _OwnedOutputStream:
    def __init__(self, *, fail_close=False):
        self.closed = False
        self.close_calls = 0
        self.fail_close = fail_close

    def close(self):
        self.close_calls += 1
        if self.fail_close:
            raise OSError("owned output close failed")
        self.closed = True


class _OwnedOutputProcess:
    def __init__(self, *, status=0, fail_stdout_close=False):
        self.status = status
        self.stdin = _OwnedOutputStream()
        self.stdout = _OwnedOutputStream(fail_close=fail_stdout_close)
        self.stderr = _OwnedOutputStream()

    def poll(self):
        return self.status


class _UnstoppedPumpThread:
    def __init__(self, *, target, args, daemon):
        self.target = target
        self.args = args
        self.daemon = daemon

    def start(self):
        pass

    def join(self, timeout):
        pass

    def is_alive(self):
        return True


class OutputPipeCleanupCheck(unittest.TestCase):
    def test_reaped_child_and_stopped_pumps_close_both_owned_streams(self):
        proc = _OwnedOutputProcess()
        self.assertEqual(_close_output_streams(proc, True), "closed")
        self.assertTrue(proc.stdout.closed)
        self.assertTrue(proc.stderr.closed)
        self.assertEqual((proc.stdout.close_calls, proc.stderr.close_calls), (1, 1))

    def test_pump_stop_failure_skips_close_without_cleanup_error(self):
        proc = _OwnedOutputProcess()
        self.assertEqual(_close_output_streams(proc, False), "skipped-pump-active")
        self.assertFalse(proc.stdout.closed)
        self.assertFalse(proc.stderr.closed)
        self.assertEqual((proc.stdout.close_calls, proc.stderr.close_calls), (0, 0))

    def test_live_child_skips_close_even_if_pumps_report_stopped(self):
        proc = _OwnedOutputProcess(status=None)
        self.assertEqual(_close_output_streams(proc, True), "skipped-child-live")
        self.assertEqual((proc.stdout.close_calls, proc.stderr.close_calls), (0, 0))

    def test_close_failure_still_attempts_both_and_returns_status(self):
        proc = _OwnedOutputProcess(fail_stdout_close=True)
        self.assertEqual(_close_output_streams(proc, True), "close-failed")
        self.assertEqual((proc.stdout.close_calls, proc.stderr.close_calls), (1, 1))
        self.assertFalse(proc.stdout.closed)
        self.assertTrue(proc.stderr.closed)

    def test_protocol_error_is_preserved_and_final_log_records_unstopped_pumps(self):
        proc = _OwnedOutputProcess(status=7)
        runner = PackagedStdinDataWakeup("test_data_wakeup_before_eof")
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            logdir = root / "run"
            with patch(__name__ + ".subprocess.Popen", return_value=proc), \
                    patch(__name__ + ".threading.Thread", _UnstoppedPumpThread), \
                    patch(__name__ + "._data_protocol", side_effect=RuntimeError("primary protocol failure")):
                with self.assertRaisesRegex(RuntimeError, "primary protocol failure"):
                    runner._live_pipe_run(logdir, ["stub"], root, {}, [], time.monotonic())
            self.assertTrue(proc.stdin.closed)
            self.assertFalse(proc.stdout.closed)
            self.assertFalse(proc.stderr.closed)
            self.assertTrue((logdir / "run.command.txt").is_file())
            self.assertTrue((logdir / "run.stdout.bin").is_file())
            self.assertTrue((logdir / "run.stderr.bin").is_file())
            evidence = json.loads((logdir / "run.stdin-protocol.json").read_text())
            self.assertFalse(evidence["pumps_stopped"])
            self.assertEqual(evidence["output_stream_close"], "skipped-pump-active")
            self.assertFalse(evidence["complete"])
            runner.doCleanups()

    def test_live_pipe_runner_closes_streams_after_real_stub_eof(self):
        import jvm_sandbox

        python = Path(sys.executable).resolve()
        self.assertEqual(python, Path("/nix/store/5pfmiyh5lgmrmpw97xvhkrayazl79l2z-python3-3.12.14/bin/python3").resolve())
        stub = (
            "import sys;"
            "sys.stderr.buffer.write(b'RDY\\n');sys.stderr.buffer.flush();"
            "data=sys.stdin.buffer.read(1);"
            "sys.exit(3) if data!=b'x' else None;"
            "sys.stdout.buffer.write(b'wakeup:ok\\n');sys.stdout.buffer.flush()"
        )
        runner = PackagedStdinDataWakeup("test_data_wakeup_before_eof")
        actual_processes = []
        real_popen = subprocess.Popen

        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp).resolve()
            work = root / "work"
            work.mkdir()
            logdir = root / "logs"
            child_argv = [str(python), "-I", "-S", "-c", stub]
            run_env = {"PATH": "/usr/bin:/bin", "LC_ALL": "C", "TMPDIR": str(work)}
            if Path(jvm_sandbox.SANDBOX_EXEC).is_file():
                profile = jvm_sandbox.profile(
                    work, python, jvm_sandbox.native_inputs(python), None,
                    literals=(root,))
                profile_path = root / "stub.sb"
                profile_path.write_text(profile, encoding="utf-8")
                child_argv = [jvm_sandbox.SANDBOX_EXEC, "-f", str(profile_path), *child_argv]

            def bounded_popen(*argv, **kwargs):
                kwargs["preexec_fn"] = lambda: resource.setrlimit(resource.RLIMIT_CPU, (3, 3))
                proc = real_popen(*argv, **kwargs)
                actual_processes.append(proc)
                return proc

            actual_protocol = _data_protocol

            def bounded_protocol(test, proc, out_tap, err_tap, observed, note):
                return actual_protocol(test, proc, out_tap, err_tap, observed, note,
                                       marker_timeout=5, exit_timeout=5)

            with patch(__name__ + ".subprocess.Popen", side_effect=bounded_popen), \
                    patch(__name__ + "._data_protocol", side_effect=bounded_protocol), \
                    patch.object(base.procgroup, "CLEANUP_TIMEOUT", 2):
                output, error = runner._live_pipe_run(
                    logdir, child_argv, root, run_env, [], time.monotonic())

            self.assertEqual(output, base.WAKEUP_OUT)
            self.assertEqual(error, base.RDY_NEEDLE)
            self.assertEqual(len(actual_processes), 1)
            proc = actual_processes[0]
            self.assertEqual(proc.returncode, 0)
            self.assertTrue(proc.stdin.closed)
            self.assertTrue(proc.stdout.closed)
            self.assertTrue(proc.stderr.closed)
            self.assertEqual((logdir / "run.stdout.bin").read_bytes(), base.WAKEUP_OUT)
            self.assertEqual((logdir / "run.stderr.bin").read_bytes(), base.RDY_NEEDLE)
            runner.doCleanups()


if __name__ == "__main__":
    unittest.main()
