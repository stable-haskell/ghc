# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Additive parked DATA wakeup regression; original EOF-after-feed test unchanged.

The existing frozen Main.hs observes threadStatus# == BlockedOnRead before
RDY and waits on fd0 without consuming data. This stronger host protocol keeps
stdin OPEN after writing x, until exact wakeup:ok LF AND successful process
completion. Only then may cleanup close the pipe. This proves return before
EOF, not byte consumption. The historical 1916911e JAR does not qualify this
new assertion. Actual fresh native/installed CLI/copied-JAR execution is UNRUN.

Reuse the original fresh native-FIRST/nonthreaded GHC-O1, installed native CLI,
recorded JDK, copied plain JAR, clean environment, sandbox and owned cleanup
setup verbatim. The trusted controller requires the existing outer heavy lease
and complete-tree caps; profile existence does not admit execution. No worker,
source, golden, normalizer, RTS, compiler or protected-test mutation.

After qualification admission, select exactly:
  GHC_JVM_WAKEUP_COMPILER=native GHC_JVM_WAKEUP_INSTALL_HOME=<qualified-prefix>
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
import subprocess
import sys
import threading
import time
import unittest
from pathlib import Path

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


class PackagedStdinDataWakeup(unittest.TestCase):
    maxDiff = 4096

    def test_data_wakeup_before_eof(self):
        if base.COMPILER_MODE != "native":
            self.skipTest("NOT ACCEPTANCE: explicit GHC_JVM_WAKEUP_COMPILER=native required")
        # Unbound invocation reuses setup verbatim, without inheriting/discovering
        # the weaker test or replacing its globals, fixtures or expected bytes.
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
                try:
                    if observed.get("data_and_exit_before_eof") and observed.get("input_cleanup_completed"):
                        _verify_drained(self, proc, out_tap, err_tap, observed["pumps_stopped"])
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


if __name__ == "__main__":
    unittest.main()
