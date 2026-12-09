#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: persistent Unix-socket ResidentSourceWorker (w260/3a).

Speedup 3a — one daemon JVM serves many concurrent JSONL compile
requests over a Unix-domain socket instead of one stdio JVM per
thread (``ResidentSourceWorker --socket <path>`` +
``SocketWarmClient``/``SocketWarmDaemon`` in
``scripts/testsuite_warm_worker.py``), so Pixel campaigns stop paying
per-thread cold starts.

Triad map:

* regression: the real Java ``--socket`` server round-trips the exact
  cold ``(rc, stdout, stderr)`` verdicts for ``--help``/``--version``/
  unknown-option over the Python client, on one daemon pid, across
  concurrent connections and reconnects; SIGTERM unlinks the socket;
* positive (+): ``socket_worker_argv`` defaults to ``-Xmx4g`` with the
  ``--socket`` main/argv shape; ping, sequential batch, and EOF of one
  connection leave the daemon serving;
* negative (-): malformed/bad-shape/unknown-op lines answer ``rc 2``
  with the daemon alive; a 1 ms first-compile bound answers ``rc 124``
  and the worker halts; a silent fake server makes the client fail
  closed on timeout inside its bound; dead socket paths, relative
  socket paths, a pre-existing regular file at the socket path, and
  heap-flag injection are all refused without a hang.

The real-Java legs compile the current ``ResidentSourceWorker.java``
with ``cached_javac`` against the ``compiler-build-fast`` output and
skip (loudly) when no JDK or no built classpath is present. No slow
history scans are used.
"""
from __future__ import annotations

import importlib.util
import json
import os
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from tests.foundation import _jvm_test_cache as jtc  # noqa: E402


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


warm = _load("testsuite_warm_worker")

WORKER_JAVA = (REPO / "jvm/compiler/src/ghcjvm/compiler/driver"
               / "ResidentSourceWorker.java")
BUILD = REPO / ".build" / "jvm"
MAIN = "ghcjvm.compiler.driver.ResidentSourceWorker"


def _java_bin() -> str:
    home = os.environ.get("JAVA_HOME", "").strip()
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(str(cand), os.X_OK):
            return str(cand)
    found = shutil.which("java")
    if not found:
        raise unittest.SkipTest("no java on PATH or JAVA_HOME")
    return found


def _classpath() -> str:
    parts = [BUILD / "compiler", BUILD / "rts", BUILD / "validator"]
    for part in parts:
        if not part.is_dir():
            raise unittest.SkipTest(
                f"built classpath missing ({part}); run "
                "make compiler-build-fast compiler-test-build-fast first")
    compiled = jtc.cached_javac(
        [WORKER_JAVA], classpath=[str(p) for p in parts])
    return os.pathsep.join([str(compiled)] + [str(p) for p in parts])


def _tmpdir() -> str:
    # Short prefix: AF_UNIX sun_path is ~104 bytes on macOS.
    return tempfile.mkdtemp(prefix="w260-", dir="/tmp")


class _RealDaemonMixin:
    def _start(self, tmp: str):
        sock = str(Path(tmp) / "w.sock")
        daemon = warm.start_socket_worker(
            sock, java=_java_bin(), classpath=_classpath(),
            heap="-Xmx512m", startup_timeout_s=120.0)
        self.addCleanup(daemon.stop)
        return daemon


class SocketArgvPositiveTest(unittest.TestCase):
    """+ : spawn shape defaults and validation (no JVM needed)."""

    def test_argv_defaults_xmx4g_and_socket_flag(self):
        argv = warm.socket_worker_argv("java", "cp", "/tmp/w.sock")
        self.assertEqual(
            argv,
            ["java", "-Xmx4g", "-cp", "cp", warm.RESIDENT_WORKER_MAIN,
             "--socket", "/tmp/w.sock"])

    def test_heap_injection_flag_and_missing_parts_refused(self):
        for bad_heap in ("-Xmx4g; rm -rf /", "4g", "-Xmx4g extra", ""):
            with self.assertRaises(ValueError, msg=bad_heap):
                warm.socket_worker_argv("java", "cp", "/tmp/w.sock",
                                        heap=bad_heap)
        with self.assertRaises(ValueError):
            warm.socket_worker_argv("java", None, "/tmp/w.sock")
        with self.assertRaises(ValueError):
            warm.socket_worker_argv("java", "cp", None)
        with self.assertRaises(ValueError):
            warm.SocketWarmClient("")
        with self.assertRaises(ValueError):
            warm.SocketWarmClient("/tmp/w.sock", connect_timeout_s=0)

    def test_sources_pin_unix_socket_server_and_client(self):
        java_src = WORKER_JAVA.read_text(encoding="utf-8")
        self.assertIn("StandardProtocolFamily.UNIX", java_src)
        self.assertIn("UnixDomainSocketAddress.of", java_src)
        self.assertIn('"--socket"', java_src)
        py_src = (SCRIPTS / "testsuite_warm_worker.py").read_text(
            encoding="utf-8")
        self.assertIn("class SocketWarmClient", py_src)
        self.assertIn("class SocketWarmDaemon", py_src)
        self.assertIn("AF_UNIX", py_src)
        self.assertEqual(jtc.find_banned_git_log_s([Path(__file__)]), [])


class SocketRefusalNegativeTest(unittest.TestCase):
    """- : bad paths and dead sockets fail closed, quickly."""

    def test_relative_daemon_path_refused(self):
        with self.assertRaises(ValueError):
            warm.SocketWarmDaemon("relative.sock", classpath="cp")
        with self.assertRaises(ValueError):
            warm.SocketWarmDaemon("", classpath="cp")

    def test_regular_file_at_socket_path_refused_untouched(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        victim = Path(tmp) / "w.sock"
        victim.write_text("do not touch\n", encoding="utf-8")
        daemon = warm.SocketWarmDaemon(
            str(victim), java=_java_bin(), classpath="unused",
            worker_argv=[_java_bin(), "-cp", "unused", MAIN,
                         "--socket", str(victim)])
        with self.assertRaises(warm.WarmWorkerError):
            daemon.start()
        self.assertEqual(victim.read_text(encoding="utf-8"), "do not touch\n")

    def test_dead_socket_compile_fails_closed_bounded(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        client = warm.SocketWarmClient(str(Path(tmp) / "absent.sock"),
                                       connect_timeout_s=2.0)
        started = time.monotonic()
        rc, out, err = client.compile(["--help"], tmp, 5000)
        elapsed = time.monotonic() - started
        self.assertIsNone(rc)
        self.assertEqual(out, "")
        self.assertIn("socket warm worker failed", err)
        self.assertLess(elapsed, 20.0)

    def test_request_validation_refused_locally(self):
        client = warm.SocketWarmClient("/tmp/w260-unused.sock")
        with self.assertRaises(ValueError):
            client.request({"op": "ping"}, wait_s=0)
        with self.assertRaises(ValueError):
            client.compile(["--help"], "/tmp", timeout_ms=0)

    def test_java_relative_socket_exits_2(self):
        proc = subprocess.run(
            [_java_bin(), "-cp", _classpath(), MAIN,
             "--socket", "relative.sock"],
            capture_output=True, text=True, timeout=60, cwd="/tmp")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("--socket", proc.stderr)


class SocketTimeoutNegativeTest(unittest.TestCase):
    """- : a silent server trips the client's bounded timeout."""

    def test_silent_fake_server_timeout_fail_closed(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        path = str(Path(tmp) / "silent.sock")
        listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        listener.bind(path)
        listener.listen(4)
        listener.settimeout(0.2)
        stop = threading.Event()

        def serve():
            while not stop.is_set():
                try:
                    conn, _ = listener.accept()
                except socket.timeout:
                    continue
                except OSError:
                    return
                with conn:
                    try:
                        conn.recv(65536)
                        time.sleep(3.0)  # never answers within bound
                        conn.sendall(b'{"ok":true}\n')
                    except OSError:
                        pass

        thread = threading.Thread(target=serve, daemon=True)
        thread.start()
        try:
            client = warm.SocketWarmClient(path, connect_timeout_s=2.0)
            started = time.monotonic()
            with self.assertRaises(warm.SocketWarmTimeout):
                client.request({"op": "ping"}, wait_s=0.3)
            self.assertLess(time.monotonic() - started, 2.0)
        finally:
            stop.set()
            listener.close()
            thread.join(timeout=10)


class RealSocketWorkerRegressionTest(_RealDaemonMixin, unittest.TestCase):
    """Regression/+/- over the real Java --socket daemon."""

    def test_roundtrip_verdicts_on_one_persistent_daemon(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        daemon = self._start(tmp)
        pid = daemon.proc.pid  # type: ignore[union-attr]
        cwd = str(Path(tmp).resolve())
        client = daemon.client()
        self.assertTrue(client.ping()["ok"])

        rc, out, _err = client.compile(["--help"], cwd, 60000)
        self.assertEqual(rc, 0)
        self.assertTrue(out.strip())

        rc, _out, err = client.compile(["--version"], cwd, 60000)
        self.assertEqual(rc, 0, err)

        rc, _out, err = client.compile(
            ["--bogus-w260-flag"], cwd, 60000)
        self.assertEqual(rc, 2)
        self.assertTrue(err.strip())

        # Same single daemon JVM served every request above.
        self.assertTrue(daemon.alive())
        self.assertEqual(daemon.proc.pid, pid)  # type: ignore[union-attr]

        daemon.stop()
        self.assertFalse(Path(daemon.socket_path).exists())
        self.assertFalse(daemon.alive())

    def test_concurrent_clients_and_reconnect_after_eof(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        daemon = self._start(tmp)
        cwd = str(Path(tmp).resolve())
        results: list[tuple] = [None, None]  # type: ignore[list-item]

        def run(slot, argv):
            client = warm.SocketWarmClient(daemon.socket_path)
            try:
                results[slot] = client.compile(argv, cwd, 60000)
            finally:
                client.close()  # EOF on this connection only

        threads = [threading.Thread(target=run, args=(0, ["--version"])),
                   threading.Thread(target=run, args=(1, ["--help"]))]
        for t in threads:
            t.start()
        for t in threads:
            t.join(timeout=120)
            self.assertFalse(t.is_alive(), "concurrent client hung")
        self.assertEqual(results[0][0], 0, results[0])
        self.assertEqual(results[1][0], 0, results[1])

        # Daemon survived both disconnects; a fresh client is served.
        fresh = warm.SocketWarmClient(daemon.socket_path)
        self.addCleanup(fresh.close)
        self.assertTrue(fresh.ping()["ok"])
        self.assertTrue(daemon.alive())

    def test_malformed_lines_rc2_and_daemon_stays_alive(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        daemon = self._start(tmp)
        raw = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        raw.settimeout(10.0)
        raw.connect(daemon.socket_path)
        self.addCleanup(raw.close)
        stream = raw.makefile("r", encoding="utf-8")

        def exchange(line: str) -> dict:
            raw.sendall((line + "\n").encode("utf-8"))
            return json.loads(stream.readline())

        refused = exchange("this is not json{{{")
        self.assertEqual(refused["rc"], 2)
        self.assertIn("malformed", refused["stderr"])

        refused = exchange(json.dumps(
            {"id": 9, "argv": "not-a-list", "cwd": "/tmp"}))
        self.assertEqual(refused["rc"], 2)
        self.assertEqual(refused["id"], 9)

        refused = exchange(json.dumps({"op": "explode", "id": 3}))
        self.assertEqual(refused["rc"], 2)
        self.assertIn("unknown op", refused["stderr"])

        self.assertTrue(daemon.client().ping()["ok"])
        self.assertTrue(daemon.alive())

    def test_first_compile_timeout_rc124_halts_worker(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        daemon = self._start(tmp)
        proc = daemon.proc
        cwd = str(Path(tmp).resolve())
        rc, _out, err = daemon.client().compile(
            ["--help"], cwd, timeout_ms=1)
        self.assertEqual(rc, 124)
        self.assertIn("timed out", err)
        assert proc is not None
        self.assertEqual(proc.wait(timeout=30), 124)

    def test_sigterm_unlinks_socket(self):
        tmp = _tmpdir()
        self.addCleanup(shutil.rmtree, tmp, True)
        daemon = self._start(tmp)
        proc = daemon.proc
        assert proc is not None
        self.assertTrue(Path(daemon.socket_path).exists())
        proc.send_signal(signal.SIGTERM)
        proc.wait(timeout=30)
        deadline = time.monotonic() + 10.0
        while Path(daemon.socket_path).exists() \
                and time.monotonic() < deadline:
            time.sleep(0.05)
        self.assertFalse(Path(daemon.socket_path).exists())


if __name__ == "__main__":
    unittest.main()
