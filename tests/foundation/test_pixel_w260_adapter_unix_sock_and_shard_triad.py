#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w260 Unix-socket resident worker + shard sanity.

Two defects fixed in one slice (Speedup 3b):

* Runner (``scripts/run_upstream_runtests.py``): (a) when
  ``ghc_daemon_lifecycle`` itself is unavailable, the old
  ``maybe_start_managed_daemon`` returned the env with every
  daemon-routing key still set, so child compiles dialed a dead
  daemon; (b) there was no persistent ``ResidentSourceWorker``
  fronted by a Unix socket for ``runtests.py`` sweeps, so every
  per-test adapter invocation paid a fresh JVM spawn. The fix
  strips the daemon keys on the lifecycle-unavailable path too
  (copy; caller env untouched), and adds a bounded
  ``ManagedResidentWorker``: one persistent stdio worker JVM
  (``-Xmx4g`` default heap) relayed over
  ``<per-run dir>/resident-worker.sock``, exported to the driver
  through the *existing* ``GHC_JVM_RESIDENT_WORKER`` env value
  (path-like value = socket mode; no new ``GHC_JVM_*`` flag, so
  ``audit_flag_sprawl`` gains no unregistered name), and stopped
  with its state dir removed on every exit path.
* Adapter (``scripts/ghc_testsuite_compiler_adapter.py``):
  ``maybe_run_via_resident_worker`` honors a path-like
  ``GHC_JVM_RESIDENT_WORKER`` value by sending the compile JSONL
  request directly over the live Unix socket. A served verdict
  (including compile failures) is forwarded verbatim -- never
  swallowed; only transport/no-serve failures (unreachable,
  garbage, timeout ``rc 124``) fall back, first to the one-shot
  stdio spawn (which still carries this compile's bindings and
  the ``-Xmx4g`` default), then to the deterministic cold
  compile. Compiles carrying per-compile staged-package env
  never use the persistent socket (its env is spawn-time) and
  take the one-shot route instead.

Triad map (INV-QUAL-007):

* regression: lifecycle-unavailable daemon path strips every
  daemon key; a dead socket falls back to the one-shot worker
  (pre-fix the path value disabled the route entirely); runner
  worker-start failure strips the worker keys and leaks no
  socket/state dir;
* positive (``+``): live socket serves compiles through the
  runner proxy end to end; compile-failure verdicts forward
  verbatim; explicit heap wins; disabled routes never spawn;
  shard slicing stays deterministic alongside the worker env;
* negative (``-``): bad heap, relative/oversized/newline socket
  values, native routes, garbage and ``rc 124`` socket answers
  all refuse or fall back closed with zero adapter stderr.

Stdlib only, no toolchain: JVM seams are tiny stub executables
speaking the worker JSONL protocol; hermetic and fast. No
``git log -S`` anywhere in this triad.
"""
from __future__ import annotations

import importlib.util
import io
import json
import os
import socket
import stat
import sys
import tempfile
import threading
import unittest
from contextlib import redirect_stderr
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lifecycle = _load("ghc_daemon_lifecycle")
adapter = _load("ghc_testsuite_compiler_adapter")
runner = _load("run_upstream_runtests")

_STUB_SHEBANG = "#!%s\n" % sys.executable

#: Fake JDK ``java`` speaking the resident-worker stdio JSONL
#: protocol. ``W260_MODE``: ``serve`` / ``dead`` / ``garbage`` /
#: ``rc124`` / ``fail`` (compile verdict rc=1 with stderr). Spawn
#: argv (JSON lines) append to ``W260_ARGV_LOG`` when set.
STUB_JAVA = _STUB_SHEBANG + """\
import json, os, sys
def main():
    log = os.environ.get("W260_ARGV_LOG", "")
    if log:
        with open(log, "a", encoding="utf-8") as fh:
            fh.write(json.dumps(sys.argv[1:]) + "\\n")
    mode = os.environ.get("W260_MODE", "serve")
    if mode == "dead":
        return 1
    for line in sys.stdin:
        if not line.strip():
            continue
        try:
            req = json.loads(line)
        except Exception:
            sys.stdout.write("this is not json\\n")
            sys.stdout.flush()
            continue
        if isinstance(req, dict) and req.get("op") == "ping":
            out = {"ok": True}
            if "id" in req:
                out["id"] = req["id"]
            sys.stdout.write(json.dumps(out) + "\\n")
            sys.stdout.flush()
            continue
        if mode == "garbage":
            sys.stdout.write("GARBAGE-LINE\\n")
            sys.stdout.flush()
            continue
        rid = req.get("id") if isinstance(req, dict) else None
        if mode == "rc124":
            body = {"id": rid, "rc": 124, "stdout": "", "stderr": "",
                    "elapsed_ms": 1}
        elif mode == "fail":
            body = {"id": rid, "rc": 1, "stdout": "",
                    "stderr": "stub compile error\\n"}
        else:
            body = {"id": rid, "rc": 0, "stdout": "WORKER-OK\\n",
                    "stderr": ""}
        sys.stdout.write(json.dumps(body) + "\\n")
        sys.stdout.flush()
    return 0
if __name__ == "__main__":
    raise SystemExit(main())
"""


def _write_exe(path: Path, text: str) -> str:
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return str(path)


def _fake_jdk(root: Path) -> Path:
    java_home = root / "jdk"
    bindir = java_home / "bin"
    bindir.mkdir(parents=True, exist_ok=True)
    _write_exe(bindir / "java", STUB_JAVA)
    return java_home


def _stub_cp(tmpd: str) -> str:
    cp = Path(tmpd) / "cp" / "worker.jar"
    cp.parent.mkdir(parents=True, exist_ok=True)
    cp.write_bytes(b"stub-classpath-entry")
    return str(cp)


def _installed_target(prefix: Path, java_home: Path) -> object:
    return adapter.InstalledTarget(
        compiler=prefix / "bin" / "hc", prefix=prefix,
        java_home=java_home, ghc_version="9.14",
        compiler_sha256="0" * 64, index_sha256="0" * 64,
        java_version="25.0.0")


def _native_target() -> object:
    return adapter.NativeTarget(
        compiler=Path("/bin/stub"), prefix=Path("/tmp"),
        ghc_version="9.14", compiler_sha256="0" * 64,
        harness_variant="ghc-ng-ncg", backend="ncg",
        platform="aarch64-darwin", os_name="darwin", arch="aarch64",
        wordsize="64", libdir="/nonexistent-libdir")


def _args(target: str, hc: str) -> object:
    args = type("Args", (), {})()
    args.target = target
    args.hc = hc
    return args


class _ModeEnv:
    """Set/restore the stub-driver env keys around one block."""

    def __enter__(self):
        self._old = {k: os.environ.get(k) for k in
                     ("W260_MODE", "W260_ARGV_LOG")}

    def __exit__(self, *exc):
        for key, old in self._old.items():
            if old is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = old
        return False


class _SocketWorkerServer:
    """Test-local Unix-socket JSONL worker (one thread, replies canned)."""

    def __init__(self, sock_path: Path, mode: str = "serve") -> None:
        self._path = str(sock_path)
        self._mode = mode
        self.requests: list[dict] = []
        self._listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self._listener.bind(self._path)
        self._listener.listen(8)
        self._listener.settimeout(0.2)
        self._stopped = threading.Event()
        self._thread = threading.Thread(target=self._serve, daemon=True)
        self._thread.start()

    def _serve(self) -> None:
        while not self._stopped.is_set():
            try:
                conn, _ = self._listener.accept()
            except socket.timeout:
                continue
            except OSError:
                return
            with conn:
                with conn.makefile("rwb") as fh:
                    for raw in fh:
                        if not raw.strip():
                            continue
                        try:
                            req = json.loads(raw)
                        except Exception:
                            fh.write(b"not json\n")
                            fh.flush()
                            continue
                        self.requests.append(req if isinstance(req, dict) else {})
                        if self._mode == "garbage":
                            fh.write(b"GARBAGE-LINE\n")
                        elif self._mode == "rc124":
                            fh.write((json.dumps(
                                {"id": req.get("id"), "rc": 124,
                                 "stdout": "", "stderr": ""}) + "\n").encode())
                        elif self._mode == "fail":
                            fh.write((json.dumps(
                                {"id": req.get("id"), "rc": 1, "stdout": "",
                                 "stderr": "socket compile error\n"})
                                + "\n").encode())
                        else:
                            fh.write((json.dumps(
                                {"id": req.get("id"), "rc": 0,
                                 "stdout": "SOCKET-OK\n", "stderr": ""})
                                + "\n").encode())
                        fh.flush()

    def stop(self) -> None:
        self._stopped.set()
        self._thread.join(timeout=5)
        self._listener.close()
        try:
            os.unlink(self._path)
        except OSError:
            pass


def _socket_clean(sock: str, extra: dict | None = None) -> dict:
    clean = {"PATH": "/bin:/usr/bin",
             adapter.RESIDENT_WORKER_ENV: sock,
             "KEEP": "yes"}
    if extra:
        clean.update(extra)
    return clean


class RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the w260 defects."""

    def test_regression_lifecycle_unavailable_strips_daemon_env(self):
        # Pre-fix: lifecycle ImportError returned the env with
        # GHC_JVM_USE_DAEMON/GHC_JVM_USE_GHCD/socket keys intact, so
        # child compiles dialed a dead daemon. Simulate the missing
        # lifecycle module (None in sys.modules -> ImportError).
        env = {"PATH": "/bin:/usr/bin",
               "GHC_JVM_USE_GHCD": "1",
               "GHC_JVM_USE_DAEMON": "1",
               "GHC_DAEMON_SOCKET": "/tmp/dead-w260.sock",
               "GHC_JVM_DAEMON_SOCKET": "/tmp/dead-w260.sock",
               "KEEP": "yes"}
        before = dict(env)
        saved = sys.modules.get("ghc_daemon_lifecycle")
        sys.modules["ghc_daemon_lifecycle"] = None  # type: ignore[assignment]
        try:
            with redirect_stderr(io.StringIO()):
                daemon, kept = runner.maybe_start_managed_daemon(
                    _args("temurin-jar", "/bin/false"), dict(env))
        finally:
            if saved is None:
                sys.modules.pop("ghc_daemon_lifecycle", None)
            else:
                sys.modules["ghc_daemon_lifecycle"] = saved
        self.assertIsNone(daemon)
        for key in ("GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON",
                    "GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON",
                    "GHC_DAEMON_SOCKET", "GHC_JVM_DAEMON_SOCKET",
                    "GHC_JVM_USE_GHCD"):
            self.assertNotIn(key, kept)
        self.assertEqual(kept["KEEP"], "yes")
        self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")
        self.assertEqual(env, before)

    def test_regression_dead_socket_falls_back_to_one_shot(self):
        # Pre-fix a path-like GHC_JVM_RESIDENT_WORKER value was not
        # a truthy shorthand, so the route stayed disabled and the
        # compile went cold. Post-fix the unreachable socket falls
        # back to the one-shot stdio spawn, which serves it.
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            cp = _stub_cp(tmpd)
            dead_sock = str(Path(tmpd) / "gone.sock")  # never bound
            clean = _socket_clean(
                dead_sock, {adapter.RESIDENT_WORKER_CLASSPATH_ENV: cp})
            with _ModeEnv():
                os.environ["W260_MODE"] = "serve"
                with redirect_stderr(io.StringIO()) as err:
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], dict(clean), target)
            self.assertIsNotNone(routed)
            assert routed is not None
            self.assertEqual(routed, (0, "WORKER-OK\n", ""))
            self.assertEqual(err.getvalue(), "")

    def test_regression_worker_start_failure_strips_and_leaks_nothing(self):
        # Dead stub JVM: runner must warn once, strip the worker
        # keys (cold fallback), keep the heap default, never
        # mutate the caller env, and remove its state dir.
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            cp = _stub_cp(tmpd)
            env = {"PATH": "/bin:/usr/bin", "TMPDIR": tmpd,
                   "JAVA_HOME": str(java_home),
                   adapter.RESIDENT_WORKER_ENV: "1",
                   adapter.RESIDENT_WORKER_CLASSPATH_ENV: cp,
                   "KEEP": "yes"}
            before = dict(env)
            with _ModeEnv():
                os.environ["W260_MODE"] = "dead"
                with redirect_stderr(io.StringIO()):
                    worker, kept = runner.maybe_start_resident_worker(
                        _args("temurin-jar", "/bin/false"), dict(env))
            self.assertIsNone(worker)
            self.assertNotIn(adapter.RESIDENT_WORKER_ENV, kept)
            self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")
            self.assertEqual(kept["KEEP"], "yes")
            self.assertEqual(env, before)
            leftovers = [p.name for p in Path(tmpd).iterdir()
                         if p.name.startswith("ghc-worker-")]
            self.assertEqual(leftovers, [])


class PositiveTest(unittest.TestCase):
    """Valid general and boundary inputs behave cleanly."""

    def test_positive_live_socket_serves_compile(self):
        with tempfile.TemporaryDirectory() as tmpd:
            sock = Path(tmpd) / "resident-worker.sock"
            server = _SocketWorkerServer(sock)
            try:
                target = _installed_target(Path(tmpd), Path("/nonexistent"))
                routed = adapter.maybe_run_via_resident_worker(
                    ["--make", "Foo.hs"], _socket_clean(str(sock)), target)
            finally:
                server.stop()
            self.assertEqual(routed, (0, "SOCKET-OK\n", ""))
            self.assertEqual(len(server.requests), 1)
            self.assertEqual(server.requests[0]["argv"], ["--make", "Foo.hs"])
            self.assertTrue(Path(server.requests[0]["cwd"]).is_absolute())

    def test_positive_socket_compile_failure_forwarded_verbatim(self):
        # A served rc=1 is a compiler verdict, not a transport
        # failure: it must come back verbatim, never fall back cold
        # (which would double-compile and mask the real verdict).
        with tempfile.TemporaryDirectory() as tmpd:
            sock = Path(tmpd) / "resident-worker.sock"
            server = _SocketWorkerServer(sock, mode="fail")
            try:
                target = _installed_target(Path(tmpd), Path("/nonexistent"))
                routed = adapter.maybe_run_via_resident_worker(
                    ["--make", "Foo.hs"], _socket_clean(str(sock)), target)
            finally:
                server.stop()
            self.assertEqual(routed, (1, "", "socket compile error\n"))
            self.assertEqual(len(server.requests), 1)

    def test_positive_runner_worker_end_to_end(self):
        # Runner proxy + persistent stub worker + adapter socket
        # client: one full round trip, then stop() removes the
        # socket and the whole state dir.
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            cp = _stub_cp(tmpd)
            arglog = str(Path(tmpd) / "argv.log")
            env = {"PATH": "/bin:/usr/bin", "TMPDIR": tmpd,
                   "JAVA_HOME": str(java_home),
                   adapter.RESIDENT_WORKER_ENV: "1",
                   adapter.RESIDENT_WORKER_CLASSPATH_ENV: cp}
            with _ModeEnv():
                os.environ["W260_MODE"] = "serve"
                os.environ["W260_ARGV_LOG"] = arglog
                worker, kept = runner.maybe_start_resident_worker(
                    _args("temurin-jar", "/bin/false"), dict(env))
                self.assertIsNotNone(worker)
                assert worker is not None
                try:
                    sock = kept[adapter.RESIDENT_WORKER_ENV]
                    self.assertTrue(Path(sock).is_absolute())
                    self.assertTrue(sock.endswith(".sock"))
                    self.assertTrue(Path(sock).exists())
                    self.assertEqual(
                        kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")
                    target = _installed_target(Path(tmpd), java_home)
                    clean = _socket_clean(sock)
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], clean, target)
                    self.assertEqual(routed, (0, "WORKER-OK\n", ""))
                finally:
                    worker.stop()
                self.assertFalse(Path(sock).exists())
            leftovers = [p.name for p in Path(tmpd).iterdir()
                         if p.name.startswith("ghc-worker-")]
            self.assertEqual(leftovers, [])
            spawned = json.loads(
                Path(arglog).read_text(encoding="utf-8").strip())
            self.assertEqual(spawned[0], "-Xmx4g")
            self.assertIn(adapter.RESIDENT_WORKER_MAIN, spawned)

    def test_positive_disabled_worker_never_starts(self):
        env = {"PATH": "/x", "GHC_JVM_RUNNER_HEAP": "-Xmx1g"}
        worker, kept = runner.maybe_start_resident_worker(
            _args("temurin-jar", "/bin/false"), dict(env))
        self.assertIsNone(worker)
        self.assertEqual(kept, env)  # explicit heap never overwritten
        # Non-jar targets never manage a worker either.
        worker, kept = runner.maybe_start_resident_worker(
            _args("ghc-ng-ncg", "/bin/false"),
            {"PATH": "/x", adapter.RESIDENT_WORKER_ENV: "1"})
        self.assertIsNone(worker)
        self.assertEqual(kept[adapter.RESIDENT_WORKER_ENV], "1")

    def test_positive_shard_slicing_alongside_worker_env(self):
        # Shard determinism is untouched by the worker wiring:
        # sorted round-robin slices partition the selection.
        names = ["C.t", "A.t", "B.t", "D.t"]
        self.assertEqual(runner.apply_shard(names, "1/2"), ["A.t", "C.t"])
        self.assertEqual(runner.apply_shard(names, "2/2"), ["B.t", "D.t"])
        args = _args("temurin-jar", "/bin/false")
        args.only = names  # type: ignore[attr-defined]
        args.shard = "2/2"  # type: ignore[attr-defined]
        self.assertEqual(runner.resolve_shard_selection(args),
                         ["B.t", "D.t"])

    def test_positive_runner_pinned_live_socket_adopted(self):
        # Operator-pinned socket already serving: probe-only mode
        # adopts it (no spawn, no ownership) and keeps the pin.
        with tempfile.TemporaryDirectory() as tmpd:
            sock = Path(tmpd) / "pinned.sock"
            server = _SocketWorkerServer(sock)
            try:
                env = {"PATH": "/bin:/usr/bin", "TMPDIR": tmpd,
                       adapter.RESIDENT_WORKER_ENV: str(sock)}
                worker, kept = runner.maybe_start_resident_worker(
                    _args("temurin-jar", "/bin/false"), dict(env))
            finally:
                server.stop()
            self.assertIsNone(worker)
            self.assertEqual(kept[adapter.RESIDENT_WORKER_ENV], str(sock))
            self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")

    def test_positive_no_new_env_flag_name(self):
        # The socket path travels through the EXISTING registered
        # GHC_JVM_RESIDENT_WORKER value; no new GHC_JVM_* env name
        # may appear in either owned script (audit_flag_sprawl
        # would inventory it as unregistered sprawl).
        banned = "GHC_JVM_RESIDENT_WORKER" + "_SOCK"
        for fname in ("ghc_testsuite_compiler_adapter.py",
                      "run_upstream_runtests.py"):
            text = (SCRIPTS / fname).read_text(encoding="utf-8")
            self.assertNotIn(banned, text, fname)


class NegativeTest(unittest.TestCase):
    """Misconfiguration and transport errors refuse/fall back closed."""

    def test_negative_dead_socket_no_classpath_falls_back_cold_quietly(self):
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path(tmpd), Path("/nonexistent"))
            log = str(Path(tmpd) / "diag.log")
            clean = _socket_clean(
                str(Path(tmpd) / "gone.sock"),
                {"GHC_TESTSUITE_ADAPTER_DIAG_LOG": log})
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_run_via_resident_worker(
                    ["--make", "Foo.hs"], clean, target)
            self.assertIsNone(routed)
            self.assertEqual(err.getvalue(), "")
            self.assertIn("resident worker socket",
                          Path(log).read_text(encoding="utf-8"))

    def test_negative_garbage_socket_answer_falls_back(self):
        with tempfile.TemporaryDirectory() as tmpd:
            sock = Path(tmpd) / "resident-worker.sock"
            server = _SocketWorkerServer(sock, mode="garbage")
            try:
                target = _installed_target(Path(tmpd), Path("/nonexistent"))
                with redirect_stderr(io.StringIO()) as err:
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], _socket_clean(str(sock)),
                        target)
            finally:
                server.stop()
            self.assertIsNone(routed)
            self.assertEqual(err.getvalue(), "")

    def test_negative_rc124_socket_answer_falls_back_not_forwarded(self):
        with tempfile.TemporaryDirectory() as tmpd:
            sock = Path(tmpd) / "resident-worker.sock"
            server = _SocketWorkerServer(sock, mode="rc124")
            try:
                target = _installed_target(Path(tmpd), Path("/nonexistent"))
                routed = adapter.maybe_run_via_resident_worker(
                    ["--make", "Foo.hs"], _socket_clean(str(sock)), target)
            finally:
                server.stop()
            self.assertIsNone(routed)

    def test_negative_malformed_socket_values_refused(self):
        target = _installed_target(Path("/tmp"), Path("/tmp"))
        for bad in ("/tmp/a\nb.sock", "/tmp/a\rb.sock", "/tmp/a\0b.sock",
                    "/" + "s" * 120 + ".sock"):
            with self.subTest(sock=bad):
                with self.assertRaises(adapter.AdapterError):
                    adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], _socket_clean(bad), target)

    def test_negative_native_route_socket_refused(self):
        with tempfile.TemporaryDirectory() as tmpd:
            sock = str(Path(tmpd) / "resident-worker.sock")
            with self.assertRaises(adapter.AdapterError):
                adapter.maybe_run_via_resident_worker(
                    ["--make", "Foo.hs"], _socket_clean(sock),
                    _native_target())

    def test_negative_staged_compile_skips_socket(self):
        # Per-compile staged-package env is spawn-time state for a
        # persistent worker: the socket must NOT receive the
        # request; the one-shot spawn (carrying the env) serves it.
        with tempfile.TemporaryDirectory() as tmpd:
            sock = Path(tmpd) / "resident-worker.sock"
            server = _SocketWorkerServer(sock)
            java_home = _fake_jdk(Path(tmpd))
            try:
                target = _installed_target(Path(tmpd), java_home)
                clean = _socket_clean(
                    str(sock),
                    {adapter.RESIDENT_WORKER_CLASSPATH_ENV: _stub_cp(tmpd),
                     adapter.pkg_compat.STAGED_PACKAGES_ENV: "stm"})
                with _ModeEnv():
                    os.environ["W260_MODE"] = "serve"
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], clean, target)
            finally:
                server.stop()
            self.assertEqual(server.requests, [])
            self.assertEqual(routed, (0, "WORKER-OK\n", ""))

    def test_negative_runner_bad_heap_strips_worker(self):
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            env = {"PATH": "/bin:/usr/bin", "TMPDIR": tmpd,
                   "JAVA_HOME": str(java_home),
                   adapter.RESIDENT_WORKER_ENV: "1",
                   adapter.RESIDENT_WORKER_CLASSPATH_ENV: _stub_cp(tmpd),
                   "GHC_JVM_RUNNER_HEAP": "bogus"}
            with redirect_stderr(io.StringIO()):
                worker, kept = runner.maybe_start_resident_worker(
                    _args("temurin-jar", "/bin/false"), dict(env))
            self.assertIsNone(worker)
            self.assertNotIn(adapter.RESIDENT_WORKER_ENV, kept)
            self.assertEqual(kept["GHC_JVM_RUNNER_HEAP"], "bogus")

    def test_negative_runner_pinned_dead_socket_stripped(self):
        # Operator-pinned (path-like) socket with nothing live:
        # probe-only mode must not spawn a replacement; it strips
        # the pin so children never dial a dead socket.
        with tempfile.TemporaryDirectory() as tmpd:
            env = {"PATH": "/bin:/usr/bin", "TMPDIR": tmpd,
                   adapter.RESIDENT_WORKER_ENV:
                       str(Path(tmpd) / "pinned.sock")}
            with redirect_stderr(io.StringIO()):
                worker, kept = runner.maybe_start_resident_worker(
                    _args("temurin-jar", "/bin/false"), dict(env))
            self.assertIsNone(worker)
            self.assertNotIn(adapter.RESIDENT_WORKER_ENV, kept)
            self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")


if __name__ == "__main__":
    unittest.main()
