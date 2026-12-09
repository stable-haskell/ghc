#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w254 resident-pool env hygiene + warm-worker wiring.

Strategic Pivot Item 2(a): two defects fixed in one slice.

* Runner (``scripts/run_upstream_runtests.py``): when the managed
  resident daemon was disabled, inapplicable, or failed to start
  (``DaemonUnavailable``, ``(OSError, ValueError)``), the old
  ``maybe_start_managed_daemon`` returned ``(None, env)`` with the
  daemon env (``GHC_USE_DAEMON``/``GHC_JVM_USE_DAEMON``,
  ``GHC_DAEMON_SOCKET``/``GHC_JVM_DAEMON_SOCKET``, pixel
  ``GHC_JVM_USE_GHCD``) still set, so every child compile dialed a
  dead daemon. The fix strips every daemon-routing key on the
  requested-but-unavailable paths (a copy; the caller env is never
  mutated) while every return carries the shared ``-Xmx4g``
  runner-JVM heap default.
* Adapter (``scripts/ghc_testsuite_compiler_adapter.py``): the
  ``ResidentSourceWorker`` warm pool is wired behind an explicit
  opt-in with safe idle cleanup (pool closed in ``finally``; no
  orphan JVM), quiet cold fallback on any worker-side error, and
  ``-Xmx4g`` on the worker spawn so large compiles stay bounded.

Env contract (toggles and defaults, all documented at the seams):

* ``GHC_JVM_RESIDENT_WORKER``: opt-in, default OFF (unset or any
  non-truthy value keeps the byte-identical cold subprocess path).
  Truthy spellings mirror ``ghc_daemon_lifecycle`` (``1``/``true``/
  ``yes``/``on``, trimmed, case-insensitive).
* ``GHC_JVM_WORKER_CLASSPATH``: required when the route is enabled;
  ``os.pathsep``-separated absolute entries, each existing, else the
  route refuses fail-closed before any compile.
* ``GHC_JVM_RUNNER_HEAP``: worker/heap flag, default ``-Xmx4g``;
  an explicit value must be a plain ``-Xmx`` flag or the route
  refuses fail-closed.

Triad map (INV-QUAL-007):

* regression: daemon failure/bypass strips every daemon key (the
  pixel ``GHC_JVM_USE_GHCD``-only opt-in included) while the heap
  default survives and the caller env is untouched; an unreachable
  worker falls back cold silently; the worker spawn carries
  ``-Xmx4g`` by default;
* positive (``+``): healthy worker serves ``(rc, stdout, stderr)``
  through the shared normalization; explicit heap wins; disabled
  route never spawns; runner bypass/success keeps heap
  deterministically;
* negative (``-``): bad heap/classpath, non-jar route, invalid
  socket, garbage/timeout worker responses all refuse or fall back
  without a hang and without touching goldens.

Stdlib only, no toolchain: daemon and JVM seams are exercised with
tiny stub executables; hermetic and fast.
"""
from __future__ import annotations

import importlib.util
import io
import json
import os
import stat
import sys
import tempfile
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
warm = _load("testsuite_warm_worker")
adapter = _load("ghc_testsuite_compiler_adapter")
runner = _load("run_upstream_runtests")

_STUB_SHEBANG = "#!%s\n" % sys.executable

#: Fake JDK ``java`` speaking the worker JSONL protocol. Behavior is
#: driven by ``W254_MODE``: ``serve`` answers ping/compile cleanly and
#: logs its spawn argv (JSON, one line) to ``W254_ARGV_LOG``;
#: ``dead`` exits at once (spawn-ping failure); ``garbage`` answers
#: non-JSON (wire corruption); ``rc124`` serves the bound-expiry
#: verdict the real worker emits on its own timeout.
STUB_JAVA = _STUB_SHEBANG + """\
import json, os, sys
def main():
    log = os.environ.get("W254_ARGV_LOG", "")
    if log:
        with open(log, "a", encoding="utf-8") as fh:
            fh.write(json.dumps(sys.argv[1:]) + "\\n")
    mode = os.environ.get("W254_MODE", "serve")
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
            sys.stdout.write(json.dumps(
                {"id": rid, "rc": 124, "stdout": "", "stderr": "",
                 "elapsed_ms": 1}) + "\\n")
        else:
            sys.stdout.write(json.dumps(
                {"id": rid, "rc": 0, "stdout": "WORKER-OK\\n",
                 "stderr": ""}) + "\\n")
        sys.stdout.flush()
    return 0
if __name__ == "__main__":
    raise SystemExit(main())
"""

#: Minimal stub compiler backing the runner success-path test: serves
#: ``--daemon-serve``/``--daemon-status``/``--daemon-stop`` over a
#: pid-file socket like the boot-speedup stub.
STUB_DAEMON_COMPILER = _STUB_SHEBANG + """\
import os, signal, sys, time
def main():
    args = sys.argv[1:]
    sock = args[args.index("--socket") + 1] if "--socket" in args else None
    if sock is None:
        # Like the real binary, fall back to the env-resolved socket.
        sock = os.environ.get("GHC_DAEMON_SOCKET") or os.environ.get(
            "GHC_JVM_DAEMON_SOCKET")
    if "--daemon-serve" in args:
        with open(sock, "w") as fh:
            fh.write(str(os.getpid()))
        signal.signal(signal.SIGTERM, lambda *a: sys.exit(0))
        while True:
            time.sleep(1)
    elif "--daemon-status" in args:
        try:
            with open(sock) as fh:
                os.kill(int(fh.read().strip()), 0)
        except Exception:
            return 1
        return 0
    elif "--daemon-stop" in args:
        try:
            with open(sock) as fh:
                os.kill(int(fh.read().strip()), signal.SIGTERM)
        except Exception:
            pass
        try:
            os.unlink(sock)
        except OSError:
            pass
        return 0
    return 2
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


def _worker_clean(tmpd: str, extra: dict | None = None) -> dict:
    cp = str(Path(tmpd) / "cp" / "worker.jar")
    Path(cp).parent.mkdir(parents=True, exist_ok=True)
    Path(cp).write_bytes(b"stub-classpath-entry")
    clean = {"PATH": "/bin:/usr/bin",
             "GHC_JVM_RESIDENT_WORKER": "1",
             "GHC_JVM_WORKER_CLASSPATH": cp,
             "KEEP": "yes"}
    if extra:
        clean.update(extra)
    return clean


def _args(target: str, hc: str) -> object:
    args = type("Args", (), {})()
    args.target = target
    args.hc = hc
    return args


class _ErrBytes:
    """Capture shim for the ``sys.stderr.buffer``/``sys.stdout.buffer`` writers."""

    def __init__(self) -> None:
        self.buffer = io.BytesIO()

    def write(self, _text: str) -> int:
        return 0

    def flush(self) -> None:
        pass


class RegressionTest(unittest.TestCase):
    """Failing-first reproducers for the w254 defects."""

    def test_regression_daemon_failure_strips_env(self):
        # The pre-fix runner returned the env untouched on daemon
        # failure, so child compiles kept dialing a dead daemon. The
        # fix strips every daemon-routing key (pixel GHCD opt-in
        # included) while the -Xmx4g heap default survives and the
        # caller env is never mutated.
        with tempfile.TemporaryDirectory() as tmpd:
            env = {"PATH": "/bin:/usr/bin",
                   "GHC_JVM_USE_GHCD": "1",
                   "GHC_JVM_USE_DAEMON": "1",
                   "GHC_DAEMON_SOCKET": str(Path(tmpd) / "dead.sock"),
                   "GHC_JVM_DAEMON_SOCKET": str(Path(tmpd) / "dead.sock"),
                   "KEEP": "yes"}
            before = dict(env)
            with redirect_stderr(io.StringIO()):
                daemon, kept = runner.maybe_start_managed_daemon(
                    _args("temurin-jar", "/bin/false"), dict(env))
            self.assertIsNone(daemon)
            for key in ("GHC_USE_DAEMON", "GHC_JVM_USE_DAEMON",
                        "GHC_NO_DAEMON", "GHC_JVM_NO_DAEMON",
                        "GHC_DAEMON_SOCKET", "GHC_JVM_DAEMON_SOCKET",
                        "GHC_JVM_USE_GHCD"):
                self.assertNotIn(key, kept)
            self.assertEqual(kept["KEEP"], "yes")
            self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")
            self.assertEqual(env, before)

    def test_regression_ghcd_only_opt_in_counts_as_requested(self):
        # Pixel flow sets only GHC_JVM_USE_GHCD (no lifecycle keys):
        # the old runner treated that as disabled and left the dead
        # socket keys in place. The fix treats it as requested and
        # strips on failure.
        with tempfile.TemporaryDirectory() as tmpd:
            env = {"GHC_JVM_USE_GHCD": "1",
                   "GHC_DAEMON_SOCKET": str(Path(tmpd) / "dead.sock")}
            with redirect_stderr(io.StringIO()):
                daemon, kept = runner.maybe_start_managed_daemon(
                    _args("temurin-jar", "/bin/false"), dict(env))
            self.assertIsNone(daemon)
            self.assertNotIn("GHC_JVM_USE_GHCD", kept)
            self.assertNotIn("GHC_DAEMON_SOCKET", kept)

    def test_regression_dead_worker_falls_back_cold_silently(self):
        # Without the wiring an enabled-but-dead worker either raised
        # or spawned an unbounded JVM; the fix falls back to the cold
        # compile with zero stderr bytes (upstream compares adapter
        # stderr against goldens) and an off-stream diag record.
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            log = str(Path(tmpd) / "diag.log")
            clean = _worker_clean(
                tmpd, {"GHC_TESTSUITE_ADAPTER_DIAG_LOG": log})
            old_mode = os.environ.get("W254_MODE")
            os.environ["W254_MODE"] = "dead"
            try:
                with redirect_stderr(io.StringIO()) as err:
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], dict(clean), target)
            finally:
                if old_mode is None:
                    os.environ.pop("W254_MODE", None)
                else:
                    os.environ["W254_MODE"] = old_mode
            self.assertIsNone(routed)
            self.assertEqual(err.getvalue(), "")
            body = Path(log).read_text(encoding="utf-8")
            self.assertIn("falling back to the cold compile", body)

    def test_regression_worker_spawn_carries_xmx4g(self):
        # Large compiles OOM on the JVM default heap; the spawn must
        # carry -Xmx4g unless the operator pins another value.
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            argv = adapter.resident_worker_argv(_worker_clean(tmpd), target)
            self.assertEqual(argv[0], str(java_home / "bin/java"))
            self.assertEqual(argv[1], "-Xmx4g")
            self.assertIn("-cp", argv)
            self.assertEqual(argv[-1], adapter.RESIDENT_WORKER_MAIN)


class PositiveTest(unittest.TestCase):
    """Valid general and boundary inputs behave cleanly."""

    def _serve(self, tmpd: str, clean: dict, argv: list[str]):
        java_home = _fake_jdk(Path(tmpd))
        target = _installed_target(Path(tmpd), java_home)
        arglog = str(Path(tmpd) / "argv.log")
        os.environ["W254_ARGV_LOG"] = arglog
        os.environ["W254_MODE"] = "serve"
        try:
            result = adapter.maybe_run_via_resident_worker(
                argv, dict(clean), target)
        finally:
            os.environ.pop("W254_ARGV_LOG", None)
            os.environ.pop("W254_MODE", None)
        return target, result, arglog

    def test_positive_healthy_worker_serves_compile(self):
        with tempfile.TemporaryDirectory() as tmpd:
            clean = _worker_clean(tmpd)
            target, result, arglog = self._serve(
                tmpd, clean, ["--make", "Foo.hs"])
            self.assertIsNotNone(result)
            assert result is not None
            rc, out, err = result
            self.assertEqual(rc, 0)
            self.assertEqual(out, "WORKER-OK\n")
            self.assertEqual(err, "")
            # The spawn carried the bounded heap and the main class
            # (the log holds sys.argv[1:], so the heap flag is first).
            logged = Path(arglog).read_text(encoding="utf-8").strip()
            spawned = json.loads(logged)
            self.assertEqual(spawned[0], "-Xmx4g")
            self.assertIn(adapter.RESIDENT_WORKER_MAIN, spawned)
            # Forwarding preserves the verdict and normalizes output.
            shim_out, shim_err = _ErrBytes(), _ErrBytes()
            old_out, old_err = sys.stdout, sys.stderr
            sys.stdout, sys.stderr = shim_out, shim_err  # type: ignore[assignment]
            try:
                forwarded_rc = adapter.forward_worker_result(
                    result, ["--make", "Foo.hs"])
            finally:
                sys.stdout, sys.stderr = old_out, old_err
            self.assertEqual(forwarded_rc, 0)
            self.assertEqual(shim_out.buffer.getvalue(), b"WORKER-OK\n")
            self.assertEqual(shim_err.buffer.getvalue(), b"")

    def test_positive_worker_output_normalized_like_cold(self):
        # Whatever route serves, goldens compare byte-identical: make
        # progress lines are stripped when quiet, kept when verbose.
        shim_out, shim_err = _ErrBytes(), _ErrBytes()
        old_out, old_err = sys.stdout, sys.stderr
        sys.stdout, sys.stderr = shim_out, shim_err  # type: ignore[assignment]
        try:
            rc = adapter.forward_worker_result(
                (0, "[1 of 2] Compiling Foo ( Foo.hs )\nREAL\n", ""),
                ["--make", "Foo.hs"])
        finally:
            sys.stdout, sys.stderr = old_out, old_err
        self.assertEqual(rc, 0)
        self.assertEqual(shim_out.buffer.getvalue(), b"REAL\n")

    def test_positive_explicit_heap_wins(self):
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            clean = _worker_clean(tmpd, {"GHC_JVM_RUNNER_HEAP": "-Xmx8g"})
            argv = adapter.resident_worker_argv(clean, target)
            self.assertEqual(argv[1], "-Xmx8g")

    def test_positive_disabled_route_never_spawns(self):
        # Default OFF: no toggle means the cold path proceeds with no
        # worker spawn, even when the JDK is unusable (proving no
        # spawn was attempted).
        target = _installed_target(Path("/tmp"),
                                   Path("/nonexistent-jdk"))
        with redirect_stderr(io.StringIO()) as err:
            routed = adapter.maybe_run_via_resident_worker(
                ["--make", "Foo.hs"], {"PATH": "/bin"}, target)
        self.assertIsNone(routed)
        self.assertEqual(err.getvalue(), "")

    def test_positive_runner_bypass_keeps_heap_default(self):
        # Disabled and inapplicable runs keep the env untouched apart
        # from the deterministic heap default.
        daemon, kept = runner.maybe_start_managed_daemon(
            _args("temurin-jar", "/nonexistent"), {"PATH": "/x"})
        self.assertIsNone(daemon)
        self.assertEqual(kept["PATH"], "/x")
        self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")
        daemon, kept = runner.maybe_start_managed_daemon(
            _args("ghc-ng-ncg", "/bin/false"),
            {"PATH": "/x", "GHC_JVM_USE_DAEMON": "1"})
        self.assertIsNone(daemon)
        self.assertEqual(kept["GHC_JVM_USE_DAEMON"], "1")
        self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")

    def test_positive_runner_explicit_heap_never_overwritten(self):
        env = {"GHC_JVM_USE_DAEMON": "1",
               runner.RUNNER_JVM_HEAP_ENV: "-Xmx1g"}
        with redirect_stderr(io.StringIO()):
            daemon, kept = runner.maybe_start_managed_daemon(
                _args("temurin-jar", "/bin/false"), dict(env))
        self.assertIsNone(daemon)
        self.assertEqual(kept[runner.RUNNER_JVM_HEAP_ENV], "-Xmx1g")

    def test_positive_runner_success_pins_socket_and_heap(self):
        with tempfile.TemporaryDirectory() as tmpd:
            stub = _write_exe(Path(tmpd) / "stub-hc", STUB_DAEMON_COMPILER)
            env = {"PATH": "/bin:/usr/bin", "TMPDIR": tmpd,
                   "GHC_JVM_USE_DAEMON": "1"}
            daemon, managed = runner.maybe_start_managed_daemon(
                _args("temurin-jar", stub), dict(env))
            self.assertIsNotNone(daemon)
            try:
                self.assertTrue(
                    managed["GHC_DAEMON_SOCKET"].startswith(tmpd))
                self.assertNotIn("GHC_JVM_DAEMON_SOCKET", managed)
                self.assertEqual(
                    managed[runner.RUNNER_JVM_HEAP_ENV], "-Xmx4g")
                self.assertTrue(Path(managed["GHC_DAEMON_SOCKET"]).exists())
            finally:
                assert daemon is not None
                daemon.stop()
            self.assertFalse(
                Path(managed["GHC_DAEMON_SOCKET"]).exists())


class NegativeTest(unittest.TestCase):
    """Misconfiguration and worker errors refuse or fall back closed."""

    def test_negative_bad_heap_refused(self):
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.resident_worker_heap({"GHC_JVM_RUNNER_HEAP": "-Xmx"})
        self.assertIn("plain -Xmx flag", str(ctx.exception))
        with self.assertRaises(adapter.AdapterError):
            adapter.resident_worker_heap(
                {"GHC_JVM_RUNNER_HEAP": "yes please 4g"})

    def test_negative_bad_classpath_refused(self):
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            base = {"GHC_JVM_RESIDENT_WORKER": "1"}
            for bad in ("", "relative/cp.jar",
                        str(Path(tmpd) / "missing.jar"),
                        "a\0b", "a\nb"):
                with self.subTest(classpath=bad):
                    clean = dict(base, GHC_JVM_WORKER_CLASSPATH=bad)
                    with self.assertRaises(adapter.AdapterError):
                        adapter.resident_worker_argv(clean, target)

    def test_negative_native_route_refused(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.resident_worker_argv(
                {"GHC_JVM_RESIDENT_WORKER": "1",
                 "GHC_JVM_WORKER_CLASSPATH": "/x.jar"},
                _native_target())
        with redirect_stderr(io.StringIO()):
            with self.assertRaises(adapter.AdapterError):
                adapter.maybe_run_via_resident_worker(
                    ["--make", "Foo.hs"],
                    {"GHC_JVM_RESIDENT_WORKER": "1",
                     "GHC_JVM_WORKER_CLASSPATH": "/x.jar"},
                    _native_target())

    def test_negative_invalid_socket_still_fails_closed(self):
        target = _installed_target(Path("/tmp"), Path("/tmp"))
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.maybe_route_via_daemon(
                {"GHC_JVM_USE_GHCD": "1",
                 "GHC_DAEMON_SOCKET": "relative.sock"},
                ["/nonexistent-probe"], target)
        self.assertIn("misconfigured", str(ctx.exception))

    def test_negative_garbage_worker_falls_back(self):
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            clean = _worker_clean(tmpd)
            os.environ["W254_MODE"] = "garbage"
            try:
                with redirect_stderr(io.StringIO()) as err:
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], dict(clean), target)
            finally:
                os.environ.pop("W254_MODE", None)
            self.assertIsNone(routed)
            self.assertEqual(err.getvalue(), "")

    def test_negative_timeout_verdict_falls_back(self):
        # rc 124 means the worker halted itself on its own bound: the
        # compile never happened, so report no verdict and go cold.
        with tempfile.TemporaryDirectory() as tmpd:
            java_home = _fake_jdk(Path(tmpd))
            target = _installed_target(Path(tmpd), java_home)
            clean = _worker_clean(tmpd)
            os.environ["W254_MODE"] = "rc124"
            try:
                with redirect_stderr(io.StringIO()) as err:
                    routed = adapter.maybe_run_via_resident_worker(
                        ["--make", "Foo.hs"], dict(clean), target)
            finally:
                os.environ.pop("W254_MODE", None)
            self.assertIsNone(routed)
            self.assertEqual(err.getvalue(), "")


if __name__ == "__main__":
    unittest.main()
