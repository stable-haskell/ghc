#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Unit and concurrency tests for ``ghcd`` and ``ghc_client_wrapper``.

Covers nested ``-j`` flag normalization, lock-coordinated daemon autostart,
socket permissions, status/shutdown management, the metadata query cache
fast-path, per-``cwd`` isolation, ``stderr``/exit-code/stdin fidelity,
``GHC_JVM_NO_DAEMON=1`` equivalence, the bounded ``K``-worker scheduler under
``cabal -j4 --ghc-options=-j4`` fan-out, idle auto-shutdown, environment
isolation, honest missing-compiler failures, socket-path security, and
SIGINT client cancellation of in-flight compiles.
"""

from __future__ import annotations

import concurrent.futures
import json
import os
import signal
import socket
import stat
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
GHCD = SCRIPTS / "ghcd.py"
WRAPPER = SCRIPTS / "ghc_client_wrapper.py"

sys.path.insert(0, str(SCRIPTS))

from ghcd import normalize_argv_for_scheduler  # noqa: E402

MOCK_COMPILER_SRC = """\
#!/usr/bin/env python3
import fcntl
import json
import os
import re
import sys
import time

CANNED = {
    "--version": "mock-ghc 9.12.2 (mock compiler)\\n",
    "--numeric-version": "9.12.2\\n",
    "--info": '[("Project name","mock-ghc")]\\n',
    "--supported-extensions": "OverloadedStrings\\n",
    "--supported-languages": "Haskell2010\\n",
    "--print-libdir": "/mock/lib\\n",
}


def _is_jobs_flag(arg):
    if arg in ("-j", "--jobs", "-jsem"):
        return True
    if re.match(r"^-j\\d+$", arg):
        return True
    if arg.startswith("-jsem=") or arg.startswith("--jobs="):
        return True
    return False


def _conc_update(delta):
    path = os.environ.get("MOCK_CONC_FILE") or os.path.join(
        os.getcwd(), ".mock-concurrency.json"
    )
    try:
        with open(path, "a+") as handle:
            try:
                fcntl.flock(handle.fileno(), fcntl.LOCK_EX)
            except OSError:
                return
            handle.seek(0)
            raw = handle.read()
            try:
                data = json.loads(raw) if raw.strip() else {}
            except ValueError:
                data = {}
            try:
                active = int(data.get("active", 0))
            except (TypeError, ValueError):
                active = 0
            try:
                peak = int(data.get("max", 0))
            except (TypeError, ValueError):
                peak = 0
            if delta > 0:
                active += 1
                peak = max(peak, active)
            else:
                active = max(0, active - 1)
            handle.seek(0)
            handle.truncate()
            handle.write(json.dumps({"active": active, "max": peak}))
            handle.flush()
    except OSError:
        pass


def main():
    argv = sys.argv[1:]
    if len(argv) == 1 and argv[0] in CANNED:
        sys.stdout.write(CANNED[argv[0]])
        return 0
    if len(argv) >= 1 and argv[0] == "--print-env":
        name = argv[1] if len(argv) > 1 else ""
        sys.stdout.write(os.environ.get(name, "<unset>") + "\\n")
        return 0
    leaked = [a for a in argv if _is_jobs_flag(a)]
    if leaked:
        sys.stderr.write("mock: nested jobs flag leaked: %s\\n" % " ".join(leaked))
        return 99
    if "--mock-fail" in argv:
        sys.stderr.write("mock error: boom\\n")
        return 1
    if "-" in argv:
        sys.stdout.buffer.write(sys.stdin.buffer.read())
        return 0
    try:
        sleep_ms = int(os.environ.get("MOCK_COMPILE_SLEEP_MS", "10"))
    except ValueError:
        sleep_ms = 10
    _conc_update(+1)
    try:
        if sleep_ms > 0:
            time.sleep(sleep_ms / 1000.0)
    finally:
        _conc_update(-1)
    out = None
    for i, arg in enumerate(argv):
        if arg == "-o" and i + 1 < len(argv):
            out = argv[i + 1]
    if out:
        with open(out, "w") as handle:
            handle.write("built in %s\\n" % os.getcwd())
    return 0


sys.exit(main())
"""

STATUS_KEYS = (
    "status",
    "pid",
    "socket",
    "compiler",
    "max_jobs",
    "active_jobs",
    "queued_jobs",
    "completed_jobs",
    "peak_active_jobs",
    "cache_hits",
    "uptime_sec",
)


def _run(cmd, *, env=None, cwd=None, input=None, timeout=60):
    return subprocess.run(
        cmd,
        env=env,
        cwd=cwd,
        input=input,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


def _base_env(sock, compiler, extra=None):
    env = dict(os.environ)
    env["GHC_JVM_DAEMON_SOCKET"] = str(sock)
    env["GHC_JVM_REAL_COMPILER"] = str(compiler)
    env.pop("GHC_JVM_NO_DAEMON", None)
    env.pop("GHC_NO_DAEMON", None)
    env.pop("GHC_JVM_DAEMON_JOBS", None)
    env.pop("GHCD_CORES", None)
    env.pop("GHC_JVM_DAEMON_IDLE_TIMEOUT", None)
    if extra:
        env.update(extra)
    return env


def _write_mock_compiler(directory):
    path = Path(directory) / "mock-ghc"
    path.write_text(MOCK_COMPILER_SRC)
    os.chmod(path, 0o755)
    return path


def _probe_status(sock_path, timeout=2.0):
    """Direct socket status probe; returns the parsed dict or None."""
    try:
        conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    except OSError:
        return None
    try:
        conn.settimeout(timeout)
        conn.connect(str(sock_path))
        conn.sendall(b'{"op": "status"}\n')
        buf = b""
        while b"\n" not in buf:
            chunk = conn.recv(65536)
            if not chunk:
                break
            buf += chunk
        line, _, _ = buf.partition(b"\n")
        resp = json.loads(line.decode("utf-8"))
        if isinstance(resp, dict) and resp.get("status") == "ok":
            return resp
        return None
    except (OSError, ValueError):
        return None
    finally:
        try:
            conn.close()
        except OSError:
            pass


def _wait_ready(sock_path, timeout=10.0):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if _probe_status(sock_path) is not None:
            return True
        time.sleep(0.02)
    return False


def _wait_active(sock_path, want, timeout=10.0):
    """Poll until ``active_jobs == want``; returns the status dict or None."""
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        status = _probe_status(sock_path)
        if status is not None and status.get("active_jobs") == want:
            return status
        time.sleep(0.02)
    return None


def _ghcd_status(sock_path, timeout=15):
    return _run(
        [sys.executable, "-B", str(GHCD), "--status", "--socket", str(sock_path)],
        timeout=timeout,
    )


def _ghcd_shutdown(sock_path, timeout=15):
    return _run(
        [sys.executable, "-B", str(GHCD), "--shutdown", "--socket", str(sock_path)],
        timeout=timeout,
    )


class _Daemon:
    """Directly spawned ``ghcd --serve`` subprocess with cleanup."""

    def __init__(self, sock_path, compiler, *, jobs=None, idle_timeout=None):
        self.sock_path = str(sock_path)
        self.compiler = str(compiler)
        self.jobs = jobs
        self.idle_timeout = idle_timeout
        self.proc = None

    def start(self, timeout=10.0, env=None):
        cmd = [
            sys.executable,
            "-B",
            str(GHCD),
            "--serve",
            "--socket",
            self.sock_path,
            "--compiler",
            self.compiler,
        ]
        if self.jobs is not None:
            cmd += ["--jobs", str(self.jobs)]
        if self.idle_timeout is not None:
            cmd += ["--idle-timeout", str(self.idle_timeout)]
        self.proc = subprocess.Popen(
            cmd,
            env=env,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
        )
        if not _wait_ready(self.sock_path, timeout=timeout):
            self.stop()
            raise RuntimeError(f"ghcd failed to become ready on {self.sock_path}")
        return self

    def stop(self):
        try:
            _ghcd_shutdown(self.sock_path)
        except (OSError, subprocess.SubprocessError):
            pass
        if self.proc is not None and self.proc.poll() is None:
            try:
                self.proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                self.proc.terminate()
                try:
                    self.proc.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    self.proc.kill()
                    self.proc.wait(timeout=5)
        try:
            if os.path.exists(self.sock_path) and _probe_status(self.sock_path) is None:
                os.unlink(self.sock_path)
        except OSError:
            pass


class GhcdDaemonTests(unittest.TestCase):
    def test_normalize_argv_for_scheduler(self) -> None:
        # Plain flags pass through untouched with no requested parallelism.
        argv, jobs = normalize_argv_for_scheduler(["-O1", "-o", "app.jar", "Main.hs"])
        self.assertEqual(argv, ["-O1", "-o", "app.jar", "Main.hs"])
        self.assertIsNone(jobs)

        # Bare -j is stripped WITHOUT consuming the next positional argument,
        # even when it looks like digits (GHC has no "-j <N>" spelling, so a
        # module/target named "8" must survive).
        argv, jobs = normalize_argv_for_scheduler(["-j", "-O1"])
        self.assertEqual(argv, ["-O1"])
        self.assertIsNone(jobs)

        argv, jobs = normalize_argv_for_scheduler(["-j", "8", "-O0"])
        self.assertEqual(argv, ["8", "-O0"])
        self.assertIsNone(jobs)

        # Attached counts are stripped and reported.
        argv, jobs = normalize_argv_for_scheduler(["-j8", "-O1"])
        self.assertEqual(argv, ["-O1"])
        self.assertEqual(jobs, 8)

        argv, jobs = normalize_argv_for_scheduler(["-O1", "-j4", "-o", "a"])
        self.assertEqual(argv, ["-O1", "-o", "a"])
        self.assertEqual(jobs, 4)

        # --jobs=<N> spellings are stripped and reported.
        argv, jobs = normalize_argv_for_scheduler(["--jobs=8", "-O0"])
        self.assertEqual(argv, ["-O0"])
        self.assertEqual(jobs, 8)

        # Bare --jobs is stripped without consuming a following argument.
        argv, jobs = normalize_argv_for_scheduler(["--jobs", "8", "-O0"])
        self.assertEqual(argv, ["8", "-O0"])
        self.assertIsNone(jobs)

        # Lone --jobs is stripped without a count.
        argv, jobs = normalize_argv_for_scheduler(["--jobs", "-O2"])
        self.assertEqual(argv, ["-O2"])
        self.assertIsNone(jobs)

        # -jsem plus its semaphore-name argument, and attached -jsem=....
        argv, jobs = normalize_argv_for_scheduler(["-jsem", "mysem", "-O1"])
        self.assertEqual(argv, ["-O1"])
        self.assertIsNone(jobs)

        argv, jobs = normalize_argv_for_scheduler(["-jsem=mysem", "-O1"])
        self.assertEqual(argv, ["-O1"])
        self.assertIsNone(jobs)

        argv, jobs = normalize_argv_for_scheduler(["-jsem"])
        self.assertEqual(argv, [])
        self.assertIsNone(jobs)

        # Last nested count wins.
        argv, jobs = normalize_argv_for_scheduler(["-j2", "-O1", "-j8"])
        self.assertEqual(argv, ["-O1"])
        self.assertEqual(jobs, 8)

        # Every other GHC flag is preserved byte-for-byte and in order.
        full = [
            "-j4",
            "-O0",
            "-O1",
            "-o",
            "out",
            "-isrc",
            "--jstg-out",
            "jstgdir",
            "-ddump-jstg",
            "-",
        ]
        argv, jobs = normalize_argv_for_scheduler(full)
        self.assertEqual(
            argv,
            [
                "-O0",
                "-O1",
                "-o",
                "out",
                "-isrc",
                "--jstg-out",
                "jstgdir",
                "-ddump-jstg",
                "-",
            ],
        )
        self.assertEqual(jobs, 4)

    def test_daemon_autostart_permissions_status_and_shutdown(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "run", "ghcd.sock")
        self.addCleanup(lambda: _ghcd_shutdown(sock))
        mock = _write_mock_compiler(tmp.name)
        env = _base_env(sock, mock)

        def one(_index):
            return _run(
                [sys.executable, "-B", str(WRAPPER), "--numeric-version"],
                env=env,
                timeout=60,
            )

        # Eight clients starting simultaneously on a cold socket.
        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            results = list(pool.map(one, range(8)))
        for res in results:
            self.assertEqual(res.returncode, 0, msg=res.stderr.decode()[:500])
        first = results[0].stdout
        self.assertTrue(first)
        for res in results[1:]:
            self.assertEqual(res.stdout, first)

        # Socket directory and file permissions are user-only.
        sock_dir = os.path.dirname(sock)
        self.assertEqual(stat.S_IMODE(os.stat(sock_dir).st_mode), 0o700)
        self.assertEqual(stat.S_IMODE(os.stat(sock).st_mode), 0o600)

        # --status reports valid JSON with the required keys.
        status_proc = _ghcd_status(sock)
        self.assertEqual(status_proc.returncode, 0)
        status = json.loads(status_proc.stdout.decode("utf-8"))
        for key in STATUS_KEYS:
            self.assertIn(key, status)
        self.assertGreaterEqual(status["max_jobs"], 1)
        pid = status["pid"]
        # A second status call reaches the same single daemon process.
        status2 = json.loads(_ghcd_status(sock).stdout.decode("utf-8"))
        self.assertEqual(status2["pid"], pid)

        # --shutdown stops the daemon cleanly and removes the socket.
        shutdown_proc = _ghcd_shutdown(sock)
        self.assertEqual(shutdown_proc.returncode, 0)
        deadline = time.monotonic() + 10
        while os.path.exists(sock) and time.monotonic() < deadline:
            time.sleep(0.02)
        self.assertFalse(os.path.exists(sock))

    def test_query_cache_burst(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        mock = _write_mock_compiler(tmp.name)
        daemon = _Daemon(sock, mock, jobs=4)
        daemon.start()
        self.addCleanup(daemon.stop)
        env = _base_env(sock, mock)

        numeric_outputs = []
        version_outputs = []
        for _ in range(50):
            res_n = _run(
                [sys.executable, "-B", str(WRAPPER), "--numeric-version"],
                env=env,
                timeout=60,
            )
            res_v = _run(
                [sys.executable, "-B", str(WRAPPER), "--version"],
                env=env,
                timeout=60,
            )
            self.assertEqual(res_n.returncode, 0)
            self.assertEqual(res_v.returncode, 0)
            numeric_outputs.append(res_n.stdout)
            version_outputs.append(res_v.stdout)
        self.assertTrue(numeric_outputs[0])
        self.assertTrue(version_outputs[0])
        for out in numeric_outputs[1:]:
            self.assertEqual(out, numeric_outputs[0])
        for out in version_outputs[1:]:
            self.assertEqual(out, version_outputs[0])

        status = json.loads(_ghcd_status(sock).stdout.decode("utf-8"))
        # Two cold misses (one per flag shape); every repeat is a cache hit.
        self.assertGreaterEqual(status["cache_hits"], 98)

    def test_cwd_Isolation_stderr_exitcode_and_stdin_pipe(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        mock = _write_mock_compiler(tmp.name)
        daemon = _Daemon(sock, mock, jobs=4)
        daemon.start()
        self.addCleanup(daemon.stop)
        env = _base_env(sock, mock)

        dir_a = os.path.join(tmp.name, "dirA")
        dir_b = os.path.join(tmp.name, "dirB")
        os.makedirs(dir_a)
        os.makedirs(dir_b)
        Path(dir_a, "Main.hs").write_text("main = print 1\n")
        Path(dir_b, "Main.hs").write_text("main = print 2\n")

        def compile_in(directory):
            return _run(
                [sys.executable, "-B", str(WRAPPER), "-O1", "-o", "Main.jar", "Main.hs"],
                env=env,
                cwd=directory,
                timeout=60,
            )

        # Simultaneous compiles land in their own cwd with zero pollution.
        with concurrent.futures.ThreadPoolExecutor(max_workers=2) as pool:
            future_a = pool.submit(compile_in, dir_a)
            future_b = pool.submit(compile_in, dir_b)
            res_a = future_a.result(timeout=60)
            res_b = future_b.result(timeout=60)
        self.assertEqual(res_a.returncode, 0)
        self.assertEqual(res_b.returncode, 0)
        out_a = Path(dir_a, "Main.jar").read_text()
        out_b = Path(dir_b, "Main.jar").read_text()
        self.assertIn(dir_a, out_a)
        self.assertIn(dir_b, out_b)
        self.assertNotIn(dir_b, out_a)
        self.assertNotIn(dir_a, out_b)

        # Failure propagates the exact exit code and stderr bytes.
        fail = _run(
            [sys.executable, "-B", str(WRAPPER), "--mock-fail"],
            env=env,
            cwd=dir_a,
            timeout=60,
        )
        self.assertEqual(fail.returncode, 1)
        self.assertEqual(fail.stderr, b"mock error: boom\n")
        self.assertEqual(fail.stdout, b"")

        # '-' forwards stdin bytes end to end, byte-for-byte.
        payload = (bytes(range(256)) * 4) + b"\x00\xff hello ghcd stdin\n"
        piped = _run(
            [sys.executable, "-B", str(WRAPPER), "-"],
            env=env,
            cwd=dir_a,
            input=payload,
            timeout=60,
        )
        self.assertEqual(piped.returncode, 0)
        self.assertEqual(piped.stdout, payload)

        # Bypass mode is byte-identical to daemon-backed execution.
        bypass_env = _base_env(sock, mock, extra={"GHC_JVM_NO_DAEMON": "1"})
        for args in (["--numeric-version"], ["-"]):
            via_daemon = _run(
                [sys.executable, "-B", str(WRAPPER), *args],
                env=env,
                cwd=dir_a,
                input=payload if args == ["-"] else None,
                timeout=60,
            )
            via_bypass = _run(
                [sys.executable, "-B", str(WRAPPER), *args],
                env=bypass_env,
                cwd=dir_a,
                input=payload if args == ["-"] else None,
                timeout=60,
            )
            self.assertEqual(via_bypass.returncode, via_daemon.returncode)
            self.assertEqual(via_bypass.stdout, via_daemon.stdout)
            self.assertEqual(via_bypass.stderr, via_daemon.stderr)

    def test_bounded_scheduler_prevents_n_squared_oversubscription(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        mock = _write_mock_compiler(tmp.name)
        daemon = _Daemon(sock, mock, jobs=3)
        daemon.start()
        self.addCleanup(daemon.stop)
        # Each module compile takes ~120ms of scheduler-held time. The mock
        # records its own observed peak concurrency in a flock-guarded file,
        # and exits 99 if any nested -j/-jsem flag ever leaks through.
        conc_file = os.path.join(tmp.name, "mock-concurrency.json")
        env = _base_env(
            sock,
            mock,
            extra={"MOCK_COMPILE_SLEEP_MS": "120", "MOCK_CONC_FILE": conc_file},
        )

        work = os.path.join(tmp.name, "work")
        os.makedirs(work)
        count = 16
        for i in range(count):
            Path(work, f"mod{i}.hs").write_text(f"module M{i} where\n")

        def one(i):
            return _run(
                [
                    sys.executable,
                    "-B",
                    str(WRAPPER),
                    "-j4",
                    "-O1",
                    "-o",
                    f"mod{i}.jar",
                    f"mod{i}.hs",
                ],
                env=env,
                cwd=work,
                timeout=120,
            )

        # cabal -j4 --ghc-options=-j4 simulation: 16 clients, each -j4.
        with concurrent.futures.ThreadPoolExecutor(max_workers=count) as pool:
            results = list(pool.map(one, range(count)))
        for i, res in enumerate(results):
            self.assertEqual(res.returncode, 0, msg=f"client {i}: {res.stderr[:300]}")
            self.assertTrue(
                os.path.exists(os.path.join(work, f"mod{i}.jar")),
                msg=f"mod{i}.jar missing",
            )

        status = json.loads(_ghcd_status(sock).stdout.decode("utf-8"))
        self.assertEqual(status["completed_jobs"], count)
        self.assertLessEqual(status["peak_active_jobs"], 3)
        self.assertGreaterEqual(status["peak_active_jobs"], 2)

        # Independent oracle: the mock compiler's own flock-guarded peak.
        with open(conc_file) as handle:
            observed = json.load(handle)
        self.assertLessEqual(observed["max"], 3)
        self.assertGreaterEqual(observed["max"], 2)

    def test_idle_timeout_auto_shutdown(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        self.addCleanup(lambda: _ghcd_shutdown(sock))
        mock = _write_mock_compiler(tmp.name)
        proc = subprocess.Popen(
            [
                sys.executable,
                "-B",
                str(GHCD),
                "--serve",
                "--socket",
                sock,
                "--compiler",
                str(mock),
                "--jobs",
                "2",
                "--idle-timeout",
                "1.5",
            ],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            start_new_session=True,
        )
        self.addCleanup(lambda: proc.poll() is None and proc.terminate())
        self.assertTrue(_wait_ready(sock, timeout=10.0))

        env = _base_env(
            sock, mock, extra={"GHC_JVM_DAEMON_IDLE_TIMEOUT": "1.5"}
        )
        res = _run(
            [sys.executable, "-B", str(WRAPPER), "--numeric-version"],
            env=env,
            timeout=60,
        )
        self.assertEqual(res.returncode, 0)

        # After ~1.5s of idleness the daemon exits 0 and cleans its socket.
        self.assertEqual(proc.wait(timeout=10), 0)
        deadline = time.monotonic() + 5
        while os.path.exists(sock) and time.monotonic() < deadline:
            time.sleep(0.02)
        self.assertFalse(os.path.exists(sock))

    def test_protocol_rejects_missing_cwd_or_env_and_handles_missing_umask(
        self,
    ) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        mock = _write_mock_compiler(tmp.name)
        daemon = _Daemon(sock, mock, jobs=2)
        daemon.start()
        self.addCleanup(daemon.stop)

        def send_raw(payload: dict) -> dict:
            conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            try:
                conn.settimeout(10.0)
                conn.connect(sock)
                conn.sendall((json.dumps(payload) + "\n").encode("utf-8"))
                buf = b""
                while b"\n" not in buf:
                    chunk = conn.recv(65536)
                    if not chunk:
                        break
                    buf += chunk
                line, _, _ = buf.partition(b"\n")
                return json.loads(line.decode("utf-8"))
            finally:
                conn.close()

        # Request without umask succeeds cleanly (umask defaults to -1).
        ok_res = send_raw(
            {
                "op": "compile",
                "cwd": tmp.name,
                "argv": ["--print-env", "LEAK_TEST_VAR"],
                "env": {},
            }
        )
        self.assertEqual(ok_res.get("status"), "ok", msg=str(ok_res))
        self.assertEqual(ok_res.get("returncode"), 0)

        # Request missing env is rejected rather than inheriting daemon env.
        no_env = send_raw(
            {
                "op": "compile",
                "cwd": tmp.name,
                "argv": ["--print-env", "LEAK_TEST_VAR"],
            }
        )
        self.assertEqual(no_env.get("status"), "error")
        self.assertIn("env", no_env.get("message", ""))

        # Request missing cwd is rejected rather than inheriting daemon cwd.
        no_cwd = send_raw(
            {
                "op": "compile",
                "argv": ["--print-env", "LEAK_TEST_VAR"],
                "env": {},
            }
        )
        self.assertEqual(no_cwd.get("status"), "error")
        self.assertIn("cwd", no_cwd.get("message", ""))

    def test_environment_isolation_no_spawner_leak(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        mock = _write_mock_compiler(tmp.name)
        # The daemon process itself is spawned with LEAK_TEST_VAR set; the
        # client never sets it.
        daemon_env = _base_env(sock, mock, extra={"LEAK_TEST_VAR": "from_spawner"})
        daemon = _Daemon(sock, mock, jobs=2)
        daemon.start(env=daemon_env)
        self.addCleanup(daemon.stop)
        client_env = _base_env(sock, mock)
        client_env.pop("LEAK_TEST_VAR", None)

        res = _run(
            [sys.executable, "-B", str(WRAPPER), "--print-env", "LEAK_TEST_VAR"],
            env=client_env,
            cwd=tmp.name,
            timeout=60,
        )
        self.assertEqual(res.returncode, 0, msg=res.stderr.decode()[:500])
        # The compiler subprocess sees <unset>, exactly like bypass mode.
        self.assertEqual(res.stdout, b"<unset>\n")

        bypass_env = _base_env(
            sock, mock, extra={"GHC_JVM_NO_DAEMON": "1"}
        )
        bypass_env.pop("LEAK_TEST_VAR", None)
        via_bypass = _run(
            [sys.executable, "-B", str(WRAPPER), "--print-env", "LEAK_TEST_VAR"],
            env=bypass_env,
            cwd=tmp.name,
            timeout=60,
        )
        self.assertEqual(via_bypass.stdout, res.stdout)
        self.assertEqual(via_bypass.returncode, res.returncode)

    def test_missing_compiler_fails_honestly_without_fallback(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        missing = "/nonexistent/ghc-jvm-missing"
        env = _base_env(sock, missing)
        self.addCleanup(lambda: _ghcd_shutdown(sock))

        work = os.path.join(tmp.name, "work")
        os.makedirs(work)
        Path(work, "Main.hs").write_text("main = print 1\n")

        query = _run(
            [sys.executable, "-B", str(WRAPPER), "--numeric-version"],
            env=env,
            cwd=work,
            timeout=60,
        )
        self.assertNotEqual(query.returncode, 0)
        self.assertNotIn(b"9.12.2", query.stdout)
        self.assertTrue(query.stderr.strip())

        compile_res = _run(
            [sys.executable, "-B", str(WRAPPER), "-O1", "-o", "x.jar", "Main.hs"],
            env=env,
            cwd=work,
            timeout=60,
        )
        self.assertNotEqual(compile_res.returncode, 0)
        self.assertNotIn(b"9.12.2", compile_res.stdout)
        self.assertTrue(compile_res.stderr.strip())

    def test_socket_path_security_refuses_non_socket_and_preserves_parent_perms(
        self,
    ) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        mock = _write_mock_compiler(tmp.name)

        # A regular file at the socket path is never unlinked/overwritten.
        sock_file = os.path.join(tmp.name, "ghcd.sock")
        Path(sock_file).write_text("important data")
        serve_proc = _run(
            [
                sys.executable,
                "-B",
                str(GHCD),
                "--serve",
                "--socket",
                sock_file,
                "--compiler",
                str(mock),
                "--idle-timeout",
                "30",
            ],
            timeout=30,
        )
        self.assertEqual(serve_proc.returncode, 1)
        self.assertTrue(os.path.isfile(sock_file))
        self.assertFalse(stat.S_ISSOCK(os.lstat(sock_file).st_mode))
        self.assertEqual(Path(sock_file).read_text(), "important data")

        # An existing caller-owned parent at 0755 keeps its permissions.
        parent_ok = os.path.join(tmp.name, "existing755")
        os.makedirs(parent_ok)
        os.chmod(parent_ok, 0o755)
        sock_ok = os.path.join(parent_ok, "ghcd.sock")
        daemon = _Daemon(sock_ok, mock, jobs=1)
        daemon.start()
        self.addCleanup(daemon.stop)
        self.assertEqual(stat.S_IMODE(os.stat(parent_ok).st_mode), 0o755)
        status = _probe_status(sock_ok)
        self.assertIsNotNone(status)

        # A group/world-writable parent is refused.
        parent_bad = os.path.join(tmp.name, "existing777")
        os.makedirs(parent_bad)
        os.chmod(parent_bad, 0o777)
        sock_bad = os.path.join(parent_bad, "ghcd.sock")
        bad_proc = _run(
            [
                sys.executable,
                "-B",
                str(GHCD),
                "--serve",
                "--socket",
                sock_bad,
                "--compiler",
                str(mock),
                "--idle-timeout",
                "30",
            ],
            timeout=30,
        )
        self.assertEqual(bad_proc.returncode, 1)
        self.assertFalse(os.path.lexists(sock_bad))

    def test_sigint_client_cancellation_kills_inflight_compile(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        sock = os.path.join(tmp.name, "ghcd.sock")
        mock = _write_mock_compiler(tmp.name)
        daemon = _Daemon(sock, mock, jobs=1, idle_timeout=60)
        daemon.start()
        self.addCleanup(daemon.stop)
        env = _base_env(sock, mock, extra={"MOCK_COMPILE_SLEEP_MS": "3000"})

        work = os.path.join(tmp.name, "work")
        os.makedirs(work)
        Path(work, "Main.hs").write_text("main = print 1\n")
        marker = os.path.join(work, "marker.jar")
        self.assertFalse(os.path.exists(marker))

        started = time.monotonic()
        client = subprocess.Popen(
            [sys.executable, "-B", str(WRAPPER), "-O1", "-o", marker, "Main.hs"],
            env=env,
            cwd=work,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            start_new_session=True,
        )
        try:
            # The compile must be scheduler-active before we interrupt.
            self.assertIsNotNone(_wait_active(sock, 1, timeout=10.0))
            time.sleep(0.4)
            client.send_signal(signal.SIGINT)
            try:
                _out, err = client.communicate(timeout=15)
            except subprocess.TimeoutExpired:
                client.kill()
                _out, err = client.communicate(timeout=10)
            cancelled_at = time.monotonic()
        finally:
            if client.poll() is None:
                client.kill()
                client.wait(timeout=10)

        # Prompt client exit with no traceback: 130, or -SIGINT if the
        # signal won the race before handlers were installed.
        self.assertIn(client.returncode, (130, -int(signal.SIGINT)))
        self.assertNotIn(b"Traceback", err)
        # Cancellation is prompt: well under the 3s compile time.
        self.assertLess(cancelled_at - started, 2.5)

        # The daemon dropped the job promptly instead of running 3s.
        cleared = _wait_active(sock, 0, timeout=5.0)
        self.assertIsNotNone(cleared)
        self.assertLess(time.monotonic() - started, 2.5 + 5.0)

        # The killed compiler never wrote its output, even after its full
        # 3s sleep would have elapsed.
        deadline = started + 3.5
        while time.monotonic() < deadline:
            time.sleep(0.05)
        self.assertFalse(os.path.exists(marker))


if __name__ == "__main__":
    unittest.main()
