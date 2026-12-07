#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w190-03 ghcd-adapter AF_UNIX hang (job-1584/job-1585).

On a9f463a79, darwin-4/5 hit sequential per-test timeouts (exit code 99 /
Killed: 9) across cgrun001..cgrun006 under GHC_JVM_USE_GHCD=1, with cgrun004
printing ``ghc-testsuite compiler adapter: [Errno 22] Invalid argument``.

Root causes, all at the owned seam (scripts/ghc_testsuite_compiler_adapter.py,
scripts/ghcd.py):

* The adapter ignored the pixel flow's ``GHC_JVM_USE_GHCD`` opt-in entirely:
  no socket validation, no readiness probe, no fallback. An overlong pinned
  socket sailed into the embedded client, whose bounded-retry wait
  (``waitForDaemonSocket``, 7200 x 25 ms = 180 s per compile) wedged every
  per-test compile until the driver killed it -- or the raw AF_UNIX
  ``[Errno 22]`` escaped the adapter as a bare OSError line.
* ``ghcd`` validated no socket path up front (``bind``/``connect`` on a
  >104-byte macOS ``sun_path`` die with ``[Errno 22]``), applied no send
  timeout on handler connections, and reused any live daemon on a pinned
  socket without an INV-COMP-008 epoch check (stale compiler/RTS bytes).

Triad map (INV-QUAL-007):

* regression: long-socket-pin refusal under USE_GHCD, dead-daemon fallback
  that also strips the pixel opt-in, stale-epoch takeover, and up-front
  socket-bound validation -- each failed before the fix (passthrough /
  AttributeError / "already running" / bare EINVAL);
* positive (+): healthy daemon routes unchanged, same-epoch reuse still
  refuses the collision, status binds the epoch with an end-to-end compile,
  opt-out stays untouched, spawned compilers inherit no sockets;
* negative (-): non-socket files, stalled acceptors (bounded, never wedged),
  corrupt/truncated/unknown requests, and unfingerprintable compilers all
  fail closed deterministically with zero hangs.

Stdlib only, no toolchain: the daemon is the real scripts/ghcd.py with tiny
stub compilers; the adapter seam is exercised in-process.
"""
from __future__ import annotations

import hashlib
import importlib.util
import io
import json
import os
import socket
import stat
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from contextlib import redirect_stderr
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
GHCD = SCRIPTS / "ghcd.py"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


ghcd = _load("ghcd")
adapter = _load("ghc_testsuite_compiler_adapter")
lifecycle = _load("ghc_daemon_lifecycle")

# Absolute-interpreter stubs: on NixOS/Linux ``python3`` lives in
# ``/nix/store``, never in ``/usr/bin`` or ``/bin``, so an
# ``#!/usr/bin/env python3`` stub exec'd under a restricted daemon-side
# ``PATH`` (``/usr/bin:/bin``) dies with exit 127 (``python3: not found``).
# Pinning ``sys.executable`` keeps the stubs runnable under any PATH while
# the daemon-side PATH restriction coverage stays intact.
_STUB_SHEBANG = "#!%s\n" % sys.executable
STUB_COMPILER_A = _STUB_SHEBANG + "import sys\nsys.stdout.write('mock-a\\n')\n"
STUB_COMPILER_B = _STUB_SHEBANG + "import sys\nsys.stdout.write('mock-b\\n')\n"

FD_DUMP_COMPILER = _STUB_SHEBANG + """\
import json, os, stat
out = []
try:
    names = os.listdir("/dev/fd")
except OSError:
    names = []
for name in sorted(names):
    try:
        fd = int(name)
    except ValueError:
        continue
    if fd in (0, 1, 2):
        continue
    try:
        mode = os.fstat(fd).st_mode
    except OSError:
        continue
    out.append({"fd": fd, "is_socket": stat.S_ISSOCK(mode)})
with open(os.environ["FD_DUMP"], "w") as fh:
    json.dump(out, fh)
"""

PROBE_STUB = _STUB_SHEBANG + """\
import sys
if "--daemon-status" in sys.argv[1:]:
    sys.exit(0)
sys.exit(1)
"""


def _write_exe(path: Path, text: str) -> str:
    path.write_text(text, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _start_daemon(sock: str, compiler: str) -> subprocess.Popen:
    proc = subprocess.Popen(
        [sys.executable, "-B", str(GHCD), "--serve", "--socket", sock,
         "--compiler", compiler, "--jobs", "2", "--idle-timeout", "60"],
        stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, start_new_session=True)
    deadline = time.monotonic() + 15.0
    while time.monotonic() < deadline:
        if proc.poll() is not None:
            out, err = proc.communicate()
            raise AssertionError(
                "daemon exited early: rc=%s out=%r err=%r"
                % (proc.returncode, out, err))
        if ghcd._probe_live(sock, timeout=1.0):
            return proc
        time.sleep(0.05)
    _stop_daemon(proc, sock)
    raise AssertionError("daemon on %s never became ready" % (sock,))


def _stop_daemon(proc: subprocess.Popen, sock: str) -> None:
    try:
        subprocess.run(
            [sys.executable, "-B", str(GHCD), "--shutdown", "--socket", sock],
            stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL, timeout=15, check=False)
    except (OSError, subprocess.SubprocessError):
        pass
    try:
        proc.wait(timeout=10)
    except subprocess.SubprocessError:
        proc.kill()
        proc.wait()
    try:
        proc.stdout.close()
    except (AttributeError, OSError, ValueError):
        pass
    try:
        proc.stderr.close()
    except (AttributeError, OSError, ValueError):
        pass


def _installed_target(compiler: Path, root: Path) -> object:
    return adapter.InstalledTarget(
        compiler=compiler, prefix=root, java_home=root, ghc_version="9.14",
        compiler_sha256="0" * 64, index_sha256="0" * 64,
        java_version="25.0.1")


def _raw_request(sock: str, payload: bytes, timeout: float = 10.0) -> bytes:
    conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    conn.settimeout(timeout)
    try:
        conn.connect(sock)
        conn.sendall(payload)
        parts = []
        while True:
            chunk = conn.recv(65536)
            if not chunk:
                break
            parts.append(chunk)
            if b"\n" in chunk:
                break
        return b"".join(parts).partition(b"\n")[0]
    finally:
        try:
            conn.close()
        except OSError:
            pass


class _Blackhole:
    """Accepts AF_UNIX connections and never answers (stalled daemon)."""

    def __init__(self, path: str):
        self._stop = threading.Event()
        self._srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self._srv.bind(path)
        self._srv.listen(8)
        self._srv.settimeout(0.2)
        self._conns: list = []
        self._thread = threading.Thread(target=self._run, daemon=True)
        self._thread.start()

    def _run(self) -> None:
        while not self._stop.is_set():
            try:
                conn, _ = self._srv.accept()
            except socket.timeout:
                continue
            except OSError:
                break
            self._conns.append(conn)

    def close(self) -> None:
        self._stop.set()
        self._thread.join(timeout=5)
        for conn in self._conns:
            try:
                conn.close()
            except OSError:
                pass
        try:
            self._srv.close()
        except OSError:
            pass


class RegressionTest(unittest.TestCase):
    """Failing-first reproducers: each failed before the w190-03 fix."""

    def test_regression_ghcd_opt_in_long_pin_refuses_before_compile(self):
        # job-1584/1585: with GHC_JVM_USE_GHCD=1 and a >104-byte socket
        # (long $TMPDIR), the adapter used to return the env untouched --
        # the embedded client then wedged in its connect-retry wait (or
        # the raw [Errno 22] escaped). Now it refuses loudly pre-compile.
        target = _installed_target(Path("/bin/stub"), Path("/tmp"))
        long_sock = "/tmp/" + "s" * 200
        self.assertGreater(len(long_sock.encode("utf-8")), 104)
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.maybe_route_via_daemon(
                {"GHC_JVM_USE_GHCD": "1", "GHC_DAEMON_SOCKET": long_sock},
                ["/nonexistent-probe"], target)
        self.assertIn("104", str(ctx.exception))

    def test_regression_ghcd_opt_in_dead_daemon_strips_opt_in_on_fallback(self):
        # Before the fix the dead-daemon fallback (when it fired at all
        # under USE_GHCD) left GHC_JVM_USE_GHCD set, so the "cold"
        # compile re-dialed the broken socket and wedged again.
        with tempfile.TemporaryDirectory() as tmpd:
            target = _installed_target(Path("/bin/stub"), Path(tmpd))
            clean = {"PATH": "/bin:/usr/bin", "GHC_JVM_USE_GHCD": "1",
                     "GHC_DAEMON_SOCKET": str(Path(tmpd) / "dead.sock"),
                     "KEEP": "yes"}
            prefix = [sys.executable, "-c", "import sys; sys.exit(1)"]
            started = time.monotonic()
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    dict(clean), prefix, target)
            self.assertLess(time.monotonic() - started, 60.0)
            self.assertIn("falling back to the cold compile", err.getvalue())
            self.assertNotIn("GHC_JVM_USE_GHCD", routed)
            self.assertNotIn("GHC_DAEMON_SOCKET", routed)
            self.assertEqual(routed["KEEP"], "yes")
            self.assertIn("GHC_JVM_USE_GHCD", clean)

    def test_regression_stale_epoch_daemon_is_restarted_never_reused(self):
        # Before the fix, serve() on a live socket always exited 1
        # ("already running"), reusing a stale compiler generation.
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            comp_a = _write_exe(tmp / "compA", STUB_COMPILER_A)
            comp_b = _write_exe(tmp / "compB", STUB_COMPILER_B)
            sock = str(tmp / "d.sock")
            proc_a = _start_daemon(sock, comp_a)
            try:
                proc_b = subprocess.Popen(
                    [sys.executable, "-B", str(GHCD), "--serve",
                     "--socket", sock, "--compiler", comp_b,
                     "--jobs", "2", "--idle-timeout", "60"],
                    stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE, start_new_session=True)
                try:
                    deadline = time.monotonic() + 25.0
                    while time.monotonic() < deadline:
                        if proc_b.poll() is not None:
                            out, err = proc_b.communicate()
                            self.fail("takeover daemon exited: rc=%s err=%r"
                                      % (proc_b.returncode, err))
                        if proc_a.poll() is not None and ghcd._probe_live(
                                sock, timeout=1.0):
                            break
                        time.sleep(0.1)
                    self.assertIsNotNone(proc_a.poll(),
                                         "stale daemon should be stopped")
                    resp = ghcd._status_response(sock, timeout=5.0)
                    self.assertIsNotNone(resp)
                    want = hashlib.sha256(
                        Path(comp_b).read_bytes()).hexdigest()
                    self.assertEqual(resp.get("compiler_sha256"), want)
                finally:
                    try:
                        subprocess.run(
                            [sys.executable, "-B", str(GHCD), "--shutdown",
                             "--socket", sock],
                            stdin=subprocess.DEVNULL,
                            stdout=subprocess.DEVNULL,
                            stderr=subprocess.DEVNULL,
                            timeout=15, check=False)
                    except (OSError, subprocess.SubprocessError):
                        pass
                    try:
                        _, err_b = proc_b.communicate(timeout=10)
                    except subprocess.SubprocessError:
                        proc_b.kill()
                        _, err_b = proc_b.communicate()
                    self.assertIn(b"stale daemon epoch", err_b)
            finally:
                if proc_a.poll() is None:
                    _stop_daemon(proc_a, sock)
                else:
                    try:
                        proc_a.communicate(timeout=10)
                    except subprocess.SubprocessError:
                        pass

    def test_regression_socket_bound_is_validated_up_front(self):
        # Before the fix ghcd had no path validation: overlong paths
        # died in bind/connect with bare [Errno 22] Invalid argument.
        self.assertEqual(ghcd.MAX_SOCKET_PATH_BYTES, 104)
        ok_path = "/" + "a" * 103
        self.assertEqual(len(ok_path.encode("utf-8")), 104)
        self.assertIsNone(ghcd.validate_socket_path(ok_path))
        self.assertIsNotNone(
            ghcd.validate_socket_path("/" + "a" * 104))
        self.assertIsNotNone(ghcd.validate_socket_path("relative.sock"))
        self.assertIsNotNone(ghcd.validate_socket_path("/tmp/a\nb.sock"))
        with tempfile.TemporaryDirectory() as tmpd:
            long_sock = str(Path(tmpd) / ("s" * 200))
            proc = subprocess.run(
                [sys.executable, "-B", str(GHCD), "--serve",
                 "--socket", long_sock, "--compiler", "/bin/true"],
                capture_output=True, timeout=30)
            self.assertEqual(proc.returncode, 1)
            self.assertIn(b"exceeds", proc.stderr)


class PositiveTest(unittest.TestCase):
    """Valid inputs keep working: daemon routes, reuse, epoch, isolation."""

    def test_healthy_daemon_routes_unchanged_under_ghcd_opt_in(self):
        # job-1615 (x86_64-linux): the readiness probe execs the stub with
        # the caller env (PATH=/bin:/usr/bin). An env-python3 stub dies
        # there with 127 on NixOS, the probe reports False, and the adapter
        # falls back to a stripped *copy* -- breaking the assertIs below.
        # The absolute-interpreter stubs above keep the probe green, so a
        # healthy daemon still routes the identical env object through.
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            stub = _write_exe(tmp / "stub", PROBE_STUB)
            serve = subprocess.Popen(
                [sys.executable, "-B", str(stub), "--daemon-serve",
                 "--socket", str(tmp / "d.sock")],
                stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL, start_new_session=True)
            try:
                target = _installed_target(Path(stub), tmp)
                clean = {"PATH": "/bin:/usr/bin", "GHC_JVM_USE_GHCD": " True ",
                         "GHC_DAEMON_SOCKET": str(tmp / "d.sock")}
                with redirect_stderr(io.StringIO()) as err:
                    routed = adapter.maybe_route_via_daemon(
                        clean, [str(stub)], target)
                self.assertIs(routed, clean)
                self.assertEqual(err.getvalue(), "")
            finally:
                serve.terminate()
                try:
                    serve.wait(timeout=10)
                except subprocess.SubprocessError:
                    serve.kill()

    def test_ghcd_opt_out_leaves_env_untouched(self):
        target = _installed_target(Path("/bin/stub"), Path("/tmp"))
        for value in ("0", "no", "off", ""):
            clean = {"GHC_JVM_USE_GHCD": value, "KEEP": "1"}
            with redirect_stderr(io.StringIO()) as err:
                routed = adapter.maybe_route_via_daemon(
                    clean, ["/nonexistent-probe"], target)
            self.assertIs(routed, clean)
            self.assertEqual(err.getvalue(), "")
        clean = {"KEEP": "1"}
        with redirect_stderr(io.StringIO()):
            self.assertIs(adapter.maybe_route_via_daemon(
                clean, ["/nonexistent-probe"], target), clean)

    def test_same_epoch_reuse_refuses_collision(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            comp = _write_exe(tmp / "comp", STUB_COMPILER_A)
            sock = str(tmp / "d.sock")
            proc = _start_daemon(sock, comp)
            try:
                started = time.monotonic()
                dup = subprocess.run(
                    [sys.executable, "-B", str(GHCD), "--serve",
                     "--socket", sock, "--compiler", comp,
                     "--jobs", "2", "--idle-timeout", "60"],
                    capture_output=True, timeout=30)
                self.assertLess(time.monotonic() - started, 30.0)
                self.assertEqual(dup.returncode, 1)
                self.assertIn(b"already running", dup.stderr)
                self.assertTrue(ghcd._probe_live(sock, timeout=5.0))
            finally:
                _stop_daemon(proc, sock)

    def test_status_binds_epoch_and_compile_round_trips(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            comp = _write_exe(tmp / "comp", STUB_COMPILER_A)
            sock = str(tmp / "d.sock")
            proc = _start_daemon(sock, comp)
            try:
                resp = ghcd._status_response(sock, timeout=5.0)
                self.assertEqual(resp.get("status"), "ok")
                self.assertEqual(resp.get("compiler_sha256"),
                                 hashlib.sha256(
                                     Path(comp).read_bytes()).hexdigest())
                mode = stat.S_IMODE(os.lstat(sock).st_mode)
                self.assertEqual(mode & 0o077, 0)
                req = {"op": "compile", "cwd": str(tmp), "argv": [],
                       "env": {"PATH": "/usr/bin:/bin"}, "umask": 18}
                raw = _raw_request(sock, (json.dumps(req) + "\n").encode())
                res = json.loads(raw.decode("utf-8"))
                self.assertEqual(res.get("status"), "ok")
                self.assertEqual(res.get("returncode"), 0)
            finally:
                _stop_daemon(proc, sock)

    def test_daemon_spawns_compilers_without_inherited_sockets(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            comp = _write_exe(tmp / "comp", FD_DUMP_COMPILER)
            sock = str(tmp / "d.sock")
            proc = _start_daemon(sock, comp)
            try:
                dump = tmp / "fds.json"
                req = {"op": "compile", "cwd": str(tmp), "argv": [],
                       "env": {"PATH": "/usr/bin:/bin",
                               "FD_DUMP": str(dump)},
                       "umask": 18}
                raw = _raw_request(sock, (json.dumps(req) + "\n").encode())
                res = json.loads(raw.decode("utf-8"))
                self.assertEqual(res.get("status"), "ok")
                leaked = [row for row in json.loads(dump.read_text())
                          if row.get("is_socket")]
                self.assertEqual(leaked, [])
            finally:
                _stop_daemon(proc, sock)


class NegativeTest(unittest.TestCase):
    """Corrupt, stale, and invalid inputs refuse or fall back, never hang."""

    def test_serve_refuses_non_socket_file(self):
        with tempfile.TemporaryDirectory() as tmpd:
            blocker = Path(tmpd) / "d.sock"
            blocker.write_text("not a socket", encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, "-B", str(GHCD), "--serve",
                 "--socket", str(blocker), "--compiler", "/bin/true"],
                capture_output=True, timeout=30)
            self.assertEqual(proc.returncode, 1)
            self.assertIn(b"refusing to overwrite", proc.stderr)
            self.assertEqual(blocker.read_text(encoding="utf-8"),
                             "not a socket")

    def test_stalled_acceptor_never_wedges_probe(self):
        with tempfile.TemporaryDirectory() as tmpd:
            sock = str(Path(tmpd) / "d.sock")
            hole = _Blackhole(sock)
            try:
                started = time.monotonic()
                self.assertFalse(ghcd._probe_live(sock, timeout=1.0))
                self.assertIsNone(ghcd._status_response(sock, timeout=1.0))
                self.assertLess(time.monotonic() - started, 10.0)
                # Bounded too: the internal 5 s status wait plus the
                # bounded take-down poll, never an unbounded wedge.
                self.assertEqual(ghcd._client_shutdown(sock, timeout=2.0), 0)
                self.assertLess(time.monotonic() - started, 20.0)
            finally:
                hole.close()

    def test_corrupt_truncated_and_unknown_requests_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            comp = _write_exe(tmp / "comp", STUB_COMPILER_A)
            sock = str(tmp / "d.sock")
            proc = _start_daemon(sock, comp)
            try:
                raw = _raw_request(sock, b"this is not json\n")
                self.assertEqual(json.loads(raw.decode())["status"], "error")
                raw = _raw_request(sock, b'{"op": "bogus"}\n')
                res = json.loads(raw.decode())
                self.assertEqual(res["status"], "error")
                self.assertIn("unknown op", res["message"])
                conn = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
                conn.settimeout(5.0)
                try:
                    conn.connect(sock)
                    conn.sendall(b'{"op": "sta')
                finally:
                    try:
                        conn.close()
                    except OSError:
                        pass
                time.sleep(1.0)
                self.assertTrue(ghcd._probe_live(sock, timeout=5.0))
            finally:
                _stop_daemon(proc, sock)

    def test_unreadable_compiler_never_disturbs_live_daemon(self):
        with tempfile.TemporaryDirectory() as tmpd:
            tmp = Path(tmpd)
            comp = _write_exe(tmp / "comp", STUB_COMPILER_A)
            sock = str(tmp / "d.sock")
            proc = _start_daemon(sock, comp)
            try:
                started = time.monotonic()
                dup = subprocess.run(
                    [sys.executable, "-B", str(GHCD), "--serve",
                     "--socket", sock, "--compiler",
                     str(tmp / "missing-compiler"),
                     "--jobs", "2", "--idle-timeout", "60"],
                    capture_output=True, timeout=30)
                self.assertLess(time.monotonic() - started, 30.0)
                self.assertEqual(dup.returncode, 1)
                self.assertIn(b"refusing to disturb", dup.stderr)
                self.assertTrue(ghcd._probe_live(sock, timeout=5.0))
            finally:
                _stop_daemon(proc, sock)

    def test_overlong_paths_fail_fast_on_every_entry(self):
        with tempfile.TemporaryDirectory() as tmpd:
            long_sock = str(Path(tmpd) / ("s" * 200))
            started = time.monotonic()
            self.assertEqual(ghcd._client_status(long_sock), 1)
            self.assertEqual(ghcd._client_shutdown(long_sock), 0)
            self.assertLess(time.monotonic() - started, 10.0)


if __name__ == "__main__":
    unittest.main()
