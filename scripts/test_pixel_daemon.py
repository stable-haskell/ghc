#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Focused triad for scripts/pixel_daemon.py (INV-QUAL-007).

Regression: before this module existed, `managed_pixel_pool` /
`run_pixel_request` were absent, so a warm Pixel compile paid a
cold sandboxed JVM start per test.  Positive: an enabled managed
pool binds a fake sandboxed ``--daemon`` worker, strips stale
``GHC_JVM_PIXEL_*`` values, preserves older daemon/worker keys,
and round-trips merged and split compiler replies byte-exactly.
Negative: disabled/dry-run/wrong-target runs yield a stripped env
and ``None``; ineligible argv shapes return ``None``; epoch drift
and malformed worker replies raise ``OSError`` with no replay
(the fake daemon's request count proves single submission).
"""
from __future__ import annotations

import importlib.util
import json
import os
import secrets
import socket
import stat
import sys
import tempfile
import threading
import time
import unittest
from pathlib import Path
from types import SimpleNamespace

SCRIPT_DIR = Path(__file__).resolve().parent
_spec = importlib.util.spec_from_file_location(
    "pixel_daemon", SCRIPT_DIR / "pixel_daemon.py")
assert _spec is not None and _spec.loader is not None
pixel_mod = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pixel_mod
_spec.loader.exec_module(pixel_mod)

_FAKE_DAEMON = '''#!/usr/bin/env python3
import json, os, sys, time
epoch = os.environ.get("GHC_JVM_PIXEL_EPOCH", "")
if os.environ.get("GHC_JVM_PIXEL_SERVER") != "1" or len(epoch) != 64:
    sys.exit(2)
out = sys.stdout.buffer
out.write(("pixel-ready-v1 %s\\n" % epoch).encode("ascii"))
out.flush()
for line in sys.stdin.buffer:
    req = json.loads(line.decode("utf-8"))
    count = req.get("env", {}).get("PIXEL_TEST_COUNT")
    if count:
        with open(count, "a", encoding="utf-8") as fh:
            fh.write(req["id"] + "\\n")
    delay = req.get("env", {}).get("PIXEL_TEST_SLEEP")
    if delay:
        time.sleep(float(delay))
    if req.get("env", {}).get("PIXEL_TEST_BAD") == "1":
        out.write(b"bogus\\n")
        out.flush()
        continue
    drift = req.get("env", {}).get("PIXEL_TEST_DRIFT_AFTER")
    if drift:
        with open(drift, "wb") as fh:
            fh.write(b"drifted-during-compile")
    body_out = ("out:" + req["args"][-1]).encode("utf-8")
    body_err = b"" if req["merged"] else b"err-bytes"
    rc = 3 if "FAILRC.hs" in req["args"] else 0
    header = ("pixel-result-v1 %s %s %d %d %d\\n"
              % (req["id"], req["epoch"], rc, len(body_out),
                 len(body_err))).encode("ascii")
    out.write(header + body_out + body_err)
    out.flush()
'''

_FAKE_SANDBOX = '''#!/usr/bin/env python3
import os, sys
argv = sys.argv[1:]
assert argv[0] == "-f"
os.execv(argv[2], argv[2:])
'''


def _write_exe(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IEXEC | stat.S_IXGRP
               | stat.S_IXOTH)
    return path


def _write(root: Path, rel: str, data: bytes) -> Path:
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data)
    return path


class PixelDaemonTest(unittest.TestCase):
    def setUp(self):
        self._td = tempfile.TemporaryDirectory()
        self.root = Path(self._td.name)
        self.exe = _write_exe(self.root / "stage1" / "ghc", _FAKE_DAEMON)
        self.sandbox = _write_exe(self.root / "fake-sandbox-exec",
                                  _FAKE_SANDBOX)
        self.profile = _write(self.root, "compiler.sb", b"(version 1)\n")
        self.boot = _write(self.root, "boot.jar", b"boot-v1")
        _write(self.root, "rts/JarMain.class", b"\xca\xfe\xba\xbe fake")
        _write(self.root, "native/native.json", b"{}\n")
        _write(self.root, "licenses/LICENSE", b"license\n")
        _write(self.root, "bcprov.jar", b"bcprov-v1")
        _write(self.root, "libdir/settings", b"settings\n")
        _write(self.root, "libdir/package.conf.d/pkg.conf", b"name: x\n")
        (self.root / "jdk").mkdir(parents=True, exist_ok=True)
        self.count = self.root / "count.txt"
        self._saved_grace = getattr(pixel_mod, "REPLY_WRITE_GRACE_S", 30.0)
        self._saved = (pixel_mod.SANDBOX, pixel_mod.STARTUP_TIMEOUT_S,
                       pixel_mod.REQUEST_TIMEOUT_S)
        pixel_mod.SANDBOX = str(self.sandbox)
        pixel_mod.STARTUP_TIMEOUT_S = 10.0
        pixel_mod.REQUEST_TIMEOUT_S = 10.0

    def tearDown(self):
        (pixel_mod.SANDBOX, pixel_mod.STARTUP_TIMEOUT_S,
         pixel_mod.REQUEST_TIMEOUT_S) = self._saved
        pixel_mod.REPLY_WRITE_GRACE_S = self._saved_grace
        self._td.cleanup()

    def _env(self, **overrides):
        env = {
            "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
            "JAVA_HOME": str(self.root / "jdk"),
            "GHC_JVM_PIXEL_DAEMON": "1",
            "GHC_JVM_PIXEL_ENDPOINT": "/stale/old.sock",
            "GHC_JVM_PIXEL_EPOCH": "0" * 64,
            "GHC_JVM_PIXEL_SERVER": "1",
            "GHC_JVM_BACKEND_DRIVER": "exe-ghc",
            "GHC_JVM_EXE": str(self.exe),
            "GHC_JVM_TEST_COMPILER": str(self.exe),
            "GHC_JVM_PRODUCTION_BOOT_JAR": str(self.boot),
            "GHC_JVM_TEST_COMPILER_PROFILE": str(self.profile),
            "GHC_JVM_GHC_LIBDIR": str(self.root / "libdir"),
            "GHC_JVM_RTS_CLASSES": str(self.root / "rts"),
            "GHC_JVM_BCPROV_JAR": str(self.root / "bcprov.jar"),
            "GHC_JVM_NATIVE_DIR": str(self.root / "native"),
            "GHC_JVM_LICENSES_DIR": str(self.root / "licenses"),
            "GHC_JVM_USE_GHCD": "1",
            "GHC_JVM_RESIDENT_WORKER": "/stale/worker.sock",
            "PIXEL_TEST_COUNT": str(self.count),
        }
        env.update(overrides)
        return env

    def _args(self, **overrides):
        args = SimpleNamespace(
            target="temurin-jar",
            hc=str(SCRIPT_DIR / "ghc_testsuite_compiler_adapter.py"),
            dry_run=False)
        for key, value in overrides.items():
            setattr(args, key, value)
        return args

    def _argv(self, tail="Main.hs"):
        return [str(self.sandbox), "-f", str(self.profile), str(self.exe),
                "--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.boot), tail]

    def _count_lines(self):
        if not self.count.is_file():
            return 0
        return len(self.count.read_text(encoding="utf-8").splitlines())

    def _wait_count(self, expected, timeout=10.0):
        deadline = time.monotonic() + timeout
        while time.monotonic() < deadline:
            if self._count_lines() >= expected:
                return
            time.sleep(0.02)
        self.fail("fake worker did not start %d requests" % expected)

    def _open_raw(self, driver, recv_buf=None, **env_overrides):
        req_id = secrets.token_hex(16)
        env = {k: v for k, v in driver.items()
               if not k.startswith("GHC_JVM_PIXEL_")}
        env.update(env_overrides)
        payload = {
            "id": req_id,
            "epoch": driver[pixel_mod.CLIENT_EPOCH_ENV],
            "cwd": str(Path.cwd()),
            "args": self._argv()[4:],
            "env": env,
            "merged": False,
            "exe": str(self.exe),
            "profile": str(self.profile),
        }
        line = json.dumps(payload, sort_keys=True,
                          separators=(",", ":")).encode("utf-8") + b"\n"
        sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        if recv_buf is not None:
            sock.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, recv_buf)
        sock.settimeout(20.0)
        sock.connect(driver[pixel_mod.PIXEL_ENDPOINT_ENV])
        sock.sendall(line)
        return sock, req_id

    def test_positive_pool_roundtrip_merged_and_split(self):
        env = self._env()
        with pixel_mod.managed_pixel_pool(self._args(), env) as driver:
            self.assertTrue(Path(driver["GHC_JVM_PIXEL_ENDPOINT"])
                            .is_absolute())
            self.assertNotIn("GHC_JVM_PIXEL_DAEMON", driver)
            self.assertNotIn("GHC_JVM_PIXEL_EPOCH", driver)
            self.assertNotIn("GHC_JVM_PIXEL_SERVER", driver)
            # Older daemon/worker routing is preserved untouched.
            self.assertEqual(driver["GHC_JVM_USE_GHCD"], "1")
            self.assertEqual(driver["GHC_JVM_RESIDENT_WORKER"],
                             "/stale/worker.sock")
            split = pixel_mod.run_pixel_request(
                self._argv(), driver, merged=False)
            self.assertIsNotNone(split)
            self.assertEqual(split.returncode, 0)
            self.assertEqual(split.stdout, b"out:Main.hs")
            self.assertEqual(split.stderr, b"err-bytes")
            merged = pixel_mod.run_pixel_request(
                self._argv("FAILRC.hs"), driver, merged=True)
            self.assertIsNotNone(merged)
            self.assertEqual(merged.returncode, 3)
            self.assertEqual(merged.stdout, b"out:FAILRC.hs")
            self.assertEqual(merged.stderr, b"")
        self.assertEqual(env["GHC_JVM_PIXEL_ENDPOINT"], "/stale/old.sock")
        self.assertEqual(self._count_lines(), 2)

    def test_negative_disabled_dry_run_and_wrong_target(self):
        for label, args, overrides in (
            ("disabled", self._args(), {"GHC_JVM_PIXEL_DAEMON": "0"}),
            ("unset", self._args(), {"GHC_JVM_PIXEL_DAEMON": ""}),
            ("dry-run", self._args(dry_run=True), {}),
            ("wrong-target", self._args(target="temurin-ncg"), {}),
            ("wrong-hc", self._args(hc="/bin/ghc"), {}),
        ):
            with self.subTest(label=label):
                with pixel_mod.managed_pixel_pool(
                        args, self._env(**overrides)) as driver:
                    self.assertNotIn("GHC_JVM_PIXEL_ENDPOINT", driver)
                    self.assertIsNone(pixel_mod.run_pixel_request(
                        self._argv(), driver, merged=False))

    def test_negative_ineligible_argv_returns_none(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            self.assertIsNone(pixel_mod.run_pixel_request(
                self._argv()[1:], d, merged=False))
            self.assertIsNone(pixel_mod.run_pixel_request(
                [*self._argv(), "--daemon"], d, merged=False))
            self.assertIsNone(pixel_mod.run_pixel_request(
                self._argv(), d, merged="yes"))
            self.assertIsNone(pixel_mod.run_pixel_request(
                self._argv(), {"GHC_JVM_PIXEL_ENDPOINT": "relative.sock"},
                merged=False))
        self.assertEqual(self._count_lines(), 0)

    def test_route_identity_and_epoch_are_bound_before_submission(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            self.assertEqual(Path(d["GHC_JVM_PIXEL_ENDPOINT"]).parent.parent,
                             Path(tempfile.gettempdir()))
            for k, other in ((2, str(self.root / "different.sb")),
                             (3, str(self.root / "other/bin/ghc")),
                             (8, str(self.root / "other.jar"))):
                wrong = self._argv()
                wrong[k] = other
                with self.subTest(index=k), self.assertRaises(OSError):
                    pixel_mod.run_pixel_request(wrong, d, merged=False)
            for stale in ("", "1" * 64, "invalid"):
                changed = dict(d, GHC_JVM_PIXEL_CLIENT_EPOCH=stale)
                with self.subTest(epoch=stale), self.assertRaises(OSError):
                    pixel_mod.run_pixel_request(self._argv(), changed, False)
            self.assertEqual(self._count_lines(), 0)
            result = pixel_mod.run_pixel_request(self._argv(), d, False)
            self.assertEqual(result.stdout, b"out:Main.hs")
            self.assertEqual(self._count_lines(), 1)

    def test_ineligible_context_preserves_driver_exception(self):
        with self.assertRaisesRegex(ValueError, "driver failure"):
            with pixel_mod.managed_pixel_pool(
                    self._args(target="stock"), self._env()):
                raise ValueError("driver failure")

    def test_negative_epoch_drift_fails_closed_without_replay(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            ok = pixel_mod.run_pixel_request(
                self._argv(), d, merged=False)
            self.assertIsNotNone(ok)
            self.assertEqual(self._count_lines(), 1)
            self.boot.write_bytes(b"boot-drifted")
            with self.assertRaises(OSError):
                pixel_mod.run_pixel_request(
                    self._argv(), d, merged=False)
            self.assertEqual(self._count_lines(), 1)

    def test_negative_malformed_worker_discarded_and_replaced(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            bad = dict(d)
            bad["PIXEL_TEST_BAD"] = "1"
            with self.assertRaises(OSError):
                pixel_mod.run_pixel_request(
                    self._argv(), bad, merged=False)
            ok = pixel_mod.run_pixel_request(
                self._argv(), d, merged=True)
            self.assertIsNotNone(ok)
            self.assertEqual(ok.stdout, b"out:Main.hs")
            self.assertEqual(self._count_lines(), 2)

    def _restore_mtime(self, path, before):
        os.utime(path, ns=(before.st_atime_ns, before.st_mtime_ns))

    def test_regression_drift_during_compile_yields_no_partial_result(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            bad = dict(d)
            bad["PIXEL_TEST_DRIFT_AFTER"] = str(self.boot)
            with self.assertRaises(OSError):
                pixel_mod.run_pixel_request(self._argv(), bad, merged=False)
            self.assertEqual(self._count_lines(), 1)
            with self.assertRaises(OSError):
                pixel_mod.run_pixel_request(
                    self._argv(), d, merged=False)
            self.assertEqual(self._count_lines(), 1)

    def test_negative_same_size_restored_mtime_and_replacement_drift(self):
        for label in ("content", "replacement", "mode", "membership"):
            with self.subTest(label=label):
                with pixel_mod.managed_pixel_pool(
                        self._args(), self._env()) as d:
                    baseline = self._count_lines()
                    ok = pixel_mod.run_pixel_request(
                        self._argv(), d, merged=False)
                    self.assertIsNotNone(ok)
                    self.assertEqual(self._count_lines(), baseline + 1)
                    before = self.boot.stat()
                    if label == "content":
                        self.boot.write_bytes(b"boot-v2")
                        self._restore_mtime(self.boot, before)
                    elif label == "replacement":
                        tmp = self.root / "boot-replacement.jar"
                        tmp.write_bytes(self.boot.read_bytes())
                        os.replace(tmp, self.boot)
                        self._restore_mtime(self.boot, before)
                    elif label == "mode":
                        self.boot.chmod(0o600)
                    else:
                        _write(self.root, "libdir/new-entry", b"x\n")
                    with self.assertRaises(OSError):
                        pixel_mod.run_pixel_request(
                            self._argv(), d, merged=False)
                    self.assertEqual(self._count_lines(), baseline + 1)

    def test_negative_symlinked_libdir_retarget_identical_content(self):
        alt = self.root / "libdir-alt"
        for rel in ("settings", "package.conf.d/pkg.conf"):
            src = self.root / "libdir" / rel
            _write(alt, rel, src.read_bytes())
        link = self.root / "libdir-link"
        link.symlink_to(self.root / "libdir")
        env = self._env(GHC_JVM_GHC_LIBDIR=str(link))
        with pixel_mod.managed_pixel_pool(self._args(), env) as d:
            ok = pixel_mod.run_pixel_request(self._argv(), d, merged=False)
            self.assertIsNotNone(ok)
            link.unlink()
            link.symlink_to(alt)
            with self.assertRaises(OSError):
                pixel_mod.run_pixel_request(self._argv(), d, merged=False)
            self.assertEqual(self._count_lines(), 1)

    def test_negative_producer_sidecar_drift(self):
        sidecar = Path(str(self.boot) + ".producer-sha256")
        sidecar.write_bytes(b"ghc-jvm-link=3 abc\n")
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            ok = pixel_mod.run_pixel_request(self._argv(), d, merged=False)
            self.assertIsNotNone(ok)
            before = sidecar.stat()
            sidecar.write_bytes(b"ghc-jvm-link=3 xyz\n")
            self._restore_mtime(sidecar, before)
            with self.assertRaises(OSError):
                pixel_mod.run_pixel_request(self._argv(), d, merged=False)
            self.assertEqual(self._count_lines(), 1)

    def test_positive_prefix_boot_sidecar_and_validator_in_snapshot(self):
        import dataclasses
        binding = pixel_mod._resolve_binding(self._args(), self._env())
        self.assertIsNotNone(binding)
        prefix_boot = _write(self.root, "prefix-boot.jar", b"prefix-v1")
        sidecar = Path(str(prefix_boot) + ".producer-sha256")
        sidecar.write_bytes(b"ghc-jvm-link=3 pfx\n")
        bound = dataclasses.replace(binding, prefix_boot=str(prefix_boot))
        epoch, snapshot = pixel_mod._compute_epoch_snapshot(bound)
        self.assertRegex(epoch, r"^[0-9a-f]{64}$")
        labels = {record[0] for record in snapshot}
        self.assertIn("prefix-boot", labels)
        self.assertIn("sidecar:prefix-boot", labels)
        self.assertIn("code:production_boot_closure.py", labels)
        pixel_mod._validate_snapshot(bound, snapshot)
        before = prefix_boot.stat()
        prefix_boot.write_bytes(b"prefix-v2")
        self._restore_mtime(prefix_boot, before)
        with self.assertRaises(OSError):
            pixel_mod._validate_snapshot(bound, snapshot)

    def test_negative_oversize_request_never_submitted(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            huge = dict(d)
            huge["PIXEL_TEST_BIG"] = "x" * (pixel_mod.MAX_REQUEST_BYTES + 1)
            with self.assertRaises(OSError):
                pixel_mod.run_pixel_request(
                    self._argv(), huge, merged=False)
            self.assertEqual(self._count_lines(), 0)

    def test_regression_client_disconnect_cancels_active_worker(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            first, _first_id = self._open_raw(
                d, PIXEL_TEST_SLEEP="20")
            try:
                self._wait_count(1)
                second, _second_id = self._open_raw(
                    d, PIXEL_TEST_SLEEP="20")
                try:
                    self._wait_count(2)
                    first.close()
                    started = time.monotonic()
                    result = pixel_mod.run_pixel_request(
                        self._argv(), d, merged=False)
                    self.assertIsNotNone(result)
                    self.assertEqual(result.stdout, b"out:Main.hs")
                    self.assertLess(time.monotonic() - started, 8.0)
                finally:
                    second.close()
            finally:
                first.close()
        self.assertEqual(self._count_lines(), 3)

    def test_regression_client_disconnect_while_queued_never_runs(self):
        with pixel_mod.managed_pixel_pool(self._args(), self._env()) as d:
            first, _first_id = self._open_raw(
                d, PIXEL_TEST_SLEEP="20")
            second = queued = None
            queued_id = ""
            try:
                self._wait_count(1)
                second, _second_id = self._open_raw(
                    d, PIXEL_TEST_SLEEP="20")
                self._wait_count(2)
                queued, queued_id = self._open_raw(
                    d, PIXEL_TEST_SLEEP="20")
                queued.close()
                queued = None
                time.sleep(0.6)
                first.close()
                started = time.monotonic()
                result = pixel_mod.run_pixel_request(
                    self._argv(), d, merged=False)
                self.assertIsNotNone(result)
                self.assertEqual(result.stdout, b"out:Main.hs")
                self.assertLess(time.monotonic() - started, 8.0)
            finally:
                first.close()
                if second is not None:
                    second.close()
                if queued is not None:
                    queued.close()
        text = self.count.read_text(encoding="utf-8")
        self.assertEqual(len(text.splitlines()), 3)
        self.assertNotIn(queued_id, text)

    def test_regression_spawn_registered_before_ready_so_stop_kills_it(self):
        binding = pixel_mod._resolve_binding(self._args(), self._env())
        self.assertIsNotNone(binding)
        epoch, records = pixel_mod._compute_epoch_snapshot(binding)
        pool = pixel_mod._PixelPool(binding, self._env(), epoch, records)
        pool.start()
        initial = set(pool._workers)
        real_compute = pixel_mod._validate_snapshot
        entered = threading.Event()
        release = threading.Event()
        armed = threading.Event()

        def blocking(_binding, snapshot):
            if armed.is_set():
                entered.set()
                release.wait(timeout=10.0)
            return real_compute(_binding, snapshot)

        inflight = None
        registered = 0
        thread = threading.Thread(target=pool._replace_worker,
                                  daemon=True)
        try:
            pixel_mod._validate_snapshot = blocking
            armed.set()
            thread.start()
            self.assertTrue(entered.wait(timeout=10.0))
            with pool._lock:
                snapshot = list(pool._workers)
            registered = len(snapshot)
            new = [w for w in snapshot if w not in initial]
            inflight = new[0] if new else None
        finally:
            pixel_mod._validate_snapshot = real_compute
            release.set()
            pool.stop()
            thread.join(timeout=10.0)
        self.assertEqual(registered, 3)
        self.assertIsNotNone(inflight)
        self.assertIsNotNone(inflight.proc.poll())
        self.assertFalse(thread.is_alive())

    def test_positive_fd_reader_owns_dup_and_close_is_idempotent(self):
        read_fd, write_fd = os.pipe()
        reader = pixel_mod._FdReader(read_fd)
        os.close(read_fd)
        try:
            os.write(write_fd, b"hello\nworld")
            os.close(write_fd)
            write_fd = -1
            self.assertEqual(
                reader.readline(64, time.monotonic() + 5.0), b"hello\n")
            self.assertEqual(
                reader.read_exact(5, time.monotonic() + 5.0), b"world")
        finally:
            if write_fd >= 0:
                os.close(write_fd)
            reader.close()
        reader.close()
        with self.assertRaises(OSError):
            reader.readline(64, time.monotonic() + 5.0)

    def test_deadline_for_a_peer_that_never_drains_the_frame(self):
        # select() only promises some space. A large blocking write can
        # sleep past its deadline while the peer keeps the socket open.
        writer, reader = socket.socketpair()
        with writer, reader:
            writer.setsockopt(socket.SOL_SOCKET, socket.SO_SNDBUF, 8192)
            pixel_mod._write_all(writer.fileno(), b"yes", time.monotonic() + 2)
            self.assertEqual(reader.recv(3), b"yes")
            timer = threading.Timer(2.0, reader.close)
            timer.start()
            try:
                with self.assertRaisesRegex(OSError, "timed out"):
                    pixel_mod._write_all(writer.fileno(), b"x" * 1048576,
                                         time.monotonic() + 0.1)
            finally:
                timer.cancel()
                timer.join(3)
            self.assertGreater(reader.fileno(), -1)

    def test_regression_partial_reply_never_appends_error_frame(self):
        # Deterministically simulate a slow reader exhausting the
        # reply-write deadline mid-frame: the first result-frame
        # write lands 100 bytes and then fails.  The broker must
        # close without appending a pixel-error frame (the client
        # would count those bytes as stdout/stderr body).
        real_write = pixel_mod._write_all
        state = {"sabotaged": False}

        def flaky_write(fd, data, deadline, cancel_fd=None):
            if not state["sabotaged"] and \
                    data[:14] == b"pixel-result-v":
                state["sabotaged"] = True
                real_write(fd, data[:100], deadline, cancel_fd)
                raise OSError("pixel daemon: timed out writing worker")
            return real_write(fd, data, deadline, cancel_fd)

        pixel_mod._write_all = flaky_write
        try:
            with pixel_mod.managed_pixel_pool(
                    self._args(), self._env()) as d:
                sock, req_id = self._open_raw(d)
                try:
                    data = b""
                    while True:
                        chunk = sock.recv(65536)
                        if not chunk:
                            break
                        data += chunk
                finally:
                    sock.close()
        finally:
            pixel_mod._write_all = real_write
        self.assertTrue(state["sabotaged"])
        self.assertEqual(len(data), 100)
        self.assertTrue(data.startswith(
            b"pixel-result-v1 " + req_id.encode("ascii") + b" "))
        self.assertNotIn(b"pixel-error-v1", data)


if __name__ == "__main__":
    unittest.main()
