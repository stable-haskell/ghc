#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w276): resident socket speed + wrapper JAR scan.
Regression: socket recv re-joined all chunks per recv (O(n^2)); a
legacy env=None request omitted ``env`` so the persistent worker used
its spawn-env closure pair on later closure-free compiles (docs leak);
wrapper main opened the target ZIP twice (manifest + marker gates).
(+): multi-chunk response verbatim; pair rides always (verbatim then
explicit blanks); -package argv rides socket, staged skips it; main
opens JAR once, launches -Xmx4g, +RTS -K mapped, -N2 dropped, marker
armed. (-): duplicate -K, under-floor heap (no exec), oversized
socket response, bad-marker JAR refuse. Stdlib only."""
from __future__ import annotations
import json, socket, sys, tempfile, threading, unittest, zipfile
from pathlib import Path
from unittest import mock
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_target_wrapper as wrapper
DOCS, JAR = adapter.EXTRA_CLOSURE_DOCS_ENV, adapter.EXTRA_CLOSURE_JAR_ENV
TARGET = adapter.InstalledTarget(Path("/tmp/p/bin/j"), Path("/tmp/p"),
                                 Path("/tmp/jdk"), "9.14", "a" * 64,
                                 "b" * 64, "25")
MANIFEST = (b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n"
            b"Enable-Native-Access: ALL-UNNAMED\r\n\r\n")
def _jar(path, marker):
    with zipfile.ZipFile(path, "w") as z:
        z.writestr("META-INF/MANIFEST.MF", MANIFEST)
        if marker is not None:
            z.writestr(wrapper.PRIM_BOUNDS_MARKER, marker)
    return path
class SocketTriad(unittest.TestCase):
    def _serve(self, replies):
        seen = []
        tmp = tempfile.TemporaryDirectory(prefix="w276-")
        self.addCleanup(tmp.cleanup)
        path = str(Path(tmp.name) / "w.sock")
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        srv.bind(path); srv.listen(8)
        def run():
            for reply in replies:
                conn, _ = srv.accept()
                buf = b""
                while b"\n" not in buf:
                    data = conn.recv(65536)
                    if not data:
                        break
                    buf += data
                seen.append(json.loads(buf.split(b"\n")[0]))
                body = (json.dumps(reply) + "\n").encode()
                for i in range(0, len(body), 997):
                    conn.sendall(body[i:i + 997])
                conn.close()
            srv.close()
        t = threading.Thread(target=run, daemon=True); t.start()
        self.addCleanup(t.join, 10)
        return path, seen
    def _ask(self, path, env, argv=None):
        return adapter._run_via_resident_socket(path, argv or ["Main.hs"],
                                                "/tmp", 5000, env)
    def test_regression_multichunk_response_and_blank_pair(self):
        big = "x" * 200_000
        path, seen = self._serve([{"rc": 0, "stdout": big, "stderr": "e"},
                                  {"rc": 3, "stdout": "", "stderr": ""},
                                  {"rc": 0, "stdout": "", "stderr": ""}])
        env = {DOCS: "/docs", JAR: "/c.jar"}
        self.assertEqual(self._ask(path, env, ["Main.hs", "-package", "text"]),
                         (0, big, "e"))
        self.assertEqual(self._ask(path, None), (3, "", ""))
        self.assertEqual(self._ask(path, {}), (0, "", ""))
        self.assertEqual(seen[0]["env"], env)
        self.assertEqual(seen[0]["argv"], ["Main.hs", "-package", "text"])
        for later in seen[1:]:
            self.assertEqual(later["env"], {DOCS: "", JAR: ""})
    def test_positive_staged_compile_skips_socket(self):
        calls = []
        clean = {adapter.RESIDENT_WORKER_ENV: "/tmp/w276.sock",
                 adapter.pkg_compat.STAGED_PACKAGES_ENV: "text"}
        with mock.patch.object(adapter, "_run_via_resident_socket",
                               lambda *a: calls.append(a) or (0, "s", "")), \
             mock.patch.object(adapter, "_run_via_one_shot_worker",
                               return_value=(0, "oneshot", "")):
            out = adapter.maybe_run_via_resident_worker(
                ["Main.hs", "-package", "text"], clean, TARGET)
        self.assertEqual((out, calls), ((0, "oneshot", ""), []))
    def test_negative_oversized_response_errors(self):
        path, _ = self._serve([{"rc": 0, "stdout": "y" * 5000, "stderr": ""}])
        with mock.patch.object(adapter,
                               "RESIDENT_WORKER_SOCKET_MAX_RESPONSE_BYTES",
                               1024):
            with self.assertRaises(adapter._SocketWorkerError):
                self._ask(path, {})
class WrapperScanTriad(unittest.TestCase):
    def _main_argv(self, jar, args):
        opens, real = [], zipfile.ZipFile
        def counting(*a, **k):
            opens.append(a)
            return real(*a, **k)
        with mock.patch.object(wrapper, "resolve_java",
                               return_value="/fake/java"), \
             mock.patch.object(wrapper, "runtime_profile",
                               return_value="/fake/profile.sb"), \
             mock.patch.object(wrapper.zipfile, "ZipFile", counting), \
             mock.patch("os.execve") as execve:
            execve.side_effect = RuntimeError("stop")
            with self.assertRaises(RuntimeError):
                wrapper.main([str(jar), *args], {"PATH": "/usr/bin:/bin"})
        return execve.call_args[0][1], opens
    def test_regression_single_open_rts_heap_marker(self):
        with tempfile.TemporaryDirectory(prefix="w276-") as td:
            jar = _jar(Path(td) / "t.jar", wrapper.PRIM_BOUNDS_MARKER_BYTES)
            argv, opens = self._main_argv(jar, ["+RTS", "-K8k", "-N2", "-RTS",
                                                "hello"])
        self.assertEqual(len(opens), 1)
        self.assertIn("-Xmx4g", argv)
        self.assertIn("-Dghcjvm.rts.stackLimit=1024", argv)
        self.assertIn(wrapper.PRIM_BOUNDS_PROPERTY, argv)
        self.assertNotIn("-N2", argv)
        self.assertEqual(argv[-1], "hello")
    def test_negative_duplicate_k_bad_marker_underfloor(self):
        with self.assertRaises(wrapper.Refused):
            wrapper.translate_rts_args(
                ["+RTS", "-K8k", "-RTS", "+RTS", "-K8k", "-RTS"])
        with tempfile.TemporaryDirectory(prefix="w276-") as td:
            bad = _jar(Path(td) / "bad.jar", b"wrong\n")
            with self.assertRaises(wrapper.Refused):
                wrapper.prim_bounds_jvm_opts(str(bad))
            wrapper.check_target(str(bad))  # manifest gate ignores marker
            good = _jar(Path(td) / "ok.jar", None)
            with mock.patch.object(wrapper, "resolve_java",
                                   return_value="/fake/java"), \
                 mock.patch.object(wrapper, "runtime_profile",
                                   return_value="/fake/profile.sb"), \
                 mock.patch("os.execve") as execve:
                rc = wrapper.main([str(good)],
                                  {"PATH": "/bin",
                                   wrapper.TARGET_JVM_HEAP_ENV: "-Xmx1g"})
            self.assertEqual((rc, execve.call_count), (2, 0))
if __name__ == "__main__":
    unittest.main()
