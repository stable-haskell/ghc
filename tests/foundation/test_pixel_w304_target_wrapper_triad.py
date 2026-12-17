#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad w304: wrapper exit codes, +RTS/GHCRTS forwarding, env parity.

Regression: malformed pinned-RTS options (T9839_01 ``-T-s``,
rtsflags001 ``-H0m``) and T20006 ``--eventlog-flush-interval=1``
died as exit-2 UNSUPPORTED instead of the native exit-1 usage
banner / a dropped unobservable interval; nonempty GHCRTS
(T12870g/h) was blanket-refused although its supported tokens
translate exactly like a command-line bracket.
Positive: T12870a bracket/``--RTS`` passthrough, GHCRTS tokens
mapped to launch properties with command-line precedence, guest
env parity (LANG/GHCRTS kept, injection stripped), execve argv0.
Negative: unsupported-but-valid controls (-N4, in-range -H,
bare --eventlog-flush-interval, GHCRTS -T) still refuse exit 2.
"""
import io, os, sys, tempfile, unittest, zipfile
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_target_wrapper as w  # noqa: E402

MANIFEST = (b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n"
            b"Enable-Native-Access: ALL-UNNAMED\r\n\r\n")

class ExecSentinel(RuntimeError):
    pass

class Harness:
    def __init__(self, root_name="T9839_01"):
        self.td = tempfile.TemporaryDirectory(); self.root = Path(self.td.name)
        for rel, data, exe in (
            ("bin/jvm-unknown-java25-ghc", b"\x7fELF\x02" + b"\0" * 32, True),
            ("jdk/bin/java", b"", True),
            ("jdk/release", b'JAVA_VERSION="25.0.3"\n', False),
            ("runtime.sb", b"(version 1)\n", False),
        ):
            p = self.root / rel; p.parent.mkdir(parents=True, exist_ok=True)
            p.write_bytes(data)
            if exe: p.chmod(0o755)
        (self.root / "libexec/ghc-jvm").mkdir(parents=True)
        (self.root / "libexec/ghc-jvm/jdk-home.txt").write_text(str(self.root / "jdk"))
        self.target = self.root / root_name
        with zipfile.ZipFile(self.target, "w") as z:
            z.writestr("META-INF/MANIFEST.MF", MANIFEST)
        self.env = {w.COMPILER_ENV: str(self.root / "bin/jvm-unknown-java25-ghc"),
                    w.PROFILE_ENV: str(self.root / "runtime.sb"),
                    "PATH": "/usr/bin:/bin", "LANG": "C.UTF-8"}
    def cleanup(self): self.td.cleanup()
    def run_main(self, args, env_extra=None):
        order, seen = [], {}
        def fake_execve(path, argv, env):
            order.append("execve"); seen.update(path=path, argv=list(argv), env=dict(env))
            raise ExecSentinel
        env = {**self.env, **(env_extra or {})}
        err = io.StringIO()
        with mock.patch.object(w.os, "execve", fake_execve), \
             mock.patch.object(w, "restore_python_signals",
                               lambda: order.append("restore")), \
             redirect_stderr(err):
            try:
                rc = w.main([str(self.target), *args], env)
            except ExecSentinel:
                rc = "exec"
        return rc, err.getvalue(), seen, order

class W304(unittest.TestCase):
    def setUp(self):
        self.h = Harness(); self.addCleanup(self.h.cleanup)

    def test_regression_malformed_rts_exit1_native_banner(self):
        rc, err, seen, _ = self.h.run_main(["+RTS", "-T-s"])
        self.assertEqual(rc, 1)
        self.assertEqual(err, "T9839_01: flag -T given an argument "
                              "when none was expected: -T-s\n")
        self.assertEqual(seen, {})
        h2 = Harness("rtsflags001"); self.addCleanup(h2.cleanup)
        rc, err, _, _ = h2.run_main(["+RTS", "-H0m", "-RTS"])
        self.assertEqual(rc, 1)
        self.assertEqual(err, "rtsflags001: error in RTS option -H0m: size "
                              "outside allowed range (4096 - 18446744073709551615)\n")

    def test_regression_eventlog_interval_and_ghcrts_refused_before(self):
        opts, rest = w.translate_rts_args(["+RTS", "--eventlog-flush-interval=1"])
        self.assertEqual((opts, rest), ([], []))
        rc, err, seen, _ = self.h.run_main(
            ["+RTS", "--eventlog-flush-interval=1", "-RTS"])
        self.assertEqual(rc, "exec"); self.assertIn("-jar", seen["argv"])
        self.assertEqual(w.translate_ghcrts_args({"GHCRTS": "-G7 -K1m"}),
                         ["-Dghcjvm.rts.stackLimit=131072"])

    def test_positive_t12870a_passthrough_and_exec_shape(self):
        args = ["+RTS", "-G2", "-RTS", "arg1", "--RTS", "+RTS", "arg2"]
        self.assertEqual(w.translate_rts_args(args), ([], ["arg1", "+RTS", "arg2"]))
        rc, _, seen, order = self.h.run_main(args)
        self.assertEqual(rc, "exec")
        self.assertEqual(order, ["restore", "execve"])
        self.assertEqual(seen["path"], w.SANDBOX_EXEC)
        self.assertEqual(seen["argv"][seen["argv"].index("-jar"):],
                         ["-jar", str(self.h.target), "arg1", "+RTS", "arg2"])

    def test_positive_ghcrts_precedence_and_env_parity(self):
        rc, _, seen, _ = self.h.run_main(
            ["+RTS", "-K2m", "-RTS"],
            {"GHCRTS": "-G7 -K1m", "JAVA_TOOL_OPTIONS": "-Xmx1g"})
        self.assertEqual(rc, "exec")
        self.assertEqual([a for a in seen["argv"]
                          if a.startswith("-Dghcjvm.rts.stackLimit")],
                         ["-Dghcjvm.rts.stackLimit=262144"])
        self.assertEqual(seen["env"]["GHCRTS"], "-G7 -K1m")
        self.assertEqual(seen["env"]["LANG"], "C.UTF-8")
        self.assertNotIn("JAVA_TOOL_OPTIONS", seen["env"])

    def test_negative_unsupported_valid_controls_still_refuse2(self):
        for args, extra in ((["+RTS", "--eventlog-flush-interval"], None),
                            (["+RTS", "-N4", "-RTS"], None),
                            (["+RTS", "-H4k", "-RTS"], None),
                            ([], {"GHCRTS": "-T"}),
                            ([""], None)):
            with self.subTest(args=args, extra=extra):
                rc, err, seen, _ = self.h.run_main(args, extra)
                self.assertEqual(rc, 2); self.assertIn("UNSUPPORTED", err)
                self.assertEqual(seen, {})
        rc, err, _, _ = self.h.run_main(["+RTS", "--eventlog-flush-interval=abc"])
        self.assertEqual(rc, 1)
        self.assertEqual(err, "T9839_01: bad value for "
                              "--eventlog-flush-interval\n")

if __name__ == "__main__":
    unittest.main()
