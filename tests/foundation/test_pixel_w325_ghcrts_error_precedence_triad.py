#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad w325: GHCRTS error precedence over the command line.

Regression: pinned ``setupRtsFlags`` runs ``procRtsOpts`` on
GHCRTS before the command line, so a GHCRTS error wins over
any command-line RTS error. The wrapper translated the
command line first, inverting the exit kind (1 vs 2) and the
reported token when both sources were bad.
Positive: valid GHCRTS still applies and a valid command
line still overrides it per launch property.
Negative: bad GHCRTS tokens still fail closed even when a
valid command line would override the same property; the
allowlist is unchanged.
"""
import io, sys, tempfile, unittest, zipfile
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
    def __init__(self):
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
        self.target = self.root / "T9839_01"
        with zipfile.ZipFile(self.target, "w") as z:
            z.writestr("META-INF/MANIFEST.MF", MANIFEST)
        self.env = {w.COMPILER_ENV: str(self.root / "bin/jvm-unknown-java25-ghc"),
                    w.PROFILE_ENV: str(self.root / "runtime.sb"),
                    "PATH": "/usr/bin:/bin", "LANG": "C.UTF-8"}
    def cleanup(self): self.td.cleanup()
    def run_main(self, args, env_extra=None):
        seen = {}
        def fake_execve(path, argv, env):
            seen.update(path=path, argv=list(argv), env=dict(env))
            raise ExecSentinel
        env = {**self.env, **(env_extra or {})}
        err = io.StringIO()
        with mock.patch.object(w.os, "execve", fake_execve), \
             mock.patch.object(w, "restore_python_signals", lambda: None), \
             redirect_stderr(err):
            try:
                rc = w.main([str(self.target), *args], env)
            except ExecSentinel:
                rc = "exec"
        return rc, err.getvalue(), seen

class W325(unittest.TestCase):
    def setUp(self):
        self.h = Harness(); self.addCleanup(self.h.cleanup)

    def test_regression_ghcrts_refused_beats_cmdline_usage(self):
        # GHCRTS=-T refuses (exit 2); cmdline -T-s is a usage
        # error (exit 1). Pinned order reports GHCRTS first.
        rc, err, seen = self.h.run_main(
            ["+RTS", "-T-s", "-RTS"], {"GHCRTS": "-T"})
        self.assertEqual(rc, 2)
        self.assertIn("effective -T control is unsupported", err)
        self.assertNotIn("-T-s", err)
        self.assertEqual(seen, {})

    def test_regression_ghcrts_usage_beats_cmdline_refused(self):
        # GHCRTS=-T-s is a usage error (exit 1); cmdline -N4
        # refuses (exit 2). Pinned order reports GHCRTS first.
        rc, err, seen = self.h.run_main(
            ["+RTS", "-N4", "-RTS"], {"GHCRTS": "-T-s"})
        self.assertEqual(rc, 1)
        self.assertEqual(err, "T9839_01: flag -T given an argument "
                              "when none was expected: -T-s\n")
        self.assertEqual(seen, {})

    def test_positive_ghcrts_valid_and_cmdline_overrides(self):
        rc, _, seen = self.h.run_main(
            ["+RTS", "-K2m", "-RTS"], {"GHCRTS": "-G7 -K1m"})
        self.assertEqual(rc, "exec")
        self.assertEqual([a for a in seen["argv"]
                          if a.startswith("-Dghcjvm.rts.stackLimit")],
                         ["-Dghcjvm.rts.stackLimit=262144"])
        rc, _, seen = self.h.run_main(["arg1"], {"GHCRTS": "-K1m"})
        self.assertEqual(rc, "exec")
        self.assertEqual([a for a in seen["argv"]
                          if a.startswith("-Dghcjvm.rts.stackLimit")],
                         ["-Dghcjvm.rts.stackLimit=131072"])
        self.assertEqual(seen["argv"][seen["argv"].index("-jar"):],
                         ["-jar", str(self.h.target), "arg1"])
        self.assertEqual(
            w._rts_opts_for_invocation(
                {"GHCRTS": "-K1m"}, ["+RTS", "-K2m", "-RTS", "x"]),
            (["-Dghcjvm.rts.stackLimit=262144"], ["x"]))

    def test_negative_bad_ghcrts_fails_closed_despite_override(self):
        for ghcrts, fragment in (
                ("-T", "effective -T control is unsupported"),
                ("-K0", "effective -K0 control is unsupported"),
                ("+RTS -K1m", "GHCRTS bracket markers")):
            with self.subTest(ghcrts=ghcrts):
                rc, err, seen = self.h.run_main(
                    ["+RTS", "-K1m", "-RTS"], {"GHCRTS": ghcrts})
                self.assertEqual(rc, 2)
                self.assertIn(fragment, err)
                self.assertEqual(seen, {})
        rc, err, seen = self.h.run_main([], {"GHCRTS": "-T-s"})
        self.assertEqual(rc, 1)
        self.assertEqual(err, "T9839_01: flag -T given an argument "
                              "when none was expected: -T-s\n")
        self.assertEqual(seen, {})
        with self.assertRaises(w.Refused) as cm:
            w._rts_opts_for_invocation(
                {"GHCRTS": "-T"}, ["+RTS", "-T-s", "-RTS"])
        self.assertNotIn("-T-s", str(cm.exception))

if __name__ == "__main__":
    unittest.main()
