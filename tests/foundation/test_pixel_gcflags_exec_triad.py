#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: ``GHC.RTS.Flags.getGCFlags`` reads, live.

Regression: the defining module was previously deferred out of
the closure, so any program reading ``generations``/``maxStkSize``
(T12870g/h, stack004 shapes) refused at compile time with
``production-rts: unknown import (base-4.22.0.0, GHC.RTS.Flags, ...)``
and no jar existed to run.  This probe now compiles through the
installed unified compiler and prints both fields; every leg below
runs that real jar (and, where pinned, the native oracle binary).

Positive: ``+RTS -K32m -G4`` reads generations=4 and
maxStkSize=4194304 (32 MiB in 8-byte words, the pinned unit);
``+RTS -K0`` reads maxStkSize=0 (the stack004 spelling);
``+RTS -G1`` reads generations=1; no bracket reads the pinned
default generations=2.  Unset maxStkSize is target-defined (0, the
pinned no-limit spelling; the native default is 80% of RAM), so
parity with the native oracle is asserted only under explicit
``-K``/``-G`` and for generations.

Negative: ``-G0``, ``-Gabc``, bare ``-G``, ``-K32x``, bare ``-K``
and ``-K-1`` refuse before main with a nonzero exit, empty stdout
and the offending token named on stderr; the native oracle also
refuses ``-G0`` nonzero.  Skipped (never faked) when the installed
fixture assets are absent; the native legs skip without PINNED_GHC.
"""
from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

PROBE = (
    "module Main where\n"
    "import GHC.RTS.Flags (getGCFlags, generations, maxStkSize)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  f <- getGCFlags\n"
    '  putStrLn ("generations=" ++ show (generations f))\n'
    '  putStrLn ("maxStkSize=" ++ show (maxStkSize f))\n'
)
# 32 MiB / 8-byte word = 4194304 words (pinned GC_FLAGS unit).
K32M_WORDS = 32 * 1024 * 1024 // 8
MALFORMED = [("-G0",), ("-Gabc",), ("-G",), ("-K32x",), ("-K",), ("-K-1",)]


def _native_ghc() -> Path | None:
    for name in ("GHC_JVM_NATIVE_GHC", "PINNED_GHC"):
        value = os.environ.get(name)
        if value and Path(value).is_file():
            return Path(value)
    return None


class GcFlagsExecTriad(InstalledCompilerFixture):
    """Installed-compiler proof of getGCFlags -K/-G reads."""

    @classmethod
    def setUpClass(cls):
        super().setUpClass()
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            raise unittest.SkipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the combined Pixel archive")
        land = cls.cwd / "gcflags-probe"
        land.mkdir()
        (land / "Main.hs").write_text(PROBE, encoding="utf-8")
        argv = [str(cls.ghc), "--make", "--target=jvm",
                "--rts-abi=production", "--boot-jar",
                str(boot), "-rtsopts", "--entry", "main",
                "-o", "out.jar", "Main.hs"]
        res = subprocess.run(argv, cwd=land, env=cls.child,
                             capture_output=True, timeout=900)
        if res.returncode != 0:
            raise AssertionError(
                "gcflags probe refused: "
                + res.stderr[-2000:].decode("utf-8", "replace"))
        cls.jar = land / "out.jar"
        if not cls.jar.is_file():
            raise AssertionError("gcflags probe left no jar")

    def _run_exact(self, args, expected: bytes):
        res = self.run_jar(self.jar, *args)
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, expected, b""), res.stderr[-1000:])
        return res

    def test_regression_probe_compiles_and_reads_defaults(self):
        # Pre-fix this program refused at compile (unknown import);
        # setUpClass compiling it is half the regression.  Default
        # generations is the pinned 2 on both targets; unset
        # maxStkSize is the target-defined 0 (no-limit spelling).
        self._run_exact((), b"generations=2\nmaxStkSize=0\n")

    def test_positive_k32m_and_g4_reads(self):
        self._run_exact(("+RTS", "-K32m", "-G4", "-RTS"),
                        f"generations=4\nmaxStkSize={K32M_WORDS}\n".encode())

    def test_positive_k0_and_g1_reads(self):
        # stack004 shape (-K0 == 0) plus the minimum legal -G.
        self._run_exact(("+RTS", "-K0", "-G1", "-RTS"),
                        b"generations=1\nmaxStkSize=0\n")

    def test_negative_unavailable_trace_layout_is_not_a_gc_read(self):
        land = self.workdir("unavailable-trace-flags")
        (land / "Main.hs").write_text(
            "module Main where\n"
            "import GHC.RTS.Flags (getTraceFlags)\n"
            "main = getTraceFlags >> pure ()\n", encoding="utf-8")
        result = self.compile(self.ghc, [
            "--make", "--target=jvm", "--rts-abi=production",
            "--boot-jar", os.environ["GHC_JVM_TESTSUITE_BOOT_JAR"],
            "--entry", "main", "-o", "out.jar", "Main.hs"], "out.jar", land, ok=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertIn(b"getTraceFlags", result.stderr)
        self.assertIn(b"higher-order argument lane unknown for unbound variable getTraceFlags",
                      result.stderr)
        self.assertFalse((land / "out.jar").exists())

    def test_negative_malformed_flags_refuse_before_main(self):
        for (tok,) in MALFORMED:
            with self.subTest(tok=tok):
                res = self.run_jar(self.jar, "+RTS", tok, "-RTS")
                self.assertNotEqual(res.returncode, 0, res.stdout)
                self.assertEqual(res.stdout, b"", res.stderr[-500:])
                self.assertIn(tok.encode(), res.stderr)

    def test_positive_native_oracle_agrees_on_explicit_flags(self):
        native = _native_ghc()
        if native is None:
            raise unittest.SkipTest("set PINNED_GHC to the native oracle")
        land = self.workdir("gcflags-native")
        (land / "Main.hs").write_text(PROBE, encoding="utf-8")
        res = subprocess.run([str(native), "-rtsopts", "Main.hs", "-o", "probe"],
                             cwd=land, capture_output=True, timeout=600)
        self.assertEqual(res.returncode, 0, res.stderr[-1000:])
        exe = str(land / "probe")
        for args in (("+RTS", "-K32m", "-G4", "-RTS"),
                     ("+RTS", "-K0", "-RTS"),
                     ("+RTS", "-G1", "-K32m", "-RTS")):
            with self.subTest(args=args):
                got = self.run_program([exe, *args])
                want = self.run_jar(self.jar, *args)
                self.assertEqual(got.returncode, 0, got.stderr[-500:])
                self.assertEqual((want.returncode, want.stdout),
                                 (0, got.stdout), want.stderr[-500:])
        bad = self.run_program([exe, "+RTS", "-G0", "-RTS"])
        self.assertNotEqual(bad.returncode, 0, bad.stdout)


if __name__ == "__main__":
    unittest.main()
