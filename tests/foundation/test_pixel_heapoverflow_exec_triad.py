#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: guest ``overflow1`` heap-overflow exit, end to end.

Regression: upstream ``rts/overflow1`` (``newByteArray# (maxInt# -# 10#)``,
staged byte-identical from the env-resolved pinned corpus) must die with
the pinned testsuite shape ``exit_code(251)`` (``rts/all.T``) and the
exact oracle stderr ``overflow1: Out of memory\\n\\n``.  Pre-fix
(``e2dd42f87``) this faulted with exit 4 and duplicate ``ghc-jvm: fault:``
lines; only a typed pre-allocation capacity refusal may map to 251
(``2c6bb4093``).  The jar is named ``overflow1.jar`` so the JVM program
name (jar basename, ``Main.jarBase``) reproduces the native prefix
exactly; the native oracle binary carries the same name and shape.

Positive (+): a small legal byte-array allocation on the same charged
lane -- write four bytes, read them back mutable, freeze, and index the
frozen array -- prints exactly ``65\\n66\\n67\\n68\\n68\\n`` on both JVMs
and under the native oracle.  The T4442 ``runRW#`` primop skeleton is
copied at the same shape; no large allocation is ever attempted.

Negative (-): reading index 16 of an 8-byte array is an invalid index,
not an allocation overflow: it must fail closed as a plain fault
(exit 4, empty stdout, a ``fault`` line, never ``Out of memory`` and
never 251) on both JVMs, with no host memory pressure.  Native GHC does
not bounds-check this primop, so the negative leg is JVM-only by
construction; the Java-level index refusal itself is pinned by
``HeapOverflowAllocCheck``.

Runs use the established fixture bounds: ``-Xverify:all -Xmx256m``
under the fixture sandbox (``run_program``, 120 s), on both pinned
JVMs (Temurin and GraalVM via ``differential_tools``).  Skipped (never
faked) when the env-resolved corpus or installed assets are absent.
"""
from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

OVERFLOW1_STDERR = b"overflow1: Out of memory\n\n"
POSITIVE_STDOUT = b"65\n66\n67\n68\n68\n"

POSITIVE = """{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Word (Word8 (W8#))

main :: IO ()
main = runRW# (\\s0# -> let
    (# s1#, marr# #) = newByteArray# 16# s0#
    s2# = writeWord8Array# marr# 0# (wordToWord8# 65##) s1#
    s3# = writeWord8Array# marr# 1# (wordToWord8# 66##) s2#
    s4# = writeWord8Array# marr# 2# (wordToWord8# 67##) s3#
    s5# = writeWord8Array# marr# 3# (wordToWord8# 68##) s4#
    (# s6#, b0# #) = readWord8Array# marr# 0# s5#
    (# s7#, b1# #) = readWord8Array# marr# 1# s6#
    (# s8#, b2# #) = readWord8Array# marr# 2# s7#
    (# s9#, b3# #) = readWord8Array# marr# 3# s8#
    (# s10#, arr# #) = unsafeFreezeByteArray# marr# s9#
    frozen3# = indexWord8Array# arr# 3#
  in do
       print (W8# b0#)
       print (W8# b1#)
       print (W8# b2#)
       print (W8# b3#)
       print (W8# frozen3#)
  )
"""

NEGATIVE = """{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.Word (Word8 (W8#))

main :: IO ()
main = runRW# (\\s0# -> let
    (# s1#, marr# #) = newByteArray# 8# s0#
    s2# = writeWord8Array# marr# 0# (wordToWord8# 65##) s1#
    (# s3#, wild# #) = readWord8Array# marr# 16# s2#
  in do
       print (W8# wild#)
  )
"""


def _corpus() -> Path | None:
    for name in ("GHC_SRC", "GHC_PINNED_SRC"):
        value = os.environ.get(name)
        if value:
            return Path(value)
    return None


class HeapOverflowExecTriad(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        corpus = _corpus()
        if corpus is None:
            raise unittest.SkipTest(
                "need env-resolved GHC_SRC/GHC_PINNED_SRC corpus")
        rts_dir = corpus / "testsuite/tests/rts"
        cls.overflow1_hs = (rts_dir / "overflow1.hs").read_bytes()
        cls.overflow1_stderr = (rts_dir / "overflow1.stderr").read_bytes()
        if not cls.overflow1_hs or cls.overflow1_stderr != OVERFLOW1_STDERR:
            raise unittest.SkipTest("pinned overflow1 corpus incomplete or drifted")
        super().setUpClass()
        cls.native_ghc, temurin, graal = cls.differential_tools()
        cls.vms = (temurin, graal)

    def _build(self, name, filename, data: bytes, out: str):
        land = self.workdir(name)
        (land / filename).write_bytes(data)
        args = ["--make", "--target=jvm", "--rts-abi=production",
                "--boot-jar", str(self.libexec / "boot.jar"),
                "--entry", "main", "-o", out, filename]
        self.compile(self.ghc, args, out, land)
        return land, land / out

    def _run_both_jvms(self, jar):
        results = []
        for java in self.vms:
            cmd = [str(java), "-Xverify:all", "-Xmx256m",
                   "--enable-native-access=ALL-UNNAMED",
                   f"-Djava.io.tmpdir={self.cwd}",
                   "-XX:ActiveProcessorCount=2", "-XX:-UsePerfData",
                   "-jar", str(jar)]
            results.append((java, self.run_program(cmd)))
        return results

    def _native(self, land, filename, out_name):
        native = land / out_name
        comp = subprocess.run(
            [str(self.native_ghc), "-o", str(native), filename],
            cwd=land, timeout=300, capture_output=True, env=dict(os.environ))
        self.assertEqual(comp.returncode, 0, comp.stderr[-2000:])
        return self.run_program([str(native)])

    def test_regression_overflow1_exact_raw_exit_251(self):
        self.assertEqual(self.overflow1_stderr, OVERFLOW1_STDERR)
        land, jar = self._build("overflow1", "overflow1.hs",
                                self.overflow1_hs, "overflow1.jar")
        for java, res in self._run_both_jvms(jar):
            self.assertEqual(
                (res.returncode, res.stdout, res.stderr),
                (251, b"", OVERFLOW1_STDERR),
                f"{java}: rc={res.returncode} stderr={res.stderr[-1000:]!r}")
        res = self._native(land, "overflow1.hs", "overflow1")
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (251, b"", OVERFLOW1_STDERR), res.stderr[-1000:])

    def test_positive_legal_byte_array_allocation_read_write(self):
        land, jar = self._build("positive", "Main.hs",
                                POSITIVE.encode(), "app.jar")
        for java, res in self._run_both_jvms(jar):
            self.assertEqual(
                (res.returncode, res.stdout, res.stderr),
                (0, POSITIVE_STDOUT, b""),
                f"{java}: rc={res.returncode} stderr={res.stderr[-1000:]!r}")
        res = self._native(land, "Main.hs", "native_app")
        self.assertEqual((res.returncode, res.stdout, res.stderr),
                         (0, POSITIVE_STDOUT, b""), res.stderr[-1000:])

    def test_negative_invalid_index_fails_closed_not_251(self):
        _land, jar = self._build("negative", "Main.hs",
                                 NEGATIVE.encode(), "app.jar")
        for java, res in self._run_both_jvms(jar):
            self.assertEqual(res.returncode, 4,
                             f"{java}: rc={res.returncode} {res.stderr[-1000:]!r}")
            self.assertEqual(res.stdout, b"", f"{java}: {res.stdout!r}")
            self.assertIn(b"fault", res.stderr, f"{java}: {res.stderr[-1000:]!r}")
            self.assertNotIn(b"Out of memory", res.stderr,
                             f"{java}: {res.stderr[-1000:]!r}")


if __name__ == "__main__":
    unittest.main()
