#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""GC during lazy ErrorCall rendering: async supersession survives performGC.

Regression: async183's schedule (a nested lazy callback message whose
forcing self-``throwTo``es ``ExitFailure 9``) plus an explicit
``performGC`` while the terminal handler is settling/rendering the
message. Exercise the pending terminal frame and its stack roots while
the callback yields. Expected records were captured from native GHC
9.14.1 on these same sources.

The inner callback payload is ``errorWithoutStackTrace msg`` (the
annottest280 nostack shape), so every expected record is exact with
no HasCallStack tail. Each case launches as ``java -jar <jarBase>.jar``
via the combined boot jar from ``GHC_JVM_TESTSUITE_BOOT_JAR`` (missing
= skip); the RTS program name is that jar base, and
``(status, stdout, stderr)`` is compared byte-for-byte. Root module
``Main``, so no ``-main-is``. JVM-only; no fake renderer.

Positive (+): the same GC runs, then the lazy message (``++`` spine)
forces normally and renders in full: exit 1, exact Uncaught record
carrying the forced message, no stdout, caller ``try`` never runs.

Negative (-): after ``performGC`` the self-``throwTo`` delivers
``userError "bad283"``; that raising exception supersedes the inner
ErrorCall being rendered. The pinned disasterHandler reports the
secondary failure to stderr, with exit 1, no
stdout, and the inner ``boom283`` message never appears.
"""
import os
import unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

HEADER = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Control.Concurrent (myThreadId)
import Control.Exception (SomeException, throwTo, try)
import Foreign
import System.Exit (ExitCode(..))
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performGC)
type Cb = Int -> IO Int
foreign import ccall "wrapper" wrap_cb :: Cb -> IO (FunPtr Cb)
foreign import ccall safe "dynamic" dyn_cb :: FunPtr Cb -> Cb
"""
BODY = """boom :: Cb
boom _ = errorWithoutStackTrace msg
main :: IO ()
main = do
  fp <- wrap_cb boom
  r <- (try (dyn_cb fp 1) :: IO (Either SomeException Int))
  case r of
    Left _ -> putStrLn "caught283"
    Right v -> print v
  putStrLn "after283"
"""


def program(msg_def):
    return HEADER + msg_def + BODY


REGRESSION = program(
    'msg :: String\n'
    'msg = unsafePerformIO (myThreadId >>= \\t -> performGC >> '
    'throwTo t (ExitFailure 9) >> pure "boom283")\n')
POSITIVE = program(
    'msg :: String\n'
    'msg = unsafePerformIO (performGC >> pure ("oops283-" ++ "plain"))\n')
RAISING = program(
    'msg :: String\n'
    'msg = unsafePerformIO (myThreadId >>= \\t -> performGC >> '
    'throwTo t (userError "bad283") >> pure "boom283")\n')
POSITIVE_STDERR = (b"annotgc283ok: Uncaught exception "
                   b"ghc-internal:GHC.Internal.Exception.ErrorCall:\n"
                   b"\noops283-plain\n")
RAISING_STDERR = (
    b'annotgc283bad: encountered an exception while trying to report an exception.\n'
    b'One possible reason for this is that we failed while trying to encode an error message. Check that your locale is configured properly.\n'
)


class AnnotGc283TriadTest(InstalledCompilerFixture):
    def combined(self):
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file(): self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the real combined production-boot-closure jar")
        return boot

    def build_run(self, name, src, jar):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", self.combined(),
                "--entry", "main", "-o", jar, "Main.hs"]
        self.compile(self.ghc, args, jar, land)
        return self.run_jar(land / jar)

    def test_regression_gc_then_self_throw_exitfailure9_silent(self):
        result = self.build_run("annotgc283reg", REGRESSION, "annotgc283reg.jar")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (9, b"", b""))

    def test_positive_gc_then_forced_message_normal_exact(self):
        result = self.build_run("annotgc283ok", POSITIVE, "annotgc283ok.jar")
        self.assertEqual((result.returncode, result.stdout, result.stderr),
                         (1, b"", POSITIVE_STDERR))

    def test_negative_gc_raising_supersedes_inner_exact(self):
        result = self.build_run("annotgc283bad", RAISING, "annotgc283bad.jar")
        self.assertEqual((result.returncode, result.stdout, result.stderr),
                         (1, b"", RAISING_STDERR))
        self.assertNotIn(b"boom283", result.stderr)


if __name__ == "__main__":
    unittest.main()
