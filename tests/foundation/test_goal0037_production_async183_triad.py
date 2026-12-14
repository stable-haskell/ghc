#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Async throw during lazy ErrorCall reporting reaches the terminal handler.

Regression: the retained adjustor terminal handler
(``AdjustorTerminalCode``) was classified ``UNWIND_SPECIAL``, so both async
walkers discarded its frames (``self`` and the ``messageReturn`` frame
carrying the two pending-message roots) without calling ``unwind``. A
callback ``error msg`` whose lazy message forcing self-throws
``ExitFailure 9`` via ``unsafePerformIO (myThreadId >>= \\t -> throwTo t
(ExitFailure 9))`` faulted the terminal fiber instead of rehandling the
exception and silently publishing exit 9. Synchronous nested ``error``
tests never arming async delivery miss this.

Positive (+): a lazy message forced normally under ``messageReturn``
(``"oops-" ++ "plain"``) completes reporting: exit 1, Uncaught report
carrying the forced message, no stdout.

Negative (-): a secondary IOError raised while reporting the first
exception goes to GHC.Internal.TopHandler.disasterHandler. Its exact
native stderr and exit 1 are required. The caller never resumes.
"""
import subprocess
import zipfile
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

HEADER = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Control.Concurrent (myThreadId)
import Control.Exception (SomeException, throwTo, try)
import Foreign
import System.Exit (ExitCode(..))
import System.IO.Unsafe (unsafePerformIO)
type Cb = Int -> IO Int
foreign import ccall "wrapper" wrap_cb :: Cb -> IO (FunPtr Cb)
foreign import ccall safe "dynamic" dyn_cb :: FunPtr Cb -> Cb
"""


def program(msg_def):
    return HEADER + msg_def + """
boom :: Cb
boom _ = error msg
main :: IO ()
main = do
  fp <- wrap_cb boom
  r <- (try (dyn_cb fp 1) :: IO (Either SomeException Int))
  case r of
    Left _ -> putStrLn "caught"
    Right v -> print v
  putStrLn "after"
"""


def self_throw(exc):
    return (
        'msg :: String\nmsg = unsafePerformIO (myThreadId >>= \\t -> '
        f'throwTo t ({exc}) >> pure "boom")\n'
    )


class Async183TriadTest(InstalledCompilerFixture):
    def jar(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        # The executable basename is part of GHC's diagnostic bytes.
        # Match the filename used for the pinned native run.
        output = name + ".jar"
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                self.libexec / "boot.jar", "--entry", "main", "-o", output,
                "Main.hs"]
        self.compile(self.ghc, args, output, land)
        jar = land / output
        with zipfile.ZipFile(jar) as z:
            self.assertIn("hs/main/Main.class", z.namelist())
            self.assertIn(b"requestAdjustor", z.read("hs/main/Main.class"))
        (land / "LoaderProbe.java").write_text(PROBE)
        rts = self.libexec / "rts-classes"
        subprocess.run([self.jdk / "javac", "-cp", rts, "LoaderProbe.java"],
                       cwd=land, timeout=120, check=True)
        probe = self.run_program([self.jdk / "java", "-Xmx256m",
                                  "-XX:-UsePerfData", "-cp", f"{rts}:{land}:{jar}",
                                  "LoaderProbe", jar, "hs/main/Main"])
        self.assertEqual(probe.returncode, 0, probe.stderr)
        self.assertIn(b"LOADER-OK hs/main/Main", probe.stdout)
        return self.run_jar(jar)

    def test_regression_async_self_throw_in_message_exits_silently_9(self):
        r = self.jar("selfthrow9", program(self_throw("ExitFailure 9")))
        self.assertEqual(r.returncode, 9, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertEqual(r.stderr, b"")

    def test_positive_lazy_message_forces_and_reports_exit_1(self):
        src = program('msg :: String\nmsg = "oops-" ++ "plain"\n')
        r = self.jar("plainmsg", src)
        self.assertEqual(r.returncode, 1, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertIn(b"Uncaught exception", r.stderr)
        self.assertIn(b"oops-plain", r.stderr)

    def test_negative_async_self_throw_non_exit_reports_exit_1(self):
        r = self.jar("selfthrowbad", program(self_throw('userError "bad-async"')))
        self.assertEqual(r.returncode, 1, r.stderr[-1500:])
        self.assertEqual(r.stdout, b"")
        self.assertEqual(r.stderr, (
            b"selfthrowbad: encountered an exception while trying to report an exception.\n"
            b"One possible reason for this is that we failed while trying to encode an error "
            b"message. Check that your locale is configured properly.\n"
        ))
