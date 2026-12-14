#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Direct uncaught USER outcomes render through displayExceptionWithInfo.

Regression: a direct ``main`` raising a materialized ``ErrorCall``
(message spine already evaluated, so the lazy-message fork does not
fire) rendered only the Java-side type line and message, dropping
the original exception context (the ``error`` call stack). The
terminal must now also be entered for a genuine outer
``SomeException`` with a linked renderer.

Positive (+): another exception type renders its ``Show`` text via
``displayException`` (not just its type name), and a lazy
``ErrorCall`` message still renders in full through the same
terminal.

A valid ExitFailure 7 exits silently. GHC.Internal.System.Exit.exitWith
checks the proposed exit code against zero before throwing ExitFailure.
A bottom in that field therefore raises the original ErrorCall. The
expected records below were captured from native GHC 9.14.1 with the
same sources, filenames and program name.
"""
import os
import unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

# evaluate (length msg) materializes the spine before error throws,
# so hasLazyErrorCallMessage is false; only the SomeException fork
# can carry the original HasCallStack context to the renderer.
REGRESSION = """module Main where
import Control.Exception (evaluate)
import GHC.Stack (HasCallStack)
raise285 :: HasCallStack => IO ()
raise285 = do
  let msg = "boom-direct285-stack"
  _ <- evaluate (length msg)
  error msg
main :: IO ()
main = raise285
"""

OTHER = """module Main where
import Control.Exception (Exception, throwIO)
data Boom285 = Boom285 String deriving Show
instance Exception Boom285
main :: IO ()
main = throwIO (Boom285 "other285-display")
"""

LAZY = """module Main where
main :: IO ()
main = error ("lazy285-" ++ show 285)
"""

EXIT7 = """module Main where
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure 7)
"""

LAZY_EXIT = """module Main where
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = exitWith (ExitFailure (error "should-not-render285"))
"""


class Direct285TriadTest(InstalledCompilerFixture):
    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        boot = Path(os.environ.get("GHC_JVM_TESTSUITE_BOOT_JAR", ""))
        if not boot.is_file():
            self.skipTest("set GHC_JVM_TESTSUITE_BOOT_JAR to the combined production archive")
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                boot, "--entry", "main", "-o", "app.jar",
                "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar"

    def check_report(self, name, src, expected):
        r = self.run_jar(self.build(name, src))
        self.assertEqual((r.returncode, r.stdout, r.stderr), (1, b"", expected))

    def test_negative_exitfailure_stays_silent_7(self):
        r = self.run_jar(self.build("exit7", EXIT7))
        self.assertEqual((r.returncode, r.stdout, r.stderr), (7, b"", b""))

    def test_regression_materialized_errorcall_keeps_original_stack(self):
        self.check_report("regression", REGRESSION, (
            b'app: Uncaught exception ghc-internal:GHC.Internal.Exception.ErrorCall:\n'
            b'\n'
            b'boom-direct285-stack\n'
            b'\n'
            b'HasCallStack backtrace:\n'
            b'  error, called at Main.hs:8:3 in main:Main\n'
            b'  raise285, called at Main.hs:10:8 in main:Main\n'
            b'\n'
        ))

    def test_positive_other_type_rendered_with_display_exception(self):
        self.check_report("other", OTHER, (
            b'app: Uncaught exception main:Main.Boom285:\n'
            b'\n'
            b'Boom285 "other285-display"\n'
            b'\n'
            b'HasCallStack backtrace:\n'
            b'  throwIO, called at Main.hs:6:8 in main:Main\n'
            b'\n'
        ))

    def test_positive_lazy_errorcall_still_rendered(self):
        self.check_report("lazy", LAZY, (
            b'app: Uncaught exception ghc-internal:GHC.Internal.Exception.ErrorCall:\n'
            b'\n'
            b'lazy285-285\n'
            b'\n'
            b'HasCallStack backtrace:\n'
            b'  error, called at Main.hs:3:8 in main:Main\n'
            b'\n'
        ))

    def test_negative_exitwith_evaluates_its_code_before_throwing(self):
        self.check_report("lazy_exit", LAZY_EXIT, (
            b'app: Uncaught exception ghc-internal:GHC.Internal.Exception.ErrorCall:\n'
            b'\n'
            b'should-not-render285\n'
            b'\n'
            b'HasCallStack backtrace:\n'
            b'  error, called at Main.hs:4:31 in main:Main\n'
            b'\n'
        ))


if __name__ == "__main__":
    unittest.main()
