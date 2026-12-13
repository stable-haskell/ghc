#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Uncaught ErrorCall rendering through the installed compiler.

Regression (nest129 shape): a safe-dynamic callback raising
``error "boom-errcall175"`` exited 1 with only the type name on
stderr -- the user message was dropped.  The caller-side ``try``
must still not observe it (wrapper top handler owns it).

Positive (+): a computed lazy message (``++``/``show`` spine, forced
cell-by-cell by the terminal handler) and a direct-main literal
error both render ``<typeRep>:\\n\\n<message>`` verbatim.

Negative (-): a message spine whose forcing itself raises publishes
that second error uncaught (never swallowed, never caller-caught);
``exitWith (ExitFailure 3)`` in a callback still exits silently 3
with no ErrorCall text.  Nested throw while reporting: the inner
error's own lazy message renders alone (no outer prefix / stale
seen-set), a raising head char re-delivers under the retained
frame, and cyclic/infinite lazy messages fail closed bounded
(exit 1, type line) instead of looping.  Missing inputs skip.
"""
import unittest
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

HEADER = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
"""
IMPORTS = "import Control.Exception (SomeException, try)\n"
DECLS = """type IOF = Int -> IO Int
foreign import ccall "wrapper" wrap_io :: IOF -> IO (FunPtr IOF)
foreign import ccall safe "dynamic" dyn_io :: FunPtr IOF -> IOF
"""
TRY_MAIN = """main :: IO ()
main = do
  fp <- wrap_io (\\_ -> BODY)
  r <- (try (dyn_io fp 41) :: IO (Either SomeException Int))
  case r of
    Left _ -> print "caught-errcall175"
    Right v -> print v"""


def callback(body, extra=""):
    return HEADER + IMPORTS + extra + DECLS + TRY_MAIN.replace("BODY", body)


REGRESSION = callback('error "boom-errcall175"')
LAZY = callback('error ("boom-" ++ show 4175)')
RAISING_MESSAGE = callback('error ("neg175-" ++ [error "inner175"])')
NESTED_LAZY = callback('error ("outer175-" ++ [error ("inner175-" ++ show 75)])')
HEAD_RAISE = callback('error ((error "inner175") : "rest175")')
CYCLIC = callback("let xs = 'a' : xs in error xs")
INFINITE = callback('error (concat (repeat "a175-"))')
EXIT3 = callback("exitWith (ExitFailure 3)",
                 "import System.Exit (ExitCode (..), exitWith)\n")
MAIN_LITERAL = """module Main where
main :: IO ()
main = error "boom-main175\""""


class Errcall175TriadTest(InstalledCompilerFixture):
    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                self.libexec / "boot.jar", "--entry", "main", "-o", "app.jar", "Main.hs"]
        self.compile(self.ghc, args, "app.jar", land)
        return land / "app.jar"

    def test_regression_callback_error_message_rendered(self):
        #-boom-nest129 shape: stderr carried the ErrorCall type name only.
        result = self.run_jar(self.build("regression", REGRESSION))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"boom-errcall175", result.stderr)
        self.assertIn(b"GHC.Internal.Exception.ErrorCall", result.stderr)
        self.assertNotIn(b"caught-errcall175", result.stdout)

    def test_positive_lazy_computed_message_rendered(self):
        result = self.run_jar(self.build("lazy", LAZY))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"boom-4175", result.stderr)
        self.assertNotIn(b"caught-errcall175", result.stdout)

    def test_positive_direct_main_literal_error_rendered(self):
        result = self.run_jar(self.build("mainlit", MAIN_LITERAL))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"boom-main175", result.stderr)

    def test_negative_raising_message_not_swallowed(self):
        result = self.run_jar(self.build("raising", RAISING_MESSAGE))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"inner175", result.stderr)
        self.assertNotIn(b"caught-errcall175", result.stdout)

    def test_regression_nested_throw_inner_lazy_message_alone(self):
        # Stale outer stash consumed the inner payload as a segment:
        # inner lazy message dropped / outer prefix leaked pre-fix.
        result = self.run_jar(self.build("nested", NESTED_LAZY))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"inner175-75", result.stderr)
        self.assertNotIn(b"outer175-", result.stderr)
        self.assertNotIn(b"caught-errcall175", result.stdout)

    def test_regression_raising_head_char_redelivers(self):
        result = self.run_jar(self.build("headraise", HEAD_RAISE))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"inner175", result.stderr)
        self.assertNotIn(b"caught-errcall175", result.stdout)

    def test_negative_cyclic_message_fails_closed_bounded(self):
        result = self.run_jar(self.build("cyclic", CYCLIC))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"GHC.Internal.Exception.ErrorCall", result.stderr)
        self.assertLess(len(result.stderr), 10000)
        self.assertNotIn(b"caught-errcall175", result.stdout)

    def test_negative_infinite_message_fails_closed_bounded(self):
        result = self.run_jar(self.build("infinite", INFINITE))
        self.assertEqual(result.returncode, 1, result.stderr[-1500:])
        self.assertIn(b"GHC.Internal.Exception.ErrorCall", result.stderr)
        self.assertLess(len(result.stderr), 100000)
        self.assertNotIn(b"caught-errcall175", result.stdout)

    def test_negative_exitfailure_stays_silent_code(self):
        result = self.run_jar(self.build("exit3", EXIT3))
        self.assertEqual(result.returncode, 3, result.stderr[-1500:])
        self.assertNotIn(b"ErrorCall", result.stderr)
        self.assertNotIn(b"caught-errcall175", result.stdout)


if __name__ == "__main__":
    unittest.main()
