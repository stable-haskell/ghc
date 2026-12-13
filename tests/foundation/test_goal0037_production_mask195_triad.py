#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Observe the catch mask from lazy Haskell exception messages."""

from tests.foundation.test_goal0037_production_root183_triad import DirectIoFixture
from tests.foundation import test_goal0037_production_async183_triad as callback


# unsafePerformIO only runs if the handler evaluates the lazy field.
MESSAGE = """
report :: String
report = unsafePerformIO $ do
  state <- getMaskingState
  pure ("report-mask=" ++ show state)
{-# NOINLINE report #-}
"""

DIRECT = """module Main where
import Control.Exception
import System.IO.Unsafe (unsafePerformIO)
""" + MESSAGE + """
main :: IO ()
main = throwIO (ErrorCall report)
"""


class TerminalMaskTest(DirectIoFixture):
    def assert_masked(self, result):
        self.assertEqual(result.returncode, 1, result.stderr[-1000:])
        self.assertEqual(result.stdout, b"")
        self.assertEqual(result.stderr.count(b"report-mask=MaskedInterruptible"), 1,
                         result.stderr[-1000:])
        self.assertNotIn(b"report-mask=Unmasked", result.stderr)

    def test_regression_direct_handler_enters_masked(self):
        self.assert_masked(self.io(self.build("direct-mask", DIRECT)))

    def test_positive_callback_handler_enters_masked(self):
        src = callback.program(MESSAGE + "\nmsg :: String\nmsg = report\n")
        src = src.replace("SomeException, throwTo", "SomeException, getMaskingState, throwTo")
        self.assert_masked(self.run_jar(self.build("callback-mask", src, packaged=True)))

    def test_negative_mask_not_imposed_on_ordinary_action(self):
        src = DIRECT.replace("throwIO (ErrorCall report)", "putStrLn report")
        result = self.io(self.build("ordinary-mask", src))
        self.assertEqual(result.returncode, 0, result.stderr[-1000:])
        self.assertEqual(result.stdout, b"report-mask=Unmasked\n")
        self.assertEqual(result.stderr, b"")

    def test_regression_replacement_exception_reenters_masked(self):
        # The replacement escapes an explicitly restored unmasked region.
        src = DIRECT.replace("import Control.Exception", """import Control.Exception
import GHC.IO (unsafeUnmask)""").replace(
            "main = throwIO (ErrorCall report)",
            "main = throwIO (ErrorCall (unsafePerformIO "
            "(unsafeUnmask (throwIO (ErrorCall report)))))")
        self.assert_masked(self.io(self.build("replacement-mask", src)))
