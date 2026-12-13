#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 tailentry95 triad: tail variable enters a thunk before update.

Regression: ``main = fail "expected a signed decimal number"`` once
faulted with ``ENTER of non-closure`` on a null variable (exit 4)
while the RTS was displaying the exception. The installed production
compiler must now run the jar to the actual diagnostic, with no RTS
fault text. Positive: a ``return``-ed ``error`` thunk that is never
used stays unforced (lazy IO), and a shared string suffix thunk is
entered, updated, and re-entered correctly when used twice. Negative:
an ill-typed source is refused at compile time and leaves no jar.
Fixture, cold-env handling, sandboxing, and poisoned-tool checks are
inherited from the installedcold78 triad; writes stay in temp dirs.
"""
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

FAIL_SOURCE = """module Main (main) where

main :: IO ()
main = fail "expected a signed decimal number"
"""

LAZY_SOURCE = """module Main (main) where

import System.IO (putStrLn)

main :: IO ()
main = do
  _unused <- return (error "inner must not be forced" :: String)
  putStrLn "lazy-ok"
"""

SHARED_SOURCE = """module Main (main) where

import System.IO (putStrLn)

main :: IO ()
main = do
  let suffix = "shared-suffix"
      first = "one-" ++ suffix
      second = "two-" ++ suffix
  putStrLn first
  putStrLn second
  putStrLn suffix
  putStrLn suffix
"""

ILL_TYPED_SOURCE = """module Main (main) where

import System.IO (putStrLn)

main :: IO ()
main = putStrLn (1 :: Int)
"""


class TailEntry95(InstalledCompilerFixture):
    def build(self, name, source):
        land = self.cwd / name
        land.mkdir(parents=True, exist_ok=True)
        src = land / "Main.hs"
        src.write_text(source, encoding="utf-8")
        jar = land / "Main.jar"
        self.compile(self.ghc, ["--target=jvm", str(src), "-o", str(jar)], jar.name, land)
        self.assert_jar_shape(jar)
        return jar

    def assert_jar_shape(self, jar):
        # Entry shape only; per-test run output is asserted by callers.
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0, jar)

    def test_regression_fail_shows_diagnostic_without_rts_fault(self):
        jar = self.build("fail", FAIL_SOURCE)
        result = self.run_jar(jar)
        self.assertEqual(result.stdout, b"")
        self.assertIn(b"expected a signed decimal number", result.stderr, result.stderr)
        self.assertNotEqual(result.returncode, 0, result.stderr)
        self.assertNotEqual(result.returncode, 4, result.stderr)
        for fault in (b"ENTER of non-closure", b"NullPointerException", b"non-closure null"):
            self.assertNotIn(fault, result.stderr)

    def test_positive_returned_error_thunk_stays_unforced(self):
        jar = self.build("lazy", LAZY_SOURCE)
        result = self.run_jar(jar)
        self.assertEqual((result.returncode, result.stderr), (0, b""), result.stderr)
        self.assertEqual(result.stdout, b"lazy-ok\n")

    def test_positive_shared_suffix_thunk_used_twice(self):
        jar = self.build("shared", SHARED_SOURCE)
        result = self.run_jar(jar)
        self.assertEqual((result.returncode, result.stderr), (0, b""), result.stderr)
        self.assertEqual(
            result.stdout,
            b"one-shared-suffix\ntwo-shared-suffix\nshared-suffix\nshared-suffix\n",
        )

    def test_negative_ill_typed_source_refused_no_jar(self):
        land = self.cwd / "illtyped"
        land.mkdir(parents=True, exist_ok=True)
        (land / "Main.hs").write_text(ILL_TYPED_SOURCE, encoding="utf-8")
        result = self.compile(
            self.ghc, ["--target=jvm", "Main.hs", "-o", "Main.jar"], "Main.jar", land, ok=False
        )
        self.assertTrue(result.stderr.strip(), result.stderr)
        self.assertFalse((land / "Main.jar").exists())


if __name__ == "__main__":
    unittest.main()
