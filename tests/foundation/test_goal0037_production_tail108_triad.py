#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 tail108 (tail224) triad: wired patError tail call from Int#.

Regression: testsuite T9783 (pattern synonyms returning Int#) refused
at compile time with "result shape mismatch in tail call" in Main.f:
the -O0 MSTG external for GHC.Internal.Control.Exception.Base.patError
is absent/other/lifted with no dead_end hint, so the guarded dead-end
tail-call branch never fired for the unboxed caller. The installed
compiler must now compile and run it to exactly 42/44. Positive: a
three-arm pattern-synonym worker returning Int# over the same branch.
Negative: reaching the failure arm at runtime still propagates the
real pattern-match exception (no guard fault, no shape text), and an
ill-typed source is refused at compile time leaving no jar.
Fixture and cold-env handling inherited from installedcold78.
"""
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)

REGRESSION_SOURCE = """{-# LANGUAGE PatternSynonyms, MagicHash #-}
module Main where

import GHC.Base

pattern P1 <- 0
pattern P2 <- 1

f :: Int -> Int#
f P1 = 42#
f P2 = 44#

main = do
    print $ I# (f 0)
    print $ I# (f 1)
"""

POSITIVE_SOURCE = """{-# LANGUAGE PatternSynonyms, MagicHash #-}
module Main where

import GHC.Base

pattern P1 <- 0
pattern P2 <- 1
pattern P3 <- 2

f :: Int -> Int#
f P1 = 42#
f P2 = 44#
f P3 = 46#

main = do
    print $ I# (f 2)
    print $ I# (f 0)
"""

RUNTIME_FAILURE_SOURCE = """{-# LANGUAGE PatternSynonyms, MagicHash #-}
module Main where

import GHC.Base

pattern P1 <- 0
pattern P2 <- 1

f :: Int -> Int#
f P1 = 42#
f P2 = 44#

main = print $ I# (f 7)
"""

ILL_TYPED_SOURCE = """{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int#)

main :: IO ()
main = print (1 :: Int#)
"""


class Tail108(InstalledCompilerFixture):
    def build(self, name, source):
        land = self.cwd / name
        land.mkdir(parents=True, exist_ok=True)
        src = land / "Main.hs"
        src.write_text(source, encoding="utf-8")
        jar = land / "Main.jar"
        self.compile(self.ghc, ["--target=jvm", str(src), "-o", str(jar)], jar.name, land)
        self.assertTrue(jar.is_file() and jar.stat().st_size > 0, jar)
        return jar

    def test_regression_t9783_int_pattern_worker(self):
        jar = self.build("t9783", REGRESSION_SOURCE)
        result = self.run_jar(jar)
        self.assertEqual((result.returncode, result.stderr), (0, b""), result.stderr)
        self.assertEqual(result.stdout, b"42\n44\n")

    def test_positive_three_arm_int_pattern_worker(self):
        jar = self.build("three-arm", POSITIVE_SOURCE)
        result = self.run_jar(jar)
        self.assertEqual((result.returncode, result.stderr), (0, b""), result.stderr)
        self.assertEqual(result.stdout, b"46\n42\n")

    def test_negative_failure_arm_propagates_pattern_error(self):
        jar = self.build("failure-arm", RUNTIME_FAILURE_SOURCE)
        result = self.run_jar(jar)
        self.assertNotEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, b"")
        self.assertIn(b"Non-exhaustive patterns", result.stderr)
        for refused in (b"result shape mismatch", b"dead-end call returned unexpectedly"):
            self.assertNotIn(refused, result.stderr)

    def test_negative_ill_typed_source_refused_no_jar(self):
        land = self.cwd / "illtyped"
        land.mkdir(parents=True, exist_ok=True)
        (land / "Main.hs").write_text(ILL_TYPED_SOURCE, encoding="utf-8")
        result = self.compile(
            self.ghc, ["--target=jvm", "Main.hs", "-o", "Main.jar"], "Main.jar", land, ok=False
        )
        # GHC rejects the argument kind before instance resolution.
        self.assertIn(b"[GHC-18872]", result.stderr)
        self.assertIn(b"Couldn't match a lifted type with an unlifted type", result.stderr)
        self.assertIn(b"Int# :: TYPE", result.stderr)
        self.assertNotIn(b"parse error", result.stderr)
        self.assertFalse((land / "Main.jar").exists())


if __name__ == "__main__":
    unittest.main()
