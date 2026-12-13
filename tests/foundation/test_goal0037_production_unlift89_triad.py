# SPDX-License-Identifier: Apache-2.0
"""An unlifted ByteArray# from bigNatFromWord# was entered as a closure.

The installed JVM program failed after line nine for -1. Compile the
same source with the pinned native GHC and compare every output byte.
"""
import os
from pathlib import Path
import subprocess
import sys
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture


SOURCE = """module Main (main) where

import Data.Bits (rotateL, shiftL, shiftR, xor)
import Data.Int (Int64)
import Data.Word (Word64)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [arg] -> report (read arg)
    _ -> fail "expected a signed decimal number"

report :: Int -> IO ()
report n = do
  let w = fromIntegral n :: Word
      i = fromIntegral n :: Int64
      u = fromIntegral w :: Word64
  print n
  print (n + 1)
  print (n - 1)
  print (n * 4294967297)
  print (n `quotRem` 37)
  print (shiftR n 33)
  print (w + 1)
  print (w `divMod` 4294967297)
  print (rotateL w 41)
  print (shiftL u 32 `xor` u)
  print (i + 9223372036854775807)
"""


def iconv_flags(compiler):
    if sys.platform != "darwin":
        return []
    deps = subprocess.check_output(["otool", "-L", compiler], text=True, timeout=10)
    for row in deps.splitlines()[1:]:
        path = Path(row.strip().split(" (", 1)[0])
        if path.name.startswith("libiconv.") and (path.parent / "libiconv.dylib").is_file():
            return ["-L" + str(path.parent)]
    return []


class UnliftedReference(InstalledCompilerFixture):
    @classmethod
    def setUpClass(cls):
        compiler = os.environ.get("PINNED_GHC")
        if not compiler:
            raise unittest.SkipTest("set PINNED_GHC to the native 9.14 oracle")
        super().setUpClass()
        version = subprocess.check_output([compiler, "--numeric-version"], timeout=30, text=True)
        if version.strip().split(".")[:2] != ["9", "14"]:
            raise AssertionError(f"unexpected oracle {version}")
        cls.src = cls.cwd / "Main.hs"
        cls.src.write_text(SOURCE, encoding="utf-8")
        cls.native = cls.cwd / "oracle"
        subprocess.run([compiler, "-O0", *iconv_flags(compiler), cls.src, "-o", cls.native],
                       cwd=cls.cwd, timeout=200, check=True)
        cls.jar = cls.cwd / "actual.jar"

    def actual(self, *args):
        if not self.jar.exists():
            self.compile(self.ghc, ["--target=jvm", self.src, "-o", self.jar], self.jar.name, self.cwd)
        return self.run_jar(self.jar, *args)

    def compare(self, arg):
        oracle = self.run_program([self.native, arg])
        self.assertEqual((oracle.returncode, oracle.stderr), (0, b""))
        self.assertEqual(len(oracle.stdout.splitlines()), 11)
        actual = self.actual(arg)
        self.assertEqual((actual.returncode, actual.stderr), (0, b""))
        self.assertEqual(actual.stdout, oracle.stdout)

    def test_regression_word_to_integer(self):
        self.compare("-1")

    def test_positive_machine_boundaries(self):
        for value in (0, 1, -2, 2**31, 2**32, 2**32 + 1, -(2**32 + 1), -(2**63), 2**63 - 1):
            with self.subTest(value=value):
                self.compare(str(value))

    def test_negative_invalid_arguments(self):
        for args in (["abc"], ["1.5"], [], ["1", "2"]):
            with self.subTest(args=args):
                result = self.actual(*args)
                oracle = self.run_program([self.native, *args])
                self.assertEqual(oracle.returncode, 1)
                self.assertEqual(result.returncode, oracle.returncode, result.stderr[-1000:])
                diagnostic = (b"Prelude.read: no parse" if len(args) == 1 else
                              b"user error (expected a signed decimal number)")
                self.assertIn(diagnostic, oracle.stderr)
                self.assertIn(diagnostic, result.stderr)
                self.assertEqual(result.stdout, b"")
                self.assertNotIn(b"ENTER of non-closure", result.stderr)

    def test_negative_invalid_source(self):
        land = self.workdir("bad")
        (land / "Bad.hs").write_text('module Main where\nmain = putStrLn "broken\n')
        self.compile(self.ghc, ["--target=jvm", "Bad.hs", "-o", "Bad.jar"], "Bad.jar", land, ok=False)
