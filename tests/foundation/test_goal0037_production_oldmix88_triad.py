# SPDX-License-Identifier: Apache-2.0
"""Exercise the production primop path formerly covered via Java emitter reflection."""
import os
import subprocess
import unittest

from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from tests.foundation.test_goal0037_production_unlift89_triad import iconv_flags


HEADER = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO (IO(..))
"""

MVAR = """
main :: IO ()
main = action >>= print

action :: IO Int
action = IO $ \\s ->
  case newMVar# s of
    (# s0, mv #) -> case putMVar# mv (42 :: Int) s0 of
      s1 -> case readMVar# mv s1 of
        (# s2, _ #) -> case takeMVar# mv s2 of
          (# s3, _ #) -> case putMVar# mv (53 :: Int) s3 of
            s4 -> chain mv 10# s4

{-# NOINLINE chain #-}
chain :: MVar# RealWorld Int -> Int# -> State# RealWorld -> (# State# RealWorld, Int #)
chain mv n s = case n of
  0# -> takeMVar# mv s
  _ -> case readMVar# mv s of
    (# s1, x #) -> case chain mv (n -# 1#) s1 of
      (# s2, y #) -> (# s2, x + y #)
"""

MUTABLE = """
main :: IO ()
main = do
  IO mut >>= print
  IO arr >>= print
  IO modify >>= print

mut :: State# RealWorld -> (# State# RealWorld, Int #)
mut s = case newMutVar# (10 :: Int) s of
  (# s1, mv #) -> case writeMutVar# mv 20 s1 of
    s2 -> case readMutVar# mv s2 of
      (# s3, x #) -> case casMutVar# mv x 30 s3 of
        (# s4, fl, w #) -> case casMutVar# mv 99 50 s4 of
          (# s5, fl2, w2 #) -> case atomicSwapMutVar# mv 40 s5 of
            (# s6, prev #) -> case readMutVar# mv s6 of
              (# s7, y #) -> (# s7, I# fl + I# fl2 + w + w2 + prev + y #)

arr :: State# RealWorld -> (# State# RealWorld, Int #)
arr s = case newArray# 4# (7 :: Int) s of
  (# s1, a #) -> case writeArray# a 2# 21 s1 of
    s2 -> case readArray# a 2# s2 of
      (# s3, v #) -> case casArray# a 2# v 33 s3 of
        (# s4, fl, w #) -> case unsafeFreezeArray# a s4 of
          (# s5, b #) -> case indexArray# b 2# of
            (# z #) -> (# s5, I# fl + v + w + z + I# (sizeofArray# b) #)

modify :: State# RealWorld -> (# State# RealWorld, Int #)
modify s = case newMutVar# (10 :: Int) s of
  (# s1, mv #) -> case atomicModifyMutVar_# mv (+ 1) s1 of
    (# s2, _, a #) -> case readMutVar# mv s2 of
      (# s3, b #) -> case atomicModifyMutVar2# mv pair s3 of
        (# s4, c, p #) -> case readMutVar# mv s4 of
          (# s5, d #) -> case p of
            (x, y) -> (# s5, a + b + c + x + y + d #)
  where
    pair :: Int -> (Int, Int)
    pair x = (x + 2, x + 96)
"""


class MutableReferences(InstalledCompilerFixture):
    def compare(self, name, source, golden):
        compiler = os.environ.get("PINNED_GHC")
        if not compiler:
            raise unittest.SkipTest("set PINNED_GHC to the native 9.14 oracle")
        land = self.workdir(name)
        (land / "Main.hs").write_text(HEADER + source, encoding="utf-8")
        native = land / "oracle"
        build = subprocess.run([compiler, "-O0", *iconv_flags(compiler), "Main.hs", "-o", native],
                               cwd=land, capture_output=True, timeout=180)
        self.assertEqual(build.returncode, 0, build.stderr[-2000:])
        reference = self.run_program([native])
        self.assertEqual((reference.returncode, reference.stdout, reference.stderr), (0, golden, b""))
        self.compile(self.ghc, ["--target=jvm", "Main.hs", "-o", "main.jar"], "main.jar", land)
        result = self.run_jar(land / "main.jar")
        self.assertEqual((result.returncode, result.stdout, result.stderr), (0, reference.stdout, b""))

    def test_regression_read_take_and_non_tail_chain(self):
        self.compare("mvar", MVAR, b"583\n")

    def test_positive_compare_exchange_modify_and_freeze(self):
        self.compare("mutable", MUTABLE, b"131\n91\n166\n")

    def test_negative_wrong_replacement_type(self):
        land = self.workdir("ill")
        bad = MUTABLE.replace("writeMutVar# mv 20", "writeMutVar# mv True")
        (land / "Main.hs").write_text(HEADER + bad, encoding="utf-8")
        self.compile(self.ghc, ["--target=jvm", "Main.hs", "-o", "main.jar"], "main.jar", land, ok=False)
