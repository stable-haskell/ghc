#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (join208): compareByteArrays# must join on an empty stack.
Regression: any valid comparison failed production emission with
"production-rts: nonempty stack at label" because the long verdict
crossed the zeroLenSkip join. Positive: dynamic-zero, equal, less and
greater frozen ByteArray# comparisons return Int signs on the JVM.
Negative: negative length and overrunning offset exit 134."""
import sys
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from unified_testsuite_argv import production_argv  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

MARKER = "META-INF/ghc-jvm-check-prim-bounds"
MAIN = r"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO
sgn :: Int# -> Int#
sgn c# = (c# ># 0#) -# (c# <# 0#)
data FB = FB ByteArray#
mk :: Int# -> Int# -> Int# -> Int# -> IO FB
mk v0 v1 v2 v3 = IO $ \s0 ->
  case newByteArray# 4# s0 of
    (# s1, a #) ->
      case setByteArray# a 0# 1# v0 s1 of
        sa ->
        case setByteArray# a 1# 1# v1 sa of
          sb ->
          case setByteArray# a 2# 1# v2 sb of
            sc ->
            case setByteArray# a 3# 1# v3 sc of
              sd ->
              case unsafeFreezeByteArray# a sd of
                (# s4, fa #) -> (# s4, FB fa #)
cmpZero :: Int -> ByteArray# -> ByteArray# -> Int#
cmpZero (I# s#) a b = compareByteArrays# a (-4#) b (s# +# 4#) (s# -# s#)
main :: IO ()
main = do
    FB fa <- mk 10# 20# 30# 40#
    FB fb <- mk 10# 20# 30# 40#
    FB fc <- mk 10# 20# 30# 41#
    putStrLn (show (I# (sgn (cmpZero 4 fa fb))) ++ ","
              ++ show (I# (sgn (compareByteArrays# fa 0# fb 0# 4#))) ++ ","
              ++ show (I# (sgn (compareByteArrays# fa 0# fc 0# 4#))) ++ ","
              ++ show (I# (sgn (compareByteArrays# fc 0# fa 0# 4#))))
    putStrLn "done"
"""
NEG = """{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO
main :: IO ()
main = do
    IO $ \\s0 ->
      case newByteArray# 4# s0 of
        (# s1, ma #) ->
          case unsafeFreezeByteArray# ma s1 of
            (# s2, fa #) ->
              case newByteArray# 4# s2 of
                (# s3, mb #) ->
                  case unsafeFreezeByteArray# mb s3 of
                    (# s4, fb #) -> __TAIL__
"""
NEGS = {
    "NegLenCompare": "case compareByteArrays# fa 0# fb 0# (-1#) of 0# -> (# s4, () #); _ -> (# s4, error \"unexpected result\" #)",
    "OverrunCompare": "case compareByteArrays# fa 3# fb 0# 2# of 0# -> (# s4, () #); _ -> (# s4, error \"unexpected result\" #)",
}
EXPECTED = b"0,0,-1,1\ndone\n"


class ProductionJoin208Triad(InstalledCompilerFixture):
    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = production_argv(["Main.hs", "-fcheck-prim-bounds", "-o", "Out.jar"],
                               self.libexec / "boot.jar")
        self.compile(self.ghc, args, "Out.jar", land, ok=True)
        return land / "Out.jar"

    def test_regression_valid_compare_compiles_and_verifies(self):
        jar = self.build("RegValid", MAIN)
        with zipfile.ZipFile(jar) as z:
            self.assertEqual(z.read(MARKER), b"check-prim-bounds\n")
            self.assertIn("hs/main/Main.class", z.namelist())
        res = self.run_jar(jar)  # -Xverify:all via the fixture
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(res.stdout, EXPECTED)

    def test_positive_dynamic_zero_equal_less_greater(self):
        res = self.run_jar(self.build("PosSigns", MAIN.replace("cmpZero 4", "cmpZero 8")))
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(res.stdout, EXPECTED)

    def test_negative_length_and_overrun_exit_134(self):
        for name, tail in NEGS.items():
            with self.subTest(name=name):
                jar = self.build(name, NEG.replace("__TAIL__", tail))
                res = self.run_jar(jar)
                self.assertEqual(res.returncode, 134, res.stdout + res.stderr[:2000])
                self.assertEqual(res.stdout, b"")
