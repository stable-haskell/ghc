#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 (empty201): zero-length primop ranges under -fcheck-prim-bounds.
Regression: zero-length compare/copy at offsets -4/size+4 (length = size-size)
must not trap. Positive: non-zero copies/comparisons observed exactly.
Negative: negative length and overrunning copy each exit 134."""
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
ON = "-fcheck-prim-bounds"
REGRESSION = r"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where
import Control.Monad (forM_)
import GHC.Exts
import GHC.IO
wrap :: (State# RealWorld -> State# RealWorld) -> IO ()
wrap eff = IO (\s0 -> (# eff s0, () #))
sgn :: Int# -> Int#
sgn c# = (c# ># 0#) -# (c# <# 0#)
data MB = MB (MutableByteArray# RealWorld)
data FB = FB ByteArray#
data MA = MA (MutableArray# RealWorld Int)
data FA = FA (Array# Int)
data MS = MS (SmallMutableArray# RealWorld Int)
data FS = FS (SmallArray# Int)
byteSection :: Int -> IO ()
byteSection size@(I# size#) = do
    let mk op = IO $ \s0 -> case op size# s0 of
          (# s1, a #) -> (# setByteArray# a 0# size# 123# s1, MB a #)
    MB aU <- mk newByteArray#
    MB aP <- mk newPinnedByteArray#
    FB aF <- IO $ \s0 -> case newByteArray# size# s0 of
      (# s1, a #) -> case unsafeFreezeByteArray# a (setByteArray# a 0# size# 123# s1) of
        (# s2, fa #) -> (# s2, FB fa #)
    let bufP = mutableByteArrayContents# aP
        len0# = size# -# size#
    forM_ [-4, size + 4] $ \(I# i#) -> do
      wrap (setByteArray# aU i# len0# 234#)
      wrap (copyByteArray# aF i# aU i# len0#)
      wrap (copyMutableByteArray# aU i# aP i# len0#)
      wrap (copyMutableByteArray# aU i# aU i# len0#)
      wrap (copyMutableByteArrayNonOverlapping# aP i# aU i# len0#)
      wrap (copyAddrToByteArray# (bufP `plusAddr#` i#) aU i# len0#)
      wrap (copyMutableByteArrayToAddr# aU i# (bufP `plusAddr#` i#) len0#)
      wrap (copyByteArrayToAddr# aF i# (bufP `plusAddr#` i#) len0#)
      case compareByteArrays# aF i# aF i# len0# of
        cz# -> wrap (setByteArray# aP i# len0# (cz# `andI#` 255#))
    wrap (copyByteArray# aF 0# aU 0# size#)
    wrap (copyMutableByteArray# aU 0# aP 0# size#)
    wrap (copyAddrToByteArray# bufP aU 0# size#)
    d <- IO $ \s0 -> case readInt8Array# aU 0# s0 of
      (# s1, v8# #) -> (# s1, I# (int8ToInt# v8#) #)
    wrap (writeWord8Array# aU 0# (wordToWord8# (int2Word# 124#)))
    let freeze a = IO $ \s -> case unsafeFreezeByteArray# a s of (# t, fa #) -> (# t, FB fa #)
    FB fP <- freeze aP
    FB fU <- freeze aU
    putStrLn ("bytes:" ++ show d ++ "," ++ show (I# (sgn (compareByteArrays# aF 0# fP 0# size#))) ++ ","
              ++ show (I# (sgn (compareByteArrays# aF 0# fU 0# 1#))))
boxedSection :: Int -> IO ()
boxedSection size@(I# n#) = do
    MA mA <- IO $ \s0 -> case newArray# n# (I# 7#) s0 of (# s1, a #) -> (# s1, MA a #)
    MA tA <- IO $ \s0 -> case newArray# n# (I# 0#) s0 of (# s1, a #) -> (# s1, MA a #)
    forM_ (zip [0..size-1] [10,20,30,40]) $ \((I# i#), v) -> wrap (writeArray# tA i# v)
    FA fA <- IO $ \s0 -> case unsafeFreezeArray# tA s0 of (# s1, fa #) -> (# s1, FA fa #)
    MS sM <- IO $ \s0 -> case newSmallArray# n# (I# 0#) s0 of (# s1, a #) -> (# s1, MS a #)
    MS tS <- IO $ \s0 -> case newSmallArray# n# (I# 0#) s0 of (# s1, a #) -> (# s1, MS a #)
    forM_ (zip [0..size-1] [100,110,120,130]) $ \((I# i#), v) -> wrap (writeSmallArray# tS i# v)
    FS fS <- IO $ \s0 -> case unsafeFreezeSmallArray# tS s0 of (# s1, fa #) -> (# s1, FS fa #)
    let len0# = n# -# n#
    forM_ [-4, size + 4] $ \(I# i#) -> do
      wrap (copyArray# fA i# mA i# len0#)
      wrap (copyMutableArray# mA i# mA i# len0#)
      wrap (copySmallArray# fS i# sM i# len0#)
      wrap (copySmallMutableArray# sM i# sM i# len0#)
    wrap (copyArray# fA 0# mA 0# n#)
    wrap (copyMutableArray# mA 0# mA 0# n#)
    wrap (copySmallArray# fS 1# sM 2# 2#)
    va <- IO $ \s0 -> case readArray# mA 0# s0 of (# s1, v #) -> (# s1, v #)
    vs <- IO $ \s0 -> case readSmallArray# sM 2# s0 of (# s1, v #) -> (# s1, v #)
    putStrLn ("boxed:" ++ show va ++ "," ++ show vs)
main :: IO ()
main = do
    byteSection 8
    boxedSection 4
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
        (# s1, mu #) ->
          case unsafeFreezeByteArray# mu s1 of
            (# s2, fa #) ->
              case newArray# 4# (I# 0#) s2 of
                (# s3, ma #) -> __TAIL__
"""
NEGS = {
    "NegLenCompare": "case compareByteArrays# fa 0# fa 0# (-1#) of 0# -> (# s3, () #); _ -> (# s3, error \"unexpected result\" #)",
    "NegLenArrayCopy": "case copyMutableArray# ma 0# ma 0# (-1#) s3 of s4 -> (# s4, () #)",
    "OverrunCopy": "case copyByteArray# fa 0# mu 1# 4# s3 of s4 -> (# s4, () #)",
}
EXPECTED = b"bytes:123,0,-1\nboxed:10,110\ndone\n"


class ProductionEmpty201Triad(InstalledCompilerFixture):
    def build(self, name, src):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src)
        args = production_argv(["Main.hs", ON, "-o", "Out.jar"], self.libexec / "boot.jar")
        self.compile(self.ghc, args, "Out.jar", land, ok=True)
        return land / "Out.jar"

    def test_regression_zero_length_ranges_at_bogus_offsets(self):
        jar = self.build("RegZero", REGRESSION)
        with zipfile.ZipFile(jar) as z:
            self.assertEqual(z.read(MARKER), b"check-prim-bounds\n")
        res = self.run_jar(jar)
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(res.stdout, EXPECTED)

    def test_positive_nonzero_copies_and_compare_observed(self):
        res = self.run_jar(self.build("PosNonzero", REGRESSION.replace("[-4, size + 4]", "[0, size]")))
        self.assertEqual(res.returncode, 0, res.stderr[:2000])
        self.assertEqual(res.stdout, EXPECTED)

    def test_negative_length_and_overrun_exit_134(self):
        for name, tail in NEGS.items():
            with self.subTest(name=name):
                jar = self.build(name, NEG.replace("__TAIL__", tail))
                res = self.run_jar(jar)
                self.assertEqual(res.returncode, 134, res.stdout + res.stderr[:2000])
                self.assertEqual(res.stdout, b"")
