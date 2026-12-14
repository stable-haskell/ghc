#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 inert253: inert Addr#/StablePtr# words via installed fixture.

Regression: pinned upstream ``codeGen/should_run/CheckBoundsOK.hs``
verbatim (byte-equal), built with its all.T flags
``-fcheck-prim-bounds -funoptimized-core-for-interpreter -O``, runs
exit 0 with empty stdout.
Positive (+): a 64-bit pattern written with ``writeWord64Array#``
from ``Word64 (W64#)`` is read as ``Addr#`` and as ``StablePtr#``,
each written unaligned via ``writeWord8ArrayAsAddr#`` /
``writeWord8ArrayAsStablePtr#`` and read back as raw ``Word64#``;
the boxed words match the pattern. Every unlifted value stays in
one ``IO $ \\s0 -> case ...`` chain (upstream TEST_READ_WRITE shape);
no eq/deref/coercion touches the inert values.
Negative (-): pattern fabricated via ``writeWord64Array#``, read as
``StablePtr#``, then ``deRefStablePtr#`` in the same single chain
refuses; only the pre-marker reaches stdout.
"""
from __future__ import annotations
import os, unittest
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture

PINNED_HS = Path(os.environ.get("GHC_JVM_GHC_SRC", "/nix/store/7kh082xaxd67nih90lmwzgi9xn9bikg0-ghc-9.14.1-raw-src")) / "testsuite/tests/codeGen/should_run/CheckBoundsOK.hs"
FLAGS = ["-fcheck-prim-bounds", "-funoptimized-core-for-interpreter", "-O"]

POSITIVE = """{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO
import GHC.Word (Word64(..))
import Numeric (showHex)
import System.IO (putStrLn)
readSP :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, StablePtr# Int #)
readSP = readStablePtrArray#
patternW :: Word64
patternW = 0xA1B2C3D4E5F60718
writePat :: MutableByteArray# RealWorld -> Word64 -> State# RealWorld -> State# RealWorld
writePat arr# (W64 w#) s = writeWord64Array# arr# 0# w# s
roundtrip :: IO (Word64, Word64)
roundtrip = IO $ \\s0 -> case newPinnedByteArray# 64# s0 of
  (# s1, arr# #) -> case writePat arr# patternW s1 of s2 ->
      case readAddrArray# arr# 0# s2 of (# s3, a# #) ->
        case readSP arr# 0# s3 of (# s4, sp# #) ->
          case writeWord8ArrayAsAddr# arr# 11# a# s4 of s5 ->
            case writeWord8ArrayAsStablePtr# arr# 27# sp# s5 of s6 ->
              case readWord8ArrayAsWord64# arr# 11# s6 of (# s7, wa# #) ->
                case readWord8ArrayAsWord64# arr# 27# s7 of (# s8, ws# #) ->
                  (# s8, (W64 wa#, W64 ws#) #)
main :: IO ()
main = do
  (wa, ws) <- roundtrip
  putStrLn ("addr-word=" ++ showHex wa "")
  putStrLn ("stable-word=" ++ showHex ws "")
"""
NEGATIVE = """{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
module Main where
import GHC.Exts
import GHC.IO
import GHC.Word (Word64(..))
import System.IO (putStrLn)
readSP :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, StablePtr# Int #)
readSP = readStablePtrArray#
writePat :: MutableByteArray# RealWorld -> Word64 -> State# RealWorld -> State# RealWorld
writePat arr# (W64 w#) s = writeWord64Array# arr# 0# w# s
fabricate :: IO ()
fabricate = IO $ \\s0 -> case newPinnedByteArray# 16# s0 of
  (# s1, arr# #) -> case writePat arr# 0xA1B2C3D4E5F60718 s1 of s2 ->
      case readSP arr# 0# s2 of (# s3, sp# #) ->
        case deRefStablePtr# sp# s3 of (# s4, _v #) -> (# s4, () #)
main :: IO ()
main = do
  putStrLn "start"
  fabricate
  putStrLn "derefed-ok"
"""
EXPECTED_POSITIVE = b"addr-word=a1b2c3d4e5f60718\nstable-word=a1b2c3d4e5f60718\n"


class Inert253TriadTest(InstalledCompilerFixture):
    def build(self, name, fname, data):
        land = self.workdir(name); (land / fname).write_bytes(data)
        self.assertEqual((land / fname).read_bytes(), data)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar",
                str(self.libexec / "boot.jar"), "--entry", "main", *FLAGS,
                "-o", "app.jar", fname]
        res = self.compile(self.ghc, args, "app.jar", land)
        self.assertNotIn(b"unknown import", res.stderr); self.assertNotIn(b"captures unknown", res.stderr)
        return land / "app.jar"
    def app(self, name, src):
        result = self.run_jar(self.build(name, "Main.hs", src.encode()))
        self.assertEqual(result.returncode, 0, result.stderr[-1500:]); return result.stdout
    def test_regression_checkboundsok_verbatim_allt_flags(self):
        if not PINNED_HS.is_file(): self.skipTest(f"pinned CheckBoundsOK.hs absent: {PINNED_HS}")
        jar = self.build("regression", "CheckBoundsOK.hs", PINNED_HS.read_bytes())
        result = self.run_jar(jar)
        self.assertEqual(result.returncode, 0, result.stderr[-1500:]); self.assertEqual(result.stdout, b"")
    def test_positive_inert_addr_stableptr_unaligned_word64(self):
        for bad in ("addr2Int#", "eqStablePtr#", "deRefStablePtr#", "addrToAny#", "anyToAddr#"):
            self.assertNotIn(bad, POSITIVE, bad)
        for good in ("IO $ \\s0 -> case newPinnedByteArray#", "writeWord64Array# arr# 0# w#",
                     "readAddrArray#", "readSP arr#", "writeWord8ArrayAsAddr# arr# 11#",
                     "writeWord8ArrayAsStablePtr# arr# 27#", "readWord8ArrayAsWord64# arr# 11#",
                     "readWord8ArrayAsWord64# arr# 27#"):
            self.assertIn(good, POSITIVE, good)
        self.assertEqual(self.app("positive", POSITIVE), EXPECTED_POSITIVE)
    def test_negative_fabricated_stableptr_deref_refused(self):
        self.assertIn("case deRefStablePtr# sp# s3", NEGATIVE)
        result = self.run_jar(self.build("negative", "Main.hs", NEGATIVE.encode()))
        self.assertNotEqual(result.returncode, 0, result.stdout)
        self.assertEqual(result.stdout, b"start\n"); self.assertIn(b"REFUSED", result.stderr)
        self.assertNotIn(b"derefed-ok", result.stdout + result.stderr)


if __name__ == "__main__":
    unittest.main()
