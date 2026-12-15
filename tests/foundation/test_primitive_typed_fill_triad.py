#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Primitive typed-fill triad: hsprimitive_memset_* via installed compiler.

Regression: NoFib job-1943 ben-raytrace (real/ben-raytrace,
primitive-0.9.1.0) refused at compile time with
``production-rts: unsupported foreign call or signature
("ccall","unsafe","hsprimitive_memset_Word8",[])`` in
``Data.Primitive.Internal.Operations.setWord8Array#`` — the exact
header-qualified unlifted shape
``MutableByteArray# s -> CPtrdiff -> CSize -> Word8# -> IO ()``.
The fix routes every ``hsprimitive_memset_<Type>`` symbol through
checked JVM typed fills (``ghcjvm.rts.PrimitiveFillOps``: one
``(Ljava/lang/Object;JJJ)V`` descriptor per scalar type with raw
fp bits, plus ``fillPtr``), for both ``MutableByteArray#`` and
``Addr#`` destinations and both spellings of the symbol
(``"primitive-memops.h hsprimitive_memset_Word8"`` and bare
``"hsprimitive_memset_Word8"``), failing closed on invalid
carriers/counts and out-of-bounds ranges.

Positive (+): Word8/16/32/64, Word, Char, Float, Double, Int16/32/64
fill into byte arrays (typed readbacks, raw fp bits for Float/Double),
Word8/Word32/Double fills into an ``Addr#`` destination read back
through the array contents, and Ptr fills of a real ``Addr#`` value
and an inert ``StablePtr#`` carrier read back as words.

Negative (-), compile time: the same Word8 symbol declared ``safe``
(wrong mode), with three arguments (wrong arity), and with five
arguments (wrong arity) all refuse with no jar and the symbol named.
Negative (-), runtime: a Word8 fill overrunning the destination
array fails closed (nonzero exit, no success marker).

Foreign declarations below are the real primitive-0.9.1.0
``Data/Primitive/Internal/Operations.hs`` signatures (GHC >= 902
branch) verbatim in shape; no C is compiled.  Behavioural legs use
``InstalledCompilerFixture`` (production argv, poisoned-tool child
env, sandboxed jar runs) and skip when its opt-in installed
artifacts are absent; they are never faked.
"""
from __future__ import annotations
import struct, sys, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
from unified_testsuite_argv import production_argv  # noqa: E402
from tests.foundation.test_goal0037_production_installedcold78_triad import (  # noqa: E402
    InstalledCompilerFixture,
)

HEADER = "primitive-memops.h "
FOREIGN = r"""
{-# LANGUAGE MagicHash, UnboxedTuples, ForeignFunctionInterface, UnliftedFFITypes #-}
module Main where
import GHC.Exts
import GHC.IO
import Foreign.C.Types (CPtrdiff(..), CSize(..))
import System.IO (putStrLn)
import Data.List (intercalate)

foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word8"
  setWord8Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word8# -> IO ()
foreign import ccall unsafe "hsprimitive_memset_Word8"
  setWord8ArrayBare# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word8# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word16"
  setWord16Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word16# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word32"
  setWord32Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word32# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word64"
  setWord64Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word64# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word"
  setWordArray# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Char"
  setWideCharArray# :: MutableByteArray# s -> CPtrdiff -> CSize -> Char# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Float"
  setFloatArray# :: MutableByteArray# s -> CPtrdiff -> CSize -> Float# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Double"
  setDoubleArray# :: MutableByteArray# s -> CPtrdiff -> CSize -> Double# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word16"
  setInt16Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Int16# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word32"
  setInt32Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Int32# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word64"
  setInt64Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Int64# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Ptr"
  setAddrArray# :: MutableByteArray# s -> CPtrdiff -> CSize -> Addr# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Ptr"
  setStablePtrArray# :: MutableByteArray# s -> CPtrdiff -> CSize -> StablePtr# Int -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word8"
  setWord8OffAddr# :: Addr# -> CPtrdiff -> CSize -> Word8# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word32"
  setWord32OffAddr# :: Addr# -> CPtrdiff -> CSize -> Word32# -> IO ()
foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Double"
  setDoubleOffAddr# :: Addr# -> CPtrdiff -> CSize -> Double# -> IO ()

data MB = MB (MutableByteArray# RealWorld)
offC :: Int# -> CPtrdiff
offC o# = fromIntegral (I# o#)
cntC :: Int# -> CSize
cntC n# = fromIntegral (W# (int2Word# n#))
"""

HELPERS = r"""
fillW8 :: MutableByteArray# RealWorld -> Int# -> Int# -> Word8# -> State# RealWorld -> State# RealWorld
fillW8 a o# n# v# s = case setWord8Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillW8Bare :: MutableByteArray# RealWorld -> Int# -> Int# -> Word8# -> State# RealWorld -> State# RealWorld
fillW8Bare a o# n# v# s = case setWord8ArrayBare# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillW16 :: MutableByteArray# RealWorld -> Int# -> Int# -> Word16# -> State# RealWorld -> State# RealWorld
fillW16 a o# n# v# s = case setWord16Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillW32 :: MutableByteArray# RealWorld -> Int# -> Int# -> Word32# -> State# RealWorld -> State# RealWorld
fillW32 a o# n# v# s = case setWord32Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillW64 :: MutableByteArray# RealWorld -> Int# -> Int# -> Word64# -> State# RealWorld -> State# RealWorld
fillW64 a o# n# v# s = case setWord64Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillWord :: MutableByteArray# RealWorld -> Int# -> Int# -> Word# -> State# RealWorld -> State# RealWorld
fillWord a o# n# v# s = case setWordArray# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillChar :: MutableByteArray# RealWorld -> Int# -> Int# -> Char# -> State# RealWorld -> State# RealWorld
fillChar a o# n# v# s = case setWideCharArray# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillFloat :: MutableByteArray# RealWorld -> Int# -> Int# -> Float# -> State# RealWorld -> State# RealWorld
fillFloat a o# n# v# s = case setFloatArray# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillDouble :: MutableByteArray# RealWorld -> Int# -> Int# -> Double# -> State# RealWorld -> State# RealWorld
fillDouble a o# n# v# s = case setDoubleArray# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillI16 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int16# -> State# RealWorld -> State# RealWorld
fillI16 a o# n# v# s = case setInt16Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillI32 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int32# -> State# RealWorld -> State# RealWorld
fillI32 a o# n# v# s = case setInt32Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillI64 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int64# -> State# RealWorld -> State# RealWorld
fillI64 a o# n# v# s = case setInt64Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillW8Addr :: Addr# -> Int# -> Int# -> Word8# -> State# RealWorld -> State# RealWorld
fillW8Addr a o# n# v# s = case setWord8OffAddr# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillW32Addr :: Addr# -> Int# -> Int# -> Word32# -> State# RealWorld -> State# RealWorld
fillW32Addr a o# n# v# s = case setWord32OffAddr# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillDoubleAddr :: Addr# -> Int# -> Int# -> Double# -> State# RealWorld -> State# RealWorld
fillDoubleAddr a o# n# v# s = case setDoubleOffAddr# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillAddr :: MutableByteArray# RealWorld -> Int# -> Int# -> Addr# -> State# RealWorld -> State# RealWorld
fillAddr a o# n# v# s = case setAddrArray# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
fillStablePtr :: MutableByteArray# RealWorld -> Int# -> Int# -> StablePtr# Int -> State# RealWorld -> State# RealWorld
fillStablePtr a o# n# v# s = case setStablePtrArray# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t

rd8IO :: MB -> Int -> IO Int
rd8IO (MB a#) (I# i#) = IO $ \s0 -> case readWord8Array# a# i# s0 of (# s1, w# #) -> (# s1, I# (word2Int# (word8ToWord# w#)) #)
rd16IO :: MB -> Int -> IO Int
rd16IO (MB a#) (I# i#) = IO $ \s0 -> case readWord16Array# a# i# s0 of (# s1, w# #) -> (# s1, I# (word2Int# (word16ToWord# w#)) #)
rd32IO :: MB -> Int -> IO Int
rd32IO (MB a#) (I# i#) = IO $ \s0 -> case readWord32Array# a# i# s0 of (# s1, w# #) -> (# s1, I# (word2Int# (word32ToWord# w#)) #)
rd64IO :: MB -> Int -> IO Int
rd64IO (MB a#) (I# i#) = IO $ \s0 -> case readWord64Array# a# i# s0 of (# s1, w# #) -> (# s1, I# (word2Int# (word64ToWord# w#)) #)
"""

REGRESSION = FOREIGN + HELPERS + r"""
main :: IO ()
main = do
    mb <- IO $ \s0 -> case newByteArray# 16# s0 of
      (# start, a# #) -> case setByteArray# a# 0# 16# 0# start of { s1 ->
        case fillW8 a# 2# 5# (wordToWord8# (int2Word# 65#)) s1 of { s2 ->
        case fillW8Bare a# 9# 3# (wordToWord8# (int2Word# 66#)) s2 of { s3 ->
          (# s3, MB a# #) } } }
    rs <- mapM (rd8IO mb) [0..15]
    putStrLn (intercalate "," (map show rs))
"""

POSITIVE = FOREIGN + HELPERS + r"""
allocMain :: IO MB
allocMain = IO $ \s0 -> case newByteArray# 512# s0 of
  (# start, a# #) -> case setByteArray# a# 0# 512# 0# start of { s1 ->
    case fillW8 a# 2# 5# (wordToWord8# (int2Word# 65#)) s1 of { s2 ->
    case fillW16 a# 8# 3# (int16ToWord16# (intToInt16# 4660#)) s2 of { s3 ->
    case fillW32 a# 10# 2# (int32ToWord32# (intToInt32# 2864434397#)) s3 of { s4 ->
    case fillW64 a# 8# 2# (int64ToWord64# (intToInt64# 72623859790382856#)) s4 of { s5 ->
    case fillWord a# 16# 1# (int2Word# 1084818905618843912#) s5 of { s6 ->
    case fillChar a# 40# 2# 'Z'# s6 of { s7 ->
    case fillFloat a# 44# 2# 2.5# s7 of { s8 ->
    case fillDouble a# 24# 2# 1.25## s8 of { s9 ->
    case fillI16 a# 110# 2# (intToInt16# (-2#)) s9 of { s10 ->
    case fillI32 a# 56# 1# (intToInt32# (-123456#)) s10 of { s11 ->
    case fillI64 a# 29# 1# (intToInt64# (-987654321098765432#)) s11 of { s12 ->
      (# s12, MB a# #) } } } } } } } } } } } }
allocAddr :: IO MB
allocAddr = IO $ \s0 -> case newPinnedByteArray# 64# s0 of
  (# start, a# #) -> case setByteArray# a# 0# 64# 0# start of { s1 ->
    case fillW8Addr (mutableByteArrayContents# a#) 1# 4# (wordToWord8# (int2Word# 67#)) s1 of { s2 ->
    case fillW32Addr (mutableByteArrayContents# a#) 2# 1# (int32ToWord32# (intToInt32# 287454020#)) s2 of { s3 ->
    case fillDoubleAddr (mutableByteArrayContents# a#) 2# 1# 1.25## s3 of { s4 ->
      (# s4, MB a# #) } } } }
ptrCheck :: MB -> IO (Int, Int)
ptrCheck (MB src#) = IO $ \s0 -> case newByteArray# 64# s0 of { (# s1, dst# #) ->
  case newByteArray# 16# s1 of { (# s2, scr# #) ->
    case fillAddr dst# 1# 2# (mutableByteArrayContents# src# `plusAddr#` 16#) s2 of { s3 ->
    case readAddrArray# dst# 1# s3 of { (# s4, got# #) ->
    case writeWord8ArrayAsAddr# scr# 0# got# s4 of { s5 ->
    case writeWord8ArrayAsAddr# scr# 8# (mutableByteArrayContents# src# `plusAddr#` 16#) s5 of { s6 ->
    case readWord8ArrayAsWord64# scr# 0# s6 of { (# s7, wa# #) ->
    case readWord8ArrayAsWord64# scr# 8# s7 of { (# s8, wb# #) ->
    case writeWord64Array# dst# 4# (int64ToWord64# (intToInt64# (-6795153568590067944#))) s8 of { s9 ->
    case readStablePtrArray# dst# 4# s9 of { (# s10, sp# #) ->
    case fillStablePtr dst# 5# 2# sp# s10 of { s11 ->
    case readStablePtrArray# dst# 6# s11 of { (# s12, sp2# #) ->
    case writeWord8ArrayAsStablePtr# scr# 0# sp2# s12 of { s13 ->
    case readWord8ArrayAsWord64# scr# 0# s13 of { (# s14, wc# #) ->
      (# s14, (I# (word2Int# (word64ToWord# wa#) -# word2Int# (word64ToWord# wb#)),
               I# (word2Int# (word64ToWord# wc#) -# word2Int# (word64ToWord# (int64ToWord64# (intToInt64# (-6795153568590067944#)))))) #)
    } } } } } } } } } } } } } }

main :: IO ()
main = do
    mb <- allocMain
    mb2 <- allocAddr
    (pd, ps) <- ptrCheck mb2
    rs <- sequence
      [ rd8IO mb 0, rd8IO mb 2, rd8IO mb 6, rd8IO mb 7
      , rd16IO mb 8, rd16IO mb 10, rd16IO mb 110
      , rd32IO mb 56, rd32IO mb 44, rd32IO mb 10
      , rd64IO mb 8, rd64IO mb 16, rd64IO mb 24, rd64IO mb 29
      , rd32IO mb 40, rd32IO mb 70 ]
    rs2 <- sequence
      [ rd8IO mb2 0, rd8IO mb2 1, rd8IO mb2 4, rd8IO mb2 5
      , rd32IO mb2 2, rd64IO mb2 2 ]
    putStrLn (intercalate "," (map show (rs ++ rs2 ++ [pd, ps])))
"""

OVERRUN = FOREIGN + HELPERS + r"""
main :: IO ()
main = do
    _mb <- IO $ \s0 -> case newByteArray# 16# s0 of
      (# s1, a# #) -> case fillW8 a# 0# 100# (wordToWord8# (int2Word# 65#)) s1 of { s2 ->
        (# s2, MB a# #) }
    putStrLn "fill-overrun-ok"
"""

NEG_SAFEMODE = FOREIGN.replace(
    'foreign import ccall unsafe "primitive-memops.h hsprimitive_memset_Word8"\n  setWord8Array#',
    'foreign import ccall safe "primitive-memops.h hsprimitive_memset_Word8"\n  setWord8Array#',
) + r"""
{-# NOINLINE bad #-}
bad :: MutableByteArray# RealWorld -> Int# -> Int# -> Word8# -> State# RealWorld -> State# RealWorld
bad a o# n# v# s = case setWord8Array# a (offC o#) (cntC n#) v# of IO f -> case f s of (# t, () #) -> t
main :: IO ()
main = putStrLn "unreachable"
"""

NEG_ARITY_SHORT = FOREIGN.replace(
    "setWord8Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word8# -> IO ()",
    "setWord8Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> IO ()",
) + r"""
{-# NOINLINE bad #-}
bad :: MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld -> State# RealWorld
bad a o# n# s = case setWord8Array# a (offC o#) (cntC n#) of IO f -> case f s of (# t, () #) -> t
main :: IO ()
main = putStrLn "unreachable"
"""

NEG_ARITY_LONG = FOREIGN.replace(
    "setWord8Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word8# -> IO ()",
    "setWord8Array# :: MutableByteArray# s -> CPtrdiff -> CSize -> Word8# -> CSize -> IO ()",
) + r"""
{-# NOINLINE bad #-}
bad :: MutableByteArray# RealWorld -> Int# -> Int# -> Word8# -> Int# -> State# RealWorld -> State# RealWorld
bad a o# n# v# m# s = case setWord8Array# a (offC o#) (cntC n#) v# (cntC m#) of IO f -> case f s of (# t, () #) -> t
main :: IO ()
main = putStrLn "unreachable"
"""


def _bits_float(x: float) -> int:
    return struct.unpack("<I", struct.pack("<f", x))[0]


def _bits_double(x: float) -> int:
    return struct.unpack("<Q", struct.pack("<d", x))[0]


REGRESSION_EXPECTED = b"0,0,65,65,65,65,65,0,0,66,66,66,0,0,0,0\n"

POSITIVE_EXPECTED = (",".join(str(v) for v in [
    0, 65, 65, 0,
    0x1234, 0x1234, 0xFFFE,
    (-123456) & 0xFFFFFFFF,              # rd32 mb 56 Int32 fill bits
    _bits_float(2.5),                    # rd32 mb 44 Float fill bits
    0xAABBCCDD,                          # rd32 mb 10 Word32 fill
    0x0102030405060708,                  # rd64 mb 8
    0x0F0E0D0C0B0A0908,                  # rd64 mb 16 (Word)
    _bits_double(1.25),                  # rd64 mb 24 (Double)
    -987654321098765432,                 # rd64 mb 29 (Int64)
    90,                                  # rd32 mb 40 (Char 'Z')
    0,                                   # rd32 mb 70 (untouched)
    0, 67, 67, 0,                        # Addr: rd8 mb2 0,1,4,5
    0x11223344,                          # Addr: rd32 mb2 2 (Word32OffAddr)
    _bits_double(1.25),                  # Addr: rd64 mb2 2 (DoubleOffAddr)
    0, 0,                                # Ptr fill diff, StablePtr fill diff
]) + "\n").encode()


class PrimitiveTypedFillTriad(InstalledCompilerFixture):
    def build(self, name, src, ok=True):
        land = self.workdir(name)
        (land / "Main.hs").write_text(src, encoding="utf-8")
        args = production_argv(["Main.hs", "-o", "Out.jar"], self.libexec / "boot.jar")
        res = self.compile(self.ghc, args, "Out.jar", land, ok=ok)
        return land, land / "Out.jar", res

    def run_prog(self, name, src):
        _land, jar, _res = self.build(name, src)
        ran = self.run_jar(jar)
        self.assertEqual(ran.returncode, 0, ran.stderr[-2000:])
        return ran.stdout

    def test_regression_headerqualified_word8_unlifted_fill(self):
        # Exact job-1943 shape: primitive-0.9.1.0 setWord8Array#,
        # unsafe ccall, header-qualified symbol, MutableByteArray#.
        self.assertIn('"primitive-memops.h hsprimitive_memset_Word8"',
                      REGRESSION)
        self.assertEqual(self.run_prog("RegWord8", REGRESSION),
                         REGRESSION_EXPECTED)

    def test_positive_typed_fills_and_addr_destinations(self):
        self.assertEqual(self.run_prog("PosFills", POSITIVE),
                         POSITIVE_EXPECTED)

    def test_negative_wrong_mode_and_arity_refused_no_jar(self):
        for name, src in (("NegSafe", NEG_SAFEMODE),
                          ("NegArityShort", NEG_ARITY_SHORT),
                          ("NegArityLong", NEG_ARITY_LONG)):
            with self.subTest(name=name):
                _land, jar, res = self.build(name, src, ok=False)
                self.assertFalse(jar.exists())
                self.assertIn(b"hsprimitive_memset_Word8", res.stderr)

    def test_negative_overrun_fill_fails_closed_at_runtime(self):
        _land, jar, _res = self.build("NegOverrun", OVERRUN)
        ran = self.run_jar(jar)
        self.assertNotEqual(ran.returncode, 0, ran.stdout + ran.stderr[-2000:])
        self.assertNotIn(b"fill-overrun-ok", ran.stdout)


if __name__ == "__main__":
    unittest.main()
