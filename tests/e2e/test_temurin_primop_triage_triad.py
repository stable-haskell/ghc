# SPDX-License-Identifier: Apache-2.0
"""Temurin primop triage triad: Word2Float64, UnalignedAddrPrimOps, Unlifted*.

Differential end-to-end coverage for the three primop families triaged on
this lane, executed through the real pipeline (pinned frontend, ``jstg2``
validator, in-tree compiler/RTS jars) and run on Temurin 25 under
``-Xverify:all``, byte-compared against the pinned native GHC oracle.

Families (``Unlifted*`` = primops over unlifted heap objects):

* ``Word2Float64``: ``word2Float#``/``word2Double#`` over 20 boundary
  words (0, 1, 2^63, 2^64-1, 2^32-/+1, 2^24-/+1, 2^31+1, 2^53/+1/+3,
  2^64-1024, 2^64-2, 2^52-1), observed as exact raw float/double bits.
* ``UnalignedAddrPrimOps``: 12 ``Word8Array As*`` reads at unaligned
  byte offsets plus Word/Int32 write-then-read roundtrips, and 5
  ``Addr#`` (pinned ``byteArrayContents#``) cases: unaligned
  ``readWord8OffAddrAsWord#``/``AsInt16#``/``AsInt32#`` plus an
  ``writeWord8OffAddrAsWord#`` roundtrip.
* ``Unlifted*``: ``MutVar`` (new/read/write/CAS hit+miss), ``MVar``
  (put/take/tryTake-empty), ``TVar`` (read/write inside ``atomically#``),
  ``StablePtr`` (make/deref/self-``eqStablePtr#``), ``Array``/``SmallArray``
  (new/write/read/size/freeze/``indexArray#``), and a live ``Weak#``
  (``mkWeak#`` with the key held, ``deRefWeak#`` flag + value).

Triage verdict (this lane): GREEN with no product change. All 50 positive
rows match the native oracle byte-for-byte at -O0 and -O1 under
-Xverify:all. The previous lane run's ``GHCF_DUMP_BLOCKS`` scaffolding in
``Codegen.java`` (a ``System.err`` dump of a failing block) was reverted:
no class-emission failure reproduces on these slices. The negative legs
below pin the fail-closed behavior instead.

INV-QUAL-007 triad:

* ``+`` (valid boundary/corpus): the three ``*_matches_native`` tests.
* ``-`` (refusal/adversarial): out-of-bounds ``indexArray#``/``writeArray#``
  and bare (non-transactional) ``readTVar#`` fault closed (typed RTS fault,
  exit 4, empty stdout, loud ``ghc-jvm: fault`` on stderr), plus an
  unknown-entry build refusal that leaves no JAR. The JVM OOB ``writeArray#``
  refusal is target-defined strictness: native -O1 silently drops the
  out-of-range write (unchecked), while the JVM checks bounds.
* regression: ``test_high_risk_rows_regression_guard`` pins the exact rows
  that fail first under the two most plausible single-hunk regressions
  (a signed ``l2f``/``l2d`` in place of unsigned conversion breaks the
  2^64-1 rows; a swapped CAS flag breaks the hit/miss rows; an
  aligned-only read breaks the offset-1 row).

Environment notes: child stderr carries the JVM's pre-existing FFM
``Linker::downcallHandle`` warnings (RTS ``MallocOps``), so legs assert
stdout/status/fault-text, never empty stderr. A dead-``Weak#`` case is
deliberately absent: key death timing is GC-nondeterministic and cannot
be a byte-exact differential. ``newEmptyMVar#``/``freeStablePtr#`` do not
exist in pinned GHC 9.14 (``newMVar#`` creates the empty MVar;
``eqStablePtr#`` observes pointer identity); ``indexArray#`` returns a
one-tuple; use ``getSizeofSmallMutableArray#`` (the non-deprecated form).
"""
from __future__ import annotations

import argparse
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
os.environ.setdefault("BUILD_ROOT", str(ROOT / ".build"))

sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402

VERIFY_OPTS = ["-Xverify:all"]
LEVELS = ("-O0", "-O1")
BUILD_TIMEOUT = 300
RUN_TIMEOUT = 120
RUN_CPU = 240

W2F_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Triage slice: Word -> Float#/Double# over boundary words.
-- entry n: n in [0..9] -> word2Float# bits (as Int#); n in [10..19] -> word2Double# bits.
module ProbeW2F (entry) where

import GHC.Exts

{-# NOINLINE w2f #-}
w2f :: Word# -> Int#
w2f w = word2Int# (word32ToWord# (castFloatToWord32# (word2Float# w)))

{-# NOINLINE w2d #-}
w2d :: Word# -> Int#
w2d w = word2Int# (word64ToWord# (castDoubleToWord64# (word2Double# w)))

{-# NOINLINE wordOf #-}
wordOf :: Int# -> Word#
wordOf n = case n of
  0# -> 0##
  1# -> 1##
  2# -> 9223372036854775808## -- 2^63
  3# -> 18446744073709551615## -- 2^64-1
  4# -> 4294967295## -- 2^32-1
  5# -> 4294967296## -- 2^32
  6# -> 16777215## -- 2^24-1
  7# -> 16777216## -- 2^24
  8# -> 16777217## -- 2^24+1
  _ -> 2147483649## -- 2^31+1

{-# NOINLINE dwordOf #-}
dwordOf :: Int# -> Word#
dwordOf n = case n of
  0# -> 0##
  1# -> 1##
  2# -> 9223372036854775808## -- 2^63
  3# -> 18446744073709551615## -- 2^64-1
  4# -> 9007199254740992## -- 2^53
  5# -> 9007199254740993## -- 2^53+1
  6# -> 9007199254740995## -- 2^53+3
  7# -> 18446744073709550592## -- 2^64-1024
  8# -> 18446744073709551614## -- 2^64-2
  _ -> 4503599627370495## -- 2^52-1

entry :: Int# -> Int#
entry n = case n <# 10# of
  1# -> w2f (wordOf n)
  _ -> w2d (dwordOf (n -# 10#))
"""

W2F_WANT = [
    "0", "1065353216", "1593835520", "1602224128", "1333788672",
    "1333788672", "1266679807", "1266679808", "1266679808", "1325400064",
    "0", "4607182418800017408", "4890909195324358656", "4895412794951729152",
    "4845873199050653696", "4845873199050653696", "4845873199050653698",
    "4895412794951729152", "4895412794951729152", "4841369599423283198",
]

UNALIGNED_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Triage slice: unaligned Word8Array As* reads/writes (cases 0-11) and
-- pinned-Addr# readWord8OffAddrAs* reads plus a write roundtrip (12-16).
module ProbeUnaligned (entry) where

import GHC.Exts

{-# NOINLINE fill #-}
fill :: MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld
fill mba s0 = case writeWord8Array# mba 0# (wordToWord8# (int2Word# 0#)) s0 of
  s1 -> case writeWord8Array# mba 1# (wordToWord8# (int2Word# 1#)) s1 of
    s2 -> case writeWord8Array# mba 2# (wordToWord8# (int2Word# 2#)) s2 of
      s3 -> case writeWord8Array# mba 3# (wordToWord8# (int2Word# 3#)) s3 of
        s4 -> case writeWord8Array# mba 4# (wordToWord8# (int2Word# 4#)) s4 of
          s5 -> case writeWord8Array# mba 5# (wordToWord8# (int2Word# 5#)) s5 of
            s6 -> case writeWord8Array# mba 6# (wordToWord8# (int2Word# 6#)) s6 of
              s7 -> case writeWord8Array# mba 7# (wordToWord8# (int2Word# 7#)) s7 of
                s8 -> case writeWord8Array# mba 8# (wordToWord8# (int2Word# 8#)) s8 of
                  s9 -> case writeWord8Array# mba 9# (wordToWord8# (int2Word# 9#)) s9 of
                    s10 -> case writeWord8Array# mba 10# (wordToWord8# (int2Word# 10#)) s10 of
                      s11 -> case writeWord8Array# mba 11# (wordToWord8# (int2Word# 11#)) s11 of
                        s12 -> case writeWord8Array# mba 12# (wordToWord8# (int2Word# 12#)) s12 of
                          s13 -> case writeWord8Array# mba 13# (wordToWord8# (int2Word# 13#)) s13 of
                            s14 -> case writeWord8Array# mba 14# (wordToWord8# (int2Word# 14#)) s14 of
                              s15 -> case writeWord8Array# mba 15# (wordToWord8# (int2Word# 15#)) s15 of
                                s16 -> s16

{-# NOINLINE withArr #-}
withArr :: (ByteArray# -> Int#) -> Int#
withArr k = case newByteArray# 16# realWorld# of
  (# s0, mba #) -> case fill mba s0 of
    s1 -> case unsafeFreezeByteArray# mba s1 of
      (# _, ba #) -> k ba

{-# NOINLINE rWord #-}
rWord :: ByteArray# -> Int# -> Int#
rWord ba off = word2Int# (indexWord8ArrayAsWord# ba off)

{-# NOINLINE rInt #-}
rInt :: ByteArray# -> Int# -> Int#
rInt ba off = indexWord8ArrayAsInt# ba off

{-# NOINLINE r16 #-}
r16 :: ByteArray# -> Int# -> Int#
r16 ba off = word2Int# (word16ToWord# (indexWord8ArrayAsWord16# ba off))

{-# NOINLINE r32 #-}
r32 :: ByteArray# -> Int# -> Int#
r32 ba off = word2Int# (word32ToWord# (indexWord8ArrayAsWord32# ba off))

{-# NOINLINE r64 #-}
r64 :: ByteArray# -> Int# -> Int#
r64 ba off = word2Int# (word64ToWord# (indexWord8ArrayAsWord64# ba off))

{-# NOINLINE rF #-}
rF :: ByteArray# -> Int# -> Int#
rF ba off = word2Int# (word32ToWord# (castFloatToWord32# (indexWord8ArrayAsFloat# ba off)))

{-# NOINLINE rD #-}
rD :: ByteArray# -> Int# -> Int#
rD ba off = word2Int# (word64ToWord# (castDoubleToWord64# (indexWord8ArrayAsDouble# ba off)))

{-# NOINLINE rC #-}
rC :: ByteArray# -> Int# -> Int#
rC ba off = ord# (indexWord8ArrayAsChar# ba off)

{-# NOINLINE roundtripW #-}
roundtripW :: MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, Int# #)
roundtripW mba s0 = case writeWord8ArrayAsWord# mba 3# 71730406231436995## s0 of
  s1 -> case readWord8ArrayAsWord# mba 3# s1 of
    (# s2, w #) -> (# s2, word2Int# w #)

{-# NOINLINE roundtrip32 #-}
roundtrip32 :: MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, Int# #)
roundtrip32 mba s0 = case writeWord8ArrayAsInt32# mba 5# (intToInt32# 123456789#) s0 of
  s1 -> case readWord8ArrayAsInt32# mba 5# s1 of
    (# s2, i #) -> (# s2, int32ToInt# i #)

{-# NOINLINE withPinned #-}
withPinned :: (Addr# -> Int#) -> Int#
withPinned k = case newPinnedByteArray# 16# realWorld# of
  (# s0, mba #) -> case fill mba s0 of
    s1 -> case unsafeFreezeByteArray# mba s1 of
      (# s2, ba #) -> k (byteArrayContents# ba)

{-# NOINLINE raW #-}
raW :: Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
raW ad off s = case readWord8OffAddrAsWord# ad off s of
  (# s1, w #) -> (# s1, word2Int# w #)

{-# NOINLINE ra16 #-}
ra16 :: Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
ra16 ad off s = case readWord8OffAddrAsInt16# ad off s of
  (# s1, i #) -> (# s1, int16ToInt# i #)

{-# NOINLINE ra32 #-}
ra32 :: Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
ra32 ad off s = case readWord8OffAddrAsInt32# ad off s of
  (# s1, i #) -> (# s1, int32ToInt# i #)

{-# NOINLINE raRound #-}
raRound :: Addr# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
raRound ad off s0 = case writeWord8OffAddrAsWord# ad off 1234605616436508552## s0 of
  s1 -> case readWord8OffAddrAsWord# ad off s1 of
    (# s2, w #) -> (# s2, word2Int# w #)

entry :: Int# -> Int#
entry n = withArr (\\ba -> case n of
  0# -> rWord ba 0#
  1# -> rWord ba 1#
  2# -> rWord ba 3#
  3# -> rInt ba 5#
  4# -> r16 ba 7#
  5# -> r32 ba 6#
  6# -> r64 ba 1#
  7# -> rF ba 2#
  8# -> rD ba 4#
  9# -> rC ba 10#
  10# -> case newByteArray# 16# realWorld# of
    (# s0, mba #) -> case roundtripW mba s0 of (# _, r #) -> r
  11# -> case newByteArray# 16# realWorld# of
    (# s0, mba #) -> case roundtrip32 mba s0 of (# _, r #) -> r
  12# -> withPinned (\\ad -> case raW ad 1# realWorld# of (# _, r #) -> r)
  13# -> withPinned (\\ad -> case raW ad 7# realWorld# of (# _, r #) -> r)
  14# -> withPinned (\\ad -> case ra16 ad 3# realWorld# of (# _, r #) -> r)
  15# -> withPinned (\\ad -> case ra32 ad 5# realWorld# of (# _, r #) -> r)
  _ -> withPinned (\\ad -> case raRound ad 2# realWorld# of (# _, r #) -> r))
"""

UNALIGNED_WANT = [
    "506097522914230528", "578437695752307201", "723118041428460547",
    "867798387104613893", "2055", "151521030", "578437695752307201",
    "84148994", "795458214266537220", "10", "71730406231436995",
    "123456789", "578437695752307201", "1012478732780767239", "1027",
    "134678021", "1234605616436508552",
]

UNLIFTED_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Triage slice: primops over unlifted heap objects.
-- entry n selects one single-result case (each returns an Int#):
--   0 MutVar new+read    1 MutVar write+read    2 MutVar cas hit
--   3 MutVar cas miss    4 MVar put+take        5 MVar tryTake empty
--   6 TVar new+read      7 TVar write+read       8 StablePtr make+deref
--   9 Array new+write+read/size  10 SmallArray new+write+read/size
--   11 live Weak# mk+deref       12 frozen indexArray#+size
module ProbeUnlifted (entry) where

import GHC.Exts

{-# NOINLINE mv0 #-}
mv0 :: State# RealWorld -> (# State# RealWorld, Int# #)
mv0 s0 = case newMutVar# (I# 41#) s0 of
  (# s1, mv #) -> case readMutVar# mv s1 of
    (# s2, I# v #) -> (# s2, v #)

{-# NOINLINE mv1 #-}
mv1 :: State# RealWorld -> (# State# RealWorld, Int# #)
mv1 s0 = case newMutVar# (I# 41#) s0 of
  (# s1, mv #) -> case writeMutVar# mv (I# 7#) s1 of
    s2 -> case readMutVar# mv s2 of
      (# s3, I# v #) -> (# s3, v #)

{-# NOINLINE mvCasHit #-}
mvCasHit :: State# RealWorld -> (# State# RealWorld, Int# #)
mvCasHit s0 = case newMutVar# (I# 7#) s0 of
  (# s1, mv #) -> case casMutVar# mv (I# 7#) (I# 9#) s1 of
    (# s2, flag, I# v #) -> (# s2, flag *# 100# +# v #)

{-# NOINLINE mvCasMiss #-}
mvCasMiss :: State# RealWorld -> (# State# RealWorld, Int# #)
mvCasMiss s0 = case newMutVar# (I# 7#) s0 of
  (# s1, mv #) -> case casMutVar# mv (I# 8#) (I# 9#) s1 of
    (# s2, flag, I# v #) -> case readMutVar# mv s2 of
      (# s3, I# cur #) -> (# s3, flag *# 100# +# v *# 10# +# cur #)

{-# NOINLINE mvar0 #-}
mvar0 :: State# RealWorld -> (# State# RealWorld, Int# #)
mvar0 s0 = case newMVar# s0 of
  (# s1, mv #) -> case putMVar# mv (I# 11#) s1 of
    s2 -> case takeMVar# mv s2 of
      (# s3, I# v #) -> (# s3, v #)

{-# NOINLINE mvarEmpty #-}
mvarEmpty :: State# RealWorld -> (# State# RealWorld, Int# #)
mvarEmpty s0 = case newMVar# s0 of
  (# s1, mv #) -> case tryTakeMVar# mv s1 of
    (# s2, flag, x #) -> case isEmptyMVar# mv s2 of
      (# s3, e #) -> (# s3, flag *# 10# +# e #)

{-# NOINLINE tvRead #-}
tvRead :: State# RealWorld -> (# State# RealWorld, Int# #)
tvRead s0 = case newTVar# (I# 5#) s0 of
  (# s1, tv #) -> case atomically# (\\s2 -> case readTVar# tv s2 of
    (# s3, v #) -> (# s3, v #)) s1 of
    (# s4, I# v #) -> (# s4, v #)

{-# NOINLINE tvWrite #-}
tvWrite :: State# RealWorld -> (# State# RealWorld, Int# #)
tvWrite s0 = case newTVar# (I# 5#) s0 of
  (# s1, tv #) -> case atomically# (\\s2 -> case writeTVar# tv (I# 13#) s2 of
    s3 -> case readTVar# tv s3 of
      (# s4, v #) -> (# s4, v #)) s1 of
    (# s5, I# v #) -> (# s5, v #)

{-# NOINLINE spDeref #-}
spDeref :: State# RealWorld -> (# State# RealWorld, Int# #)
spDeref s0 = case makeStablePtr# (I# 9#) s0 of
  (# s1, sp #) -> case deRefStablePtr# sp s1 of
    (# s2, I# v #) -> (# s2, eqStablePtr# sp sp *# 100# +# v #)

{-# NOINLINE arrRW #-}
arrRW :: State# RealWorld -> (# State# RealWorld, Int# #)
arrRW s0 = case newArray# 4# (I# 0#) s0 of
  (# s1, mba #) -> case writeArray# mba 2# (I# 77#) s1 of
    s2 -> case readArray# mba 2# s2 of
      (# s3, I# v #) -> case sizeofMutableArray# mba of
        n -> (# s3, v *# 10# +# n #)

{-# NOINLINE smallRW #-}
smallRW :: State# RealWorld -> (# State# RealWorld, Int# #)
smallRW s0 = case newSmallArray# 3# (I# 1#) s0 of
  (# s1, mba #) -> case writeSmallArray# mba 1# (I# 55#) s1 of
    s2 -> case readSmallArray# mba 1# s2 of
      (# s3, I# v #) -> case getSizeofSmallMutableArray# mba s3 of
        (# s4, n #) -> (# s4, v *# 10# +# n #)

{-# NOINLINE frozenIx #-}
frozenIx :: State# RealWorld -> (# State# RealWorld, Int# #)
frozenIx s0 = case newArray# 4# (I# 0#) s0 of
  (# s1, mba #) -> case writeArray# mba 3# (I# 66#) s1 of
    s2 -> case unsafeFreezeArray# mba s2 of
      (# s3, ba #) -> case indexArray# ba 3# of
        (# I# v #) -> case sizeofArray# ba of
          n -> (# s3, v *# 10# +# n #)

{-# NOINLINE fin #-}
fin :: State# RealWorld -> (# State# RealWorld, Int #)
fin s = (# s, 0 #)

{-# NOINLINE wkLive #-}
wkLive :: State# RealWorld -> (# State# RealWorld, Int# #)
wkLive s0 = case newMutVar# (I# 21#) s0 of
  (# s1, keyBox #) -> case readMutVar# keyBox s1 of
    (# s2, key #) -> case mkWeak# key (I# 22#) fin s2 of
      (# s3, w #) -> case deRefWeak# w s3 of
        (# s4, flag, I# v #) -> case readMutVar# keyBox s4 of
          (# s5, I# k #) -> (# s5, flag *# 100# +# v *# 10# +# k #)

{-# NOINLINE runIt #-}
runIt :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
runIt n s0 = case n of
  0# -> mv0 s0
  1# -> mv1 s0
  2# -> mvCasHit s0
  3# -> mvCasMiss s0
  4# -> mvar0 s0
  5# -> mvarEmpty s0
  6# -> tvRead s0
  7# -> tvWrite s0
  8# -> spDeref s0
  9# -> arrRW s0
  10# -> smallRW s0
  11# -> wkLive s0
  _ -> frozenIx s0

entry :: Int# -> Int#
entry n = case runIt n realWorld# of (# _, r #) -> r
"""

UNLIFTED_WANT = [
    "41", "7", "9", "177", "11", "1", "5", "13", "109", "774", "553",
    "341", "664",
]

NEG_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- Triage slice: malformed primop schedules that must fail closed.
-- entry 0: out-of-bounds indexArray# read; 1: out-of-bounds writeArray#
-- write; otherwise: non-transactional readTVar#.
module ProbeNeg (entry) where

import GHC.Exts

{-# NOINLINE oobIndex #-}
oobIndex :: State# RealWorld -> (# State# RealWorld, Int# #)
oobIndex s0 = case newArray# 4# (I# 0#) s0 of
  (# s1, mba #) -> case writeArray# mba 0# (I# 5#) s1 of
    s2 -> case unsafeFreezeArray# mba s2 of
      (# s3, ba #) -> case indexArray# ba 9# of
        (# I# v #) -> (# s3, v #)

{-# NOINLINE oobWrite #-}
oobWrite :: State# RealWorld -> (# State# RealWorld, Int# #)
oobWrite s0 = case newArray# 4# (I# 0#) s0 of
  (# s1, mba #) -> case writeArray# mba 9# (I# 5#) s1 of
    s2 -> case readArray# mba 0# s2 of
      (# s3, I# v #) -> (# s3, v #)

{-# NOINLINE bareReadTVar #-}
bareReadTVar :: State# RealWorld -> (# State# RealWorld, Int# #)
bareReadTVar s0 = case newTVar# (I# 5#) s0 of
  (# s1, tv #) -> case readTVar# tv s1 of
    (# s2, I# v #) -> (# s2, v #)

{-# NOINLINE runIt #-}
runIt :: Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
runIt n s0 = case n of
  0# -> oobIndex s0
  1# -> oobWrite s0
  _ -> bareReadTVar s0

entry :: Int# -> Int#
entry n = case runIt n realWorld# of (# _, r #) -> r
"""

NATIVE_MAIN_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Native oracle driver: runs one slice case per invocation.
module Main (main) where

import GHC.Exts
import System.Environment (getArgs)

import qualified ProbeUnaligned as UN
import qualified ProbeUnlifted as UL
import qualified ProbeW2F as W2F

main :: IO ()
main = do
  [m, s] <- getArgs
  case read s of
    I# i -> case m of
      "w2f" -> print (I# (W2F.entry i))
      "un" -> print (I# (UN.entry i))
      "ul" -> print (I# (UL.entry i))
      _ -> error "triage oracle: unknown slice"
"""

NEG_MAIN_SRC = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Native oracle driver for the malformed-schedule slice.
module Main (main) where

import GHC.Exts
import System.Environment (getArgs)

import ProbeNeg (entry)

main :: IO ()
main = do
  [s] <- getArgs
  case read s of
    I# i -> print (I# (entry i))
"""

SLICES = {
    "w2f": ("ProbeW2F", W2F_SRC, W2F_WANT),
    "un": ("ProbeUnaligned", UNALIGNED_SRC, UNALIGNED_WANT),
    "ul": ("ProbeUnlifted", UNLIFTED_SRC, UNLIFTED_WANT),
}
NEG_SLICE = ("ProbeNeg", NEG_SRC)


def _native_ghc() -> Path | None:
    raw = os.environ.get("GHC_JVM_NATIVE_GHC")
    if raw:
        found = Path(raw)
        if found.is_file():
            return found
        return None
    found = shutil.which("ghc")
    return Path(found) if found else None


def _decode(data) -> str:
    if data is None:
        return ""
    if isinstance(data, bytes):
        return data.decode("utf-8", "replace")
    return str(data)


class TemurinPrimopTriageTriad(unittest.TestCase):
    maxDiff = 8192
    _work: tempfile.TemporaryDirectory | None = None
    _jars: dict[tuple[str, str], Path] = {}
    _native_bin: Path | None = None
    _native_neg_bin: Path | None = None

    @classmethod
    def setUpClass(cls) -> None:
        for label, path in (
            ("rts jar", ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"),
            ("compiler jar", ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"),
            ("frontend", ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"),
        ):
            if not path.is_file():
                raise AssertionError(
                    f"triage setup: {label} missing at {path}; build the "
                    "in-tree modules first (scripts/jvm_module_build_fast.py)"
                )
        if not (ROOT / "jstg2").is_dir():
            raise AssertionError(
                "triage setup: jstg2/ validator package not checked out "
                "(sparse checkout must include jstg2/)"
            )
        cls._work = tempfile.TemporaryDirectory(prefix="temurin-primop-triage-")
        work = Path(cls._work.name)
        src = work / "src"
        src.mkdir()
        files = {"OracleMain.hs": NATIVE_MAIN_SRC, "NegMain.hs": NEG_MAIN_SRC,
                 "ProbeNeg.hs": NEG_SRC}
        for _, (mod, body, _) in SLICES.items():
            files[f"{mod}.hs"] = body
        for name, body in files.items():
            (src / name).write_text(body, encoding="utf-8")
        ghc = _native_ghc()
        if ghc is not None:
            native_bin = work / "triage-oracle"
            r = subprocess.run(
                [str(ghc), "-O1", "-o", str(native_bin), "OracleMain.hs",
                 "ProbeW2F.hs", "ProbeUnaligned.hs", "ProbeUnlifted.hs"],
                cwd=src, capture_output=True, text=True, timeout=BUILD_TIMEOUT,
            )
            if r.returncode != 0:
                raise AssertionError(
                    f"native oracle build failed:\n{r.stderr[-4000:]}"
                )
            cls._native_bin = native_bin
            neg_bin = work / "triage-neg-oracle"
            r = subprocess.run(
                [str(ghc), "-O1", "-o", str(neg_bin), "NegMain.hs",
                 "ProbeNeg.hs"],
                cwd=src, capture_output=True, text=True, timeout=BUILD_TIMEOUT,
            )
            if r.returncode != 0:
                raise AssertionError(
                    f"native negative-oracle build failed:\n{r.stderr[-4000:]}"
                )
            cls._native_neg_bin = neg_bin

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._work is not None:
            shutil.rmtree(cls._work.name, ignore_errors=True)
            cls._work = None

    @classmethod
    def _src_file(cls, mod: str, body: str) -> Path:
        assert cls._work is not None
        path = Path(cls._work.name) / "src" / f"{mod}.hs"
        if not path.is_file():
            path.write_text(body, encoding="utf-8")
        return path

    @classmethod
    def _jar(cls, mod: str, body: str, opt: str) -> Path:
        key = (mod, opt)
        if key not in cls._jars:
            assert cls._work is not None
            out = Path(cls._work.name) / f"jvm-{mod}{opt}"
            out.mkdir(parents=True, exist_ok=True)
            ns = argparse.Namespace(
                out=str(out), entry=f"{mod}.entry", opt=opt,
                modules=[str(cls._src_file(mod, body))],
                timeout=BUILD_TIMEOUT,
                initial_unique=None, unique_increment=None, steps=None,
            )
            rc = ghc_jvm.build(ns)
            if rc != 0:
                raise AssertionError(f"ghc_jvm build {mod} {opt} failed rc={rc}")
            jar = out / "program.jar"
            if not jar.is_file():
                raise AssertionError(f"ghc_jvm build {mod} {opt} left no JAR")
            cls._jars[key] = jar
        return cls._jars[key]

    def _jvm_run(self, jar: Path, entry: str, case: int):
        record = ghc_jvm.launch(
            [ghc_jvm.RTS_JAR], "ghcjvm.rts.Main", VERIFY_OPTS,
            [str(jar), entry, str(case)], [jar],
            timeout=RUN_TIMEOUT, cpu_seconds=RUN_CPU,
        )
        if record.ended is not None:
            self.fail(f"JVM run {entry}[{case}] ended by {record.ended}")
        return (record.status, _decode(record.stdout).strip(),
                _decode(record.stderr))

    def _native_run(self, tag: str, case: int) -> str:
        if self._native_bin is None:
            self.skipTest("SKIP (NOT ACCEPTANCE): no native GHC oracle on PATH")
        assert self._native_bin is not None
        r = subprocess.run(
            [str(self._native_bin), tag, str(case)],
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertEqual(r.returncode, 0, f"oracle {tag}[{case}] rc={r.returncode}")
        return r.stdout.strip()

    def _check_positive_family(self, tag: str) -> None:
        mod, _, want = SLICES[tag]
        for opt in LEVELS:
            jar = self._jar(mod, SLICES[tag][1], opt)
            for case, pinned in enumerate(want):
                status, out, _ = self._jvm_run(jar, f"{mod}.entry", case)
                self.assertEqual(status, 0, f"{tag} {opt} case={case}")
                self.assertEqual(out, pinned,
                                 f"{tag} {opt} case={case} JVM vs pinned bytes")
                native = self._native_run(tag, case)
                self.assertEqual(native, pinned,
                                 f"{tag} case={case} native oracle drifted")
                self.assertEqual(out, native,
                                 f"{tag} {opt} case={case} JVM vs native")

    def test_word2float64_matches_native(self) -> None:
        self._check_positive_family("w2f")

    def test_unaligned_addr_primops_match_native(self) -> None:
        self._check_positive_family("un")

    def test_unlifted_heap_primops_match_native(self) -> None:
        self._check_positive_family("ul")

    def _check_run_refused(self, entry: str, case: int, needle: str) -> None:
        jar = self._jar(NEG_SLICE[0], NEG_SLICE[1], "-O1")
        status, out, err = self._jvm_run(jar, entry, case)
        self.assertNotEqual(status, 0, f"{entry}[{case}] must not succeed")
        self.assertEqual(out, "", f"{entry}[{case}] must print no bytes")
        self.assertIn(needle, err, f"{entry}[{case}] must refuse loudly")

    def _native_neg_fails(self, case: int) -> None:
        if self._native_neg_bin is None:
            self.skipTest("SKIP (NOT ACCEPTANCE): no native GHC oracle on PATH")
        assert self._native_neg_bin is not None
        proc = subprocess.run(
            [str(self._native_neg_bin), str(case)],
            capture_output=True, text=True, timeout=RUN_TIMEOUT,
        )
        self.assertNotEqual(proc.returncode, 0,
                            f"native ProbeNeg[{case}] must fail")
        self.assertEqual(proc.stdout.strip(), "",
                         f"native ProbeNeg[{case}] must print no bytes")

    def test_oob_index_is_refused_fail_closed(self) -> None:
        self._check_run_refused("ProbeNeg.entry", 0, "IndexOutOfBoundsException")
        self._native_neg_fails(0)

    def test_oob_write_is_refused_fail_closed(self) -> None:
        # JVM-only assertion: native -O1 silently drops this unchecked write
        # (see module docstring); the JVM's bounds check is the contract.
        self._check_run_refused("ProbeNeg.entry", 1, "IndexOutOfBoundsException")

    def test_bare_readTVar_is_refused_fail_closed(self) -> None:
        self._check_run_refused("ProbeNeg.entry", 2, "readTVar# outside atomically#")
        self._native_neg_fails(2)

    def test_unknown_entry_refused_at_build(self) -> None:
        assert self._work is not None
        out = Path(self._work.name) / "jvm-badentry"
        out.mkdir(parents=True, exist_ok=True)
        mod, body = SLICES["w2f"][0], SLICES["w2f"][1]
        ns = argparse.Namespace(
            out=str(out), entry=f"{mod}.nope", opt="-O1",
            modules=[str(self._src_file(mod, body))],
            timeout=BUILD_TIMEOUT,
            initial_unique=None, unique_increment=None, steps=None,
        )
        rc = ghc_jvm.build(ns)
        self.assertNotEqual(rc, 0, "unknown entry must fail the build")
        self.assertFalse((out / "program.jar").exists(),
                         "failed build must leave no JAR")
        self.assertEqual(list(out.glob("program.jar*")), [],
                         "failed build must leave no JAR partials")

    def test_high_risk_rows_regression_guard(self) -> None:
        pins = {
            ("w2f", 3): "1602224128",
            ("w2f", 13): "4895412794951729152",
            ("ul", 2): "9",
            ("ul", 3): "177",
            ("un", 1): "578437695752307201",
        }
        for (tag, case), pinned in pins.items():
            mod = SLICES[tag][0]
            for opt in LEVELS:
                jar = self._jar(mod, SLICES[tag][1], opt)
                status, out, _ = self._jvm_run(jar, f"{mod}.entry", case)
                self.assertEqual(status, 0, f"regression {tag}[{case}] {opt}")
                self.assertEqual(out, pinned,
                                 f"regression {tag}[{case}] {opt} row changed")


if __name__ == "__main__":
    unittest.main()

