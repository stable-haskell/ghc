-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native-MEM vector OffAddr differential workers (Goal 0024 MEM180 lane).
--
-- STATUS: blocked-on-producer-adoption. This file is authored for review and
-- parked unexecuted: NO GHC compilation or execution of this vector Haskell
-- has been performed in the authoring lane (forbidden blind retry). It runs
-- only after the optional vector producer is adopted (coordinator-owned VEC
-- admission/codegen wiring incl. the @vec@ feature flag, @Primops.spec@
-- registration of the 180 specs, and frontend vec-rep export).
--
-- Lineage (retained): base VecOffAddrOps d776c1a8, VecOffAddrCheck 22d4b5f5,
-- VecOffAddrEmitCheck 20e28705; narrow suites green 1438/997/refusals at
-- authoring time (logs under OUTROOT /tmp/nmem-hs-out/logs/).
--
-- Construction constraint: the backend implements the 180 vec-offaddr names
-- plus the scalar OffAddr read/write/index rows, but NOT vector-construction
-- primops (broadcast/pack/unpack are unimplemented). Every worker therefore
-- builds its vector operand WITHOUT broadcast/pack: scalar stores fill a
-- span, a vector read/index loads it, and vector writes move it to witness
-- spans. Scalar reads fold witness bytes into one Int#. Any read/index skew
-- (F-P1), transfer error, geometry error, or LE-layout error changes the
-- fold and fails the corpus.
--
-- Worker protocol (roundtrip workers @rt<Kind>Reg/As@): fresh 256-byte pinned
-- array; @fillBytes@ paints @[0,B)@ from the seed; vector read of the primary
-- span is rewritten to witness W1, vector index of the primary span is
-- rewritten to witness W2; the fold sums the first/last witness bytes of W1
-- and W2 as unsigned Word8 (0..255, max fold 1020, no wraparound):
--
-- * Reg mode: primary regular 0 -> [0,B); W1 regular 1 -> [B,2B);
--   W2 regular 2 -> [2B,3B).
-- * As mode: primary scalar 0 -> [0,B); W1 scalar N -> [B,2B);
--   W2 scalar 2N -> [2B,3B) (structurally the reg1-alias-AsN identity).
--
-- Pattern workers (@pat*@) use exact raw lane payloads (NaN payloads, signed
-- zeros, infinities, integer extrema, unsigned high bits) written lane by
-- lane with scalar stores, then fold witness lanes with scalar reads plus
-- bit-exact casts (wrapping '+#' on 64-bit folds, deterministic both legs).
--
-- Geometry workers (@geo*@) mirror the frozen narrow legs: negative-in-span
-- regular/As indices, exact-start boundary, exact-end regular/As spans,
-- reg1-alias-AsN, and As1 S-byte shift. Every span is in-bounds by
-- construction (the JVM profile is F-B1 fail-closed while native bounds are
-- unchecked, so out-of-bounds arms would diverge by design and are absent).
--
-- Claim boundary: byte/transfer/geometry/agreement behavior is pinned here;
-- lane-canonicalization (narrow sign/zero extension) is byte-invisible and
-- stays owned by the Java narrow codec legs (VecOffAddrCheck carrier
-- equality). See fixtures @README.md@.
module VecOffAddrSlice
  ( -- Shared byte-fill loop (exported for entry reuse).
    fillBytes
    -- Int8 roundtrips (B=16/32/64).
  , rtI8x16Reg, rtI8x16As, rtI8x32Reg, rtI8x32As, rtI8x64Reg, rtI8x64As
    -- Int16 roundtrips (B=16/32/64).
  , rtI16x8Reg, rtI16x8As, rtI16x16Reg, rtI16x16As, rtI16x32Reg, rtI16x32As
    -- Int32 roundtrips (B=16/32/64).
  , rtI32x4Reg, rtI32x4As, rtI32x8Reg, rtI32x8As, rtI32x16Reg, rtI32x16As
    -- Int64 roundtrips (B=16/32/64).
  , rtI64x2Reg, rtI64x2As, rtI64x4Reg, rtI64x4As, rtI64x8Reg, rtI64x8As
    -- Word8 roundtrips (B=16/32/64).
  , rtW8x16Reg, rtW8x16As, rtW8x32Reg, rtW8x32As, rtW8x64Reg, rtW8x64As
    -- Word16 roundtrips (B=16/32/64).
  , rtW16x8Reg, rtW16x8As, rtW16x16Reg, rtW16x16As, rtW16x32Reg, rtW16x32As
    -- Word32 roundtrips (B=16/32/64).
  , rtW32x4Reg, rtW32x4As, rtW32x8Reg, rtW32x8As, rtW32x16Reg, rtW32x16As
    -- Word64 roundtrips (B=16/32/64).
  , rtW64x2Reg, rtW64x2As, rtW64x4Reg, rtW64x4As, rtW64x8Reg, rtW64x8As
    -- Float roundtrips (B=16/32/64).
  , rtF32x4Reg, rtF32x4As, rtF32x8Reg, rtF32x8As, rtF32x16Reg, rtF32x16As
    -- Double roundtrips (B=16/32/64).
  , rtF64x2Reg, rtF64x2As, rtF64x4Reg, rtF64x4As, rtF64x8Reg, rtF64x8As
    -- Raw-pattern workers (NaN/zero/extrema).
  , patF32x4, patF64x2, patI64x2, patW32x4
    -- Geometry-edge workers.
  , geoNegReg, geoNegAs, geoNegExact, geoEndReg, geoEndAs, geoAlias, geoShift
  ) where

import GHC.Exts

-- Paint bytes [off, off+n) of a pinned span from a seed: byte i holds
-- (seed + 31*i) mod 256 via Word8 narrowing (deterministic for negative
-- seeds too). All NOINLINE; State# threaded explicitly off realWorld#.
{-# NOINLINE fillBytes #-}
fillBytes :: Addr# -> Int# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
fillBytes addr i# n# seed# s = case i# ==# n# of
  1# -> s
  _ -> case writeWord8OffAddr# addr i#
              (wordToWord8# (int2Word# (seed# +# i# *# 31#))) s of
    s' -> fillBytes addr (i# +# 1#) n# seed# s'

-- Fold four witness bytes (unsigned 0..255) into one Int#.
{-# NOINLINE fold4 #-}
fold4 :: Word8# -> Word8# -> Word8# -> Word8# -> Int#
fold4 a# b# c# d# = word2Int# (word8ToWord# a#) +#
                     word2Int# (word8ToWord# b#) +#
                     word2Int# (word8ToWord# c#) +#
                     word2Int# (word8ToWord# d#)

-- ---------------------------------------------------------------------------
-- Int8 roundtrips: I8x16 (B=16,S=1,N=16), I8x32 (B=32), I8x64 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtI8x16Reg #-}
rtI8x16Reg :: Int# -> Int#
rtI8x16Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt8X16OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt8X16OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt8X16OffAddr# addr 0#
            in case writeInt8X16OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI8x16As #-}
rtI8x16As :: Int# -> Int#
rtI8x16As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt8OffAddrAsInt8X16# addr 0# s2 of
        (# s3, got# #) -> case writeInt8OffAddrAsInt8X16# addr 16# got# s3 of
          s4 ->
            let vec2 = indexInt8OffAddrAsInt8X16# addr 0#
            in case writeInt8OffAddrAsInt8X16# addr 32# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI8x32Reg #-}
rtI8x32Reg :: Int# -> Int#
rtI8x32Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt8X32OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt8X32OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt8X32OffAddr# addr 0#
            in case writeInt8X32OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI8x32As #-}
rtI8x32As :: Int# -> Int#
rtI8x32As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt8OffAddrAsInt8X32# addr 0# s2 of
        (# s3, got# #) -> case writeInt8OffAddrAsInt8X32# addr 32# got# s3 of
          s4 ->
            let vec2 = indexInt8OffAddrAsInt8X32# addr 0#
            in case writeInt8OffAddrAsInt8X32# addr 64# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI8x64Reg #-}
rtI8x64Reg :: Int# -> Int#
rtI8x64Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt8X64OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt8X64OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt8X64OffAddr# addr 0#
            in case writeInt8X64OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI8x64As #-}
rtI8x64As :: Int# -> Int#
rtI8x64As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt8OffAddrAsInt8X64# addr 0# s2 of
        (# s3, got# #) -> case writeInt8OffAddrAsInt8X64# addr 64# got# s3 of
          s4 ->
            let vec2 = indexInt8OffAddrAsInt8X64# addr 0#
            in case writeInt8OffAddrAsInt8X64# addr 128# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Int16 roundtrips: I16x8 (B=16,S=2,N=8), I16x16 (B=32), I16x32 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtI16x8Reg #-}
rtI16x8Reg :: Int# -> Int#
rtI16x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt16X8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt16X8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt16X8OffAddr# addr 0#
            in case writeInt16X8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI16x8As #-}
rtI16x8As :: Int# -> Int#
rtI16x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt16OffAddrAsInt16X8# addr 0# s2 of
        (# s3, got# #) -> case writeInt16OffAddrAsInt16X8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexInt16OffAddrAsInt16X8# addr 0#
            in case writeInt16OffAddrAsInt16X8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI16x16Reg #-}
rtI16x16Reg :: Int# -> Int#
rtI16x16Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt16X16OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt16X16OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt16X16OffAddr# addr 0#
            in case writeInt16X16OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI16x16As #-}
rtI16x16As :: Int# -> Int#
rtI16x16As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt16OffAddrAsInt16X16# addr 0# s2 of
        (# s3, got# #) -> case writeInt16OffAddrAsInt16X16# addr 16# got# s3 of
          s4 ->
            let vec2 = indexInt16OffAddrAsInt16X16# addr 0#
            in case writeInt16OffAddrAsInt16X16# addr 32# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI16x32Reg #-}
rtI16x32Reg :: Int# -> Int#
rtI16x32Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt16X32OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt16X32OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt16X32OffAddr# addr 0#
            in case writeInt16X32OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI16x32As #-}
rtI16x32As :: Int# -> Int#
rtI16x32As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt16OffAddrAsInt16X32# addr 0# s2 of
        (# s3, got# #) -> case writeInt16OffAddrAsInt16X32# addr 32# got# s3 of
          s4 ->
            let vec2 = indexInt16OffAddrAsInt16X32# addr 0#
            in case writeInt16OffAddrAsInt16X32# addr 64# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Int32 roundtrips: I32x4 (B=16,S=4,N=4), I32x8 (B=32), I32x16 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtI32x4Reg #-}
rtI32x4Reg :: Int# -> Int#
rtI32x4Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt32X4OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt32X4OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt32X4OffAddr# addr 0#
            in case writeInt32X4OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI32x4As #-}
rtI32x4As :: Int# -> Int#
rtI32x4As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt32OffAddrAsInt32X4# addr 0# s2 of
        (# s3, got# #) -> case writeInt32OffAddrAsInt32X4# addr 4# got# s3 of
          s4 ->
            let vec2 = indexInt32OffAddrAsInt32X4# addr 0#
            in case writeInt32OffAddrAsInt32X4# addr 8# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI32x8Reg #-}
rtI32x8Reg :: Int# -> Int#
rtI32x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt32X8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt32X8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt32X8OffAddr# addr 0#
            in case writeInt32X8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI32x8As #-}
rtI32x8As :: Int# -> Int#
rtI32x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt32OffAddrAsInt32X8# addr 0# s2 of
        (# s3, got# #) -> case writeInt32OffAddrAsInt32X8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexInt32OffAddrAsInt32X8# addr 0#
            in case writeInt32OffAddrAsInt32X8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI32x16Reg #-}
rtI32x16Reg :: Int# -> Int#
rtI32x16Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt32X16OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt32X16OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt32X16OffAddr# addr 0#
            in case writeInt32X16OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI32x16As #-}
rtI32x16As :: Int# -> Int#
rtI32x16As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt32OffAddrAsInt32X16# addr 0# s2 of
        (# s3, got# #) -> case writeInt32OffAddrAsInt32X16# addr 16# got# s3 of
          s4 ->
            let vec2 = indexInt32OffAddrAsInt32X16# addr 0#
            in case writeInt32OffAddrAsInt32X16# addr 32# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Int64 roundtrips: I64x2 (B=16,S=8,N=2), I64x4 (B=32), I64x8 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtI64x2Reg #-}
rtI64x2Reg :: Int# -> Int#
rtI64x2Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt64X2OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt64X2OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt64X2OffAddr# addr 0#
            in case writeInt64X2OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI64x2As #-}
rtI64x2As :: Int# -> Int#
rtI64x2As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readInt64OffAddrAsInt64X2# addr 0# s2 of
        (# s3, got# #) -> case writeInt64OffAddrAsInt64X2# addr 2# got# s3 of
          s4 ->
            let vec2 = indexInt64OffAddrAsInt64X2# addr 0#
            in case writeInt64OffAddrAsInt64X2# addr 4# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI64x4Reg #-}
rtI64x4Reg :: Int# -> Int#
rtI64x4Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt64X4OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt64X4OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt64X4OffAddr# addr 0#
            in case writeInt64X4OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI64x4As #-}
rtI64x4As :: Int# -> Int#
rtI64x4As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readInt64OffAddrAsInt64X4# addr 0# s2 of
        (# s3, got# #) -> case writeInt64OffAddrAsInt64X4# addr 4# got# s3 of
          s4 ->
            let vec2 = indexInt64OffAddrAsInt64X4# addr 0#
            in case writeInt64OffAddrAsInt64X4# addr 8# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI64x8Reg #-}
rtI64x8Reg :: Int# -> Int#
rtI64x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt64X8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeInt64X8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexInt64X8OffAddr# addr 0#
            in case writeInt64X8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtI64x8As #-}
rtI64x8As :: Int# -> Int#
rtI64x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readInt64OffAddrAsInt64X8# addr 0# s2 of
        (# s3, got# #) -> case writeInt64OffAddrAsInt64X8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexInt64OffAddrAsInt64X8# addr 0#
            in case writeInt64OffAddrAsInt64X8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Word8 roundtrips: W8x16 (B=16,S=1,N=16), W8x32 (B=32), W8x64 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtW8x16Reg #-}
rtW8x16Reg :: Int# -> Int#
rtW8x16Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord8X16OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord8X16OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord8X16OffAddr# addr 0#
            in case writeWord8X16OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW8x16As #-}
rtW8x16As :: Int# -> Int#
rtW8x16As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord8OffAddrAsWord8X16# addr 0# s2 of
        (# s3, got# #) -> case writeWord8OffAddrAsWord8X16# addr 16# got# s3 of
          s4 ->
            let vec2 = indexWord8OffAddrAsWord8X16# addr 0#
            in case writeWord8OffAddrAsWord8X16# addr 32# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW8x32Reg #-}
rtW8x32Reg :: Int# -> Int#
rtW8x32Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord8X32OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord8X32OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord8X32OffAddr# addr 0#
            in case writeWord8X32OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW8x32As #-}
rtW8x32As :: Int# -> Int#
rtW8x32As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord8OffAddrAsWord8X32# addr 0# s2 of
        (# s3, got# #) -> case writeWord8OffAddrAsWord8X32# addr 32# got# s3 of
          s4 ->
            let vec2 = indexWord8OffAddrAsWord8X32# addr 0#
            in case writeWord8OffAddrAsWord8X32# addr 64# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW8x64Reg #-}
rtW8x64Reg :: Int# -> Int#
rtW8x64Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord8X64OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord8X64OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord8X64OffAddr# addr 0#
            in case writeWord8X64OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW8x64As #-}
rtW8x64As :: Int# -> Int#
rtW8x64As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord8OffAddrAsWord8X64# addr 0# s2 of
        (# s3, got# #) -> case writeWord8OffAddrAsWord8X64# addr 64# got# s3 of
          s4 ->
            let vec2 = indexWord8OffAddrAsWord8X64# addr 0#
            in case writeWord8OffAddrAsWord8X64# addr 128# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Word16 roundtrips: W16x8 (B=16,S=2,N=8), W16x16 (B=32), W16x32 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtW16x8Reg #-}
rtW16x8Reg :: Int# -> Int#
rtW16x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord16X8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord16X8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord16X8OffAddr# addr 0#
            in case writeWord16X8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW16x8As #-}
rtW16x8As :: Int# -> Int#
rtW16x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord16OffAddrAsWord16X8# addr 0# s2 of
        (# s3, got# #) -> case writeWord16OffAddrAsWord16X8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexWord16OffAddrAsWord16X8# addr 0#
            in case writeWord16OffAddrAsWord16X8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW16x16Reg #-}
rtW16x16Reg :: Int# -> Int#
rtW16x16Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord16X16OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord16X16OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord16X16OffAddr# addr 0#
            in case writeWord16X16OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW16x16As #-}
rtW16x16As :: Int# -> Int#
rtW16x16As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord16OffAddrAsWord16X16# addr 0# s2 of
        (# s3, got# #) -> case writeWord16OffAddrAsWord16X16# addr 16# got# s3 of
          s4 ->
            let vec2 = indexWord16OffAddrAsWord16X16# addr 0#
            in case writeWord16OffAddrAsWord16X16# addr 32# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW16x32Reg #-}
rtW16x32Reg :: Int# -> Int#
rtW16x32Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord16X32OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord16X32OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord16X32OffAddr# addr 0#
            in case writeWord16X32OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW16x32As #-}
rtW16x32As :: Int# -> Int#
rtW16x32As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord16OffAddrAsWord16X32# addr 0# s2 of
        (# s3, got# #) -> case writeWord16OffAddrAsWord16X32# addr 32# got# s3 of
          s4 ->
            let vec2 = indexWord16OffAddrAsWord16X32# addr 0#
            in case writeWord16OffAddrAsWord16X32# addr 64# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Word32 roundtrips: W32x4 (B=16,S=4,N=4), W32x8 (B=32), W32x16 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtW32x4Reg #-}
rtW32x4Reg :: Int# -> Int#
rtW32x4Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord32X4OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord32X4OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord32X4OffAddr# addr 0#
            in case writeWord32X4OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW32x4As #-}
rtW32x4As :: Int# -> Int#
rtW32x4As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord32OffAddrAsWord32X4# addr 0# s2 of
        (# s3, got# #) -> case writeWord32OffAddrAsWord32X4# addr 4# got# s3 of
          s4 ->
            let vec2 = indexWord32OffAddrAsWord32X4# addr 0#
            in case writeWord32OffAddrAsWord32X4# addr 8# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW32x8Reg #-}
rtW32x8Reg :: Int# -> Int#
rtW32x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord32X8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord32X8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord32X8OffAddr# addr 0#
            in case writeWord32X8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW32x8As #-}
rtW32x8As :: Int# -> Int#
rtW32x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord32OffAddrAsWord32X8# addr 0# s2 of
        (# s3, got# #) -> case writeWord32OffAddrAsWord32X8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexWord32OffAddrAsWord32X8# addr 0#
            in case writeWord32OffAddrAsWord32X8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW32x16Reg #-}
rtW32x16Reg :: Int# -> Int#
rtW32x16Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord32X16OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord32X16OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord32X16OffAddr# addr 0#
            in case writeWord32X16OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW32x16As #-}
rtW32x16As :: Int# -> Int#
rtW32x16As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord32OffAddrAsWord32X16# addr 0# s2 of
        (# s3, got# #) -> case writeWord32OffAddrAsWord32X16# addr 16# got# s3 of
          s4 ->
            let vec2 = indexWord32OffAddrAsWord32X16# addr 0#
            in case writeWord32OffAddrAsWord32X16# addr 32# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Word64 roundtrips: W64x2 (B=16,S=8,N=2), W64x4 (B=32), W64x8 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtW64x2Reg #-}
rtW64x2Reg :: Int# -> Int#
rtW64x2Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord64X2OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord64X2OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord64X2OffAddr# addr 0#
            in case writeWord64X2OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW64x2As #-}
rtW64x2As :: Int# -> Int#
rtW64x2As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readWord64OffAddrAsWord64X2# addr 0# s2 of
        (# s3, got# #) -> case writeWord64OffAddrAsWord64X2# addr 2# got# s3 of
          s4 ->
            let vec2 = indexWord64OffAddrAsWord64X2# addr 0#
            in case writeWord64OffAddrAsWord64X2# addr 4# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW64x4Reg #-}
rtW64x4Reg :: Int# -> Int#
rtW64x4Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord64X4OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord64X4OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord64X4OffAddr# addr 0#
            in case writeWord64X4OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW64x4As #-}
rtW64x4As :: Int# -> Int#
rtW64x4As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readWord64OffAddrAsWord64X4# addr 0# s2 of
        (# s3, got# #) -> case writeWord64OffAddrAsWord64X4# addr 4# got# s3 of
          s4 ->
            let vec2 = indexWord64OffAddrAsWord64X4# addr 0#
            in case writeWord64OffAddrAsWord64X4# addr 8# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW64x8Reg #-}
rtW64x8Reg :: Int# -> Int#
rtW64x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord64X8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeWord64X8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexWord64X8OffAddr# addr 0#
            in case writeWord64X8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtW64x8As #-}
rtW64x8As :: Int# -> Int#
rtW64x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readWord64OffAddrAsWord64X8# addr 0# s2 of
        (# s3, got# #) -> case writeWord64OffAddrAsWord64X8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexWord64OffAddrAsWord64X8# addr 0#
            in case writeWord64OffAddrAsWord64X8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Float roundtrips: F32x4 (B=16,S=4,N=4), F32x8 (B=32), F32x16 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtF32x4Reg #-}
rtF32x4Reg :: Int# -> Int#
rtF32x4Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readFloatX4OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeFloatX4OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexFloatX4OffAddr# addr 0#
            in case writeFloatX4OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF32x4As #-}
rtF32x4As :: Int# -> Int#
rtF32x4As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readFloatOffAddrAsFloatX4# addr 0# s2 of
        (# s3, got# #) -> case writeFloatOffAddrAsFloatX4# addr 4# got# s3 of
          s4 ->
            let vec2 = indexFloatOffAddrAsFloatX4# addr 0#
            in case writeFloatOffAddrAsFloatX4# addr 8# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF32x8Reg #-}
rtF32x8Reg :: Int# -> Int#
rtF32x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readFloatX8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeFloatX8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexFloatX8OffAddr# addr 0#
            in case writeFloatX8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF32x8As #-}
rtF32x8As :: Int# -> Int#
rtF32x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readFloatOffAddrAsFloatX8# addr 0# s2 of
        (# s3, got# #) -> case writeFloatOffAddrAsFloatX8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexFloatOffAddrAsFloatX8# addr 0#
            in case writeFloatOffAddrAsFloatX8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF32x16Reg #-}
rtF32x16Reg :: Int# -> Int#
rtF32x16Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readFloatX16OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeFloatX16OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexFloatX16OffAddr# addr 0#
            in case writeFloatX16OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF32x16As #-}
rtF32x16As :: Int# -> Int#
rtF32x16As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readFloatOffAddrAsFloatX16# addr 0# s2 of
        (# s3, got# #) -> case writeFloatOffAddrAsFloatX16# addr 16# got# s3 of
          s4 ->
            let vec2 = indexFloatOffAddrAsFloatX16# addr 0#
            in case writeFloatOffAddrAsFloatX16# addr 32# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Double roundtrips: F64x2 (B=16,S=8,N=2), F64x4 (B=32), F64x8 (B=64).
-- ---------------------------------------------------------------------------

{-# NOINLINE rtF64x2Reg #-}
rtF64x2Reg :: Int# -> Int#
rtF64x2Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readDoubleX2OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeDoubleX2OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexDoubleX2OffAddr# addr 0#
            in case writeDoubleX2OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF64x2As #-}
rtF64x2As :: Int# -> Int#
rtF64x2As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 16# seed# s1 of
      s2 -> case readDoubleOffAddrAsDoubleX2# addr 0# s2 of
        (# s3, got# #) -> case writeDoubleOffAddrAsDoubleX2# addr 2# got# s3 of
          s4 ->
            let vec2 = indexDoubleOffAddrAsDoubleX2# addr 0#
            in case writeDoubleOffAddrAsDoubleX2# addr 4# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 16# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF64x4Reg #-}
rtF64x4Reg :: Int# -> Int#
rtF64x4Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readDoubleX4OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeDoubleX4OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexDoubleX4OffAddr# addr 0#
            in case writeDoubleX4OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF64x4As #-}
rtF64x4As :: Int# -> Int#
rtF64x4As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 32# seed# s1 of
      s2 -> case readDoubleOffAddrAsDoubleX4# addr 0# s2 of
        (# s3, got# #) -> case writeDoubleOffAddrAsDoubleX4# addr 4# got# s3 of
          s4 ->
            let vec2 = indexDoubleOffAddrAsDoubleX4# addr 0#
            in case writeDoubleOffAddrAsDoubleX4# addr 8# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 32# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 63# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF64x8Reg #-}
rtF64x8Reg :: Int# -> Int#
rtF64x8Reg seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readDoubleX8OffAddr# addr 0# s2 of
        (# s3, got# #) -> case writeDoubleX8OffAddr# addr 1# got# s3 of
          s4 ->
            let vec2 = indexDoubleX8OffAddr# addr 0#
            in case writeDoubleX8OffAddr# addr 2# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

{-# NOINLINE rtF64x8As #-}
rtF64x8As :: Int# -> Int#
rtF64x8As seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 -> case readDoubleOffAddrAsDoubleX8# addr 0# s2 of
        (# s3, got# #) -> case writeDoubleOffAddrAsDoubleX8# addr 8# got# s3 of
          s4 ->
            let vec2 = indexDoubleOffAddrAsDoubleX8# addr 0#
            in case writeDoubleOffAddrAsDoubleX8# addr 16# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 64# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 127# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 128# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 191# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- ---------------------------------------------------------------------------
-- Raw-pattern workers: exact lane payloads (NaN/zero/extrema) written with
-- scalar lane stores, moved by one vector read + one vector write to witness
-- W1 (regular 1 -> [B,2B)), then folded lane by lane with scalar reads plus
-- bit-exact casts. Folds use wrapping '+#' (deterministic both legs).
-- ---------------------------------------------------------------------------

-- F32x4 lanes [0x7FC00001 qNaN payload, 0x80000000 -0.0, 0x00000000 +0.0,
-- 0xFF800000 -inf]: mirrors the frozen codec-f32-nan-zero leg.
{-# NOINLINE patF32x4 #-}
patF32x4 :: Int# -> Int#
patF32x4 _s# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeFloatOffAddr# addr 0#
              (castWord32ToFloat# (wordToWord32# (int2Word# 2143289345#))) s1 of
      s2 -> case writeFloatOffAddr# addr 1#
              (castWord32ToFloat# (wordToWord32# (int2Word# (-2147483648#)))) s2 of
        s3 -> case writeFloatOffAddr# addr 2#
                (castWord32ToFloat# (wordToWord32# (int2Word# 0#))) s3 of
          s4 -> case writeFloatOffAddr# addr 3#
                  (castWord32ToFloat# (wordToWord32# (int2Word# (-8388608#)))) s4 of
            s5 -> case readFloatX4OffAddr# addr 0# s5 of
              (# s6, got# #) -> case writeFloatX4OffAddr# addr 1# got# s6 of
                s7 -> case readFloatOffAddr# (plusAddr# addr 16#) 0# s7 of
                  (# s8, r0# #) -> case readFloatOffAddr# (plusAddr# addr 16#) 1# s8 of
                    (# s9, r1# #) -> case readFloatOffAddr# (plusAddr# addr 16#) 2# s9 of
                      (# s10, r2# #) -> case readFloatOffAddr# (plusAddr# addr 16#) 3# s10 of
                        (# _, r3# #) ->
                          word2Int# (word32ToWord# (castFloatToWord32# r0#)) +#
                          word2Int# (word32ToWord# (castFloatToWord32# r1#)) +#
                          word2Int# (word32ToWord# (castFloatToWord32# r2#)) +#
                          word2Int# (word32ToWord# (castFloatToWord32# r3#))

-- F64x2 lanes [0x7FF8000000000001 qNaN payload, 0x8000000000000000 -0.0]:
-- mirrors the frozen codec-f64-nan-negzero leg.
{-# NOINLINE patF64x2 #-}
patF64x2 :: Int# -> Int#
patF64x2 _s# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeDoubleOffAddr# addr 0#
              (castWord64ToDouble# (wordToWord64# 9221120237041090561##)) s1 of
      s2 -> case writeDoubleOffAddr# addr 1#
              (castWord64ToDouble# (wordToWord64# 9223372036854775808##)) s2 of
        s3 -> case readDoubleX2OffAddr# addr 0# s3 of
          (# s4, got# #) -> case writeDoubleX2OffAddr# addr 1# got# s4 of
            s5 -> case readDoubleOffAddr# (plusAddr# addr 16#) 0# s5 of
              (# s6, r0# #) -> case readDoubleOffAddr# (plusAddr# addr 16#) 1# s6 of
                (# _, r1# #) ->
                  word2Int# (word64ToWord# (castDoubleToWord64# r0#)) +#
                  word2Int# (word64ToWord# (castDoubleToWord64# r1#))

-- I64x2 lanes [maxInt64, minInt64+1]: 64-bit signed extrema survive all bits.
{-# NOINLINE patI64x2 #-}
patI64x2 :: Int# -> Int#
patI64x2 _s# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeInt64OffAddr# addr 0# (intToInt64# 9223372036854775807#) s1 of
      s2 -> case writeInt64OffAddr# addr 1#
              (intToInt64# (0# -# 9223372036854775807#)) s2 of
        s3 -> case readInt64X2OffAddr# addr 0# s3 of
          (# s4, got# #) -> case writeInt64X2OffAddr# addr 1# got# s4 of
            s5 -> case readInt64OffAddr# (plusAddr# addr 16#) 0# s5 of
              (# s6, r0# #) -> case readInt64OffAddr# (plusAddr# addr 16#) 1# s6 of
                (# _, r1# #) -> int64ToInt# r0# +# int64ToInt# r1#

-- W32x4 lanes [0x00000000, 0xFFFFFFFF, 0x80000000, 0x12345678]: zero, all-ones,
-- unsigned high bit, and a mixed nibble pattern.
{-# NOINLINE patW32x4 #-}
patW32x4 :: Int# -> Int#
patW32x4 _s# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case writeWord32OffAddr# addr 0# (wordToWord32# 0##) s1 of
      s2 -> case writeWord32OffAddr# addr 1# (wordToWord32# 4294967295##) s2 of
        s3 -> case writeWord32OffAddr# addr 2# (wordToWord32# 2147483648##) s3 of
          s4 -> case writeWord32OffAddr# addr 3# (wordToWord32# 305419896##) s4 of
            s5 -> case readWord32X4OffAddr# addr 0# s5 of
              (# s6, got# #) -> case writeWord32X4OffAddr# addr 1# got# s6 of
                s7 -> case readWord32OffAddr# (plusAddr# addr 16#) 0# s7 of
                  (# s8, r0# #) -> case readWord32OffAddr# (plusAddr# addr 16#) 1# s8 of
                    (# s9, r1# #) -> case readWord32OffAddr# (plusAddr# addr 16#) 2# s9 of
                      (# s10, r2# #) -> case readWord32OffAddr# (plusAddr# addr 16#) 3# s10 of
                        (# _, r3# #) ->
                          word2Int# (word32ToWord# r0#) +#
                          word2Int# (word32ToWord# r1#) +#
                          word2Int# (word32ToWord# r2#) +#
                          word2Int# (word32ToWord# r3#)

-- ---------------------------------------------------------------------------
-- Geometry-edge workers: negative-in-span, exact-end, alias, and shift.
-- Span arithmetic mirrors the frozen narrow legs exactly; every span below
-- is in-bounds. Folds sum witness first/last bytes (unsigned Word8).
-- ---------------------------------------------------------------------------

-- W64x4 (B=32,S=8,N=4), 128-byte array, mid token +64: regular -1 reads
-- [32,64) (negative-in-span); witnesses at base regular 0 -> [0,32) and
-- base regular 1 -> [32,64).
{-# NOINLINE geoNegReg #-}
geoNegReg :: Int# -> Int#
geoNegReg seed# = case newPinnedByteArray# 128# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 128# seed# s1 of
      s2 ->
        let mid = plusAddr# addr 64#
        in case readWord64X4OffAddr# mid (-1#) s2 of
          (# s3, got# #) -> case writeWord64X4OffAddr# addr 0# got# s3 of
            s4 ->
              let vec2 = indexWord64X4OffAddr# mid (-1#)
              in case writeWord64X4OffAddr# addr 1# vec2 s4 of
                s5 -> case readWord8OffAddr# addr 0# s5 of
                  (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                    (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                      (# s8, c# #) -> case readWord8OffAddr# addr 63# s8 of
                        (# _, d# #) -> fold4 a# b# c# d#

-- W64x4 As form: As -8 reads [0,32) and As -1 reads [56,88); witnesses at
-- base As 0 -> [0,32) and base As 8 -> [64,96).
{-# NOINLINE geoNegAs #-}
geoNegAs :: Int# -> Int#
geoNegAs seed# = case newPinnedByteArray# 128# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 128# seed# s1 of
      s2 ->
        let mid = plusAddr# addr 64#
        in case readWord64OffAddrAsWord64X4# mid (-8#) s2 of
          (# s3, got# #) -> case writeWord64OffAddrAsWord64X4# addr 0# got# s3 of
            s4 ->
              let vec2 = indexWord64OffAddrAsWord64X4# mid (-1#)
              in case writeWord64OffAddrAsWord64X4# addr 8# vec2 s4 of
                s5 -> case readWord8OffAddr# addr 0# s5 of
                  (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                    (# s7, b# #) -> case readWord8OffAddr# addr 64# s7 of
                      (# s8, c# #) -> case readWord8OffAddr# addr 95# s8 of
                        (# _, d# #) -> fold4 a# b# c# d#

-- I8x16 (B=16) exact-start boundary: token +16, regular -1 reads [0,16);
-- witnesses at base regular 1 -> [16,32) and base regular 2 -> [32,48).
{-# NOINLINE geoNegExact #-}
geoNegExact :: Int# -> Int#
geoNegExact seed# = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 64# seed# s1 of
      s2 ->
        let edge = plusAddr# addr 16#
        in case readInt8X16OffAddr# edge (-1#) s2 of
          (# s3, got# #) -> case writeInt8X16OffAddr# addr 1# got# s3 of
            s4 ->
              let vec2 = indexInt8X16OffAddr# edge (-1#)
              in case writeInt8X16OffAddr# addr 2# vec2 s4 of
                s5 -> case readWord8OffAddr# addr 16# s5 of
                  (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                    (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                      (# s8, c# #) -> case readWord8OffAddr# addr 47# s8 of
                        (# _, d# #) -> fold4 a# b# c# d#

-- F32x8 (B=32) exact-end: 96-byte (3B) array, regular 2 reads [64,96);
-- witnesses at base regular 0 -> [0,32) and base regular 1 -> [32,64).
{-# NOINLINE geoEndReg #-}
geoEndReg :: Int# -> Int#
geoEndReg seed# = case newPinnedByteArray# 96# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 96# seed# s1 of
      s2 -> case readFloatX8OffAddr# addr 2# s2 of
        (# s3, got# #) -> case writeFloatX8OffAddr# addr 0# got# s3 of
          s4 ->
            let vec2 = indexFloatX8OffAddr# addr 2#
            in case writeFloatX8OffAddr# addr 1# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 0# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 63# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- F32x8 As exact-end: As 2N=16 reads [64,96); witnesses at base As 0 ->
-- [0,32) and base As N=8 -> [32,64).
{-# NOINLINE geoEndAs #-}
geoEndAs :: Int# -> Int#
geoEndAs seed# = case newPinnedByteArray# 96# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 96# seed# s1 of
      s2 -> case readFloatOffAddrAsFloatX8# addr 16# s2 of
        (# s3, got# #) -> case writeFloatOffAddrAsFloatX8# addr 0# got# s3 of
          s4 ->
            let vec2 = indexFloatOffAddrAsFloatX8# addr 16#
            in case writeFloatOffAddrAsFloatX8# addr 8# vec2 s4 of
              s5 -> case readWord8OffAddr# addr 0# s5 of
                (# s6, a# #) -> case readWord8OffAddr# addr 31# s6 of
                  (# s7, b# #) -> case readWord8OffAddr# addr 32# s7 of
                    (# s8, c# #) -> case readWord8OffAddr# addr 63# s8 of
                      (# _, d# #) -> fold4 a# b# c# d#

-- I32x8 (B=32,S=4,N=8) reg1-alias-AsN: regular 1 and As 8 both address
-- [32,64). Both forms are read, then both rewrite the SAME witness spans
-- ([64,96) via regular 2 / As 16, then [96,128) via regular 3 / As 24);
-- any reg/As skew changes the second write and fails the fold.
{-# NOINLINE geoAlias #-}
geoAlias :: Int# -> Int#
geoAlias seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 256# seed# s1 of
      s2 -> case readInt32X8OffAddr# addr 1# s2 of
        (# s3, r1# #) -> case readInt32OffAddrAsInt32X8# addr 8# s3 of
          (# s4, rA# #) -> case writeInt32X8OffAddr# addr 2# r1# s4 of
            s5 -> case writeInt32OffAddrAsInt32X8# addr 16# rA# s5 of
              s6 ->
                let i1 = indexInt32X8OffAddr# addr 1#
                    iA = indexInt32OffAddrAsInt32X8# addr 8#
                in case writeInt32X8OffAddr# addr 3# i1 s6 of
                  s7 -> case writeInt32OffAddrAsInt32X8# addr 24# iA s7 of
                    s8 -> case readWord8OffAddr# addr 64# s8 of
                      (# s9, a# #) -> case readWord8OffAddr# addr 95# s9 of
                        (# s10, b# #) -> case readWord8OffAddr# addr 96# s10 of
                          (# s11, c# #) -> case readWord8OffAddr# addr 127# s11 of
                            (# _, d# #) -> fold4 a# b# c# d#

-- I32x8 As1 S-byte shift: As 0 reads [0,32), As 1 reads [4,36) (exactly S=4
-- bytes over); witnesses at base As 48 -> [192,224) and base As 56 ->
-- [224,256) (the second ends exactly at the array end).
{-# NOINLINE geoShift #-}
geoShift :: Int# -> Int#
geoShift seed# = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case fillBytes addr 0# 256# seed# s1 of
      s2 -> case readInt32OffAddrAsInt32X8# addr 0# s2 of
        (# s3, r0# #) -> case readInt32OffAddrAsInt32X8# addr 1# s3 of
          (# s4, r1# #) -> case writeInt32OffAddrAsInt32X8# addr 48# r0# s4 of
            s5 -> case writeInt32OffAddrAsInt32X8# addr 56# r1# s5 of
              s6 -> case readWord8OffAddr# addr 192# s6 of
                (# s7, a# #) -> case readWord8OffAddr# addr 223# s7 of
                  (# s8, b# #) -> case readWord8OffAddr# addr 224# s8 of
                    (# s9, c# #) -> case readWord8OffAddr# addr 255# s9 of
                      (# _, d# #) -> fold4 a# b# c# d#
