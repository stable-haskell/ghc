-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Single-lane entry for the SIMD integral quot/rem edge corpus.
--
-- Status: blocked-on-producer-adoption. This module dispatches to the
-- vector edge probes in 'VecIntDivEdgeVector', which the pinned
-- aarch64 native backend rejects; it is authored for review and for
-- capture once the optional vector producer is adopted. It MUST NOT
-- be compiled or executed by GHC in this lane.
--
-- Entry shape (@Int# -> Int#@, following the @SizedQuotRemSlice.entry@
-- pattern): the argument is masked to 31 bits, then decoded by
-- successive @quotInt#@/@remInt#@ division (all operands
-- non-negative, so the model-side @div@/@mod@ mirror agrees):
--
-- * @lane = n mod 64@ (bits 0-5; precondition: @lane < N@ of the kind)
-- * @op = (n div 64) mod 2@ (bit 6; 0 = quot lane, 1 = rem lane)
-- * @set = (n div 128) mod 4@ (bits 7-8; edge-set selector)
-- * @ki = (n div 512) mod 32@ (bits 9-13; index into 'kinds' order)
-- * @salt = n div 16384@ (bits 14-30; @0..131071@)
--
-- The entry runs the ACTUAL 'VecIntDivEdgeVector' probe for
-- @(kind, set, salt)@ into a fresh 2*N output array (quot vector at
-- scalar element 0, rem vector at scalar element N, dense lane
-- order), then reads the EXACT width-correct lane at index @lane@
-- (@op = 0@) or @N + lane@ (@op = 1@) with the kind's native read
-- primop. No division is reimplemented here.
--
-- Result contract: the raw lane value widened to @Int#@ exactly like
-- the @tag*@ folds (signed lanes sign-extended, unsigned lanes
-- zero-extended, 64-bit lanes identity). The oracle side compares
-- via 'VecIntDivEdgeModel.normalizeJvmLane', so a @Word64@ MAX lane
-- arrives as the @Int#@ bit pattern @-1#@, matching the TSV column
-- @2^64-1@ after normalization.
--
-- Contract limits: @set@ is always in @0..3@ and @op@ in @0..1@ by
-- construction; @ki@ values @24..31@ deterministically alias kind 23
-- via the default arm (out of contract, same as 'VecIntDivEntry');
-- @lane >= N@ is out of contract (the caller enumerates only valid
-- lanes; an out-of-range index would read past the 2*N array).
-- Zero-divisor rows never appear: that edge is INTDIV-EDGE-001,
-- pinned JVM-side outside this entry.
--
-- Consumer: @VecIntDivSelectCheck@ enumerates @(kind, set, salt, op,
-- lane)@ selectors over the compiled entry and compares each
-- observed scalar against the unchanged edge TSV bytes (the @(q, r)@
-- columns are 'VecIntDivScalarModel.expectQuotRem' over
-- 'VecIntDivEdgeModel.edgeRows'). Dense-op transport for
-- 'VecIntDivVector' remains coordinator-owned per the @vec-intdiv@
-- reg-case; this entry covers the edge probes.
module VecIntDivSelect (selectedEntry) where

import GHC.Exts
import VecIntDivEdgeVector
  ( vecEdgeInt8X16
  , vecEdgeInt8X32
  , vecEdgeInt8X64
  , vecEdgeInt16X8
  , vecEdgeInt16X16
  , vecEdgeInt16X32
  , vecEdgeInt32X4
  , vecEdgeInt32X8
  , vecEdgeInt32X16
  , vecEdgeInt64X2
  , vecEdgeInt64X4
  , vecEdgeInt64X8
  , vecEdgeWord8X16
  , vecEdgeWord8X32
  , vecEdgeWord8X64
  , vecEdgeWord16X8
  , vecEdgeWord16X16
  , vecEdgeWord16X32
  , vecEdgeWord32X4
  , vecEdgeWord32X8
  , vecEdgeWord32X16
  , vecEdgeWord64X2
  , vecEdgeWord64X4
  , vecEdgeWord64X8
  )

-- | Single-lane entry: masked argument split into
-- @(lane, op, set, kind, salt)@, dispatched to the per-kind probe
-- plus an exact single-lane read.
{-# NOINLINE selectedEntry #-}
selectedEntry :: Int# -> Int#
selectedEntry n0 =
  let n = andI# n0 0x7FFFFFFF#
      lane = n `remInt#` 64#
      t1 = n `quotInt#` 64#
      op = t1 `remInt#` 2#
      t2 = t1 `quotInt#` 2#
      set = t2 `remInt#` 4#
      t3 = t2 `quotInt#` 4#
      ki = t3 `remInt#` 32#
      salt = t3 `quotInt#` 32#
  in case ki of
    0# -> selectInt8X16 set salt op lane
    1# -> selectInt8X32 set salt op lane
    2# -> selectInt8X64 set salt op lane
    3# -> selectInt16X8 set salt op lane
    4# -> selectInt16X16 set salt op lane
    5# -> selectInt16X32 set salt op lane
    6# -> selectInt32X4 set salt op lane
    7# -> selectInt32X8 set salt op lane
    8# -> selectInt32X16 set salt op lane
    9# -> selectInt64X2 set salt op lane
    10# -> selectInt64X4 set salt op lane
    11# -> selectInt64X8 set salt op lane
    12# -> selectWord8X16 set salt op lane
    13# -> selectWord8X32 set salt op lane
    14# -> selectWord8X64 set salt op lane
    15# -> selectWord16X8 set salt op lane
    16# -> selectWord16X16 set salt op lane
    17# -> selectWord16X32 set salt op lane
    18# -> selectWord32X4 set salt op lane
    19# -> selectWord32X8 set salt op lane
    20# -> selectWord32X16 set salt op lane
    21# -> selectWord64X2 set salt op lane
    22# -> selectWord64X4 set salt op lane
    _ -> selectWord64X8 set salt op lane

-- Per-kind @set -> salt -> op -> lane -> lane value@ selectors. Each
-- allocates the 2*N-lane output array, runs its 'VecIntDivEdgeVector'
-- probe, and reads the single selected lane with the kind's native
-- read primop at index @lane@ (@op = 0@, quot lanes) or @N + lane@
-- (@op = 1@, rem lanes). Widening matches the @tag*@ folds:
-- sign-extension for signed lanes, zero-extension for unsigned
-- lanes, identity for 64-bit lanes. Precondition: @lane < N@.

{-# NOINLINE selectInt8X16 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int8X16@.
selectInt8X16 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt8X16 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt8X16 set salt out s1 of
      s2 -> case readInt8Array# out (lane +# (op *# 16#)) s2 of
        (# s3, v #) -> (# s3, int8ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt8X32 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int8X32@.
selectInt8X32 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt8X32 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt8X32 set salt out s1 of
      s2 -> case readInt8Array# out (lane +# (op *# 32#)) s2 of
        (# s3, v #) -> (# s3, int8ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt8X64 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int8X64@.
selectInt8X64 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt8X64 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt8X64 set salt out s1 of
      s2 -> case readInt8Array# out (lane +# (op *# 64#)) s2 of
        (# s3, v #) -> (# s3, int8ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt16X8 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int16X8@.
selectInt16X8 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt16X8 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt16X8 set salt out s1 of
      s2 -> case readInt16Array# out (lane +# (op *# 8#)) s2 of
        (# s3, v #) -> (# s3, int16ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt16X16 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int16X16@.
selectInt16X16 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt16X16 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt16X16 set salt out s1 of
      s2 -> case readInt16Array# out (lane +# (op *# 16#)) s2 of
        (# s3, v #) -> (# s3, int16ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt16X32 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int16X32@.
selectInt16X32 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt16X32 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt16X32 set salt out s1 of
      s2 -> case readInt16Array# out (lane +# (op *# 32#)) s2 of
        (# s3, v #) -> (# s3, int16ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt32X4 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int32X4@.
selectInt32X4 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt32X4 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt32X4 set salt out s1 of
      s2 -> case readInt32Array# out (lane +# (op *# 4#)) s2 of
        (# s3, v #) -> (# s3, int32ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt32X8 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int32X8@.
selectInt32X8 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt32X8 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt32X8 set salt out s1 of
      s2 -> case readInt32Array# out (lane +# (op *# 8#)) s2 of
        (# s3, v #) -> (# s3, int32ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt32X16 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int32X16@.
selectInt32X16 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt32X16 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt32X16 set salt out s1 of
      s2 -> case readInt32Array# out (lane +# (op *# 16#)) s2 of
        (# s3, v #) -> (# s3, int32ToInt# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt64X2 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int64X2@.
selectInt64X2 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt64X2 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt64X2 set salt out s1 of
      s2 -> case readIntArray# out (lane +# (op *# 2#)) s2 of
        (# s3, v #) -> (# s3, v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt64X4 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int64X4@.
selectInt64X4 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt64X4 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt64X4 set salt out s1 of
      s2 -> case readIntArray# out (lane +# (op *# 4#)) s2 of
        (# s3, v #) -> (# s3, v #)) of
    (# _, c #) -> c

{-# NOINLINE selectInt64X8 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Int64X8@.
selectInt64X8 :: Int# -> Int# -> Int# -> Int# -> Int#
selectInt64X8 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt64X8 set salt out s1 of
      s2 -> case readIntArray# out (lane +# (op *# 8#)) s2 of
        (# s3, v #) -> (# s3, v #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord8X16 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word8X16@.
selectWord8X16 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord8X16 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord8X16 set salt out s1 of
      s2 -> case readWord8Array# out (lane +# (op *# 16#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word8ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord8X32 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word8X32@.
selectWord8X32 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord8X32 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord8X32 set salt out s1 of
      s2 -> case readWord8Array# out (lane +# (op *# 32#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word8ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord8X64 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word8X64@.
selectWord8X64 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord8X64 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord8X64 set salt out s1 of
      s2 -> case readWord8Array# out (lane +# (op *# 64#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word8ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord16X8 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word16X8@.
selectWord16X8 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord16X8 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord16X8 set salt out s1 of
      s2 -> case readWord16Array# out (lane +# (op *# 8#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word16ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord16X16 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word16X16@.
selectWord16X16 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord16X16 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord16X16 set salt out s1 of
      s2 -> case readWord16Array# out (lane +# (op *# 16#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word16ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord16X32 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word16X32@.
selectWord16X32 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord16X32 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord16X32 set salt out s1 of
      s2 -> case readWord16Array# out (lane +# (op *# 32#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word16ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord32X4 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word32X4@.
selectWord32X4 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord32X4 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord32X4 set salt out s1 of
      s2 -> case readWord32Array# out (lane +# (op *# 4#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word32ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord32X8 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word32X8@.
selectWord32X8 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord32X8 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord32X8 set salt out s1 of
      s2 -> case readWord32Array# out (lane +# (op *# 8#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word32ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord32X16 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word32X16@.
selectWord32X16 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord32X16 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord32X16 set salt out s1 of
      s2 -> case readWord32Array# out (lane +# (op *# 16#)) s2 of
        (# s3, v #) -> (# s3, word2Int# (word32ToWord# v) #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord64X2 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word64X2@.
selectWord64X2 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord64X2 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord64X2 set salt out s1 of
      s2 -> case readWordArray# out (lane +# (op *# 2#)) s2 of
        (# s3, v #) -> (# s3, word2Int# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord64X4 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word64X4@.
selectWord64X4 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord64X4 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord64X4 set salt out s1 of
      s2 -> case readWordArray# out (lane +# (op *# 4#)) s2 of
        (# s3, v #) -> (# s3, word2Int# v #)) of
    (# _, c #) -> c

{-# NOINLINE selectWord64X8 #-}
-- | @set -> salt -> op -> lane -> lane@ over @Word64X8@.
selectWord64X8 :: Int# -> Int# -> Int# -> Int# -> Int#
selectWord64X8 set salt op lane =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord64X8 set salt out s1 of
      s2 -> case readWordArray# out (lane +# (op *# 8#)) s2 of
        (# s3, v #) -> (# s3, word2Int# v #)) of
    (# _, c #) -> c
