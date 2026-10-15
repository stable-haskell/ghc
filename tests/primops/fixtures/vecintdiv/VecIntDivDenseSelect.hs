-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Single-lane entry for the SIMD integral quot/rem dense corpus.
--
-- Status: blocked-on-producer-adoption. This module dispatches to the
-- dense vector probes in 'VecIntDivVector', which use the same
-- @quot<E>X<N>#@/@rem<E>X<N>#@ primops the pinned aarch64 native
-- backend rejects; it is authored for review and for capture once the
-- optional vector producer is adopted. It MUST NOT be compiled or
-- executed by GHC in this lane.
--
-- Entry shape (@Int# -> Int#@, following the @SizedQuotRemSlice.entry@
-- pattern and the 'VecIntDivSelect' encoding with the edge @(set,
-- salt)@ replaced by the dense base index): the argument is masked to
-- 31 bits, then decoded by successive @quotInt#@/@remInt#@ division
-- (all operands non-negative, so the model-side @div@/@mod@ mirror
-- agrees):
--
-- * @lane = n mod 64@ (bits 0-5; precondition: @lane < N@ of the kind)
-- * @op = (n div 64) mod 2@ (bit 6; 0 = quot lane, 1 = rem lane)
-- * @base = (n div 128) mod 4@ (bits 7-8; index into 'basePairs')
-- * @ki = (n div 512) mod 32@ (bits 9-13; index into 'kinds' order)
-- * bits 14-30 are reserved and ignored (the consumer always encodes 0)
--
-- The entry runs the ACTUAL 'VecIntDivVector' probe for @(kind,
-- base)@: the two input arrays are filled in-module per the dense row
-- contract of 'VecIntDivScalarModel.inputRows' (boundary lanes, then
-- the @3a+7i@/@3b+5i+1@ varying pattern over the selected base pair),
-- frozen, and passed to the kind's @vecQuotRem*@ operator into a
-- fresh 2*N output array (quot vector at scalar element 0, rem vector
-- at scalar element N, dense lane order); the EXACT width-correct lane
-- is then read at index @lane@ (@op = 0@) or @N + lane@ (@op = 1@)
-- with the kind's native read primop. No division is reimplemented
-- here.
--
-- Result contract: the raw lane value widened to @Int#@ exactly like
-- the @tag*@ folds (signed lanes sign-extended, unsigned lanes
-- zero-extended, 64-bit lanes identity). The oracle side compares
-- via the @canonical@ width mirror, so a @Word64@ MAX lane arrives as
-- the @Int#@ bit pattern @-1#@, matching the TSV column @2^64-1@
-- after normalization.
--
-- Contract limits: @base@ is always in @0..3@ and @op@ in @0..1@ by
-- construction; @ki@ values @24..31@ deterministically alias kind 23
-- via the default arm (out of contract, same as 'VecIntDivEntry');
-- @lane >= N@ is out of contract (the caller enumerates only valid
-- lanes; an out-of-range index would read past the 2*N array).
-- Zero-divisor rows never appear: that edge is INTDIV-EDGE-001,
-- pinned outside this entry (same policy as 'VecIntDivSelect': the
-- frozen refusal shape @REFUSE \/ ArithmeticException@ belongs to the
-- edge corpus and fails LOUD in the dense consumer).
--
-- Consumer: @VecIntDivDenseHaskellCheck@ enumerates @(kind, base, op,
-- lane)@ selectors over the compiled entry (96 row-sets, 1680 rows,
-- 3360 selectors) and compares each observed scalar against the
-- unchanged dense TSV bytes (the @(q, r)@ columns are
-- 'VecIntDivScalarModel.expectQuotRem' over 'inputRows', printed by
-- the committed 'VecIntDivDriver').
module VecIntDivDenseSelect (denseSelectedEntry) where

import GHC.Exts
import VecIntDivVector
  ( vecQuotRemInt8X16
  , vecQuotRemInt8X32
  , vecQuotRemInt8X64
  , vecQuotRemInt16X8
  , vecQuotRemInt16X16
  , vecQuotRemInt16X32
  , vecQuotRemInt32X4
  , vecQuotRemInt32X8
  , vecQuotRemInt32X16
  , vecQuotRemInt64X2
  , vecQuotRemInt64X4
  , vecQuotRemInt64X8
  , vecQuotRemWord8X16
  , vecQuotRemWord8X32
  , vecQuotRemWord8X64
  , vecQuotRemWord16X8
  , vecQuotRemWord16X16
  , vecQuotRemWord16X32
  , vecQuotRemWord32X4
  , vecQuotRemWord32X8
  , vecQuotRemWord32X16
  , vecQuotRemWord64X2
  , vecQuotRemWord64X4
  , vecQuotRemWord64X8
  )

-- | Single-lane entry: masked argument split into
-- @(lane, op, base, kind)@, dispatched to the per-kind dense probe
-- plus an exact single-lane read.
{-# NOINLINE denseSelectedEntry #-}
denseSelectedEntry :: Int# -> Int#
denseSelectedEntry n0 =
  let n = andI# n0 0x7FFFFFFF#
      lane = n `remInt#` 64#
      t1 = n `quotInt#` 64#
      op = t1 `remInt#` 2#
      t2 = t1 `quotInt#` 2#
      base = t2 `remInt#` 4#
      t3 = t2 `quotInt#` 4#
      ki = t3 `remInt#` 32#
  in case ki of
    0# -> selectDenseInt8X16 base op lane
    1# -> selectDenseInt8X32 base op lane
    2# -> selectDenseInt8X64 base op lane
    3# -> selectDenseInt16X8 base op lane
    4# -> selectDenseInt16X16 base op lane
    5# -> selectDenseInt16X32 base op lane
    6# -> selectDenseInt32X4 base op lane
    7# -> selectDenseInt32X8 base op lane
    8# -> selectDenseInt32X16 base op lane
    9# -> selectDenseInt64X2 base op lane
    10# -> selectDenseInt64X4 base op lane
    11# -> selectDenseInt64X8 base op lane
    12# -> selectDenseWord8X16 base op lane
    13# -> selectDenseWord8X32 base op lane
    14# -> selectDenseWord8X64 base op lane
    15# -> selectDenseWord16X8 base op lane
    16# -> selectDenseWord16X16 base op lane
    17# -> selectDenseWord16X32 base op lane
    18# -> selectDenseWord32X4 base op lane
    19# -> selectDenseWord32X8 base op lane
    20# -> selectDenseWord32X16 base op lane
    21# -> selectDenseWord64X2 base op lane
    22# -> selectDenseWord64X4 base op lane
    _ -> selectDenseWord64X8 base op lane

-- | Committed base pairs (mirrors 'VecIntDivScalarModel.basePairs'
-- order). The entry masks @base@ to 2 bits, so the default arm is
-- base 3.
basePair :: Int# -> (# Int#, Int# #)
basePair 0# = (# 29#, -11# #)
basePair 1# = (# -517#, 104729# #)
basePair 2# = (# 0#, 1# #)
basePair _ = (# -1#, -1# #)

-- Lane narrowing (mirrors 'VecIntDivScalarModel.canonical') and the
-- narrowed-zero guard (the @nz(0) = 1@ rule compares AFTER narrowing).
-- Same spellings as 'VecIntDivEdgeVector'.

narrowI8 :: Int# -> Int#
narrowI8 v = int8ToInt# (intToInt8# v)

nzI8 :: Int# -> Int#
nzI8 v = let w = narrowI8 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowW8 :: Int# -> Int#
narrowW8 v = word2Int# (word8ToWord# (wordToWord8# (int2Word# v)))

nzW8 :: Int# -> Int#
nzW8 v = let w = narrowW8 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowI16 :: Int# -> Int#
narrowI16 v = int16ToInt# (intToInt16# v)

nzI16 :: Int# -> Int#
nzI16 v = let w = narrowI16 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowW16 :: Int# -> Int#
narrowW16 v = word2Int# (word16ToWord# (wordToWord16# (int2Word# v)))

nzW16 :: Int# -> Int#
nzW16 v = let w = narrowW16 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowI32 :: Int# -> Int#
narrowI32 v = int32ToInt# (intToInt32# v)

nzI32 :: Int# -> Int#
nzI32 v = let w = narrowI32 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowW32 :: Int# -> Int#
narrowW32 v = word2Int# (word32ToWord# (wordToWord32# (int2Word# v)))

nzW32 :: Int# -> Int#
nzW32 v = let w = narrowW32 v in case w ==# 0# of
  1# -> 1#
  _ -> w

-- | 64-bit narrowing is the identity: 'Int#' arithmetic already wraps
-- mod 2^64, exactly like the model.
narrowI64 :: Int# -> Int#
narrowI64 v = v

nzI64 :: Int# -> Int#
nzI64 v = case v ==# 0# of
  1# -> 1#
  _ -> v

narrowW64 :: Int# -> Int#
narrowW64 v = v

nzW64 :: Int# -> Int#
nzW64 v = case v ==# 0# of
  1# -> 1#
  _ -> v

-- Dense varying lanes (mirror the @varying@ arm of 'inputRows'):
-- @x = wrap(3a+7i+(odd?0x51:0))@,
-- @y = nz(wrap(3b+5i+1+(odd?0x23:0)))@.

denseVaryingI8 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingI8 a b i = case andI# i 1# of
  0# -> (# narrowI8 (3# *# a +# 7# *# i)
        , nzI8 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowI8 (3# *# a +# 7# *# i +# 0x51#)
       , nzI8 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

denseVaryingW8 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingW8 a b i = case andI# i 1# of
  0# -> (# narrowW8 (3# *# a +# 7# *# i)
        , nzW8 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowW8 (3# *# a +# 7# *# i +# 0x51#)
       , nzW8 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

denseVaryingI16 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingI16 a b i = case andI# i 1# of
  0# -> (# narrowI16 (3# *# a +# 7# *# i)
        , nzI16 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowI16 (3# *# a +# 7# *# i +# 0x51#)
       , nzI16 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

denseVaryingW16 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingW16 a b i = case andI# i 1# of
  0# -> (# narrowW16 (3# *# a +# 7# *# i)
        , nzW16 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowW16 (3# *# a +# 7# *# i +# 0x51#)
       , nzW16 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

denseVaryingI32 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingI32 a b i = case andI# i 1# of
  0# -> (# narrowI32 (3# *# a +# 7# *# i)
        , nzI32 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowI32 (3# *# a +# 7# *# i +# 0x51#)
       , nzI32 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

denseVaryingW32 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingW32 a b i = case andI# i 1# of
  0# -> (# narrowW32 (3# *# a +# 7# *# i)
        , nzW32 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowW32 (3# *# a +# 7# *# i +# 0x51#)
       , nzW32 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

denseVaryingI64 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingI64 a b i = case andI# i 1# of
  0# -> (# narrowI64 (3# *# a +# 7# *# i)
        , nzI64 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowI64 (3# *# a +# 7# *# i +# 0x51#)
       , nzI64 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

denseVaryingW64 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
denseVaryingW64 a b i = case andI# i 1# of
  0# -> (# narrowW64 (3# *# a +# 7# *# i)
        , nzW64 (3# *# b +# 5# *# i +# 1#) #)
  _ -> (# narrowW64 (3# *# a +# 7# *# i +# 0x51#)
       , nzW64 (3# *# b +# 5# *# i +# 1# +# 0x23#) #)

-- Per-class @(a, b, nb, lane)@ dispatch (mirrors 'inputRows'):
-- lanes below @nb@ take the boundary table
-- @[(MIN,1),(MIN,2),(MAX,-1|MAX),(0,1)]@, the rest vary. @nb@ is
-- @min 4 (N-1)@ of the kind, so lane @N-1@ is always varying.

densePairI8 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairI8 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# -128#, 1# #)
    1# -> (# -128#, 2# #)
    2# -> (# 127#, -1# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingI8 a b i

densePairW8 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairW8 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# 0#, 1# #)
    1# -> (# 0#, 2# #)
    2# -> (# 255#, 255# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingW8 a b i

densePairI16 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairI16 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# -32768#, 1# #)
    1# -> (# -32768#, 2# #)
    2# -> (# 32767#, -1# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingI16 a b i

densePairW16 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairW16 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# 0#, 1# #)
    1# -> (# 0#, 2# #)
    2# -> (# 65535#, 65535# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingW16 a b i

densePairI32 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairI32 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# -2147483648#, 1# #)
    1# -> (# -2147483648#, 2# #)
    2# -> (# 2147483647#, -1# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingI32 a b i

densePairW32 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairW32 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# 0#, 1# #)
    1# -> (# 0#, 2# #)
    2# -> (# 4294967295#, 4294967295# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingW32 a b i

densePairI64 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairI64 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# (negateInt# 9223372036854775807# -# 1#), 1# #)
    1# -> (# (negateInt# 9223372036854775807# -# 1#), 2# #)
    2# -> (# 9223372036854775807#, -1# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingI64 a b i

densePairW64 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
densePairW64 a b nb i = case i <# nb of
  1# -> case i of
    0# -> (# 0#, 1# #)
    1# -> (# 0#, 2# #)
    2# -> (# -1#, -1# #)
    _ -> (# 0#, 1# #)
  _ -> denseVaryingW64 a b i

-- Per-class fill loops:
-- @a -> b -> nb -> lanes -> mx -> my -> i -> s@.

fillDenseI8 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseI8 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairI8 a b nb i of
    (# x, y #) -> case writeInt8Array# mx i (intToInt8# x) s of
      s1 -> case writeInt8Array# my i (intToInt8# y) s1 of
        s2 -> fillDenseI8 a b nb lanes mx my (i +# 1#) s2

fillDenseW8 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseW8 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairW8 a b nb i of
    (# x, y #) -> case writeWord8Array# mx i (wordToWord8# (int2Word# x)) s of
      s1 -> case writeWord8Array# my i (wordToWord8# (int2Word# y)) s1 of
        s2 -> fillDenseW8 a b nb lanes mx my (i +# 1#) s2

fillDenseI16 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseI16 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairI16 a b nb i of
    (# x, y #) -> case writeInt16Array# mx i (intToInt16# x) s of
      s1 -> case writeInt16Array# my i (intToInt16# y) s1 of
        s2 -> fillDenseI16 a b nb lanes mx my (i +# 1#) s2

fillDenseW16 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseW16 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairW16 a b nb i of
    (# x, y #) -> case writeWord16Array# mx i (wordToWord16# (int2Word# x)) s of
      s1 -> case writeWord16Array# my i (wordToWord16# (int2Word# y)) s1 of
        s2 -> fillDenseW16 a b nb lanes mx my (i +# 1#) s2

fillDenseI32 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseI32 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairI32 a b nb i of
    (# x, y #) -> case writeInt32Array# mx i (intToInt32# x) s of
      s1 -> case writeInt32Array# my i (intToInt32# y) s1 of
        s2 -> fillDenseI32 a b nb lanes mx my (i +# 1#) s2

fillDenseW32 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseW32 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairW32 a b nb i of
    (# x, y #) -> case writeWord32Array# mx i (wordToWord32# (int2Word# x)) s of
      s1 -> case writeWord32Array# my i (wordToWord32# (int2Word# y)) s1 of
        s2 -> fillDenseW32 a b nb lanes mx my (i +# 1#) s2

fillDenseI64 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseI64 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairI64 a b nb i of
    (# x, y #) -> case writeIntArray# mx i x s of
      s1 -> case writeIntArray# my i y s1 of
        s2 -> fillDenseI64 a b nb lanes mx my (i +# 1#) s2

fillDenseW64 :: Int# -> Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillDenseW64 a b nb lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case densePairW64 a b nb i of
    (# x, y #) -> case writeWordArray# mx i (int2Word# x) s of
      s1 -> case writeWordArray# my i (int2Word# y) s1 of
        s2 -> fillDenseW64 a b nb lanes mx my (i +# 1#) s2

-- Per-kind @base -> op -> lane -> lane value@ selectors. Each fills
-- the two N-lane input arrays per the dense row contract for its base
-- pair (@nb = min 4 (N-1)@ boundary lanes, the rest varying),
-- freezes them, runs its 'VecIntDivVector' probe into the 2*N-lane
-- output array, and reads the single selected lane with the kind's
-- native read primop at index @lane@ (@op = 0@, quot lanes) or
-- @N + lane@ (@op = 1@, rem lanes). Widening matches the @tag*@
-- folds: sign-extension for signed lanes, zero-extension for
-- unsigned lanes, identity for 64-bit lanes. Precondition:
-- @lane < N@.

{-# NOINLINE selectDenseInt8X16 #-}
-- | @base -> op -> lane -> lane@ over @Int8X16@.
selectDenseInt8X16 :: Int# -> Int# -> Int# -> Int#
selectDenseInt8X16 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseI8 a b 4# 16# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemInt8X16 xa ya out s6 of
                    s7 -> case readInt8Array# out (lane +# (op *# 16#)) s7 of
                      (# s8, v #) -> (# s8, int8ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt8X32 #-}
-- | @base -> op -> lane -> lane@ over @Int8X32@.
selectDenseInt8X32 :: Int# -> Int# -> Int# -> Int#
selectDenseInt8X32 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseI8 a b 4# 32# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemInt8X32 xa ya out s6 of
                    s7 -> case readInt8Array# out (lane +# (op *# 32#)) s7 of
                      (# s8, v #) -> (# s8, int8ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt8X64 #-}
-- | @base -> op -> lane -> lane@ over @Int8X64@.
selectDenseInt8X64 :: Int# -> Int# -> Int# -> Int#
selectDenseInt8X64 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseI8 a b 4# 64# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemInt8X64 xa ya out s6 of
                    s7 -> case readInt8Array# out (lane +# (op *# 64#)) s7 of
                      (# s8, v #) -> (# s8, int8ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt16X8 #-}
-- | @base -> op -> lane -> lane@ over @Int16X8@.
selectDenseInt16X8 :: Int# -> Int# -> Int# -> Int#
selectDenseInt16X8 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseI16 a b 4# 8# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemInt16X8 xa ya out s6 of
                    s7 -> case readInt16Array# out (lane +# (op *# 8#)) s7 of
                      (# s8, v #) -> (# s8, int16ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt16X16 #-}
-- | @base -> op -> lane -> lane@ over @Int16X16@.
selectDenseInt16X16 :: Int# -> Int# -> Int# -> Int#
selectDenseInt16X16 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseI16 a b 4# 16# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemInt16X16 xa ya out s6 of
                    s7 -> case readInt16Array# out (lane +# (op *# 16#)) s7 of
                      (# s8, v #) -> (# s8, int16ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt16X32 #-}
-- | @base -> op -> lane -> lane@ over @Int16X32@.
selectDenseInt16X32 :: Int# -> Int# -> Int# -> Int#
selectDenseInt16X32 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseI16 a b 4# 32# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemInt16X32 xa ya out s6 of
                    s7 -> case readInt16Array# out (lane +# (op *# 32#)) s7 of
                      (# s8, v #) -> (# s8, int16ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt32X4 #-}
-- | @base -> op -> lane -> lane@ over @Int32X4@.
selectDenseInt32X4 :: Int# -> Int# -> Int# -> Int#
selectDenseInt32X4 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseI32 a b 3# 4# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemInt32X4 xa ya out s6 of
                    s7 -> case readInt32Array# out (lane +# (op *# 4#)) s7 of
                      (# s8, v #) -> (# s8, int32ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt32X8 #-}
-- | @base -> op -> lane -> lane@ over @Int32X8@.
selectDenseInt32X8 :: Int# -> Int# -> Int# -> Int#
selectDenseInt32X8 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseI32 a b 4# 8# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemInt32X8 xa ya out s6 of
                    s7 -> case readInt32Array# out (lane +# (op *# 8#)) s7 of
                      (# s8, v #) -> (# s8, int32ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt32X16 #-}
-- | @base -> op -> lane -> lane@ over @Int32X16@.
selectDenseInt32X16 :: Int# -> Int# -> Int# -> Int#
selectDenseInt32X16 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseI32 a b 4# 16# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemInt32X16 xa ya out s6 of
                    s7 -> case readInt32Array# out (lane +# (op *# 16#)) s7 of
                      (# s8, v #) -> (# s8, int32ToInt# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt64X2 #-}
-- | @base -> op -> lane -> lane@ over @Int64X2@.
selectDenseInt64X2 :: Int# -> Int# -> Int# -> Int#
selectDenseInt64X2 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseI64 a b 1# 2# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemInt64X2 xa ya out s6 of
                    s7 -> case readIntArray# out (lane +# (op *# 2#)) s7 of
                      (# s8, v #) -> (# s8, v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt64X4 #-}
-- | @base -> op -> lane -> lane@ over @Int64X4@.
selectDenseInt64X4 :: Int# -> Int# -> Int# -> Int#
selectDenseInt64X4 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseI64 a b 3# 4# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemInt64X4 xa ya out s6 of
                    s7 -> case readIntArray# out (lane +# (op *# 4#)) s7 of
                      (# s8, v #) -> (# s8, v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseInt64X8 #-}
-- | @base -> op -> lane -> lane@ over @Int64X8@.
selectDenseInt64X8 :: Int# -> Int# -> Int# -> Int#
selectDenseInt64X8 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseI64 a b 4# 8# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemInt64X8 xa ya out s6 of
                    s7 -> case readIntArray# out (lane +# (op *# 8#)) s7 of
                      (# s8, v #) -> (# s8, v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord8X16 #-}
-- | @base -> op -> lane -> lane@ over @Word8X16@.
selectDenseWord8X16 :: Int# -> Int# -> Int# -> Int#
selectDenseWord8X16 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseW8 a b 4# 16# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemWord8X16 xa ya out s6 of
                    s7 -> case readWord8Array# out (lane +# (op *# 16#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word8ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord8X32 #-}
-- | @base -> op -> lane -> lane@ over @Word8X32@.
selectDenseWord8X32 :: Int# -> Int# -> Int# -> Int#
selectDenseWord8X32 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseW8 a b 4# 32# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemWord8X32 xa ya out s6 of
                    s7 -> case readWord8Array# out (lane +# (op *# 32#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word8ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord8X64 #-}
-- | @base -> op -> lane -> lane@ over @Word8X64@.
selectDenseWord8X64 :: Int# -> Int# -> Int# -> Int#
selectDenseWord8X64 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseW8 a b 4# 64# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemWord8X64 xa ya out s6 of
                    s7 -> case readWord8Array# out (lane +# (op *# 64#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word8ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord16X8 #-}
-- | @base -> op -> lane -> lane@ over @Word16X8@.
selectDenseWord16X8 :: Int# -> Int# -> Int# -> Int#
selectDenseWord16X8 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseW16 a b 4# 8# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemWord16X8 xa ya out s6 of
                    s7 -> case readWord16Array# out (lane +# (op *# 8#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word16ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord16X16 #-}
-- | @base -> op -> lane -> lane@ over @Word16X16@.
selectDenseWord16X16 :: Int# -> Int# -> Int# -> Int#
selectDenseWord16X16 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseW16 a b 4# 16# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemWord16X16 xa ya out s6 of
                    s7 -> case readWord16Array# out (lane +# (op *# 16#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word16ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord16X32 #-}
-- | @base -> op -> lane -> lane@ over @Word16X32@.
selectDenseWord16X32 :: Int# -> Int# -> Int# -> Int#
selectDenseWord16X32 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseW16 a b 4# 32# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemWord16X32 xa ya out s6 of
                    s7 -> case readWord16Array# out (lane +# (op *# 32#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word16ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord32X4 #-}
-- | @base -> op -> lane -> lane@ over @Word32X4@.
selectDenseWord32X4 :: Int# -> Int# -> Int# -> Int#
selectDenseWord32X4 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseW32 a b 3# 4# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemWord32X4 xa ya out s6 of
                    s7 -> case readWord32Array# out (lane +# (op *# 4#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word32ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord32X8 #-}
-- | @base -> op -> lane -> lane@ over @Word32X8@.
selectDenseWord32X8 :: Int# -> Int# -> Int# -> Int#
selectDenseWord32X8 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseW32 a b 4# 8# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemWord32X8 xa ya out s6 of
                    s7 -> case readWord32Array# out (lane +# (op *# 8#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word32ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord32X16 #-}
-- | @base -> op -> lane -> lane@ over @Word32X16@.
selectDenseWord32X16 :: Int# -> Int# -> Int# -> Int#
selectDenseWord32X16 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseW32 a b 4# 16# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemWord32X16 xa ya out s6 of
                    s7 -> case readWord32Array# out (lane +# (op *# 16#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# (word32ToWord# v) #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord64X2 #-}
-- | @base -> op -> lane -> lane@ over @Word64X2@.
selectDenseWord64X2 :: Int# -> Int# -> Int# -> Int#
selectDenseWord64X2 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 16# s0 of
        (# s1, mx #) -> case newByteArray# 16# s1 of
          (# s2, my #) -> case fillDenseW64 a b 1# 2# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 32# s5 of
                  (# s6, out #) -> case vecQuotRemWord64X2 xa ya out s6 of
                    s7 -> case readWordArray# out (lane +# (op *# 2#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord64X4 #-}
-- | @base -> op -> lane -> lane@ over @Word64X4@.
selectDenseWord64X4 :: Int# -> Int# -> Int# -> Int#
selectDenseWord64X4 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 32# s0 of
        (# s1, mx #) -> case newByteArray# 32# s1 of
          (# s2, my #) -> case fillDenseW64 a b 3# 4# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 64# s5 of
                  (# s6, out #) -> case vecQuotRemWord64X4 xa ya out s6 of
                    s7 -> case readWordArray# out (lane +# (op *# 4#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# v #)) of
        (# _, c #) -> c

{-# NOINLINE selectDenseWord64X8 #-}
-- | @base -> op -> lane -> lane@ over @Word64X8@.
selectDenseWord64X8 :: Int# -> Int# -> Int# -> Int#
selectDenseWord64X8 base op lane =
  case basePair base of
    (# a, b #) ->
      case runRW# (\s0 -> case newByteArray# 64# s0 of
        (# s1, mx #) -> case newByteArray# 64# s1 of
          (# s2, my #) -> case fillDenseW64 a b 4# 8# mx my 0# s2 of
            s3 -> case unsafeFreezeByteArray# mx s3 of
              (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
                (# s5, ya #) -> case newByteArray# 128# s5 of
                  (# s6, out #) -> case vecQuotRemWord64X8 xa ya out s6 of
                    s7 -> case readWordArray# out (lane +# (op *# 8#)) s7 of
                      (# s8, v #) -> (# s8, word2Int# v #)) of
        (# _, c #) -> c
