-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0024 SIMD-ARITH scalar-model reference (single-sourced lane truth).
--
-- Native vector code is uncompilable on the oracle, so the heavy
-- differential (SIMD-S1 D9-O1, coordinator-run) compares the JVM vector leg
-- against THIS scalar model lane by lane. Both legs share one index
-- encoding and one line format:
--
--   n = op * 100000 + kind * 100 + lane, printed as "<n> <dec|NaN>".
--
-- Ops: 0 = plus, 1 = minus, 2 = times, 3 = divide, 4 = negate. Kinds are the
-- pinned ALL_VECTOR_TYPES order (0 = Int8X16 .. 29 = DoubleX8). <dec> is the
-- unsigned decimal rendering of the canonical 64-bit lane pattern (float
-- lanes zero-extended to 64 bits). Float/double lanes whose result isNaN
-- print as the token NaN on BOTH legs (payload/sign are hardware-defined,
-- documented target-defined); every other lane compares bit-exact,
-- including +0, -0, +Inf, and -Inf.
--
-- Lane VALUE functions (laneA/laneB) are shared with the JVM-leg vector
-- program (VecArithVector.hs imports this module), so operand truth cannot
-- skew between legs. Integer arithmetic wraps modulo 2^elemBits via
-- narrow-then-re-extend; float/double lanes use the scalar IEEE 754
-- primops on cast bit patterns.
module VecArithScalar
  ( entry
  , validEntry
  , isNanEntry
  , opOf
  , kindOf
  , laneOf
  , lanesOf
  , wclassOf
  , laneA
  , laneB
  ) where

import GHC.Exts
import GHC.Prim

-- Width classes: 0 = I8, 1 = I16, 2 = I32, 3 = I64,
--                4 = W8, 5 = W16, 6 = W32, 7 = W64,
--                8 = F32, 9 = F64.
wclassOf :: Int# -> Int#
wclassOf kind = case kind of
  0# -> 0#
  1# -> 1#
  2# -> 2#
  3# -> 3#
  4# -> 0#
  5# -> 1#
  6# -> 2#
  7# -> 3#
  8# -> 0#
  9# -> 1#
  10# -> 2#
  11# -> 3#
  12# -> 4#
  13# -> 5#
  14# -> 6#
  15# -> 7#
  16# -> 4#
  17# -> 5#
  18# -> 6#
  19# -> 7#
  20# -> 4#
  21# -> 5#
  22# -> 6#
  23# -> 7#
  24# -> 8#
  25# -> 9#
  26# -> 8#
  27# -> 9#
  28# -> 8#
  _ -> 9#

lanesOf :: Int# -> Int#
lanesOf kind = case kind of
  0# -> 16#
  1# -> 8#
  2# -> 4#
  3# -> 2#
  4# -> 32#
  5# -> 16#
  6# -> 8#
  7# -> 4#
  8# -> 64#
  9# -> 32#
  10# -> 16#
  11# -> 8#
  12# -> 16#
  13# -> 8#
  14# -> 4#
  15# -> 2#
  16# -> 32#
  17# -> 16#
  18# -> 8#
  19# -> 4#
  20# -> 64#
  21# -> 32#
  22# -> 16#
  23# -> 8#
  24# -> 4#
  25# -> 2#
  26# -> 8#
  27# -> 4#
  28# -> 16#
  _ -> 8#

opOf :: Int# -> Int#
opOf n = n `quotInt#` 100000#

kindOf :: Int# -> Int#
kindOf n = (n `remInt#` 100000#) `quotInt#` 100#

laneOf :: Int# -> Int#
laneOf n = n `remInt#` 100#

-- 1# iff n names a real (op, kind, lane) triple of this slice:
-- plus/minus/times cover all 30 kinds, divide the 6 float/double kinds,
-- negate the 18 signed kinds. INTDIV (quot/rem) is OUT of this slice.
validEntry :: Int# -> Int#
validEntry n = go (opOf n) (kindOf n) (laneOf n)
  where
    go op kind lane = case () of
      _ | isTrue# (op <# 0#) || isTrue# (op ># 4#) -> 0#
        | isTrue# (kind <# 0#) || isTrue# (kind ># 29#) -> 0#
        | isTrue# (lane <# 0#) || isTrue# (lane >=# lanesOf kind) -> 0#
        | isTrue# (op ==# 3#) && isTrue# (kind <# 24#) -> 0#
        | isTrue# (op ==# 4#)
          && isTrue# (kind ># 11#) && isTrue# (kind <# 24#) -> 0#
        | otherwise -> 1#

-- Integer lane patterns (raw Word#; kernels narrow per width). The fixed
-- rows carry narrow and wide edges (127/128/255, 32767/32768/65535,
-- 2^31/2^32 edges, 2^63/2^64 edges); the mix arm spreads kind/lane entropy.
intLaneA :: Int# -> Int# -> Word#
intLaneA kind lane = case lane `remInt#` 16# of
  0# -> 0##
  1# -> 1##
  2# -> 2##
  3# -> 127##
  4# -> 128##
  5# -> 255##
  6# -> 32767##
  7# -> 32768##
  8# -> 65535##
  9# -> 4294967295##
  10# -> 2147483647##
  11# -> 2147483648##
  12# -> 9223372036854775807##
  13# -> 9223372036854775808##
  14# -> 18446744073709551615##
  _ -> plusWord# (timesWord# (int2Word# lane) 2654435761##)
                 (timesWord# (int2Word# kind) 40503##)

intLaneB :: Int# -> Int# -> Word#
intLaneB kind lane = case lane `remInt#` 16# of
  0# -> 1##
  1# -> 2##
  2# -> 0##
  3# -> 3##
  4# -> 255##
  5# -> 256##
  6# -> 65535##
  7# -> 65536##
  8# -> 4294967295##
  9# -> 4294967296##
  10# -> 127##
  11# -> 128##
  12# -> 32767##
  13# -> 32768##
  14# -> 18446744073709551615##
  _ -> plusWord# (timesWord# (int2Word# lane) 2246822519##)
                 (plusWord# (timesWord# (int2Word# kind) 3266489917##) 11##)

-- Float lane patterns (raw binary32, zero-extended): signed zeros, 1/-1,
-- infinities, quiet NaNs (plain + payload), subnormal edges, max finite.
fltLaneA :: Int# -> Word#
fltLaneA lane = case lane `remInt#` 12# of
  0# -> 0x00000000##
  1# -> 0x80000000##
  2# -> 0x3F800000##
  3# -> 0xBF800000##
  4# -> 0x7F800000##
  5# -> 0xFF800000##
  6# -> 0x7FC00000##
  7# -> 0x7FC00001##
  8# -> 0x00000001##
  9# -> 0x007FFFFF##
  10# -> 0x7F7FFFFF##
  _ -> 0x4B3D8365##

-- Rotated so divide-by-zero arms (+-0 divisors) land on different lanes
-- than the A zeros, across the 4/8/16 float lane counts.
fltLaneB :: Int# -> Word#
fltLaneB lane = case (lane +# 5#) `remInt#` 12# of
  0# -> 0x40000000##
  1# -> 0x00000000##
  2# -> 0xC0000000##
  3# -> 0x80000000##
  4# -> 0x3F000000##
  5# -> 0x40400000##
  6# -> 0x7F800000##
  7# -> 0x00000001##
  8# -> 0x3F800000##
  9# -> 0xBF800000##
  10# -> 0x7FC00000##
  _ -> 0xC0A00000##

dblLaneA :: Int# -> Word#
dblLaneA lane = case lane `remInt#` 12# of
  0# -> 0x0000000000000000##
  1# -> 0x8000000000000000##
  2# -> 0x3FF0000000000000##
  3# -> 0xBFF0000000000000##
  4# -> 0x7FF0000000000000##
  5# -> 0xFFF0000000000000##
  6# -> 0x7FF8000000000000##
  7# -> 0x7FF8000000000001##
  8# -> 0x0000000000000001##
  9# -> 0x000FFFFFFFFFFFFF##
  10# -> 0x7FEFFFFFFFFFFFFF##
  _ -> 0x4123D8365A1B2C3D##

dblLaneB :: Int# -> Word#
dblLaneB lane = case (lane +# 5#) `remInt#` 12# of
  0# -> 0x4000000000000000##
  1# -> 0x0000000000000000##
  2# -> 0xC000000000000000##
  3# -> 0x8000000000000000##
  4# -> 0x3FE0000000000000##
  5# -> 0x4008000000000000##
  6# -> 0x7FF0000000000000##
  7# -> 0x0000000000000001##
  8# -> 0x3FF0000000000000##
  9# -> 0xBFF0000000000000##
  10# -> 0x7FF8000000000000##
  _ -> 0xC014000000000000##

laneA :: Int# -> Int# -> Word#
laneA kind lane = case wclassOf kind of
  8# -> fltLaneA lane
  9# -> dblLaneA lane
  _ -> intLaneA kind lane

laneB :: Int# -> Int# -> Word#
laneB kind lane = case wclassOf kind of
  8# -> fltLaneB lane
  9# -> dblLaneB lane
  _ -> intLaneB kind lane

-- Narrowing wrappers: wrap a raw 64-bit result into canonical lane bits.
narrowI8 :: Word# -> Word#
narrowI8 w = int2Word# (int8ToInt# (intToInt8# (word2Int# w)))

narrowI16 :: Word# -> Word#
narrowI16 w = int2Word# (int16ToInt# (intToInt16# (word2Int# w)))

narrowI32 :: Word# -> Word#
narrowI32 w = int2Word# (int32ToInt# (intToInt32# (word2Int# w)))

narrowW8 :: Word# -> Word#
narrowW8 w = word8ToWord# (wordToWord8# w)

narrowW16 :: Word# -> Word#
narrowW16 w = word16ToWord# (wordToWord16# w)

narrowW32 :: Word# -> Word#
narrowW32 w = word32ToWord# (wordToWord32# w)

-- Scalar float/double lanes, one function per op (primops are not
-- first-class values, so the operator is inlined at each call site).
f32Add :: Word# -> Word# -> Word#
f32Add a b = word32ToWord# (castFloatToWord32#
  (plusFloat# (castWord32ToFloat# (wordToWord32# a))
              (castWord32ToFloat# (wordToWord32# b))))

f32Sub :: Word# -> Word# -> Word#
f32Sub a b = word32ToWord# (castFloatToWord32#
  (minusFloat# (castWord32ToFloat# (wordToWord32# a))
               (castWord32ToFloat# (wordToWord32# b))))

f32Mul :: Word# -> Word# -> Word#
f32Mul a b = word32ToWord# (castFloatToWord32#
  (timesFloat# (castWord32ToFloat# (wordToWord32# a))
               (castWord32ToFloat# (wordToWord32# b))))

f32Div :: Word# -> Word# -> Word#
f32Div a b = word32ToWord# (castFloatToWord32#
  (divideFloat# (castWord32ToFloat# (wordToWord32# a))
                (castWord32ToFloat# (wordToWord32# b))))

f64Add :: Word# -> Word# -> Word#
f64Add a b = word64ToWord# (castDoubleToWord64#
  ((+##) (castWord64ToDouble# (wordToWord64# a))
               (castWord64ToDouble# (wordToWord64# b))))

f64Sub :: Word# -> Word# -> Word#
f64Sub a b = word64ToWord# (castDoubleToWord64#
  ((-##) (castWord64ToDouble# (wordToWord64# a))
                (castWord64ToDouble# (wordToWord64# b))))

f64Mul :: Word# -> Word# -> Word#
f64Mul a b = word64ToWord# (castDoubleToWord64#
  ((*##) (castWord64ToDouble# (wordToWord64# a))
                (castWord64ToDouble# (wordToWord64# b))))

f64Div :: Word# -> Word# -> Word#
f64Div a b = word64ToWord# (castDoubleToWord64#
  ((/##) (castWord64ToDouble# (wordToWord64# a))
                 (castWord64ToDouble# (wordToWord64# b))))

addK :: Int# -> Word# -> Word# -> Word#
addK wc a b = case wc of
  0# -> narrowI8 (plusWord# a b)
  1# -> narrowI16 (plusWord# a b)
  2# -> narrowI32 (plusWord# a b)
  3# -> plusWord# a b
  4# -> narrowW8 (plusWord# a b)
  5# -> narrowW16 (plusWord# a b)
  6# -> narrowW32 (plusWord# a b)
  7# -> plusWord# a b
  8# -> f32Add a b
  _ -> f64Add a b

subK :: Int# -> Word# -> Word# -> Word#
subK wc a b = case wc of
  0# -> narrowI8 (minusWord# a b)
  1# -> narrowI16 (minusWord# a b)
  2# -> narrowI32 (minusWord# a b)
  3# -> minusWord# a b
  4# -> narrowW8 (minusWord# a b)
  5# -> narrowW16 (minusWord# a b)
  6# -> narrowW32 (minusWord# a b)
  7# -> minusWord# a b
  8# -> f32Sub a b
  _ -> f64Sub a b

mulK :: Int# -> Word# -> Word# -> Word#
mulK wc a b = case wc of
  0# -> narrowI8 (timesWord# a b)
  1# -> narrowI16 (timesWord# a b)
  2# -> narrowI32 (timesWord# a b)
  3# -> timesWord# a b
  4# -> narrowW8 (timesWord# a b)
  5# -> narrowW16 (timesWord# a b)
  6# -> narrowW32 (timesWord# a b)
  7# -> timesWord# a b
  8# -> f32Mul a b
  _ -> f64Mul a b

-- Divide exists only for F32/F64 in this slice; other classes are
-- unreachable (validEntry excludes them) and yield zero.
divK :: Int# -> Word# -> Word# -> Word#
divK wc a b = case wc of
  8# -> f32Div a b
  9# -> f64Div a b
  _ -> 0##

-- Negate exists only for signed classes in this slice; unsigned classes
-- are unreachable (validEntry excludes them) but still wrap-negate.
negK :: Int# -> Word# -> Word#
negK wc a = case wc of
  0# -> narrowI8 (minusWord# 0## a)
  1# -> narrowI16 (minusWord# 0## a)
  2# -> narrowI32 (minusWord# 0## a)
  3# -> minusWord# 0## a
  4# -> narrowW8 (minusWord# 0## a)
  5# -> narrowW16 (minusWord# 0## a)
  6# -> narrowW32 (minusWord# 0## a)
  7# -> minusWord# 0## a
  8# -> word32ToWord# (castFloatToWord32#
          (negateFloat# (castWord32ToFloat# (wordToWord32# a))))
  _ -> word64ToWord# (castDoubleToWord64#
         (negateDouble# (castWord64ToDouble# (wordToWord64# a))))

applyOp :: Int# -> Int# -> Word# -> Word# -> Word#
applyOp op wc a b = case op of
  0# -> addK wc a b
  1# -> subK wc a b
  2# -> mulK wc a b
  3# -> divK wc a b
  _ -> negK wc a

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case validEntry n of
  0# -> 0#
  _ -> word2Int# (applyOp (opOf n) (wclassOf (kindOf n))
                   (laneA (kindOf n) (laneOf n)) (laneB (kindOf n) (laneOf n)))

-- 1# iff n is valid and its float/double result lane isNaN (NaN lanes
-- print as NaN on both legs; payload/sign HW-defined, target-defined).
{-# NOINLINE isNanEntry #-}
isNanEntry :: Int# -> Int#
isNanEntry n = case validEntry n of
  0# -> 0#
  _ -> case wclassOf (kindOf n) of
    8# -> case castWord32ToFloat# (wordToWord32# (int2Word# (entry n))) of
      f -> neFloat# f f
    9# -> case castWord64ToDouble# (wordToWord64# (int2Word# (entry n))) of
      d -> (/=##) d d
    _ -> 0#
