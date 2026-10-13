-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0024 float-conversions slice: sqrtFloat#, float2Int#,
-- float2Double# and double2Float# are unary one-word-slot pure primops.
-- Native compile with pinned GHC -O1; export with
-- ghc-jvm-frontend --jstg-out DIR -O1 -no-link FloatingConversionsSlice.hs.
-- Observation policy fixed before capture: finite float results use exact
-- raw binary32 bits (zero-extended to Int#); finite double results use
-- exact raw binary64 bits; float2Int# results are the truncated Int#
-- (defined only for finite inputs in [-2^63,2^63)); NaN results use only
-- the self-inequality predicate, never payload or sign. Indices 27-31
-- (float2Int# of below-min, plus-2^63, infinities and NaN) are
-- native-undefined observation-only cases: the native value is recorded
-- as observed and never normalised to JVM f2l saturation/NaN-zero.
module FloatingConversionsSlice (entry) where

import GHC.Exts

{-# NOINLINE sqrtBits #-}
sqrtBits :: Word# -> Int#
sqrtBits x = case sqrtFloat# (castWord32ToFloat# (wordToWord32# x)) of
  r -> word2Int# (word32ToWord# (castFloatToWord32# r))

{-# NOINLINE sqrtNaN #-}
sqrtNaN :: Word# -> Int#
sqrtNaN x = case sqrtFloat# (castWord32ToFloat# (wordToWord32# x)) of
  r -> neFloat# r r

{-# NOINLINE f2i #-}
f2i :: Word# -> Int#
f2i x = float2Int# (castWord32ToFloat# (wordToWord32# x))

{-# NOINLINE widenBits #-}
widenBits :: Word# -> Int#
widenBits x = case float2Double# (castWord32ToFloat# (wordToWord32# x)) of
  r -> word2Int# (word64ToWord# (castDoubleToWord64# r))

{-# NOINLINE widenNaN #-}
widenNaN :: Word# -> Int#
widenNaN x = case float2Double# (castWord32ToFloat# (wordToWord32# x)) of
  r -> r /=## r

{-# NOINLINE narrowBits #-}
narrowBits :: Word# -> Int#
narrowBits x = case double2Float# (castWord64ToDouble# (wordToWord64# x)) of
  r -> word2Int# (word32ToWord# (castFloatToWord32# r))

{-# NOINLINE narrowNaN #-}
narrowNaN :: Word# -> Int#
narrowNaN x = case double2Float# (castWord64ToDouble# (wordToWord64# x)) of
  r -> neFloat# r r

entry :: Int# -> Int#
entry n = case n of
  0# -> sqrtBits 0x00000000## -- Sqrt: plus-zero
  1# -> sqrtBits 0x80000000## -- Sqrt: minus-zero
  2# -> sqrtBits 0x3f800000## -- Sqrt: one
  3# -> sqrtBits 0x40800000## -- Sqrt: four
  4# -> sqrtBits 0x40000000## -- Sqrt: two
  5# -> sqrtBits 0x00000001## -- Sqrt: min-subnormal
  6# -> sqrtBits 0x007fffff## -- Sqrt: max-subnormal
  7# -> sqrtBits 0x00800000## -- Sqrt: min-normal
  8# -> sqrtBits 0x7f7fffff## -- Sqrt: max-float
  9# -> sqrtBits 0x7f800000## -- Sqrt: plus-infinity
  10# -> sqrtNaN 0xbf800000## -- Sqrt: negative-one
  11# -> sqrtNaN 0xff800000## -- Sqrt: minus-infinity
  12# -> sqrtNaN 0x7fc12345## -- Sqrt: nan-input
  13# -> sqrtNaN 0x80000001## -- Sqrt: negative-subnormal
  14# -> sqrtBits 0x3f000000## -- Sqrt: half
  15# -> sqrtBits 0x3dcccccd## -- Sqrt: tenth-float
  16# -> f2i 0x00000000## -- F2I: plus-zero
  17# -> f2i 0x80000000## -- F2I: minus-zero
  18# -> f2i 0x3fc00000## -- F2I: one-and-half
  19# -> f2i 0xbfc00000## -- F2I: minus-one-and-half
  20# -> f2i 0x3fffffff## -- F2I: below-two
  21# -> f2i 0xbfffffff## -- F2I: above-minus-two
  22# -> f2i 0x5e800000## -- F2I: two-to-62
  23# -> f2i 0xdf000000## -- F2I: minus-two-to-63
  24# -> f2i 0x5effffff## -- F2I: largest-below-two-to-63
  25# -> f2i 0x42f6e979## -- F2I: fraction-123
  26# -> f2i 0xbf666666## -- F2I: minus-fraction-zero
  27# -> f2i 0xdf000001## -- F2I-UNDEF: below-minus-two-to-63
  28# -> f2i 0x5f000000## -- F2I-UNDEF: plus-two-to-63
  29# -> f2i 0x7f800000## -- F2I-UNDEF: plus-infinity
  30# -> f2i 0xff800000## -- F2I-UNDEF: minus-infinity
  31# -> f2i 0x7fc00000## -- F2I-UNDEF: nan-input
  32# -> widenBits 0x00000000## -- Widen: plus-zero
  33# -> widenBits 0x80000000## -- Widen: minus-zero
  34# -> widenBits 0x3f800000## -- Widen: one
  35# -> widenBits 0xbf800000## -- Widen: minus-one
  36# -> widenBits 0x00000001## -- Widen: min-subnormal
  37# -> widenBits 0x007fffff## -- Widen: max-subnormal
  38# -> widenBits 0x00800000## -- Widen: min-normal
  39# -> widenBits 0x7f7fffff## -- Widen: max-float
  40# -> widenBits 0x3dcccccd## -- Widen: tenth-float
  41# -> widenBits 0x40200000## -- Widen: two-and-half
  42# -> widenBits 0x3f800001## -- Widen: one-plus-ulp
  43# -> widenBits 0x7f800000## -- Widen: plus-infinity
  44# -> widenBits 0xff800000## -- Widen: minus-infinity
  45# -> widenNaN 0x7fc00000## -- Widen: nan-canonical
  46# -> widenNaN 0x7fc12345## -- Widen: nan-payload
  47# -> widenBits 0xff7fffff## -- Widen: minus-max-float
  48# -> narrowBits 0x0000000000000000## -- Narrow: plus-zero
  49# -> narrowBits 0x8000000000000000## -- Narrow: minus-zero
  50# -> narrowBits 0x3ff0000000000000## -- Narrow: one
  51# -> narrowBits 0x3fb999999999999a## -- Narrow: tenth-double
  52# -> narrowBits 0x3ff0000010000000## -- Narrow: midpoint-even-to-one
  53# -> narrowBits 0x3ff0000030000000## -- Narrow: midpoint-even-to-two-ulp
  54# -> narrowBits 0x3690000000000000## -- Narrow: half-min-subnormal
  55# -> narrowBits 0x36a8000000000000## -- Narrow: three-half-min-subnormal
  56# -> narrowBits 0x0000000000000001## -- Narrow: double-min-subnormal
  57# -> narrowBits 0x7fefffffffffffff## -- Narrow: double-max
  58# -> narrowBits 0x47efffffefffffff## -- Narrow: overflow-below-threshold
  59# -> narrowBits 0x47effffff0000000## -- Narrow: overflow-at-threshold
  60# -> narrowBits 0x47effffff0000001## -- Narrow: overflow-above-threshold
  61# -> narrowBits 0x7ff0000000000000## -- Narrow: plus-infinity
  62# -> narrowBits 0xfff0000000000000## -- Narrow: minus-infinity
  63# -> narrowNaN 0x7ff8123456789abc## -- Narrow: nan-input
  _ -> -1#
