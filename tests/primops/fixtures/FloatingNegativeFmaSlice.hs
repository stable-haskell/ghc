-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0024 negative-FMA slice; pinned GHC 9.14 formulas are -x*y+z and
-- -x*y-z, with one final rounding. Native compile uses -O1 -mfma.
-- Observation policy fixed before capture: finite, zero, subnormal and
-- infinite results use exact raw bits. NaN results use only result /= result.
-- NaN payload/sign and a non-mfma C-library fallback are not qualified here.
-- All four zero-input sign combinations and exact cancellation are retained.
module FloatingNegativeFmaSlice (entry) where

import GHC.Exts

{-# NOINLINE floatAddBits #-}
floatAddBits :: Word# -> Word# -> Word# -> Int#
floatAddBits x y z = case fnmaddFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> word2Int# (word32ToWord# (castFloatToWord32# r))

{-# NOINLINE floatAddNaN #-}
floatAddNaN :: Word# -> Word# -> Word# -> Int#
floatAddNaN x y z = case fnmaddFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> neFloat# r r

{-# NOINLINE floatSubBits #-}
floatSubBits :: Word# -> Word# -> Word# -> Int#
floatSubBits x y z = case fnmsubFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> word2Int# (word32ToWord# (castFloatToWord32# r))

{-# NOINLINE floatSubNaN #-}
floatSubNaN :: Word# -> Word# -> Word# -> Int#
floatSubNaN x y z = case fnmsubFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> neFloat# r r

{-# NOINLINE doubleAddBits #-}
doubleAddBits :: Word# -> Word# -> Word# -> Int#
doubleAddBits x y z = case fnmaddDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> word2Int# (word64ToWord# (castDoubleToWord64# r))

{-# NOINLINE doubleAddNaN #-}
doubleAddNaN :: Word# -> Word# -> Word# -> Int#
doubleAddNaN x y z = case fnmaddDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> r /=## r

{-# NOINLINE doubleSubBits #-}
doubleSubBits :: Word# -> Word# -> Word# -> Int#
doubleSubBits x y z = case fnmsubDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> word2Int# (word64ToWord# (castDoubleToWord64# r))

{-# NOINLINE doubleSubNaN #-}
doubleSubNaN :: Word# -> Word# -> Word# -> Int#
doubleSubNaN x y z = case fnmsubDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> r /=## r

entry :: Int# -> Int#
entry n = case n of
  0# -> floatAddBits 0x40000000## 0x40400000## 0x40800000## -- Float Add: simple
  1# -> floatAddBits 0x3f800001## 0x3f7ffffe## 0x3f800000## -- Float Add: fused-positive
  2# -> floatAddBits 0x0## 0x3f800000## 0x0## -- Float Add: plus-zero-plus-zero
  3# -> floatAddBits 0x0## 0x3f800000## 0x80000000## -- Float Add: plus-zero-minus-zero
  4# -> floatAddBits 0x80000000## 0x3f800000## 0x0## -- Float Add: minus-zero-plus-zero
  5# -> floatAddBits 0x80000000## 0x3f800000## 0x80000000## -- Float Add: minus-zero-minus-zero
  6# -> floatAddBits 0x800000## 0x3f000000## 0x0## -- Float Add: negative-half-min-normal
  7# -> floatAddBits 0x1## 0x3f000000## 0x80000001## -- Float Add: negative-subnormal-tie-even
  8# -> floatAddBits 0x1## 0x3f000000## 0x80000000## -- Float Add: negative-underflow-tie-even
  9# -> floatAddBits 0x7f7fffff## 0x40000000## 0x7f7fffff## -- Float Add: negative-overflow-cancellation
  10# -> floatAddBits 0xff800000## 0x3f800000## 0x0## -- Float Add: positive-infinity
  11# -> floatAddBits 0x7f800000## 0x3f800000## 0x0## -- Float Add: negative-infinity
  12# -> floatAddNaN 0x7f800000## 0x0## 0x3f800000## -- Float Add: invalid-infinity-zero
  13# -> floatAddNaN 0x7fc12345## 0x3f800000## 0x0## -- Float Add: nan-input
  14# -> floatAddBits 0x3f800000## 0x3f800000## 0x3f800000## -- Float Add: exact-cancellation
  15# -> floatAddBits 0xc0000000## 0x40400000## 0x40800000## -- Float Add: negative-x
  16# -> floatSubBits 0x40000000## 0x40400000## 0x40800000## -- Float Sub: simple
  17# -> floatSubBits 0x3f800001## 0x3f7ffffe## 0xbf800000## -- Float Sub: fused-positive
  18# -> floatSubBits 0x0## 0x3f800000## 0x80000000## -- Float Sub: plus-zero-plus-zero
  19# -> floatSubBits 0x0## 0x3f800000## 0x0## -- Float Sub: plus-zero-minus-zero
  20# -> floatSubBits 0x80000000## 0x3f800000## 0x80000000## -- Float Sub: minus-zero-plus-zero
  21# -> floatSubBits 0x80000000## 0x3f800000## 0x0## -- Float Sub: minus-zero-minus-zero
  22# -> floatSubBits 0x800000## 0x3f000000## 0x80000000## -- Float Sub: negative-half-min-normal
  23# -> floatSubBits 0x1## 0x3f000000## 0x1## -- Float Sub: negative-subnormal-tie-even
  24# -> floatSubBits 0x1## 0x3f000000## 0x0## -- Float Sub: negative-underflow-tie-even
  25# -> floatSubBits 0x7f7fffff## 0x40000000## 0xff7fffff## -- Float Sub: negative-overflow-cancellation
  26# -> floatSubBits 0xff800000## 0x3f800000## 0x80000000## -- Float Sub: positive-infinity
  27# -> floatSubBits 0x7f800000## 0x3f800000## 0x80000000## -- Float Sub: negative-infinity
  28# -> floatSubNaN 0x7f800000## 0x0## 0xbf800000## -- Float Sub: invalid-infinity-zero
  29# -> floatSubNaN 0x7fc12345## 0x3f800000## 0x80000000## -- Float Sub: nan-input
  30# -> floatSubBits 0x3f800000## 0x3f800000## 0xbf800000## -- Float Sub: exact-cancellation
  31# -> floatSubBits 0xc0000000## 0x40400000## 0x40800000## -- Float Sub: negative-x
  32# -> doubleAddBits 0x4000000000000000## 0x4008000000000000## 0x4010000000000000## -- Double Add: simple
  33# -> doubleAddBits 0x3ff0000000000001## 0x3feffffffffffffe## 0x3ff0000000000000## -- Double Add: fused-positive
  34# -> doubleAddBits 0x0## 0x3ff0000000000000## 0x0## -- Double Add: plus-zero-plus-zero
  35# -> doubleAddBits 0x0## 0x3ff0000000000000## 0x8000000000000000## -- Double Add: plus-zero-minus-zero
  36# -> doubleAddBits 0x8000000000000000## 0x3ff0000000000000## 0x0## -- Double Add: minus-zero-plus-zero
  37# -> doubleAddBits 0x8000000000000000## 0x3ff0000000000000## 0x8000000000000000## -- Double Add: minus-zero-minus-zero
  38# -> doubleAddBits 0x10000000000000## 0x3fe0000000000000## 0x0## -- Double Add: negative-half-min-normal
  39# -> doubleAddBits 0x1## 0x3fe0000000000000## 0x8000000000000001## -- Double Add: negative-subnormal-tie-even
  40# -> doubleAddBits 0x1## 0x3fe0000000000000## 0x8000000000000000## -- Double Add: negative-underflow-tie-even
  41# -> doubleAddBits 0x7fefffffffffffff## 0x4000000000000000## 0x7fefffffffffffff## -- Double Add: negative-overflow-cancellation
  42# -> doubleAddBits 0xfff0000000000000## 0x3ff0000000000000## 0x0## -- Double Add: positive-infinity
  43# -> doubleAddBits 0x7ff0000000000000## 0x3ff0000000000000## 0x0## -- Double Add: negative-infinity
  44# -> doubleAddNaN 0x7ff0000000000000## 0x0## 0x3ff0000000000000## -- Double Add: invalid-infinity-zero
  45# -> doubleAddNaN 0x7ff8123456789abc## 0x3ff0000000000000## 0x0## -- Double Add: nan-input
  46# -> doubleAddBits 0x3ff0000000000000## 0x3ff0000000000000## 0x3ff0000000000000## -- Double Add: exact-cancellation
  47# -> doubleAddBits 0xc000000000000000## 0x4008000000000000## 0x4010000000000000## -- Double Add: negative-x
  48# -> doubleSubBits 0x4000000000000000## 0x4008000000000000## 0x4010000000000000## -- Double Sub: simple
  49# -> doubleSubBits 0x3ff0000000000001## 0x3feffffffffffffe## 0xbff0000000000000## -- Double Sub: fused-positive
  50# -> doubleSubBits 0x0## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: plus-zero-plus-zero
  51# -> doubleSubBits 0x0## 0x3ff0000000000000## 0x0## -- Double Sub: plus-zero-minus-zero
  52# -> doubleSubBits 0x8000000000000000## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: minus-zero-plus-zero
  53# -> doubleSubBits 0x8000000000000000## 0x3ff0000000000000## 0x0## -- Double Sub: minus-zero-minus-zero
  54# -> doubleSubBits 0x10000000000000## 0x3fe0000000000000## 0x8000000000000000## -- Double Sub: negative-half-min-normal
  55# -> doubleSubBits 0x1## 0x3fe0000000000000## 0x1## -- Double Sub: negative-subnormal-tie-even
  56# -> doubleSubBits 0x1## 0x3fe0000000000000## 0x0## -- Double Sub: negative-underflow-tie-even
  57# -> doubleSubBits 0x7fefffffffffffff## 0x4000000000000000## 0xffefffffffffffff## -- Double Sub: negative-overflow-cancellation
  58# -> doubleSubBits 0xfff0000000000000## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: positive-infinity
  59# -> doubleSubBits 0x7ff0000000000000## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: negative-infinity
  60# -> doubleSubNaN 0x7ff0000000000000## 0x0## 0xbff0000000000000## -- Double Sub: invalid-infinity-zero
  61# -> doubleSubNaN 0x7ff8123456789abc## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: nan-input
  62# -> doubleSubBits 0x3ff0000000000000## 0x3ff0000000000000## 0xbff0000000000000## -- Double Sub: exact-cancellation
  63# -> doubleSubBits 0xc000000000000000## 0x4008000000000000## 0x4010000000000000## -- Double Sub: negative-x
  _ -> -1#
