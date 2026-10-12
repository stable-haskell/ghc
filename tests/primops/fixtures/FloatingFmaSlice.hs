-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0024 first floating slice. Pinned GHC 9.14 source declares each FMA
-- with one final rounding. Compile native with -O1 -mfma; export with
-- ghc-jvm-frontend --jstg-out DIR -O1 -no-link FloatingFmaSlice.hs.
-- Observation policy fixed before capture: finite, signed-zero, subnormal
-- and infinite results use exact raw bits. NaN results use only result /=
-- result; GHC does not specify NaN payload or sign for these primops.
-- entry returns bits as Int# (Float is zero-extended) or the NaN predicate.
-- Indices and cases are deliberately fixed for the independent native oracle.
module FloatingFmaSlice (entry) where

import GHC.Exts

{-# NOINLINE floatAddBits #-}
floatAddBits :: Word# -> Word# -> Word# -> Int#
floatAddBits x y z = case fmaddFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> word2Int# (word32ToWord# (castFloatToWord32# r))

{-# NOINLINE floatAddNaN #-}
floatAddNaN :: Word# -> Word# -> Word# -> Int#
floatAddNaN x y z = case fmaddFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> neFloat# r r

{-# NOINLINE floatSubBits #-}
floatSubBits :: Word# -> Word# -> Word# -> Int#
floatSubBits x y z = case fmsubFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> word2Int# (word32ToWord# (castFloatToWord32# r))

{-# NOINLINE floatSubNaN #-}
floatSubNaN :: Word# -> Word# -> Word# -> Int#
floatSubNaN x y z = case fmsubFloat# (castWord32ToFloat# (wordToWord32# x)) (castWord32ToFloat# (wordToWord32# y)) (castWord32ToFloat# (wordToWord32# z)) of
  r -> neFloat# r r

{-# NOINLINE doubleAddBits #-}
doubleAddBits :: Word# -> Word# -> Word# -> Int#
doubleAddBits x y z = case fmaddDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> word2Int# (word64ToWord# (castDoubleToWord64# r))

{-# NOINLINE doubleAddNaN #-}
doubleAddNaN :: Word# -> Word# -> Word# -> Int#
doubleAddNaN x y z = case fmaddDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> r /=## r

{-# NOINLINE doubleSubBits #-}
doubleSubBits :: Word# -> Word# -> Word# -> Int#
doubleSubBits x y z = case fmsubDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> word2Int# (word64ToWord# (castDoubleToWord64# r))

{-# NOINLINE doubleSubNaN #-}
doubleSubNaN :: Word# -> Word# -> Word# -> Int#
doubleSubNaN x y z = case fmsubDouble# (castWord64ToDouble# (wordToWord64# x)) (castWord64ToDouble# (wordToWord64# y)) (castWord64ToDouble# (wordToWord64# z)) of
  r -> r /=## r

entry :: Int# -> Int#
entry n = case n of
  0# -> floatAddBits 0x40000000## 0x40400000## 0x40800000## -- Float Add: simple
  1# -> floatAddBits 0x3f800001## 0x3f7ffffe## 0xbf800000## -- Float Add: fused
  2# -> floatAddBits 0x0## 0x3f800000## 0x80000000## -- Float Add: positive-zero
  3# -> floatAddBits 0x80000000## 0x3f800000## 0x80000000## -- Float Add: negative-zero
  4# -> floatAddBits 0x800000## 0x3f000000## 0x0## -- Float Add: half-min-normal
  5# -> floatAddBits 0x1## 0x3f000000## 0x1## -- Float Add: subnormal-tie-even
  6# -> floatAddBits 0x1## 0x3f000000## 0x0## -- Float Add: underflow-tie-even
  7# -> floatAddBits 0x7f7fffff## 0x40000000## 0xff7fffff## -- Float Add: overflow-cancellation
  8# -> floatAddBits 0x7f800000## 0x3f800000## 0x0## -- Float Add: positive-infinity
  9# -> floatAddBits 0xff800000## 0x3f800000## 0x0## -- Float Add: negative-infinity
  10# -> floatAddNaN 0x7f800000## 0x0## 0x3f800000## -- Float Add: invalid-infinity-zero
  11# -> floatAddNaN 0x7fc12345## 0x3f800000## 0x0## -- Float Add: nan-input
  12# -> floatAddBits 0x3f800000## 0x3f800000## 0xbf800000## -- Float Add: exact-cancellation
  13# -> floatSubBits 0x40000000## 0x40400000## 0x40800000## -- Float Sub: simple
  14# -> floatSubBits 0x3f800001## 0x3f7ffffe## 0x3f800000## -- Float Sub: fused
  15# -> floatSubBits 0x0## 0x3f800000## 0x0## -- Float Sub: positive-zero
  16# -> floatSubBits 0x80000000## 0x3f800000## 0x0## -- Float Sub: negative-zero
  17# -> floatSubBits 0x800000## 0x3f000000## 0x80000000## -- Float Sub: half-min-normal
  18# -> floatSubBits 0x1## 0x3f000000## 0x80000001## -- Float Sub: subnormal-tie-even
  19# -> floatSubBits 0x1## 0x3f000000## 0x80000000## -- Float Sub: underflow-tie-even
  20# -> floatSubBits 0x7f7fffff## 0x40000000## 0x7f7fffff## -- Float Sub: overflow-cancellation
  21# -> floatSubBits 0x7f800000## 0x3f800000## 0x80000000## -- Float Sub: positive-infinity
  22# -> floatSubBits 0xff800000## 0x3f800000## 0x80000000## -- Float Sub: negative-infinity
  23# -> floatSubNaN 0x7f800000## 0x0## 0xbf800000## -- Float Sub: invalid-infinity-zero
  24# -> floatSubNaN 0x7fc12345## 0x3f800000## 0x80000000## -- Float Sub: nan-input
  25# -> floatSubBits 0x3f800000## 0x3f800000## 0x3f800000## -- Float Sub: exact-cancellation
  26# -> doubleAddBits 0x4000000000000000## 0x4008000000000000## 0x4010000000000000## -- Double Add: simple
  27# -> doubleAddBits 0x3ff0000000000001## 0x3feffffffffffffe## 0xbff0000000000000## -- Double Add: fused
  28# -> doubleAddBits 0x0## 0x3ff0000000000000## 0x8000000000000000## -- Double Add: positive-zero
  29# -> doubleAddBits 0x8000000000000000## 0x3ff0000000000000## 0x8000000000000000## -- Double Add: negative-zero
  30# -> doubleAddBits 0x10000000000000## 0x3fe0000000000000## 0x0## -- Double Add: half-min-normal
  31# -> doubleAddBits 0x1## 0x3fe0000000000000## 0x1## -- Double Add: subnormal-tie-even
  32# -> doubleAddBits 0x1## 0x3fe0000000000000## 0x0## -- Double Add: underflow-tie-even
  33# -> doubleAddBits 0x7fefffffffffffff## 0x4000000000000000## 0xffefffffffffffff## -- Double Add: overflow-cancellation
  34# -> doubleAddBits 0x7ff0000000000000## 0x3ff0000000000000## 0x0## -- Double Add: positive-infinity
  35# -> doubleAddBits 0xfff0000000000000## 0x3ff0000000000000## 0x0## -- Double Add: negative-infinity
  36# -> doubleAddNaN 0x7ff0000000000000## 0x0## 0x3ff0000000000000## -- Double Add: invalid-infinity-zero
  37# -> doubleAddNaN 0x7ff8123456789abc## 0x3ff0000000000000## 0x0## -- Double Add: nan-input
  38# -> doubleAddBits 0x3ff0000000000000## 0x3ff0000000000000## 0xbff0000000000000## -- Double Add: exact-cancellation
  39# -> doubleSubBits 0x4000000000000000## 0x4008000000000000## 0x4010000000000000## -- Double Sub: simple
  40# -> doubleSubBits 0x3ff0000000000001## 0x3feffffffffffffe## 0x3ff0000000000000## -- Double Sub: fused
  41# -> doubleSubBits 0x0## 0x3ff0000000000000## 0x0## -- Double Sub: positive-zero
  42# -> doubleSubBits 0x8000000000000000## 0x3ff0000000000000## 0x0## -- Double Sub: negative-zero
  43# -> doubleSubBits 0x10000000000000## 0x3fe0000000000000## 0x8000000000000000## -- Double Sub: half-min-normal
  44# -> doubleSubBits 0x1## 0x3fe0000000000000## 0x8000000000000001## -- Double Sub: subnormal-tie-even
  45# -> doubleSubBits 0x1## 0x3fe0000000000000## 0x8000000000000000## -- Double Sub: underflow-tie-even
  46# -> doubleSubBits 0x7fefffffffffffff## 0x4000000000000000## 0x7fefffffffffffff## -- Double Sub: overflow-cancellation
  47# -> doubleSubBits 0x7ff0000000000000## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: positive-infinity
  48# -> doubleSubBits 0xfff0000000000000## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: negative-infinity
  49# -> doubleSubNaN 0x7ff0000000000000## 0x0## 0xbff0000000000000## -- Double Sub: invalid-infinity-zero
  50# -> doubleSubNaN 0x7ff8123456789abc## 0x3ff0000000000000## 0x8000000000000000## -- Double Sub: nan-input
  51# -> doubleSubBits 0x3ff0000000000000## 0x3ff0000000000000## 0x3ff0000000000000## -- Double Sub: exact-cancellation
  _ -> -1#
