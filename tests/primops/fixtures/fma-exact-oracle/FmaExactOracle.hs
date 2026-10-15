-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Independent scalar-GHC oracle preparation; no captured results yet.
-- Every observation is one scalar FMA result, never a lane aggregate.
-- Inputs and selector identities are fixed here before any execution.
module FmaExactOracle (entry, selectorCount) where

import GHC.Exts

-- 2 widths * 4 variants * 24 triples * 2 observations, plus the default.
selectorCount :: Int
selectorCount = 385

-- Each table row is the exact raw (x,y,z) input, not an expected result.
-- The two tables share row meanings; README records all raw triples.
{-# NOINLINE floatInputs #-}
floatInputs :: Int# -> (# Word#, Word#, Word# #)
floatInputs row = case row of
  0# -> (# 0x3f800001##, 0x3f7ffffe##, 0xbf800000## #) -- cancellation, -z
  1# -> (# 0x3f800001##, 0x3f7ffffe##, 0x3f800000## #) -- cancellation, +z
  2# -> (# 0x3f800001##, 0x3f800001##, 0xbf800002## #) -- square residual
  3# -> (# 0x3f800000##, 0x3f800000##, 0x33800000## #) -- even tie
  4# -> (# 0x3f800001##, 0x3f800000##, 0x33800000## #) -- odd tie
  5# -> (# 0x00000000##, 0x3f800000##, 0x80000000## #) -- +0,+1,-0
  6# -> (# 0x80000000##, 0x3f800000##, 0x00000000## #) -- -0,+1,+0
  7# -> (# 0x80000000##, 0xbf800000##, 0x80000000## #) -- -0,-1,-0
  8# -> (# 0x00000000##, 0xbf800000##, 0x80000000## #) -- +0,-1,-0
  9# -> (# 0x00000001##, 0x3f000000##, 0x00000001## #) -- subnormal tie
  10# -> (# 0x00000001##, 0x3f000000##, 0x00000000## #) -- half min-subnormal
  11# -> (# 0x007fffff##, 0x3f800000##, 0x00000001## #) -- normal boundary
  12# -> (# 0x00800000##, 0x3f000000##, 0x807fffff## #) -- subnormal residual
  13# -> (# 0x00800000##, 0x00800000##, 0x80000000## #) -- deep underflow
  14# -> (# 0x7f7fffff##, 0x40000000##, 0xff7fffff## #) -- overflow cancellation
  15# -> (# 0x7f7fffff##, 0x40000000##, 0x7f7fffff## #) -- cancellation mirror
  16# -> (# 0x7f7fffff##, 0x3f800000##, 0xff7fffff## #) -- exact cancellation
  17# -> (# 0x7f800000##, 0x00000000##, 0x3f800000## #) -- infinity * zero
  18# -> (# 0x7f800000##, 0x3f800000##, 0xff800000## #) -- opposite infinities
  19# -> (# 0xff800000##, 0xbf800000##, 0xff800000## #) -- infinity sign path
  20# -> (# 0x7fc12345##, 0x40000000##, 0x3f800000## #) -- quiet NaN in x
  21# -> (# 0x3f800000##, 0x7f800001##, 0xbf800000## #) -- signaling NaN in y
  22# -> (# 0x3f800000##, 0x40000000##, 0xffc54321## #) -- negative quiet NaN in z
  23# -> (# 0xbfc00000##, 0x40100000##, 0x3f400000## #) -- asymmetric finite
  _ -> (# 0##, 0##, 0## #) -- unreachable from entry's bounded row decoder

{-# NOINLINE doubleInputs #-}
doubleInputs :: Int# -> (# Word#, Word#, Word# #)
doubleInputs row = case row of
  0# -> (# 0x3ff0000000000001##, 0x3feffffffffffffe##, 0xbff0000000000000## #)
  1# -> (# 0x3ff0000000000001##, 0x3feffffffffffffe##, 0x3ff0000000000000## #)
  2# -> (# 0x3ff0000000000001##, 0x3ff0000000000001##, 0xbff0000000000002## #)
  3# -> (# 0x3ff0000000000000##, 0x3ff0000000000000##, 0x3ca0000000000000## #)
  4# -> (# 0x3ff0000000000001##, 0x3ff0000000000000##, 0x3ca0000000000000## #)
  5# -> (# 0x0000000000000000##, 0x3ff0000000000000##, 0x8000000000000000## #)
  6# -> (# 0x8000000000000000##, 0x3ff0000000000000##, 0x0000000000000000## #)
  7# -> (# 0x8000000000000000##, 0xbff0000000000000##, 0x8000000000000000## #)
  8# -> (# 0x0000000000000000##, 0xbff0000000000000##, 0x8000000000000000## #)
  9# -> (# 0x0000000000000001##, 0x3fe0000000000000##, 0x0000000000000001## #)
  10# -> (# 0x0000000000000001##, 0x3fe0000000000000##, 0x0000000000000000## #)
  11# -> (# 0x000fffffffffffff##, 0x3ff0000000000000##, 0x0000000000000001## #)
  12# -> (# 0x0010000000000000##, 0x3fe0000000000000##, 0x800fffffffffffff## #)
  13# -> (# 0x0010000000000000##, 0x0010000000000000##, 0x8000000000000000## #)
  14# -> (# 0x7fefffffffffffff##, 0x4000000000000000##, 0xffefffffffffffff## #)
  15# -> (# 0x7fefffffffffffff##, 0x4000000000000000##, 0x7fefffffffffffff## #)
  16# -> (# 0x7fefffffffffffff##, 0x3ff0000000000000##, 0xffefffffffffffff## #)
  17# -> (# 0x7ff0000000000000##, 0x0000000000000000##, 0x3ff0000000000000## #)
  18# -> (# 0x7ff0000000000000##, 0x3ff0000000000000##, 0xfff0000000000000## #)
  19# -> (# 0xfff0000000000000##, 0xbff0000000000000##, 0xfff0000000000000## #)
  20# -> (# 0x7ff8123456789abc##, 0x4000000000000000##, 0x3ff0000000000000## #)
  21# -> (# 0x3ff0000000000000##, 0x7ff0000000000001##, 0xbff0000000000000## #)
  22# -> (# 0x3ff0000000000000##, 0x4000000000000000##, 0xfff8fedcba987654## #)
  23# -> (# 0xbff8000000000000##, 0x4002000000000000##, 0x3fe8000000000000## #)
  _ -> (# 0##, 0##, 0## #) -- unreachable from entry's bounded row decoder

-- Runtime operands cross these NOINLINE boundaries. Each arm invokes the
-- named scalar primitive directly: no multiply/add/negate reconstruction.
{-# NOINLINE applyFloat #-}
applyFloat :: Int# -> Float# -> Float# -> Float# -> Float#
applyFloat variant x y z = case variant of
  0# -> fmaddFloat# x y z
  1# -> fmsubFloat# x y z
  2# -> fnmaddFloat# x y z
  _ -> fnmsubFloat# x y z

{-# NOINLINE applyDouble #-}
applyDouble :: Int# -> Double# -> Double# -> Double# -> Double#
applyDouble variant x y z = case variant of
  0# -> fmaddDouble# x y z
  1# -> fmsubDouble# x y z
  2# -> fnmaddDouble# x y z
  _ -> fnmsubDouble# x y z

{-# NOINLINE observeFloat #-}
observeFloat :: Int# -> Int# -> Int# -> Int#
observeFloat variant row obs = case floatInputs row of
  (# x, y, z #) -> case applyFloat variant
      (castWord32ToFloat# (wordToWord32# x))
      (castWord32ToFloat# (wordToWord32# y))
      (castWord32ToFloat# (wordToWord32# z)) of
    r -> case neFloat# r r of
      nan -> case obs of
        0# -> case nan of
          1# -> word2Int# 0x7fc00000##
          _ -> word2Int# (word32ToWord# (castFloatToWord32# r))
        _ -> nan

{-# NOINLINE observeDouble #-}
observeDouble :: Int# -> Int# -> Int# -> Int#
observeDouble variant row obs = case doubleInputs row of
  (# x, y, z #) -> case applyDouble variant
      (castWord64ToDouble# (wordToWord64# x))
      (castWord64ToDouble# (wordToWord64# y))
      (castWord64ToDouble# (wordToWord64# z)) of
    r -> case r /=## r of
      nan -> case obs of
        0# -> case nan of
          1# -> word2Int# 0x7ff8000000000000##
          _ -> word2Int# (word64ToWord# (castDoubleToWord64# r))
        _ -> nan

-- n = 192*obs + 96*width + 24*variant + row:
-- obs 0 bits / 1 NaN flag; width 0 Float / 1 Double; variant 0..3;
-- row 0..23. Selectors 0..383 observe results, 384 probes the default.
-- Every negative or >=384 argument returns -1; no masking aliases rows.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n <# 0# of
  1# -> -1#
  _ -> case n <# 384# of
    1# ->
      let c = remInt# n 192#
          variant = quotInt# (remInt# c 96#) 24#
          row = remInt# c 24#
          obs = quotInt# n 192#
      in case c <# 96# of
        1# -> observeFloat variant row obs
        _ -> observeDouble variant row obs
    _ -> -1#
