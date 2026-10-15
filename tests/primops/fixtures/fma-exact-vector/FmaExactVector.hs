-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Source preparation: actual vector FMA, one selected result lane per call.
-- No execution or producer-route qualification is implied by this source.
module FmaExactVector (entry, scalarSelector, selectorCount) where

import GHC.Exts
-- Pinned GHC.Exts hides these vector FMA primops; import exactly the 24 names.
import GHC.Prim
  ( fmaddFloatX4#, fmsubFloatX4#, fnmaddFloatX4#, fnmsubFloatX4#
  , fmaddFloatX8#, fmsubFloatX8#, fnmaddFloatX8#, fnmsubFloatX8#
  , fmaddFloatX16#, fmsubFloatX16#, fnmaddFloatX16#, fnmsubFloatX16#
  , fmaddDoubleX2#, fmsubDoubleX2#, fnmaddDoubleX2#, fnmsubDoubleX2#
  , fmaddDoubleX4#, fmsubDoubleX4#, fnmaddDoubleX4#, fnmsubDoubleX4#
  , fmaddDoubleX8#, fmsubDoubleX8#, fnmaddDoubleX8#, fnmsubDoubleX8#
  )

-- Sum of lane counts is 42: 42 * 4 variants * 24 rows * 2 observations.
selectorCount :: Int
selectorCount = 8065

-- Exact input tables copied from scalar oracle commit 68846bcb.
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

-- Each physical lane gets its own triple row; no vector input is a splat.
-- Valid baseRow 0..23 and lane 0..15 make this sum nonnegative and bounded.
{-# NOINLINE floatOperand #-}
floatOperand :: Int# -> Int# -> Int# -> Float#
floatOperand component baseRow lane =
  case floatInputs (remInt# (baseRow +# lane) 24#) of
    (# x, y, z #) -> case component of
      0# -> castWord32ToFloat# (wordToWord32# x)
      1# -> castWord32ToFloat# (wordToWord32# y)
      _ -> castWord32ToFloat# (wordToWord32# z)

{-# NOINLINE doubleOperand #-}
doubleOperand :: Int# -> Int# -> Int# -> Double#
doubleOperand component baseRow lane =
  case doubleInputs (remInt# (baseRow +# lane) 24#) of
    (# x, y, z #) -> case component of
      0# -> castWord64ToDouble# (wordToWord64# x)
      1# -> castWord64ToDouble# (wordToWord64# y)
      _ -> castWord64ToDouble# (wordToWord64# z)

-- Canonical NaNs and raw non-NaNs use precisely scalar oracle 68846bcb's policy.
-- obs 0 is bits; obs 1 is the separately returned classification observation.
{-# NOINLINE observeFloat #-}
observeFloat :: Int# -> Float# -> Int#
observeFloat obs r = case neFloat# r r of
  nan -> case obs of
    0# -> case nan of
      1# -> word2Int# 0x7fc00000##
      _ -> word2Int# (word32ToWord# (castFloatToWord32# r))
    _ -> nan

{-# NOINLINE observeDouble #-}
observeDouble :: Int# -> Double# -> Int#
observeDouble obs r = case r /=## r of
  nan -> case obs of
    0# -> case nan of
      1# -> word2Int# 0x7ff8000000000000##
      _ -> word2Int# (word64ToWord# (castDoubleToWord64# r))
    _ -> nan

-- Each operation helper accepts three runtime vector operands and calls the
-- named primitive directly. Private fallback arms are unreachable via decode.
{-# NOINLINE packInputsFloatX4 #-}
packInputsFloatX4 :: Int# -> Int# -> FloatX4#
packInputsFloatX4 component baseRow = packFloatX4#
  (# floatOperand component baseRow 0#
   , floatOperand component baseRow 1#
   , floatOperand component baseRow 2#
   , floatOperand component baseRow 3#
   #)

{-# NOINLINE applyFloatX4 #-}
applyFloatX4 :: Int# -> FloatX4# -> FloatX4# -> FloatX4# -> FloatX4#
applyFloatX4 variant x y z = case variant of
  0# -> fmaddFloatX4# x y z
  1# -> fmsubFloatX4# x y z
  2# -> fnmaddFloatX4# x y z
  3# -> fnmsubFloatX4# x y z
  _ -> x -- unreachable: variant is decoded in 0..3

{-# NOINLINE runFloatX4 #-}
runFloatX4 :: Int# -> Int# -> Int# -> Int# -> Int#
runFloatX4 variant baseRow lane obs =
  case applyFloatX4 variant
      (packInputsFloatX4 0# baseRow)
      (packInputsFloatX4 1# baseRow)
      (packInputsFloatX4 2# baseRow) of
    result -> case unpackFloatX4# result of
      (# r0, r1, r2, r3 #) -> case lane of
        0# -> observeFloat obs r0
        1# -> observeFloat obs r1
        2# -> observeFloat obs r2
        3# -> observeFloat obs r3
        _ -> -1# -- preserve refusal if this private helper is miscalled

{-# NOINLINE packInputsFloatX8 #-}
packInputsFloatX8 :: Int# -> Int# -> FloatX8#
packInputsFloatX8 component baseRow = packFloatX8#
  (# floatOperand component baseRow 0#
   , floatOperand component baseRow 1#
   , floatOperand component baseRow 2#
   , floatOperand component baseRow 3#
   , floatOperand component baseRow 4#
   , floatOperand component baseRow 5#
   , floatOperand component baseRow 6#
   , floatOperand component baseRow 7#
   #)

{-# NOINLINE applyFloatX8 #-}
applyFloatX8 :: Int# -> FloatX8# -> FloatX8# -> FloatX8# -> FloatX8#
applyFloatX8 variant x y z = case variant of
  0# -> fmaddFloatX8# x y z
  1# -> fmsubFloatX8# x y z
  2# -> fnmaddFloatX8# x y z
  3# -> fnmsubFloatX8# x y z
  _ -> x -- unreachable: variant is decoded in 0..3

{-# NOINLINE runFloatX8 #-}
runFloatX8 :: Int# -> Int# -> Int# -> Int# -> Int#
runFloatX8 variant baseRow lane obs =
  case applyFloatX8 variant
      (packInputsFloatX8 0# baseRow)
      (packInputsFloatX8 1# baseRow)
      (packInputsFloatX8 2# baseRow) of
    result -> case unpackFloatX8# result of
      (# r0, r1, r2, r3, r4, r5, r6, r7 #) -> case lane of
        0# -> observeFloat obs r0
        1# -> observeFloat obs r1
        2# -> observeFloat obs r2
        3# -> observeFloat obs r3
        4# -> observeFloat obs r4
        5# -> observeFloat obs r5
        6# -> observeFloat obs r6
        7# -> observeFloat obs r7
        _ -> -1# -- preserve refusal if this private helper is miscalled

{-# NOINLINE packInputsFloatX16 #-}
packInputsFloatX16 :: Int# -> Int# -> FloatX16#
packInputsFloatX16 component baseRow = packFloatX16#
  (# floatOperand component baseRow 0#
   , floatOperand component baseRow 1#
   , floatOperand component baseRow 2#
   , floatOperand component baseRow 3#
   , floatOperand component baseRow 4#
   , floatOperand component baseRow 5#
   , floatOperand component baseRow 6#
   , floatOperand component baseRow 7#
   , floatOperand component baseRow 8#
   , floatOperand component baseRow 9#
   , floatOperand component baseRow 10#
   , floatOperand component baseRow 11#
   , floatOperand component baseRow 12#
   , floatOperand component baseRow 13#
   , floatOperand component baseRow 14#
   , floatOperand component baseRow 15#
   #)

{-# NOINLINE applyFloatX16 #-}
applyFloatX16 :: Int# -> FloatX16# -> FloatX16# -> FloatX16# -> FloatX16#
applyFloatX16 variant x y z = case variant of
  0# -> fmaddFloatX16# x y z
  1# -> fmsubFloatX16# x y z
  2# -> fnmaddFloatX16# x y z
  3# -> fnmsubFloatX16# x y z
  _ -> x -- unreachable: variant is decoded in 0..3

{-# NOINLINE runFloatX16 #-}
runFloatX16 :: Int# -> Int# -> Int# -> Int# -> Int#
runFloatX16 variant baseRow lane obs =
  case applyFloatX16 variant
      (packInputsFloatX16 0# baseRow)
      (packInputsFloatX16 1# baseRow)
      (packInputsFloatX16 2# baseRow) of
    result -> case unpackFloatX16# result of
      (# r0, r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13, r14, r15 #) -> case lane of
        0# -> observeFloat obs r0
        1# -> observeFloat obs r1
        2# -> observeFloat obs r2
        3# -> observeFloat obs r3
        4# -> observeFloat obs r4
        5# -> observeFloat obs r5
        6# -> observeFloat obs r6
        7# -> observeFloat obs r7
        8# -> observeFloat obs r8
        9# -> observeFloat obs r9
        10# -> observeFloat obs r10
        11# -> observeFloat obs r11
        12# -> observeFloat obs r12
        13# -> observeFloat obs r13
        14# -> observeFloat obs r14
        15# -> observeFloat obs r15
        _ -> -1# -- preserve refusal if this private helper is miscalled

{-# NOINLINE packInputsDoubleX2 #-}
packInputsDoubleX2 :: Int# -> Int# -> DoubleX2#
packInputsDoubleX2 component baseRow = packDoubleX2#
  (# doubleOperand component baseRow 0#
   , doubleOperand component baseRow 1#
   #)

{-# NOINLINE applyDoubleX2 #-}
applyDoubleX2 :: Int# -> DoubleX2# -> DoubleX2# -> DoubleX2# -> DoubleX2#
applyDoubleX2 variant x y z = case variant of
  0# -> fmaddDoubleX2# x y z
  1# -> fmsubDoubleX2# x y z
  2# -> fnmaddDoubleX2# x y z
  3# -> fnmsubDoubleX2# x y z
  _ -> x -- unreachable: variant is decoded in 0..3

{-# NOINLINE runDoubleX2 #-}
runDoubleX2 :: Int# -> Int# -> Int# -> Int# -> Int#
runDoubleX2 variant baseRow lane obs =
  case applyDoubleX2 variant
      (packInputsDoubleX2 0# baseRow)
      (packInputsDoubleX2 1# baseRow)
      (packInputsDoubleX2 2# baseRow) of
    result -> case unpackDoubleX2# result of
      (# r0, r1 #) -> case lane of
        0# -> observeDouble obs r0
        1# -> observeDouble obs r1
        _ -> -1# -- preserve refusal if this private helper is miscalled

{-# NOINLINE packInputsDoubleX4 #-}
packInputsDoubleX4 :: Int# -> Int# -> DoubleX4#
packInputsDoubleX4 component baseRow = packDoubleX4#
  (# doubleOperand component baseRow 0#
   , doubleOperand component baseRow 1#
   , doubleOperand component baseRow 2#
   , doubleOperand component baseRow 3#
   #)

{-# NOINLINE applyDoubleX4 #-}
applyDoubleX4 :: Int# -> DoubleX4# -> DoubleX4# -> DoubleX4# -> DoubleX4#
applyDoubleX4 variant x y z = case variant of
  0# -> fmaddDoubleX4# x y z
  1# -> fmsubDoubleX4# x y z
  2# -> fnmaddDoubleX4# x y z
  3# -> fnmsubDoubleX4# x y z
  _ -> x -- unreachable: variant is decoded in 0..3

{-# NOINLINE runDoubleX4 #-}
runDoubleX4 :: Int# -> Int# -> Int# -> Int# -> Int#
runDoubleX4 variant baseRow lane obs =
  case applyDoubleX4 variant
      (packInputsDoubleX4 0# baseRow)
      (packInputsDoubleX4 1# baseRow)
      (packInputsDoubleX4 2# baseRow) of
    result -> case unpackDoubleX4# result of
      (# r0, r1, r2, r3 #) -> case lane of
        0# -> observeDouble obs r0
        1# -> observeDouble obs r1
        2# -> observeDouble obs r2
        3# -> observeDouble obs r3
        _ -> -1# -- preserve refusal if this private helper is miscalled

{-# NOINLINE packInputsDoubleX8 #-}
packInputsDoubleX8 :: Int# -> Int# -> DoubleX8#
packInputsDoubleX8 component baseRow = packDoubleX8#
  (# doubleOperand component baseRow 0#
   , doubleOperand component baseRow 1#
   , doubleOperand component baseRow 2#
   , doubleOperand component baseRow 3#
   , doubleOperand component baseRow 4#
   , doubleOperand component baseRow 5#
   , doubleOperand component baseRow 6#
   , doubleOperand component baseRow 7#
   #)

{-# NOINLINE applyDoubleX8 #-}
applyDoubleX8 :: Int# -> DoubleX8# -> DoubleX8# -> DoubleX8# -> DoubleX8#
applyDoubleX8 variant x y z = case variant of
  0# -> fmaddDoubleX8# x y z
  1# -> fmsubDoubleX8# x y z
  2# -> fnmaddDoubleX8# x y z
  3# -> fnmsubDoubleX8# x y z
  _ -> x -- unreachable: variant is decoded in 0..3

{-# NOINLINE runDoubleX8 #-}
runDoubleX8 :: Int# -> Int# -> Int# -> Int# -> Int#
runDoubleX8 variant baseRow lane obs =
  case applyDoubleX8 variant
      (packInputsDoubleX8 0# baseRow)
      (packInputsDoubleX8 1# baseRow)
      (packInputsDoubleX8 2# baseRow) of
    result -> case unpackDoubleX8# result of
      (# r0, r1, r2, r3, r4, r5, r6, r7 #) -> case lane of
        0# -> observeDouble obs r0
        1# -> observeDouble obs r1
        2# -> observeDouble obs r2
        3# -> observeDouble obs r3
        4# -> observeDouble obs r4
        5# -> observeDouble obs r5
        6# -> observeDouble obs r6
        7# -> observeDouble obs r7
        _ -> -1# -- preserve refusal if this private helper is miscalled

-- Shape offsets 0,768,2304,5376,5760,6528; block size is 192*lanes.
-- Within a shape: k = 2*((24*variant + baseRow)*lanes + lane) + obs.
-- Callers guard 0 <= n < 8064 before decode. No modulo aliases invalid n.
{-# NOINLINE decode #-}
decode :: Int# -> (# Int#, Int#, Int#, Int#, Int# #)
decode n = case n <# 768# of
  1# -> decodeShape 0# 4# n
  _ -> case n <# 2304# of
    1# -> decodeShape 1# 8# (n -# 768#)
    _ -> case n <# 5376# of
      1# -> decodeShape 2# 16# (n -# 2304#)
      _ -> case n <# 5760# of
        1# -> decodeShape 3# 2# (n -# 5376#)
        _ -> case n <# 6528# of
          1# -> decodeShape 4# 4# (n -# 5760#)
          _ -> decodeShape 5# 8# (n -# 6528#)

{-# NOINLINE decodeShape #-}
decodeShape :: Int# -> Int# -> Int# -> (# Int#, Int#, Int#, Int#, Int# #)
decodeShape shape lanes k =
  let obs = remInt# k 2#
      t = quotInt# k 2#
      lane = remInt# t lanes
      caseRow = quotInt# t lanes
      baseRow = remInt# caseRow 24#
      variant = quotInt# caseRow 24#
  in (# shape, variant, baseRow, lane, obs #)

-- This returns only the expected scalar selector, never an expected value.
-- Keep the independent oracle and its output capture outside this module.
{-# NOINLINE scalarSelector #-}
scalarSelector :: Int# -> Int#
scalarSelector n = case n <# 0# of
  1# -> -1#
  _ -> case n <# 8064# of
    1# -> case decode n of
      (# shape, variant, baseRow, lane, obs #) ->
        let scalarRow = remInt# (baseRow +# lane) 24#
            common = (obs *# 192#) +# (variant *# 24#) +# scalarRow
        in case shape <# 3# of
          1# -> common
          _ -> common +# 96#
    _ -> -1#

-- Each valid selector invokes one vector FMA, unpacks it, and returns one
-- selected lane's bits or NaN flag. Selector 8064 probes the ordinary default.
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n <# 0# of
  1# -> -1#
  _ -> case n <# 8064# of
    1# -> case decode n of
      (# shape, variant, baseRow, lane, obs #) -> case shape of
        0# -> runFloatX4 variant baseRow lane obs
        1# -> runFloatX8 variant baseRow lane obs
        2# -> runFloatX16 variant baseRow lane obs
        3# -> runDoubleX2 variant baseRow lane obs
        4# -> runDoubleX4 variant baseRow lane obs
        5# -> runDoubleX8 variant baseRow lane obs
        _ -> -1# -- unreachable via the guarded decoder
    _ -> -1#
