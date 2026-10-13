-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Goal 0024 double-conversions slice: double2Int# and sqrtDouble# are
-- unary one-word-slot pure primops.
-- Native compile with pinned GHC -O0 and -O1; export with
-- ghc-jvm-frontend --jstg-out DIR -O1 -no-link DoubleConvSlice.hs.
-- Observation policy fixed before capture: double2Int# results are the
-- truncated Int# (defined only for finite inputs whose truncation lands
-- in Int#); finite sqrtDouble# results use exact raw binary64 bits;
-- NaN sqrt results use only the self-inequality predicate, never
-- payload or sign. Indices 15-19 (double2Int# of plus-2^63,
-- below-minus-2^63, infinities and NaN) are native-undefined
-- observation-only cases (vendor primops.txt.pp: "Results are undefined
-- if the truncation yields a value outside the range of 'Int#'",
-- target_defined.json D5-05): the native value is recorded as observed
-- and never normalised to JVM d2l saturation/NaN-zero.
module DoubleConvSlice (entry) where

import GHC.Exts

{-# NOINLINE d2i #-}
d2i :: Word# -> Int#
d2i x = double2Int# (castWord64ToDouble# (wordToWord64# x))

{-# NOINLINE sqrtBits #-}
sqrtBits :: Word# -> Int#
sqrtBits x = case sqrtDouble# (castWord64ToDouble# (wordToWord64# x)) of
  r -> word2Int# (word64ToWord# (castDoubleToWord64# r))

{-# NOINLINE sqrtNaN #-}
sqrtNaN :: Word# -> Int#
sqrtNaN x = case sqrtDouble# (castWord64ToDouble# (wordToWord64# x)) of
  r -> r /=## r

entry :: Int# -> Int#
entry n = case n of
  0# -> d2i 0x0000000000000000## -- D2I: plus-zero
  1# -> d2i 0x8000000000000000## -- D2I: minus-zero
  2# -> d2i 0x3ff8000000000000## -- D2I: one-and-half
  3# -> d2i 0xbff8000000000000## -- D2I: minus-one-and-half
  4# -> d2i 0x3fffffffffffffff## -- D2I: below-two
  5# -> d2i 0xbfffffffffffffff## -- D2I: above-minus-two
  6# -> d2i 0x3fe0000000000000## -- D2I: half
  7# -> d2i 0xbfe0000000000000## -- D2I: minus-half
  8# -> d2i 0x405edd2f1a9fbe77## -- D2I: fraction-123
  9# -> d2i 0xc05edd2f1a9fbe77## -- D2I: minus-fraction-123
  10# -> d2i 0x43d0000000000000## -- D2I: two-to-62
  11# -> d2i 0xc3e0000000000000## -- D2I: minus-two-to-63
  12# -> d2i 0x43dfffffffffffff## -- D2I: largest-below-two-to-63
  13# -> d2i 0x43df399b1438a100## -- D2I: nine-e18
  14# -> d2i 0x0000000000000001## -- D2I: min-subnormal
  15# -> d2i 0x43e0000000000000## -- D2I-UNDEF: plus-two-to-63
  16# -> d2i 0xc3e0000000000001## -- D2I-UNDEF: below-minus-two-to-63
  17# -> d2i 0x7ff0000000000000## -- D2I-UNDEF: plus-infinity
  18# -> d2i 0xfff0000000000000## -- D2I-UNDEF: minus-infinity
  19# -> d2i 0x7ff8000000000000## -- D2I-UNDEF: nan-input
  20# -> sqrtBits 0x0000000000000000## -- Sqrt: plus-zero
  21# -> sqrtBits 0x8000000000000000## -- Sqrt: minus-zero
  22# -> sqrtBits 0x3ff0000000000000## -- Sqrt: one
  23# -> sqrtBits 0x4010000000000000## -- Sqrt: four
  24# -> sqrtBits 0x4000000000000000## -- Sqrt: two
  25# -> sqrtBits 0x3fe0000000000000## -- Sqrt: half
  26# -> sqrtBits 0x3fb999999999999a## -- Sqrt: tenth
  27# -> sqrtBits 0x0000000000000001## -- Sqrt: min-subnormal
  28# -> sqrtBits 0x000fffffffffffff## -- Sqrt: max-subnormal
  29# -> sqrtBits 0x0010000000000000## -- Sqrt: min-normal
  30# -> sqrtBits 0x7fefffffffffffff## -- Sqrt: max-double
  31# -> sqrtBits 0x7ff0000000000000## -- Sqrt: plus-infinity
  32# -> sqrtNaN 0xbff0000000000000## -- Sqrt: negative-one
  33# -> sqrtNaN 0xfff0000000000000## -- Sqrt: minus-infinity
  34# -> sqrtNaN 0x7ff8123456789abc## -- Sqrt: nan-input
  35# -> sqrtNaN 0x8000000000000001## -- Sqrt: negative-subnormal
  36# -> sqrtBits 0x4059000000000000## -- Sqrt: hundred
  37# -> sqrtBits 0x3fd0000000000000## -- Sqrt: quarter
  _ -> -1#
