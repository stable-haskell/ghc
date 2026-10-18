{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single worker for the pinned 64-bit machine Word64# profile.
-- Fresh GHC -O1 capture must retain both comparisons and all three bitwise
-- leaves before automatic native/JAR acceptance. No stdout golden is stored.
module Main where

import GHC.Exts (Word64#, and64#, eqWord64#, ltWord64#, or64#, xor64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawWord64BitNested #-}
rawWord64BitNested :: Word64# -> Word64# -> Word64#
rawWord64BitNested x y = case ltWord64# x y of
  1# -> and64# x y
  _ -> case eqWord64# x y of
    1# -> or64# x y
    _ -> xor64# x y

nestedWord64Bit :: Word64 -> Word64 -> Word64
nestedWord64Bit (W64# x) (W64# y) = W64# (rawWord64BitNested x y)

-- All three leaves; unsigned order disagrees with signed order across the
-- high bit, so rows straddle 2^63 and maxBound alongside equality, zero and
-- alternating bit patterns. Counts are not inputs.
inputs :: [(Word64, Word64)]
inputs =
  [ (0, 0), (0, 1), (1, 0), (1, 2), (2, 1)
  , (9223372036854775807, 9223372036854775808)
  , (9223372036854775808, 9223372036854775807)
  , (9223372036854775808, 9223372036854775808)
  , (maxBound, 0), (0, maxBound), (maxBound, 1), (1, maxBound)
  , (maxBound, maxBound), (maxBound - 1, maxBound)
  , (12297829382473034410, 6148914691236517205)
  , (6148914691236517205, 12297829382473034410)
  ]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedWord64Bit x y)) inputs
