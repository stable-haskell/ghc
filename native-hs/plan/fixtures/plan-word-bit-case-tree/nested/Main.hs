{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original single worker for the pinned 64-bit machine Word# profile.
-- Fresh GHC -O1 capture must retain both comparisons and all three bitwise
-- leaves before automatic native/JAR acceptance. No stdout golden is stored.
module Main where

import GHC.Exts (Word#, and#, eqWord#, ltWord#, or#, xor#)
import GHC.Word (Word (W#))

{-# NOINLINE rawWordBitNested #-}
rawWordBitNested :: Word# -> Word# -> Word#
rawWordBitNested x y = case ltWord# x y of
  1# -> and# x y
  _ -> case eqWord# x y of
    1# -> or# x y
    _ -> xor# x y

nestedWordBit :: Word -> Word -> Word
nestedWordBit (W# x) (W# y) = W# (rawWordBitNested x y)

-- All three leaves; unsigned order disagrees with signed order across the
-- high bit, so rows straddle 2^63 and maxBound alongside equality, zero and
-- alternating bit patterns. Counts are not inputs.
inputs :: [(Word, Word)]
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
main = mapM_ (\(x, y) -> print (nestedWordBit x y)) inputs
