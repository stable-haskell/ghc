{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- SHAPE BET: fresh pinned capture must retain each ORIGINAL direct
-- eqWord#/neWord# body with two Word# formals and an Int# result.
-- The later pinned native run supplies all 24 decimal observations.
module Main where

import GHC.Exts (Int (I#), Int#, Word (W#), Word#, eqWord#, neWord#)

{-# NOINLINE rawEqW #-}
rawEqW :: Word# -> Word# -> Int#
rawEqW x y = eqWord# x y

{-# NOINLINE rawNeW #-}
rawNeW :: Word# -> Word# -> Int#
rawNeW x y = neWord# x y

eqW, neW :: Word -> Word -> Int
eqW (W# x) (W# y) = I# (rawEqW x y)
neW (W# x) (W# y) = I# (rawNeW x y)

-- Both polarities, equal endpoints, high bits and asymmetric words.
pairs :: [(Word, Word)]
pairs = [(0, 0), (0, 1), (1, 0), (maxBound, maxBound), (0, maxBound),
  (maxBound, 0), (9223372036854775808, 9223372036854775808),
  (9223372036854775808, 1), (1, 9223372036854775808),
  (7, 2), (81985529216486895, 18364758544493064720),
  (18364758544493064720, 81985529216486895)]

main :: IO ()
main = mapM_ (\(x, y) -> print (eqW x y) >> print (neW x y)) pairs
