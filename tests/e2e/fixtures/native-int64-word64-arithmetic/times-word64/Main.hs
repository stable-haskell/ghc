{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- One direct Word64# worker; outputs are produced only by a fresh native run.
module Main where

import GHC.Exts (Word64#, timesWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawTimesWord64 #-}
rawTimesWord64 :: Word64# -> Word64# -> Word64#
rawTimesWord64 left right = timesWord64# left right

apply :: Word64 -> Word64 -> Word64
apply (W64# left) (W64# right) = W64# (rawTimesWord64 left right)

pairs :: [(Word64, Word64)]
pairs =
  [ (0, 0), (7, 2), (0, maxBound), (maxBound, 0)
  , (maxBound, 1), (1, maxBound), (maxBound, maxBound)
  , (9223372036854775808, 9223372036854775808)
  , (9223372036854775808, 1), (0, 9223372036854775808)
  , (9223372036854775807, 9223372036854775809)
  , (1, 9223372036854775808)
  ]

main :: IO ()
main = mapM_ (\(left, right) -> print (apply left right)) pairs
