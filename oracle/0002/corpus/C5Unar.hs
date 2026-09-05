{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
-- SPDX-License-Identifier: Apache-2.0
-- Class 5: case on an unboxed tuple AND an unboxed sum. Same constructs
-- the slice-1 sentinel uses; unarise must rewrite both.

module C5Unar
  ( swapTup
  , pickSum
  ) where

import GHC.Exts (Char#, Int#)

swapTup :: (# Int#, Int# #) -> (# Int#, Int# #)
swapTup t =
  case t of
    (# a, b #) -> (# b, a #)

pickSum :: (# Int# | Char# #) -> Int#
pickSum s =
  case s of
    (# i | #) -> i
    (# | _c #) -> 0#
