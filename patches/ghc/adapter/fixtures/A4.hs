-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module A4 where
import GHC.Exts
consume :: (Int -> Array# [Int]) -> Int
consume _ = 1
{-# NOINLINE consume #-}
top :: (Int -> Array# [Int]) -> Int -> Int
top mk n = let g :: Int -> Array# [Int]
               g m = mk m
               {-# NOINLINE g #-}
           in consume g + consume g + n
