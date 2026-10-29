-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts
  ( Double#, Int (I#), fnmsubDouble#, castDoubleToWord64#
  , word64ToWord#, word2Int# )
{-# NOINLINE fused #-}
fused :: Double# -> Double# -> Double# -> Double#
fused x y z = fnmsubDouble# x y z
{-# NOINLINE resultString #-}
resultString :: String
resultString = case fused 1.0000000000000002## 0.9999999999999998## (-1.0##) of
  result -> show (I# (word2Int# (word64ToWord# (castDoubleToWord64# result))))
main :: IO ()
main = putStrLn resultString
