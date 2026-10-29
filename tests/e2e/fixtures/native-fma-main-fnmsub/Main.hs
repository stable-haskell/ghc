-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts
  ( Float#, Int (I#), fnmsubFloat#, castFloatToWord32#
  , word32ToWord#, word2Int# )
{-# NOINLINE fused #-}
fused :: Float# -> Float# -> Float# -> Float#
fused x y z = fnmsubFloat# x y z
{-# NOINLINE resultString #-}
resultString :: String
resultString = case fused 1.00000011920928955078125# 0.99999988079071044921875# (-1.0#) of
  result -> show (I# (word2Int# (word32ToWord# (castFloatToWord32# result))))
main :: IO ()
main = putStrLn resultString
