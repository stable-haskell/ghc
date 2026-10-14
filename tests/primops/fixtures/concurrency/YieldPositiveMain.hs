-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import YieldPositive (yieldCount)

main :: IO ()
main = do
  n <- yieldCount 1000
  print n
