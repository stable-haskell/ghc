-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(I#))
import ErrorCallVoidSlice (entry)

-- Native oracle driver: entry n = count * 100 + result + n with exactly one
-- effectful void application (count 1, result 7), so entry n = 107 + n.
main :: IO ()
main = mapM_ (\(I# n) -> print (I# n, I# (entry n)))
  [0, 1, -1, 17, -17, 42, minBound, maxBound]
