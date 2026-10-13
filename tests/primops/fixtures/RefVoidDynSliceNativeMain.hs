-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(I#))
import RefVoidDynSlice (entry)

-- Native oracle driver: entry n = 2*n+101 (one dynamic void application).
main :: IO ()
main = mapM_ (\(I# n) -> print (I# n, I# (entry n)))
  [0, 1, -1, 17, -17, 42, minBound, maxBound]
