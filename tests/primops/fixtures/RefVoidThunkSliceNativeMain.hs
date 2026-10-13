-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(I#))
import RefVoidThunkSlice (entry)

-- Native oracle driver: entry 0 = 103 (addConst leg), entry n = 2*n+203
-- otherwise (addConst2 leg; one thunk-forced void application per call).
main :: IO ()
main = mapM_ (\(I# n) -> print (I# n, I# (entry n)))
  [0, 1, -1, 17, -17, 42, minBound, maxBound]
