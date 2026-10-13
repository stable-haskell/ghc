-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(I#))
import RefVoidPapSlice (entry)

-- Native oracle driver: entry n = 3*n+2, except entry 0 = 7 (one PAP
-- void application per call; the 0 branch uses the constant sat 7).
main :: IO ()
main = mapM_ (\(I# n) -> print (I# n, I# (entry n)))
  [0, 1, -1, 17, -17, 42, minBound, maxBound]
