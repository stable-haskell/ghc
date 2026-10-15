-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import ContinuationEntry (entry)

-- Fixed selector order before any execution. Print actual primitive results.
main :: IO ()
main = mapM_ observe [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, -1,
                     17, 18, 19, 20, 21, 22, 23, 24, 25]
  where
    observe selector@(I# n) = putStrLn (show selector ++ " " ++ show (I# (entry n)))
