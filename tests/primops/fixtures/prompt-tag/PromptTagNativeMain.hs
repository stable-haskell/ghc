-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import PromptTagEntry (entry)

-- Predeclared selector order and meanings: 0/1/2/3/-1 -> 1/0/0/1/1.
-- Print actual native entry results, never the predeclared expected values.
main :: IO ()
main = mapM_ observe [0, 1, 2, 3, -1]
  where
    observe selector@(I# n) = putStrLn (show selector ++ " " ++ show (I# (entry n)))
