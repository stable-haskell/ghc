-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import PromptHaskellEntry (entry)

-- Predeclared 0/1/2/3/4/-1 -> 40/1/43/44/77/77. Print actual results.
main :: IO ()
main = mapM_ observe [0, 1, 2, 3, 4, -1]
  where
    observe selector@(I# n) = putStrLn (show selector ++ " " ++ show (I# (entry n)))
