-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Source-only launcher; compilation/execution requires the coordinator's slot.
module Main where

import FmaExactOracle (entry, selectorCount)
import GHC.Exts (Int (I#))

main :: IO ()
main = mapM_ observe [0 .. selectorCount - 1]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
