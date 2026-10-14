-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import OffAddr16Entry (entry)

-- Coordinator-owned paired-output driver for reg_suite haskell-diff
-- (Root's NativeEntryMain prints bare values; both must agree).
main :: IO ()
main = mapM_ observe [0 .. 3]
  where
    observe n@(I# i) = putStrLn (show n ++ " " ++ show (I# (entry i)))
