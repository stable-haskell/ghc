-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for retired negative N05Cycle (admitted under XS-OD-2).
-- Compiled only by the oracle. Shape matches oracle/0022/corpus/S01Lit/Main.hs.
module Main (main) where

import GHC.Exts (Int (I#))
import System.Environment (getArgs)
import N05Cycle (entry)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
