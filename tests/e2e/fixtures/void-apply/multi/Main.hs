-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for the void-apply multi negative. Compiled only by the
-- oracle: the program is well-typed with a definite value (44 + n); only the
-- JVM backend refuses it (loudly), pending the general S2 void flip.
module Main (main) where

import V2Entry (entry)
import GHC.Exts (Int (I#))
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
