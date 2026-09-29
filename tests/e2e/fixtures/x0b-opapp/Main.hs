-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for the X0b op-result program. Compiled only by
-- the oracle; never exported to JSTG.
module Main (main) where

import GHC.Exts (Int (I#))
import System.Environment (getArgs)
import X0bRaiseEntry (entry)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
