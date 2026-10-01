-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for the void-apply refarg fixture. Compiled only by the oracle.
module Main (main) where

import REntry (entry)
import GHC.Exts (Int (I#))
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
