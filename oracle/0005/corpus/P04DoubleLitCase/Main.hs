-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for P04DoubleLitCase. Compiled only by the oracle.
module Main (main) where

import GHC.Exts (Int (I#))
import System.Environment (getArgs)
import P04DoubleLitCase (entry)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
