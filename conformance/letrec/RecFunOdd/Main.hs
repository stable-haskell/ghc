-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native harness for RecFunOdd: print (entry n) with n from argv.
module Main (main) where

import GHC.Exts (Int (I#))
import RecFunOdd (entry)
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
