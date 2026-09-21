-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native harness: quotRemWord# with high bit set (unsigned vs signed long).
module Main (main) where

import GHC.Exts
import System.Environment (getArgs)
import WordQuotRem (entry)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
