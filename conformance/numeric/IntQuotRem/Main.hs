-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native harness: quotRemInt# with asymmetric 4*q+r fingerprint (NU-1).
module Main (main) where

import GHC.Exts
import IntQuotRem (entry)
import System.Environment (getArgs)


main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
