-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native harness: Int# wrap on maxBound+1 (discriminates trap/BigInteger).
module Main (main) where

import GHC.Exts
import IntAddWrap (entry)
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
