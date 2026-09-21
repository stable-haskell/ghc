-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native harness: timesInt16# overflow (300*200 → -5536); needs 16-bit narrow.
module Main (main) where

import GHC.Exts
import Int16Mul (entry)
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
