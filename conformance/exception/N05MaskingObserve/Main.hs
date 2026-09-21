-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}

-- | Native harness for N05MaskingObserve.
module Main (main) where

import GHC.Exts (Int (I#))
import System.Environment (getArgs)
import N05MaskingObserve (entry)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
