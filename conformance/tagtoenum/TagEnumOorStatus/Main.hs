-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native twin: the same entry under the native oracle.
module Main (main) where

import GHC.Exts
import TagEnumOorStatus (entry)
import System.Environment (getArgs)

main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
