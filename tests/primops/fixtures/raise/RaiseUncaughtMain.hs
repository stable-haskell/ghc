-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts (Int(I#))
import System.Environment (getArgs)
import RaiseEntry (entry)
main :: IO ()
main = do
  [a] <- getArgs
  print (I# (entry (case a of "10" -> 10#; "11" -> 11#; _ -> 12#)))
