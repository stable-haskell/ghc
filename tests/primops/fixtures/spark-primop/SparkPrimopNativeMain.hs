-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import SparkPrimopEntry (entry)

main :: IO ()
main = mapM_ observe [0 .. 5]
  where
    observe selector@(I# s) =
      putStrLn (show selector ++ " " ++ show (I# (entry s)))
