-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int (I#))
import RecFun (entry)
main :: IO ()
main = print (I# (entry 3#))
