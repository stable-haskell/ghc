-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import IndexCharStatic (entry)

-- Both payload bytes and the compiler-supplied terminator are legal reads.
main :: IO ()
main = do
  print (I# (entry 0#))
  print (I# (entry 1#))
  print (I# (entry 2#))
