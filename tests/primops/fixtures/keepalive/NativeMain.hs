-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int (I#))
import KeepAlivePinned (entry)

main :: IO ()
main = print (I# (entry 0#))
