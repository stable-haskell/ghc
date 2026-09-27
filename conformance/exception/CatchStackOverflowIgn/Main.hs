-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where

import CatchStackOverflowIgn (entry)
import GHC.Exts (Int (I#))
import Prelude

main :: IO ()
main = print (I# (entry 2000000#))
