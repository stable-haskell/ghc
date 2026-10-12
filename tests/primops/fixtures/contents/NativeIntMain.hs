-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Types (Int(I#))
import PinnedContentsInt (entry)

main :: IO ()
main = print (I# (entry 0#))
