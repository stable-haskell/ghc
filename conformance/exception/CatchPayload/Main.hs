-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native twin of CatchPayload.entry: thrown Int# 5 plus 10 prints 15.
module Main (main) where

import CatchPayload (entry)
import GHC.Exts (Int (I#))
import Prelude

main :: IO ()
main = print (I# (entry 0#))
