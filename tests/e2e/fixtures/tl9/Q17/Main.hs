-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native harness for the TL-9-FIX T9-3 q17 fixture. Compiled only by the oracle.
module Main (main) where

import GHC.Exts (Int (I#))
import Q17 (entry)

main :: IO ()
main = print (I# (entry 5#))
