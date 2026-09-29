-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native harness for the TL-9 q14 fixture. Compiled only by the oracle.
module Main (main) where

import GHC.Exts (Int (I#))
import Q14 (entry)

main :: IO ()
main = print (I# (entry 5#))
