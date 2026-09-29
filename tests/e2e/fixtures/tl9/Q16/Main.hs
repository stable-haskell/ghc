-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native harness for the TL-9B q16 fixture. Compiled only by the oracle.
module Main (main) where

import GHC.Exts (Int (I#))
import B (entry)

main :: IO ()
main = print (I# (entry 5#))
