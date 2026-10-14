-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(I#))
import OffAddr16Entry (entry)

-- Native GHC oracle driver; the JVM links OffAddr16Entry.entry directly.
main :: IO ()
main = mapM_ (\(I# arm#) -> print (I# (entry arm#))) [0, 1, 2, 3]
