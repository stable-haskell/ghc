-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where

import ByteArrayAlignedPinned (entry)
import GHC.Exts (Int(I#))

main :: IO ()
main = print (I# (entry 0#))
