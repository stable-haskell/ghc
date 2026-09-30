-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | HELLO-STABLENAME native driver: runs the same library-agreement
-- entry the JVM runs and prints its fingerprint.
module Main (main) where
import GHC.Exts
import StableSelf (entry)
main :: IO ()
main = print (I# (entry 0#))
