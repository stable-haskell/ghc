-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | HELLO-STABLENAME AC8 native driver: runs the same linked-cycle entry
-- the JVM runs (D + E link natively via --make) and prints its value.
module Main (main) where
import GHC.Exts
import E (entry)
main :: IO ()
main = print (I# (entry 0#))
