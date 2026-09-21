-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native oracle driver; body lives in ByteArrayLEWidths.entry (shared with JVM).
module Main (main) where
import GHC.Exts
import ByteArrayLEWidths (entry)

main :: IO ()
main = print (I# (entry 0#))
