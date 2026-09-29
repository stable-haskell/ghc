-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- | Native oracle for H2a: unpackCString# over the check's three literals.
-- Built with the pinned GHC at -O0 and -O1; the outputs are native-O0.out
-- and native-O1.out. The JVM side (H2aCStringCheck) must print the same
-- three lines for the same literal bytes.
module Main (main) where

import GHC.CString (unpackCString#)
import Prelude

main :: IO ()
main = do
  print (map fromEnum (unpackCString# "Hello, CString!"#))
  print (map fromEnum (unpackCString# ""#))
  print (map fromEnum (unpackCString# "ab\0cd"#))
