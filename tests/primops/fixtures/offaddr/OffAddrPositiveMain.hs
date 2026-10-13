-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts (Int(..))
import OffAddrPositive (offAddrPositive)

-- Prints the eight differential Ints, one per line (native/JVM must match).
main :: IO ()
main = do
  (a, b, c, d, e, f, g, h) <- offAddrPositive
  print a
  print b
  print c
  print d
  print e
  print f
  print g
  print h
