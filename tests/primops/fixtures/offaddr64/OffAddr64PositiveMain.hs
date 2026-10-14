-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Types (Int(..))
import OffAddr64Positive (offAddr64Positive)

-- Prints the twelve differential Ints, one per line (native/JVM must match).
main :: IO ()
main = do
  (a, b, c, d, e, f, g, h, i, j, k, l) <- offAddr64Positive
  print a
  print b
  print c
  print d
  print e
  print f
  print g
  print h
  print i
  print j
  print k
  print l
