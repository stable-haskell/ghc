-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import OffAddr32BytePositive (offAddr32BytePositive)

-- Prints the seven differential Ints, one per line (native/JVM must match).
main :: IO ()
main = do
  (a, b, c, d, e, f, g) <- offAddr32BytePositive
  print a
  print b
  print c
  print d
  print e
  print f
  print g
