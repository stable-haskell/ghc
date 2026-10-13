-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main where

import AddrArithSlice
import GHC.Exts (Addr#, Int(I#), Int#, nullAddr#, plusAddr#)
import Prelude

-- AddrArith native corpus driver (integrator runs the differential at
-- wiring; this file is authored here, never executed by this slice).
-- Addresses derive from nullAddr# plus dynamic offsets, so natively and
-- on the JVM (pure tokens) they agree bit for bit, per the
-- conformance/addr precedents. Build with:
--   ghc -i<fixtures>/addrarith <fixtures>/addrarith/NativeMain.hs -o addrarith-native
-- then compare stdout byte for byte with the JVM leg over entries
-- addrDiff/addrRem of AddrArithSlice.

diff :: Int -> Int -> Int
diff (I# a) (I# b) =
  let x, y :: Addr#
      x = plusAddr# nullAddr# a
      y = plusAddr# nullAddr# b
  in I# (addrDiff x y)

remAddr :: Int -> Int -> Int
remAddr (I# a) (I# m) =
  let x :: Addr#
      x = plusAddr# nullAddr# a
  in I# (addrRem x m)

-- Same-owner diffs: zero, positive, negative, wraparound. All
-- null-relative, so native pointer subtraction and JVM pure-token
-- wraparound agree bit for bit.
diffCases :: [(Int, Int)]
diffCases =
  [ (0, 0)
  , (5, 0), (0, 5), (5, 5)
  , (7, 3), (3, 7)
  , (-3, 4), (4, -3)
  , (42, 42)
  , (1000007, 0), (0, 1000007)
  , (maxBound, 0), (0, maxBound)
  , (minBound, 1), (1, minBound)
  , (maxBound, maxBound), (minBound, minBound)
  , (maxBound, minBound), (minBound, maxBound)
  , (-1, 1), (1, -1)
  ]

-- Unsigned rems: small values, maxBound-bit tokens (negative Int
-- offsets), and modulus-1 patterns. Every modulus is positive: a
-- negative Int# modulus is excluded because its native lowering is
-- unverified by this slice (the JVM reads it unsigned per the frozen
-- Addr.rem contract, pinned by AddrArithCheck, not by this corpus).
-- No modulus is zero: native divide-by-zero crashes while the JVM
-- REFUSEs, so by-zero is pinned by AddrArithCheck, never byte-compared.
remCases :: [(Int, Int)]
remCases =
  [ (0, 1), (0, 5)
  , (5, 1), (5, 3), (7, 3), (100, 7)
  , (17, 16), (16, 17)
  , (maxBound, 3), (maxBound, maxBound), (maxBound - 1, maxBound)
  , (maxBound, 7)
  , (-1, 1), (-1, 3), (-1, 5), (-8, 5), (-1, 7), (-1, 16)
  , (minBound, 3), (minBound, 7)
  ]

main :: IO ()
main = do
  mapM_ (\(a, b) -> print ("adiff", a, b, diff a b)) diffCases
  mapM_ (\(a, m) -> print ("arem", a, m, remAddr a m)) remCases
