{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC capture/native differential fixture. Each raw worker is
-- separately selectable through the existing whole-method plan route. This
-- file stores no oracle and no stdout golden: the exact surviving
-- plusWord64#/subWord64#/timesWord64# bodies and actual producer identities
-- are capture conditions, and fresh independent native/JAR outputs belong to
-- a later run. Capture, native execution and JAR differential are UNRUN.
--
-- Producer note: the literal operands below are written as wordToWord64#
-- over Word# literals, which is valid source by construction. Whether the
-- pinned frontend folds them to canonical Word64 number-literal operands
-- (the shape the unary literal lane admits) is a capture decision; any
-- worker whose captured body is not a direct formal-plus-literal op is
-- abandoned by that lane, never reshaped to fit it.
module Main (main) where

import GHC.Exts (Word#, Word64#, plusWord64#, subWord64#, timesWord64#, wordToWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawLitAddW64 #-}
rawLitAddW64 :: Word64# -> Word64#
rawLitAddW64 x = plusWord64# x (wordToWord64# 3##)

{-# NOINLINE rawLitSubW64 #-}
rawLitSubW64 :: Word64# -> Word64#
rawLitSubW64 x = subWord64# (wordToWord64# 18446744073709551615##) x

{-# NOINLINE rawLitMulW64 #-}
rawLitMulW64 :: Word64# -> Word64#
rawLitMulW64 x = timesWord64# x (wordToWord64# 9223372036854775808##)

add, sub, mul :: Word64 -> Word64
add (W64# x) = W64# (rawLitAddW64 x)
sub (W64# x) = W64# (rawLitSubW64 x)
mul (W64# x) = W64# (rawLitMulW64 x)

observe :: Word64 -> IO ()
observe value = do
  print (add value)
  print (sub value)
  print (mul value)

-- Inputs for the later differential run: zero, small values, the high-bit
-- boundary and wrap endpoints. No expected results are recorded here.
main :: IO ()
main = mapM_ observe
  [0, 1, 2, 3, 7, 17,
   9223372036854775807, 9223372036854775808, 9223372036854775809,
   18446744073709551614, 18446744073709551615]
