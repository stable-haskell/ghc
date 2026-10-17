{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original capture/native differential source, no stored output golden.
-- Fresh pinned export must retain the ORIGINAL direct binary op, two
-- primitive Word64# formals and exact closure/op result reps. Otherwise
-- unsupported; never rewrite the source or JSTG to force the shape.
-- Capture and native/JAR differential are UNRUN: this file is future
-- capture input only. Abandon (never synthesize) any worker shape the
-- pinned frontend does not actually emit.
module Main where

import GHC.Exts (Word64#, plusWord64#, subWord64#, timesWord64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawPlusWord64 #-}
rawPlusWord64 :: Word64# -> Word64# -> Word64#
rawPlusWord64 x y = plusWord64# x y

{-# NOINLINE rawSubWord64 #-}
rawSubWord64 :: Word64# -> Word64# -> Word64#
rawSubWord64 x y = subWord64# x y

{-# NOINLINE rawTimesWord64 #-}
rawTimesWord64 :: Word64# -> Word64# -> Word64#
rawTimesWord64 x y = timesWord64# x y

plusWord64, subWord64, timesWord64 :: Word64 -> Word64 -> Word64
plusWord64 (W64# x) (W64# y) = W64# (rawPlusWord64 x y)
subWord64 (W64# x) (W64# y) = W64# (rawSubWord64 x y)
timesWord64 (W64# x) (W64# y) = W64# (rawTimesWord64 x y)

-- Unsigned decimal observations belong to the later independent
-- pinned-native run, including 64-bit wrap and high-bit inputs.
pairs :: [(Word64, Word64)]
pairs = [(7, 2), (2, 7), (7, 7), (0, 0), (0, 1), (1, 0),
  (0, maxBound), (maxBound, 0), (maxBound, 1), (1, maxBound),
  (maxBound, maxBound), (9223372036854775808, 9223372036854775808),
  (9223372036854775808, 1), (1, 9223372036854775808)]

main :: IO ()
main = mapM_ (\(x, y) -> print (plusWord64 x y) >> print (subWord64 x y)
  >> print (timesWord64 x y)) pairs
