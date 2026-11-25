{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original fresh-capture/native differential source, no output golden.
-- Qualification requires an ORIGINAL direct not64#, one ordered Word64#
-- formal and closure/op result [word64]. Do not rewrite source/export to fit.
module Main where

import GHC.Exts (Word64#, not64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawNotWord64 #-}
rawNotWord64 :: Word64# -> Word64#
rawNotWord64 x = not64# x

notW64 :: Word64 -> Word64
notW64 (W64# x) = W64# (rawNotWord64 x)

-- Future decimal observations come from independent native GHC, including
-- 64-bit wrap, high-bit and alternating-bit inputs. Capture and
-- native/JAR differential are UNRUN: this file is future capture input
-- only. Abandon (never synthesize) any worker shape the pinned frontend
-- does not actually emit.
inputs :: [Word64]
inputs = [0, 1, maxBound, 9223372036854775808, 2, 7, 9, maxBound - 1,
  9223372036854775807, 9223372036854775809,
  81985529216486895, 18364758544493064720,
  0xaaaaaaaaaaaaaaaa, 0x5555555555555555]

main :: IO ()
main = mapM_ (print . notW64) inputs
