{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original fresh-capture/native differential source, no output golden.
-- Qualification requires ORIGINAL direct and64#/or64#/xor64#, two ordered
-- Word64# formals and closure/op result [word64]. Do not rewrite
-- source/export to fit.
module Main where

import GHC.Exts (Word64#, and64#, or64#, xor64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawAndWord64 #-}
rawAndWord64 :: Word64# -> Word64# -> Word64#
rawAndWord64 x y = and64# x y

{-# NOINLINE rawOrWord64 #-}
rawOrWord64 :: Word64# -> Word64# -> Word64#
rawOrWord64 x y = or64# x y

{-# NOINLINE rawXorWord64 #-}
rawXorWord64 :: Word64# -> Word64# -> Word64#
rawXorWord64 x y = xor64# x y

andW64, orW64, xorW64 :: Word64 -> Word64 -> Word64
andW64 (W64# x) (W64# y) = W64# (rawAndWord64 x y)
orW64 (W64# x) (W64# y) = W64# (rawOrWord64 x y)
xorW64 (W64# x) (W64# y) = W64# (rawXorWord64 x y)

-- Future decimal observations come from independent native GHC, including
-- 64-bit wrap, high-bit and alternating-bit inputs. Capture and
-- native/JAR differential are UNRUN: this file is future capture input
-- only. Abandon (never synthesize) any worker shape the pinned frontend
-- does not actually emit.
pairs :: [(Word64, Word64)]
pairs = [(0, 0), (0, maxBound), (maxBound, 0), (maxBound, maxBound),
  (maxBound, 1), (1, maxBound), (9223372036854775808, 9223372036854775808),
  (9223372036854775808, 9223372036854775807),
  (9223372036854775807, 9223372036854775808),
  (0xaaaaaaaaaaaaaaaa, 0x5555555555555555), (21, 13), (13, 21)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs) [andW64, orW64, xorW64]
