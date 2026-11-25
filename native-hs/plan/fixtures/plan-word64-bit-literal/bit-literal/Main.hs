{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original independent native/capture fixture; no output golden.
-- Exact surviving unary original-op shape and compiler-recorded identities
-- are capture conditions. Do not rewrite source/JSTG or guess worker names.
module Main where

import GHC.Exts (Word64#, and64#, or64#, xor64#)
import GHC.Word (Word64 (W64#))

{-# NOINLINE rawAndLitW64 #-}
rawAndLitW64 :: Word64# -> Word64#
rawAndLitW64 x = and64# x 9223372036854775809##Word64

{-# NOINLINE rawOrLitW64 #-}
rawOrLitW64 :: Word64# -> Word64#
rawOrLitW64 x = or64# 9223372036854775808##Word64 x

{-# NOINLINE rawXorLitW64 #-}
rawXorLitW64 :: Word64# -> Word64#
rawXorLitW64 x = xor64# x 81985529216486895##Word64

andLitW64, orLitW64, xorLitW64 :: Word64 -> Word64
andLitW64 (W64# x) = W64# (rawAndLitW64 x)
orLitW64 (W64# x) = W64# (rawOrLitW64 x)
xorLitW64 (W64# x) = W64# (rawXorLitW64 x)

-- Nonidentity constants above avoid intentional zero/all-ones folds.
-- Decimal observations belong to a later independent native run. Capture
-- and native/JAR differential are UNRUN: this file is future capture input
-- only. Abandon (never synthesize) any worker shape the pinned frontend
-- does not actually emit.
inputs :: [Word64]
inputs = [0, 1, 2, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0xaaaaaaaaaaaaaaaa,
  0x5555555555555555, 0x0123456789abcdef]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [andLitW64, orLitW64, xorLitW64]
