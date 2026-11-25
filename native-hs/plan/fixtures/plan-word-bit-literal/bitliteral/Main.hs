{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original independent native/capture fixture; no output golden.
-- Exact surviving unary original-op shape and compiler-recorded identities
-- are capture conditions. Do not rewrite source/JSTG or guess worker names.
module Main where

import GHC.Exts (Word (W#), Word#, and#, or#, xor#)

{-# NOINLINE rawAndLitW #-}
rawAndLitW :: Word# -> Word#
rawAndLitW x = and# x 9223372036854775809##

{-# NOINLINE rawOrLitW #-}
rawOrLitW :: Word# -> Word#
rawOrLitW x = or# 9223372036854775808## x

{-# NOINLINE rawXorLitW #-}
rawXorLitW :: Word# -> Word#
rawXorLitW x = xor# x 81985529216486895##

andLitW, orLitW, xorLitW :: Word -> Word
andLitW (W# x) = W# (rawAndLitW x)
orLitW (W# x) = W# (rawOrLitW x)
xorLitW (W# x) = W# (rawXorLitW x)

-- Nonidentity constants above avoid intentional zero/all-ones folds.
-- Thirty-six decimal observations belong to a later independent native run.
inputs :: [Word]
inputs = [0, 1, 2, 7, 9223372036854775807, 9223372036854775808,
  9223372036854775809, maxBound - 1, maxBound, 0xaaaaaaaaaaaaaaaa,
  0x5555555555555555, 0x0123456789abcdef]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [andLitW, orLitW, xorLitW]
