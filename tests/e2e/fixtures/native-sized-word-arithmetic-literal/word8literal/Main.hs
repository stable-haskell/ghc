{-# LANGUAGE ExtendedLiterals, MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source capture/native differential fixture, no output golden.
-- Pinned export must retain the original direct unary plusWord8# worker, one
-- Word8# (JSTG rep word8) formal, and word8 closure/result reps with exactly
-- one formal var and one number/word8 literal operand. Otherwise this shape
-- is unsupported; do not rewrite the source/capture to manufacture
-- admission. subWord8#/timesWord8# are out of scope and never appear here.
module Main where

import GHC.Exts (Word8#, plusWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawPlusWord8Lit #-}
rawPlusWord8Lit :: Word8# -> Word8#
rawPlusWord8Lit x = plusWord8# x 1#Word8

plus :: Word8 -> Word8
plus (W8# x) = W8# (rawPlusWord8Lit x)

-- Edge pool: zero, small values, the signed-byte edges 63/127/128/129, a
-- mid-high value, and the top wrap edges 254/255 (plus one wraps to zero).
inputs :: [Word8]
inputs = [0, 1, 2, 3, 7, 63, 127, 128, 129, 200, 254, 255]

main :: IO ()
main = mapM_ (print . plus) inputs
