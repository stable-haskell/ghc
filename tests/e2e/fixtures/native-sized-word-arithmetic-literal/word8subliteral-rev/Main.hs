{-# LANGUAGE ExtendedLiterals, MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original source capture/native differential fixture, no output golden.
-- Pinned export must retain the original direct unary subWord8# worker, one
-- Word8# (JSTG rep word8) formal, and word8 closure/result reps with exactly
-- one number/word8 literal operand in FIRST position and one formal var in
-- second position (literal-minus-formal). Otherwise this shape is
-- unsupported; do not rewrite the source/capture to manufacture admission.
-- plusWord8#/timesWord8# never appear here.
module Main where

import GHC.Exts (Word8#, subWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawSubWord8LitR #-}
rawSubWord8LitR :: Word8# -> Word8#
rawSubWord8LitR x = subWord8# 1#Word8 x

subRev :: Word8 -> Word8
subRev (W8# x) = W8# (rawSubWord8LitR x)

-- Edge pool: zero, small values, the signed-byte edges 63/127/128/129, a
-- mid-high value, and the top wrap edges 254/255 (one-minus-input wraps).
inputs :: [Word8]
inputs = [0, 1, 2, 3, 7, 63, 127, 128, 129, 200, 254, 255]

main :: IO ()
main = mapM_ (print . subRev) inputs
