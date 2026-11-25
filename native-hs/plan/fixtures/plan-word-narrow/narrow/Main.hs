{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original capture/native differential source, no stored output golden.
-- Fresh pinned export must retain each ORIGINAL direct narrow op, one primitive
-- formal and exact Word# closure/op result reps. Otherwise unsupported;
-- never rewrite the source or JSTG to force the shape.
-- UNRUN here: abandon if a fresh capture lacks the original op.
module Main where

import GHC.Exts (Word (W#), Word#, narrow16Word#, narrow32Word#, narrow8Word#)

{-# NOINLINE rawNarrow8Word #-}
rawNarrow8Word :: Word# -> Word#
rawNarrow8Word x = narrow8Word# x

{-# NOINLINE rawNarrow16Word #-}
rawNarrow16Word :: Word# -> Word#
rawNarrow16Word x = narrow16Word# x

{-# NOINLINE rawNarrow32Word #-}
rawNarrow32Word :: Word# -> Word#
rawNarrow32Word x = narrow32Word# x

narrow8, narrow16, narrow32 :: Word -> Word
narrow8 (W# x) = W# (rawNarrow8Word x)
narrow16 (W# x) = W# (rawNarrow16Word x)
narrow32 (W# x) = W# (rawNarrow32Word x)

-- High-bit/zero-fill boundary observations belong to the later independent
-- pinned-native run: mask edges per width, the top bit, all-ones, and
-- representative patterns.
inputs :: [Word]
inputs = [0, 1, 255, 256, 65535, 65536, 4294967295, 4294967296,
  maxBound - 1, maxBound, 9223372036854775808,
  0x0123456789abcdef, 0xfedcba9876543210, 0xff00000000000000]

main :: IO ()
main = mapM_ (\operation -> mapM_ (print . operation) inputs) [narrow8, narrow16, narrow32]
