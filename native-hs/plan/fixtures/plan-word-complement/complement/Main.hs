{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- SHAPE BET: fresh pinned capture must retain a closed reentrant unary
-- Word# worker with a direct not# body and [word] result. No reframing.
-- The later pinned native run supplies the independent decimal oracle.
module Main where

import GHC.Exts (Word (W#), Word#, not#)

{-# NOINLINE rawComplement #-}
rawComplement :: Word# -> Word#
rawComplement x = not# x

complementRaw :: Word -> Word
complementRaw (W# x) = W# (rawComplement x)

-- Twelve observations: endpoints, the sign bit and asymmetric bit patterns.
inputs :: [Word]
inputs = [0, 1, maxBound, 9223372036854775808, 2, 7, 9, maxBound - 1,
  9223372036854775807, 9223372036854775809,
  81985529216486895, 18364758544493064720]

main :: IO ()
main = mapM_ (print . complementRaw) inputs
