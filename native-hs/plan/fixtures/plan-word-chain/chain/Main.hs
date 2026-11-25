{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Two strict primitive Word# case shapes for future pinned capture input.
-- Fresh capture must confirm each selected worker's actual normalized body:
-- two Word# formals, one primitive-Word# DEFAULT case with an arithmetic
-- scrutinee and a direct arithmetic tail, type_reps [word]. Preserve
-- independent pinned-native stdout; this file stores no oracle. Capture and
-- native/JAR differential are UNRUN: this file is future capture input only.
-- Abandon (never synthesize) if the capture lacks the original direct
-- plusWord#/minusWord#/timesWord# worker bodies.
module Main where

import GHC.Exts (Word (W#), Word#, plusWord#, minusWord#, timesWord#)

{-# NOINLINE rawChainWord #-}
rawChainWord :: Word# -> Word# -> Word#
rawChainWord x y = case timesWord# x 3## of z -> minusWord# z y

{-# NOINLINE rawSumTwiceWord #-}
rawSumTwiceWord :: Word# -> Word# -> Word#
rawSumTwiceWord x y = case plusWord# x y of z -> timesWord# z 2##

chainWord, sumTwiceWord :: Word -> Word -> Word
chainWord (W# x) (W# y) = W# (rawChainWord x y)
sumTwiceWord (W# x) (W# y) = W# (rawSumTwiceWord x y)

-- Unsigned decimal observations belong to the later independent
-- pinned-native run, including 64-bit wrap and high-bit inputs.
pairs :: [(Word, Word)]
pairs = [(7, 2), (2, 7), (7, 7), (0, 0), (0, maxBound), (maxBound, 0),
  (maxBound, 1), (1, maxBound), (maxBound, maxBound),
  (9223372036854775808, 9223372036854775808), (9223372036854775808, 1),
  (1, 9223372036854775808)]

main :: IO ()
main = mapM_ (\(x, y) -> print (chainWord x y) >> print (sumTwiceWord x y)) pairs
