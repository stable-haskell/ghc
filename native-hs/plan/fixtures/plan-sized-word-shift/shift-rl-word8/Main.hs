{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC -O1 capture/native/JAR input; no expected stdout golden.
-- Exactly one raw NOINLINE worker. Automatic selection must retain its actual
-- qualified identity, [word8],[int] formals, direct original uncheckedShiftRLWord8#,
-- [word8] result and explicit plan receipt; Java fallback is not evidence.
-- All counts below are valid (0..7). Invalid unchecked counts have no
-- compatibility observation here. Fresh capture and native/JAR are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Word8#, uncheckedShiftRLWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawShiftRLWord8 #-}
rawShiftRLWord8 :: Word8# -> Int# -> Word8#
rawShiftRLWord8 x n = uncheckedShiftRLWord8# x n

shiftWord :: Word8 -> Int -> Word8
shiftWord (W8# x) (I# n) = W8# (rawShiftRLWord8 x n)

-- Zero, low bits, top bit, max and left-wrap boundaries; dynamic counts
-- include zero, one, half width and the largest defined count.
inputs :: [Word8]
inputs = [0, 1, 2, 3, 127, 128, 129, 254, 255]

counts :: [Int]
counts = [0, 1, 4, 7]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftWord value count))
  [(value, count) | count <- counts, value <- inputs]
