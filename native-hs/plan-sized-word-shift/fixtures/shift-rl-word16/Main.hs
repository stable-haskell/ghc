{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC -O1 capture/native/JAR input; no expected stdout golden.
-- Exactly one raw NOINLINE worker. Automatic selection must retain its actual
-- qualified identity, [word16],[int] formals, direct original uncheckedShiftRLWord16#,
-- [word16] result and explicit plan receipt; Java fallback is not evidence.
-- All counts below are valid (0..15). Invalid unchecked counts have no
-- compatibility observation here. Fresh capture and native/JAR are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Word16#, uncheckedShiftRLWord16#)
import GHC.Word (Word16 (W16#))

{-# NOINLINE rawShiftRLWord16 #-}
rawShiftRLWord16 :: Word16# -> Int# -> Word16#
rawShiftRLWord16 x n = uncheckedShiftRLWord16# x n

shiftWord :: Word16 -> Int -> Word16
shiftWord (W16# x) (I# n) = W16# (rawShiftRLWord16 x n)

-- Zero, low bits, top bit, max and left-wrap boundaries; dynamic counts
-- include zero, one, half width and the largest defined count.
inputs :: [Word16]
inputs = [0, 1, 2, 3, 32767, 32768, 32769, 65534, 65535]

counts :: [Int]
counts = [0, 1, 8, 15]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftWord value count))
  [(value, count) | count <- counts, value <- inputs]
