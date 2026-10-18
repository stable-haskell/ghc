{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Original pinned-GHC -O1 capture/native/JAR input; no expected stdout golden.
-- Exactly one raw NOINLINE worker. Automatic selection must retain its actual
-- qualified identity, [word32],[int] formals, direct original uncheckedShiftRLWord32#,
-- [word32] result and explicit plan receipt; Java fallback is not evidence.
-- All counts below are valid (0..31). Invalid unchecked counts have no
-- compatibility observation here. Fresh capture and native/JAR are UNRUN.
module Main where

import GHC.Exts (Int (I#), Int#, Word32#, uncheckedShiftRLWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawShiftRLWord32 #-}
rawShiftRLWord32 :: Word32# -> Int# -> Word32#
rawShiftRLWord32 x n = uncheckedShiftRLWord32# x n

shiftWord :: Word32 -> Int -> Word32
shiftWord (W32# x) (I# n) = W32# (rawShiftRLWord32 x n)

-- Zero, low bits, top bit, max and left-wrap boundaries; dynamic counts
-- include zero, one, half width and the largest defined count.
inputs :: [Word32]
inputs = [0, 1, 2, 3, 2147483647, 2147483648, 2147483649, 4294967294, 4294967295]

counts :: [Int]
counts = [0, 1, 16, 31]

main :: IO ()
main = mapM_ (\(value, count) -> print (shiftWord value count))
  [(value, count) | count <- counts, value <- inputs]
