{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, with 12 concrete input pairs
-- and one printed observation per pair. No expected outputs are stored.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [word8] formals/direct timesWord8#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word8#, timesWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawTimesWord8 #-}
rawTimesWord8 :: Word8# -> Word8# -> Word8#
rawTimesWord8 x y = timesWord8# x y

mul :: Word8 -> Word8 -> Word8
mul (W8# x) (W8# y) = W8# (rawTimesWord8 x y)

inputs :: [(Word8, Word8)]
inputs =
  [(0, 0), (7, 2), (2, 7), (0, 1), (1, 255), (255, 1),
   (255, 255), (128, 2), (127, 1), (129, 255), (254, 2), (128, 255)]

main :: IO ()
main = mapM_ (\(left, right) -> print (mul left right)) inputs
