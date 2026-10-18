{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete input pairs and
-- one observation per pair. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word8] formals/direct xorWord8#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word8#, xorWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawXorWord8 #-}
rawXorWord8 :: Word8# -> Word8# -> Word8#
rawXorWord8 x y = xorWord8# x y

xorW8 :: Word8 -> Word8 -> Word8
xorW8 (W8# x) (W8# y) = W8# (rawXorWord8 x y)

inputs :: [(Word8, Word8)]
inputs =
  [(0, 0), (0, 1), (1, 0), (255, 255), (255, 1), (1, 255),
   (170, 85), (85, 170), (240, 15), (15, 240), (21, 13), (13, 21)]

main :: IO ()
main = mapM_ (\(left, right) -> print (xorW8 left right)) inputs
