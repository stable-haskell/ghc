{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete input pairs and
-- one observation per pair. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word16] formals/direct xorWord16#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word16#, xorWord16#)
import GHC.Word (Word16 (W16#))

{-# NOINLINE rawXorWord16 #-}
rawXorWord16 :: Word16# -> Word16# -> Word16#
rawXorWord16 x y = xorWord16# x y

xorW16 :: Word16 -> Word16 -> Word16
xorW16 (W16# x) (W16# y) = W16# (rawXorWord16 x y)

inputs :: [(Word16, Word16)]
inputs =
  [(0, 0), (0, 1), (1, 0), (65535, 65535), (65535, 1), (1, 65535),
   (43690, 21845), (21845, 43690), (61440, 15), (15, 61440), (21, 13), (13, 21)]

main :: IO ()
main = mapM_ (\(left, right) -> print (xorW16 left right)) inputs
