{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete inputs and one
-- observation per input. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word8] formal/direct notWord8#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word8#, notWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawNotWord8 #-}
rawNotWord8 :: Word8# -> Word8#
rawNotWord8 x = notWord8# x

notW8 :: Word8 -> Word8
notW8 (W8# x) = W8# (rawNotWord8 x)

inputs :: [Word8]
inputs = [0, 1, 255, 128, 2, 7, 254, 127, 129, 170, 85, 21]

main :: IO ()
main = mapM_ (print . notW8) inputs
