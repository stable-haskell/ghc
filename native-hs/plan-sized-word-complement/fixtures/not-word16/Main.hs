{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete inputs and one
-- observation per input. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word16] formal/direct notWord16#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word16#, notWord16#)
import GHC.Word (Word16 (W16#))

{-# NOINLINE rawNotWord16 #-}
rawNotWord16 :: Word16# -> Word16#
rawNotWord16 x = notWord16# x

notW16 :: Word16 -> Word16
notW16 (W16# x) = W16# (rawNotWord16 x)

inputs :: [Word16]
inputs = [0, 1, 65535, 32768, 2, 43690, 21845, 65534, 32767, 32769, 255, 65280]

main :: IO ()
main = mapM_ (print . notW16) inputs
