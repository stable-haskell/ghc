{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete input pairs and
-- one observation per pair. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word16] formals/direct subWord16#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word16#, subWord16#)
import GHC.Word (Word16 (W16#))

{-# NOINLINE rawSubWord16 #-}
rawSubWord16 :: Word16# -> Word16# -> Word16#
rawSubWord16 x y = subWord16# x y

sub :: Word16 -> Word16 -> Word16
sub (W16# x) (W16# y) = W16# (rawSubWord16 x y)

inputs :: [(Word16, Word16)]
inputs =
  [(0, 0), (7, 2), (2, 7), (0, 1), (1, 65535), (65535, 1),
   (65535, 65535), (32768, 2), (32767, 1), (32769, 65535), (65534, 2), (32768, 65535)]

main :: IO ()
main = mapM_ (\(left, right) -> print (sub left right)) inputs
