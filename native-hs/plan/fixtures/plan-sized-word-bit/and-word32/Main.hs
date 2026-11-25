{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete input pairs and
-- one observation per pair. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word32] formals/direct andWord32#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word32#, andWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawAndWord32 #-}
rawAndWord32 :: Word32# -> Word32# -> Word32#
rawAndWord32 x y = andWord32# x y

andW32 :: Word32 -> Word32 -> Word32
andW32 (W32# x) (W32# y) = W32# (rawAndWord32 x y)

inputs :: [(Word32, Word32)]
inputs =
  [(0, 0), (0, 1), (1, 0), (4294967295, 4294967295), (4294967295, 1), (1, 4294967295),
   (2863311530, 1431655765), (1431655765, 2863311530),
   (4042322160, 252645135), (252645135, 4042322160), (21, 13), (13, 21)]

main :: IO ()
main = mapM_ (\(left, right) -> print (andW32 left right)) inputs
