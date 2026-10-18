{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete input pairs and
-- one observation per pair. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word32] formals/direct timesWord32#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word32#, timesWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawTimesWord32 #-}
rawTimesWord32 :: Word32# -> Word32# -> Word32#
rawTimesWord32 x y = timesWord32# x y

mul :: Word32 -> Word32 -> Word32
mul (W32# x) (W32# y) = W32# (rawTimesWord32 x y)

inputs :: [(Word32, Word32)]
inputs =
  [(0, 0), (7, 2), (2, 7), (0, 1), (1, 4294967295), (4294967295, 1),
   (4294967295, 4294967295), (2147483648, 2), (2147483647, 1), (2147483649, 4294967295), (4294967294, 2), (2147483648, 4294967295)]

main :: IO ()
main = mapM_ (\(left, right) -> print (mul left right)) inputs
