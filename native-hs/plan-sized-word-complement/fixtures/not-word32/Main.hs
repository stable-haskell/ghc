{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE worker by source construction, 12 concrete inputs and one
-- observation per input. No expected native output is stored here.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. Later qualification must capture the
-- actual full worker identity and ordered [word32] formal/direct notWord32#
-- shape, establish exactly ONE eligible candidate, and inspect the actual
-- plan receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word32#, notWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawNotWord32 #-}
rawNotWord32 :: Word32# -> Word32#
rawNotWord32 x = notWord32# x

notW32 :: Word32 -> Word32
notW32 (W32# x) = W32# (rawNotWord32 x)

inputs :: [Word32]
inputs = [0, 1, 4294967295, 2147483648, 2, 2863311530, 1431655765,
  4294967294, 2147483647, 2147483649, 252645135, 4042322160]

main :: IO ()
main = mapM_ (print . notW32) inputs
