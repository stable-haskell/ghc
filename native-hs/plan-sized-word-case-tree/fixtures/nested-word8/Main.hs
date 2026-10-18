{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE nested Word8# worker by source construction (outer unsigned
-- ltWord8# case with an eqWord8# case in its DEFAULT arm,
-- plus/sub/timesWord8# leaves over the exact ordered formals,
-- so lt/eq/gt each reach a leaf by source construction; no optimizer
-- removal is claimed), with 12 concrete input pairs and one printed
-- observation per pair. No expected outputs are stored.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [word8] formals/nested-case shape,
-- establish exactly ONE eligible candidate, and inspect the actual plan
-- receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word8#, eqWord8#, ltWord8#, plusWord8#, subWord8#, timesWord8#)
import GHC.Word (Word8 (W8#))

{-# NOINLINE rawNestedWord8 #-}
rawNestedWord8 :: Word8# -> Word8# -> Word8#
rawNestedWord8 x y = case ltWord8# x y of
  1# -> plusWord8# x y
  _ -> case eqWord8# x y of
    1# -> subWord8# x y
    _ -> timesWord8# x y

nestedWord8 :: Word8 -> Word8 -> Word8
nestedWord8 (W8# x) (W8# y) = W8# (rawNestedWord8 x y)

-- Unsigned order disagrees with signed order across the high bit;
-- arithmetic rows also exercise zero, equality, and Word8 wraparound.
-- Native results are supplied only by a future fresh pinned-GHC run.
inputs :: [(Word8, Word8)]
inputs =
  [(0, 0), (0, 1), (1, 0), (1, 2), (2, 1),
   (127, 128), (128, 127), (128, 128),
   (255, 1), (1, 255), (255, 255), (254, 255)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedWord8 x y)) inputs
