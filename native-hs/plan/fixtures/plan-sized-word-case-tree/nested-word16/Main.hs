{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE nested Word16# worker by source construction (outer unsigned
-- ltWord16# case with an eqWord16# case in its DEFAULT arm,
-- plus/sub/timesWord16# leaves over the exact ordered formals,
-- so lt/eq/gt each reach a leaf by source construction; no optimizer
-- removal is claimed), with 12 concrete input pairs and one printed
-- observation per pair. No expected outputs are stored.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [word16] formals/nested-case shape,
-- establish exactly ONE eligible candidate, and inspect the actual plan
-- receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word16#, eqWord16#, ltWord16#, plusWord16#, subWord16#, timesWord16#)
import GHC.Word (Word16 (W16#))

{-# NOINLINE rawNestedWord16 #-}
rawNestedWord16 :: Word16# -> Word16# -> Word16#
rawNestedWord16 x y = case ltWord16# x y of
  1# -> plusWord16# x y
  _ -> case eqWord16# x y of
    1# -> subWord16# x y
    _ -> timesWord16# x y

nestedWord16 :: Word16 -> Word16 -> Word16
nestedWord16 (W16# x) (W16# y) = W16# (rawNestedWord16 x y)

-- Unsigned order disagrees with signed order across the high bit;
-- arithmetic rows also exercise zero, equality, and Word16 wraparound.
-- Native results are supplied only by a future fresh pinned-GHC run.
inputs :: [(Word16, Word16)]
inputs =
  [(0, 0), (0, 1), (1, 0), (1, 2), (2, 1),
   (32767, 32768), (32768, 32767), (32768, 32768),
   (65535, 1), (1, 65535), (65535, 65535), (65534, 65535)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedWord16 x y)) inputs
