{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE nested Word32# worker by source construction (outer unsigned
-- ltWord32# case with an eqWord32# case in its DEFAULT arm,
-- plus/sub/timesWord32# leaves over the exact ordered formals,
-- so lt/eq/gt each reach a leaf by source construction; no optimizer
-- removal is claimed), with 12 concrete input pairs and one printed
-- observation per pair. No expected outputs are stored.
--
-- Use the installed native driver's DEFAULT automatic plan selection; there
-- is no public worker-selection flag. A later qualification must capture the
-- actual full worker identity and ordered [word32] formals/nested-case shape,
-- establish exactly ONE eligible candidate, and inspect the actual plan
-- receipt/emitted method. Ordinary Java fallback is not plan evidence.
-- Fresh capture, automatic selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word32#, eqWord32#, ltWord32#, plusWord32#, subWord32#, timesWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawNestedWord32 #-}
rawNestedWord32 :: Word32# -> Word32# -> Word32#
rawNestedWord32 x y = case ltWord32# x y of
  1# -> plusWord32# x y
  _ -> case eqWord32# x y of
    1# -> subWord32# x y
    _ -> timesWord32# x y

nestedWord32 :: Word32 -> Word32 -> Word32
nestedWord32 (W32# x) (W32# y) = W32# (rawNestedWord32 x y)

-- Unsigned order disagrees with signed order across the high bit;
-- arithmetic rows also exercise zero, equality, and Word32 wraparound.
-- Native results are supplied only by a future fresh pinned-GHC run.
inputs :: [(Word32, Word32)]
inputs =
  [(0, 0), (0, 1), (1, 0), (1, 2), (2, 1),
   (2147483647, 2147483648), (2147483648, 2147483647), (2147483648, 2147483648),
   (4294967295, 1), (1, 4294967295), (4294967295, 4294967295), (4294967294, 4294967295)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedWord32 x y)) inputs
