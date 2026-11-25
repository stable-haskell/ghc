{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Standalone original pinned-GHC capture/native/JAR fixture: one supported
-- raw NOINLINE nested Word32# worker by source construction (outer unsigned
-- ltWord32# case with an eqWord32# case in its DEFAULT arm,
-- and/or/xorWord32# leaves over the exact ordered formals,
-- so lt/eq/gt each reach a leaf by source construction; no optimizer
-- removal is claimed), with 12 concrete input pairs and one printed
-- observation per pair. No expected outputs are stored.
--
-- Bit-only companion of the sized-word arithmetic nested fixture: no
-- plus/sub/times operation appears here. Use the installed native driver's
-- DEFAULT automatic plan selection; there is no public worker-selection
-- flag. A later qualification must capture the actual full worker identity
-- and ordered [word32] formals/nested-case shape, establish exactly ONE
-- eligible candidate, and inspect the actual plan receipt/emitted method.
-- Ordinary Java fallback is not plan evidence. Fresh capture, automatic
-- selection, native oracle and JAR runs are UNRUN.
module Main where

import GHC.Exts (Word32#, andWord32#, eqWord32#, ltWord32#, orWord32#, xorWord32#)
import GHC.Word (Word32 (W32#))

{-# NOINLINE rawNestedWord32Bit #-}
rawNestedWord32Bit :: Word32# -> Word32# -> Word32#
rawNestedWord32Bit x y = case ltWord32# x y of
  1# -> andWord32# x y
  _ -> case eqWord32# x y of
    1# -> orWord32# x y
    _ -> xorWord32# x y

nestedWord32Bit :: Word32 -> Word32 -> Word32
nestedWord32Bit (W32# x) (W32# y) = W32# (rawNestedWord32Bit x y)

-- Unsigned order disagrees with signed order across the high bit; rows also
-- exercise zero, equality, the full mask, and alternating bit patterns.
-- Native results are supplied only by a future fresh pinned-GHC run.
inputs :: [(Word32, Word32)]
inputs =
  [(0, 0), (0, 1), (1, 0), (1, 2), (2, 1),
   (2147483647, 2147483648), (2147483648, 2147483647), (2147483648, 2147483648),
   (4294967295, 0), (0, 4294967295), (4294967295, 4294967295), (2863311530, 1431655765)]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedWord32Bit x y)) inputs
