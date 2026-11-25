{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- One original nested Word# worker for the typed case-tree projector.
-- Fresh pinned capture and native/JAR differential are required; this file
-- contains no output golden and is not evidence of successful admission.
module Main where

import GHC.Exts (Word (W#), Word#, eqWord#, ltWord#, minusWord#, plusWord#, timesWord#)

{-# NOINLINE rawNestedWord #-}
rawNestedWord :: Word# -> Word# -> Word#
rawNestedWord x y = case ltWord# x y of
  1# -> case eqWord# x 0## of
    1# -> plusWord# x y
    _ -> minusWord# x y
  _ -> timesWord# x y

nestedWord :: Word -> Word -> Word
nestedWord (W# x) (W# y) = W# (rawNestedWord x y)

-- Unsigned order disagrees with signed order across the high bit; arithmetic
-- rows also exercise zero, equality, and Word# wraparound. Native results are
-- supplied only by a future fresh pinned-GHC run.
inputs :: [(Word, Word)]
inputs =
  [ (0, 0), (0, 1), (1, 0), (1, 2), (2, 1)
  , (9223372036854775807, 9223372036854775808)
  , (9223372036854775808, 9223372036854775807)
  , (9223372036854775808, 9223372036854775808)
  , (maxBound, 1), (1, maxBound), (maxBound, maxBound)
  , (maxBound - 1, maxBound)
  ]

main :: IO ()
main = mapM_ (\(x, y) -> print (nestedWord x y)) inputs
