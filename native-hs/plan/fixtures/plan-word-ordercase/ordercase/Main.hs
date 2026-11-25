{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- Shape bet: each worker must retain an ORIGINAL unsigned Word# comparison
-- case (1#/DEFAULT alternatives over ltWord#/leWord#/gtWord#/geWord#) with
-- direct Word# arithmetic tails. Fresh native stdout is the independent
-- oracle; no golden is stored here. Capture is UNRUN: if the pinned frontend
-- does not emit a shape above, abandon that shape rather than rewriting
-- source or capture to manufacture admission.
module Main where

import GHC.Exts (Word (W#), Word#,
  plusWord#, minusWord#, timesWord#,
  ltWord#, leWord#, gtWord#, geWord#)

{-# NOINLINE rawLtCaseW #-}
rawLtCaseW :: Word# -> Word# -> Word#
rawLtCaseW x y = case ltWord# x y of 1# -> plusWord# x y; _ -> minusWord# x y

{-# NOINLINE rawLeCaseW #-}
rawLeCaseW :: Word# -> Word# -> Word#
rawLeCaseW x y = case leWord# x y of 1# -> minusWord# x y; _ -> timesWord# x y

{-# NOINLINE rawGtCaseW #-}
rawGtCaseW :: Word# -> Word# -> Word#
rawGtCaseW x y = case gtWord# x y of 1# -> timesWord# y x; _ -> plusWord# x y

{-# NOINLINE rawGeCaseW #-}
rawGeCaseW :: Word# -> Word# -> Word#
rawGeCaseW x y = case geWord# x y of 1# -> minusWord# x 1##; _ -> plusWord# x y

ltCaseW, leCaseW, gtCaseW, geCaseW :: Word -> Word -> Word
ltCaseW (W# x) (W# y) = W# (rawLtCaseW x y)
leCaseW (W# x) (W# y) = W# (rawLeCaseW x y)
gtCaseW (W# x) (W# y) = W# (rawGtCaseW x y)
geCaseW (W# x) (W# y) = W# (rawGeCaseW x y)

-- Twelve input pairs per operation; later native stdout defines all 48 rows.
-- Includes unsigned/signed disagreements on both sides of the high bit.
pairs :: [(Word, Word)]
pairs = [(0, 0), (maxBound, maxBound), (maxBound, 1), (1, maxBound),
  (9223372036854775808, 9223372036854775807),
  (9223372036854775807, 9223372036854775808),
  (9223372036854775808, 9223372036854775808), (0, maxBound), (maxBound, 0),
  (0, 1), (1, 0), (7, 2)]

main :: IO ()
main = mapM_ (\operation -> mapM_ (\(x, y) -> print (operation x y)) pairs)
  [ltCaseW, leCaseW, gtCaseW, geCaseW]
