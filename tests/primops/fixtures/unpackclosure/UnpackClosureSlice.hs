-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module UnpackClosureSlice (P(..), S1(..), S2(..), mkP, mkS1, mkS2) where

import GHC.Exts
import Prelude (Double, Int, Word)

-- Focused unpackClosure# slice types: P is the three-full-word
-- Int#/Word#/Double# constructor (natively CONSTR_NOCAF: (0,3) falls in
-- the (0,_) arm of rtsClosureType, Layout.hs), S1/S2 the one- and
-- two-word controls (CONSTR_0_1/CONSTR_0_2). Each type has a single
-- constructor, so the native dataToTag# is 1 and the JVM zero-based image
-- tag is 0. Pointer, Addr#, narrow, and nullary shapes are NOT in this
-- corpus: the JVM REFUSEs them per the UnpackClosureOps contract, pinned
-- by UnpackClosureCheck instead.
data P = P Int# Word# Double#
data S1 = S1 Int#
data S2 = S2 Word# Double#

-- NOINLINE runtime producers: the constructor applications are genuinely
-- heap-built at runtime (never constant-folded), with values the driver
-- derives from its argv. Boxed arguments keep the call sites simple; the
-- unboxing happens inside the opaque producer.
{-# NOINLINE mkP #-}
mkP :: Int -> Word -> Double -> P
mkP (I# i) (W# w) (D# d) = P i w d

{-# NOINLINE mkS1 #-}
mkS1 :: Int -> S1
mkS1 (I# i) = S1 i

{-# NOINLINE mkS2 #-}
mkS2 :: Word -> Double -> S2
mkS2 (W# w) (D# d) = S2 w d
