-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
-- Source-shape fixture for the direct scalar FMA word-bank lane. The
-- independent Goal 0024 FloatingFmaSlice remains the native edge oracle.
module NativeFmaWords (fmaFloatWord, fmaDoubleWord) where

import GHC.Exts (Double#, Float#, fmaddDouble#, fmaddFloat#)

{-# NOINLINE fmaFloatWord #-}
fmaFloatWord :: Float# -> Float# -> Float# -> Float#
fmaFloatWord x y z = fmaddFloat# x y z

{-# NOINLINE fmaDoubleWord #-}
fmaDoubleWord :: Double# -> Double# -> Double# -> Double#
fmaDoubleWord x y z = fmaddDouble# x y z
