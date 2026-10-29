-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module NativeFma (fmaFloat, fmaDouble) where
import GHC.Exts (Float#, Double#, fmaddFloat#, fmaddDouble#)
{-# NOINLINE fmaFloat #-}
fmaFloat :: Float# -> Float# -> Float# -> Float#
fmaFloat x y z = fmaddFloat# x y z
{-# NOINLINE fmaDouble #-}
fmaDouble :: Double# -> Double# -> Double# -> Double#
fmaDouble x y z = fmaddDouble# x y z
