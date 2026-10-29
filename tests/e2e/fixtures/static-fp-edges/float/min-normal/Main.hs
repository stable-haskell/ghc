-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Float (F#))
import GHC.Float (castFloatToWord32)

{-# NOINLINE edge #-}
edge :: Float
edge = F# 1.1754943508222875e-38#

main :: IO ()
main = print (castFloatToWord32 edge)
