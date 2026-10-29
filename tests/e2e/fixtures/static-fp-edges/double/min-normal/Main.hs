-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE MagicHash #-}
module Main (main) where

import GHC.Exts (Double (D#))
import GHC.Float (castDoubleToWord64)

{-# NOINLINE edge #-}
edge :: Double
edge = D# 2.2250738585072014e-308##

main :: IO ()
main = print (castDoubleToWord64 edge)
