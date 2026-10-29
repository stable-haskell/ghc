-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import GHC.Float (castFloatToWord32, castWord32ToFloat)

{-# NOINLINE edge #-}
edge :: Float
edge = castWord32ToFloat 0x80000000

main :: IO ()
main = print (castFloatToWord32 edge)
