-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
module Main (main) where

import GHC.Float (castDoubleToWord64, castWord64ToDouble)

{-# NOINLINE edge #-}
edge :: Double
edge = castWord64ToDouble 0x8000000000000000

main :: IO ()
main = print (castDoubleToWord64 edge)
