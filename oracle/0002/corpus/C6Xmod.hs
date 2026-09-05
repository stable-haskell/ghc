{-# LANGUAGE MagicHash #-}
-- SPDX-License-Identifier: Apache-2.0
-- Class 6: imports C2Data and C1Prim so the STG dump must name both
-- foreign modules.

module C6Xmod
  ( mix
  ) where

import C1Prim (addPrim)
import C2Data (T (..), size)
import GHC.Exts (Double (D#), Int (I#))

mix :: T -> Double
mix t =
  let I# n = size t
  in  addPrim 1# 2.0## (I# n) (D# 0.0##)
