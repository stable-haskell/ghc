-- SPDX-License-Identifier: Apache-2.0
-- | Real-GHC fixture for @ghcd --mcp@: typed holes @_@ at top level
-- and under a @where@ binding (the latter makes its binder opaque.
-- See Note [Real-Haskell workspace loading]).
module HsHoles where

useHole :: Int -> Int
useHole x = x + _

kHole :: Int -> Int
kHole x = _ + x

whereHole :: Int -> Int
whereHole x = y + 1
  where
    y = _ + x
