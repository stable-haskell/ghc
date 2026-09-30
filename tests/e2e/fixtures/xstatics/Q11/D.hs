-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module D where
import GHC.Exts
data R = A Int R | B Int R | Z
a, b, c :: R
a = A 1 b
b = B 2 c
c = A 4 a
{-# NOINLINE a #-}
{-# NOINLINE b #-}
{-# NOINLINE c #-}
