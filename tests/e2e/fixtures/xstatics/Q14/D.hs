-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (C(..), xs, ys, getYs) where
import GHC.Exts
data C = C Int# C | N
xs :: C
xs = C 1# xs
ys :: C
ys = C 2# xs
{-# NOINLINE xs #-}
{-# NOINLINE ys #-}
getYs :: Int# -> C
getYs _ = ys
{-# NOINLINE getYs #-}
