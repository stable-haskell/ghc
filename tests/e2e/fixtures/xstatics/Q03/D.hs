-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (C(..), T(..), useC) where
import GHC.Exts
class C a where
  m1 :: a -> Int#
  m2 :: a -> Int# -> Int#
data T = T
instance C T where
  m1 _ = 3#
  m2 _ k = k +# 4#
useC :: C a => a -> Int# -> Int#
useC x n = m2 x (m1 x +# n)
{-# NOINLINE useC #-}
