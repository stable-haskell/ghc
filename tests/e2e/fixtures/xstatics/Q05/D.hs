-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (C(..), S(..), T(..), useS) where
import GHC.Exts
class C a where
  m1 :: a -> Int#
  m2 :: a -> Int#
  m2 x = m1 x +# 1#
class C a => S a where
  s1 :: a -> Int#
  s2 :: a -> Int#
data T = T
instance C T where
  m1 _ = 3#
instance S T where
  s1 x = m2 x +# 10#
  s2 _ = 0#
useS :: S a => a -> Int# -> Int#
useS x n = s1 x +# m1 x +# s2 x +# n
{-# NOINLINE useS #-}
