-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module D (Cons(..), xs) where
import GHC.Exts
data Cons = Cons Int# Cons
xs :: Cons
xs = Cons 5# xs
{-# NOINLINE xs #-}
