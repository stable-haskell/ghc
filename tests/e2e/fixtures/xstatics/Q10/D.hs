-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module D where
import GHC.Exts
data T = T Int !T
t :: T
t = T 3 t
{-# NOINLINE t #-}
