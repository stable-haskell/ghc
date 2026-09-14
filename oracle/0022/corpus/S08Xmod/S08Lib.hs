-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S8, library side: a constructor and a function used from another module.
module S08Lib (Pt (..), scale) where

import GHC.Exts

data Pt = Pt Int# Int#

scale :: Int# -> Pt -> Pt
scale k p = case p of
  Pt x y -> Pt (x *# k) (y *# k)
{-# NOINLINE scale #-}
