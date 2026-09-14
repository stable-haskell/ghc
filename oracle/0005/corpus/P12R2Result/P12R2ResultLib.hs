-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P12R2ResultLib (R (..), swapR) where

import GHC.Exts

data R = Ok Int# | Err Word#

swapR :: R -> R
swapR r = case r of
  Ok k -> Err (int2Word# (k +# 1#))
  Err w -> Ok (word2Int# w *# 3#)
{-# NOINLINE swapR #-}
