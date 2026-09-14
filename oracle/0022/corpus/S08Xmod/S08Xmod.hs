-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

-- | S8: a known call and a constructor from another module.
module S08Xmod (entry) where

import GHC.Exts
import S08Lib (Pt (..), scale)

entry :: Int# -> Int#
entry n = case scale n (Pt 3# 4#) of
  Pt x y -> x +# y
