-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module S03Case14 (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case n of
  0# -> 14#
  _  -> n +# 14#
