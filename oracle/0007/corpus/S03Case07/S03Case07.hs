-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module S03Case07 (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case n of
  0# -> 7#
  _  -> n +# 7#
