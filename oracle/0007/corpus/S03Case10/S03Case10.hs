-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module S03Case10 (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case n of
  0# -> 10#
  _  -> n +# 10#
