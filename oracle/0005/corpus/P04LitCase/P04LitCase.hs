-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P04LitCase (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case n of
  0# -> 10#
  1# -> 20#
  7# -> 70#
  _ -> n +# 1#
