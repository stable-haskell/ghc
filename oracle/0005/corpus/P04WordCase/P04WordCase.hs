-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P04WordCase (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n = case int2Word# n of
  3## -> 33#
  5## -> 55#
  _ -> 0#
