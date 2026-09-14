-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P05Nullary (entry) where

import GHC.Exts

data T = A | B | C

mk :: Int# -> T
mk k = case andI# k 3# of
  0# -> A
  1# -> B
  _ -> C
{-# NOINLINE mk #-}

entry :: Int# -> Int#
entry n = case mk n of
  A -> 100#
  B -> 200#
  C -> 300#
