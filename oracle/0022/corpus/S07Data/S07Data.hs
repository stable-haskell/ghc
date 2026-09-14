-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns, MagicHash, NoImplicitPrelude #-}

-- | S7: a local data type with nullary, one-field and two-field constructors,
-- built strictly and taken apart by its tag.
module S07Data (entry) where

import GHC.Exts

data Shape = Empty | Single Int# | Pair Int# Int#

mk :: Int# -> Shape
mk k = case remInt# k 3# of
  0# -> Empty
  1# -> Single k
  _ -> Pair k (k *# 2#)
{-# NOINLINE mk #-}

weight :: Shape -> Int#
weight s = case s of
  Empty -> 1#
  Single a -> a
  Pair a b -> a +# b
{-# NOINLINE weight #-}

entry :: Int# -> Int#
entry n = go n 0#

-- The bang forces each Shape. A bare variable pattern would not: at -O0 GHC
-- turned `case mk k of s -> ...` into a lazy let, an updatable thunk
-- (freeze inspection, 2026-09-14).
go :: Int# -> Int# -> Int#
go 0# acc = acc
go k acc = case mk k of
  !s -> go (k -# 1#) (acc +# weight s)
