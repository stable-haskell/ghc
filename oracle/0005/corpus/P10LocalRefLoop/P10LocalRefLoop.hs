-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}

module P10LocalRefLoop (entry) where

import GHC.Exts

data P = P Int# Int# | Q

mk :: Int# -> P
mk x = case x of
  0# -> Q
  _ -> P x 7#
{-# NOINLINE mk #-}

-- A local known function that loops through its own tail call past the fuel,
-- so it yields, with a reference (`p`) among its lifted free variables. It is
-- called twice, neither call in tail position, so it stays a local function at
-- both levels rather than a join point.
entry :: Int# -> Int#
entry n = case mk n of
  Q -> 0#
  p@(P _ _) ->
    let go :: Int# -> P
        go 0# = p
        go k = go (k -# 1#)
        {-# NOINLINE go #-}
     in case go n of
          Q -> 1#
          P a b -> case go (n -# 1#) of
            Q -> 2#
            P c d -> (a +# b) *# 2# +# xorI# c d
