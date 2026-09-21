-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
module RecFun (entry) where

import GHC.Exts

data F = F (Int# -> Int#)

app :: F -> Int# -> Int#
app (F h) x = h x
{-# NOINLINE app #-}

entry :: Int# -> Int#
entry n =
  let ev x = case x of 0# -> 1#; _ -> app (F od) (x -# 1#)
      od x = case x of 0# -> n;  _ -> app (F ev) (x -# 1#)
  in ev 10#
