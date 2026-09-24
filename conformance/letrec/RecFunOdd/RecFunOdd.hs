-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude #-}
-- | Asymmetric mutual fun-values (R-2 / RL-2). args "5" → native 58.
-- Result depends on which sibling each Pap calls (wrong-sibling mutant → 32000).
module RecFunOdd (entry) where

import GHC.Exts

data F = F (Int# -> Int#)

app :: F -> Int# -> Int#
app (F h) x = h x
{-# NOINLINE app #-}

entry :: Int# -> Int#
entry n =
  let ev x = case x of 0# -> 1000#; _ -> 2# *# app (F od) (x -# 1#)
      od x = case x of 0# -> n;     _ -> 3# +# app (F ev) (x -# 1#)
  in ev n
