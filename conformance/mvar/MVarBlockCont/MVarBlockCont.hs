-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | MV17-1 reproducer: block on takeMVar# in non-tail position, then n +# 100#.
-- After wake, must yield n+100 (105 for n=5), not the raw payload / stale n.
-- Driven by RTS harness (second fiber put) — fork# not lowered on this tip.
module MVarBlockCont (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry n =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case takeMVar# m s1 of
          (# s2, _ #) -> (# s2, n +# 100# #)) of
    (# _, r #) -> r
