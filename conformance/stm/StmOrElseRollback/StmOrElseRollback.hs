-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | Left writes then retries; right reads the same TVar. Native answer 0 proves
-- left writes rolled back (ST4-6 orelse-no-rollback kill). Free-var PAPs (ST4-2).
module StmOrElseRollback (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newTVar# (I# 0#) s0 of
      (# s1, t #) ->
        case atomically# (\s ->
          catchRetry#
            (\sL ->
              case writeTVar# t (I# 1#) sL of
                sL2 -> retry# sL2)
            (\sR ->
              case readTVar# t sR of
                (# sR2, I# x #) -> (# sR2, I# x #))
            s) s1 of
          (# s2, I# r #) -> (# s2, r #)) of
    (# _, x #) -> x
