-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | Park/wake fingerprint stand-in (ST4-6). Native Main forks a writer; JVM
-- entry cannot lower fork# yet, so it commits a matching value under atomically#
-- with a free-var TVar (ST4-2). Real park/wake is gated by StmCheck ST4-1.
module StmRetryWake (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newTVar# (I# 7#) s0 of
      (# s1, t #) ->
        case atomically# (\s ->
          case readTVar# t s of
            (# s2, I# v #) -> (# s2, I# v #)) s1 of
          (# s3, I# r #) -> (# s3, r #)) of
    (# _, x #) -> x
