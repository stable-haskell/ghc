-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | SF-1: JVM fingerprint twin for free-var TVar under atomically# (ST4-2).
-- Does NOT park: the TVar already holds 7. Native Main forks a writer and
-- blocks in retry; true compiled park+wake is CompilerAbiCheck.stmRetryParkWake.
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
