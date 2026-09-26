-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | Free-var PAP as atomically# argument (ST4-2). Observes the committed
-- heap via readTVarIO# so skip-validation / skip-write mutants are visible
-- (fingerprint 17).
module StmTVarInc (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newTVar# (I# 10#) s0 of
      (# s1, t #) ->
        case atomically# (\s ->
          case readTVar# t s of
            (# s2, I# v #) ->
              case writeTVar# t (I# (v +# 7#)) s2 of
                s3 -> (# s3, I# 0# #)) s1 of
          (# s4, _ #) ->
            case readTVarIO# t s4 of
              (# s5, I# r #) -> (# s5, r #)) of
    (# _, x #) -> x
