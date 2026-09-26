-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: newTVar# / atomically# / readTVar# / writeTVar# / readTVarIO#.
-- Fingerprint 17 (RO StmTVarInc: 10+7). Top-level NOINLINE txn avoids a
-- free-var PAP as the atomically# argument (admission/enter path).
module StmTVarInc (entry) where

import GHC.Exts

txn :: State# RealWorld -> (# State# RealWorld, Int #)
txn s0 =
  case newTVar# (I# 10#) s0 of
    (# s1, t #) ->
      case readTVar# t s1 of
        (# s2, I# v #) ->
          case writeTVar# t (I# (v +# 7#)) s2 of
            s3 ->
              case readTVar# t s3 of
                (# s4, I# r #) -> (# s4, I# r #)
{-# NOINLINE txn #-}

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case atomically# txn s0 of
      (# s1, I# r #) ->
        case newTVar# (I# r) s1 of
          (# s2, t #) ->
            case readTVarIO# t s2 of
              (# s3, I# r2 #) -> (# s3, r2 #)) of
    (# _, x #) -> x
