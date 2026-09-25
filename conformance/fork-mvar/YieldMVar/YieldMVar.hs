-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM twin for YieldMVar: put then take → 11 (no fork# on this tip).
module YieldMVar (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case putMVar# m (I# 11#) s1 of
          s2 ->
            case takeMVar# m s2 of
              (# s3, I# v #) -> (# s3, v #)) of
    (# _, r #) -> r
