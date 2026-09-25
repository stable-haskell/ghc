-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM twin: put 5 / take / *2 → 10.
module ForkPutTake (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case putMVar# m (I# 5#) s1 of
          s2 ->
            case takeMVar# m s2 of
              (# s3, I# v #) -> (# s3, v *# 2# #)) of
    (# _, r #) -> r
