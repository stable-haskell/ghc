-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: newMVar# / putMVar# / takeMVar# (non-blocking path). Fingerprint 42.
module MVarTakePut (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case putMVar# m (I# 41#) s1 of
          s2 ->
            case takeMVar# m s2 of
              (# s3, I# v #) -> (# s3, v +# 1# #)) of
    (# _, r #) -> r
