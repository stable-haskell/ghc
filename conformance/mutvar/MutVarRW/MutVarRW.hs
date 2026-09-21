-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: newMutVar# / writeMutVar# / readMutVar#. Fingerprint = read+1 → 10.
module MutVarRW (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMutVar# (I# 0#) s0 of
      (# s1, mv #) ->
        case writeMutVar# mv (I# 9#) s1 of
          s2 ->
            case readMutVar# mv s2 of
              (# s3, I# n #) -> (# s3, n +# 1# #)) of
    (# _, r #) -> r
