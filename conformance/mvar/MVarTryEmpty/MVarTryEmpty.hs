-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: tryTakeMVar# on empty → flag 0. Fingerprint 1 (True as Int).
module MVarTryEmpty (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case tryTakeMVar# m s1 of
          (# s2, flag, _ #) ->
            -- GHC: 0# = fail → True; encode as 1
            case flag of
              0# -> (# s2, 1# #)
              _  -> (# s2, 0# #)) of
    (# _, r #) -> r
