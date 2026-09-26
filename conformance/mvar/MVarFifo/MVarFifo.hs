-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM twin for MVarFifo: exercises putMVar#/takeMVar# with the native FIFO
-- fingerprint (1,10 then 2,20 → 2040). Single-threaded stand-in until fork#;
-- queue discipline is asserted by MVarCheck.takerFifoOrder (OwnershipCheck).
module MVarFifo (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case putMVar# m (I# 10#) s1 of
          s2 ->
            case takeMVar# m s2 of
              (# s3, I# va #) ->
                case putMVar# m (I# 20#) s3 of
                  s4 ->
                    case takeMVar# m s4 of
                      (# s5, I# vb #) ->
                        (# s5, 1# *# 1000# +# va *# 100# +# 2# *# 10# +# vb #)) of
    (# _, r #) -> r
