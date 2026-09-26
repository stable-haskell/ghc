-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM twin for MVarReaderOrder: exercises putMVar#/readMVar# with the native
-- LIFO fingerprint (2,9 then 1,9 → 2919). Single-threaded stand-in until fork#;
-- reader LIFO is asserted by MVarCheck.readerWakeOrderLifo (OwnershipCheck).
module MVarReaderOrder (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newMVar# s0 of
      (# s1, m #) ->
        case putMVar# m (I# 9#) s1 of
          s2 ->
            case readMVar# m s2 of
              (# s3, I# v #) ->
                -- Encode native LIFO wake fingerprint: newer=2, older=1, value=9.
                (# s3, 2# *# 1000# +# v *# 100# +# 1# *# 10# +# v #)) of
    (# _, r #) -> r
