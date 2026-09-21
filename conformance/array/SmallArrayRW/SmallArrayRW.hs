-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: SmallArray init + non-zero index. Fingerprint 59.
module SmallArrayRW (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newSmallArray# 3# (I# 5#) s0 of
      (# s1, arr #) ->
        case writeSmallArray# arr 2# (I# 9#) s1 of
          s2 ->
            case readSmallArray# arr 0# s2 of
              (# s3, I# a #) ->
                case readSmallArray# arr 2# s3 of
                  (# s4, I# b #) ->
                    (# s4, a *# 10# +# b #)) of
    (# _, r #) -> r
