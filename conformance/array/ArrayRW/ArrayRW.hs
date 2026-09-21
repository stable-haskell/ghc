-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}

-- | JVM entry: init fill observed + distinct indices. Fingerprint 7123.
-- Mutants that ignore init or collapse indices go red under --check-jvm.
module ArrayRW (entry) where

import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newArray# 4# (I# 7#) s0 of
      (# s1, arr #) ->
        case writeArray# arr 1# (I# 1#) s1 of
          s2 ->
            case writeArray# arr 2# (I# 2#) s2 of
              s3 ->
                case writeArray# arr 3# (I# 3#) s3 of
                  s4 ->
                    case readArray# arr 0# s4 of
                      (# s5, I# a #) ->
                        case readArray# arr 1# s5 of
                          (# s6, I# b #) ->
                            case readArray# arr 2# s6 of
                              (# s7, I# c #) ->
                                case readArray# arr 3# s7 of
                                  (# s8, I# d #) ->
                                    (# s8, a *# 1000# +# b *# 100# +# c *# 10# +# d #)) of
    (# _, r #) -> r
