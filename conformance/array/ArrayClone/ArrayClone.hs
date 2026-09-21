-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | JVM entry: cloneMutableArray# at non-zero offset + partial length (AS-4).
-- Fingerprint 2099.
module ArrayClone (entry) where
import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newArray# 4# (I# 0#) s0 of
      (# s1, arr #) ->
        case writeArray# arr 0# (I# 10#) s1 of
          s2 ->
            case writeArray# arr 1# (I# 20#) s2 of
              s3 ->
                case writeArray# arr 2# (I# 30#) s3 of
                  s4 ->
                    case writeArray# arr 3# (I# 40#) s4 of
                      s5 ->
                        -- offset 1#, n 2# on length 4 (not full-range)
                        case cloneMutableArray# arr 1# 2# s5 of
                          (# s6, cl #) ->
                            case writeArray# arr 1# (I# 99#) s6 of
                              s7 ->
                                case readArray# cl 0# s7 of
                                  (# s8, I# a #) ->
                                    case readArray# arr 1# s8 of
                                      (# s9, I# b #) ->
                                        (# s9, a *# 100# +# b #)) of
    (# _, r #) -> r
