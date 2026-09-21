-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | JVM entry: copyMutableArray# overlap forward → fingerprint 123 (= 00123).
module ArrayCopyOverlapFwd (entry) where
import GHC.Exts

fill :: MutableArray# s Int -> State# s -> State# s
fill arr s0 =
  case writeArray# arr 0# (I# 0#) s0 of
    s1 -> case writeArray# arr 1# (I# 1#) s1 of
      s2 -> case writeArray# arr 2# (I# 2#) s2 of
        s3 -> case writeArray# arr 3# (I# 3#) s3 of
          s4 -> writeArray# arr 4# (I# 4#) s4

pack :: MutableArray# s Int -> State# s -> (# State# s, Int# #)
pack arr s0 =
  case readArray# arr 0# s0 of
    (# s1, I# a #) ->
      case readArray# arr 1# s1 of
        (# s2, I# b #) ->
          case readArray# arr 2# s2 of
            (# s3, I# c #) ->
              case readArray# arr 3# s3 of
                (# s4, I# d #) ->
                  case readArray# arr 4# s4 of
                    (# s5, I# e #) ->
                      (# s5, a *# 10000# +# b *# 1000# +# c *# 100# +# d *# 10# +# e #)

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newArray# 5# (I# 0#) s0 of
      (# s1, arr #) ->
        case fill arr s1 of
          s2 ->
            case copyMutableArray# arr 0# arr 1# 4# s2 of
              s3 -> pack arr s3) of
    (# _, r #) -> r
