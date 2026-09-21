-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Overlapping copyMutableArray# forward: [0,1,2,3,4] copy 0→1 n=4 → [0,0,1,2,3]
-- Fingerprint packs five digits: 00123.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

fill :: MutableArray# s Int -> State# s -> State# s
fill arr s0 =
  case writeArray# arr 0# (0 :: Int) s0 of
    s1 -> case writeArray# arr 1# (1 :: Int) s1 of
      s2 -> case writeArray# arr 2# (2 :: Int) s2 of
        s3 -> case writeArray# arr 3# (3 :: Int) s3 of
          s4 -> writeArray# arr 4# (4 :: Int) s4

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

main :: IO ()
main = IO $ \s0 ->
  case newArray# 5# (0 :: Int) s0 of
    (# s1, arr #) ->
      case fill arr s1 of
        s2 ->
          case copyMutableArray# arr 0# arr 1# 4# s2 of
            s3 ->
              case pack arr s3 of
                (# s4, fp #) -> unIO (print (I# fp)) s4
