-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | casArray# pointer identity on distinct boxes; failure witness folded in.
-- Fingerprint 1019 at -O0/-O1 (AS-4).
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)
import Prelude

data Box = Box Int

freshBox :: Int# -> State# s -> (# State# s, Box #)
freshBox n s0 =
  case newByteArray# 8# s0 of
    (# s1, ba #) ->
      case writeIntArray# ba 0# n s1 of
        s2 ->
          case readIntArray# ba 0# s2 of
            (# s3, m #) -> (# s3, Box (I# m) #)

main :: IO ()
main = IO $ \s0 ->
  case freshBox 1# s0 of
    (# s1, x #) ->
      case freshBox 2# s1 of
        (# s2, y #) ->
          case freshBox 9# s2 of
            (# s3, z #) ->
              case newArray# 1# x s3 of
                (# s4, arr #) ->
                  case casArray# arr 0# y z s4 of
                    (# s5, no, Box (I# witness) #) ->
                      case casArray# arr 0# x z s5 of
                        (# s6, ok, Box (I# fin) #) ->
                          unIO (print (I# (no *# 1000# +# ok *# 100# +# witness *# 10# +# fin))) s6
