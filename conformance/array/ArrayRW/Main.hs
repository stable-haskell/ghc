-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native harness: init fill + distinct indices (wrong-answer discriminating).
-- newArray# 4# init=7; write 1,2,3; slot 0 stays 7. Fingerprint 7123.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)
main :: IO ()
main = IO $ \s0 ->
  case newArray# 4# (7 :: Int) s0 of
    (# s1, arr #) ->
      case writeArray# arr 1# (1 :: Int) s1 of
        s2 ->
          case writeArray# arr 2# (2 :: Int) s2 of
            s3 ->
              case writeArray# arr 3# (3 :: Int) s3 of
                s4 ->
                  case readArray# arr 0# s4 of
                    (# s5, I# a #) ->
                      case readArray# arr 1# s5 of
                        (# s6, I# b #) ->
                          case readArray# arr 2# s6 of
                            (# s7, I# c #) ->
                              case readArray# arr 3# s7 of
                                (# s8, I# d #) ->
                                  unIO (print (I# (a *# 1000# +# b *# 100# +# c *# 10# +# d))) s8
