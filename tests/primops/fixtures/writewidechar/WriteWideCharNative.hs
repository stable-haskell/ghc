-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main where

import GHC.Exts
import GHC.IO (IO (..))

-- Independent native input: one legal Unicode scalar in a 16-byte pinned
-- allocation. Observe its four stored bytes through the array alias.
{-# NOINLINE probe #-}
probe :: IO (Int, Int, Int, Int)
probe = IO $ \s0 ->
  case newPinnedByteArray# 16# s0 of
    (# s1, ba #) ->
      case mutableByteArrayContents# ba of
        addr -> case writeWideCharOffAddr# addr 1# (chr# 128578#) s1 of
          s2 -> case readCharArray# ba 4# s2 of
            (# s3, a #) -> case readCharArray# ba 5# s3 of
              (# s4, b #) -> case readCharArray# ba 6# s4 of
                (# s5, c #) -> case readCharArray# ba 7# s5 of
                  (# s6, d #) ->
                    (# s6, (I# (ord# a), I# (ord# b), I# (ord# c), I# (ord# d)) #)

main :: IO ()
main = probe >>= print
