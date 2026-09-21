-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Native harness: SmallArray init + non-zero index. Fingerprint 59.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)
main :: IO ()
main = IO $ \s0 ->
  case newSmallArray# 3# (5 :: Int) s0 of
    (# s1, arr #) ->
      case writeSmallArray# arr 2# (9 :: Int) s1 of
        s2 ->
          case readSmallArray# arr 0# s2 of
            (# s3, I# a #) ->
              case readSmallArray# arr 2# s3 of
                (# s4, I# b #) ->
                  unIO (print (I# (a *# 10# +# b))) s4
