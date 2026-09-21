-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | cloneMutableArray#: non-zero offset + partial length. Fingerprint 2099.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

main :: IO ()
main = IO $ \s0 ->
  case newArray# 4# (0 :: Int) s0 of
    (# s1, arr #) ->
      case writeArray# arr 0# (10 :: Int) s1 of
        s2 ->
          case writeArray# arr 1# (20 :: Int) s2 of
            s3 ->
              case writeArray# arr 2# (30 :: Int) s3 of
                s4 ->
                  case writeArray# arr 3# (40 :: Int) s4 of
                    s5 ->
                      case cloneMutableArray# arr 1# 2# s5 of
                        (# s6, cl #) ->
                          case writeArray# arr 1# (99 :: Int) s6 of
                            s7 ->
                              case readArray# cl 0# s7 of
                                (# s8, I# a #) ->
                                  case readArray# arr 1# s8 of
                                    (# s9, I# b #) ->
                                      unIO (print (I# (a *# 100# +# b))) s9
