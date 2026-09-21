-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | freezeArray# copies (non-zero offset); unsafeFreezeArray# aliases.
-- Fingerprint: unsafeSeen*10 + freezeSeen → 21 (AS-4).
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

main :: IO ()
main = IO $ \s0 ->
  case newArray# 1# (0 :: Int) s0 of
    (# s1, mutA #) ->
      case writeArray# mutA 0# (1 :: Int) s1 of
        s2 ->
          case unsafeFreezeArray# mutA s2 of
            (# s3, frozA #) ->
              case writeArray# mutA 0# (2 :: Int) s3 of
                s4 ->
                  case indexArray# frozA 0# of
                    (# I# ua #) ->
                      case newArray# 3# (0 :: Int) s4 of
                        (# s5, mutB #) ->
                          case writeArray# mutB 0# (7 :: Int) s5 of
                            s6 ->
                              case writeArray# mutB 1# (1 :: Int) s6 of
                                s7 ->
                                  case writeArray# mutB 2# (8 :: Int) s7 of
                                    s8 ->
                                      case freezeArray# mutB 1# 1# s8 of
                                        (# s9, frozB #) ->
                                          case writeArray# mutB 1# (2 :: Int) s9 of
                                            s10 ->
                                              case indexArray# frozB 0# of
                                                (# I# fb #) ->
                                                  unIO (print (I# (ua *# 10# +# fb))) s10
