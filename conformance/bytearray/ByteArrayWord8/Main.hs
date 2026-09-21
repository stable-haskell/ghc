-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)
main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 8# s0 of
    (# s1, ba #) ->
      case writeWord8Array# ba 3# (wordToWord8# 0xff##) s1 of
        s2 ->
          case readWord8Array# ba 3# s2 of
            (# s3, w #) -> unIO (print (W# (word8ToWord# w))) s3
