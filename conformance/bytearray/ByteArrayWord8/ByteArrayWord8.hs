-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module ByteArrayWord8 (entry) where
import GHC.Exts
entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newByteArray# 8# s0 of
      (# s1, ba #) ->
        case writeWord8Array# ba 3# (wordToWord8# 0xff##) s1 of
          s2 ->
            case readWord8Array# ba 3# s2 of
              (# s3, w #) -> (# s3, word2Int# (word8ToWord# w) #)) of
    (# _, r #) -> r
