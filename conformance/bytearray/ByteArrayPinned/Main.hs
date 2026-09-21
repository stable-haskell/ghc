-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)
main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 8# s0 of
    (# s1, plain #) ->
      case newPinnedByteArray# 8# s1 of
        (# s2, pinned #) ->
          case isMutableByteArrayPinned# plain of
            p0 ->
              case isMutableByteArrayPinned# pinned of
                p1 ->
                  case unsafeFreezeByteArray# pinned s2 of
                    (# s3, fr #) ->
                      case isByteArrayPinned# fr of
                        p2 ->
                          let !fp = I# (p0 +# (p1 `uncheckedIShiftL#` 1#)
                                       +# (p2 `uncheckedIShiftL#` 2#))
                           in unIO (print fp) s3
