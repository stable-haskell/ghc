-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
module ByteArrayResizeShrink (entry) where
import GHC.Exts
entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case newByteArray# 4# s0 of
      (# s1, ba0 #) ->
        case writeWord8Array# ba0 0# (wordToWord8# 42##) s1 of
          s2 ->
            case resizeMutableByteArray# ba0 8# s2 of
              (# s3, ba1 #) ->
                case writeWord8Array# ba1 7# (wordToWord8# 99##) s3 of
                  s4 ->
                    case shrinkMutableByteArray# ba1 2# s4 of
                      s5 ->
                        case getSizeofMutableByteArray# ba1 s5 of
                          (# s6, n #) ->
                            case readWord8Array# ba1 0# s6 of
                              (# s7, v #) ->
                                case unsafeFreezeByteArray# ba1 s7 of
                                  (# s8, fr #) ->
                                    let !sz = sizeofByteArray# fr
                                     in (# s8, n +# (sz `uncheckedIShiftL#` 8#)
                                              +# (word2Int# (word8ToWord# v) `uncheckedIShiftL#` 16#) #)) of
    (# _, r #) -> r
