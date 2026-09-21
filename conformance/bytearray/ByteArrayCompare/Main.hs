-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | BA-4 / RO-8: every compared byte is written. Fingerprint encodes
-- signum of less / equal / greater (BA-3: always-0 compare mutant fails).
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

signumI# :: Int# -> Int#
signumI# x =
  case x <# 0# of
    1# -> -1#
    _  ->
      case x ># 0# of
        1# -> 1#
        _  -> 0#

main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 4# s0 of
    (# s1, a #) ->
      case newByteArray# 4# s1 of
        (# s2, b #) ->
          case newByteArray# 4# s2 of
            (# s3, c #) ->
              case setByteArray# a 0# 4# 5# s3 of
                s4 ->
                  case setByteArray# b 0# 4# 5# s4 of
                    s5 ->
                      case setByteArray# c 0# 4# 5# s5 of
                        s6 ->
                          case writeWord8Array# c 2# (wordToWord8# 9##) s6 of
                            s7 ->
                              case unsafeFreezeByteArray# a s7 of
                                (# s8, fa #) ->
                                  case unsafeFreezeByteArray# b s8 of
                                    (# s9, fb #) ->
                                      case unsafeFreezeByteArray# c s9 of
                                        (# s10, fc #) ->
                                          case compareByteArrays# fa 0# fb 0# 4# of
                                            eq ->
                                              case compareByteArrays# fa 0# fc 0# 4# of
                                                less ->
                                                  case compareByteArrays# fc 0# fa 0# 4# of
                                                    greater ->
                                                      let !fp = I#
                                                            (signumI# eq
                                                             +# (signumI# less `uncheckedIShiftL#` 2#)
                                                             +# (signumI# greater `uncheckedIShiftL#` 4#))
                                                       in unIO (print fp) s10
