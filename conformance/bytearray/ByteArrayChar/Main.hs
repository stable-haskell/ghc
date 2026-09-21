-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | BA-1 / BA-3: Char# is 1 byte; WideChar# is 4. Catches Word32-forward mutants.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 8# s0 of
    (# s1, ba #) ->
      case writeCharArray# ba 1# 'A'# s1 of
        s2 ->
          case writeWideCharArray# ba 1# '\x1F600'# s2 of
            s3 ->
              case readWord8Array# ba 0# s3 of
                (# s4, b0 #) ->
                  case readWord8Array# ba 1# s4 of
                    (# s5, b1 #) ->
                      case unsafeFreezeByteArray# ba s5 of
                        (# s6, fr #) ->
                          case indexCharArray# fr 1# of
                            ch ->
                              case indexWord8ArrayAsChar# fr 1# of
                                asCh ->
                                  case indexWideCharArray# fr 1# of
                                    wc ->
                                      let !okChar = andI#
                                            (andI#
                                              (eqWord8# b0 (wordToWord8# 0##))
                                              (eqWord8# b1 (wordToWord8# 65##)))
                                            (andI#
                                              (eqChar# ch 'A'#)
                                              (eqChar# asCh 'A'#))
                                          !okWide = eqChar# wc '\x1F600'#
                                          !fp = I#
                                            (okChar
                                             +# (okWide `uncheckedIShiftL#` 1#)
                                             +# (ord# ch `uncheckedIShiftL#` 2#)
                                             +# (ord# wc `uncheckedIShiftL#` 10#))
                                       in unIO (print fp) s6
