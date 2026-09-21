-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | BA-3: setByteArray# readback + same-array overlap copy both directions.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

pack5 :: Word8# -> Word8# -> Word8# -> Word8# -> Word8# -> Int#
pack5 a b c d e =
  word2Int# (word8ToWord# a)
  +# (word2Int# (word8ToWord# b) `uncheckedIShiftL#` 4#)
  +# (word2Int# (word8ToWord# c) `uncheckedIShiftL#` 8#)
  +# (word2Int# (word8ToWord# d) `uncheckedIShiftL#` 12#)
  +# (word2Int# (word8ToWord# e) `uncheckedIShiftL#` 16#)

main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 8# s0 of
    (# s1, setBa #) ->
      case setByteArray# setBa 0# 8# 0# s1 of
        s2 ->
          case setByteArray# setBa 1# 3# 7# s2 of
            s3 ->
              case readWord8Array# setBa 0# s3 of
                (# s4, s0b #) ->
                  case readWord8Array# setBa 1# s4 of
                    (# s5, s1b #) ->
                      case readWord8Array# setBa 3# s5 of
                        (# s6, s3b #) ->
                          case readWord8Array# setBa 4# s6 of
                            (# s7, s4b #) ->
                              -- Overlap forward: [0,1,2,3,4] --copy 0→1 n=4→ [0,0,1,2,3]
                              case newByteArray# 5# s7 of
                                (# s8, fwd #) ->
                                  case writeWord8Array# fwd 0# (wordToWord8# 0##) s8 of
                                    s9 ->
                                      case writeWord8Array# fwd 1# (wordToWord8# 1##) s9 of
                                        s10 ->
                                          case writeWord8Array# fwd 2# (wordToWord8# 2##) s10 of
                                            s11 ->
                                              case writeWord8Array# fwd 3# (wordToWord8# 3##) s11 of
                                                s12 ->
                                                  case writeWord8Array# fwd 4# (wordToWord8# 4##) s12 of
                                                    s13 ->
                                                      case copyMutableByteArray# fwd 0# fwd 1# 4# s13 of
                                                        s14 ->
                                                          case readWord8Array# fwd 0# s14 of
                                                            (# s15, f0 #) ->
                                                              case readWord8Array# fwd 1# s15 of
                                                                (# s16, f1 #) ->
                                                                  case readWord8Array# fwd 2# s16 of
                                                                    (# s17, f2 #) ->
                                                                      case readWord8Array# fwd 3# s17 of
                                                                        (# s18, f3 #) ->
                                                                          case readWord8Array# fwd 4# s18 of
                                                                            (# s19, f4 #) ->
                                                                              -- Overlap reverse: [0,1,2,3,4] --copy 1→0 n=4→ [1,2,3,4,4]
                                                                              case newByteArray# 5# s19 of
                                                                                (# s20, rev #) ->
                                                                                  case writeWord8Array# rev 0# (wordToWord8# 0##) s20 of
                                                                                    s21 ->
                                                                                      case writeWord8Array# rev 1# (wordToWord8# 1##) s21 of
                                                                                        s22 ->
                                                                                          case writeWord8Array# rev 2# (wordToWord8# 2##) s22 of
                                                                                            s23 ->
                                                                                              case writeWord8Array# rev 3# (wordToWord8# 3##) s23 of
                                                                                                s24 ->
                                                                                                  case writeWord8Array# rev 4# (wordToWord8# 4##) s24 of
                                                                                                    s25 ->
                                                                                                      case copyMutableByteArray# rev 1# rev 0# 4# s25 of
                                                                                                        s26 ->
                                                                                                          case readWord8Array# rev 0# s26 of
                                                                                                            (# s27, r0 #) ->
                                                                                                              case readWord8Array# rev 1# s27 of
                                                                                                                (# s28, r1 #) ->
                                                                                                                  case readWord8Array# rev 2# s28 of
                                                                                                                    (# s29, r2 #) ->
                                                                                                                      case readWord8Array# rev 3# s29 of
                                                                                                                        (# s30, r3 #) ->
                                                                                                                          case readWord8Array# rev 4# s30 of
                                                                                                                            (# s31, r4 #) ->
                                                                                                                              let !setOk =
                                                                                                                                    andI#
                                                                                                                                      (andI#
                                                                                                                                        (eqWord8# s0b (wordToWord8# 0##))
                                                                                                                                        (eqWord8# s1b (wordToWord8# 7##)))
                                                                                                                                      (andI#
                                                                                                                                        (eqWord8# s3b (wordToWord8# 7##))
                                                                                                                                        (eqWord8# s4b (wordToWord8# 0##)))
                                                                                                                                  !fwdFp = pack5 f0 f1 f2 f3 f4
                                                                                                                                  !revFp = pack5 r0 r1 r2 r3 r4
                                                                                                                                  !fp = I#
                                                                                                                                    (setOk
                                                                                                                                     +# (fwdFp `uncheckedIShiftL#` 1#)
                                                                                                                                     +# (revFp `uncheckedIShiftL#` 17#))
                                                                                                                               in unIO (print fp) s31
