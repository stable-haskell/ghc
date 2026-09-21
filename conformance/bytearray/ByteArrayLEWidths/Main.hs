-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | BB-2: cross-width Word8 dumps after Word16/Int16/Float/Double/As16/Word64
-- writes; Float/Double/Int64/Int/Word typed reads. Catches no-op / wrong-width /
-- BE / scaled-offset mutants that same-width round-trips miss.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 128# s0 of
    (# s1, ba #) ->
      case writeWord16Array# ba 0# (wordToWord16# 0xBEEF##) s1 of
        s2 ->
          case writeInt16Array# ba 4# (intToInt16# -32768#) s2 of
            s3 ->
              case writeFloatArray# ba 4# 1.0# s3 of
                s4 ->
                  case writeDoubleArray# ba 3# 1.0## s4 of
                    s5 ->
                      case writeWord8ArrayAsWord16# ba 5# (wordToWord16# 0xAABB##) s5 of
                        s6 ->
                          case writeWord64Array# ba 6#
                                 (wordToWord64# 0x0102030405060708##) s6 of
                            s7 ->
                              case writeInt64Array# ba 7# (intToInt64# -1#) s7 of
                                s8 ->
                                  case writeIntArray# ba 8# 0x1122334455667788# s8 of
                                    s9 ->
                                      case writeWordArray# ba 9# 0x99AABBCCDDEEFF00## s9 of
                                        s10 ->
                                          case writeInt8Array# ba 80# (intToInt8# -128#) s10 of
                                            s11 ->
                                              finish ba s11

finish ::
  MutableByteArray# RealWorld ->
  State# RealWorld ->
  (# State# RealWorld, () #)
finish ba s0 =
  case readWord8Array# ba 0# s0 of
    (# s1, w16lo #) ->
      case readWord8Array# ba 1# s1 of
        (# s2, w16hi #) ->
          case readWord8Array# ba 9# s2 of
            (# s3, i16hi #) ->
              case readInt16Array# ba 4# s3 of
                (# s4, i16 #) ->
                  case readWord8Array# ba 18# s4 of
                    (# s5, f80 #) ->
                      case readWord8Array# ba 19# s5 of
                        (# s6, f3f #) ->
                          case readFloatArray# ba 4# s6 of
                            (# s7, f #) ->
                              case readWord8Array# ba 30# s7 of
                                (# s8, df0 #) ->
                                  case readWord8Array# ba 31# s8 of
                                    (# s9, d3f #) ->
                                      case readDoubleArray# ba 3# s9 of
                                        (# s10, d #) ->
                                          case readWord8Array# ba 5# s10 of
                                            (# s11, asLo #) ->
                                              case readWord8Array# ba 6# s11 of
                                                (# s12, asHi #) ->
                                                  case readWord8ArrayAsWord16# ba 5# s12 of
                                                    (# s13, as16 #) ->
                                                      case readWord64Array# ba 6# s13 of
                                                        (# s14, w64 #) ->
                                                          case readInt64Array# ba 7# s14 of
                                                            (# s15, i64 #) ->
                                                              case readIntArray# ba 8# s15 of
                                                                (# s16, iv #) ->
                                                                  case readWordArray# ba 9# s16 of
                                                                    (# s17, wv #) ->
                                                                      case readInt8Array# ba 80# s17 of
                                                                        (# s18, i8 #) ->
                                                                          let !fp = I# (fingerprint w16lo w16hi i16hi i16 f80 f3f f df0 d3f d asLo asHi as16 w64 i64 iv wv i8)
                                                                           in unIO (print fp) s18

fingerprint ::
  Word8# -> Word8# -> Word8# -> Int16# ->
  Word8# -> Word8# -> Float# ->
  Word8# -> Word8# -> Double# ->
  Word8# -> Word8# -> Word16# ->
  Word64# -> Int64# -> Int# -> Word# -> Int8# ->
  Int#
fingerprint w16lo w16hi i16hi i16 f80 f3f f df0 d3f d asLo asHi as16 w64 i64 iv wv i8 =
  let !i16i = int16ToInt# i16
      !i64i = int64ToInt# i64
      !i8i = int8ToInt# i8
      !ok1 = andI# (eqWord8# w16lo (wordToWord8# 0xEF##)) (eqWord8# w16hi (wordToWord8# 0xBE##))
      !ok2 = andI# (eqWord8# i16hi (wordToWord8# 0x80##)) (i16i ==# -32768#)
      !ok3 = andI# (eqWord8# f80 (wordToWord8# 0x80##)) (eqWord8# f3f (wordToWord8# 0x3F##))
      !ok4 = andI# (eqFloat# f 1.0#) (eqWord8# df0 (wordToWord8# 0xF0##))
      !ok5 = andI# (eqWord8# d3f (wordToWord8# 0x3F##)) ((==##) d 1.0##)
      !ok6 = andI# (eqWord8# asLo (wordToWord8# 0xBB##)) (eqWord8# asHi (wordToWord8# 0xAA##))
      !ok7 = eqWord16# as16 (wordToWord16# 0xAABB##)
      !ok8 = andI# (eqWord64# w64 (wordToWord64# 0x0102030405060708##)) (i64i ==# -1#)
      !ok9 = andI# (iv ==# 0x1122334455667788#) (eqWord# wv 0x99AABBCCDDEEFF00##)
      !ok10 = i8i ==# -128#
      !ok = andI# (andI# (andI# (andI# ok1 ok2) (andI# ok3 ok4)) (andI# (andI# ok5 ok6) (andI# ok7 ok8))) (andI# ok9 ok10)
   in ok
      +# (word2Int# (word8ToWord# w16lo) `uncheckedIShiftL#` 1#)
      +# (word2Int# (word8ToWord# w16hi) `uncheckedIShiftL#` 9#)
      +# (word2Int# (word8ToWord# i16hi) `uncheckedIShiftL#` 17#)
      +# (word2Int# (word8ToWord# f80) `uncheckedIShiftL#` 25#)
      +# (word2Int# (word8ToWord# f3f) `uncheckedIShiftL#` 33#)
      +# (word2Int# (word8ToWord# df0) `uncheckedIShiftL#` 41#)
      +# (word2Int# (word8ToWord# asLo) `uncheckedIShiftL#` 49#)
