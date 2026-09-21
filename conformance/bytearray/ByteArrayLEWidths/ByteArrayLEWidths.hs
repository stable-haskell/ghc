-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, UnboxedTuples #-}
-- | BC-3/BC-4: write via width-N accessors; read back via Word8 dumps + typed
-- reads. Word16 at non-zero index; Int32/AsWord32 restored; 64-bit LSB/MSB
-- dumps catch symmetric BE / wrong-width Int/Word/Word64 mutants.
-- Dump slots match r3 fingerprint; new checks fold into the ok bit. Stages
-- pack live state early so JVM join-points stay ≤32 registers/lane.
module ByteArrayLEWidths (entry) where
import GHC.Exts

entry :: Int# -> Int#
entry _ =
  case runRW# (\s0 ->
    case allocWrites s0 of
      (# s1, ba #) -> stageDumps ba s1) of
    (# _, r #) -> r

-- NOINLINE keeps write/read stages as separate closures (≤32 regs/lane).
{-# NOINLINE allocWrites #-}
allocWrites ::
  State# RealWorld ->
  (# State# RealWorld, MutableByteArray# RealWorld #)
allocWrites s0 =
  case newByteArray# 128# s0 of
    (# s1, ba #) ->
      case writeWord16Array# ba 1# (wordToWord16# 0xBEEF##) s1 of
        s2 ->
          case writeInt16Array# ba 4# (intToInt16# -32768#) s2 of
            s3 ->
              case writeFloatArray# ba 4# 1.0# s3 of
                s4 ->
                  case writeDoubleArray# ba 3# 1.0## s4 of
                    s5 ->
                      case writeWord8ArrayAsWord16# ba 5# (wordToWord16# 0xAABB##) s5 of
                        s6 ->
                          case writeWord8ArrayAsWord32# ba 11# (wordToWord32# 0x01020304##) s6 of
                            s7 ->
                              case writeInt32Array# ba 8# (intToInt32# -2147483648#) s7 of
                                s8 ->
                                  case writeWord64Array# ba 6#
                                         (wordToWord64# 0x0102030405060708##) s8 of
                                    s9 ->
                                      case writeInt64Array# ba 7# (intToInt64# -1#) s9 of
                                        s10 ->
                                          case writeIntArray# ba 8# 0x1122334455667788# s10 of
                                            s11 ->
                                              case writeWordArray# ba 9# 0x99AABBCCDDEEFF00## s11 of
                                                s12 ->
                                                  case writeInt8Array# ba 80# (intToInt8# -128#) s12 of
                                                    s13 ->
                                                      (# s13, ba #)

{-# NOINLINE stageDumps #-}
stageDumps ::
  MutableByteArray# RealWorld ->
  State# RealWorld ->
  (# State# RealWorld, Int# #)
stageDumps ba s0 =
  case readWord8Array# ba 2# s0 of
    (# s1, w16lo #) ->
      case readWord8Array# ba 3# s1 of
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
                                                      let !i16i = int16ToInt# i16
                                                          !ok1 = andI# (eqWord8# w16lo (wordToWord8# 0xEF##)) (eqWord8# w16hi (wordToWord8# 0xBE##))
                                                          !ok2 = andI# (eqWord8# i16hi (wordToWord8# 0x80##)) (i16i ==# -32768#)
                                                          !ok3 = andI# (eqWord8# f80 (wordToWord8# 0x80##)) (eqWord8# f3f (wordToWord8# 0x3F##))
                                                          !ok4 = andI# (eqFloat# f 1.0#) (eqWord8# df0 (wordToWord8# 0xF0##))
                                                          !ok5 = andI# (eqWord8# d3f (wordToWord8# 0x3F##)) ((==##) d 1.0##)
                                                          !ok6 = andI# (eqWord8# asLo (wordToWord8# 0xBB##)) (eqWord8# asHi (wordToWord8# 0xAA##))
                                                          !ok7 = eqWord16# as16 (wordToWord16# 0xAABB##)
                                                          !okA = andI# (andI# (andI# ok1 ok2) (andI# ok3 ok4)) (andI# (andI# ok5 ok6) ok7)
                                                          !dumps =
                                                            (word2Int# (word8ToWord# w16lo) `uncheckedIShiftL#` 1#)
                                                            +# (word2Int# (word8ToWord# w16hi) `uncheckedIShiftL#` 9#)
                                                            +# (word2Int# (word8ToWord# i16hi) `uncheckedIShiftL#` 17#)
                                                            +# (word2Int# (word8ToWord# f80) `uncheckedIShiftL#` 25#)
                                                            +# (word2Int# (word8ToWord# f3f) `uncheckedIShiftL#` 33#)
                                                            +# (word2Int# (word8ToWord# df0) `uncheckedIShiftL#` 41#)
                                                            +# (word2Int# (word8ToWord# asLo) `uncheckedIShiftL#` 49#)
                                                       in stage32 ba s13 okA dumps

{-# NOINLINE stage32 #-}
stage32 ::
  MutableByteArray# RealWorld ->
  State# RealWorld ->
  Int# -> Int# ->
  (# State# RealWorld, Int# #)
stage32 ba s0 okA dumps =
  case readWord8Array# ba 11# s0 of
    (# s1, as32_0 #) ->
      case readWord8Array# ba 12# s1 of
        (# s2, as32_1 #) ->
          case readWord8Array# ba 13# s2 of
            (# s3, as32_2 #) ->
              case readWord8Array# ba 14# s3 of
                (# s4, as32_3 #) ->
                  case readWord8ArrayAsWord32# ba 11# s4 of
                    (# s5, as32 #) ->
                      case readWord8Array# ba 32# s5 of
                        (# s6, i32_0 #) ->
                          case readWord8Array# ba 35# s6 of
                            (# s7, i32_3 #) ->
                              case readInt32Array# ba 8# s7 of
                                (# s8, i32 #) ->
                                  let !i32i = int32ToInt# i32
                                      !okAs = andI#
                                        (andI#
                                          (andI# (eqWord8# as32_0 (wordToWord8# 0x04##)) (eqWord8# as32_1 (wordToWord8# 0x03##)))
                                          (andI# (eqWord8# as32_2 (wordToWord8# 0x02##)) (eqWord8# as32_3 (wordToWord8# 0x01##))))
                                        (eqWord32# as32 (wordToWord32# 0x01020304##))
                                      !okI32 = andI#
                                        (andI# (eqWord8# i32_0 (wordToWord8# 0x00##)) (eqWord8# i32_3 (wordToWord8# 0x80##)))
                                        (i32i ==# -2147483648#)
                                      !okB = andI# okA (andI# okAs okI32)
                                   in stage64 ba s8 okB dumps

{-# NOINLINE stage64 #-}
stage64 ::
  MutableByteArray# RealWorld ->
  State# RealWorld ->
  Int# -> Int# ->
  (# State# RealWorld, Int# #)
stage64 ba s0 okB dumps =
  case readWord8Array# ba 48# s0 of
    (# s1, w64lo #) ->
      case readWord8Array# ba 55# s1 of
        (# s2, w64hi #) ->
          case readWord64Array# ba 6# s2 of
            (# s3, w64 #) ->
              case readInt64Array# ba 7# s3 of
                (# s4, i64 #) ->
                  case readWord8Array# ba 64# s4 of
                    (# s5, ivlo #) ->
                      case readWord8Array# ba 71# s5 of
                        (# s6, ivhi #) ->
                          case readIntArray# ba 8# s6 of
                            (# s7, iv #) ->
                              case readWord8Array# ba 72# s7 of
                                (# s8, wvlo #) ->
                                  case readWord8Array# ba 79# s8 of
                                    (# s9, wvhi #) ->
                                      case readWordArray# ba 9# s9 of
                                        (# s10, wv #) ->
                                          case readInt8Array# ba 80# s10 of
                                            (# s11, i8 #) ->
                                              let !i64i = int64ToInt# i64
                                                  !i8i = int8ToInt# i8
                                                  !okW64b = andI# (eqWord8# w64lo (wordToWord8# 0x08##)) (eqWord8# w64hi (wordToWord8# 0x01##))
                                                  !ok8 = andI# (eqWord64# w64 (wordToWord64# 0x0102030405060708##)) (i64i ==# -1#)
                                                  !okIVb = andI# (eqWord8# ivlo (wordToWord8# 0x88##)) (eqWord8# ivhi (wordToWord8# 0x11##))
                                                  !okWVb = andI# (eqWord8# wvlo (wordToWord8# 0x00##)) (eqWord8# wvhi (wordToWord8# 0x99##))
                                                  !ok9 = andI# (iv ==# 0x1122334455667788#) (eqWord# wv 0x99AABBCCDDEEFF00##)
                                                  !ok10 = i8i ==# -128#
                                                  !ok = andI# okB (andI# (andI# (andI# okW64b ok8) (andI# okIVb okWVb)) (andI# ok9 ok10))
                                               in (# s11, ok +# dumps #)
