-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | BA-3: LE byte0, As* at offsets 1 then 3, signed Int8/16/32, Float/Double LE.
module Main (main) where
import GHC.Exts
import GHC.IO (IO(..), unIO)

main :: IO ()
main = IO $ \s0 ->
  case newByteArray# 64# s0 of
    (# s1, ba #) ->
      case writeWord8ArrayAsWord32# ba 1# (wordToWord32# 0x01020304##) s1 of
        s2 ->
          case readWord8Array# ba 1# s2 of
            (# s3, le0 #) ->
              case readWord8ArrayAsWord32# ba 1# s3 of
                (# s4, as32 #) ->
                  case writeWord8ArrayAsWord16# ba 3# (wordToWord16# 0xAABB##) s4 of
                    s5 ->
                      case readWord8ArrayAsWord16# ba 3# s5 of
                        (# s6, as16 #) ->
                          case writeInt8Array# ba 8# (intToInt8# -128#) s6 of
                            s7 ->
                              case writeInt16Array# ba 5# (intToInt16# -32768#) s7 of
                                s8 ->
                                  case writeInt32Array# ba 4# (intToInt32# -2147483648#) s8 of
                                    s9 ->
                                      case writeFloatArray# ba 6# 1.0# s9 of
                                        s10 ->
                                          case writeDoubleArray# ba 4# 1.0## s10 of
                                            s11 ->
                                              case readInt8Array# ba 8# s11 of
                                                (# s12, i8 #) ->
                                                  case readInt16Array# ba 5# s12 of
                                                    (# s13, i16 #) ->
                                                      case readInt32Array# ba 4# s13 of
                                                        (# s14, i32 #) ->
                                                          case readWord8Array# ba 24# s14 of
                                                            (# s15, f0 #) ->
                                                              case readWord8Array# ba 32# s15 of
                                                                (# s16, d0 #) ->
                                                                  let !i8i = int8ToInt# i8
                                                                      !i16i = int16ToInt# i16
                                                                      !i32i = int32ToInt# i32
                                                                      !ok =
                                                                        andI#
                                                                          (andI#
                                                                            (andI#
                                                                              (eqWord8# le0 (wordToWord8# 4##))
                                                                              (eqWord32# as32 (wordToWord32# 0x01020304##)))
                                                                            (andI#
                                                                              (eqWord16# as16 (wordToWord16# 0xAABB##))
                                                                              (i8i ==# -128#)))
                                                                          (andI#
                                                                            (andI#
                                                                              (i16i ==# -32768#)
                                                                              (i32i ==# -2147483648#))
                                                                            (andI#
                                                                              (eqWord8# f0 (wordToWord8# 0##))
                                                                              (eqWord8# d0 (wordToWord8# 0##))))
                                                                      !fp = I#
                                                                        (ok
                                                                         +# (word2Int# (word8ToWord# le0) `uncheckedIShiftL#` 1#)
                                                                         +# ((i8i +# 128#) `uncheckedIShiftL#` 8#))
                                                                   in unIO (print fp) s16
