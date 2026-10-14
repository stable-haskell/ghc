-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr16Positive (offAddr16Positive) where

import GHC.Exts
  ( Int#, Int16#, Word16#, State#
  , indexInt16OffAddr#, indexWord16OffAddr#
  , readInt16OffAddr#, readWord16OffAddr#
  , writeInt16OffAddr#, writeWord16OffAddr#
  , indexWord8OffAddrAsInt16#, indexWord8OffAddrAsWord16#
  , readWord8OffAddrAsInt16#, readWord8OffAddrAsWord16#
  , writeWord8OffAddrAsInt16#, writeWord8OffAddrAsWord16#
  , intToInt16#, int16ToInt#, wordToWord16#, word16ToWord#
  , int2Word#, word2Int#, (+#), newPinnedByteArray#, mutableByteArrayContents#, touch#
  )
import GHC.Types (IO(..), Int(..))

-- Exercises all 12 operations. The ordinary family uses element indices;
-- the Word8As family uses byte offsets, including odd/unaligned offsets.
-- The native and JVM launchers should print -65536, 131070, -65536, 65538.
{-# NOINLINE offAddr16Positive #-}
offAddr16Positive :: IO (Int, Int, Int, Int)
offAddr16Positive = IO $ \s0 ->
  case newPinnedByteArray# 24# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr ->
          case writeInt16OffAddr# addr 0# (intToInt16# (-32768#)) s1 of
            s2 -> case readInt16OffAddr# addr 0# s2 of
              (# s3, signedMin #) ->
                let signedMinI = int16ToInt# signedMin
                    signedMinIx = int16ToInt# (indexInt16OffAddr# addr 0#)
                in case writeWord16OffAddr# addr 1#
                    (wordToWord16# (int2Word# 65535#)) s3 of
                  s4 -> case readWord16OffAddr# addr 1# s4 of
                    (# s5, unsignedMax #) ->
                      let unsignedMaxI = word2Int# (word16ToWord# unsignedMax)
                          unsignedMaxIx = word2Int#
                            (word16ToWord# (indexWord16OffAddr# addr 1#))
                      in case writeWord8OffAddrAsInt16# addr 5#
                          (intToInt16# (-32768#)) s5 of
                        s6 -> case readWord8OffAddrAsInt16# addr 5# s6 of
                          (# s7, byteSignedMin #) ->
                            let byteSignedMinI = int16ToInt# byteSignedMin
                                byteSignedMinIx = int16ToInt#
                                  (indexWord8OffAddrAsInt16# addr 5#)
                            in case writeWord8OffAddrAsWord16# addr 13#
                                (wordToWord16# (int2Word# 32769#)) s7 of
                              s8 -> case readWord8OffAddrAsWord16# addr 13# s8 of
                                (# s9, byteUnsigned #) ->
                                  let byteUnsignedI = word2Int# (word16ToWord# byteUnsigned)
                                      byteUnsignedIx = word2Int# (word16ToWord#
                                        (indexWord8OffAddrAsWord16# addr 13#))
                                  in case touch# arr s9 of
                                    s10 -> (# s10,
                                      ( I# (signedMinI +# signedMinIx)
                                      , I# (unsignedMaxI +# unsignedMaxIx)
                                      , I# (byteSignedMinI +# byteSignedMinIx)
                                      , I# (byteUnsignedI +# byteUnsignedIx)
                                      ) #)
