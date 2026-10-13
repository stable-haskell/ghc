-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddrPositive (offAddrPositive) where

import GHC.Exts
  ( Addr#, Char#, Float#, Int#, Int8#, Int32#, Word#, Word32#, Word8#
  , chr#, ord#
  , indexInt8OffAddr#, indexWord8OffAddr#, indexWord8OffAddrAsChar#
  , indexInt32OffAddr#, indexWord32OffAddr#, indexFloatOffAddr#
  , readInt8OffAddr#, readCharOffAddr#, readWord8OffAddrAsChar#
  , readInt32OffAddr#, readWord32OffAddr#, readFloatOffAddr#
  , writeInt8OffAddr#, writeCharOffAddr#, writeWord8OffAddrAsChar#
  , writeInt32OffAddr#, writeWord32OffAddr#, writeFloatOffAddr#
  , intToInt8#, int8ToInt#, intToInt32#, int32ToInt#
  , wordToWord8#, word8ToWord#, wordToWord32#, word32ToWord#
  , word2Int#, int2Word#
  , (+#)
  , castFloatToWord32#, castWord32ToFloat#
  , plusAddr#, mutableByteArrayContents#, newPinnedByteArray#, touch#
  )
import GHC.Types (IO(..), Int(..))

-- All-18 positive OffAddr exercise over one 32-byte pinned allocation.
-- Element-vs-byte: 8-bit offsets are bytes (offset 4 = byte 4); 32-bit
-- indices scale x4 (index 1 = byte 4). Unaligned: base+1 with index 1
-- reaches byte 5 (LE 4-byte access, must succeed per F-E1).
--
-- Returns eight Ints for native/JVM differential (each fits in Int):
--   (int8, char, word8aschar, int32, word32, floatBits, elementVsByte, unaligned)
-- where floatBits is the raw Word32 bits of 1.0f (0x3F800000 = 1065353216).
-- Index results are folded in: each position adds its read and index values
-- (they must agree per F-P1; any skew changes the sum and fails differential).
{-# NOINLINE offAddrPositive #-}
offAddrPositive :: IO (Int, Int, Int, Int, Int, Int, Int, Int)
offAddrPositive = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr ->
          -- 8-bit: write -1, read back, index back.
          case writeInt8OffAddr# addr 0# (intToInt8# (-1#)) s1 of
            s2 -> case readInt8OffAddr# addr 0# s2 of
              (# s3, i8 #) ->
                let ix8 = indexInt8OffAddr# addr 0#
                    r8 = int8ToInt# i8
                    x8 = int8ToInt# ix8
                -- Char: write 'A' (65), read back.
                in case writeCharOffAddr# addr 1# ('A'#) s3 of
                  s4 -> case readCharOffAddr# addr 1# s4 of
                    (# s5, ch #) ->
                      let rc = ord# ch
                      -- Word8AsChar: write 'B' (66) via byte-offset alias.
                      in case writeWord8OffAddrAsChar# addr 2# ('B'#) s5 of
                        s6 -> case readWord8OffAddrAsChar# addr 2# s6 of
                          (# s7, w8c #) ->
                            let rw8c = ord# w8c
                                ixw8c = indexWord8OffAddrAsChar# addr 2#
                                xw8c = ord# ixw8c
                                ixw8 = indexWord8OffAddr# addr 2#
                                xw8 = word2Int# (word8ToWord# ixw8)
                            -- Int32: write -1 at index 0 (bytes 0..3).
                            in case writeInt32OffAddr# addr 0# (intToInt32# (-1#)) s7 of
                              s8 -> case readInt32OffAddr# addr 0# s8 of
                                (# s9, i32 #) ->
                                  let r32 = int32ToInt# i32
                                      ix32 = indexInt32OffAddr# addr 0#
                                      x32 = int32ToInt# ix32
                                  -- Word32: write 0xFFFFFFFF at index 1 (bytes 4..7).
                                  in case writeWord32OffAddr# addr 1# (wordToWord32# (int2Word# (-1#))) s9 of
                                    s10 -> case readWord32OffAddr# addr 1# s10 of
                                      (# s11, w32 #) ->
                                        let rw32 = word2Int# (word32ToWord# w32)
                                            ixw32 = indexWord32OffAddr# addr 1#
                                            xw32 = word2Int# (word32ToWord# ixw32)
                                        -- Float: write 1.0f at index 2 (bytes 8..11).
                                        in case writeFloatOffAddr# addr 2# 1.0# s11 of
                                          s12 -> case readFloatOffAddr# addr 2# s12 of
                                            (# s13, fl #) ->
                                              let rf = word2Int# (word32ToWord# (castFloatToWord32# fl))
                                                  ixf = indexFloatOffAddr# addr 2#
                                                  xf = word2Int# (word32ToWord# (castFloatToWord32# ixf))
                                              -- Element-vs-byte: 8-bit at offset 4 vs 32-bit at index 1.
                                              -- Overwrite byte 4 via 8-bit, then via 32-bit index 1 (byte 4).
                                              in case writeInt8OffAddr# addr 4# (intToInt8# 0x44#) s13 of
                                                s14 -> case writeInt32OffAddr# addr 1# (intToInt32# 0x11223344#) s14 of
                                                  s15 -> case readInt8OffAddr# addr 4# s15 of
                                                    (# s16, evb #) ->
                                                      let revb = int8ToInt# evb
                                                      -- Unaligned: base+1, index 1 -> byte 5.
                                                      in case plusAddr# addr 1# of
                                                        base1 ->
                                                          case writeWord32OffAddr# base1 1# (wordToWord32# (int2Word# 0x0A0B0C0D#)) s16 of
                                                            s17 -> case readWord32OffAddr# base1 1# s17 of
                                                              (# s18, un #) ->
                                                                let run = word2Int# (word32ToWord# un)
                                                                in case touch# arr s18 of
                                                                  s19 -> (# s19,
                                                                    ( I# (r8 +# x8)
                                                                    , I# rc
                                                                    , I# (rw8c +# xw8c +# xw8)
                                                                    , I# (r32 +# x32)
                                                                    , I# (rw32 +# xw32)
                                                                    , I# (rf +# xf)
                                                                    , I# revb
                                                                    , I# run
                                                                    ) #)
