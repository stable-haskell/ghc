-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr32BytePositive (offAddr32BytePositive) where

import GHC.Exts
  ( Addr#, Char#, Float#, Int#, Int32#, Word#, Word32#
  , chr#, ord#
  , indexWideCharOffAddr#
  , indexWord8OffAddrAsWideChar#, indexWord8OffAddrAsInt32#
  , indexWord8OffAddrAsWord32#, indexWord8OffAddrAsFloat#
  , readWord8OffAddrAsWideChar#, readWord8OffAddrAsInt32#
  , readWord8OffAddrAsWord32#, readWord8OffAddrAsFloat#
  , writeWord8OffAddrAsWideChar#, writeWord8OffAddrAsInt32#
  , writeWord8OffAddrAsWord32#, writeWord8OffAddrAsFloat#
  , intToInt32#, int32ToInt#
  , wordToWord32#, word32ToWord#
  , word2Int#, int2Word#
  , (+#)
  , castFloatToWord32#
  , plusAddr#, mutableByteArrayContents#, newPinnedByteArray#, touch#
  )
import GHC.Types (IO(..), Int(..))

-- All-13 positive OffAddr 32-bit exercise over one 32-byte pinned allocation.
-- Byte-offset group (12): offsets are bytes (no scaling); offset 4 = bytes 4..7.
-- Element group (1): indexWideCharOffAddr# scales x4 (R-32); index 1 = bytes 4..7.
-- Element-vs-byte: byte write at offset 4, then element read at index 1 (alias,
-- both see bytes 4..7); byte offset 1 vs element index 1 are distinct cells.
-- Unaligned: base+1 with byte offset 17 reaches bytes 18..21 (odd address,
-- 4-byte LE access, must succeed per F-E1).
--
-- Returns seven Ints for native/JVM differential (each fits in 64-bit Int):
--   (widechar, int32, word32, floatBits, elemVsByte, unaligned, elem0)
-- where floatBits is the raw Word32 bits of 1.0f (0x3F800000 = 1065353216).
-- Index results are folded in: each position adds its read and index values
-- (they must agree per F-P1; any skew changes the sum and fails differential).
-- Note: pure index lets observe final memory (see P3 precedent); the runnable
-- point-in-time F-P1 proof is OffAddr32ByteCheck (family mode).
{-# NOINLINE offAddr32BytePositive #-}
offAddr32BytePositive :: IO (Int, Int, Int, Int, Int, Int, Int)
offAddr32BytePositive = IO $ \s0 ->
  case newPinnedByteArray# 32# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr ->
          -- WideChar: write U+1F600 at byte offset 0, read back, index back.
          case writeWord8OffAddrAsWideChar# addr 0# (chr# 0x1F600#) s1 of
            s2 -> case readWord8OffAddrAsWideChar# addr 0# s2 of
              (# s3, wc #) ->
                let ixwc = indexWord8OffAddrAsWideChar# addr 0#
                    rwc = ord# wc
                    xwc = ord# ixwc
                -- Int32: write -1 at byte offset 4 (bytes 4..7).
                in case writeWord8OffAddrAsInt32# addr 4# (intToInt32# (-1#)) s3 of
                  s4 -> case readWord8OffAddrAsInt32# addr 4# s4 of
                    (# s5, i32 #) ->
                      let r32 = int32ToInt# i32
                          ixi32 = indexWord8OffAddrAsInt32# addr 4#
                          x32 = int32ToInt# ixi32
                      -- Word32: write 0xFFFFFFFF at byte offset 8.
                      in case writeWord8OffAddrAsWord32# addr 8# (wordToWord32# (int2Word# (-1#))) s5 of
                        s6 -> case readWord8OffAddrAsWord32# addr 8# s6 of
                          (# s7, w32 #) ->
                            let rw32 = word2Int# (word32ToWord# w32)
                                ixw32 = indexWord8OffAddrAsWord32# addr 8#
                                xw32 = word2Int# (word32ToWord# ixw32)
                            -- Float: write 1.0f at byte offset 12.
                            in case writeWord8OffAddrAsFloat# addr 12# 1.0# s7 of
                              s8 -> case readWord8OffAddrAsFloat# addr 12# s8 of
                                (# s9, fl #) ->
                                  let rf = word2Int# (word32ToWord# (castFloatToWord32# fl))
                                      ixf = indexWord8OffAddrAsFloat# addr 12#
                                      xf = word2Int# (word32ToWord# (castFloatToWord32# ixf))
                                  -- Element-vs-byte: overwrite bytes 4..7 via byte
                                  -- offset 4, then read via element index 1 (alias).
                                  in case writeWord8OffAddrAsWord32# addr 4# (wordToWord32# (int2Word# 0x11223344#)) s9 of
                                    s10 ->
                                      let evb = indexWideCharOffAddr# addr 1#
                                          revb = ord# evb
                                          e0 = indexWideCharOffAddr# addr 0#
                                          re0 = ord# e0
                                      -- Unaligned: base+1, byte offset 17 -> bytes 18..21.
                                      in case plusAddr# addr 1# of
                                        base1 ->
                                          case writeWord8OffAddrAsWord32# base1 17# (wordToWord32# (int2Word# 0x0A0B0C0D#)) s10 of
                                            s11 -> case readWord8OffAddrAsWord32# base1 17# s11 of
                                              (# s12, un #) ->
                                                let run = word2Int# (word32ToWord# un)
                                                in case touch# arr s12 of
                                                  s13 -> (# s13,
                                                    ( I# (rwc +# xwc)
                                                    , I# (r32 +# x32)
                                                    , I# (rw32 +# xw32)
                                                    , I# (rf +# xf)
                                                    , I# revb
                                                    , I# run
                                                    , I# re0
                                                    ) #)
