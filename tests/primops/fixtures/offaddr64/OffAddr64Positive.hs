-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module OffAddr64Positive (offAddr64Positive) where

import GHC.Exts
  ( Addr#, Double#, Int#, Int64#, Word#, Word64#
  , indexIntOffAddr#, indexWordOffAddr#
  , indexInt64OffAddr#, indexWord64OffAddr#, indexDoubleOffAddr#
  , readIntOffAddr#, readWordOffAddr#
  , readInt64OffAddr#, readWord64OffAddr#, readDoubleOffAddr#
  , writeIntOffAddr#, writeWordOffAddr#
  , writeInt64OffAddr#, writeWord64OffAddr#, writeDoubleOffAddr#
  , indexWord8OffAddrAsInt#, indexWord8OffAddrAsWord#
  , indexWord8OffAddrAsInt64#, indexWord8OffAddrAsWord64#
  , indexWord8OffAddrAsDouble#
  , readWord8OffAddrAsInt#, readWord8OffAddrAsWord#
  , readWord8OffAddrAsInt64#, readWord8OffAddrAsWord64#
  , readWord8OffAddrAsDouble#
  , writeWord8OffAddrAsInt#, writeWord8OffAddrAsWord#
  , writeWord8OffAddrAsInt64#, writeWord8OffAddrAsWord64#
  , writeWord8OffAddrAsDouble#
  , intToInt64#, int64ToInt#, wordToWord64#, word64ToWord#
  , word2Int#, int2Word#
  , castDoubleToWord64#, castWord64ToDouble#
  , (+#)
  , plusAddr#, mutableByteArrayContents#, newPinnedByteArray#, touch#
  )
import GHC.Types (IO(..), Int(..))

-- All-30 positive 64-bit OffAddr exercise over one 64-byte pinned
-- allocation (10 reads + 10 writes + 10 indexes). Int/Word are 64-bit on
-- this profile, so all five lanes share 8-byte cells. Element indices
-- scale x8 (index 1 = bytes 8..15); Word8As offsets are raw bytes
-- (offset 1 = bytes 1..8, unaligned-tolerant). Doubles round-trip
-- bit-exact (1.0, -0.0, NaN); Int vs Word readings of shared patterns
-- differ only in downstream interpretation (the Check asserts the
-- unsigned readings; here both lanes fold identical bits into the sums).
--
-- Returns twelve Ints for native/JVM differential:
--   (eInt, eWord, eI64, eW64, eDbl,
--    aInt, aWord, aI64, aW64, aDbl, evb, una)
-- Index results are folded in: each lane adds its read and index values
-- (they must agree per F-P1; any skew changes the sum and fails
-- differential). Later phases freely overwrite earlier cells because
-- every result is captured before the next write.
{-# NOINLINE offAddr64Positive #-}
offAddr64Positive :: IO (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int)
offAddr64Positive = IO $ \s0 ->
  case newPinnedByteArray# 64# s0 of
    (# s1, arr #) ->
      case mutableByteArrayContents# arr of
        addr ->
          -- Element phase: indices 0..4 (bytes 0..39).
          case writeIntOffAddr# addr 0# (-1#) s1 of
            s2 -> case readIntOffAddr# addr 0# s2 of
              (# s3, ri #) ->
                let xi = indexIntOffAddr# addr 0#
                    o1 = ri +# xi
                in case writeWordOffAddr# addr 1# (int2Word# (-1#)) s3 of
                  s4 -> case readWordOffAddr# addr 1# s4 of
                    (# s5, rw #) ->
                      let xw = indexWordOffAddr# addr 1#
                          o2 = word2Int# rw +# word2Int# xw
                      in case writeInt64OffAddr# addr 2# (intToInt64# 0x123456789ABCDEF0#) s5 of
                        s6 -> case readInt64OffAddr# addr 2# s6 of
                          (# s7, r64 #) ->
                            let x64 = indexInt64OffAddr# addr 2#
                                o3 = int64ToInt# r64 +# int64ToInt# x64
                            in case writeWord64OffAddr# addr 3# (wordToWord64# 0xFEDCBA9876543210##) s7 of
                              s8 -> case readWord64OffAddr# addr 3# s8 of
                                (# s9, rw64 #) ->
                                  let xw64 = indexWord64OffAddr# addr 3#
                                      o4 = word2Int# (word64ToWord# rw64)
                                         +# word2Int# (word64ToWord# xw64)
                                  in case writeDoubleOffAddr# addr 4# 1.0## s9 of
                                    s10 -> case readDoubleOffAddr# addr 4# s10 of
                                      (# s11, rd #) ->
                                        let xd = indexDoubleOffAddr# addr 4#
                                            o5 = word2Int# (word64ToWord# (castDoubleToWord64# rd))
                                               +# word2Int# (word64ToWord# (castDoubleToWord64# xd))
                                        -- Word8As phase: byte offsets (raw, unaligned-tolerant).
                                        in case writeWord8OffAddrAsInt# addr 8# (-1234567890123456789#) s11 of
                                          s12 -> case readWord8OffAddrAsInt# addr 8# s12 of
                                            (# s13, rai #) ->
                                              let xai = indexWord8OffAddrAsInt# addr 8#
                                                  o6 = rai +# xai
                                              in case writeWord8OffAddrAsWord# addr 16# 0xAAAAAAAAAAAAAAAA## s13 of
                                                s14 -> case readWord8OffAddrAsWord# addr 16# s14 of
                                                  (# s15, raw #) ->
                                                    let xaw = indexWord8OffAddrAsWord# addr 16#
                                                        o7 = word2Int# raw +# word2Int# xaw
                                                    in case writeWord8OffAddrAsInt64# addr 24# (intToInt64# 0x0A0B0C0D0E0F1011#) s15 of
                                                      s16 -> case readWord8OffAddrAsInt64# addr 24# s16 of
                                                        (# s17, ra64 #) ->
                                                          let xa64 = indexWord8OffAddrAsInt64# addr 24#
                                                              o8 = int64ToInt# ra64 +# int64ToInt# xa64
                                                          in case writeWord8OffAddrAsWord64# addr 32# (wordToWord64# 0x0102030405060708##) s17 of
                                                            s18 -> case readWord8OffAddrAsWord64# addr 32# s18 of
                                                              (# s19, raw64 #) ->
                                                                let xaw64 = indexWord8OffAddrAsWord64# addr 32#
                                                                    o9 = word2Int# (word64ToWord# raw64)
                                                                       +# word2Int# (word64ToWord# xaw64)
                                                                -- AsDouble: -0.0 at 40, NaN bits at 56.
                                                                in case writeWord8OffAddrAsDouble# addr 40# (-0.0##) s19 of
                                                                  s20 -> case readWord8OffAddrAsDouble# addr 40# s20 of
                                                                    (# s21, rad #) ->
                                                                      let xad = indexWord8OffAddrAsDouble# addr 40#
                                                                          nan = castWord64ToDouble# (wordToWord64# 0x7FF8000000000000##)
                                                                      in case writeWord8OffAddrAsDouble# addr 56# nan s21 of
                                                                        s22 -> case readWord8OffAddrAsDouble# addr 56# s22 of
                                                                          (# s23, rn #) ->
                                                                            let xn = indexWord8OffAddrAsDouble# addr 56#
                                                                                o10 = word2Int# (word64ToWord# (castDoubleToWord64# rad))
                                                                                   +# word2Int# (word64ToWord# (castDoubleToWord64# xad))
                                                                                   +# word2Int# (word64ToWord# (castDoubleToWord64# rn))
                                                                                   +# word2Int# (word64ToWord# (castDoubleToWord64# xn))
                                                                            -- Alias: element index 6 (bytes 48..55)
                                                                            -- is Word8As offset 48.
                                                                            in case writeInt64OffAddr# addr 6# (intToInt64# 0x1122334455667788#) s23 of
                                                                              s24 -> case readWord8OffAddrAsInt64# addr 48# s24 of
                                                                                (# s25, ral #) ->
                                                                                  let xal = indexWord8OffAddrAsInt64# addr 48#
                                                                                      pal = int64ToInt# ral +# int64ToInt# xal
                                                                                  -- Element-vs-byte: element index 1
                                                                                  -- (bytes 8..15) vs Word8As offset 1
                                                                                  -- (bytes 1..8); they share only byte 8.
                                                                                  in case writeInt64OffAddr# addr 1# (intToInt64# 0x0102030405060708#) s25 of
                                                                                    s26 -> case writeWord8OffAddrAsWord64# addr 1# (wordToWord64# 0x1112131415161718##) s26 of
                                                                                      s27 -> case readWord8OffAddrAsWord64# addr 1# s27 of
                                                                                        (# s28, revb #) ->
                                                                                          case readInt64OffAddr# addr 1# s28 of
                                                                                            (# s29, revb2 #) ->
                                                                                              -- Full values: revb must be B; revb2 must
                                                                                              -- be A with byte 8 replaced by
                                                                                              -- 0x11 (B's high byte: byte 8 is
                                                                                              -- the last byte of B's 1..8
                                                                                              -- window, the only shared byte).
                                                                                              let o11 = pal +# word2Int# (word64ToWord# revb) +# int64ToInt# revb2
                                                                                              -- Unaligned: base+1 element
                                                                                              -- index 1 -> byte 9; plus an
                                                                                              -- odd Word8As offset 3.
                                                                                              in case plusAddr# addr 1# of
                                                                                                base1 ->
                                                                                                  case writeWord8OffAddrAsWord64# addr 3# (wordToWord64# 0x2122232425262728##) s29 of
                                                                                                    s30 -> case readWord8OffAddrAsWord64# addr 3# s30 of
                                                                                                      (# s31, ruas #) ->
                                                                                                        case writeWordOffAddr# base1 1# 0x0A0B0C0D0E0F1011## s31 of
                                                                                                          s32 -> case readWordOffAddr# base1 1# s32 of
                                                                                                            (# s33, run #) ->
                                                                                                              let o12 = word2Int# (word64ToWord# ruas) +# word2Int# run
                                                                                                              in case touch# arr s33 of
                                                                                                                s34 -> (# s34,
                                                                                                                  ( I# o1, I# o2, I# o3
                                                                                                                  , I# o4, I# o5, I# o6
                                                                                                                  , I# o7, I# o8, I# o9
                                                                                                                  , I# o10, I# o11, I# o12
                                                                                                                  ) #)
