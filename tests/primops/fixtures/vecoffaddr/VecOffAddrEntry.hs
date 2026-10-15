-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Entry-style differential corpus for the six generic OffAddr vector
-- templates (@indexOffAddr#@, @readOffAddr#@, @writeOffAddr#@,
-- @indexOffAddrAs#@, @readOffAddrAs#@, @writeOffAddrAs#@; pinned
-- @primops/vendor/primops.txt.pp@ @VecIndexOffAddrOp@,
-- @VecReadOffAddrOp@, @VecWriteOffAddrOp@, @VecIndexScalarOffAddrOp@,
-- @VecReadScalarOffAddrOp@, @VecWriteScalarOffAddrOp@ over
-- @ALL_VECTOR_TYPES@).
--
-- Status: wired-unproven. The staged RTS seam is
-- @ghcjvm.rts.VecOffAddrOps@ (all six legs, all 30 @VecCarrier.Kind@
-- shapes); emitter/Spec/family/Loader/ABI registration for the 180
-- concrete names is Main-owned and pending. This fixture routes only
-- through the normal febuild path once that registration lands.
--
-- Shape: @Int# -> Int#@ (the @AddrCopyEntry@/@VecByteArrayEntry@
-- pattern). Arms 0-29 cover the 30 vector shapes in
-- @VecCarrier.Kind@ declaration order (the same order
-- @VecOffAddrCheck.everyKind@ iterates):
--
--   0 Int8X16    1 Int8X32    2 Int8X64    3 Int16X8    4 Int16X16
--   5 Int16X32   6 Int32X4    7 Int32X8    8 Int32X16   9 Int64X2
--  10 Int64X4   11 Int64X8   12 Word8X16  13 Word8X32  14 Word8X64
--  15 Word16X8  16 Word16X16 17 Word16X32 18 Word32X4  19 Word32X8
--  20 Word32X16 21 Word64X2  22 Word64X4  23 Word64X8  24 FloatX4
--  25 FloatX8   26 FloatX16  27 DoubleX2  28 DoubleX4  29 DoubleX8
--
-- Every arm allocates two fresh pinned buffers of 3x the vector width
-- (48/96/192 bytes), seeds the source with the shared raw-byte corpus
-- (binary32/64 NaN payloads, infinities, signed zeros), then exercises
-- all six concrete primops: ordinary read at index 1 (full-width
-- scaling), @As@ read at index 1 (scalar-element scaling), ordinary
-- index at index 1, @As@ index at index 1, with each result written
-- back (ordinary writes at index 1 then 2, @As@ writes at index 1
-- then 2) and observed through a position-weighted bytewise checksum.
-- The folded tag @a + 3b + 5c + 7d@ makes F-P1 read/index skew,
-- width-vs-scalar mis-scaling, lane-order, and bit-level float
-- differences value-visible. Ordinary index 2 ends exactly at the
-- buffer end (exact-end span); negative indices, overflow geometry,
-- and refusal paths stay covered at the RTS level by
-- @VecOffAddrCheck@ (a failing @CanFail@ would crash the native
-- oracle, so Haskell arms stay in-bounds).
--
-- Rows are stable: seeded checksums only, no raw addresses, no locale
-- strings.
module VecOffAddrEntry (entry) where

import GHC.Exts

-- Raw byte patterns include binary64/binary32 signaling NaNs, payloads and
-- negative zero. No Java/Haskell floating conversion enters the memory path.
-- (Shared corpus with VecByteArraySupport.sourceByte.)
{-# NOINLINE sourceByte #-}
sourceByte :: Int# -> Int# -> Int#
sourceByte seed i = case remInt# i 64# of
  0# -> 1#
  1# -> 0#
  2# -> 0#
  3# -> 0#
  4# -> 0#
  5# -> 0#
  6# -> 240#
  7# -> 127#
  8# -> 0#
  9# -> 0#
  10# -> 0#
  11# -> 0#
  12# -> 0#
  13# -> 0#
  14# -> 0#
  15# -> 128#
  16# -> 1#
  17# -> 0#
  18# -> 128#
  19# -> 127#
  20# -> 0#
  21# -> 0#
  22# -> 0#
  23# -> 128#
  24# -> 69#
  25# -> 35#
  26# -> 193#
  27# -> 255#
  28# -> 0#
  29# -> 0#
  30# -> 0#
  31# -> 0#
  32# -> 188#
  33# -> 154#
  34# -> 120#
  35# -> 86#
  36# -> 52#
  37# -> 18#
  38# -> 248#
  39# -> 255#
  40# -> 0#
  41# -> 0#
  42# -> 0#
  43# -> 0#
  44# -> 0#
  45# -> 0#
  46# -> 0#
  47# -> 128#
  48# -> 0#
  49# -> 0#
  50# -> 0#
  51# -> 0#
  52# -> 0#
  53# -> 0#
  54# -> 0#
  55# -> 0#
  _ -> andI# (i *# 37# +# seed) 255#

{-# NOINLINE initialize #-}
initialize :: Addr# -> Int# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
initialize addr i n seed state = case i >=# n of
  0# -> case writeWord8OffAddr# addr i (wordToWord8# (int2Word# (sourceByte seed i))) state of
    next -> initialize addr (i +# 1#) n seed next
  _ -> state

{-# NOINLINE zero #-}
zero :: Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
zero addr i n state = case i >=# n of
  0# -> case writeWord8OffAddr# addr i (wordToWord8# (int2Word# 0#)) state of
    next -> zero addr (i +# 1#) n next
  _ -> state

{-# NOINLINE checksum #-}
checksum :: Addr# -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
checksum addr i n total state = case i >=# n of
  0# -> case readWord8OffAddr# addr i state of
    (# next, byte #) -> checksum addr (i +# 1#) n (total +# (i +# 1#) *# word2Int# (word8ToWord# byte)) next
  _ -> (# state, total #)

{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> runInt8X16 (n +# 11#)
  1# -> runInt8X32 (n +# 11#)
  2# -> runInt8X64 (n +# 11#)
  3# -> runInt16X8 (n +# 11#)
  4# -> runInt16X16 (n +# 11#)
  5# -> runInt16X32 (n +# 11#)
  6# -> runInt32X4 (n +# 11#)
  7# -> runInt32X8 (n +# 11#)
  8# -> runInt32X16 (n +# 11#)
  9# -> runInt64X2 (n +# 11#)
  10# -> runInt64X4 (n +# 11#)
  11# -> runInt64X8 (n +# 11#)
  12# -> runWord8X16 (n +# 11#)
  13# -> runWord8X32 (n +# 11#)
  14# -> runWord8X64 (n +# 11#)
  15# -> runWord16X8 (n +# 11#)
  16# -> runWord16X16 (n +# 11#)
  17# -> runWord16X32 (n +# 11#)
  18# -> runWord32X4 (n +# 11#)
  19# -> runWord32X8 (n +# 11#)
  20# -> runWord32X16 (n +# 11#)
  21# -> runWord64X2 (n +# 11#)
  22# -> runWord64X4 (n +# 11#)
  23# -> runWord64X8 (n +# 11#)
  24# -> runFloatX4 (n +# 11#)
  25# -> runFloatX8 (n +# 11#)
  26# -> runFloatX16 (n +# 11#)
  27# -> runDoubleX2 (n +# 11#)
  28# -> runDoubleX4 (n +# 11#)
  29# -> runDoubleX8 (n +# 11#)
  _ -> (0# -# 1#)

-- Arm 0, I8x16: width 16, ordinary idx1 -> [16,32), As idx1 -> [1,17).
{-# NOINLINE runInt8X16 #-}
runInt8X16 :: Int# -> Int#
runInt8X16 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readInt8X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt8X16OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readInt8OffAddrAsInt8X16# src 1# s7 of
                    (# s8, scalar #) -> case writeInt8OffAddrAsInt8X16# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexInt8X16OffAddr# src 1# of
                          indexed -> case writeInt8X16OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexInt8OffAddrAsInt8X16# src 1# of
                                indexedAs -> case writeInt8OffAddrAsInt8X16# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 1, I8x32: width 32, ordinary idx1 -> [32,64), As idx1 -> [1,33).
{-# NOINLINE runInt8X32 #-}
runInt8X32 :: Int# -> Int#
runInt8X32 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readInt8X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt8X32OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readInt8OffAddrAsInt8X32# src 1# s7 of
                    (# s8, scalar #) -> case writeInt8OffAddrAsInt8X32# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexInt8X32OffAddr# src 1# of
                          indexed -> case writeInt8X32OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexInt8OffAddrAsInt8X32# src 1# of
                                indexedAs -> case writeInt8OffAddrAsInt8X32# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 2, I8x64: width 64, ordinary idx1 -> [64,128), As idx1 -> [1,65).
{-# NOINLINE runInt8X64 #-}
runInt8X64 :: Int# -> Int#
runInt8X64 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readInt8X64OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt8X64OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readInt8OffAddrAsInt8X64# src 1# s7 of
                    (# s8, scalar #) -> case writeInt8OffAddrAsInt8X64# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexInt8X64OffAddr# src 1# of
                          indexed -> case writeInt8X64OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexInt8OffAddrAsInt8X64# src 1# of
                                indexedAs -> case writeInt8OffAddrAsInt8X64# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 3, I16x8: width 16, ordinary idx1 -> [16,32), As idx1 -> [2,18).
{-# NOINLINE runInt16X8 #-}
runInt16X8 :: Int# -> Int#
runInt16X8 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readInt16X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt16X8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readInt16OffAddrAsInt16X8# src 1# s7 of
                    (# s8, scalar #) -> case writeInt16OffAddrAsInt16X8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexInt16X8OffAddr# src 1# of
                          indexed -> case writeInt16X8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexInt16OffAddrAsInt16X8# src 1# of
                                indexedAs -> case writeInt16OffAddrAsInt16X8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 4, I16x16: width 32, ordinary idx1 -> [32,64), As idx1 -> [2,34).
{-# NOINLINE runInt16X16 #-}
runInt16X16 :: Int# -> Int#
runInt16X16 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readInt16X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt16X16OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readInt16OffAddrAsInt16X16# src 1# s7 of
                    (# s8, scalar #) -> case writeInt16OffAddrAsInt16X16# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexInt16X16OffAddr# src 1# of
                          indexed -> case writeInt16X16OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexInt16OffAddrAsInt16X16# src 1# of
                                indexedAs -> case writeInt16OffAddrAsInt16X16# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 5, I16x32: width 64, ordinary idx1 -> [64,128), As idx1 -> [2,66).
{-# NOINLINE runInt16X32 #-}
runInt16X32 :: Int# -> Int#
runInt16X32 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readInt16X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt16X32OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readInt16OffAddrAsInt16X32# src 1# s7 of
                    (# s8, scalar #) -> case writeInt16OffAddrAsInt16X32# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexInt16X32OffAddr# src 1# of
                          indexed -> case writeInt16X32OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexInt16OffAddrAsInt16X32# src 1# of
                                indexedAs -> case writeInt16OffAddrAsInt16X32# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 6, I32x4: width 16, ordinary idx1 -> [16,32), As idx1 -> [4,20).
{-# NOINLINE runInt32X4 #-}
runInt32X4 :: Int# -> Int#
runInt32X4 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readInt32X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt32X4OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readInt32OffAddrAsInt32X4# src 1# s7 of
                    (# s8, scalar #) -> case writeInt32OffAddrAsInt32X4# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexInt32X4OffAddr# src 1# of
                          indexed -> case writeInt32X4OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexInt32OffAddrAsInt32X4# src 1# of
                                indexedAs -> case writeInt32OffAddrAsInt32X4# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 7, I32x8: width 32, ordinary idx1 -> [32,64), As idx1 -> [4,36).
{-# NOINLINE runInt32X8 #-}
runInt32X8 :: Int# -> Int#
runInt32X8 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readInt32X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt32X8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readInt32OffAddrAsInt32X8# src 1# s7 of
                    (# s8, scalar #) -> case writeInt32OffAddrAsInt32X8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexInt32X8OffAddr# src 1# of
                          indexed -> case writeInt32X8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexInt32OffAddrAsInt32X8# src 1# of
                                indexedAs -> case writeInt32OffAddrAsInt32X8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 8, I32x16: width 64, ordinary idx1 -> [64,128), As idx1 -> [4,68).
{-# NOINLINE runInt32X16 #-}
runInt32X16 :: Int# -> Int#
runInt32X16 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readInt32X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt32X16OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readInt32OffAddrAsInt32X16# src 1# s7 of
                    (# s8, scalar #) -> case writeInt32OffAddrAsInt32X16# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexInt32X16OffAddr# src 1# of
                          indexed -> case writeInt32X16OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexInt32OffAddrAsInt32X16# src 1# of
                                indexedAs -> case writeInt32OffAddrAsInt32X16# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 9, I64x2: width 16, ordinary idx1 -> [16,32), As idx1 -> [8,24).
{-# NOINLINE runInt64X2 #-}
runInt64X2 :: Int# -> Int#
runInt64X2 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readInt64X2OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt64X2OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readInt64OffAddrAsInt64X2# src 1# s7 of
                    (# s8, scalar #) -> case writeInt64OffAddrAsInt64X2# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexInt64X2OffAddr# src 1# of
                          indexed -> case writeInt64X2OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexInt64OffAddrAsInt64X2# src 1# of
                                indexedAs -> case writeInt64OffAddrAsInt64X2# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 10, I64x4: width 32, ordinary idx1 -> [32,64), As idx1 -> [8,40).
{-# NOINLINE runInt64X4 #-}
runInt64X4 :: Int# -> Int#
runInt64X4 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readInt64X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt64X4OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readInt64OffAddrAsInt64X4# src 1# s7 of
                    (# s8, scalar #) -> case writeInt64OffAddrAsInt64X4# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexInt64X4OffAddr# src 1# of
                          indexed -> case writeInt64X4OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexInt64OffAddrAsInt64X4# src 1# of
                                indexedAs -> case writeInt64OffAddrAsInt64X4# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 11, I64x8: width 64, ordinary idx1 -> [64,128), As idx1 -> [8,72).
{-# NOINLINE runInt64X8 #-}
runInt64X8 :: Int# -> Int#
runInt64X8 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readInt64X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt64X8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readInt64OffAddrAsInt64X8# src 1# s7 of
                    (# s8, scalar #) -> case writeInt64OffAddrAsInt64X8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexInt64X8OffAddr# src 1# of
                          indexed -> case writeInt64X8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexInt64OffAddrAsInt64X8# src 1# of
                                indexedAs -> case writeInt64OffAddrAsInt64X8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 12, W8x16: width 16, ordinary idx1 -> [16,32), As idx1 -> [1,17).
{-# NOINLINE runWord8X16 #-}
runWord8X16 :: Int# -> Int#
runWord8X16 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readWord8X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord8X16OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readWord8OffAddrAsWord8X16# src 1# s7 of
                    (# s8, scalar #) -> case writeWord8OffAddrAsWord8X16# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexWord8X16OffAddr# src 1# of
                          indexed -> case writeWord8X16OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexWord8OffAddrAsWord8X16# src 1# of
                                indexedAs -> case writeWord8OffAddrAsWord8X16# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 13, W8x32: width 32, ordinary idx1 -> [32,64), As idx1 -> [1,33).
{-# NOINLINE runWord8X32 #-}
runWord8X32 :: Int# -> Int#
runWord8X32 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readWord8X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord8X32OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readWord8OffAddrAsWord8X32# src 1# s7 of
                    (# s8, scalar #) -> case writeWord8OffAddrAsWord8X32# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexWord8X32OffAddr# src 1# of
                          indexed -> case writeWord8X32OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexWord8OffAddrAsWord8X32# src 1# of
                                indexedAs -> case writeWord8OffAddrAsWord8X32# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 14, W8x64: width 64, ordinary idx1 -> [64,128), As idx1 -> [1,65).
{-# NOINLINE runWord8X64 #-}
runWord8X64 :: Int# -> Int#
runWord8X64 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readWord8X64OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord8X64OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readWord8OffAddrAsWord8X64# src 1# s7 of
                    (# s8, scalar #) -> case writeWord8OffAddrAsWord8X64# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexWord8X64OffAddr# src 1# of
                          indexed -> case writeWord8X64OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexWord8OffAddrAsWord8X64# src 1# of
                                indexedAs -> case writeWord8OffAddrAsWord8X64# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 15, W16x8: width 16, ordinary idx1 -> [16,32), As idx1 -> [2,18).
{-# NOINLINE runWord16X8 #-}
runWord16X8 :: Int# -> Int#
runWord16X8 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readWord16X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord16X8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readWord16OffAddrAsWord16X8# src 1# s7 of
                    (# s8, scalar #) -> case writeWord16OffAddrAsWord16X8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexWord16X8OffAddr# src 1# of
                          indexed -> case writeWord16X8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexWord16OffAddrAsWord16X8# src 1# of
                                indexedAs -> case writeWord16OffAddrAsWord16X8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 16, W16x16: width 32, ordinary idx1 -> [32,64), As idx1 -> [2,34).
{-# NOINLINE runWord16X16 #-}
runWord16X16 :: Int# -> Int#
runWord16X16 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readWord16X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord16X16OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readWord16OffAddrAsWord16X16# src 1# s7 of
                    (# s8, scalar #) -> case writeWord16OffAddrAsWord16X16# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexWord16X16OffAddr# src 1# of
                          indexed -> case writeWord16X16OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexWord16OffAddrAsWord16X16# src 1# of
                                indexedAs -> case writeWord16OffAddrAsWord16X16# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 17, W16x32: width 64, ordinary idx1 -> [64,128), As idx1 -> [2,66).
{-# NOINLINE runWord16X32 #-}
runWord16X32 :: Int# -> Int#
runWord16X32 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readWord16X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord16X32OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readWord16OffAddrAsWord16X32# src 1# s7 of
                    (# s8, scalar #) -> case writeWord16OffAddrAsWord16X32# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexWord16X32OffAddr# src 1# of
                          indexed -> case writeWord16X32OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexWord16OffAddrAsWord16X32# src 1# of
                                indexedAs -> case writeWord16OffAddrAsWord16X32# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 18, W32x4: width 16, ordinary idx1 -> [16,32), As idx1 -> [4,20).
{-# NOINLINE runWord32X4 #-}
runWord32X4 :: Int# -> Int#
runWord32X4 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readWord32X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord32X4OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readWord32OffAddrAsWord32X4# src 1# s7 of
                    (# s8, scalar #) -> case writeWord32OffAddrAsWord32X4# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexWord32X4OffAddr# src 1# of
                          indexed -> case writeWord32X4OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexWord32OffAddrAsWord32X4# src 1# of
                                indexedAs -> case writeWord32OffAddrAsWord32X4# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 19, W32x8: width 32, ordinary idx1 -> [32,64), As idx1 -> [4,36).
{-# NOINLINE runWord32X8 #-}
runWord32X8 :: Int# -> Int#
runWord32X8 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readWord32X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord32X8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readWord32OffAddrAsWord32X8# src 1# s7 of
                    (# s8, scalar #) -> case writeWord32OffAddrAsWord32X8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexWord32X8OffAddr# src 1# of
                          indexed -> case writeWord32X8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexWord32OffAddrAsWord32X8# src 1# of
                                indexedAs -> case writeWord32OffAddrAsWord32X8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 20, W32x16: width 64, ordinary idx1 -> [64,128), As idx1 -> [4,68).
{-# NOINLINE runWord32X16 #-}
runWord32X16 :: Int# -> Int#
runWord32X16 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readWord32X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord32X16OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readWord32OffAddrAsWord32X16# src 1# s7 of
                    (# s8, scalar #) -> case writeWord32OffAddrAsWord32X16# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexWord32X16OffAddr# src 1# of
                          indexed -> case writeWord32X16OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexWord32OffAddrAsWord32X16# src 1# of
                                indexedAs -> case writeWord32OffAddrAsWord32X16# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 21, W64x2: width 16, ordinary idx1 -> [16,32), As idx1 -> [8,24).
{-# NOINLINE runWord64X2 #-}
runWord64X2 :: Int# -> Int#
runWord64X2 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readWord64X2OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord64X2OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readWord64OffAddrAsWord64X2# src 1# s7 of
                    (# s8, scalar #) -> case writeWord64OffAddrAsWord64X2# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexWord64X2OffAddr# src 1# of
                          indexed -> case writeWord64X2OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexWord64OffAddrAsWord64X2# src 1# of
                                indexedAs -> case writeWord64OffAddrAsWord64X2# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 22, W64x4: width 32, ordinary idx1 -> [32,64), As idx1 -> [8,40).
{-# NOINLINE runWord64X4 #-}
runWord64X4 :: Int# -> Int#
runWord64X4 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readWord64X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord64X4OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readWord64OffAddrAsWord64X4# src 1# s7 of
                    (# s8, scalar #) -> case writeWord64OffAddrAsWord64X4# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexWord64X4OffAddr# src 1# of
                          indexed -> case writeWord64X4OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexWord64OffAddrAsWord64X4# src 1# of
                                indexedAs -> case writeWord64OffAddrAsWord64X4# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 23, W64x8: width 64, ordinary idx1 -> [64,128), As idx1 -> [8,72).
{-# NOINLINE runWord64X8 #-}
runWord64X8 :: Int# -> Int#
runWord64X8 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readWord64X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord64X8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readWord64OffAddrAsWord64X8# src 1# s7 of
                    (# s8, scalar #) -> case writeWord64OffAddrAsWord64X8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexWord64X8OffAddr# src 1# of
                          indexed -> case writeWord64X8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexWord64OffAddrAsWord64X8# src 1# of
                                indexedAs -> case writeWord64OffAddrAsWord64X8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 24, F32x4: width 16, ordinary idx1 -> [16,32), As idx1 -> [4,20).
-- Float lanes transfer as raw bits; the corpus NaN payloads and signed
-- zeros must survive bit-exact, exactly as the seam's canonical order
-- requires (no float/double conversion on either side).
{-# NOINLINE runFloatX4 #-}
runFloatX4 :: Int# -> Int#
runFloatX4 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readFloatX4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeFloatX4OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readFloatOffAddrAsFloatX4# src 1# s7 of
                    (# s8, scalar #) -> case writeFloatOffAddrAsFloatX4# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexFloatX4OffAddr# src 1# of
                          indexed -> case writeFloatX4OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexFloatOffAddrAsFloatX4# src 1# of
                                indexedAs -> case writeFloatOffAddrAsFloatX4# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 25, F32x8: width 32, ordinary idx1 -> [32,64), As idx1 -> [4,36).
{-# NOINLINE runFloatX8 #-}
runFloatX8 :: Int# -> Int#
runFloatX8 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readFloatX8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeFloatX8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readFloatOffAddrAsFloatX8# src 1# s7 of
                    (# s8, scalar #) -> case writeFloatOffAddrAsFloatX8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexFloatX8OffAddr# src 1# of
                          indexed -> case writeFloatX8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexFloatOffAddrAsFloatX8# src 1# of
                                indexedAs -> case writeFloatOffAddrAsFloatX8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 26, F32x16: width 64, ordinary idx1 -> [64,128), As idx1 -> [4,68).
{-# NOINLINE runFloatX16 #-}
runFloatX16 :: Int# -> Int#
runFloatX16 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readFloatX16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeFloatX16OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readFloatOffAddrAsFloatX16# src 1# s7 of
                    (# s8, scalar #) -> case writeFloatOffAddrAsFloatX16# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexFloatX16OffAddr# src 1# of
                          indexed -> case writeFloatX16OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexFloatOffAddrAsFloatX16# src 1# of
                                indexedAs -> case writeFloatOffAddrAsFloatX16# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 27, F64x2: width 16, ordinary idx1 -> [16,32), As idx1 -> [8,24).
{-# NOINLINE runDoubleX2 #-}
runDoubleX2 :: Int# -> Int#
runDoubleX2 seed = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 48# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 48# s3 of
            s4 -> case readDoubleX2OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeDoubleX2OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 48# 0# s6 of
                  (# s7, a #) -> case readDoubleOffAddrAsDoubleX2# src 1# s7 of
                    (# s8, scalar #) -> case writeDoubleOffAddrAsDoubleX2# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 48# 0# s9 of
                        (# s10, b #) -> case indexDoubleX2OffAddr# src 1# of
                          indexed -> case writeDoubleX2OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 48# 0# s11 of
                              (# s12, c #) -> case indexDoubleOffAddrAsDoubleX2# src 1# of
                                indexedAs -> case writeDoubleOffAddrAsDoubleX2# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 48# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 28, F64x4: width 32, ordinary idx1 -> [32,64), As idx1 -> [8,40).
{-# NOINLINE runDoubleX4 #-}
runDoubleX4 :: Int# -> Int#
runDoubleX4 seed = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 96# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 96# s3 of
            s4 -> case readDoubleX4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeDoubleX4OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 96# 0# s6 of
                  (# s7, a #) -> case readDoubleOffAddrAsDoubleX4# src 1# s7 of
                    (# s8, scalar #) -> case writeDoubleOffAddrAsDoubleX4# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 96# 0# s9 of
                        (# s10, b #) -> case indexDoubleX4OffAddr# src 1# of
                          indexed -> case writeDoubleX4OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 96# 0# s11 of
                              (# s12, c #) -> case indexDoubleOffAddrAsDoubleX4# src 1# of
                                indexedAs -> case writeDoubleOffAddrAsDoubleX4# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 96# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

-- Arm 29, F64x8: width 64, ordinary idx1 -> [64,128), As idx1 -> [8,72).
{-# NOINLINE runDoubleX8 #-}
runDoubleX8 :: Int# -> Int#
runDoubleX8 seed = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 192# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 192# s3 of
            s4 -> case readDoubleX8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeDoubleX8OffAddr# dst 1# ordinary s5 of
                s6 -> case checksum dst 0# 192# 0# s6 of
                  (# s7, a #) -> case readDoubleOffAddrAsDoubleX8# src 1# s7 of
                    (# s8, scalar #) -> case writeDoubleOffAddrAsDoubleX8# dst 1# scalar s8 of
                      s9 -> case checksum dst 0# 192# 0# s9 of
                        (# s10, b #) -> case indexDoubleX8OffAddr# src 1# of
                          indexed -> case writeDoubleX8OffAddr# dst 2# indexed s10 of
                            s11 -> case checksum dst 0# 192# 0# s11 of
                              (# s12, c #) -> case indexDoubleOffAddrAsDoubleX8# src 1# of
                                indexedAs -> case writeDoubleOffAddrAsDoubleX8# dst 2# indexedAs s12 of
                                  s13 -> case checksum dst 0# 192# 0# s13 of
                                    (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#
