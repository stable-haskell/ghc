-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module VecByteArrayWord where
import GHC.Exts
import VecByteArraySupport

{-# NOINLINE indexWord8X16 #-}
indexWord8X16 :: ByteArray# -> Int# -> Word8X16#
indexWord8X16 array i = indexWord8X16Array# array i

{-# NOINLINE readWord8X16 #-}
readWord8X16 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word8X16# #)
readWord8X16 array i state = readWord8X16Array# array i state

{-# NOINLINE writeWord8X16 #-}
writeWord8X16 :: MutableByteArray# RealWorld -> Int# -> Word8X16# -> State# RealWorld -> State# RealWorld
writeWord8X16 array i value state = writeWord8X16Array# array i value state

{-# NOINLINE indexWord8X16As #-}
indexWord8X16As :: ByteArray# -> Int# -> Word8X16#
indexWord8X16As array i = indexWord8ArrayAsWord8X16# array i

{-# NOINLINE readWord8X16As #-}
readWord8X16As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word8X16# #)
readWord8X16As array i state = readWord8ArrayAsWord8X16# array i state

{-# NOINLINE writeWord8X16As #-}
writeWord8X16As :: MutableByteArray# RealWorld -> Int# -> Word8X16# -> State# RealWorld -> State# RealWorld
writeWord8X16As array i value state = writeWord8ArrayAsWord8X16# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord8X16 #-}
runWord8X16 :: Int# -> Int#
runWord8X16 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readWord8X16 src 1# s4 of
          (# s5, ordinary #) -> case writeWord8X16 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readWord8X16As src 1# s7 of
                (# s8, scalar #) -> case writeWord8X16As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord8X16 frozen 1# of
                        indexed -> case writeWord8X16 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexWord8X16As frozen 1# of
                              indexedAs -> case writeWord8X16As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord16X8 #-}
indexWord16X8 :: ByteArray# -> Int# -> Word16X8#
indexWord16X8 array i = indexWord16X8Array# array i

{-# NOINLINE readWord16X8 #-}
readWord16X8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word16X8# #)
readWord16X8 array i state = readWord16X8Array# array i state

{-# NOINLINE writeWord16X8 #-}
writeWord16X8 :: MutableByteArray# RealWorld -> Int# -> Word16X8# -> State# RealWorld -> State# RealWorld
writeWord16X8 array i value state = writeWord16X8Array# array i value state

{-# NOINLINE indexWord16X8As #-}
indexWord16X8As :: ByteArray# -> Int# -> Word16X8#
indexWord16X8As array i = indexWord16ArrayAsWord16X8# array i

{-# NOINLINE readWord16X8As #-}
readWord16X8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word16X8# #)
readWord16X8As array i state = readWord16ArrayAsWord16X8# array i state

{-# NOINLINE writeWord16X8As #-}
writeWord16X8As :: MutableByteArray# RealWorld -> Int# -> Word16X8# -> State# RealWorld -> State# RealWorld
writeWord16X8As array i value state = writeWord16ArrayAsWord16X8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord16X8 #-}
runWord16X8 :: Int# -> Int#
runWord16X8 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readWord16X8 src 1# s4 of
          (# s5, ordinary #) -> case writeWord16X8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readWord16X8As src 1# s7 of
                (# s8, scalar #) -> case writeWord16X8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord16X8 frozen 1# of
                        indexed -> case writeWord16X8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexWord16X8As frozen 1# of
                              indexedAs -> case writeWord16X8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord32X4 #-}
indexWord32X4 :: ByteArray# -> Int# -> Word32X4#
indexWord32X4 array i = indexWord32X4Array# array i

{-# NOINLINE readWord32X4 #-}
readWord32X4 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word32X4# #)
readWord32X4 array i state = readWord32X4Array# array i state

{-# NOINLINE writeWord32X4 #-}
writeWord32X4 :: MutableByteArray# RealWorld -> Int# -> Word32X4# -> State# RealWorld -> State# RealWorld
writeWord32X4 array i value state = writeWord32X4Array# array i value state

{-# NOINLINE indexWord32X4As #-}
indexWord32X4As :: ByteArray# -> Int# -> Word32X4#
indexWord32X4As array i = indexWord32ArrayAsWord32X4# array i

{-# NOINLINE readWord32X4As #-}
readWord32X4As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word32X4# #)
readWord32X4As array i state = readWord32ArrayAsWord32X4# array i state

{-# NOINLINE writeWord32X4As #-}
writeWord32X4As :: MutableByteArray# RealWorld -> Int# -> Word32X4# -> State# RealWorld -> State# RealWorld
writeWord32X4As array i value state = writeWord32ArrayAsWord32X4# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord32X4 #-}
runWord32X4 :: Int# -> Int#
runWord32X4 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readWord32X4 src 1# s4 of
          (# s5, ordinary #) -> case writeWord32X4 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readWord32X4As src 1# s7 of
                (# s8, scalar #) -> case writeWord32X4As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord32X4 frozen 1# of
                        indexed -> case writeWord32X4 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexWord32X4As frozen 1# of
                              indexedAs -> case writeWord32X4As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord64X2 #-}
indexWord64X2 :: ByteArray# -> Int# -> Word64X2#
indexWord64X2 array i = indexWord64X2Array# array i

{-# NOINLINE readWord64X2 #-}
readWord64X2 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word64X2# #)
readWord64X2 array i state = readWord64X2Array# array i state

{-# NOINLINE writeWord64X2 #-}
writeWord64X2 :: MutableByteArray# RealWorld -> Int# -> Word64X2# -> State# RealWorld -> State# RealWorld
writeWord64X2 array i value state = writeWord64X2Array# array i value state

{-# NOINLINE indexWord64X2As #-}
indexWord64X2As :: ByteArray# -> Int# -> Word64X2#
indexWord64X2As array i = indexWord64ArrayAsWord64X2# array i

{-# NOINLINE readWord64X2As #-}
readWord64X2As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word64X2# #)
readWord64X2As array i state = readWord64ArrayAsWord64X2# array i state

{-# NOINLINE writeWord64X2As #-}
writeWord64X2As :: MutableByteArray# RealWorld -> Int# -> Word64X2# -> State# RealWorld -> State# RealWorld
writeWord64X2As array i value state = writeWord64ArrayAsWord64X2# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord64X2 #-}
runWord64X2 :: Int# -> Int#
runWord64X2 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readWord64X2 src 1# s4 of
          (# s5, ordinary #) -> case writeWord64X2 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readWord64X2As src 1# s7 of
                (# s8, scalar #) -> case writeWord64X2As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord64X2 frozen 1# of
                        indexed -> case writeWord64X2 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexWord64X2As frozen 1# of
                              indexedAs -> case writeWord64X2As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord8X32 #-}
indexWord8X32 :: ByteArray# -> Int# -> Word8X32#
indexWord8X32 array i = indexWord8X32Array# array i

{-# NOINLINE readWord8X32 #-}
readWord8X32 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word8X32# #)
readWord8X32 array i state = readWord8X32Array# array i state

{-# NOINLINE writeWord8X32 #-}
writeWord8X32 :: MutableByteArray# RealWorld -> Int# -> Word8X32# -> State# RealWorld -> State# RealWorld
writeWord8X32 array i value state = writeWord8X32Array# array i value state

{-# NOINLINE indexWord8X32As #-}
indexWord8X32As :: ByteArray# -> Int# -> Word8X32#
indexWord8X32As array i = indexWord8ArrayAsWord8X32# array i

{-# NOINLINE readWord8X32As #-}
readWord8X32As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word8X32# #)
readWord8X32As array i state = readWord8ArrayAsWord8X32# array i state

{-# NOINLINE writeWord8X32As #-}
writeWord8X32As :: MutableByteArray# RealWorld -> Int# -> Word8X32# -> State# RealWorld -> State# RealWorld
writeWord8X32As array i value state = writeWord8ArrayAsWord8X32# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord8X32 #-}
runWord8X32 :: Int# -> Int#
runWord8X32 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readWord8X32 src 1# s4 of
          (# s5, ordinary #) -> case writeWord8X32 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readWord8X32As src 1# s7 of
                (# s8, scalar #) -> case writeWord8X32As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord8X32 frozen 1# of
                        indexed -> case writeWord8X32 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexWord8X32As frozen 1# of
                              indexedAs -> case writeWord8X32As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord16X16 #-}
indexWord16X16 :: ByteArray# -> Int# -> Word16X16#
indexWord16X16 array i = indexWord16X16Array# array i

{-# NOINLINE readWord16X16 #-}
readWord16X16 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word16X16# #)
readWord16X16 array i state = readWord16X16Array# array i state

{-# NOINLINE writeWord16X16 #-}
writeWord16X16 :: MutableByteArray# RealWorld -> Int# -> Word16X16# -> State# RealWorld -> State# RealWorld
writeWord16X16 array i value state = writeWord16X16Array# array i value state

{-# NOINLINE indexWord16X16As #-}
indexWord16X16As :: ByteArray# -> Int# -> Word16X16#
indexWord16X16As array i = indexWord16ArrayAsWord16X16# array i

{-# NOINLINE readWord16X16As #-}
readWord16X16As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word16X16# #)
readWord16X16As array i state = readWord16ArrayAsWord16X16# array i state

{-# NOINLINE writeWord16X16As #-}
writeWord16X16As :: MutableByteArray# RealWorld -> Int# -> Word16X16# -> State# RealWorld -> State# RealWorld
writeWord16X16As array i value state = writeWord16ArrayAsWord16X16# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord16X16 #-}
runWord16X16 :: Int# -> Int#
runWord16X16 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readWord16X16 src 1# s4 of
          (# s5, ordinary #) -> case writeWord16X16 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readWord16X16As src 1# s7 of
                (# s8, scalar #) -> case writeWord16X16As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord16X16 frozen 1# of
                        indexed -> case writeWord16X16 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexWord16X16As frozen 1# of
                              indexedAs -> case writeWord16X16As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord32X8 #-}
indexWord32X8 :: ByteArray# -> Int# -> Word32X8#
indexWord32X8 array i = indexWord32X8Array# array i

{-# NOINLINE readWord32X8 #-}
readWord32X8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word32X8# #)
readWord32X8 array i state = readWord32X8Array# array i state

{-# NOINLINE writeWord32X8 #-}
writeWord32X8 :: MutableByteArray# RealWorld -> Int# -> Word32X8# -> State# RealWorld -> State# RealWorld
writeWord32X8 array i value state = writeWord32X8Array# array i value state

{-# NOINLINE indexWord32X8As #-}
indexWord32X8As :: ByteArray# -> Int# -> Word32X8#
indexWord32X8As array i = indexWord32ArrayAsWord32X8# array i

{-# NOINLINE readWord32X8As #-}
readWord32X8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word32X8# #)
readWord32X8As array i state = readWord32ArrayAsWord32X8# array i state

{-# NOINLINE writeWord32X8As #-}
writeWord32X8As :: MutableByteArray# RealWorld -> Int# -> Word32X8# -> State# RealWorld -> State# RealWorld
writeWord32X8As array i value state = writeWord32ArrayAsWord32X8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord32X8 #-}
runWord32X8 :: Int# -> Int#
runWord32X8 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readWord32X8 src 1# s4 of
          (# s5, ordinary #) -> case writeWord32X8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readWord32X8As src 1# s7 of
                (# s8, scalar #) -> case writeWord32X8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord32X8 frozen 1# of
                        indexed -> case writeWord32X8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexWord32X8As frozen 1# of
                              indexedAs -> case writeWord32X8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord64X4 #-}
indexWord64X4 :: ByteArray# -> Int# -> Word64X4#
indexWord64X4 array i = indexWord64X4Array# array i

{-# NOINLINE readWord64X4 #-}
readWord64X4 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word64X4# #)
readWord64X4 array i state = readWord64X4Array# array i state

{-# NOINLINE writeWord64X4 #-}
writeWord64X4 :: MutableByteArray# RealWorld -> Int# -> Word64X4# -> State# RealWorld -> State# RealWorld
writeWord64X4 array i value state = writeWord64X4Array# array i value state

{-# NOINLINE indexWord64X4As #-}
indexWord64X4As :: ByteArray# -> Int# -> Word64X4#
indexWord64X4As array i = indexWord64ArrayAsWord64X4# array i

{-# NOINLINE readWord64X4As #-}
readWord64X4As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word64X4# #)
readWord64X4As array i state = readWord64ArrayAsWord64X4# array i state

{-# NOINLINE writeWord64X4As #-}
writeWord64X4As :: MutableByteArray# RealWorld -> Int# -> Word64X4# -> State# RealWorld -> State# RealWorld
writeWord64X4As array i value state = writeWord64ArrayAsWord64X4# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord64X4 #-}
runWord64X4 :: Int# -> Int#
runWord64X4 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readWord64X4 src 1# s4 of
          (# s5, ordinary #) -> case writeWord64X4 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readWord64X4As src 1# s7 of
                (# s8, scalar #) -> case writeWord64X4As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord64X4 frozen 1# of
                        indexed -> case writeWord64X4 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexWord64X4As frozen 1# of
                              indexedAs -> case writeWord64X4As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord8X64 #-}
indexWord8X64 :: ByteArray# -> Int# -> Word8X64#
indexWord8X64 array i = indexWord8X64Array# array i

{-# NOINLINE readWord8X64 #-}
readWord8X64 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word8X64# #)
readWord8X64 array i state = readWord8X64Array# array i state

{-# NOINLINE writeWord8X64 #-}
writeWord8X64 :: MutableByteArray# RealWorld -> Int# -> Word8X64# -> State# RealWorld -> State# RealWorld
writeWord8X64 array i value state = writeWord8X64Array# array i value state

{-# NOINLINE indexWord8X64As #-}
indexWord8X64As :: ByteArray# -> Int# -> Word8X64#
indexWord8X64As array i = indexWord8ArrayAsWord8X64# array i

{-# NOINLINE readWord8X64As #-}
readWord8X64As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word8X64# #)
readWord8X64As array i state = readWord8ArrayAsWord8X64# array i state

{-# NOINLINE writeWord8X64As #-}
writeWord8X64As :: MutableByteArray# RealWorld -> Int# -> Word8X64# -> State# RealWorld -> State# RealWorld
writeWord8X64As array i value state = writeWord8ArrayAsWord8X64# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord8X64 #-}
runWord8X64 :: Int# -> Int#
runWord8X64 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readWord8X64 src 1# s4 of
          (# s5, ordinary #) -> case writeWord8X64 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readWord8X64As src 1# s7 of
                (# s8, scalar #) -> case writeWord8X64As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord8X64 frozen 1# of
                        indexed -> case writeWord8X64 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexWord8X64As frozen 1# of
                              indexedAs -> case writeWord8X64As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord16X32 #-}
indexWord16X32 :: ByteArray# -> Int# -> Word16X32#
indexWord16X32 array i = indexWord16X32Array# array i

{-# NOINLINE readWord16X32 #-}
readWord16X32 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word16X32# #)
readWord16X32 array i state = readWord16X32Array# array i state

{-# NOINLINE writeWord16X32 #-}
writeWord16X32 :: MutableByteArray# RealWorld -> Int# -> Word16X32# -> State# RealWorld -> State# RealWorld
writeWord16X32 array i value state = writeWord16X32Array# array i value state

{-# NOINLINE indexWord16X32As #-}
indexWord16X32As :: ByteArray# -> Int# -> Word16X32#
indexWord16X32As array i = indexWord16ArrayAsWord16X32# array i

{-# NOINLINE readWord16X32As #-}
readWord16X32As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word16X32# #)
readWord16X32As array i state = readWord16ArrayAsWord16X32# array i state

{-# NOINLINE writeWord16X32As #-}
writeWord16X32As :: MutableByteArray# RealWorld -> Int# -> Word16X32# -> State# RealWorld -> State# RealWorld
writeWord16X32As array i value state = writeWord16ArrayAsWord16X32# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord16X32 #-}
runWord16X32 :: Int# -> Int#
runWord16X32 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readWord16X32 src 1# s4 of
          (# s5, ordinary #) -> case writeWord16X32 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readWord16X32As src 1# s7 of
                (# s8, scalar #) -> case writeWord16X32As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord16X32 frozen 1# of
                        indexed -> case writeWord16X32 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexWord16X32As frozen 1# of
                              indexedAs -> case writeWord16X32As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord32X16 #-}
indexWord32X16 :: ByteArray# -> Int# -> Word32X16#
indexWord32X16 array i = indexWord32X16Array# array i

{-# NOINLINE readWord32X16 #-}
readWord32X16 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word32X16# #)
readWord32X16 array i state = readWord32X16Array# array i state

{-# NOINLINE writeWord32X16 #-}
writeWord32X16 :: MutableByteArray# RealWorld -> Int# -> Word32X16# -> State# RealWorld -> State# RealWorld
writeWord32X16 array i value state = writeWord32X16Array# array i value state

{-# NOINLINE indexWord32X16As #-}
indexWord32X16As :: ByteArray# -> Int# -> Word32X16#
indexWord32X16As array i = indexWord32ArrayAsWord32X16# array i

{-# NOINLINE readWord32X16As #-}
readWord32X16As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word32X16# #)
readWord32X16As array i state = readWord32ArrayAsWord32X16# array i state

{-# NOINLINE writeWord32X16As #-}
writeWord32X16As :: MutableByteArray# RealWorld -> Int# -> Word32X16# -> State# RealWorld -> State# RealWorld
writeWord32X16As array i value state = writeWord32ArrayAsWord32X16# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord32X16 #-}
runWord32X16 :: Int# -> Int#
runWord32X16 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readWord32X16 src 1# s4 of
          (# s5, ordinary #) -> case writeWord32X16 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readWord32X16As src 1# s7 of
                (# s8, scalar #) -> case writeWord32X16As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord32X16 frozen 1# of
                        indexed -> case writeWord32X16 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexWord32X16As frozen 1# of
                              indexedAs -> case writeWord32X16As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexWord64X8 #-}
indexWord64X8 :: ByteArray# -> Int# -> Word64X8#
indexWord64X8 array i = indexWord64X8Array# array i

{-# NOINLINE readWord64X8 #-}
readWord64X8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word64X8# #)
readWord64X8 array i state = readWord64X8Array# array i state

{-# NOINLINE writeWord64X8 #-}
writeWord64X8 :: MutableByteArray# RealWorld -> Int# -> Word64X8# -> State# RealWorld -> State# RealWorld
writeWord64X8 array i value state = writeWord64X8Array# array i value state

{-# NOINLINE indexWord64X8As #-}
indexWord64X8As :: ByteArray# -> Int# -> Word64X8#
indexWord64X8As array i = indexWord64ArrayAsWord64X8# array i

{-# NOINLINE readWord64X8As #-}
readWord64X8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Word64X8# #)
readWord64X8As array i state = readWord64ArrayAsWord64X8# array i state

{-# NOINLINE writeWord64X8As #-}
writeWord64X8As :: MutableByteArray# RealWorld -> Int# -> Word64X8# -> State# RealWorld -> State# RealWorld
writeWord64X8As array i value state = writeWord64ArrayAsWord64X8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runWord64X8 #-}
runWord64X8 :: Int# -> Int#
runWord64X8 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readWord64X8 src 1# s4 of
          (# s5, ordinary #) -> case writeWord64X8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readWord64X8As src 1# s7 of
                (# s8, scalar #) -> case writeWord64X8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexWord64X8 frozen 1# of
                        indexed -> case writeWord64X8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexWord64X8As frozen 1# of
                              indexedAs -> case writeWord64X8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#
