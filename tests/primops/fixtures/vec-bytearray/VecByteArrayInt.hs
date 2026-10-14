-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module VecByteArrayInt where
import GHC.Exts
import VecByteArraySupport

{-# NOINLINE indexInt8X16 #-}
indexInt8X16 :: ByteArray# -> Int# -> Int8X16#
indexInt8X16 array i = indexInt8X16Array# array i

{-# NOINLINE readInt8X16 #-}
readInt8X16 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int8X16# #)
readInt8X16 array i state = readInt8X16Array# array i state

{-# NOINLINE writeInt8X16 #-}
writeInt8X16 :: MutableByteArray# RealWorld -> Int# -> Int8X16# -> State# RealWorld -> State# RealWorld
writeInt8X16 array i value state = writeInt8X16Array# array i value state

{-# NOINLINE indexInt8X16As #-}
indexInt8X16As :: ByteArray# -> Int# -> Int8X16#
indexInt8X16As array i = indexInt8ArrayAsInt8X16# array i

{-# NOINLINE readInt8X16As #-}
readInt8X16As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int8X16# #)
readInt8X16As array i state = readInt8ArrayAsInt8X16# array i state

{-# NOINLINE writeInt8X16As #-}
writeInt8X16As :: MutableByteArray# RealWorld -> Int# -> Int8X16# -> State# RealWorld -> State# RealWorld
writeInt8X16As array i value state = writeInt8ArrayAsInt8X16# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt8X16 #-}
runInt8X16 :: Int# -> Int#
runInt8X16 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readInt8X16 src 1# s4 of
          (# s5, ordinary #) -> case writeInt8X16 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readInt8X16As src 1# s7 of
                (# s8, scalar #) -> case writeInt8X16As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt8X16 frozen 1# of
                        indexed -> case writeInt8X16 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexInt8X16As frozen 1# of
                              indexedAs -> case writeInt8X16As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt16X8 #-}
indexInt16X8 :: ByteArray# -> Int# -> Int16X8#
indexInt16X8 array i = indexInt16X8Array# array i

{-# NOINLINE readInt16X8 #-}
readInt16X8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int16X8# #)
readInt16X8 array i state = readInt16X8Array# array i state

{-# NOINLINE writeInt16X8 #-}
writeInt16X8 :: MutableByteArray# RealWorld -> Int# -> Int16X8# -> State# RealWorld -> State# RealWorld
writeInt16X8 array i value state = writeInt16X8Array# array i value state

{-# NOINLINE indexInt16X8As #-}
indexInt16X8As :: ByteArray# -> Int# -> Int16X8#
indexInt16X8As array i = indexInt16ArrayAsInt16X8# array i

{-# NOINLINE readInt16X8As #-}
readInt16X8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int16X8# #)
readInt16X8As array i state = readInt16ArrayAsInt16X8# array i state

{-# NOINLINE writeInt16X8As #-}
writeInt16X8As :: MutableByteArray# RealWorld -> Int# -> Int16X8# -> State# RealWorld -> State# RealWorld
writeInt16X8As array i value state = writeInt16ArrayAsInt16X8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt16X8 #-}
runInt16X8 :: Int# -> Int#
runInt16X8 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readInt16X8 src 1# s4 of
          (# s5, ordinary #) -> case writeInt16X8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readInt16X8As src 1# s7 of
                (# s8, scalar #) -> case writeInt16X8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt16X8 frozen 1# of
                        indexed -> case writeInt16X8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexInt16X8As frozen 1# of
                              indexedAs -> case writeInt16X8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt32X4 #-}
indexInt32X4 :: ByteArray# -> Int# -> Int32X4#
indexInt32X4 array i = indexInt32X4Array# array i

{-# NOINLINE readInt32X4 #-}
readInt32X4 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int32X4# #)
readInt32X4 array i state = readInt32X4Array# array i state

{-# NOINLINE writeInt32X4 #-}
writeInt32X4 :: MutableByteArray# RealWorld -> Int# -> Int32X4# -> State# RealWorld -> State# RealWorld
writeInt32X4 array i value state = writeInt32X4Array# array i value state

{-# NOINLINE indexInt32X4As #-}
indexInt32X4As :: ByteArray# -> Int# -> Int32X4#
indexInt32X4As array i = indexInt32ArrayAsInt32X4# array i

{-# NOINLINE readInt32X4As #-}
readInt32X4As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int32X4# #)
readInt32X4As array i state = readInt32ArrayAsInt32X4# array i state

{-# NOINLINE writeInt32X4As #-}
writeInt32X4As :: MutableByteArray# RealWorld -> Int# -> Int32X4# -> State# RealWorld -> State# RealWorld
writeInt32X4As array i value state = writeInt32ArrayAsInt32X4# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt32X4 #-}
runInt32X4 :: Int# -> Int#
runInt32X4 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readInt32X4 src 1# s4 of
          (# s5, ordinary #) -> case writeInt32X4 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readInt32X4As src 1# s7 of
                (# s8, scalar #) -> case writeInt32X4As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt32X4 frozen 1# of
                        indexed -> case writeInt32X4 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexInt32X4As frozen 1# of
                              indexedAs -> case writeInt32X4As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt64X2 #-}
indexInt64X2 :: ByteArray# -> Int# -> Int64X2#
indexInt64X2 array i = indexInt64X2Array# array i

{-# NOINLINE readInt64X2 #-}
readInt64X2 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int64X2# #)
readInt64X2 array i state = readInt64X2Array# array i state

{-# NOINLINE writeInt64X2 #-}
writeInt64X2 :: MutableByteArray# RealWorld -> Int# -> Int64X2# -> State# RealWorld -> State# RealWorld
writeInt64X2 array i value state = writeInt64X2Array# array i value state

{-# NOINLINE indexInt64X2As #-}
indexInt64X2As :: ByteArray# -> Int# -> Int64X2#
indexInt64X2As array i = indexInt64ArrayAsInt64X2# array i

{-# NOINLINE readInt64X2As #-}
readInt64X2As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int64X2# #)
readInt64X2As array i state = readInt64ArrayAsInt64X2# array i state

{-# NOINLINE writeInt64X2As #-}
writeInt64X2As :: MutableByteArray# RealWorld -> Int# -> Int64X2# -> State# RealWorld -> State# RealWorld
writeInt64X2As array i value state = writeInt64ArrayAsInt64X2# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt64X2 #-}
runInt64X2 :: Int# -> Int#
runInt64X2 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readInt64X2 src 1# s4 of
          (# s5, ordinary #) -> case writeInt64X2 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readInt64X2As src 1# s7 of
                (# s8, scalar #) -> case writeInt64X2As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt64X2 frozen 1# of
                        indexed -> case writeInt64X2 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexInt64X2As frozen 1# of
                              indexedAs -> case writeInt64X2As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt8X32 #-}
indexInt8X32 :: ByteArray# -> Int# -> Int8X32#
indexInt8X32 array i = indexInt8X32Array# array i

{-# NOINLINE readInt8X32 #-}
readInt8X32 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int8X32# #)
readInt8X32 array i state = readInt8X32Array# array i state

{-# NOINLINE writeInt8X32 #-}
writeInt8X32 :: MutableByteArray# RealWorld -> Int# -> Int8X32# -> State# RealWorld -> State# RealWorld
writeInt8X32 array i value state = writeInt8X32Array# array i value state

{-# NOINLINE indexInt8X32As #-}
indexInt8X32As :: ByteArray# -> Int# -> Int8X32#
indexInt8X32As array i = indexInt8ArrayAsInt8X32# array i

{-# NOINLINE readInt8X32As #-}
readInt8X32As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int8X32# #)
readInt8X32As array i state = readInt8ArrayAsInt8X32# array i state

{-# NOINLINE writeInt8X32As #-}
writeInt8X32As :: MutableByteArray# RealWorld -> Int# -> Int8X32# -> State# RealWorld -> State# RealWorld
writeInt8X32As array i value state = writeInt8ArrayAsInt8X32# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt8X32 #-}
runInt8X32 :: Int# -> Int#
runInt8X32 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readInt8X32 src 1# s4 of
          (# s5, ordinary #) -> case writeInt8X32 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readInt8X32As src 1# s7 of
                (# s8, scalar #) -> case writeInt8X32As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt8X32 frozen 1# of
                        indexed -> case writeInt8X32 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexInt8X32As frozen 1# of
                              indexedAs -> case writeInt8X32As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt16X16 #-}
indexInt16X16 :: ByteArray# -> Int# -> Int16X16#
indexInt16X16 array i = indexInt16X16Array# array i

{-# NOINLINE readInt16X16 #-}
readInt16X16 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int16X16# #)
readInt16X16 array i state = readInt16X16Array# array i state

{-# NOINLINE writeInt16X16 #-}
writeInt16X16 :: MutableByteArray# RealWorld -> Int# -> Int16X16# -> State# RealWorld -> State# RealWorld
writeInt16X16 array i value state = writeInt16X16Array# array i value state

{-# NOINLINE indexInt16X16As #-}
indexInt16X16As :: ByteArray# -> Int# -> Int16X16#
indexInt16X16As array i = indexInt16ArrayAsInt16X16# array i

{-# NOINLINE readInt16X16As #-}
readInt16X16As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int16X16# #)
readInt16X16As array i state = readInt16ArrayAsInt16X16# array i state

{-# NOINLINE writeInt16X16As #-}
writeInt16X16As :: MutableByteArray# RealWorld -> Int# -> Int16X16# -> State# RealWorld -> State# RealWorld
writeInt16X16As array i value state = writeInt16ArrayAsInt16X16# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt16X16 #-}
runInt16X16 :: Int# -> Int#
runInt16X16 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readInt16X16 src 1# s4 of
          (# s5, ordinary #) -> case writeInt16X16 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readInt16X16As src 1# s7 of
                (# s8, scalar #) -> case writeInt16X16As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt16X16 frozen 1# of
                        indexed -> case writeInt16X16 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexInt16X16As frozen 1# of
                              indexedAs -> case writeInt16X16As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt32X8 #-}
indexInt32X8 :: ByteArray# -> Int# -> Int32X8#
indexInt32X8 array i = indexInt32X8Array# array i

{-# NOINLINE readInt32X8 #-}
readInt32X8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int32X8# #)
readInt32X8 array i state = readInt32X8Array# array i state

{-# NOINLINE writeInt32X8 #-}
writeInt32X8 :: MutableByteArray# RealWorld -> Int# -> Int32X8# -> State# RealWorld -> State# RealWorld
writeInt32X8 array i value state = writeInt32X8Array# array i value state

{-# NOINLINE indexInt32X8As #-}
indexInt32X8As :: ByteArray# -> Int# -> Int32X8#
indexInt32X8As array i = indexInt32ArrayAsInt32X8# array i

{-# NOINLINE readInt32X8As #-}
readInt32X8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int32X8# #)
readInt32X8As array i state = readInt32ArrayAsInt32X8# array i state

{-# NOINLINE writeInt32X8As #-}
writeInt32X8As :: MutableByteArray# RealWorld -> Int# -> Int32X8# -> State# RealWorld -> State# RealWorld
writeInt32X8As array i value state = writeInt32ArrayAsInt32X8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt32X8 #-}
runInt32X8 :: Int# -> Int#
runInt32X8 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readInt32X8 src 1# s4 of
          (# s5, ordinary #) -> case writeInt32X8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readInt32X8As src 1# s7 of
                (# s8, scalar #) -> case writeInt32X8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt32X8 frozen 1# of
                        indexed -> case writeInt32X8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexInt32X8As frozen 1# of
                              indexedAs -> case writeInt32X8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt64X4 #-}
indexInt64X4 :: ByteArray# -> Int# -> Int64X4#
indexInt64X4 array i = indexInt64X4Array# array i

{-# NOINLINE readInt64X4 #-}
readInt64X4 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int64X4# #)
readInt64X4 array i state = readInt64X4Array# array i state

{-# NOINLINE writeInt64X4 #-}
writeInt64X4 :: MutableByteArray# RealWorld -> Int# -> Int64X4# -> State# RealWorld -> State# RealWorld
writeInt64X4 array i value state = writeInt64X4Array# array i value state

{-# NOINLINE indexInt64X4As #-}
indexInt64X4As :: ByteArray# -> Int# -> Int64X4#
indexInt64X4As array i = indexInt64ArrayAsInt64X4# array i

{-# NOINLINE readInt64X4As #-}
readInt64X4As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int64X4# #)
readInt64X4As array i state = readInt64ArrayAsInt64X4# array i state

{-# NOINLINE writeInt64X4As #-}
writeInt64X4As :: MutableByteArray# RealWorld -> Int# -> Int64X4# -> State# RealWorld -> State# RealWorld
writeInt64X4As array i value state = writeInt64ArrayAsInt64X4# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt64X4 #-}
runInt64X4 :: Int# -> Int#
runInt64X4 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readInt64X4 src 1# s4 of
          (# s5, ordinary #) -> case writeInt64X4 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readInt64X4As src 1# s7 of
                (# s8, scalar #) -> case writeInt64X4As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt64X4 frozen 1# of
                        indexed -> case writeInt64X4 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexInt64X4As frozen 1# of
                              indexedAs -> case writeInt64X4As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt8X64 #-}
indexInt8X64 :: ByteArray# -> Int# -> Int8X64#
indexInt8X64 array i = indexInt8X64Array# array i

{-# NOINLINE readInt8X64 #-}
readInt8X64 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int8X64# #)
readInt8X64 array i state = readInt8X64Array# array i state

{-# NOINLINE writeInt8X64 #-}
writeInt8X64 :: MutableByteArray# RealWorld -> Int# -> Int8X64# -> State# RealWorld -> State# RealWorld
writeInt8X64 array i value state = writeInt8X64Array# array i value state

{-# NOINLINE indexInt8X64As #-}
indexInt8X64As :: ByteArray# -> Int# -> Int8X64#
indexInt8X64As array i = indexInt8ArrayAsInt8X64# array i

{-# NOINLINE readInt8X64As #-}
readInt8X64As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int8X64# #)
readInt8X64As array i state = readInt8ArrayAsInt8X64# array i state

{-# NOINLINE writeInt8X64As #-}
writeInt8X64As :: MutableByteArray# RealWorld -> Int# -> Int8X64# -> State# RealWorld -> State# RealWorld
writeInt8X64As array i value state = writeInt8ArrayAsInt8X64# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt8X64 #-}
runInt8X64 :: Int# -> Int#
runInt8X64 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readInt8X64 src 1# s4 of
          (# s5, ordinary #) -> case writeInt8X64 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readInt8X64As src 1# s7 of
                (# s8, scalar #) -> case writeInt8X64As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt8X64 frozen 1# of
                        indexed -> case writeInt8X64 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexInt8X64As frozen 1# of
                              indexedAs -> case writeInt8X64As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt16X32 #-}
indexInt16X32 :: ByteArray# -> Int# -> Int16X32#
indexInt16X32 array i = indexInt16X32Array# array i

{-# NOINLINE readInt16X32 #-}
readInt16X32 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int16X32# #)
readInt16X32 array i state = readInt16X32Array# array i state

{-# NOINLINE writeInt16X32 #-}
writeInt16X32 :: MutableByteArray# RealWorld -> Int# -> Int16X32# -> State# RealWorld -> State# RealWorld
writeInt16X32 array i value state = writeInt16X32Array# array i value state

{-# NOINLINE indexInt16X32As #-}
indexInt16X32As :: ByteArray# -> Int# -> Int16X32#
indexInt16X32As array i = indexInt16ArrayAsInt16X32# array i

{-# NOINLINE readInt16X32As #-}
readInt16X32As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int16X32# #)
readInt16X32As array i state = readInt16ArrayAsInt16X32# array i state

{-# NOINLINE writeInt16X32As #-}
writeInt16X32As :: MutableByteArray# RealWorld -> Int# -> Int16X32# -> State# RealWorld -> State# RealWorld
writeInt16X32As array i value state = writeInt16ArrayAsInt16X32# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt16X32 #-}
runInt16X32 :: Int# -> Int#
runInt16X32 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readInt16X32 src 1# s4 of
          (# s5, ordinary #) -> case writeInt16X32 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readInt16X32As src 1# s7 of
                (# s8, scalar #) -> case writeInt16X32As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt16X32 frozen 1# of
                        indexed -> case writeInt16X32 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexInt16X32As frozen 1# of
                              indexedAs -> case writeInt16X32As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt32X16 #-}
indexInt32X16 :: ByteArray# -> Int# -> Int32X16#
indexInt32X16 array i = indexInt32X16Array# array i

{-# NOINLINE readInt32X16 #-}
readInt32X16 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int32X16# #)
readInt32X16 array i state = readInt32X16Array# array i state

{-# NOINLINE writeInt32X16 #-}
writeInt32X16 :: MutableByteArray# RealWorld -> Int# -> Int32X16# -> State# RealWorld -> State# RealWorld
writeInt32X16 array i value state = writeInt32X16Array# array i value state

{-# NOINLINE indexInt32X16As #-}
indexInt32X16As :: ByteArray# -> Int# -> Int32X16#
indexInt32X16As array i = indexInt32ArrayAsInt32X16# array i

{-# NOINLINE readInt32X16As #-}
readInt32X16As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int32X16# #)
readInt32X16As array i state = readInt32ArrayAsInt32X16# array i state

{-# NOINLINE writeInt32X16As #-}
writeInt32X16As :: MutableByteArray# RealWorld -> Int# -> Int32X16# -> State# RealWorld -> State# RealWorld
writeInt32X16As array i value state = writeInt32ArrayAsInt32X16# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt32X16 #-}
runInt32X16 :: Int# -> Int#
runInt32X16 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readInt32X16 src 1# s4 of
          (# s5, ordinary #) -> case writeInt32X16 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readInt32X16As src 1# s7 of
                (# s8, scalar #) -> case writeInt32X16As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt32X16 frozen 1# of
                        indexed -> case writeInt32X16 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexInt32X16As frozen 1# of
                              indexedAs -> case writeInt32X16As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexInt64X8 #-}
indexInt64X8 :: ByteArray# -> Int# -> Int64X8#
indexInt64X8 array i = indexInt64X8Array# array i

{-# NOINLINE readInt64X8 #-}
readInt64X8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int64X8# #)
readInt64X8 array i state = readInt64X8Array# array i state

{-# NOINLINE writeInt64X8 #-}
writeInt64X8 :: MutableByteArray# RealWorld -> Int# -> Int64X8# -> State# RealWorld -> State# RealWorld
writeInt64X8 array i value state = writeInt64X8Array# array i value state

{-# NOINLINE indexInt64X8As #-}
indexInt64X8As :: ByteArray# -> Int# -> Int64X8#
indexInt64X8As array i = indexInt64ArrayAsInt64X8# array i

{-# NOINLINE readInt64X8As #-}
readInt64X8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, Int64X8# #)
readInt64X8As array i state = readInt64ArrayAsInt64X8# array i state

{-# NOINLINE writeInt64X8As #-}
writeInt64X8As :: MutableByteArray# RealWorld -> Int# -> Int64X8# -> State# RealWorld -> State# RealWorld
writeInt64X8As array i value state = writeInt64ArrayAsInt64X8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runInt64X8 #-}
runInt64X8 :: Int# -> Int#
runInt64X8 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readInt64X8 src 1# s4 of
          (# s5, ordinary #) -> case writeInt64X8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readInt64X8As src 1# s7 of
                (# s8, scalar #) -> case writeInt64X8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexInt64X8 frozen 1# of
                        indexed -> case writeInt64X8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexInt64X8As frozen 1# of
                              indexedAs -> case writeInt64X8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#
