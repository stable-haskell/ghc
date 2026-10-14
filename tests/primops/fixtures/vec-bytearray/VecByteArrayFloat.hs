-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module VecByteArrayFloat where
import GHC.Exts
import VecByteArraySupport

{-# NOINLINE indexFloatX4 #-}
indexFloatX4 :: ByteArray# -> Int# -> FloatX4#
indexFloatX4 array i = indexFloatX4Array# array i

{-# NOINLINE readFloatX4 #-}
readFloatX4 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, FloatX4# #)
readFloatX4 array i state = readFloatX4Array# array i state

{-# NOINLINE writeFloatX4 #-}
writeFloatX4 :: MutableByteArray# RealWorld -> Int# -> FloatX4# -> State# RealWorld -> State# RealWorld
writeFloatX4 array i value state = writeFloatX4Array# array i value state

{-# NOINLINE indexFloatX4As #-}
indexFloatX4As :: ByteArray# -> Int# -> FloatX4#
indexFloatX4As array i = indexFloatArrayAsFloatX4# array i

{-# NOINLINE readFloatX4As #-}
readFloatX4As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, FloatX4# #)
readFloatX4As array i state = readFloatArrayAsFloatX4# array i state

{-# NOINLINE writeFloatX4As #-}
writeFloatX4As :: MutableByteArray# RealWorld -> Int# -> FloatX4# -> State# RealWorld -> State# RealWorld
writeFloatX4As array i value state = writeFloatArrayAsFloatX4# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runFloatX4 #-}
runFloatX4 :: Int# -> Int#
runFloatX4 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readFloatX4 src 1# s4 of
          (# s5, ordinary #) -> case writeFloatX4 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readFloatX4As src 1# s7 of
                (# s8, scalar #) -> case writeFloatX4As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexFloatX4 frozen 1# of
                        indexed -> case writeFloatX4 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexFloatX4As frozen 1# of
                              indexedAs -> case writeFloatX4As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexDoubleX2 #-}
indexDoubleX2 :: ByteArray# -> Int# -> DoubleX2#
indexDoubleX2 array i = indexDoubleX2Array# array i

{-# NOINLINE readDoubleX2 #-}
readDoubleX2 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, DoubleX2# #)
readDoubleX2 array i state = readDoubleX2Array# array i state

{-# NOINLINE writeDoubleX2 #-}
writeDoubleX2 :: MutableByteArray# RealWorld -> Int# -> DoubleX2# -> State# RealWorld -> State# RealWorld
writeDoubleX2 array i value state = writeDoubleX2Array# array i value state

{-# NOINLINE indexDoubleX2As #-}
indexDoubleX2As :: ByteArray# -> Int# -> DoubleX2#
indexDoubleX2As array i = indexDoubleArrayAsDoubleX2# array i

{-# NOINLINE readDoubleX2As #-}
readDoubleX2As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, DoubleX2# #)
readDoubleX2As array i state = readDoubleArrayAsDoubleX2# array i state

{-# NOINLINE writeDoubleX2As #-}
writeDoubleX2As :: MutableByteArray# RealWorld -> Int# -> DoubleX2# -> State# RealWorld -> State# RealWorld
writeDoubleX2As array i value state = writeDoubleArrayAsDoubleX2# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runDoubleX2 #-}
runDoubleX2 :: Int# -> Int#
runDoubleX2 seed = case newByteArray# 48# realWorld# of
  (# s1, src #) -> case initialize src 0# 48# seed s1 of
    s2 -> case newByteArray# 48# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 48# 0# s3 of
        s4 -> case readDoubleX2 src 1# s4 of
          (# s5, ordinary #) -> case writeDoubleX2 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 48# 0# s6 of
              (# s7, a #) -> case readDoubleX2As src 1# s7 of
                (# s8, scalar #) -> case writeDoubleX2As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 48# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexDoubleX2 frozen 1# of
                        indexed -> case writeDoubleX2 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 48# 0# s12 of
                            (# s13, c #) -> case indexDoubleX2As frozen 1# of
                              indexedAs -> case writeDoubleX2As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 48# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexFloatX8 #-}
indexFloatX8 :: ByteArray# -> Int# -> FloatX8#
indexFloatX8 array i = indexFloatX8Array# array i

{-# NOINLINE readFloatX8 #-}
readFloatX8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, FloatX8# #)
readFloatX8 array i state = readFloatX8Array# array i state

{-# NOINLINE writeFloatX8 #-}
writeFloatX8 :: MutableByteArray# RealWorld -> Int# -> FloatX8# -> State# RealWorld -> State# RealWorld
writeFloatX8 array i value state = writeFloatX8Array# array i value state

{-# NOINLINE indexFloatX8As #-}
indexFloatX8As :: ByteArray# -> Int# -> FloatX8#
indexFloatX8As array i = indexFloatArrayAsFloatX8# array i

{-# NOINLINE readFloatX8As #-}
readFloatX8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, FloatX8# #)
readFloatX8As array i state = readFloatArrayAsFloatX8# array i state

{-# NOINLINE writeFloatX8As #-}
writeFloatX8As :: MutableByteArray# RealWorld -> Int# -> FloatX8# -> State# RealWorld -> State# RealWorld
writeFloatX8As array i value state = writeFloatArrayAsFloatX8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runFloatX8 #-}
runFloatX8 :: Int# -> Int#
runFloatX8 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readFloatX8 src 1# s4 of
          (# s5, ordinary #) -> case writeFloatX8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readFloatX8As src 1# s7 of
                (# s8, scalar #) -> case writeFloatX8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexFloatX8 frozen 1# of
                        indexed -> case writeFloatX8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexFloatX8As frozen 1# of
                              indexedAs -> case writeFloatX8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexDoubleX4 #-}
indexDoubleX4 :: ByteArray# -> Int# -> DoubleX4#
indexDoubleX4 array i = indexDoubleX4Array# array i

{-# NOINLINE readDoubleX4 #-}
readDoubleX4 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, DoubleX4# #)
readDoubleX4 array i state = readDoubleX4Array# array i state

{-# NOINLINE writeDoubleX4 #-}
writeDoubleX4 :: MutableByteArray# RealWorld -> Int# -> DoubleX4# -> State# RealWorld -> State# RealWorld
writeDoubleX4 array i value state = writeDoubleX4Array# array i value state

{-# NOINLINE indexDoubleX4As #-}
indexDoubleX4As :: ByteArray# -> Int# -> DoubleX4#
indexDoubleX4As array i = indexDoubleArrayAsDoubleX4# array i

{-# NOINLINE readDoubleX4As #-}
readDoubleX4As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, DoubleX4# #)
readDoubleX4As array i state = readDoubleArrayAsDoubleX4# array i state

{-# NOINLINE writeDoubleX4As #-}
writeDoubleX4As :: MutableByteArray# RealWorld -> Int# -> DoubleX4# -> State# RealWorld -> State# RealWorld
writeDoubleX4As array i value state = writeDoubleArrayAsDoubleX4# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runDoubleX4 #-}
runDoubleX4 :: Int# -> Int#
runDoubleX4 seed = case newByteArray# 96# realWorld# of
  (# s1, src #) -> case initialize src 0# 96# seed s1 of
    s2 -> case newByteArray# 96# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 96# 0# s3 of
        s4 -> case readDoubleX4 src 1# s4 of
          (# s5, ordinary #) -> case writeDoubleX4 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 96# 0# s6 of
              (# s7, a #) -> case readDoubleX4As src 1# s7 of
                (# s8, scalar #) -> case writeDoubleX4As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 96# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexDoubleX4 frozen 1# of
                        indexed -> case writeDoubleX4 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 96# 0# s12 of
                            (# s13, c #) -> case indexDoubleX4As frozen 1# of
                              indexedAs -> case writeDoubleX4As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 96# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexFloatX16 #-}
indexFloatX16 :: ByteArray# -> Int# -> FloatX16#
indexFloatX16 array i = indexFloatX16Array# array i

{-# NOINLINE readFloatX16 #-}
readFloatX16 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, FloatX16# #)
readFloatX16 array i state = readFloatX16Array# array i state

{-# NOINLINE writeFloatX16 #-}
writeFloatX16 :: MutableByteArray# RealWorld -> Int# -> FloatX16# -> State# RealWorld -> State# RealWorld
writeFloatX16 array i value state = writeFloatX16Array# array i value state

{-# NOINLINE indexFloatX16As #-}
indexFloatX16As :: ByteArray# -> Int# -> FloatX16#
indexFloatX16As array i = indexFloatArrayAsFloatX16# array i

{-# NOINLINE readFloatX16As #-}
readFloatX16As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, FloatX16# #)
readFloatX16As array i state = readFloatArrayAsFloatX16# array i state

{-# NOINLINE writeFloatX16As #-}
writeFloatX16As :: MutableByteArray# RealWorld -> Int# -> FloatX16# -> State# RealWorld -> State# RealWorld
writeFloatX16As array i value state = writeFloatArrayAsFloatX16# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runFloatX16 #-}
runFloatX16 :: Int# -> Int#
runFloatX16 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readFloatX16 src 1# s4 of
          (# s5, ordinary #) -> case writeFloatX16 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readFloatX16As src 1# s7 of
                (# s8, scalar #) -> case writeFloatX16As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexFloatX16 frozen 1# of
                        indexed -> case writeFloatX16 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexFloatX16As frozen 1# of
                              indexedAs -> case writeFloatX16As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#

{-# NOINLINE indexDoubleX8 #-}
indexDoubleX8 :: ByteArray# -> Int# -> DoubleX8#
indexDoubleX8 array i = indexDoubleX8Array# array i

{-# NOINLINE readDoubleX8 #-}
readDoubleX8 :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, DoubleX8# #)
readDoubleX8 array i state = readDoubleX8Array# array i state

{-# NOINLINE writeDoubleX8 #-}
writeDoubleX8 :: MutableByteArray# RealWorld -> Int# -> DoubleX8# -> State# RealWorld -> State# RealWorld
writeDoubleX8 array i value state = writeDoubleX8Array# array i value state

{-# NOINLINE indexDoubleX8As #-}
indexDoubleX8As :: ByteArray# -> Int# -> DoubleX8#
indexDoubleX8As array i = indexDoubleArrayAsDoubleX8# array i

{-# NOINLINE readDoubleX8As #-}
readDoubleX8As :: MutableByteArray# RealWorld -> Int# -> State# RealWorld -> (# State# RealWorld, DoubleX8# #)
readDoubleX8As array i state = readDoubleArrayAsDoubleX8# array i state

{-# NOINLINE writeDoubleX8As #-}
writeDoubleX8As :: MutableByteArray# RealWorld -> Int# -> DoubleX8# -> State# RealWorld -> State# RealWorld
writeDoubleX8As array i value state = writeDoubleArrayAsDoubleX8# array i value state

-- Every read/index result is written and observed bytewise. Index 1
-- distinguishes vector-width indexing from matching-scalar indexing.
{-# NOINLINE runDoubleX8 #-}
runDoubleX8 :: Int# -> Int#
runDoubleX8 seed = case newByteArray# 192# realWorld# of
  (# s1, src #) -> case initialize src 0# 192# seed s1 of
    s2 -> case newByteArray# 192# s2 of
      (# s3, dst #) -> case setByteArray# dst 0# 192# 0# s3 of
        s4 -> case readDoubleX8 src 1# s4 of
          (# s5, ordinary #) -> case writeDoubleX8 dst 1# ordinary s5 of
            s6 -> case checksum dst 0# 192# 0# s6 of
              (# s7, a #) -> case readDoubleX8As src 1# s7 of
                (# s8, scalar #) -> case writeDoubleX8As dst 1# scalar s8 of
                  s9 -> case checksum dst 0# 192# 0# s9 of
                    (# s10, b #) -> case unsafeFreezeByteArray# src s10 of
                      (# s11, frozen #) -> case indexDoubleX8 frozen 1# of
                        indexed -> case writeDoubleX8 dst 2# indexed s11 of
                          s12 -> case checksum dst 0# 192# 0# s12 of
                            (# s13, c #) -> case indexDoubleX8As frozen 1# of
                              indexedAs -> case writeDoubleX8As dst 2# indexedAs s13 of
                                s14 -> case checksum dst 0# 192# 0# s14 of
                                  (# _, d #) -> a +# b *# 3# +# c *# 5# +# d *# 7#
