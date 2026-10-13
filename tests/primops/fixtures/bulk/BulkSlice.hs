-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module BulkSlice
  ( fillFull, fillPart, fillZero, fillUnal, fillAgree, fillBig
  , negLen, overrun, lenMax, endPast
  ) where

import GHC.Exts

-- Entry-style differential workers for the B1 BULK slice
-- (setAddrRange# only). Each worker allocates a fresh pinned array,
-- fills via setAddrRange# (dst, len, byte order per the pinned vendor
-- comment "setAddrRange# dest len c"), and folds sequenced Int8 reads
-- into one Int# checksum. State is threaded explicitly off realWorld#.
-- All NOINLINE.
--
-- The four negative workers (negLen, overrun, lenMax, endPast) are
-- JVM-ONLY sites: GHC bounds are unchecked natively (may crash), while
-- the JVM must refuse per F-B1. They are never called by BulkEntry or
-- BulkNativeMain; runnable proof is BulkFillCheck plus the
-- post-integration differential.

-- Recursive byte-sum over [i, n) via sequenced Int8 reads (signed).
-- Scrutinee is the raw Int# comparison (0# = False, _ = True): isTrue#
-- is an out-of-program ghc-internal call the JVM leg refuses.
{-# NOINLINE sumBytes #-}
sumBytes :: Addr# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
sumBytes addr i n s0 = case i >=# n of
  0# -> case readInt8OffAddr# addr i s0 of
    (# s1, b #) -> case sumBytes addr (i +# 1#) n s1 of
      (# s2, rest #) -> (# s2, int8ToInt# b +# rest #)
  _ -> (# s0, 0# #)

-- Recursive byte-sum over [i, n) via pure Word8 indexes (unsigned).
{-# NOINLINE sumIdx #-}
sumIdx :: Addr# -> Int# -> Int# -> Int#
sumIdx addr i n = case i >=# n of
  0# -> word2Int# (word8ToWord# (indexWord8OffAddr# addr i))
          +# sumIdx addr (i +# 1#) n
  _ -> 0#

-- Fill a fresh 32-byte array fully with the byte; checksum all 32 reads.
{-# NOINLINE fillFull #-}
fillFull :: Int# -> Int#
fillFull byte = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr 32# byte s1 of
      s2 -> case sumBytes addr 0# 32# s2 of
        (# _, total #) -> total

-- 64-byte array with a 0x5A background; fill [off, off+len) with the
-- byte through a plusAddr# destination; checksum all 64 reads, so both
-- the filled range and the untouched neighbors are value-visible.
{-# NOINLINE fillPart #-}
fillPart :: Int# -> Int# -> Int# -> Int#
fillPart off len byte = case newPinnedByteArray# 64# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr 64# 0x5A# s1 of
      s2 -> case setAddrRange# (plusAddr# addr off) len byte s2 of
        s3 -> case sumBytes addr 0# 64# s3 of
          (# _, total #) -> total

-- len==0 fill at off over a 0xA5 background; the checksum must equal
-- the untouched background. Both the in-span and the end-exact
-- destination are legal (no bytes change either way).
{-# NOINLINE fillZero #-}
fillZero :: Int# -> Int#
fillZero off = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr 32# 0xA5# s1 of
      s2 -> case setAddrRange# (plusAddr# addr off) 0# 0# s2 of
        s3 -> case sumBytes addr 0# 32# s3 of
          (# _, total #) -> total

-- Unaligned destination (base+1), len 5, over a zero background.
{-# NOINLINE fillUnal #-}
fillUnal :: Int# -> Int#
fillUnal byte = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr 32# 0# s1 of
      s2 -> case setAddrRange# (plusAddr# addr 1#) 5# byte s2 of
        s3 -> case sumBytes addr 0# 32# s3 of
          (# _, total #) -> total

-- Read/index agreement: the fill byte stays below 0x80 so signed and
-- unsigned readings agree; both sums fold into the total and any skew
-- changes it.
{-# NOINLINE fillAgree #-}
fillAgree :: Int# -> Int#
fillAgree byte = case newPinnedByteArray# 16# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr 16# byte s1 of
      s2 -> case sumBytes addr 0# 16# s2 of
        (# _, total #) -> total +# sumIdx addr 0# 16#

-- 256-byte full fill; checksum all 256 reads.
{-# NOINLINE fillBig #-}
fillBig :: Int# -> Int#
fillBig byte = case newPinnedByteArray# 256# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr 256# byte s1 of
      s2 -> case sumBytes addr 0# 256# s2 of
        (# _, total #) -> total

-- JVM-ONLY: negative length must refuse (len<0 -> IndexOutOfBounds).
-- Dummy Int# parameter: GHC forbids top-level unlifted bindings (GHC-48099).
{-# NOINLINE negLen #-}
negLen :: Int# -> Int#
negLen _ = case newPinnedByteArray# 16# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr (0# -# 1#) 0x41# s1 of
      s2 -> case sumBytes addr 0# 16# s2 of
        (# _, total #) -> total

-- JVM-ONLY: dst+len overruns the 32-byte span (bytes 24..39).
{-# NOINLINE overrun #-}
overrun :: Int# -> Int#
overrun _ = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# (plusAddr# addr 24#) 16# 0x41# s1 of
      s2 -> case sumBytes addr 0# 32# s2 of
        (# _, total #) -> total

-- JVM-ONLY: huge length adjacent to token+len overflow (span fault).
{-# NOINLINE lenMax #-}
lenMax :: Int# -> Int#
lenMax _ = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# addr 9223372036854775807# 0x41# s1 of
      s2 -> case sumBytes addr 0# 32# s2 of
        (# _, total #) -> total

-- JVM-ONLY: len==0 with the destination past the end (base+33 of a
-- 32-byte span) must refuse: the base must be in-span-or-end-exact.
{-# NOINLINE endPast #-}
endPast :: Int# -> Int#
endPast _ = case newPinnedByteArray# 32# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case setAddrRange# (plusAddr# addr 33#) 0# 0# s1 of
      s2 -> case sumBytes addr 0# 32# s2 of
        (# _, total #) -> total
