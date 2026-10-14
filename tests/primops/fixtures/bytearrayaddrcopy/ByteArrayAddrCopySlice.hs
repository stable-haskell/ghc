-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module ByteArrayAddrCopySlice
  ( toFrozen, toMutable, toPinned, toFull, toZero, toZeroEnd
  , fromHeap, fromPinned, fromStatic, fromStaticOff, fromZero, fromZeroEnd
  , toNegLen, toNegOff, toSrcOverrun, toDstOverrun, toPureDst, toStaticDst
  , toEndPastSrc, toEndPastDst, fromPureSrc, fromOverrun
  , fromDstOverrun, fromNegLen, fromEndPastDst
  ) where

import GHC.Exts

-- Entry-style differential workers for the W5 S3 slice
-- (copyByteArrayToAddr# + copyMutableByteArrayToAddr# +
-- copyAddrToByteArray#). Each worker allocates fresh arrays, copies via
-- the S3 rows, and folds sequenced reads into one Int# checksum. State
-- is threaded explicitly off realWorld#. All NOINLINE.
--
-- The thirteen negative workers are JVM-ONLY sites: GHC bounds are
-- unchecked natively (may crash), while the JVM must refuse per the
-- frozen S2/S3 copy-profile binding (native dests; STATIC incl NUL
-- lawful; PURE refused; closed/bounds refused; zero-len end-exact OK /
-- past-end refused; cross-owner lawful; sources snapshot under Pin, no
-- unlocked dest writes). They are never called by
-- ByteArrayAddrCopyEntry or ByteArrayAddrCopyNativeMain; runnable proof
-- is ByteArrayAddrCopyCheck plus the post-integration differential.
--
-- fromHeap, fromPinned, fromZero, and fromZeroEnd retain the native
-- source owner sarr for the ENTIRE continuation via keepAlive# (lifted
-- Int, unboxed after): GHC cannot move a pinned array but may scrap it
-- once dead, so sarr stays alive across the destination allocation and
-- every use of src. Every to* worker with an allocated destination
-- likewise retains darr across init, copy, and the final checksum. An
-- array used only as an object (never converted to Addr#) through its
-- final observation needs no keep.

-- Recursive byte-sum over [i, n) via sequenced Int8 Addr reads (signed).
-- Scrutinee is the raw Int# comparison (0# = False, _ = True): isTrue#
-- is an out-of-program ghc-internal call the JVM leg refuses.
{-# NOINLINE sumBytes #-}
sumBytes :: Addr# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
sumBytes addr i n s0 = case i >=# n of
  0# -> case readInt8OffAddr# addr i s0 of
    (# s1, b #) -> case sumBytes addr (i +# 1#) n s1 of
      (# s2, rest #) -> (# s2, int8ToInt# b +# rest #)
  _ -> (# s0, 0# #)

-- Recursive byte-sum over [i, n) via sequenced MutableByteArray reads.
{-# NOINLINE sumMBA #-}
sumMBA :: MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld
       -> (# State# RealWorld, Int# #)
sumMBA arr i n s0 = case i >=# n of
  0# -> case readInt8Array# arr i s0 of
    (# s1, b #) -> case sumMBA arr (i +# 1#) n s1 of
      (# s2, rest #) -> (# s2, int8ToInt# b +# rest #)
  _ -> (# s0, 0# #)

-- Zero [0, n) of a MutableByteArray (fresh arrays hold undefined bytes).
{-# NOINLINE zeroMBA #-}
zeroMBA :: MutableByteArray# RealWorld -> Int# -> Int# -> State# RealWorld
        -> State# RealWorld
zeroMBA arr i n s0 = case i >=# n of
  0# -> case writeWord8Array# arr i (wordToWord8# 0##) s0 of
    s1 -> zeroMBA arr (i +# 1#) n s1
  _ -> s0

-- Write 10,20,30,40 over [0, 4) of a MutableByteArray.
{-# NOINLINE init4 #-}
init4 :: MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld
init4 arr s0 = case writeWord8Array# arr 0# (wordToWord8# 10##) s0 of
  s1 -> case writeWord8Array# arr 1# (wordToWord8# 20##) s1 of
    s2 -> case writeWord8Array# arr 2# (wordToWord8# 30##) s2 of
      s3 -> case writeWord8Array# arr 3# (wordToWord8# 40##) s3 of
        s4 -> s4

-- Write 7,8,9,10 over [0, 4) of a MutableByteArray.
{-# NOINLINE initSrc #-}
initSrc :: MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld
initSrc arr s0 = case writeWord8Array# arr 0# (wordToWord8# 7##) s0 of
  s1 -> case writeWord8Array# arr 1# (wordToWord8# 8##) s1 of
    s2 -> case writeWord8Array# arr 2# (wordToWord8# 9##) s2 of
      s3 -> case writeWord8Array# arr 3# (wordToWord8# 10##) s3 of
        s4 -> s4

-- Zero [0, n) of a native span.
{-# NOINLINE initZero #-}
initZero :: Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
initZero addr i n s0 = case i >=# n of
  0# -> case writeInt8OffAddr# addr i (intToInt8# 0#) s0 of
    s1 -> initZero addr (i +# 1#) n s1
  _ -> s0

-- Frozen source [10,20,30,40], off 1 len 2, zeroed 4B dst => [20,30,0,0].
-- keepAlive# retains the destination owner darr across init, copy, and
-- the final checksum; the frozen source is used as an object.
{-# NOINLINE toFrozen #-}
toFrozen :: Int# -> Int#
toFrozen _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case keepAlive# darr s4 (toFrozenBody barr dst) of
            I# total -> total

{-# NOINLINE toFrozenBody #-}
toFrozenBody :: ByteArray# -> Addr# -> State# RealWorld -> Int
toFrozenBody barr dst s0 = case initZero dst 0# 4# s0 of
  s1 -> case copyByteArrayToAddr# barr 1# dst 2# s1 of
    s2 -> case sumBytes dst 0# 4# s2 of
      (# _, total #) -> I# total

-- Mutable source [10,20,30,40], off 1 len 2 => [20,30,0,0].
-- Retention shape mirrors toFrozen.
{-# NOINLINE toMutable #-}
toMutable :: Int# -> Int#
toMutable _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case newPinnedByteArray# 4# s2 of
      (# s3, darr #) -> case mutableByteArrayContents# darr of
        dst -> case keepAlive# darr s3 (toMutableBody marr dst) of
          I# total -> total

{-# NOINLINE toMutableBody #-}
toMutableBody :: MutableByteArray# RealWorld -> Addr# -> State# RealWorld -> Int
toMutableBody marr dst s0 = case initZero dst 0# 4# s0 of
  s1 -> case copyMutableByteArrayToAddr# marr 1# dst 2# s1 of
    s2 -> case sumBytes dst 0# 4# s2 of
      (# _, total #) -> I# total

-- Pinned mutable source [10,20,30,40], full copy => [10,20,30,40].
-- Retention shape mirrors toFrozen.
{-# NOINLINE toPinned #-}
toPinned :: Int# -> Int#
toPinned _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case newPinnedByteArray# 4# s2 of
      (# s3, darr #) -> case mutableByteArrayContents# darr of
        dst -> case keepAlive# darr s3 (toPinnedBody marr dst) of
          I# total -> total

{-# NOINLINE toPinnedBody #-}
toPinnedBody :: MutableByteArray# RealWorld -> Addr# -> State# RealWorld -> Int
toPinnedBody marr dst s0 = case initZero dst 0# 4# s0 of
  s1 -> case copyMutableByteArrayToAddr# marr 0# dst 4# s1 of
    s2 -> case sumBytes dst 0# 4# s2 of
      (# _, total #) -> I# total

-- Frozen full copy [10,20,30,40]; the full copy defines every dst byte.
-- Retention shape mirrors toFrozen.
{-# NOINLINE toFull #-}
toFull :: Int# -> Int#
toFull _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case keepAlive# darr s4 (toFullBody barr dst) of
            I# total -> total

{-# NOINLINE toFullBody #-}
toFullBody :: ByteArray# -> Addr# -> State# RealWorld -> Int
toFullBody barr dst s0 = case copyByteArrayToAddr# barr 0# dst 4# s0 of
  s1 -> case sumBytes dst 0# 4# s1 of
    (# _, total #) -> I# total

-- 9,9,9,9 background over [0, 4): fresh pinned arrays hold
-- undefined bytes natively, so zero-len arms need a defined dst.
{-# NOINLINE init9 #-}
init9 :: MutableByteArray# RealWorld -> State# RealWorld -> State# RealWorld
init9 arr s0 = case writeWord8Array# arr 0# (wordToWord8# 9##) s0 of
  s1 -> case writeWord8Array# arr 1# (wordToWord8# 9##) s1 of
    s2 -> case writeWord8Array# arr 2# (wordToWord8# 9##) s2 of
      s3 -> case writeWord8Array# arr 3# (wordToWord8# 9##) s3 of
        s4 -> s4

-- len==0 in-span: dst keeps its 9,9,9,9 background (sum 36).
-- Retention shape mirrors toFrozen.
{-# NOINLINE toZero #-}
toZero :: Int# -> Int#
toZero _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case init9 darr s4 of
          s5 -> case mutableByteArrayContents# darr of
            dst -> case keepAlive# darr s5 (toZeroBody barr dst) of
              I# total -> total

{-# NOINLINE toZeroBody #-}
toZeroBody :: ByteArray# -> Addr# -> State# RealWorld -> Int
toZeroBody barr dst s0 =
  case copyByteArrayToAddr# barr 1# (plusAddr# dst 1#) 0# s0 of
    s1 -> case sumBytes dst 0# 4# s1 of
      (# _, total #) -> I# total

-- len==0 end-exact (srcOff 4, dst+4): dst keeps 9,9,9,9 (sum 36).
-- Retention shape mirrors toFrozen.
{-# NOINLINE toZeroEnd #-}
toZeroEnd :: Int# -> Int#
toZeroEnd _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case init9 darr s4 of
          s5 -> case mutableByteArrayContents# darr of
            dst -> case keepAlive# darr s5 (toZeroEndBody barr dst) of
              I# total -> total

{-# NOINLINE toZeroEndBody #-}
toZeroEndBody :: ByteArray# -> Addr# -> State# RealWorld -> Int
toZeroEndBody barr dst s0 =
  case copyByteArrayToAddr# barr 4# (plusAddr# dst 4#) 0# s0 of
    s1 -> case sumBytes dst 0# 4# s1 of
      (# _, total #) -> I# total

-- Native src [7,8,9,10] into heap dst at off 1 len 2 => [0,7,8,0]
-- (the primop takes no src offset: bytes come from the Addr# base).
-- keepAlive# retains sarr across the destination allocation and the
-- whole body (init, copy, checksum).
{-# NOINLINE fromHeap #-}
fromHeap :: Int# -> Int#
fromHeap _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case keepAlive# sarr s2 (fromHeapRest src) of
        I# total -> total

{-# NOINLINE fromHeapRest #-}
fromHeapRest :: Addr# -> State# RealWorld -> Int
fromHeapRest src s0 = case newByteArray# 4# s0 of
  (# s1, darr #) -> case zeroMBA darr 0# 4# s1 of
    s2 -> case copyAddrToByteArray# src darr 1# 2# s2 of
      s3 -> case sumMBA darr 0# 4# s3 of
        (# _, total #) -> I# total

-- Native src into pinned dst, full copy => [7,8,9,10].
-- Retention shape mirrors fromHeap (keepAlive# over sarr for the
-- entire continuation).
{-# NOINLINE fromPinned #-}
fromPinned :: Int# -> Int#
fromPinned _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case keepAlive# sarr s2 (fromPinnedRest src) of
        I# total -> total

{-# NOINLINE fromPinnedRest #-}
fromPinnedRest :: Addr# -> State# RealWorld -> Int
fromPinnedRest src s0 = case newPinnedByteArray# 4# s0 of
  (# s1, darr #) -> case zeroMBA darr 0# 4# s1 of
    s2 -> case copyAddrToByteArray# src darr 0# 4# s2 of
      s3 -> case sumMBA darr 0# 4# s3 of
        (# _, total #) -> I# total

-- STATIC src "ab"# len 3 into zeroed dst => [97,98,0,0].
{-# NOINLINE fromStatic #-}
fromStatic :: Int# -> Int#
fromStatic _ = case newByteArray# 4# realWorld# of
  (# s1, darr #) -> case zeroMBA darr 0# 4# s1 of
    s2 -> case copyAddrToByteArray# "ab"# darr 0# 3# s2 of
      s3 -> case sumMBA darr 0# 4# s3 of
        (# _, total #) -> total

-- STATIC src "ab"#+1 len 2 into zeroed dst => [98,0,0,0].
{-# NOINLINE fromStaticOff #-}
fromStaticOff :: Int# -> Int#
fromStaticOff _ = case newByteArray# 4# realWorld# of
  (# s1, darr #) -> case zeroMBA darr 0# 4# s1 of
    s2 -> case copyAddrToByteArray# (plusAddr# "ab"# 1#) darr 0# 2# s2 of
      s3 -> case sumMBA darr 0# 4# s3 of
        (# _, total #) -> total

-- fromAddr len==0 in-span: dst keeps the zero background (sum 0).
-- Retention shape mirrors fromHeap (keepAlive# over sarr for the
-- entire continuation; the destination stays object-observed).
{-# NOINLINE fromZero #-}
fromZero :: Int# -> Int#
fromZero _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case keepAlive# sarr s2 (fromZeroRest src) of
        I# total -> total

{-# NOINLINE fromZeroRest #-}
fromZeroRest :: Addr# -> State# RealWorld -> Int
fromZeroRest src s0 = case newByteArray# 4# s0 of
  (# s1, darr #) -> case zeroMBA darr 0# 4# s1 of
    s2 -> case copyAddrToByteArray# (plusAddr# src 1#) darr 1# 0# s2 of
      s3 -> case sumMBA darr 0# 4# s3 of
        (# _, total #) -> I# total

-- fromAddr len==0 end-exact: dst keeps the zero background (sum 0).
-- Retention shape mirrors fromHeap (keepAlive# over sarr for the
-- entire continuation; the destination stays object-observed).
{-# NOINLINE fromZeroEnd #-}
fromZeroEnd :: Int# -> Int#
fromZeroEnd _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case keepAlive# sarr s2 (fromZeroEndRest src) of
        I# total -> total

{-# NOINLINE fromZeroEndRest #-}
fromZeroEndRest :: Addr# -> State# RealWorld -> Int
fromZeroEndRest src s0 = case newByteArray# 4# s0 of
  (# s1, darr #) -> case zeroMBA darr 0# 4# s1 of
    s2 -> case copyAddrToByteArray# (plusAddr# src 4#) darr 4# 0# s2 of
      s3 -> case sumMBA darr 0# 4# s3 of
        (# _, total #) -> I# total

-- JVM-ONLY: toAddr negative length must refuse.
-- Dummy Int# parameter: GHC forbids top-level unlifted bindings (GHC-48099).
{-# NOINLINE toNegLen #-}
toNegLen :: Int# -> Int#
toNegLen _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case copyByteArrayToAddr# barr 0# dst (0# -# 1#) s4 of
            s5 -> case sumBytes dst 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: toAddr negative source offset must refuse.
{-# NOINLINE toNegOff #-}
toNegOff :: Int# -> Int#
toNegOff _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case copyByteArrayToAddr# barr (0# -# 1#) dst 1# s4 of
            s5 -> case sumBytes dst 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: toAddr source range overruns (off 3 len 2 of 4).
{-# NOINLINE toSrcOverrun #-}
toSrcOverrun :: Int# -> Int#
toSrcOverrun _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case copyByteArrayToAddr# barr 3# dst 2# s4 of
            s5 -> case sumBytes dst 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: toAddr destination range overruns (dst+3 len 2 of 4).
{-# NOINLINE toDstOverrun #-}
toDstOverrun :: Int# -> Int#
toDstOverrun _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case copyByteArrayToAddr# barr 0# (plusAddr# dst 3#) 2# s4 of
            s5 -> case sumBytes dst 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: toAddr PURE destination (nullAddr#) must refuse.
{-# NOINLINE toPureDst #-}
toPureDst :: Int# -> Int#
toPureDst _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case copyByteArrayToAddr# barr 0# nullAddr# 1# s3 of
        s4 -> case sumMBA marr 0# 4# s4 of
          (# _, total #) -> total

-- JVM-ONLY: toAddr STATIC destination (immutable literal) must refuse.
{-# NOINLINE toStaticDst #-}
toStaticDst :: Int# -> Int#
toStaticDst _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case copyByteArrayToAddr# barr 0# "ab"# 1# s3 of
        s4 -> case sumMBA marr 0# 4# s4 of
          (# _, total #) -> total

-- JVM-ONLY: toAddr len==0 with the source past the end (off 5) refuses.
{-# NOINLINE toEndPastSrc #-}
toEndPastSrc :: Int# -> Int#
toEndPastSrc _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case copyByteArrayToAddr# barr 5# dst 0# s4 of
            s5 -> case sumBytes dst 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: toAddr len==0 with the destination past the end refuses.
{-# NOINLINE toEndPastDst #-}
toEndPastDst :: Int# -> Int#
toEndPastDst _ = case newByteArray# 4# realWorld# of
  (# s1, marr #) -> case init4 marr s1 of
    s2 -> case unsafeFreezeByteArray# marr s2 of
      (# s3, barr #) -> case newPinnedByteArray# 4# s3 of
        (# s4, darr #) -> case mutableByteArrayContents# darr of
          dst -> case copyByteArrayToAddr# barr 0# (plusAddr# dst 5#) 0# s4 of
            s5 -> case sumBytes dst 0# 4# s5 of
              (# _, total #) -> total

-- NOTE: a frozen-destination refusal is unobservable from well-typed
-- Haskell (copyAddrToByteArray# takes MutableByteArray#), so it has no
-- fixture worker; ByteArrayAddrCopyCheck pins it directly.

-- JVM-ONLY: fromAddr PURE source (nullAddr#) must refuse.
{-# NOINLINE fromPureSrc #-}
fromPureSrc :: Int# -> Int#
fromPureSrc _ = case newByteArray# 4# realWorld# of
  (# s1, darr #) -> case zeroMBA darr 0# 4# s1 of
    s2 -> case copyAddrToByteArray# nullAddr# darr 0# 1# s2 of
      s3 -> case sumMBA darr 0# 4# s3 of
        (# _, total #) -> total

-- JVM-ONLY: fromAddr source range overruns (src+3 len 2 of 4).
{-# NOINLINE fromOverrun #-}
fromOverrun :: Int# -> Int#
fromOverrun _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case newByteArray# 4# s2 of
        (# s3, darr #) -> case zeroMBA darr 0# 4# s3 of
          s4 -> case copyAddrToByteArray# (plusAddr# src 3#) darr 0# 2# s4 of
            s5 -> case sumMBA darr 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: fromAddr destination range overruns (off 3 len 2 of 4).
{-# NOINLINE fromDstOverrun #-}
fromDstOverrun :: Int# -> Int#
fromDstOverrun _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case newByteArray# 4# s2 of
        (# s3, darr #) -> case zeroMBA darr 0# 4# s3 of
          s4 -> case copyAddrToByteArray# src darr 3# 2# s4 of
            s5 -> case sumMBA darr 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: fromAddr negative length must refuse.
{-# NOINLINE fromNegLen #-}
fromNegLen :: Int# -> Int#
fromNegLen _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case newByteArray# 4# s2 of
        (# s3, darr #) -> case zeroMBA darr 0# 4# s3 of
          s4 -> case copyAddrToByteArray# src darr 0# (0# -# 1#) s4 of
            s5 -> case sumMBA darr 0# 4# s5 of
              (# _, total #) -> total

-- JVM-ONLY: fromAddr len==0 with the destination past the end refuses.
{-# NOINLINE fromEndPastDst #-}
fromEndPastDst :: Int# -> Int#
fromEndPastDst _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case initSrc sarr s1 of
    s2 -> case mutableByteArrayContents# sarr of
      src -> case newByteArray# 4# s2 of
        (# s3, darr #) -> case zeroMBA darr 0# 4# s3 of
          s4 -> case copyAddrToByteArray# src darr 5# 0# s4 of
            s5 -> case sumMBA darr 0# 4# s5 of
              (# _, total #) -> total
