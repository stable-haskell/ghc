-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module AddrCopySlice
  ( copyFwd, copyBwd, copyTouch, copySelf, copyDisjoint, copyNonOverlap
  , copyStatic, copyStaticOff, copyStaticNul, copyZero, copyZeroEnd, copyBig
  , negLen, srcOverrun, dstOverrun, pureSrc, pureDst, staticDst
  , endPastSrc, endPastDst, staticOverrun
  ) where

import GHC.Exts

-- Entry-style differential workers for the W5 S2 slice
-- (copyAddrToAddr# + copyAddrToAddrNonOverlapping#). Each worker allocates
-- fresh pinned arrays, copies via the S2 rows (src, dst, len order per the
-- pinned vendor comment "copyAddrToAddr# src dest len"), and folds
-- sequenced Int8 reads into one Int# checksum. State is threaded
-- explicitly off realWorld#. All NOINLINE.
--
-- The nine negative workers are JVM-ONLY sites: GHC bounds are unchecked
-- natively (may crash), while the JVM must refuse per the frozen S2/S3
-- copy-profile binding (native dests; STATIC incl NUL lawful; PURE
-- refused; closed/bounds refused; zero-len end-exact OK / past-end
-- refused; cross-owner lawful; both rows overlap-correct). They are never
-- called by AddrCopyEntry or AddrCopyNativeMain; runnable proof is
-- AddrCopyCheck plus the post-integration differential.
--
-- Every positive worker retains its raw-pointer owner(s) for the
-- ENTIRE continuation via keepAlive# (each site returns a lifted Int,
-- unboxed after): GHC cannot move a pinned array but may scrap it once
-- dead, and safe points exist even without further allocation, so each
-- owner stays alive across every pointer use (init, copy, checksum).
-- The three two-allocation workers (copyDisjoint, copyNonOverlap,
-- copyBig) nest the keeps (source across the second allocation, then
-- destination across the body); single-allocation workers wrap the
-- whole body in one keep.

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

-- Write the sequence 1..n over [0, n) (values stay below 0x80).
{-# NOINLINE initSeq #-}
initSeq :: Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
initSeq addr i n s0 = case i >=# n of
  0# -> case writeInt8OffAddr# addr i (intToInt8# (i +# 1#)) s0 of
    s1 -> initSeq addr (i +# 1#) n s1
  _ -> s0

-- Zero [0, n): fresh pinned arrays hold undefined bytes natively.
{-# NOINLINE initZero #-}
initZero :: Addr# -> Int# -> Int# -> State# RealWorld -> State# RealWorld
initZero addr i n s0 = case i >=# n of
  0# -> case writeInt8OffAddr# addr i (intToInt8# 0#) s0 of
    s1 -> initZero addr (i +# 1#) n s1
  _ -> s0

-- Forward overlap (memmove): [1..8], p -> p+2 len 6 => [1,2,1,2,3,4,5,6].
-- keepAlive# retains arr across init, copy, and the final checksum.
{-# NOINLINE copyFwd #-}
copyFwd :: Int# -> Int#
copyFwd _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case keepAlive# arr s1 (copyFwdBody addr) of
      I# total -> total

{-# NOINLINE copyFwdBody #-}
copyFwdBody :: Addr# -> State# RealWorld -> Int
copyFwdBody addr s0 = case initSeq addr 0# 8# s0 of
  s1 -> case copyAddrToAddr# addr (plusAddr# addr 2#) 6# s1 of
    s2 -> case sumBytes addr 0# 8# s2 of
      (# _, total #) -> I# total

-- Backward overlap: [1..8], p+2 -> p len 6 => [3,4,5,6,7,8,7,8].
-- Retention shape mirrors copyFwd.
{-# NOINLINE copyBwd #-}
copyBwd :: Int# -> Int#
copyBwd _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case keepAlive# arr s1 (copyBwdBody addr) of
      I# total -> total

{-# NOINLINE copyBwdBody #-}
copyBwdBody :: Addr# -> State# RealWorld -> Int
copyBwdBody addr s0 = case initSeq addr 0# 8# s0 of
  s1 -> case copyAddrToAddr# (plusAddr# addr 2#) addr 6# s1 of
    s2 -> case sumBytes addr 0# 8# s2 of
      (# _, total #) -> I# total

-- Touching spans: [1..8], p -> p+4 len 4 => [1,2,3,4,1,2,3,4].
-- Retention shape mirrors copyFwd.
{-# NOINLINE copyTouch #-}
copyTouch :: Int# -> Int#
copyTouch _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case keepAlive# arr s1 (copyTouchBody addr) of
      I# total -> total

{-# NOINLINE copyTouchBody #-}
copyTouchBody :: Addr# -> State# RealWorld -> Int
copyTouchBody addr s0 = case initSeq addr 0# 8# s0 of
  s1 -> case copyAddrToAddr# addr (plusAddr# addr 4#) 4# s1 of
    s2 -> case sumBytes addr 0# 8# s2 of
      (# _, total #) -> I# total

-- Self copy: p -> p len 8 leaves [1..8] unchanged.
-- Retention shape mirrors copyFwd.
{-# NOINLINE copySelf #-}
copySelf :: Int# -> Int#
copySelf _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case keepAlive# arr s1 (copySelfBody addr) of
      I# total -> total

{-# NOINLINE copySelfBody #-}
copySelfBody :: Addr# -> State# RealWorld -> Int
copySelfBody addr s0 = case initSeq addr 0# 8# s0 of
  s1 -> case copyAddrToAddr# addr addr 8# s1 of
    s2 -> case sumBytes addr 0# 8# s2 of
      (# _, total #) -> I# total

-- Cross-owner: src [1,2,3,4] into a zeroed 4-byte dst; both checksums
-- fold into the total so a dropped src read or dst write changes it.
-- The outer keepAlive# retains sarr across the second allocation and
-- the whole body; the inner one retains darr across the body.
{-# NOINLINE copyDisjoint #-}
copyDisjoint :: Int# -> Int#
copyDisjoint _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, sarr #) -> case mutableByteArrayContents# sarr of
    src -> case keepAlive# sarr s1 (copyDisjointRest src) of
      I# total -> total

{-# NOINLINE copyDisjointRest #-}
copyDisjointRest :: Addr# -> State# RealWorld -> Int
copyDisjointRest src s0 = case newPinnedByteArray# 4# s0 of
  (# s1, darr #) -> case mutableByteArrayContents# darr of
    dst -> keepAlive# darr s1 (copyDisjointBody src dst)

{-# NOINLINE copyDisjointBody #-}
copyDisjointBody :: Addr# -> Addr# -> State# RealWorld -> Int
copyDisjointBody src dst s0 =
  case initSeq src 0# 4# s0 of
    s1 -> case initZero dst 0# 4# s1 of
      s2 -> case copyAddrToAddr# src dst 4# s2 of
        s3 -> case sumBytes src 0# 4# s3 of
          (# s4, ssum #) -> case sumBytes dst 0# 4# s4 of
            (# _, dsum #) -> I# (ssum +# dsum)

-- NonOverlapping row over disjoint owners: src [1..8] into zeroed dst.
-- Retention shape mirrors copyDisjoint (nested keepAlive# over both
-- owners for the entire continuation).
{-# NOINLINE copyNonOverlap #-}
copyNonOverlap :: Int# -> Int#
copyNonOverlap _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, sarr #) -> case mutableByteArrayContents# sarr of
    src -> case keepAlive# sarr s1 (copyNonOverlapRest src) of
      I# total -> total

{-# NOINLINE copyNonOverlapRest #-}
copyNonOverlapRest :: Addr# -> State# RealWorld -> Int
copyNonOverlapRest src s0 = case newPinnedByteArray# 8# s0 of
  (# s1, darr #) -> case mutableByteArrayContents# darr of
    dst -> keepAlive# darr s1 (copyNonOverlapBody src dst)

{-# NOINLINE copyNonOverlapBody #-}
copyNonOverlapBody :: Addr# -> Addr# -> State# RealWorld -> Int
copyNonOverlapBody src dst s0 =
  case initSeq src 0# 8# s0 of
    s1 -> case initZero dst 0# 8# s1 of
      s2 -> case copyAddrToAddrNonOverlapping# src dst 8# s2 of
        s3 -> case sumBytes dst 0# 8# s3 of
          (# _, total #) -> I# total

-- STATIC source incl NUL: "ab"# len 3 into zeroed dst => [97,98,0,0].
-- Retention shape mirrors copyFwd (the destination owner is kept; the
-- STATIC source has no owner).
{-# NOINLINE copyStatic #-}
copyStatic :: Int# -> Int#
copyStatic _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    dst -> case keepAlive# arr s1 (copyStaticBody dst) of
      I# total -> total

{-# NOINLINE copyStaticBody #-}
copyStaticBody :: Addr# -> State# RealWorld -> Int
copyStaticBody dst s0 = case initZero dst 0# 4# s0 of
  s1 -> case copyAddrToAddr# "ab"# dst 3# s1 of
    s2 -> case sumBytes dst 0# 4# s2 of
      (# _, total #) -> I# total

-- STATIC offset source: "ab"#+1 len 2 => [98,0].
-- Retention shape mirrors copyStatic.
{-# NOINLINE copyStaticOff #-}
copyStaticOff :: Int# -> Int#
copyStaticOff _ = case newPinnedByteArray# 2# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    dst -> case keepAlive# arr s1 (copyStaticOffBody dst) of
      I# total -> total

{-# NOINLINE copyStaticOffBody #-}
copyStaticOffBody :: Addr# -> State# RealWorld -> Int
copyStaticOffBody dst s0 = case initZero dst 0# 2# s0 of
  s1 -> case copyAddrToAddr# (plusAddr# "ab"# 1#) dst 2# s1 of
    s2 -> case sumBytes dst 0# 2# s2 of
      (# _, total #) -> I# total

-- NUL-only STATIC read: "ab"#+2 len 1 => [0].
-- Retention shape mirrors copyStatic.
{-# NOINLINE copyStaticNul #-}
copyStaticNul :: Int# -> Int#
copyStaticNul _ = case newPinnedByteArray# 1# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    dst -> case keepAlive# arr s1 (copyStaticNulBody dst) of
      I# total -> total

{-# NOINLINE copyStaticNulBody #-}
copyStaticNulBody :: Addr# -> State# RealWorld -> Int
copyStaticNulBody dst s0 =
  case copyAddrToAddr# (plusAddr# "ab"# 2#) dst 1# s0 of
    s1 -> case sumBytes dst 0# 1# s1 of
      (# _, total #) -> I# total

-- len==0 in-span over [1..8]: checksum equals the untouched pattern.
-- Retention shape mirrors copyFwd.
{-# NOINLINE copyZero #-}
copyZero :: Int# -> Int#
copyZero _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case keepAlive# arr s1 (copyZeroBody addr) of
      I# total -> total

{-# NOINLINE copyZeroBody #-}
copyZeroBody :: Addr# -> State# RealWorld -> Int
copyZeroBody addr s0 = case initSeq addr 0# 8# s0 of
  s1 -> case copyAddrToAddr# (plusAddr# addr 3#) (plusAddr# addr 5#) 0# s1 of
    s2 -> case sumBytes addr 0# 8# s2 of
      (# _, total #) -> I# total

-- len==0 end-exact (p+8 both lanes): checksum equals [1..8].
-- Retention shape mirrors copyFwd.
{-# NOINLINE copyZeroEnd #-}
copyZeroEnd :: Int# -> Int#
copyZeroEnd _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case keepAlive# arr s1 (copyZeroEndBody addr) of
      I# total -> total

{-# NOINLINE copyZeroEndBody #-}
copyZeroEndBody :: Addr# -> State# RealWorld -> Int
copyZeroEndBody addr s0 = case initSeq addr 0# 8# s0 of
  s1 -> case copyAddrToAddr# (plusAddr# addr 8#) (plusAddr# addr 8#) 0# s1 of
    s2 -> case sumBytes addr 0# 8# s2 of
      (# _, total #) -> I# total

-- 256-byte disjoint copy via the NonOverlapping row.
-- Retention shape mirrors copyDisjoint (nested keepAlive# over both
-- owners for the entire continuation).
{-# NOINLINE copyBig #-}
copyBig :: Int# -> Int#
copyBig _ = case newPinnedByteArray# 256# realWorld# of
  (# s1, sarr #) -> case mutableByteArrayContents# sarr of
    src -> case keepAlive# sarr s1 (copyBigRest src) of
      I# total -> total

{-# NOINLINE copyBigRest #-}
copyBigRest :: Addr# -> State# RealWorld -> Int
copyBigRest src s0 = case newPinnedByteArray# 256# s0 of
  (# s1, darr #) -> case mutableByteArrayContents# darr of
    dst -> keepAlive# darr s1 (copyBigBody src dst)

{-# NOINLINE copyBigBody #-}
copyBigBody :: Addr# -> Addr# -> State# RealWorld -> Int
copyBigBody src dst s0 =
  case initSeq src 0# 256# s0 of
    s1 -> case initZero dst 0# 256# s1 of
      s2 -> case copyAddrToAddrNonOverlapping# src dst 256# s2 of
        s3 -> case sumBytes dst 0# 256# s3 of
          (# _, total #) -> I# total

-- JVM-ONLY: negative length must refuse.
-- Dummy Int# parameter: GHC forbids top-level unlifted bindings (GHC-48099).
{-# NOINLINE negLen #-}
negLen :: Int# -> Int#
negLen _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# addr addr (0# -# 1#) s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: src range overruns the 8-byte span (bytes 6..9).
{-# NOINLINE srcOverrun #-}
srcOverrun :: Int# -> Int#
srcOverrun _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# (plusAddr# addr 6#) addr 4# s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: dst range overruns the 8-byte span.
{-# NOINLINE dstOverrun #-}
dstOverrun :: Int# -> Int#
dstOverrun _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# addr (plusAddr# addr 6#) 4# s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: PURE source (nullAddr#) must refuse.
{-# NOINLINE pureSrc #-}
pureSrc :: Int# -> Int#
pureSrc _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# nullAddr# addr 1# s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: PURE destination (nullAddr#) must refuse.
{-# NOINLINE pureDst #-}
pureDst :: Int# -> Int#
pureDst _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# addr nullAddr# 1# s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: STATIC destination (immutable literal) must refuse.
{-# NOINLINE staticDst #-}
staticDst :: Int# -> Int#
staticDst _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# addr "ab"# 1# s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: len==0 with the source past the end (p+9 of 8) refuses.
{-# NOINLINE endPastSrc #-}
endPastSrc :: Int# -> Int#
endPastSrc _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# (plusAddr# addr 9#) addr 0# s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: len==0 with the destination past the end (p+9 of 8) refuses.
{-# NOINLINE endPastDst #-}
endPastDst :: Int# -> Int#
endPastDst _ = case newPinnedByteArray# 8# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# addr (plusAddr# addr 9#) 0# s1 of
      s2 -> case sumBytes addr 0# 8# s2 of
        (# _, total #) -> total

-- JVM-ONLY: STATIC source overruns payload+NUL ("ab"# len 4) refuses.
{-# NOINLINE staticOverrun #-}
staticOverrun :: Int# -> Int#
staticOverrun _ = case newPinnedByteArray# 4# realWorld# of
  (# s1, arr #) -> case mutableByteArrayContents# arr of
    addr -> case copyAddrToAddr# "ab"# addr 4# s1 of
      s2 -> case sumBytes addr 0# 4# s2 of
        (# _, total #) -> total
