-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Per-byte exact differential corpus for the six generic OffAddr vector
-- templates (@indexOffAddr#@, @readOffAddr#@, @writeOffAddr#@,
-- @indexOffAddrAs#@, @readOffAddrAs#@, @writeOffAddrAs#@; pinned
-- @primops/vendor/primops.txt.pp@ @VecIndexOffAddrOp@,
-- @VecReadOffAddrOp@, @VecWriteOffAddrOp@, @VecIndexScalarOffAddrOp@,
-- @VecReadScalarOffAddrOp@, @VecWriteScalarOffAddrOp@ over
-- @ALL_VECTOR_TYPES@).
--
-- Status: wired-unproven. Same staged RTS seam as @VecOffAddrEntry@
-- (@ghcjvm.rts.VecOffAddrOps@, all six legs, all 30 @VecCarrier.Kind@
-- shapes); emitter/Spec/family/Loader/ABI registration for the 180
-- concrete names is Main-owned and pending. This fixture routes only
-- through the normal febuild path once that registration lands.
-- Authoritative runtime is Main @jvm/rts/src/ghcjvm/rts/VecOffAddrOps.java@
-- as read at authoring time (ordinary indices scale by the full vector
-- width, @As@ indices by the scalar element width, little-endian lane
-- order, overflow-checked scaling, pure @index*@ issues the same load as
-- @read*@). The STRUCT-line hash cited by the Slice lineage header is
-- stale by coordinator warning and no assumption is imported from it.
--
-- Shape: @Int# -> Int#@ (the @VecOffAddrEntry@ pattern). Arms 0-239 are
-- 30 shapes x 8 byte probes (@arm = 8k + p@, shape @k@ in
-- @VecCarrier.Kind@ declaration order, probe @p@ below); row 240 pins the
-- default arm (-1). Every arm returns exactly one witness byte as an
-- unsigned @Int#@ (0-255): no checksum, no fold, no aggregate. (The
-- existing @VecOffAddrEntry@ position-weighted checksum and the Slice
-- fold4 aggregates are NOT per-byte and cannot localize a short write, a
-- mis-scaled span, or a clobbered guard byte.)
--
-- Every shape worker allocates a fresh 3B source buffer seeded with the
-- shared raw-byte corpus and a fresh zeroed (3B+8) destination buffer,
-- then runs the same four-transfer sequence as @VecOffAddrEntry@
-- (ordinary read at index 1 written at index 1, @As@ read at index 1
-- written at index 1, ordinary index at index 1 written at index 2, @As@
-- index at index 1 written at index 2), capturing one destination byte
-- after each write and reading four final bytes. Probe @p@ selects:
--
--   p0  dst[2B-1]   captured after the ordinary read/write (last byte)
--   p1  dst[S+B-1]  captured after the @As@ read/write (last byte)
--   p2  dst[3B-1]   captured after the ordinary index/write (exact end)
--   p3  dst[2S+B-1] captured after the @As@ index/write (last byte)
--   p4  dst[B]      final overwrite-chain byte (@As@-scaled witness)
--   p5  dst[2B]     final byte of the ordinary index span (stable)
--   p6  dst[0]      leading guard (never written, must be 0)
--   p7  dst[3B]     trailing guard (never written, must be 0)
--
-- Closed forms over the seeded source image @fill@: p0 = p2 =
-- @fill(2B-1)@, p1 = p3 = @fill(S+B-1)@ (read/index agreement, F-P1),
-- p4 = @fill(B-S)@, p5 = @fill(B)@, p6 = p7 = 0. The p0/p2 and p1/p3
-- pairs record the same value through different legs (@read*@ vs
-- @index*@); any transfer, geometry, or lane-order skew changes a
-- recorded byte. Scalar-scaled offsets (@S@, @2S@) and ordinary offsets
-- (@B@, @2B@) are both covered as destination and selector positions.
-- Ordinary index 2 ends exactly at 3B and the trailing guard starts at
-- 3B (exact-end span plus checked guard bytes). Negative indices,
-- overflow geometry, and refusal paths stay covered at the RTS level by
-- @VecOffAddrCheck@ (a failing @CanFail@ would crash the native oracle,
-- so Haskell arms stay in-bounds); narrow-lane canonicalization stays
-- owned by the Java narrow codec legs (byte-invisible roundtrips).
--
-- Rows are stable: single bytes only, no raw addresses, no locale
-- strings. The native capture (arms 0-240, integrator-owned) is
-- scalar-model-qualified before use; the JVM consumer
-- (@VecOffAddrByteCheck@) freezes those rows before running any arm.
module VecOffAddrByteEntry (entry) where

import GHC.Exts

-- Raw byte patterns include binary64/binary32 signaling NaNs, payloads and
-- negative zero. No Java/Haskell floating conversion enters the memory path.
-- (Shared corpus with VecOffAddrEntry.sourceByte.)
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

-- Arm map: arm 8k+p selects probe p of shape k (seed k+11, one shared
-- source/destination image per shape, eight byte views). Shapes follow
-- VecOffAddrEntry arms 0-29:
--
--   0 Int8X16    1 Int8X32    2 Int8X64    3 Int16X8    4 Int16X16
--   5 Int16X32   6 Int32X4    7 Int32X8    8 Int32X16   9 Int64X2
--  10 Int64X4   11 Int64X8   12 Word8X16  13 Word8X32  14 Word8X64
--  15 Word16X8  16 Word16X16 17 Word16X32 18 Word32X4  19 Word32X8
--  20 Word32X16 21 Word64X2  22 Word64X4  23 Word64X8  24 FloatX4
--  25 FloatX8   26 FloatX16  27 DoubleX2  28 DoubleX4  29 DoubleX8
{-# NOINLINE entry #-}
entry :: Int# -> Int#
entry n = case n of
  0# -> byteInt8X16 11# 0#
  1# -> byteInt8X16 11# 1#
  2# -> byteInt8X16 11# 2#
  3# -> byteInt8X16 11# 3#
  4# -> byteInt8X16 11# 4#
  5# -> byteInt8X16 11# 5#
  6# -> byteInt8X16 11# 6#
  7# -> byteInt8X16 11# 7#
  8# -> byteInt8X32 12# 0#
  9# -> byteInt8X32 12# 1#
  10# -> byteInt8X32 12# 2#
  11# -> byteInt8X32 12# 3#
  12# -> byteInt8X32 12# 4#
  13# -> byteInt8X32 12# 5#
  14# -> byteInt8X32 12# 6#
  15# -> byteInt8X32 12# 7#
  16# -> byteInt8X64 13# 0#
  17# -> byteInt8X64 13# 1#
  18# -> byteInt8X64 13# 2#
  19# -> byteInt8X64 13# 3#
  20# -> byteInt8X64 13# 4#
  21# -> byteInt8X64 13# 5#
  22# -> byteInt8X64 13# 6#
  23# -> byteInt8X64 13# 7#
  24# -> byteInt16X8 14# 0#
  25# -> byteInt16X8 14# 1#
  26# -> byteInt16X8 14# 2#
  27# -> byteInt16X8 14# 3#
  28# -> byteInt16X8 14# 4#
  29# -> byteInt16X8 14# 5#
  30# -> byteInt16X8 14# 6#
  31# -> byteInt16X8 14# 7#
  32# -> byteInt16X16 15# 0#
  33# -> byteInt16X16 15# 1#
  34# -> byteInt16X16 15# 2#
  35# -> byteInt16X16 15# 3#
  36# -> byteInt16X16 15# 4#
  37# -> byteInt16X16 15# 5#
  38# -> byteInt16X16 15# 6#
  39# -> byteInt16X16 15# 7#
  40# -> byteInt16X32 16# 0#
  41# -> byteInt16X32 16# 1#
  42# -> byteInt16X32 16# 2#
  43# -> byteInt16X32 16# 3#
  44# -> byteInt16X32 16# 4#
  45# -> byteInt16X32 16# 5#
  46# -> byteInt16X32 16# 6#
  47# -> byteInt16X32 16# 7#
  48# -> byteInt32X4 17# 0#
  49# -> byteInt32X4 17# 1#
  50# -> byteInt32X4 17# 2#
  51# -> byteInt32X4 17# 3#
  52# -> byteInt32X4 17# 4#
  53# -> byteInt32X4 17# 5#
  54# -> byteInt32X4 17# 6#
  55# -> byteInt32X4 17# 7#
  56# -> byteInt32X8 18# 0#
  57# -> byteInt32X8 18# 1#
  58# -> byteInt32X8 18# 2#
  59# -> byteInt32X8 18# 3#
  60# -> byteInt32X8 18# 4#
  61# -> byteInt32X8 18# 5#
  62# -> byteInt32X8 18# 6#
  63# -> byteInt32X8 18# 7#
  64# -> byteInt32X16 19# 0#
  65# -> byteInt32X16 19# 1#
  66# -> byteInt32X16 19# 2#
  67# -> byteInt32X16 19# 3#
  68# -> byteInt32X16 19# 4#
  69# -> byteInt32X16 19# 5#
  70# -> byteInt32X16 19# 6#
  71# -> byteInt32X16 19# 7#
  72# -> byteInt64X2 20# 0#
  73# -> byteInt64X2 20# 1#
  74# -> byteInt64X2 20# 2#
  75# -> byteInt64X2 20# 3#
  76# -> byteInt64X2 20# 4#
  77# -> byteInt64X2 20# 5#
  78# -> byteInt64X2 20# 6#
  79# -> byteInt64X2 20# 7#
  80# -> byteInt64X4 21# 0#
  81# -> byteInt64X4 21# 1#
  82# -> byteInt64X4 21# 2#
  83# -> byteInt64X4 21# 3#
  84# -> byteInt64X4 21# 4#
  85# -> byteInt64X4 21# 5#
  86# -> byteInt64X4 21# 6#
  87# -> byteInt64X4 21# 7#
  88# -> byteInt64X8 22# 0#
  89# -> byteInt64X8 22# 1#
  90# -> byteInt64X8 22# 2#
  91# -> byteInt64X8 22# 3#
  92# -> byteInt64X8 22# 4#
  93# -> byteInt64X8 22# 5#
  94# -> byteInt64X8 22# 6#
  95# -> byteInt64X8 22# 7#
  96# -> byteWord8X16 23# 0#
  97# -> byteWord8X16 23# 1#
  98# -> byteWord8X16 23# 2#
  99# -> byteWord8X16 23# 3#
  100# -> byteWord8X16 23# 4#
  101# -> byteWord8X16 23# 5#
  102# -> byteWord8X16 23# 6#
  103# -> byteWord8X16 23# 7#
  104# -> byteWord8X32 24# 0#
  105# -> byteWord8X32 24# 1#
  106# -> byteWord8X32 24# 2#
  107# -> byteWord8X32 24# 3#
  108# -> byteWord8X32 24# 4#
  109# -> byteWord8X32 24# 5#
  110# -> byteWord8X32 24# 6#
  111# -> byteWord8X32 24# 7#
  112# -> byteWord8X64 25# 0#
  113# -> byteWord8X64 25# 1#
  114# -> byteWord8X64 25# 2#
  115# -> byteWord8X64 25# 3#
  116# -> byteWord8X64 25# 4#
  117# -> byteWord8X64 25# 5#
  118# -> byteWord8X64 25# 6#
  119# -> byteWord8X64 25# 7#
  120# -> byteWord16X8 26# 0#
  121# -> byteWord16X8 26# 1#
  122# -> byteWord16X8 26# 2#
  123# -> byteWord16X8 26# 3#
  124# -> byteWord16X8 26# 4#
  125# -> byteWord16X8 26# 5#
  126# -> byteWord16X8 26# 6#
  127# -> byteWord16X8 26# 7#
  128# -> byteWord16X16 27# 0#
  129# -> byteWord16X16 27# 1#
  130# -> byteWord16X16 27# 2#
  131# -> byteWord16X16 27# 3#
  132# -> byteWord16X16 27# 4#
  133# -> byteWord16X16 27# 5#
  134# -> byteWord16X16 27# 6#
  135# -> byteWord16X16 27# 7#
  136# -> byteWord16X32 28# 0#
  137# -> byteWord16X32 28# 1#
  138# -> byteWord16X32 28# 2#
  139# -> byteWord16X32 28# 3#
  140# -> byteWord16X32 28# 4#
  141# -> byteWord16X32 28# 5#
  142# -> byteWord16X32 28# 6#
  143# -> byteWord16X32 28# 7#
  144# -> byteWord32X4 29# 0#
  145# -> byteWord32X4 29# 1#
  146# -> byteWord32X4 29# 2#
  147# -> byteWord32X4 29# 3#
  148# -> byteWord32X4 29# 4#
  149# -> byteWord32X4 29# 5#
  150# -> byteWord32X4 29# 6#
  151# -> byteWord32X4 29# 7#
  152# -> byteWord32X8 30# 0#
  153# -> byteWord32X8 30# 1#
  154# -> byteWord32X8 30# 2#
  155# -> byteWord32X8 30# 3#
  156# -> byteWord32X8 30# 4#
  157# -> byteWord32X8 30# 5#
  158# -> byteWord32X8 30# 6#
  159# -> byteWord32X8 30# 7#
  160# -> byteWord32X16 31# 0#
  161# -> byteWord32X16 31# 1#
  162# -> byteWord32X16 31# 2#
  163# -> byteWord32X16 31# 3#
  164# -> byteWord32X16 31# 4#
  165# -> byteWord32X16 31# 5#
  166# -> byteWord32X16 31# 6#
  167# -> byteWord32X16 31# 7#
  168# -> byteWord64X2 32# 0#
  169# -> byteWord64X2 32# 1#
  170# -> byteWord64X2 32# 2#
  171# -> byteWord64X2 32# 3#
  172# -> byteWord64X2 32# 4#
  173# -> byteWord64X2 32# 5#
  174# -> byteWord64X2 32# 6#
  175# -> byteWord64X2 32# 7#
  176# -> byteWord64X4 33# 0#
  177# -> byteWord64X4 33# 1#
  178# -> byteWord64X4 33# 2#
  179# -> byteWord64X4 33# 3#
  180# -> byteWord64X4 33# 4#
  181# -> byteWord64X4 33# 5#
  182# -> byteWord64X4 33# 6#
  183# -> byteWord64X4 33# 7#
  184# -> byteWord64X8 34# 0#
  185# -> byteWord64X8 34# 1#
  186# -> byteWord64X8 34# 2#
  187# -> byteWord64X8 34# 3#
  188# -> byteWord64X8 34# 4#
  189# -> byteWord64X8 34# 5#
  190# -> byteWord64X8 34# 6#
  191# -> byteWord64X8 34# 7#
  192# -> byteFloatX4 35# 0#
  193# -> byteFloatX4 35# 1#
  194# -> byteFloatX4 35# 2#
  195# -> byteFloatX4 35# 3#
  196# -> byteFloatX4 35# 4#
  197# -> byteFloatX4 35# 5#
  198# -> byteFloatX4 35# 6#
  199# -> byteFloatX4 35# 7#
  200# -> byteFloatX8 36# 0#
  201# -> byteFloatX8 36# 1#
  202# -> byteFloatX8 36# 2#
  203# -> byteFloatX8 36# 3#
  204# -> byteFloatX8 36# 4#
  205# -> byteFloatX8 36# 5#
  206# -> byteFloatX8 36# 6#
  207# -> byteFloatX8 36# 7#
  208# -> byteFloatX16 37# 0#
  209# -> byteFloatX16 37# 1#
  210# -> byteFloatX16 37# 2#
  211# -> byteFloatX16 37# 3#
  212# -> byteFloatX16 37# 4#
  213# -> byteFloatX16 37# 5#
  214# -> byteFloatX16 37# 6#
  215# -> byteFloatX16 37# 7#
  216# -> byteDoubleX2 38# 0#
  217# -> byteDoubleX2 38# 1#
  218# -> byteDoubleX2 38# 2#
  219# -> byteDoubleX2 38# 3#
  220# -> byteDoubleX2 38# 4#
  221# -> byteDoubleX2 38# 5#
  222# -> byteDoubleX2 38# 6#
  223# -> byteDoubleX2 38# 7#
  224# -> byteDoubleX4 39# 0#
  225# -> byteDoubleX4 39# 1#
  226# -> byteDoubleX4 39# 2#
  227# -> byteDoubleX4 39# 3#
  228# -> byteDoubleX4 39# 4#
  229# -> byteDoubleX4 39# 5#
  230# -> byteDoubleX4 39# 6#
  231# -> byteDoubleX4 39# 7#
  232# -> byteDoubleX8 40# 0#
  233# -> byteDoubleX8 40# 1#
  234# -> byteDoubleX8 40# 2#
  235# -> byteDoubleX8 40# 3#
  236# -> byteDoubleX8 40# 4#
  237# -> byteDoubleX8 40# 5#
  238# -> byteDoubleX8 40# 6#
  239# -> byteDoubleX8 40# 7#
  _ -> (0# -# 1#)

-- Shape 0, I8x16: B=16 S=1; ordinary idx1 -> [16,32), As idx1 -> [1,17).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,16,47,17,16,32,0,48].
{-# NOINLINE byteInt8X16 #-}
byteInt8X16 :: Int# -> Int# -> Int#
byteInt8X16 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readInt8X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt8X16OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readInt8OffAddrAsInt8X16# src 1# s7 of
                    (# s8, scalar #) -> case writeInt8OffAddrAsInt8X16# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 16# s9 of
                        (# s10, p1 #) -> case indexInt8X16OffAddr# src 1# of
                          indexed -> case writeInt8X16OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexInt8OffAddrAsInt8X16# src 1# of
                                indexedAs -> case writeInt8OffAddrAsInt8X16# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 17# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 1, I8x32: B=32 S=1; ordinary idx1 -> [32,64), As idx1 -> [1,33).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,32,95,33,32,64,0,96].
{-# NOINLINE byteInt8X32 #-}
byteInt8X32 :: Int# -> Int# -> Int#
byteInt8X32 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readInt8X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt8X32OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readInt8OffAddrAsInt8X32# src 1# s7 of
                    (# s8, scalar #) -> case writeInt8OffAddrAsInt8X32# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 32# s9 of
                        (# s10, p1 #) -> case indexInt8X32OffAddr# src 1# of
                          indexed -> case writeInt8X32OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexInt8OffAddrAsInt8X32# src 1# of
                                indexedAs -> case writeInt8OffAddrAsInt8X32# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 33# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 2, I8x64: B=64 S=1; ordinary idx1 -> [64,128), As idx1 -> [1,65).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,64,191,65,64,128,0,192].
{-# NOINLINE byteInt8X64 #-}
byteInt8X64 :: Int# -> Int# -> Int#
byteInt8X64 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readInt8X64OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt8X64OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readInt8OffAddrAsInt8X64# src 1# s7 of
                    (# s8, scalar #) -> case writeInt8OffAddrAsInt8X64# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 64# s9 of
                        (# s10, p1 #) -> case indexInt8X64OffAddr# src 1# of
                          indexed -> case writeInt8X64OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexInt8OffAddrAsInt8X64# src 1# of
                                indexedAs -> case writeInt8OffAddrAsInt8X64# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 65# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 3, I16x8: B=16 S=2; ordinary idx1 -> [16,32), As idx1 -> [2,18).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,17,47,19,16,32,0,48].
{-# NOINLINE byteInt16X8 #-}
byteInt16X8 :: Int# -> Int# -> Int#
byteInt16X8 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readInt16X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt16X8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readInt16OffAddrAsInt16X8# src 1# s7 of
                    (# s8, scalar #) -> case writeInt16OffAddrAsInt16X8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 17# s9 of
                        (# s10, p1 #) -> case indexInt16X8OffAddr# src 1# of
                          indexed -> case writeInt16X8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexInt16OffAddrAsInt16X8# src 1# of
                                indexedAs -> case writeInt16OffAddrAsInt16X8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 19# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 4, I16x16: B=32 S=2; ordinary idx1 -> [32,64), As idx1 -> [2,34).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,33,95,35,32,64,0,96].
{-# NOINLINE byteInt16X16 #-}
byteInt16X16 :: Int# -> Int# -> Int#
byteInt16X16 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readInt16X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt16X16OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readInt16OffAddrAsInt16X16# src 1# s7 of
                    (# s8, scalar #) -> case writeInt16OffAddrAsInt16X16# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 33# s9 of
                        (# s10, p1 #) -> case indexInt16X16OffAddr# src 1# of
                          indexed -> case writeInt16X16OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexInt16OffAddrAsInt16X16# src 1# of
                                indexedAs -> case writeInt16OffAddrAsInt16X16# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 35# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 5, I16x32: B=64 S=2; ordinary idx1 -> [64,128), As idx1 -> [2,66).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,65,191,67,64,128,0,192].
{-# NOINLINE byteInt16X32 #-}
byteInt16X32 :: Int# -> Int# -> Int#
byteInt16X32 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readInt16X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt16X32OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readInt16OffAddrAsInt16X32# src 1# s7 of
                    (# s8, scalar #) -> case writeInt16OffAddrAsInt16X32# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 65# s9 of
                        (# s10, p1 #) -> case indexInt16X32OffAddr# src 1# of
                          indexed -> case writeInt16X32OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexInt16OffAddrAsInt16X32# src 1# of
                                indexedAs -> case writeInt16OffAddrAsInt16X32# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 67# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 6, I32x4: B=16 S=4; ordinary idx1 -> [16,32), As idx1 -> [4,20).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,19,47,23,16,32,0,48].
{-# NOINLINE byteInt32X4 #-}
byteInt32X4 :: Int# -> Int# -> Int#
byteInt32X4 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readInt32X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt32X4OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readInt32OffAddrAsInt32X4# src 1# s7 of
                    (# s8, scalar #) -> case writeInt32OffAddrAsInt32X4# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 19# s9 of
                        (# s10, p1 #) -> case indexInt32X4OffAddr# src 1# of
                          indexed -> case writeInt32X4OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexInt32OffAddrAsInt32X4# src 1# of
                                indexedAs -> case writeInt32OffAddrAsInt32X4# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 23# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 7, I32x8: B=32 S=4; ordinary idx1 -> [32,64), As idx1 -> [4,36).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,35,95,39,32,64,0,96].
{-# NOINLINE byteInt32X8 #-}
byteInt32X8 :: Int# -> Int# -> Int#
byteInt32X8 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readInt32X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt32X8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readInt32OffAddrAsInt32X8# src 1# s7 of
                    (# s8, scalar #) -> case writeInt32OffAddrAsInt32X8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 35# s9 of
                        (# s10, p1 #) -> case indexInt32X8OffAddr# src 1# of
                          indexed -> case writeInt32X8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexInt32OffAddrAsInt32X8# src 1# of
                                indexedAs -> case writeInt32OffAddrAsInt32X8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 39# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 8, I32x16: B=64 S=4; ordinary idx1 -> [64,128), As idx1 -> [4,68).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,67,191,71,64,128,0,192].
{-# NOINLINE byteInt32X16 #-}
byteInt32X16 :: Int# -> Int# -> Int#
byteInt32X16 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readInt32X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt32X16OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readInt32OffAddrAsInt32X16# src 1# s7 of
                    (# s8, scalar #) -> case writeInt32OffAddrAsInt32X16# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 67# s9 of
                        (# s10, p1 #) -> case indexInt32X16OffAddr# src 1# of
                          indexed -> case writeInt32X16OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexInt32OffAddrAsInt32X16# src 1# of
                                indexedAs -> case writeInt32OffAddrAsInt32X16# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 71# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 9, I64x2: B=16 S=8; ordinary idx1 -> [16,32), As idx1 -> [8,24).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,23,47,31,16,32,0,48].
{-# NOINLINE byteInt64X2 #-}
byteInt64X2 :: Int# -> Int# -> Int#
byteInt64X2 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readInt64X2OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt64X2OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readInt64OffAddrAsInt64X2# src 1# s7 of
                    (# s8, scalar #) -> case writeInt64OffAddrAsInt64X2# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 23# s9 of
                        (# s10, p1 #) -> case indexInt64X2OffAddr# src 1# of
                          indexed -> case writeInt64X2OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexInt64OffAddrAsInt64X2# src 1# of
                                indexedAs -> case writeInt64OffAddrAsInt64X2# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 31# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 10, I64x4: B=32 S=8; ordinary idx1 -> [32,64), As idx1 -> [8,40).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,39,95,47,32,64,0,96].
{-# NOINLINE byteInt64X4 #-}
byteInt64X4 :: Int# -> Int# -> Int#
byteInt64X4 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readInt64X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt64X4OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readInt64OffAddrAsInt64X4# src 1# s7 of
                    (# s8, scalar #) -> case writeInt64OffAddrAsInt64X4# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 39# s9 of
                        (# s10, p1 #) -> case indexInt64X4OffAddr# src 1# of
                          indexed -> case writeInt64X4OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexInt64OffAddrAsInt64X4# src 1# of
                                indexedAs -> case writeInt64OffAddrAsInt64X4# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 47# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 11, I64x8: B=64 S=8; ordinary idx1 -> [64,128), As idx1 -> [8,72).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,71,191,79,64,128,0,192].
{-# NOINLINE byteInt64X8 #-}
byteInt64X8 :: Int# -> Int# -> Int#
byteInt64X8 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readInt64X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeInt64X8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readInt64OffAddrAsInt64X8# src 1# s7 of
                    (# s8, scalar #) -> case writeInt64OffAddrAsInt64X8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 71# s9 of
                        (# s10, p1 #) -> case indexInt64X8OffAddr# src 1# of
                          indexed -> case writeInt64X8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexInt64OffAddrAsInt64X8# src 1# of
                                indexedAs -> case writeInt64OffAddrAsInt64X8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 79# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 12, W8x16: B=16 S=1; ordinary idx1 -> [16,32), As idx1 -> [1,17).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,16,47,17,16,32,0,48].
{-# NOINLINE byteWord8X16 #-}
byteWord8X16 :: Int# -> Int# -> Int#
byteWord8X16 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readWord8X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord8X16OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readWord8OffAddrAsWord8X16# src 1# s7 of
                    (# s8, scalar #) -> case writeWord8OffAddrAsWord8X16# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 16# s9 of
                        (# s10, p1 #) -> case indexWord8X16OffAddr# src 1# of
                          indexed -> case writeWord8X16OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexWord8OffAddrAsWord8X16# src 1# of
                                indexedAs -> case writeWord8OffAddrAsWord8X16# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 17# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 13, W8x32: B=32 S=1; ordinary idx1 -> [32,64), As idx1 -> [1,33).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,32,95,33,32,64,0,96].
{-# NOINLINE byteWord8X32 #-}
byteWord8X32 :: Int# -> Int# -> Int#
byteWord8X32 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readWord8X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord8X32OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readWord8OffAddrAsWord8X32# src 1# s7 of
                    (# s8, scalar #) -> case writeWord8OffAddrAsWord8X32# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 32# s9 of
                        (# s10, p1 #) -> case indexWord8X32OffAddr# src 1# of
                          indexed -> case writeWord8X32OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexWord8OffAddrAsWord8X32# src 1# of
                                indexedAs -> case writeWord8OffAddrAsWord8X32# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 33# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 14, W8x64: B=64 S=1; ordinary idx1 -> [64,128), As idx1 -> [1,65).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,64,191,65,64,128,0,192].
{-# NOINLINE byteWord8X64 #-}
byteWord8X64 :: Int# -> Int# -> Int#
byteWord8X64 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readWord8X64OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord8X64OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readWord8OffAddrAsWord8X64# src 1# s7 of
                    (# s8, scalar #) -> case writeWord8OffAddrAsWord8X64# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 64# s9 of
                        (# s10, p1 #) -> case indexWord8X64OffAddr# src 1# of
                          indexed -> case writeWord8X64OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexWord8OffAddrAsWord8X64# src 1# of
                                indexedAs -> case writeWord8OffAddrAsWord8X64# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 65# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 15, W16x8: B=16 S=2; ordinary idx1 -> [16,32), As idx1 -> [2,18).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,17,47,19,16,32,0,48].
{-# NOINLINE byteWord16X8 #-}
byteWord16X8 :: Int# -> Int# -> Int#
byteWord16X8 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readWord16X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord16X8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readWord16OffAddrAsWord16X8# src 1# s7 of
                    (# s8, scalar #) -> case writeWord16OffAddrAsWord16X8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 17# s9 of
                        (# s10, p1 #) -> case indexWord16X8OffAddr# src 1# of
                          indexed -> case writeWord16X8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexWord16OffAddrAsWord16X8# src 1# of
                                indexedAs -> case writeWord16OffAddrAsWord16X8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 19# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 16, W16x16: B=32 S=2; ordinary idx1 -> [32,64), As idx1 -> [2,34).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,33,95,35,32,64,0,96].
{-# NOINLINE byteWord16X16 #-}
byteWord16X16 :: Int# -> Int# -> Int#
byteWord16X16 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readWord16X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord16X16OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readWord16OffAddrAsWord16X16# src 1# s7 of
                    (# s8, scalar #) -> case writeWord16OffAddrAsWord16X16# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 33# s9 of
                        (# s10, p1 #) -> case indexWord16X16OffAddr# src 1# of
                          indexed -> case writeWord16X16OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexWord16OffAddrAsWord16X16# src 1# of
                                indexedAs -> case writeWord16OffAddrAsWord16X16# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 35# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 17, W16x32: B=64 S=2; ordinary idx1 -> [64,128), As idx1 -> [2,66).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,65,191,67,64,128,0,192].
{-# NOINLINE byteWord16X32 #-}
byteWord16X32 :: Int# -> Int# -> Int#
byteWord16X32 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readWord16X32OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord16X32OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readWord16OffAddrAsWord16X32# src 1# s7 of
                    (# s8, scalar #) -> case writeWord16OffAddrAsWord16X32# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 65# s9 of
                        (# s10, p1 #) -> case indexWord16X32OffAddr# src 1# of
                          indexed -> case writeWord16X32OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexWord16OffAddrAsWord16X32# src 1# of
                                indexedAs -> case writeWord16OffAddrAsWord16X32# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 67# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 18, W32x4: B=16 S=4; ordinary idx1 -> [16,32), As idx1 -> [4,20).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,19,47,23,16,32,0,48].
{-# NOINLINE byteWord32X4 #-}
byteWord32X4 :: Int# -> Int# -> Int#
byteWord32X4 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readWord32X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord32X4OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readWord32OffAddrAsWord32X4# src 1# s7 of
                    (# s8, scalar #) -> case writeWord32OffAddrAsWord32X4# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 19# s9 of
                        (# s10, p1 #) -> case indexWord32X4OffAddr# src 1# of
                          indexed -> case writeWord32X4OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexWord32OffAddrAsWord32X4# src 1# of
                                indexedAs -> case writeWord32OffAddrAsWord32X4# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 23# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 19, W32x8: B=32 S=4; ordinary idx1 -> [32,64), As idx1 -> [4,36).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,35,95,39,32,64,0,96].
{-# NOINLINE byteWord32X8 #-}
byteWord32X8 :: Int# -> Int# -> Int#
byteWord32X8 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readWord32X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord32X8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readWord32OffAddrAsWord32X8# src 1# s7 of
                    (# s8, scalar #) -> case writeWord32OffAddrAsWord32X8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 35# s9 of
                        (# s10, p1 #) -> case indexWord32X8OffAddr# src 1# of
                          indexed -> case writeWord32X8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexWord32OffAddrAsWord32X8# src 1# of
                                indexedAs -> case writeWord32OffAddrAsWord32X8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 39# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 20, W32x16: B=64 S=4; ordinary idx1 -> [64,128), As idx1 -> [4,68).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,67,191,71,64,128,0,192].
{-# NOINLINE byteWord32X16 #-}
byteWord32X16 :: Int# -> Int# -> Int#
byteWord32X16 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readWord32X16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord32X16OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readWord32OffAddrAsWord32X16# src 1# s7 of
                    (# s8, scalar #) -> case writeWord32OffAddrAsWord32X16# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 67# s9 of
                        (# s10, p1 #) -> case indexWord32X16OffAddr# src 1# of
                          indexed -> case writeWord32X16OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexWord32OffAddrAsWord32X16# src 1# of
                                indexedAs -> case writeWord32OffAddrAsWord32X16# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 71# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 21, W64x2: B=16 S=8; ordinary idx1 -> [16,32), As idx1 -> [8,24).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,23,47,31,16,32,0,48].
{-# NOINLINE byteWord64X2 #-}
byteWord64X2 :: Int# -> Int# -> Int#
byteWord64X2 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readWord64X2OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord64X2OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readWord64OffAddrAsWord64X2# src 1# s7 of
                    (# s8, scalar #) -> case writeWord64OffAddrAsWord64X2# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 23# s9 of
                        (# s10, p1 #) -> case indexWord64X2OffAddr# src 1# of
                          indexed -> case writeWord64X2OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexWord64OffAddrAsWord64X2# src 1# of
                                indexedAs -> case writeWord64OffAddrAsWord64X2# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 31# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 22, W64x4: B=32 S=8; ordinary idx1 -> [32,64), As idx1 -> [8,40).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,39,95,47,32,64,0,96].
{-# NOINLINE byteWord64X4 #-}
byteWord64X4 :: Int# -> Int# -> Int#
byteWord64X4 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readWord64X4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord64X4OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readWord64OffAddrAsWord64X4# src 1# s7 of
                    (# s8, scalar #) -> case writeWord64OffAddrAsWord64X4# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 39# s9 of
                        (# s10, p1 #) -> case indexWord64X4OffAddr# src 1# of
                          indexed -> case writeWord64X4OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexWord64OffAddrAsWord64X4# src 1# of
                                indexedAs -> case writeWord64OffAddrAsWord64X4# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 47# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 23, W64x8: B=64 S=8; ordinary idx1 -> [64,128), As idx1 -> [8,72).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,71,191,79,64,128,0,192].
{-# NOINLINE byteWord64X8 #-}
byteWord64X8 :: Int# -> Int# -> Int#
byteWord64X8 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readWord64X8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeWord64X8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readWord64OffAddrAsWord64X8# src 1# s7 of
                    (# s8, scalar #) -> case writeWord64OffAddrAsWord64X8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 71# s9 of
                        (# s10, p1 #) -> case indexWord64X8OffAddr# src 1# of
                          indexed -> case writeWord64X8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexWord64OffAddrAsWord64X8# src 1# of
                                indexedAs -> case writeWord64OffAddrAsWord64X8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 79# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 24, F32x4: B=16 S=4; ordinary idx1 -> [16,32), As idx1 -> [4,20).
-- Float lanes transfer as raw bits; NaN payloads and signed zeros survive
-- bit-exact, exactly as the seam's canonical order requires.
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,19,47,23,16,32,0,48].
{-# NOINLINE byteFloatX4 #-}
byteFloatX4 :: Int# -> Int# -> Int#
byteFloatX4 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readFloatX4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeFloatX4OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readFloatOffAddrAsFloatX4# src 1# s7 of
                    (# s8, scalar #) -> case writeFloatOffAddrAsFloatX4# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 19# s9 of
                        (# s10, p1 #) -> case indexFloatX4OffAddr# src 1# of
                          indexed -> case writeFloatX4OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexFloatOffAddrAsFloatX4# src 1# of
                                indexedAs -> case writeFloatOffAddrAsFloatX4# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 23# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 25, F32x8: B=32 S=4; ordinary idx1 -> [32,64), As idx1 -> [4,36).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,35,95,39,32,64,0,96].
{-# NOINLINE byteFloatX8 #-}
byteFloatX8 :: Int# -> Int# -> Int#
byteFloatX8 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readFloatX8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeFloatX8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readFloatOffAddrAsFloatX8# src 1# s7 of
                    (# s8, scalar #) -> case writeFloatOffAddrAsFloatX8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 35# s9 of
                        (# s10, p1 #) -> case indexFloatX8OffAddr# src 1# of
                          indexed -> case writeFloatX8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexFloatOffAddrAsFloatX8# src 1# of
                                indexedAs -> case writeFloatOffAddrAsFloatX8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 39# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 26, F32x16: B=64 S=4; ordinary idx1 -> [64,128), As idx1 -> [4,68).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,67,191,71,64,128,0,192].
{-# NOINLINE byteFloatX16 #-}
byteFloatX16 :: Int# -> Int# -> Int#
byteFloatX16 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readFloatX16OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeFloatX16OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readFloatOffAddrAsFloatX16# src 1# s7 of
                    (# s8, scalar #) -> case writeFloatOffAddrAsFloatX16# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 67# s9 of
                        (# s10, p1 #) -> case indexFloatX16OffAddr# src 1# of
                          indexed -> case writeFloatX16OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexFloatOffAddrAsFloatX16# src 1# of
                                indexedAs -> case writeFloatOffAddrAsFloatX16# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 71# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 27, F64x2: B=16 S=8; ordinary idx1 -> [16,32), As idx1 -> [8,24).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[31,23,47,31,16,32,0,48].
{-# NOINLINE byteDoubleX2 #-}
byteDoubleX2 :: Int# -> Int# -> Int#
byteDoubleX2 seed probe = case newPinnedByteArray# 48# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 56# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 48# seed s2 of
          s3 -> case zero dst 0# 56# s3 of
            s4 -> case readDoubleX2OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeDoubleX2OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 31# s6 of
                  (# s7, p0 #) -> case readDoubleOffAddrAsDoubleX2# src 1# s7 of
                    (# s8, scalar #) -> case writeDoubleOffAddrAsDoubleX2# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 23# s9 of
                        (# s10, p1 #) -> case indexDoubleX2OffAddr# src 1# of
                          indexed -> case writeDoubleX2OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 47# s11 of
                              (# s12, p2 #) -> case indexDoubleOffAddrAsDoubleX2# src 1# of
                                indexedAs -> case writeDoubleOffAddrAsDoubleX2# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 31# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 16# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 32# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 48# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 28, F64x4: B=32 S=8; ordinary idx1 -> [32,64), As idx1 -> [8,40).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[63,39,95,47,32,64,0,96].
{-# NOINLINE byteDoubleX4 #-}
byteDoubleX4 :: Int# -> Int# -> Int#
byteDoubleX4 seed probe = case newPinnedByteArray# 96# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 104# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 96# seed s2 of
          s3 -> case zero dst 0# 104# s3 of
            s4 -> case readDoubleX4OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeDoubleX4OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 63# s6 of
                  (# s7, p0 #) -> case readDoubleOffAddrAsDoubleX4# src 1# s7 of
                    (# s8, scalar #) -> case writeDoubleOffAddrAsDoubleX4# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 39# s9 of
                        (# s10, p1 #) -> case indexDoubleX4OffAddr# src 1# of
                          indexed -> case writeDoubleX4OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 95# s11 of
                              (# s12, p2 #) -> case indexDoubleOffAddrAsDoubleX4# src 1# of
                                indexedAs -> case writeDoubleOffAddrAsDoubleX4# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 47# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 32# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 64# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 96# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)

-- Shape 29, F64x8: B=64 S=8; ordinary idx1 -> [64,128), As idx1 -> [8,72).
-- Probes [p0,p1,p2,p3,p4,p5,p6,p7] = dst[127,71,191,79,64,128,0,192].
{-# NOINLINE byteDoubleX8 #-}
byteDoubleX8 :: Int# -> Int# -> Int#
byteDoubleX8 seed probe = case newPinnedByteArray# 192# realWorld# of
  (# s1, srcArr #) -> case newPinnedByteArray# 200# s1 of
    (# s2, dstArr #) -> case mutableByteArrayContents# srcArr of
      src -> case mutableByteArrayContents# dstArr of
        dst -> case initialize src 0# 192# seed s2 of
          s3 -> case zero dst 0# 200# s3 of
            s4 -> case readDoubleX8OffAddr# src 1# s4 of
              (# s5, ordinary #) -> case writeDoubleX8OffAddr# dst 1# ordinary s5 of
                s6 -> case readWord8OffAddr# dst 127# s6 of
                  (# s7, p0 #) -> case readDoubleOffAddrAsDoubleX8# src 1# s7 of
                    (# s8, scalar #) -> case writeDoubleOffAddrAsDoubleX8# dst 1# scalar s8 of
                      s9 -> case readWord8OffAddr# dst 71# s9 of
                        (# s10, p1 #) -> case indexDoubleX8OffAddr# src 1# of
                          indexed -> case writeDoubleX8OffAddr# dst 2# indexed s10 of
                            s11 -> case readWord8OffAddr# dst 191# s11 of
                              (# s12, p2 #) -> case indexDoubleOffAddrAsDoubleX8# src 1# of
                                indexedAs -> case writeDoubleOffAddrAsDoubleX8# dst 2# indexedAs s12 of
                                  s13 -> case readWord8OffAddr# dst 79# s13 of
                                    (# s14, p3 #) -> case readWord8OffAddr# dst 64# s14 of
                                      (# s15, f4 #) -> case readWord8OffAddr# dst 128# s15 of
                                        (# s16, f5 #) -> case readWord8OffAddr# dst 0# s16 of
                                          (# s17, g6 #) -> case readWord8OffAddr# dst 192# s17 of
                                            (# _, g7 #) -> case probe of
                                              0# -> word2Int# (word8ToWord# p0)
                                              1# -> word2Int# (word8ToWord# p1)
                                              2# -> word2Int# (word8ToWord# p2)
                                              3# -> word2Int# (word8ToWord# p3)
                                              4# -> word2Int# (word8ToWord# f4)
                                              5# -> word2Int# (word8ToWord# f5)
                                              6# -> word2Int# (word8ToWord# g6)
                                              7# -> word2Int# (word8ToWord# g7)
                                              _ -> (0# -# 1#)
