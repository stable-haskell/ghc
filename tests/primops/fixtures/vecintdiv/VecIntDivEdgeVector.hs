-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Edge-case vector probes for SIMD integral quot/rem.
--
-- Status: blocked-on-producer-adoption. This module uses the actual
-- @quot<E>X<N>#@/@rem<E>X<N>#@ vector primops, which the pinned
-- aarch64 native backend rejects; it is authored for review and for
-- execution once the optional vector producer is adopted. It MUST NOT
-- be compiled or executed by GHC in this lane. The base-only oracle
-- ('VecIntDivEdgeModel') and TSV driver ('VecIntDivEdgeDriver') run
-- now and define the expected outputs.
--
-- One @NOINLINE@ probe per concrete integral vector kind (24 total).
-- Each probe takes a frozen set selector and salt, fills two scratch
-- arrays per the edge row contract, applies the kind's quot/rem
-- primops, and writes the quotient vector at scalar element 0 and the
-- remainder vector at scalar element N of the caller output array
-- (2*N scalar elements, dense lane order):
--
-- * set 0 (@minm1@): every lane is the extreme quotient (signed
--   @(MIN,-1)@, unsigned @(MAX,1)@).
-- * set 1 (@trunc@): lane @(i,salt)@ cycles the 12-pair truncation
--   table at index @(i+salt) mod 12@.
-- * set 2 (@laneiso@): lane @(i,salt)@ is a pure function of
--   @(i,salt)@ with per-lane distinct signs and magnitudes.
-- * set 3 (@singleton@): all lanes @(0,1)@ except probe lane
--   @j = salt mod N@.
--
-- The set selector is masked to 2 bits and the salt to 31 bits, so
-- every lane pattern stays runtime-varying while all @remInt#@
-- operands stay non-negative (agreeing with the model's 'mod').
-- Zero-divisor rows never appear here; that edge is INTDIV-EDGE-001,
-- pinned JVM-side by @VecIntegralCheck@ (frozen refusal shape recorded
-- in the model for the future differ).
--
-- Normative mirror: 'VecIntDivEdgeModel' is the definition; every
-- formula below has a line-for-line 'Integer' mirror there. GHC
-- rejects top-level unlifted bindings (GHC-48099), so lane extrema use
-- these canonical literal spellings at each use site (verified
-- compilable by the scalar primop probe):
--
-- * Int8: @-128#@/@127#@, Word8: @255#@
-- * Int16: @-32768#@/@32767#@, Word16: @65535#@
-- * Int32: @-2147483648#@/@2147483647#@, Word32: @4294967295#@
-- * Int64: @(negateInt# 9223372036854775807# -# 1#)@/@9223372036854775807#@
-- * Word64 (all-bits): @-1#@ (an 'Int#' bit pattern; narrowing is exact)
--
-- 64-bit lanes use the native-word array primops ('indexIntArray#' and
-- friends): on the 64-bit machine model a 64-bit lane IS a word, so no
-- 'Int64#'/'Word64#' conversions are needed. Narrower lanes narrow
-- through @intToInt8#@/@wordToWord8#@ (and 16/32-bit analogs); the
-- zero guard compares the NARROWED value, matching the model.
--
-- Differ wiring: the per-kind @edgeEntry*@ tags below fold the dense
-- 2*N @(q, r)@ lanes with a position-sensitive rolling step
-- (@tagStep#@, mirroring 'VecIntDivEdgeModel.tagStep'), so the
-- febuild entry scalar discriminates lane order and q/r slots;
-- 'VecIntDivEdgeModel.diffEdge' (oracle rebuild per @(kind, set,
-- salt)@, 'VecIntDivEdgeModel.normalizeJvmLane' on each JVM-observed
-- lane, then 'VecIntDivEdgeModel.diffLanes') localizes any tag
-- disagreement to exact lanes and ops. Observed lanes reach both the
-- tag recomputation ('VecIntDivEdgeModel.tagObserved') and the
-- discriminator as raw JVM @long@s and are width-normalized there
-- (raw @-1@ becomes unsigned @2^64-1@ for @Word64@) before 'Integer'
-- comparison.
module VecIntDivEdgeVector
  ( vecEdgeInt8X16
  , vecEdgeInt8X32
  , vecEdgeInt8X64
  , vecEdgeInt16X8
  , vecEdgeInt16X16
  , vecEdgeInt16X32
  , vecEdgeInt32X4
  , vecEdgeInt32X8
  , vecEdgeInt32X16
  , vecEdgeInt64X2
  , vecEdgeInt64X4
  , vecEdgeInt64X8
  , vecEdgeWord8X16
  , vecEdgeWord8X32
  , vecEdgeWord8X64
  , vecEdgeWord16X8
  , vecEdgeWord16X16
  , vecEdgeWord16X32
  , vecEdgeWord32X4
  , vecEdgeWord32X8
  , vecEdgeWord32X16
  , vecEdgeWord64X2
  , vecEdgeWord64X4
  , vecEdgeWord64X8
  , edgeEntryInt8X16
  , edgeEntryInt8X32
  , edgeEntryInt8X64
  , edgeEntryInt16X8
  , edgeEntryInt16X16
  , edgeEntryInt16X32
  , edgeEntryInt32X4
  , edgeEntryInt32X8
  , edgeEntryInt32X16
  , edgeEntryInt64X2
  , edgeEntryInt64X4
  , edgeEntryInt64X8
  , edgeEntryWord8X16
  , edgeEntryWord8X32
  , edgeEntryWord8X64
  , edgeEntryWord16X8
  , edgeEntryWord16X16
  , edgeEntryWord16X32
  , edgeEntryWord32X4
  , edgeEntryWord32X8
  , edgeEntryWord32X16
  , edgeEntryWord64X2
  , edgeEntryWord64X4
  , edgeEntryWord64X8
  ) where

import GHC.Exts

-- | Salt mask (@salt .&. 0x7FFFFFFF@, mirroring 'maskSalt').
maskSalt# :: Int# -> Int#
maskSalt# s = andI# s 0x7FFFFFFF#

-- Truncation tables. MUST MATCH 'VecIntDivEdgeModel.truncTable' entry
-- for entry, in order. One pair per line; the mirror checker parses
-- these arms.

-- | Signed 8-bit table (shared pairs + @(-128,1)@, @(127,-1)@).
truncS8 :: Int# -> (# Int#, Int# #)
truncS8 0# = (# 7#, -3# #)
truncS8 1# = (# -7#, 3# #)
truncS8 2# = (# 7#, 3# #)
truncS8 3# = (# -7#, -3# #)
truncS8 4# = (# 1#, -1# #)
truncS8 5# = (# -1#, 1# #)
truncS8 6# = (# 5#, -2# #)
truncS8 7# = (# -5#, 2# #)
truncS8 8# = (# 6#, -4# #)
truncS8 9# = (# -6#, 4# #)
truncS8 10# = (# -128#, 1# #)
truncS8 _ = (# 127#, -1# #)

-- | Signed 16-bit table (shared pairs + @(-32768,1)@, @(32767,-1)@).
truncS16 :: Int# -> (# Int#, Int# #)
truncS16 0# = (# 7#, -3# #)
truncS16 1# = (# -7#, 3# #)
truncS16 2# = (# 7#, 3# #)
truncS16 3# = (# -7#, -3# #)
truncS16 4# = (# 1#, -1# #)
truncS16 5# = (# -1#, 1# #)
truncS16 6# = (# 5#, -2# #)
truncS16 7# = (# -5#, 2# #)
truncS16 8# = (# 6#, -4# #)
truncS16 9# = (# -6#, 4# #)
truncS16 10# = (# -32768#, 1# #)
truncS16 _ = (# 32767#, -1# #)

-- | Signed 32-bit table (shared pairs + @(min32,1)@, @(max32,-1)@).
truncS32 :: Int# -> (# Int#, Int# #)
truncS32 0# = (# 7#, -3# #)
truncS32 1# = (# -7#, 3# #)
truncS32 2# = (# 7#, 3# #)
truncS32 3# = (# -7#, -3# #)
truncS32 4# = (# 1#, -1# #)
truncS32 5# = (# -1#, 1# #)
truncS32 6# = (# 5#, -2# #)
truncS32 7# = (# -5#, 2# #)
truncS32 8# = (# 6#, -4# #)
truncS32 9# = (# -6#, 4# #)
truncS32 10# = (# -2147483648#, 1# #)
truncS32 _ = (# 2147483647#, -1# #)

-- | Signed 64-bit table (shared pairs + @(min64,1)@, @(max64,-1)@).
truncS64 :: Int# -> (# Int#, Int# #)
truncS64 0# = (# 7#, -3# #)
truncS64 1# = (# -7#, 3# #)
truncS64 2# = (# 7#, 3# #)
truncS64 3# = (# -7#, -3# #)
truncS64 4# = (# 1#, -1# #)
truncS64 5# = (# -1#, 1# #)
truncS64 6# = (# 5#, -2# #)
truncS64 7# = (# -5#, 2# #)
truncS64 8# = (# 6#, -4# #)
truncS64 9# = (# -6#, 4# #)
truncS64 10# = (# (negateInt# 9223372036854775807# -# 1#), 1# #)
truncS64 _ = (# 9223372036854775807#, -1# #)

-- | Unsigned 8-bit table (shared pairs + @(255,1)@, @(255,255)@).
truncW8 :: Int# -> (# Int#, Int# #)
truncW8 0# = (# 7#, 3# #)
truncW8 1# = (# 5#, 2# #)
truncW8 2# = (# 1#, 7# #)
truncW8 3# = (# 0#, 5# #)
truncW8 4# = (# 6#, 4# #)
truncW8 5# = (# 3#, 7# #)
truncW8 6# = (# 9#, 2# #)
truncW8 7# = (# 4#, 9# #)
truncW8 8# = (# 8#, 3# #)
truncW8 9# = (# 2#, 8# #)
truncW8 10# = (# 255#, 1# #)
truncW8 _ = (# 255#, 255# #)

-- | Unsigned 16-bit table (shared pairs + @(65535,1)@, @(65535,65535)@).
truncW16 :: Int# -> (# Int#, Int# #)
truncW16 0# = (# 7#, 3# #)
truncW16 1# = (# 5#, 2# #)
truncW16 2# = (# 1#, 7# #)
truncW16 3# = (# 0#, 5# #)
truncW16 4# = (# 6#, 4# #)
truncW16 5# = (# 3#, 7# #)
truncW16 6# = (# 9#, 2# #)
truncW16 7# = (# 4#, 9# #)
truncW16 8# = (# 8#, 3# #)
truncW16 9# = (# 2#, 8# #)
truncW16 10# = (# 65535#, 1# #)
truncW16 _ = (# 65535#, 65535# #)

-- | Unsigned 32-bit table (shared pairs + @(max32,1)@, @(max32,max32)@).
truncW32 :: Int# -> (# Int#, Int# #)
truncW32 0# = (# 7#, 3# #)
truncW32 1# = (# 5#, 2# #)
truncW32 2# = (# 1#, 7# #)
truncW32 3# = (# 0#, 5# #)
truncW32 4# = (# 6#, 4# #)
truncW32 5# = (# 3#, 7# #)
truncW32 6# = (# 9#, 2# #)
truncW32 7# = (# 4#, 9# #)
truncW32 8# = (# 8#, 3# #)
truncW32 9# = (# 2#, 8# #)
truncW32 10# = (# 4294967295#, 1# #)
truncW32 _ = (# 4294967295#, 4294967295# #)

-- | Unsigned 64-bit table (shared pairs + @(MAX,1)@, @(MAX,MAX)@,
-- with MAX as the all-bits 'Int#' @-1#@).
truncW64 :: Int# -> (# Int#, Int# #)
truncW64 0# = (# 7#, 3# #)
truncW64 1# = (# 5#, 2# #)
truncW64 2# = (# 1#, 7# #)
truncW64 3# = (# 0#, 5# #)
truncW64 4# = (# 6#, 4# #)
truncW64 5# = (# 3#, 7# #)
truncW64 6# = (# 9#, 2# #)
truncW64 7# = (# 4#, 9# #)
truncW64 8# = (# 8#, 3# #)
truncW64 9# = (# 2#, 8# #)
truncW64 10# = (# -1#, 1# #)
truncW64 _ = (# -1#, -1# #)

-- Lane narrowing (mirrors 'VecIntDivScalarModel.canonical') and the
-- narrowed-zero guard (the @nz(0) = 1@ rule compares AFTER narrowing).

narrowI8 :: Int# -> Int#
narrowI8 v = int8ToInt# (intToInt8# v)

nzI8 :: Int# -> Int#
nzI8 v = let w = narrowI8 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowW8 :: Int# -> Int#
narrowW8 v = word2Int# (word8ToWord# (wordToWord8# (int2Word# v)))

nzW8 :: Int# -> Int#
nzW8 v = let w = narrowW8 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowI16 :: Int# -> Int#
narrowI16 v = int16ToInt# (intToInt16# v)

nzI16 :: Int# -> Int#
nzI16 v = let w = narrowI16 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowW16 :: Int# -> Int#
narrowW16 v = word2Int# (word16ToWord# (wordToWord16# (int2Word# v)))

nzW16 :: Int# -> Int#
nzW16 v = let w = narrowW16 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowI32 :: Int# -> Int#
narrowI32 v = int32ToInt# (intToInt32# v)

nzI32 :: Int# -> Int#
nzI32 v = let w = narrowI32 v in case w ==# 0# of
  1# -> 1#
  _ -> w

narrowW32 :: Int# -> Int#
narrowW32 v = word2Int# (word32ToWord# (wordToWord32# (int2Word# v)))

nzW32 :: Int# -> Int#
nzW32 v = let w = narrowW32 v in case w ==# 0# of
  1# -> 1#
  _ -> w

-- | 64-bit narrowing is the identity: 'Int#' arithmetic already wraps
-- mod 2^64, exactly like the model.
narrowI64 :: Int# -> Int#
narrowI64 v = v

nzI64 :: Int# -> Int#
nzI64 v = case v ==# 0# of
  1# -> 1#
  _ -> v

narrowW64 :: Int# -> Int#
narrowW64 v = v

nzW64 :: Int# -> Int#
nzW64 v = case v ==# 0# of
  1# -> 1#
  _ -> v

-- Lane-isolation fills (mirrors the @LaneIso@ arm of 'edgeFill').

laneIsoI8 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoI8 salt i = case andI# i 1# of
  0# -> (# narrowI8 (i *# 131# +# 17# +# salt), nzI8 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowI8 (i *# 131# -# 17# -# salt), nzI8 (i *# 37# -# 5# +# salt) #)

laneIsoW8 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoW8 salt i = case andI# i 1# of
  0# -> (# narrowW8 (i *# 131# +# 17# +# salt), nzW8 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowW8 (i *# 131# -# 17# -# salt), nzW8 (i *# 37# -# 5# +# salt) #)

laneIsoI16 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoI16 salt i = case andI# i 1# of
  0# -> (# narrowI16 (i *# 131# +# 17# +# salt), nzI16 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowI16 (i *# 131# -# 17# -# salt), nzI16 (i *# 37# -# 5# +# salt) #)

laneIsoW16 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoW16 salt i = case andI# i 1# of
  0# -> (# narrowW16 (i *# 131# +# 17# +# salt), nzW16 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowW16 (i *# 131# -# 17# -# salt), nzW16 (i *# 37# -# 5# +# salt) #)

laneIsoI32 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoI32 salt i = case andI# i 1# of
  0# -> (# narrowI32 (i *# 131# +# 17# +# salt), nzI32 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowI32 (i *# 131# -# 17# -# salt), nzI32 (i *# 37# -# 5# +# salt) #)

laneIsoW32 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoW32 salt i = case andI# i 1# of
  0# -> (# narrowW32 (i *# 131# +# 17# +# salt), nzW32 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowW32 (i *# 131# -# 17# -# salt), nzW32 (i *# 37# -# 5# +# salt) #)

laneIsoI64 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoI64 salt i = case andI# i 1# of
  0# -> (# narrowI64 (i *# 131# +# 17# +# salt), nzI64 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowI64 (i *# 131# -# 17# -# salt), nzI64 (i *# 37# -# 5# +# salt) #)

laneIsoW64 :: Int# -> Int# -> (# Int#, Int# #)
laneIsoW64 salt i = case andI# i 1# of
  0# -> (# narrowW64 (i *# 131# +# 17# +# salt), nzW64 (i *# 37# +# 5# +# salt) #)
  _ -> (# narrowW64 (i *# 131# -# 17# -# salt), nzW64 (i *# 37# -# 5# +# salt) #)

-- Singleton fills (mirrors the @Singleton@ arm of 'edgeFill'; the
-- probe lane @j = salt mod N@ uses masked, non-negative operands).

singletonI8 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonI8 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowI8 (7# *# salt +# 3#), nzI8 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

singletonW8 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonW8 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowW8 (7# *# salt +# 3#), nzW8 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

singletonI16 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonI16 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowI16 (7# *# salt +# 3#), nzI16 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

singletonW16 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonW16 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowW16 (7# *# salt +# 3#), nzW16 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

singletonI32 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonI32 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowI32 (7# *# salt +# 3#), nzI32 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

singletonW32 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonW32 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowW32 (7# *# salt +# 3#), nzW32 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

singletonI64 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonI64 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowI64 (7# *# salt +# 3#), nzI64 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

singletonW64 :: Int# -> Int# -> Int# -> (# Int#, Int# #)
singletonW64 lanes salt i = case i ==# (salt `remInt#` lanes) of
  1# -> (# narrowW64 (7# *# salt +# 3#), nzW64 (5# *# salt +# 2#) #)
  _ -> (# 0#, 1# #)

-- Per-class @(set, salt, lanes, lane)@ dispatch (mirrors 'edgeFill').

edgePairI8 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairI8 0# _ _ _ = (# -128#, -1# #)
edgePairI8 1# salt _ i = truncS8 ((i +# salt) `remInt#` 12#)
edgePairI8 2# salt _ i = laneIsoI8 salt i
edgePairI8 _ salt lanes i = singletonI8 lanes salt i

edgePairW8 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairW8 0# _ _ _ = (# 255#, 1# #)
edgePairW8 1# salt _ i = truncW8 ((i +# salt) `remInt#` 12#)
edgePairW8 2# salt _ i = laneIsoW8 salt i
edgePairW8 _ salt lanes i = singletonW8 lanes salt i

edgePairI16 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairI16 0# _ _ _ = (# -32768#, -1# #)
edgePairI16 1# salt _ i = truncS16 ((i +# salt) `remInt#` 12#)
edgePairI16 2# salt _ i = laneIsoI16 salt i
edgePairI16 _ salt lanes i = singletonI16 lanes salt i

edgePairW16 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairW16 0# _ _ _ = (# 65535#, 1# #)
edgePairW16 1# salt _ i = truncW16 ((i +# salt) `remInt#` 12#)
edgePairW16 2# salt _ i = laneIsoW16 salt i
edgePairW16 _ salt lanes i = singletonW16 lanes salt i

edgePairI32 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairI32 0# _ _ _ = (# -2147483648#, -1# #)
edgePairI32 1# salt _ i = truncS32 ((i +# salt) `remInt#` 12#)
edgePairI32 2# salt _ i = laneIsoI32 salt i
edgePairI32 _ salt lanes i = singletonI32 lanes salt i

edgePairW32 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairW32 0# _ _ _ = (# 4294967295#, 1# #)
edgePairW32 1# salt _ i = truncW32 ((i +# salt) `remInt#` 12#)
edgePairW32 2# salt _ i = laneIsoW32 salt i
edgePairW32 _ salt lanes i = singletonW32 lanes salt i

edgePairI64 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairI64 0# _ _ _ = (# (negateInt# 9223372036854775807# -# 1#), -1# #)
edgePairI64 1# salt _ i = truncS64 ((i +# salt) `remInt#` 12#)
edgePairI64 2# salt _ i = laneIsoI64 salt i
edgePairI64 _ salt lanes i = singletonI64 lanes salt i

edgePairW64 :: Int# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
edgePairW64 0# _ _ _ = (# -1#, 1# #)
edgePairW64 1# salt _ i = truncW64 ((i +# salt) `remInt#` 12#)
edgePairW64 2# salt _ i = laneIsoW64 salt i
edgePairW64 _ salt lanes i = singletonW64 lanes salt i

-- Per-class fill loops: @set -> salt -> lanes -> mx -> my -> i -> s@.

fillI8 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillI8 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairI8 set salt lanes i of
    (# x, y #) -> case writeInt8Array# mx i (intToInt8# x) s of
      s1 -> case writeInt8Array# my i (intToInt8# y) s1 of
        s2 -> fillI8 set salt lanes mx my (i +# 1#) s2

fillW8 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillW8 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairW8 set salt lanes i of
    (# x, y #) -> case writeWord8Array# mx i (wordToWord8# (int2Word# x)) s of
      s1 -> case writeWord8Array# my i (wordToWord8# (int2Word# y)) s1 of
        s2 -> fillW8 set salt lanes mx my (i +# 1#) s2

fillI16 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillI16 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairI16 set salt lanes i of
    (# x, y #) -> case writeInt16Array# mx i (intToInt16# x) s of
      s1 -> case writeInt16Array# my i (intToInt16# y) s1 of
        s2 -> fillI16 set salt lanes mx my (i +# 1#) s2

fillW16 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillW16 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairW16 set salt lanes i of
    (# x, y #) -> case writeWord16Array# mx i (wordToWord16# (int2Word# x)) s of
      s1 -> case writeWord16Array# my i (wordToWord16# (int2Word# y)) s1 of
        s2 -> fillW16 set salt lanes mx my (i +# 1#) s2

fillI32 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillI32 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairI32 set salt lanes i of
    (# x, y #) -> case writeInt32Array# mx i (intToInt32# x) s of
      s1 -> case writeInt32Array# my i (intToInt32# y) s1 of
        s2 -> fillI32 set salt lanes mx my (i +# 1#) s2

fillW32 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillW32 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairW32 set salt lanes i of
    (# x, y #) -> case writeWord32Array# mx i (wordToWord32# (int2Word# x)) s of
      s1 -> case writeWord32Array# my i (wordToWord32# (int2Word# y)) s1 of
        s2 -> fillW32 set salt lanes mx my (i +# 1#) s2

fillI64 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillI64 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairI64 set salt lanes i of
    (# x, y #) -> case writeIntArray# mx i x s of
      s1 -> case writeIntArray# my i y s1 of
        s2 -> fillI64 set salt lanes mx my (i +# 1#) s2

fillW64 :: Int# -> Int# -> Int# -> MutableByteArray# s -> MutableByteArray# s -> Int# -> State# s -> State# s
fillW64 set salt lanes mx my i s = case i ==# lanes of
  1# -> s
  _ -> case edgePairW64 set salt lanes i of
    (# x, y #) -> case writeWordArray# mx i (int2Word# x) s of
      s1 -> case writeWordArray# my i (int2Word# y) s1 of
        s2 -> fillW64 set salt lanes mx my (i +# 1#) s2

-- Edge probes: @set -> salt -> out -> s -> s@. The set selector is
-- masked to 2 bits, the salt to 31 bits; scratch inputs are
-- allocated, filled, and frozen per call (no top-level unlifted
-- bindings, every lane pattern runtime-varying).

{-# NOINLINE vecEdgeInt8X16 #-}
-- | Edge probe over @Int8X16@ (see module header).
vecEdgeInt8X16 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt8X16 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillI8 (andI# set0 3#) (maskSalt# salt0) 16# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt8ArrayAsInt8X16# xa 0#
                  y = indexInt8ArrayAsInt8X16# ya 0#
                  q = quotInt8X16# x y
                  r = remInt8X16# x y
                  s6 = writeInt8ArrayAsInt8X16# out 0# q s5
              in writeInt8ArrayAsInt8X16# out 16# r s6

{-# NOINLINE vecEdgeInt8X32 #-}
-- | Edge probe over @Int8X32@ (see module header).
vecEdgeInt8X32 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt8X32 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillI8 (andI# set0 3#) (maskSalt# salt0) 32# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt8ArrayAsInt8X32# xa 0#
                  y = indexInt8ArrayAsInt8X32# ya 0#
                  q = quotInt8X32# x y
                  r = remInt8X32# x y
                  s6 = writeInt8ArrayAsInt8X32# out 0# q s5
              in writeInt8ArrayAsInt8X32# out 32# r s6

{-# NOINLINE vecEdgeInt8X64 #-}
-- | Edge probe over @Int8X64@ (see module header).
vecEdgeInt8X64 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt8X64 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillI8 (andI# set0 3#) (maskSalt# salt0) 64# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt8ArrayAsInt8X64# xa 0#
                  y = indexInt8ArrayAsInt8X64# ya 0#
                  q = quotInt8X64# x y
                  r = remInt8X64# x y
                  s6 = writeInt8ArrayAsInt8X64# out 0# q s5
              in writeInt8ArrayAsInt8X64# out 64# r s6

{-# NOINLINE vecEdgeInt16X8 #-}
-- | Edge probe over @Int16X8@ (see module header).
vecEdgeInt16X8 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt16X8 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillI16 (andI# set0 3#) (maskSalt# salt0) 8# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt16ArrayAsInt16X8# xa 0#
                  y = indexInt16ArrayAsInt16X8# ya 0#
                  q = quotInt16X8# x y
                  r = remInt16X8# x y
                  s6 = writeInt16ArrayAsInt16X8# out 0# q s5
              in writeInt16ArrayAsInt16X8# out 8# r s6

{-# NOINLINE vecEdgeInt16X16 #-}
-- | Edge probe over @Int16X16@ (see module header).
vecEdgeInt16X16 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt16X16 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillI16 (andI# set0 3#) (maskSalt# salt0) 16# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt16ArrayAsInt16X16# xa 0#
                  y = indexInt16ArrayAsInt16X16# ya 0#
                  q = quotInt16X16# x y
                  r = remInt16X16# x y
                  s6 = writeInt16ArrayAsInt16X16# out 0# q s5
              in writeInt16ArrayAsInt16X16# out 16# r s6

{-# NOINLINE vecEdgeInt16X32 #-}
-- | Edge probe over @Int16X32@ (see module header).
vecEdgeInt16X32 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt16X32 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillI16 (andI# set0 3#) (maskSalt# salt0) 32# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt16ArrayAsInt16X32# xa 0#
                  y = indexInt16ArrayAsInt16X32# ya 0#
                  q = quotInt16X32# x y
                  r = remInt16X32# x y
                  s6 = writeInt16ArrayAsInt16X32# out 0# q s5
              in writeInt16ArrayAsInt16X32# out 32# r s6

{-# NOINLINE vecEdgeInt32X4 #-}
-- | Edge probe over @Int32X4@ (see module header).
vecEdgeInt32X4 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt32X4 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillI32 (andI# set0 3#) (maskSalt# salt0) 4# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt32ArrayAsInt32X4# xa 0#
                  y = indexInt32ArrayAsInt32X4# ya 0#
                  q = quotInt32X4# x y
                  r = remInt32X4# x y
                  s6 = writeInt32ArrayAsInt32X4# out 0# q s5
              in writeInt32ArrayAsInt32X4# out 4# r s6

{-# NOINLINE vecEdgeInt32X8 #-}
-- | Edge probe over @Int32X8@ (see module header).
vecEdgeInt32X8 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt32X8 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillI32 (andI# set0 3#) (maskSalt# salt0) 8# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt32ArrayAsInt32X8# xa 0#
                  y = indexInt32ArrayAsInt32X8# ya 0#
                  q = quotInt32X8# x y
                  r = remInt32X8# x y
                  s6 = writeInt32ArrayAsInt32X8# out 0# q s5
              in writeInt32ArrayAsInt32X8# out 8# r s6

{-# NOINLINE vecEdgeInt32X16 #-}
-- | Edge probe over @Int32X16@ (see module header).
vecEdgeInt32X16 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt32X16 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillI32 (andI# set0 3#) (maskSalt# salt0) 16# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt32ArrayAsInt32X16# xa 0#
                  y = indexInt32ArrayAsInt32X16# ya 0#
                  q = quotInt32X16# x y
                  r = remInt32X16# x y
                  s6 = writeInt32ArrayAsInt32X16# out 0# q s5
              in writeInt32ArrayAsInt32X16# out 16# r s6

{-# NOINLINE vecEdgeInt64X2 #-}
-- | Edge probe over @Int64X2@ (see module header).
vecEdgeInt64X2 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt64X2 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillI64 (andI# set0 3#) (maskSalt# salt0) 2# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt64ArrayAsInt64X2# xa 0#
                  y = indexInt64ArrayAsInt64X2# ya 0#
                  q = quotInt64X2# x y
                  r = remInt64X2# x y
                  s6 = writeInt64ArrayAsInt64X2# out 0# q s5
              in writeInt64ArrayAsInt64X2# out 2# r s6

{-# NOINLINE vecEdgeInt64X4 #-}
-- | Edge probe over @Int64X4@ (see module header).
vecEdgeInt64X4 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt64X4 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillI64 (andI# set0 3#) (maskSalt# salt0) 4# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt64ArrayAsInt64X4# xa 0#
                  y = indexInt64ArrayAsInt64X4# ya 0#
                  q = quotInt64X4# x y
                  r = remInt64X4# x y
                  s6 = writeInt64ArrayAsInt64X4# out 0# q s5
              in writeInt64ArrayAsInt64X4# out 4# r s6

{-# NOINLINE vecEdgeInt64X8 #-}
-- | Edge probe over @Int64X8@ (see module header).
vecEdgeInt64X8 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeInt64X8 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillI64 (andI# set0 3#) (maskSalt# salt0) 8# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexInt64ArrayAsInt64X8# xa 0#
                  y = indexInt64ArrayAsInt64X8# ya 0#
                  q = quotInt64X8# x y
                  r = remInt64X8# x y
                  s6 = writeInt64ArrayAsInt64X8# out 0# q s5
              in writeInt64ArrayAsInt64X8# out 8# r s6

{-# NOINLINE vecEdgeWord8X16 #-}
-- | Edge probe over @Word8X16@ (see module header).
vecEdgeWord8X16 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord8X16 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillW8 (andI# set0 3#) (maskSalt# salt0) 16# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord8ArrayAsWord8X16# xa 0#
                  y = indexWord8ArrayAsWord8X16# ya 0#
                  q = quotWord8X16# x y
                  r = remWord8X16# x y
                  s6 = writeWord8ArrayAsWord8X16# out 0# q s5
              in writeWord8ArrayAsWord8X16# out 16# r s6

{-# NOINLINE vecEdgeWord8X32 #-}
-- | Edge probe over @Word8X32@ (see module header).
vecEdgeWord8X32 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord8X32 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillW8 (andI# set0 3#) (maskSalt# salt0) 32# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord8ArrayAsWord8X32# xa 0#
                  y = indexWord8ArrayAsWord8X32# ya 0#
                  q = quotWord8X32# x y
                  r = remWord8X32# x y
                  s6 = writeWord8ArrayAsWord8X32# out 0# q s5
              in writeWord8ArrayAsWord8X32# out 32# r s6

{-# NOINLINE vecEdgeWord8X64 #-}
-- | Edge probe over @Word8X64@ (see module header).
vecEdgeWord8X64 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord8X64 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillW8 (andI# set0 3#) (maskSalt# salt0) 64# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord8ArrayAsWord8X64# xa 0#
                  y = indexWord8ArrayAsWord8X64# ya 0#
                  q = quotWord8X64# x y
                  r = remWord8X64# x y
                  s6 = writeWord8ArrayAsWord8X64# out 0# q s5
              in writeWord8ArrayAsWord8X64# out 64# r s6

{-# NOINLINE vecEdgeWord16X8 #-}
-- | Edge probe over @Word16X8@ (see module header).
vecEdgeWord16X8 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord16X8 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillW16 (andI# set0 3#) (maskSalt# salt0) 8# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord16ArrayAsWord16X8# xa 0#
                  y = indexWord16ArrayAsWord16X8# ya 0#
                  q = quotWord16X8# x y
                  r = remWord16X8# x y
                  s6 = writeWord16ArrayAsWord16X8# out 0# q s5
              in writeWord16ArrayAsWord16X8# out 8# r s6

{-# NOINLINE vecEdgeWord16X16 #-}
-- | Edge probe over @Word16X16@ (see module header).
vecEdgeWord16X16 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord16X16 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillW16 (andI# set0 3#) (maskSalt# salt0) 16# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord16ArrayAsWord16X16# xa 0#
                  y = indexWord16ArrayAsWord16X16# ya 0#
                  q = quotWord16X16# x y
                  r = remWord16X16# x y
                  s6 = writeWord16ArrayAsWord16X16# out 0# q s5
              in writeWord16ArrayAsWord16X16# out 16# r s6

{-# NOINLINE vecEdgeWord16X32 #-}
-- | Edge probe over @Word16X32@ (see module header).
vecEdgeWord16X32 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord16X32 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillW16 (andI# set0 3#) (maskSalt# salt0) 32# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord16ArrayAsWord16X32# xa 0#
                  y = indexWord16ArrayAsWord16X32# ya 0#
                  q = quotWord16X32# x y
                  r = remWord16X32# x y
                  s6 = writeWord16ArrayAsWord16X32# out 0# q s5
              in writeWord16ArrayAsWord16X32# out 32# r s6

{-# NOINLINE vecEdgeWord32X4 #-}
-- | Edge probe over @Word32X4@ (see module header).
vecEdgeWord32X4 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord32X4 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillW32 (andI# set0 3#) (maskSalt# salt0) 4# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord32ArrayAsWord32X4# xa 0#
                  y = indexWord32ArrayAsWord32X4# ya 0#
                  q = quotWord32X4# x y
                  r = remWord32X4# x y
                  s6 = writeWord32ArrayAsWord32X4# out 0# q s5
              in writeWord32ArrayAsWord32X4# out 4# r s6

{-# NOINLINE vecEdgeWord32X8 #-}
-- | Edge probe over @Word32X8@ (see module header).
vecEdgeWord32X8 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord32X8 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillW32 (andI# set0 3#) (maskSalt# salt0) 8# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord32ArrayAsWord32X8# xa 0#
                  y = indexWord32ArrayAsWord32X8# ya 0#
                  q = quotWord32X8# x y
                  r = remWord32X8# x y
                  s6 = writeWord32ArrayAsWord32X8# out 0# q s5
              in writeWord32ArrayAsWord32X8# out 8# r s6

{-# NOINLINE vecEdgeWord32X16 #-}
-- | Edge probe over @Word32X16@ (see module header).
vecEdgeWord32X16 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord32X16 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillW32 (andI# set0 3#) (maskSalt# salt0) 16# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord32ArrayAsWord32X16# xa 0#
                  y = indexWord32ArrayAsWord32X16# ya 0#
                  q = quotWord32X16# x y
                  r = remWord32X16# x y
                  s6 = writeWord32ArrayAsWord32X16# out 0# q s5
              in writeWord32ArrayAsWord32X16# out 16# r s6

{-# NOINLINE vecEdgeWord64X2 #-}
-- | Edge probe over @Word64X2@ (see module header).
vecEdgeWord64X2 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord64X2 set0 salt0 out s0 =
  case newByteArray# 16# s0 of
    (# s1, mx #) -> case newByteArray# 16# s1 of
      (# s2, my #) -> case fillW64 (andI# set0 3#) (maskSalt# salt0) 2# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord64ArrayAsWord64X2# xa 0#
                  y = indexWord64ArrayAsWord64X2# ya 0#
                  q = quotWord64X2# x y
                  r = remWord64X2# x y
                  s6 = writeWord64ArrayAsWord64X2# out 0# q s5
              in writeWord64ArrayAsWord64X2# out 2# r s6

{-# NOINLINE vecEdgeWord64X4 #-}
-- | Edge probe over @Word64X4@ (see module header).
vecEdgeWord64X4 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord64X4 set0 salt0 out s0 =
  case newByteArray# 32# s0 of
    (# s1, mx #) -> case newByteArray# 32# s1 of
      (# s2, my #) -> case fillW64 (andI# set0 3#) (maskSalt# salt0) 4# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord64ArrayAsWord64X4# xa 0#
                  y = indexWord64ArrayAsWord64X4# ya 0#
                  q = quotWord64X4# x y
                  r = remWord64X4# x y
                  s6 = writeWord64ArrayAsWord64X4# out 0# q s5
              in writeWord64ArrayAsWord64X4# out 4# r s6

{-# NOINLINE vecEdgeWord64X8 #-}
-- | Edge probe over @Word64X8@ (see module header).
vecEdgeWord64X8 :: Int# -> Int# -> MutableByteArray# s -> State# s -> State# s
vecEdgeWord64X8 set0 salt0 out s0 =
  case newByteArray# 64# s0 of
    (# s1, mx #) -> case newByteArray# 64# s1 of
      (# s2, my #) -> case fillW64 (andI# set0 3#) (maskSalt# salt0) 8# mx my 0# s2 of
        s3 -> case unsafeFreezeByteArray# mx s3 of
          (# s4, xa #) -> case unsafeFreezeByteArray# my s4 of
            (# s5, ya #) ->
              let x = indexWord64ArrayAsWord64X8# xa 0#
                  y = indexWord64ArrayAsWord64X8# ya 0#
                  q = quotWord64X8# x y
                  r = remWord64X8# x y
                  s6 = writeWord64ArrayAsWord64X8# out 0# q s5
              in writeWord64ArrayAsWord64X8# out 8# r s6

-- Tag folds over the 2*N output lanes: @out -> bound -> i ->
-- acc -> s@. Each lane advances the rolling tag (@acc * 131 + v@,
-- seed 0, dense order q_0..q_{N-1}, r_0..r_{N-1}); widening matches
-- 'toSigned64' (sign-extend signed lanes, zero-extend unsigned
-- lanes) and @*#@/@+#@ wrap mod 2^64, exactly like 'entryChecksum'.
-- Position-sensitive by construction: a lane permutation or q/r slot
-- swap reorders the folded sequence and changes the tag (up to a
-- 2^-64 accidental collision), unlike the former equal-weight sum.
-- 'VecIntDivEdgeModel.diffEdge' localizes any tag disagreement to
-- exact lanes and ops over these same dense lanes.

-- | One rolling-tag step: @acc * 131 + v@ with wrapping 'Int#' ops.
-- MUST MATCH 'VecIntDivEdgeModel.tagStep' (multiplier 'tagMult').
tagStep# :: Int# -> Int# -> Int#
tagStep# acc v = (acc *# 131#) +# v

tagI8 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagI8 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readInt8Array# out i s of
    (# s1, v #) -> tagI8 out bound (i +# 1#) (tagStep# acc (int8ToInt# v)) s1

tagW8 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagW8 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readWord8Array# out i s of
    (# s1, v #) -> tagW8 out bound (i +# 1#) (tagStep# acc (word2Int# (word8ToWord# v))) s1

tagI16 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagI16 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readInt16Array# out i s of
    (# s1, v #) -> tagI16 out bound (i +# 1#) (tagStep# acc (int16ToInt# v)) s1

tagW16 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagW16 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readWord16Array# out i s of
    (# s1, v #) -> tagW16 out bound (i +# 1#) (tagStep# acc (word2Int# (word16ToWord# v))) s1

tagI32 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagI32 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readInt32Array# out i s of
    (# s1, v #) -> tagI32 out bound (i +# 1#) (tagStep# acc (int32ToInt# v)) s1

tagW32 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagW32 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readWord32Array# out i s of
    (# s1, v #) -> tagW32 out bound (i +# 1#) (tagStep# acc (word2Int# (word32ToWord# v))) s1

tagI64 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagI64 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readIntArray# out i s of
    (# s1, v #) -> tagI64 out bound (i +# 1#) (tagStep# acc v) s1

tagW64 :: MutableByteArray# RealWorld -> Int# -> Int# -> Int# -> State# RealWorld -> (# State# RealWorld, Int# #)
tagW64 out bound i acc s = case i ==# bound of
  1# -> (# s, acc #)
  _ -> case readWordArray# out i s of
    (# s1, v #) -> tagW64 out bound (i +# 1#) (tagStep# acc (word2Int# v)) s1

-- Per-kind @set -> salt -> checksum@ wrappers. Each allocates the
-- 2*N-lane output array, runs its probe, and folds the lanes with
-- the position-sensitive tag step. The febuild entry
-- ('VecIntDivEntry.entry') dispatches here. A tag disagreement
-- against 'VecIntDivEdgeModel.entryChecksum' (oracle side) or
-- 'VecIntDivEdgeModel.tagObserved' (observed-lane side) is localized
-- to exact lanes and ops by 'VecIntDivEdgeModel.diffEdge'.

{-# NOINLINE edgeEntryInt8X16 #-}
-- | @set -> salt -> checksum@ over @Int8X16@ (see module header).
edgeEntryInt8X16 :: Int# -> Int# -> Int#
edgeEntryInt8X16 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt8X16 set salt out s1 of
      s2 -> tagI8 out 32# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt8X32 #-}
-- | @set -> salt -> checksum@ over @Int8X32@ (see module header).
edgeEntryInt8X32 :: Int# -> Int# -> Int#
edgeEntryInt8X32 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt8X32 set salt out s1 of
      s2 -> tagI8 out 64# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt8X64 #-}
-- | @set -> salt -> checksum@ over @Int8X64@ (see module header).
edgeEntryInt8X64 :: Int# -> Int# -> Int#
edgeEntryInt8X64 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt8X64 set salt out s1 of
      s2 -> tagI8 out 128# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt16X8 #-}
-- | @set -> salt -> checksum@ over @Int16X8@ (see module header).
edgeEntryInt16X8 :: Int# -> Int# -> Int#
edgeEntryInt16X8 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt16X8 set salt out s1 of
      s2 -> tagI16 out 16# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt16X16 #-}
-- | @set -> salt -> checksum@ over @Int16X16@ (see module header).
edgeEntryInt16X16 :: Int# -> Int# -> Int#
edgeEntryInt16X16 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt16X16 set salt out s1 of
      s2 -> tagI16 out 32# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt16X32 #-}
-- | @set -> salt -> checksum@ over @Int16X32@ (see module header).
edgeEntryInt16X32 :: Int# -> Int# -> Int#
edgeEntryInt16X32 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt16X32 set salt out s1 of
      s2 -> tagI16 out 64# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt32X4 #-}
-- | @set -> salt -> checksum@ over @Int32X4@ (see module header).
edgeEntryInt32X4 :: Int# -> Int# -> Int#
edgeEntryInt32X4 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt32X4 set salt out s1 of
      s2 -> tagI32 out 8# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt32X8 #-}
-- | @set -> salt -> checksum@ over @Int32X8@ (see module header).
edgeEntryInt32X8 :: Int# -> Int# -> Int#
edgeEntryInt32X8 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt32X8 set salt out s1 of
      s2 -> tagI32 out 16# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt32X16 #-}
-- | @set -> salt -> checksum@ over @Int32X16@ (see module header).
edgeEntryInt32X16 :: Int# -> Int# -> Int#
edgeEntryInt32X16 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt32X16 set salt out s1 of
      s2 -> tagI32 out 32# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt64X2 #-}
-- | @set -> salt -> checksum@ over @Int64X2@ (see module header).
edgeEntryInt64X2 :: Int# -> Int# -> Int#
edgeEntryInt64X2 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeInt64X2 set salt out s1 of
      s2 -> tagI64 out 4# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt64X4 #-}
-- | @set -> salt -> checksum@ over @Int64X4@ (see module header).
edgeEntryInt64X4 :: Int# -> Int# -> Int#
edgeEntryInt64X4 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeInt64X4 set salt out s1 of
      s2 -> tagI64 out 8# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryInt64X8 #-}
-- | @set -> salt -> checksum@ over @Int64X8@ (see module header).
edgeEntryInt64X8 :: Int# -> Int# -> Int#
edgeEntryInt64X8 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeInt64X8 set salt out s1 of
      s2 -> tagI64 out 16# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord8X16 #-}
-- | @set -> salt -> checksum@ over @Word8X16@ (see module header).
edgeEntryWord8X16 :: Int# -> Int# -> Int#
edgeEntryWord8X16 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord8X16 set salt out s1 of
      s2 -> tagW8 out 32# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord8X32 #-}
-- | @set -> salt -> checksum@ over @Word8X32@ (see module header).
edgeEntryWord8X32 :: Int# -> Int# -> Int#
edgeEntryWord8X32 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord8X32 set salt out s1 of
      s2 -> tagW8 out 64# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord8X64 #-}
-- | @set -> salt -> checksum@ over @Word8X64@ (see module header).
edgeEntryWord8X64 :: Int# -> Int# -> Int#
edgeEntryWord8X64 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord8X64 set salt out s1 of
      s2 -> tagW8 out 128# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord16X8 #-}
-- | @set -> salt -> checksum@ over @Word16X8@ (see module header).
edgeEntryWord16X8 :: Int# -> Int# -> Int#
edgeEntryWord16X8 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord16X8 set salt out s1 of
      s2 -> tagW16 out 16# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord16X16 #-}
-- | @set -> salt -> checksum@ over @Word16X16@ (see module header).
edgeEntryWord16X16 :: Int# -> Int# -> Int#
edgeEntryWord16X16 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord16X16 set salt out s1 of
      s2 -> tagW16 out 32# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord16X32 #-}
-- | @set -> salt -> checksum@ over @Word16X32@ (see module header).
edgeEntryWord16X32 :: Int# -> Int# -> Int#
edgeEntryWord16X32 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord16X32 set salt out s1 of
      s2 -> tagW16 out 64# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord32X4 #-}
-- | @set -> salt -> checksum@ over @Word32X4@ (see module header).
edgeEntryWord32X4 :: Int# -> Int# -> Int#
edgeEntryWord32X4 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord32X4 set salt out s1 of
      s2 -> tagW32 out 8# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord32X8 #-}
-- | @set -> salt -> checksum@ over @Word32X8@ (see module header).
edgeEntryWord32X8 :: Int# -> Int# -> Int#
edgeEntryWord32X8 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord32X8 set salt out s1 of
      s2 -> tagW32 out 16# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord32X16 #-}
-- | @set -> salt -> checksum@ over @Word32X16@ (see module header).
edgeEntryWord32X16 :: Int# -> Int# -> Int#
edgeEntryWord32X16 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord32X16 set salt out s1 of
      s2 -> tagW32 out 32# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord64X2 #-}
-- | @set -> salt -> checksum@ over @Word64X2@ (see module header).
edgeEntryWord64X2 :: Int# -> Int# -> Int#
edgeEntryWord64X2 set salt =
  case runRW# (\s0 -> case newByteArray# 32# s0 of
    (# s1, out #) -> case vecEdgeWord64X2 set salt out s1 of
      s2 -> tagW64 out 4# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord64X4 #-}
-- | @set -> salt -> checksum@ over @Word64X4@ (see module header).
edgeEntryWord64X4 :: Int# -> Int# -> Int#
edgeEntryWord64X4 set salt =
  case runRW# (\s0 -> case newByteArray# 64# s0 of
    (# s1, out #) -> case vecEdgeWord64X4 set salt out s1 of
      s2 -> tagW64 out 8# 0# 0# s2) of
    (# _, c #) -> c

{-# NOINLINE edgeEntryWord64X8 #-}
-- | @set -> salt -> checksum@ over @Word64X8@ (see module header).
edgeEntryWord64X8 :: Int# -> Int# -> Int#
edgeEntryWord64X8 set salt =
  case runRW# (\s0 -> case newByteArray# 128# s0 of
    (# s1, out #) -> case vecEdgeWord64X8 set salt out s1 of
      s2 -> tagW64 out 16# 0# 0# s2) of
    (# _, c #) -> c
