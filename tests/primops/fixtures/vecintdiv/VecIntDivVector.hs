-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module VecIntDivVector
  ( vecQuotRemInt8X16
  , vecQuotRemInt8X32
  , vecQuotRemInt8X64
  , vecQuotRemInt16X8
  , vecQuotRemInt16X16
  , vecQuotRemInt16X32
  , vecQuotRemInt32X4
  , vecQuotRemInt32X8
  , vecQuotRemInt32X16
  , vecQuotRemInt64X2
  , vecQuotRemInt64X4
  , vecQuotRemInt64X8
  , vecQuotRemWord8X16
  , vecQuotRemWord8X32
  , vecQuotRemWord8X64
  , vecQuotRemWord16X8
  , vecQuotRemWord16X16
  , vecQuotRemWord16X32
  , vecQuotRemWord32X4
  , vecQuotRemWord32X8
  , vecQuotRemWord32X16
  , vecQuotRemWord64X2
  , vecQuotRemWord64X4
  , vecQuotRemWord64X8
  ) where

import GHC.Exts

-- One NOINLINE operator per concrete integral vector kind (24 total).
-- Each applies the actual quot<E>X<N># and rem<E>X<N># primops to the
-- vectors at scalar element 0 of the two input arrays, then writes the
-- quotient vector at scalar element 0 and the remainder vector at scalar
-- element N of the output array (2*N scalar elements, dense lane order).
-- Inputs are caller-supplied arrays: no top-level unlifted bindings, and
-- every lane pattern stays runtime-varying for O0/O1 primop survival.
--
-- Input-row contract (shared with VecIntDivScalarModel/VecIntDivDriver):
-- lane 0 is MIN/1; lanes 1..min(3,N-1) continue the boundary table
-- [MIN/2, MAX/-1 signed | MAX/MAX unsigned, 0/1]; lane N-1 is always
-- varying; every other lane i follows
--   x = wrap(3a + 7i + (odd i ? 0x51 : 0))
--   y = nz(wrap(3b + 5i + 1 + (odd i ? 0x23 : 0))), nz(0) = 1.
-- Zero-divisor rows never appear here; that edge is INTDIV-EDGE-001.

{-# NOINLINE vecQuotRemInt8X16 #-}
-- | @quotInt8X16#@/@remInt8X16#@ over @Int8X16@ (see module header).
vecQuotRemInt8X16 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt8X16 xa ya out s0 =
  let x = indexInt8ArrayAsInt8X16# xa 0#
      y = indexInt8ArrayAsInt8X16# ya 0#
      q = quotInt8X16# x y
      r = remInt8X16# x y
      s1 = writeInt8ArrayAsInt8X16# out 0# q s0
  in writeInt8ArrayAsInt8X16# out 16# r s1

{-# NOINLINE vecQuotRemInt8X32 #-}
-- | @quotInt8X32#@/@remInt8X32#@ over @Int8X32@ (see module header).
vecQuotRemInt8X32 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt8X32 xa ya out s0 =
  let x = indexInt8ArrayAsInt8X32# xa 0#
      y = indexInt8ArrayAsInt8X32# ya 0#
      q = quotInt8X32# x y
      r = remInt8X32# x y
      s1 = writeInt8ArrayAsInt8X32# out 0# q s0
  in writeInt8ArrayAsInt8X32# out 32# r s1

{-# NOINLINE vecQuotRemInt8X64 #-}
-- | @quotInt8X64#@/@remInt8X64#@ over @Int8X64@ (see module header).
vecQuotRemInt8X64 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt8X64 xa ya out s0 =
  let x = indexInt8ArrayAsInt8X64# xa 0#
      y = indexInt8ArrayAsInt8X64# ya 0#
      q = quotInt8X64# x y
      r = remInt8X64# x y
      s1 = writeInt8ArrayAsInt8X64# out 0# q s0
  in writeInt8ArrayAsInt8X64# out 64# r s1

{-# NOINLINE vecQuotRemInt16X8 #-}
-- | @quotInt16X8#@/@remInt16X8#@ over @Int16X8@ (see module header).
vecQuotRemInt16X8 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt16X8 xa ya out s0 =
  let x = indexInt16ArrayAsInt16X8# xa 0#
      y = indexInt16ArrayAsInt16X8# ya 0#
      q = quotInt16X8# x y
      r = remInt16X8# x y
      s1 = writeInt16ArrayAsInt16X8# out 0# q s0
  in writeInt16ArrayAsInt16X8# out 8# r s1

{-# NOINLINE vecQuotRemInt16X16 #-}
-- | @quotInt16X16#@/@remInt16X16#@ over @Int16X16@ (see module header).
vecQuotRemInt16X16 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt16X16 xa ya out s0 =
  let x = indexInt16ArrayAsInt16X16# xa 0#
      y = indexInt16ArrayAsInt16X16# ya 0#
      q = quotInt16X16# x y
      r = remInt16X16# x y
      s1 = writeInt16ArrayAsInt16X16# out 0# q s0
  in writeInt16ArrayAsInt16X16# out 16# r s1

{-# NOINLINE vecQuotRemInt16X32 #-}
-- | @quotInt16X32#@/@remInt16X32#@ over @Int16X32@ (see module header).
vecQuotRemInt16X32 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt16X32 xa ya out s0 =
  let x = indexInt16ArrayAsInt16X32# xa 0#
      y = indexInt16ArrayAsInt16X32# ya 0#
      q = quotInt16X32# x y
      r = remInt16X32# x y
      s1 = writeInt16ArrayAsInt16X32# out 0# q s0
  in writeInt16ArrayAsInt16X32# out 32# r s1

{-# NOINLINE vecQuotRemInt32X4 #-}
-- | @quotInt32X4#@/@remInt32X4#@ over @Int32X4@ (see module header).
vecQuotRemInt32X4 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt32X4 xa ya out s0 =
  let x = indexInt32ArrayAsInt32X4# xa 0#
      y = indexInt32ArrayAsInt32X4# ya 0#
      q = quotInt32X4# x y
      r = remInt32X4# x y
      s1 = writeInt32ArrayAsInt32X4# out 0# q s0
  in writeInt32ArrayAsInt32X4# out 4# r s1

{-# NOINLINE vecQuotRemInt32X8 #-}
-- | @quotInt32X8#@/@remInt32X8#@ over @Int32X8@ (see module header).
vecQuotRemInt32X8 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt32X8 xa ya out s0 =
  let x = indexInt32ArrayAsInt32X8# xa 0#
      y = indexInt32ArrayAsInt32X8# ya 0#
      q = quotInt32X8# x y
      r = remInt32X8# x y
      s1 = writeInt32ArrayAsInt32X8# out 0# q s0
  in writeInt32ArrayAsInt32X8# out 8# r s1

{-# NOINLINE vecQuotRemInt32X16 #-}
-- | @quotInt32X16#@/@remInt32X16#@ over @Int32X16@ (see module header).
vecQuotRemInt32X16 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt32X16 xa ya out s0 =
  let x = indexInt32ArrayAsInt32X16# xa 0#
      y = indexInt32ArrayAsInt32X16# ya 0#
      q = quotInt32X16# x y
      r = remInt32X16# x y
      s1 = writeInt32ArrayAsInt32X16# out 0# q s0
  in writeInt32ArrayAsInt32X16# out 16# r s1

{-# NOINLINE vecQuotRemInt64X2 #-}
-- | @quotInt64X2#@/@remInt64X2#@ over @Int64X2@ (see module header).
vecQuotRemInt64X2 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt64X2 xa ya out s0 =
  let x = indexInt64ArrayAsInt64X2# xa 0#
      y = indexInt64ArrayAsInt64X2# ya 0#
      q = quotInt64X2# x y
      r = remInt64X2# x y
      s1 = writeInt64ArrayAsInt64X2# out 0# q s0
  in writeInt64ArrayAsInt64X2# out 2# r s1

{-# NOINLINE vecQuotRemInt64X4 #-}
-- | @quotInt64X4#@/@remInt64X4#@ over @Int64X4@ (see module header).
vecQuotRemInt64X4 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt64X4 xa ya out s0 =
  let x = indexInt64ArrayAsInt64X4# xa 0#
      y = indexInt64ArrayAsInt64X4# ya 0#
      q = quotInt64X4# x y
      r = remInt64X4# x y
      s1 = writeInt64ArrayAsInt64X4# out 0# q s0
  in writeInt64ArrayAsInt64X4# out 4# r s1

{-# NOINLINE vecQuotRemInt64X8 #-}
-- | @quotInt64X8#@/@remInt64X8#@ over @Int64X8@ (see module header).
vecQuotRemInt64X8 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemInt64X8 xa ya out s0 =
  let x = indexInt64ArrayAsInt64X8# xa 0#
      y = indexInt64ArrayAsInt64X8# ya 0#
      q = quotInt64X8# x y
      r = remInt64X8# x y
      s1 = writeInt64ArrayAsInt64X8# out 0# q s0
  in writeInt64ArrayAsInt64X8# out 8# r s1

{-# NOINLINE vecQuotRemWord8X16 #-}
-- | @quotWord8X16#@/@remWord8X16#@ over @Word8X16@ (see module header).
vecQuotRemWord8X16 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord8X16 xa ya out s0 =
  let x = indexWord8ArrayAsWord8X16# xa 0#
      y = indexWord8ArrayAsWord8X16# ya 0#
      q = quotWord8X16# x y
      r = remWord8X16# x y
      s1 = writeWord8ArrayAsWord8X16# out 0# q s0
  in writeWord8ArrayAsWord8X16# out 16# r s1

{-# NOINLINE vecQuotRemWord8X32 #-}
-- | @quotWord8X32#@/@remWord8X32#@ over @Word8X32@ (see module header).
vecQuotRemWord8X32 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord8X32 xa ya out s0 =
  let x = indexWord8ArrayAsWord8X32# xa 0#
      y = indexWord8ArrayAsWord8X32# ya 0#
      q = quotWord8X32# x y
      r = remWord8X32# x y
      s1 = writeWord8ArrayAsWord8X32# out 0# q s0
  in writeWord8ArrayAsWord8X32# out 32# r s1

{-# NOINLINE vecQuotRemWord8X64 #-}
-- | @quotWord8X64#@/@remWord8X64#@ over @Word8X64@ (see module header).
vecQuotRemWord8X64 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord8X64 xa ya out s0 =
  let x = indexWord8ArrayAsWord8X64# xa 0#
      y = indexWord8ArrayAsWord8X64# ya 0#
      q = quotWord8X64# x y
      r = remWord8X64# x y
      s1 = writeWord8ArrayAsWord8X64# out 0# q s0
  in writeWord8ArrayAsWord8X64# out 64# r s1

{-# NOINLINE vecQuotRemWord16X8 #-}
-- | @quotWord16X8#@/@remWord16X8#@ over @Word16X8@ (see module header).
vecQuotRemWord16X8 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord16X8 xa ya out s0 =
  let x = indexWord16ArrayAsWord16X8# xa 0#
      y = indexWord16ArrayAsWord16X8# ya 0#
      q = quotWord16X8# x y
      r = remWord16X8# x y
      s1 = writeWord16ArrayAsWord16X8# out 0# q s0
  in writeWord16ArrayAsWord16X8# out 8# r s1

{-# NOINLINE vecQuotRemWord16X16 #-}
-- | @quotWord16X16#@/@remWord16X16#@ over @Word16X16@ (see module header).
vecQuotRemWord16X16 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord16X16 xa ya out s0 =
  let x = indexWord16ArrayAsWord16X16# xa 0#
      y = indexWord16ArrayAsWord16X16# ya 0#
      q = quotWord16X16# x y
      r = remWord16X16# x y
      s1 = writeWord16ArrayAsWord16X16# out 0# q s0
  in writeWord16ArrayAsWord16X16# out 16# r s1

{-# NOINLINE vecQuotRemWord16X32 #-}
-- | @quotWord16X32#@/@remWord16X32#@ over @Word16X32@ (see module header).
vecQuotRemWord16X32 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord16X32 xa ya out s0 =
  let x = indexWord16ArrayAsWord16X32# xa 0#
      y = indexWord16ArrayAsWord16X32# ya 0#
      q = quotWord16X32# x y
      r = remWord16X32# x y
      s1 = writeWord16ArrayAsWord16X32# out 0# q s0
  in writeWord16ArrayAsWord16X32# out 32# r s1

{-# NOINLINE vecQuotRemWord32X4 #-}
-- | @quotWord32X4#@/@remWord32X4#@ over @Word32X4@ (see module header).
vecQuotRemWord32X4 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord32X4 xa ya out s0 =
  let x = indexWord32ArrayAsWord32X4# xa 0#
      y = indexWord32ArrayAsWord32X4# ya 0#
      q = quotWord32X4# x y
      r = remWord32X4# x y
      s1 = writeWord32ArrayAsWord32X4# out 0# q s0
  in writeWord32ArrayAsWord32X4# out 4# r s1

{-# NOINLINE vecQuotRemWord32X8 #-}
-- | @quotWord32X8#@/@remWord32X8#@ over @Word32X8@ (see module header).
vecQuotRemWord32X8 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord32X8 xa ya out s0 =
  let x = indexWord32ArrayAsWord32X8# xa 0#
      y = indexWord32ArrayAsWord32X8# ya 0#
      q = quotWord32X8# x y
      r = remWord32X8# x y
      s1 = writeWord32ArrayAsWord32X8# out 0# q s0
  in writeWord32ArrayAsWord32X8# out 8# r s1

{-# NOINLINE vecQuotRemWord32X16 #-}
-- | @quotWord32X16#@/@remWord32X16#@ over @Word32X16@ (see module header).
vecQuotRemWord32X16 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord32X16 xa ya out s0 =
  let x = indexWord32ArrayAsWord32X16# xa 0#
      y = indexWord32ArrayAsWord32X16# ya 0#
      q = quotWord32X16# x y
      r = remWord32X16# x y
      s1 = writeWord32ArrayAsWord32X16# out 0# q s0
  in writeWord32ArrayAsWord32X16# out 16# r s1

{-# NOINLINE vecQuotRemWord64X2 #-}
-- | @quotWord64X2#@/@remWord64X2#@ over @Word64X2@ (see module header).
vecQuotRemWord64X2 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord64X2 xa ya out s0 =
  let x = indexWord64ArrayAsWord64X2# xa 0#
      y = indexWord64ArrayAsWord64X2# ya 0#
      q = quotWord64X2# x y
      r = remWord64X2# x y
      s1 = writeWord64ArrayAsWord64X2# out 0# q s0
  in writeWord64ArrayAsWord64X2# out 2# r s1

{-# NOINLINE vecQuotRemWord64X4 #-}
-- | @quotWord64X4#@/@remWord64X4#@ over @Word64X4@ (see module header).
vecQuotRemWord64X4 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord64X4 xa ya out s0 =
  let x = indexWord64ArrayAsWord64X4# xa 0#
      y = indexWord64ArrayAsWord64X4# ya 0#
      q = quotWord64X4# x y
      r = remWord64X4# x y
      s1 = writeWord64ArrayAsWord64X4# out 0# q s0
  in writeWord64ArrayAsWord64X4# out 4# r s1

{-# NOINLINE vecQuotRemWord64X8 #-}
-- | @quotWord64X8#@/@remWord64X8#@ over @Word64X8@ (see module header).
vecQuotRemWord64X8 :: ByteArray# -> ByteArray# -> MutableByteArray# s -> State# s -> State# s
vecQuotRemWord64X8 xa ya out s0 =
  let x = indexWord64ArrayAsWord64X8# xa 0#
      y = indexWord64ArrayAsWord64X8# ya 0#
      q = quotWord64X8# x y
      r = remWord64X8# x y
      s1 = writeWord64ArrayAsWord64X8# out 0# q s0
  in writeWord64ArrayAsWord64X8# out 8# r s1
