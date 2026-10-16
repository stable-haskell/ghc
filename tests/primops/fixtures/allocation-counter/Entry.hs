-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Real thread allocation-counter observations for the alloc-counters slice.
--
-- 'entrySelf64' pins @setThreadAllocationCounter#@ (@Int64# -> State#
-- RealWorld -> State# RealWorld@) followed by a tight read through the
-- pinned current-thread getter @getThreadAllocationCounter#@ (@State#
-- RealWorld -> (# State# RealWorld, Int64# #)@, foreign prim
-- @stg_getThreadAllocationCounterzh@ in @GHC.Internal.Prim.Ext@); the
-- observed counter is returned, never the input projected back.
-- 'entryOtherSelf64' does the same through
-- @setOtherThreadAllocationCounter#@ (@Int64# -> ThreadId# -> State#
-- RealWorld -> State# RealWorld@) addressed at our own 'ThreadId#'
-- (via @myThreadId#@). Pinned setter shapes:
-- @compiler\/GHC\/Builtin\/primops.txt.pp:4039-4053@.
--
-- The raw other-thread getter @stg_getOtherThreadAllocationCounterzh@
-- (@ThreadId#@ + @State#@ -> @Int64#@) IS declared in pinned
-- @GHC.Internal.AllocationLimitHandler.hs:78-89@ (boxed path via
-- @getAllocationCounterFor@); it is only absent from @Prim.Ext@
-- (:88-91 exports just the current getter). Cross-thread observation
-- therefore has TWO pinned paths, both kept: the raw/boxed other
-- getter AND peer self-reading (see @NativeMain@ @other-cross@ arm).
-- Caveat (pinned @PrimOps.cmm:2631-2639@): the other getter reads raw
-- @alloc_limit@ and ignores the target's current nursery chunk, while
-- the current getter subtracts the @Hp@ offset. Raw other-counter
-- deltas around a running/same thread's small allocation are NOT an
-- exact native=JVM oracle for the zero-nursery target: keep the
-- observations with robust independent assertions, never blind
-- byte-compare or normalize differences away. The tight current
-- set/get/allocation arm is the first exact runnable slice.
--
-- Frozen semantics (downwards BYTES, set replaces, wrap; current-offset
-- 0 no-nursery, other raw) live in @AllocationCounterOps@. The tight
-- set-then-get entries below allocate nothing between the two primops,
-- so native roundtrips are exact (the @(v+o)-o==v@ cancellation holds
-- mod 2^64 even at wrap-adjacent values, and no heap check sits
-- between the primops). Allocation LIMITS stay refused scope: no
-- limit enable\/disable or breach delivery is exercised here.
--
-- MERGED: charging-continuation entries below (real allocation bracketing).
-- Charging continuation (this slice): 'entryReadSelf', 'entrySetReadSelf',
-- 'entryAllocDelta', and 'entryTouchAlloc' add REAL observations around REAL
-- compiled-Haskell allocations. Reads use the pinned foreign-prim getter
-- @getThreadAllocationCounter#@ (@GHC.Internal.Prim.Ext@, re-exported by
-- @GHC.Exts@; @stg_getThreadAllocationCounterzh@ at @rts\/PrimOps.cmm:2631@).
-- The other-thread raw getter @getOtherThreadAllocationCounter#@ is
-- module-private to @GHC.Internal.AllocationLimitHandler@ (only the boxed
-- @getAllocationCounterFor@\/@setAllocationCounterFor@ are exported), so
-- other-target reads stay boxed in @NativeMain@; 'entryTouchAlloc' performs
-- a real allocation with NO counter contact so the driver can bracket it
-- with other-target reads.
--
-- Allocation bracketing is strict by 'State#' threading (all legs are
-- @ReadWriteEffect@\/out-of-line with the token threaded through
-- set/read/alloc/touch/size/read), and every entry is @NOINLINE@ so no read
-- floats across an allocation. The array is retained through a data
-- dependency (byte 0 is written and read back into the returned checksum;
-- the state-threaded size is observed too), so the allocation cannot be
-- dropped. No row projects a constant: every printed number is observed.
-- Native outputs are UNCOOKED and recorded only by leased execution (this
-- slice performs no GHC capture beyond @-fno-code@ typecheck); no
-- native-vs-JVM equality is claimed here (native accounting is accurate only
-- to about 4Kbytes per pinned @GHC.Internal.Conc.Sync@, and other-target
-- reads on a running thread ignore its current nursery chunk per pinned
-- @GHC.Internal.AllocationLimitHandler@).
module Entry
  ( entrySelf
  , entryOther
  , entrySelf64
  , entryOtherSelf64
  , entrySetCurrent
  , entryReadCurrent
  , entrySetOther
  , entryReadSelf
  , entrySetReadSelf
  , entryAllocDelta
  , entryTouchAlloc
  ) where

import GHC.Exts
  ( Int#, Int64#, MutableByteArray#, RealWorld, State#, ThreadId#
  , getSizeofMutableByteArray#, int64ToInt#, int8ToInt#, intToInt8#
  , myThreadId#, newByteArray#, readInt8Array#
  , setOtherThreadAllocationCounter#, setThreadAllocationCounter#
  , writeInt8Array#, (>=#)
  )
import GHC.Internal.Prim.Ext (getThreadAllocationCounter#)

-- | Tight self roundtrip: set, then observe the real counter. Exact.
{-# NOINLINE entrySelf64 #-}
entrySelf64 :: Int64# -> State# RealWorld -> (# State# RealWorld, Int64# #)
entrySelf64 v s0 = case setThreadAllocationCounter# v s0 of
  s1 -> case getThreadAllocationCounter# s1 of
    (# s2, c #) -> (# s2, c #)

-- | Tight other-entry roundtrip against our own 'ThreadId#': raw
-- other-write, then observe through the current getter. Exact.
{-# NOINLINE entryOtherSelf64 #-}
entryOtherSelf64 :: Int64# -> State# RealWorld -> (# State# RealWorld, Int64# #)
entryOtherSelf64 v s0 = case myThreadId# s0 of
  (# s1, tid #) -> case setOtherThreadAllocationCounter# v tid s1 of
    s2 -> case getThreadAllocationCounter# s2 of
      (# s3, c #) -> (# s3, c #)

-- | Legacy 'Int#' shape: real observation truncated via @int64ToInt#@
-- (identity on the 64-bit machine model), never an input projection.
{-# NOINLINE entrySelf #-}
entrySelf :: Int64# -> State# RealWorld -> (# State# RealWorld, Int# #)
entrySelf v s0 = case entrySelf64 v s0 of
  (# s1, c #) -> (# s1, int64ToInt# c #)

-- | Legacy 'Int#' other shape: real other-self observation, truncated.
{-# NOINLINE entryOther #-}
entryOther :: Int64# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryOther v s0 = case entryOtherSelf64 v s0 of
  (# s1, c #) -> (# s1, int64ToInt# c #)

-- | Bare current-thread set for delta arms (set, allocate, read).
{-# NOINLINE entrySetCurrent #-}
entrySetCurrent :: Int64# -> State# RealWorld -> State# RealWorld
entrySetCurrent v s0 = case setThreadAllocationCounter# v s0 of
  s1 -> s1

-- | Bare current-thread read for delta arms.
{-# NOINLINE entryReadCurrent #-}
entryReadCurrent :: State# RealWorld -> (# State# RealWorld, Int64# #)
entryReadCurrent s0 = case getThreadAllocationCounter# s0 of
  (# s1, c #) -> (# s1, c #)

-- | Bare other-thread set for the cross-thread arm.
{-# NOINLINE entrySetOther #-}
entrySetOther :: Int64# -> ThreadId# -> State# RealWorld -> State# RealWorld
entrySetOther v tid s0 = case setOtherThreadAllocationCounter# v tid s0 of
  s1 -> s1


-- | Raw current-thread counter read (ambient control observation).
{-# NOINLINE entryReadSelf #-}
entryReadSelf :: State# RealWorld -> (# State# RealWorld, Int64# #)
entryReadSelf s0 = getThreadAllocationCounter# s0

-- | Set the current thread's counter, then read it back (install control).
{-# NOINLINE entrySetReadSelf #-}
entrySetReadSelf :: Int64# -> State# RealWorld -> (# State# RealWorld, Int64# #)
entrySetReadSelf v s0 = case setThreadAllocationCounter# v s0 of
  s1 -> getThreadAllocationCounter# s1

-- | Write 65 to byte 0 and read it back (retains the array through a data
-- dependency); empty arrays touch nothing and report @-1#@.
touchByte :: MutableByteArray# RealWorld -> Int# -> State# RealWorld
  -> (# State# RealWorld, Int# #)
touchByte mba n s0 = case n >=# 1# of
  1# -> case writeInt8Array# mba 0# (intToInt8# 65#) s0 of
    s1 -> case readInt8Array# mba 0# s1 of
      (# s2, b #) -> (# s2, int8ToInt# b #)
  _ -> (# s0, -1# #)

-- | Install @v@, read @c0@, allocate @n@ bytes, touch byte 0, observe the
-- size, read @c1@: returns @(# c0, c1, size, checksum #).
{-# NOINLINE entryAllocDelta #-}
entryAllocDelta :: Int64# -> Int# -> State# RealWorld
  -> (# State# RealWorld, Int64#, Int64#, Int#, Int# #)
entryAllocDelta v n s0 = case setThreadAllocationCounter# v s0 of
  s1 -> case getThreadAllocationCounter# s1 of
    (# s2, c0 #) -> case newByteArray# n s2 of
      (# s3, mba #) -> case touchByte mba n s3 of
        (# s4, ck #) -> case getSizeofMutableByteArray# mba s4 of
          (# s5, sz #) -> case getThreadAllocationCounter# s5 of
            (# s6, c1 #) -> (# s6, c0, c1, sz, ck #)

-- | Real @n@-byte allocation with NO counter contact (for driver-side
-- bracketing with other-target reads): returns @(# size, checksum #).
{-# NOINLINE entryTouchAlloc #-}
entryTouchAlloc :: Int# -> State# RealWorld -> (# State# RealWorld, Int#, Int# #)
entryTouchAlloc n s0 = case newByteArray# n s0 of
  (# s1, mba #) -> case touchByte mba n s1 of
    (# s2, ck #) -> case getSizeofMutableByteArray# mba s2 of
      (# s3, sz #) -> (# s3, sz, ck #)
