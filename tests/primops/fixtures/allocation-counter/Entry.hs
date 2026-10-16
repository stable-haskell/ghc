-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, UnboxedTuples #-}
-- | Thread allocation-counter setter shapes for the alloc-counters slice.
--
-- 'entrySelf' pins @setThreadAllocationCounter#@ (@Int64# -> State#
-- RealWorld -> State# RealWorld@) and 'entryOther' pins
-- @setOtherThreadAllocationCounter#@ (@Int64# -> ThreadId# -> State#
-- RealWorld -> State# RealWorld@), with the @ThreadId#@ obtained from
-- @myThreadId#@ (pinned @compiler\/GHC\/Builtin\/primops.txt.pp:4039-4053@).
--
-- Counter /observation/ (the getter primops) is integrator-owned foreign-prim
-- wiring plus a heavy lease and is NOT exercised here: these entries project
-- deterministic value rows from their inputs so the setters typecheck and run
-- standalone. JVM setter pins live in @AllocationCounterCheck@ (RTS) and
-- @AllocationCounterFamilyCheck@ (emission); native-vs-JVM counter equality
-- is Root-owned (out of slice budget). Claims stay PARTIAL: setter-only
-- accounting, no allocation limits.
module Entry (entrySelf, entryOther) where

import GHC.Exts
  ( Int#, Int64#, RealWorld, State#
  , int64ToInt#, myThreadId#
  , setOtherThreadAllocationCounter#, setThreadAllocationCounter#
  )

-- | Set the current thread's counter, then project the value back as 'Int#'.
{-# NOINLINE entrySelf #-}
entrySelf :: Int64# -> State# RealWorld -> (# State# RealWorld, Int# #)
entrySelf v s0 = case setThreadAllocationCounter# v s0 of
  s1 -> (# s1, int64ToInt# v #)

-- | Set a thread's counter through its 'ThreadId#' (here: our own, via
-- @myThreadId#@), then project the value back as 'Int#'.
{-# NOINLINE entryOther #-}
entryOther :: Int64# -> State# RealWorld -> (# State# RealWorld, Int# #)
entryOther v s0 = case myThreadId# s0 of
  (# s1, tid #) -> case setOtherThreadAllocationCounter# v tid s1 of
    s2 -> (# s2, int64ToInt# v #)
