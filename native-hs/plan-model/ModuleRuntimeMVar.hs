-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Emission primitives for the MVar-sequencing spine family. Every
-- builder is a pure @FinishedOp@ sequence over the EXISTING opcode
-- vocabulary (no new @FinishedOp@ constructor, no new RTS interface):
-- allocation, field reads and blocking transfers mirror the qualified
-- Java pipeline's @MVarFamily@\/@ForkFamily@ emitters op-for-op, and
-- the resume discipline (explicit banks, @pushInfo@ of the caller's own
-- resume, status return) mirrors the established REF case methods.
--
-- New runtime triples this family needs (Root-owned
-- @FinishedMethod.admittedStatics@\/@admittedVirtuals@ plus the narrow
-- @FNew@\/@FCheckCast@\/field-read windows) are enumerated as data in
-- 'proposedAdmissions' so the shared-wiring request is mechanical. No
-- builder fabricates a triple: each names the exact RTS method it
-- targets, verified against the @jvm\/rts@ sources named below.
module ModuleRuntimeMVar
  ( proposedAdmissions
  , mvarAllocOps
  , mvarFieldOps
  , mvarPutOps
  , mvarTakeOps
  , forkOps
  ) where

import FinishedMethod

-- | Exact runtime triples the spine emission needs, each verified
-- against its RTS source. Root admits these in the shared validator;
-- the builders below emit nothing else.
--
-- * @ghcjvm.rts.MVar.<init>()V@ (@MVar.java@: @new MVar()@ builds
--   EMPTY) for @newMVar#@.
-- * @ghcjvm.rts.MVar.put(LFiber;)I@ \/ @take(LFiber;)I@ (@MVar.java@:
--   value in @f.r[1]@, take delivers @f.r[0]@, both return the
--   @Abi@ status for direct return) for the blocking primops.
-- * @ghcjvm.rts.ForkOps.fork(LFiber;Object;)LThreadId;@
--   (@ForkOps.java@) for @fork#@.
-- * @ghcjvm.rts.Con$R1@ checkcast plus @r0@ field read for the MVar
--   enter (single-reference carrier, @Con.java@ @R1@).
proposedAdmissions :: [(String, String, String)]
proposedAdmissions =
  [ ("ghcjvm.rts.MVar", "<init>", "()V")
  , ("ghcjvm.rts.MVar", "put", "(Lghcjvm/rts/Fiber;)I")
  , ("ghcjvm.rts.MVar", "take", "(Lghcjvm/rts/Fiber;)I")
  , ("ghcjvm.rts.ForkOps", "fork", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;")
  , ("ghcjvm.rts.Con$R1", "r0", "Ljava/lang/Object;")
  ]

fiber :: String
fiber = "ghcjvm.rts.Fiber"

mvarClass :: String
mvarClass = "ghcjvm.rts.MVar"

conR1 :: String
conR1 = "ghcjvm.rts.Con$R1"

-- | @newMVar#@: allocate an EMPTY @MVar@, store it in the given
-- reference local, and publish it in @f.r[0]@ for the resume. Mirrors
-- @MVarFamily@ @newMVar#@: @new@, @dup@, @invokespecial <init>@,
-- store. The bank publish runs off the stored local (arrayref, index,
-- value order), so no scratch slot is needed.
mvarAllocOps :: Int -> [FinishedOp]
mvarAllocOps slot =
  [ FNew mvarClass, FDup
  , FInvokeSpecial mvarClass "<init>" "()V"
  , FStoreRef slot
  , FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
  , FLoadRef slot, FArrayStore
  , FLdcInt 0, FIReturn
  ]

-- | MVar enter: the given reference-local code already loads the
-- lifted @MVar@ constructor value; stage it through @f.r[0]@, unwrap
-- its single reference field into the @MVar#@ local and publish that
-- in @f.r[0]@ for the resume. Bank-feeding the cast mirrors the
-- admitted @Con$R2@ read window exactly (bounded bank load, cast,
-- field, bounded store); the shared proposal extends that window to
-- the @(0W,1R)@ carrier the writer selects for one reference field.
mvarFieldOps :: [FinishedOp] -> Int -> [FinishedOp]
mvarFieldOps mvarObj fieldSlot =
  [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0]
  ++ mvarObj ++ [FArrayStore]
  ++ [ FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
     , FArrayLoad
     , FCheckCast conR1
     , FGetField conR1 "r0" "Ljava/lang/Object;"
     , FStoreRef fieldSlot
     , FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
     , FLoadRef fieldSlot, FArrayStore
     , FLdcInt 0, FIReturn
     ]

-- | @putMVar#@: stage the value in @f.r[1]@ (and the @MVar@ in
-- @f.r[0]@, mirroring the Java emitter for the park path), call the
-- blocking transfer and return its status directly: @BLOCK@ parks
-- with the caller's pushed resume as @f.next@, @CONTINUE@ enters it.
-- The caller pushes its own resume info and reserves banks first.
mvarPutOps :: [FinishedOp] -> [FinishedOp] -> [FinishedOp]
mvarPutOps mvarObj valueCode =
  [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0]
  ++ mvarObj ++ [FArrayStore]
  ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 1]
  ++ valueCode ++ [FArrayStore]
  ++ mvarObj
  ++ [ FCheckCast mvarClass, FLoadRef 1
     , FInvokeVirtual mvarClass "put" "(Lghcjvm/rts/Fiber;)I"
     , FIReturn
     ]

-- | @takeMVar#@: call the blocking transfer and return its status
-- directly; on @CONTINUE@ the taken value waits in @f.r[0]@ for the
-- resume to load. The caller pushes its own resume info first.
mvarTakeOps :: [FinishedOp] -> [FinishedOp]
mvarTakeOps mvarObj = mvarObj
  ++ [ FCheckCast mvarClass, FLoadRef 1
     , FInvokeVirtual mvarClass "take" "(Lghcjvm/rts/Fiber;)I"
     , FIReturn
     ]

-- | @fork#@: the given code loads the action closure; spawn it on the
-- current fiber, store the @ThreadId@ in the given reference local
-- and publish it in @f.r[0]@ for the resume. Mirrors
-- @ForkFamily.emitFork@. Never blocks: the method returns @CONTINUE@
-- after storing.
forkOps :: [FinishedOp] -> Int -> [FinishedOp]
forkOps actionCode resultSlot =
  [FLoadRef 1] ++ actionCode
  ++ [ FInvokeStatic "ghcjvm.rts.ForkOps" "fork"
         "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;"
     , FStoreRef resultSlot
     , FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
     , FLoadRef resultSlot, FArrayStore
     , FLdcInt 0, FIReturn
     ]
