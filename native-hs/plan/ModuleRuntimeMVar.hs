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
  , mvarEnterOps
  , mvarProjectOps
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
--   @Abi@ status) for the blocking primops. Take installs
--   @ContinueResume@, put installs @MVarPutResume@, before the call;
--   @BLOCK@ returns unchanged with no post-fiber access, immediate
--   @CONTINUE@ converts to @RETURN@.
-- * @ghcjvm.rts.ForkOps.fork(LFiber;Object;)LThreadId;@
--   (@ForkOps.java@) for @fork#@.
-- * @ghcjvm.rts.ContinueResume.frame()Lghcjvm\/rts\/Info;@ and
--   @ghcjvm.rts.MVarPutResume.frame()Lghcjvm\/rts\/Info;@, installed
--   into @Fiber.next@ before their blocking call.
-- * @ghcjvm.rts.Con$R1@ checkcast plus @r0@ field read for the MVar
--   projection. The projection runs on the RESUME side over the
--   entered (WHNF) return value in @f.r[0]@, never on the original
--   lifted local, which may be an unevaluated thunk.
proposedAdmissions :: [(String, String, String)]
proposedAdmissions =
  [ ("ghcjvm.rts.MVar", "<init>", "()V")
  , ("ghcjvm.rts.MVar", "put", "(Lghcjvm/rts/Fiber;)I")
  , ("ghcjvm.rts.MVar", "take", "(Lghcjvm/rts/Fiber;)I")
  , ("ghcjvm.rts.ForkOps", "fork", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;")
  , ("ghcjvm.rts.ContinueResume", "frame", "()Lghcjvm/rts/Info;")
  , ("ghcjvm.rts.MVarPutResume", "frame", "()Lghcjvm/rts/Info;")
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
-- value order), so no scratch slot is needed. Pure publish returns
-- @RETURN@ (2): the dispatcher pops to the caller resume.
mvarAllocOps :: Int -> [FinishedOp]
mvarAllocOps slot =
  [ FNew mvarClass, FDup
  , FInvokeSpecial mvarClass "<init>" "()V"
  , FStoreRef slot
  , FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
  , FLoadRef slot, FArrayStore
  , FLdcInt 2, FIReturn
  ]

-- | MVar enter (entry side): the given code loads the lifted @MVar@
-- local, which may be an unevaluated thunk, so it is staged in
-- @f.r[0]@ and ENTERed (status 1) under the caller's pushed resume
-- instead of being cast inline. The resume side projects the
-- returned WHNF constructor with 'mvarProjectOps'.
mvarEnterOps :: [FinishedOp] -> [FinishedOp]
mvarEnterOps mvarCode =
  [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0]
  ++ mvarCode ++ [FArrayStore, FLdcInt 1, FIReturn]

-- | MVar projection (resume side): @f.r[0]@ holds the entered WHNF
-- @MVar@ constructor; unwrap its single reference field into the
-- @MVar#@ local. No allocation, call or safe point: only a bounded
-- bank load, the @Con$R1@ checkcast, one field read and one local
-- store. Bank-feeding the cast mirrors the admitted @Con$R2@ read
-- window exactly.
mvarProjectOps :: Int -> [FinishedOp]
mvarProjectOps fieldSlot =
  [ FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
  , FArrayLoad
  , FCheckCast conR1
  , FGetField conR1 "r0" "Ljava/lang/Object;"
  , FStoreRef fieldSlot
  ]

-- | Blocking resume frame install: @Fiber.next@ must hold the exact
-- resume frame BEFORE the blocking call (@MVar.parkLocked@ requires
-- the caller-installed resume and never synthesizes one).
resumeInstall :: String -> [FinishedOp]
resumeInstall resumeClass =
  [ FLoadRef 1
  , FInvokeStatic resumeClass "frame" "()Lghcjvm/rts/Info;"
  , FPutField fiber "next" "Lghcjvm/rts/Info;"
  ]

-- | Blocking status discipline, mirroring @MVarFamily@: @dup@ the
-- status, @ifeq@ over the immediate return for nonzero (@BLOCK@ or
-- any other nonzero status returns immediately unchanged with no
-- post-fiber access), and convert immediate @CONTINUE@ (zero) to
-- @RETURN@ (2) so the dispatcher pops to the caller resume instead
-- of re-entering stale @f.next@.
blockOrReturn :: String -> [FinishedOp]
blockOrReturn convertLabel =
  [ FDup, FIfEq convertLabel, FIReturn
  , FLabel convertLabel, FPop, FLdcInt 2, FIReturn
  ]

-- | @putMVar#@: install @MVarPutResume@, stage the value in @f.r[1]@
-- (and the @MVar@ in @f.r[0]@, mirroring the Java emitter for the
-- park path), call the blocking transfer with the BLOCK/CONTINUE
-- discipline. The caller pushes its own resume info and reserves
-- banks first.
mvarPutOps :: [FinishedOp] -> [FinishedOp] -> [FinishedOp]
mvarPutOps mvarObj valueCode =
  resumeInstall "ghcjvm.rts.MVarPutResume"
  ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0]
  ++ mvarObj ++ [FArrayStore]
  ++ [FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 1]
  ++ valueCode ++ [FArrayStore]
  ++ mvarObj
  ++ [ FCheckCast mvarClass, FLoadRef 1
     , FInvokeVirtual mvarClass "put" "(Lghcjvm/rts/Fiber;)I"
     ]
  ++ blockOrReturn "mvar_put_parked"

-- | @takeMVar#@: install @ContinueResume@, call the blocking
-- transfer with the BLOCK/CONTINUE discipline; on immediate
-- @CONTINUE@ the taken value waits in @f.r[0]@ for the resume to
-- load. The caller pushes its own resume info first.
mvarTakeOps :: [FinishedOp] -> [FinishedOp]
mvarTakeOps mvarObj =
  resumeInstall "ghcjvm.rts.ContinueResume"
  ++ mvarObj
  ++ [ FCheckCast mvarClass, FLoadRef 1
     , FInvokeVirtual mvarClass "take" "(Lghcjvm/rts/Fiber;)I"
     ]
  ++ blockOrReturn "mvar_take_parked"

-- | @fork#@: the given code loads the action closure; spawn it on the
-- current fiber, store the @ThreadId@ in the given reference local
-- and publish it in @f.r[0]@ for the resume. Mirrors
-- @ForkFamily.emitFork@. Never blocks: the method returns @RETURN@
-- after storing.
forkOps :: [FinishedOp] -> Int -> [FinishedOp]
forkOps actionCode resultSlot =
  [FLoadRef 1] ++ actionCode
  ++ [ FInvokeStatic "ghcjvm.rts.ForkOps" "fork"
         "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Lghcjvm/rts/ThreadId;"
     , FStoreRef resultSlot
     , FLoadRef 1, FGetField fiber "r" "[Ljava/lang/Object;", FLdcInt 0
     , FLoadRef resultSlot, FArrayStore
     , FLdcInt 2, FIReturn
     ]
