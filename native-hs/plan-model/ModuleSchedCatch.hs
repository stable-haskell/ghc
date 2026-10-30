-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Catch-frame emission helpers for the @catch#@ terminal of the
-- scheduling spine family ('ModuleSchedSeq.TailCatch').
--
-- Every builder is a pure @FinishedOp@ sequence over the EXISTING opcode
-- vocabulary (no new @FinishedOp@ constructor, no new RTS interface):
-- the compiled push section, the pop-catch body and the nullary enter
-- mirror the qualified Java pipeline's @ExceptionFamily.emitCatch@,
-- @Codegen.catchPopFrame@ (incoming-lanes variant) and
-- @Codegen.enterNullary@ op-for-op.
--
-- The trampoline @Info@ load carries the module @infos@ table owner, so
-- this module hardcodes no owner: the caller supplies the complete
-- trampoline-load prefix (conventionally @FLoadRef 0@, @FGetField owner@
-- @\"infos\" \"[Lghcjvm\/rts\/Info;\"@, @FLdcInt@ index, @FArrayLoad@,
-- exactly as @Codegen.infoLoad@ emits it) and 'catchTrampolineIdx'
-- records which @infos@ index that prefix must load.
module ModuleSchedCatch
  ( CatchPush (..)
  , catchPushOps
  , catchPopOps
  , catchEnterOps
  ) where

import FinishedMethod

-- | Exact runtime triples this family needs, each verified against its
-- RTS\/compiler source. The writer admits these in the shared
-- validator; the builders below emit nothing else. NEEDS WRITER
-- ADMISSION before any method carrying these ops replays:
--
-- * @ghcjvm.rts.CatchFrame.pushCompiled(Lghcjvm\/rts\/Fiber;Lghcjvm\/rts\/Info;Ljava\/lang\/Object;I)Z@
--   (@CatchFrame.java@: single call installing the compiled 1W2REF
--   layout with an atomic 1W3R reserve; @ExceptionFamily.java@ builds
--   the descriptor with @MethodTypeDesc.of(CD_boolean, CD_FIBER,
--   CD_INFO, CD_Object, CD_int)@).
-- * @ghcjvm.rts.Fiber.mask:I@ getfield (@ExceptionFamily.java@:
--   @cb.getfield(CD_FIBER, \"mask\", CD_int)@ reads the CURRENT mask,
--   never a constant; bare @CatchFrame.push@ takes a direct @Info@
--   handler and is NOT interchangeable with a closure).
-- * @ghcjvm.rts.Fiber.reserveFailed()I@ (@Codegen.java@: the
--   reserve-failure branch shape shared with the reserve pattern).
-- * @ghcjvm.rts.Fiber.popR()Ljava\/lang\/Object;@ \/
--   @popW()J@ (@Codegen.java@: pop-catch unwind order).
-- * @ghcjvm.rts.Apply.applyVoid(Lghcjvm\/rts\/Fiber;Ljava\/lang\/Object;)I@
--   (@Codegen.java@: @MT_APPLY_VOID = MethodTypeDesc.of(CD_int,
--   CD_FIBER, CD_Object)@, entered via @enterNullary@).
fiber :: String
fiber = "ghcjvm.rts.Fiber"

catchFrame :: String
catchFrame = "ghcjvm.rts.CatchFrame"

applyClass :: String
applyClass = "ghcjvm.rts.Apply"

maskField :: String
maskField = "mask"

-- | The compiled push site: which @infos@ index holds the
-- @\<catch-handler\>@ trampoline @Info@, which reference local holds
-- the handler closure, and which method-local label closes the
-- reserve-failure branch.
data CatchPush = CatchPush
  { catchTrampolineIdx :: Int
  , catchHandlerSlot :: Int
  , catchOkLabel :: String
  } deriving (Eq, Show)

-- | Push section mirror of @ExceptionFamily.emitCatch@: load the fiber,
-- run the caller-supplied trampoline @Info@ load (which must target
-- 'catchTrampolineIdx'), load the handler closure slot, load the fiber
-- and read the CURRENT @mask@, call
-- @CatchFrame.pushCompiled(Fiber,Info,Object,int)Z@, branch to the ok
-- label on success, else run the reserve-failure branch
-- (@aload@ fiber, @reserveFailed@, @ireturn@) and fall into the ok
-- label. The atomic 1W3R reserve inside @pushCompiled@ leaves no
-- partial frame on failure; masking is captured, never invented.
catchPushOps :: [FinishedOp] -> CatchPush -> [FinishedOp]
catchPushOps trampolineCode push =
  [FLoadRef 1] ++ trampolineCode
  ++ [ FLoadRef (catchHandlerSlot push)
     , FLoadRef 1, FGetField fiber maskField "I"
     , FInvokeStatic catchFrame "pushCompiled"
         "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z"
     , FIfNe (catchOkLabel push)
     , FLoadRef 1
     , FInvokeVirtual fiber "reserveFailed" "()I"
     , FIReturn
     , FLabel (catchOkLabel push)
     ]

-- | Fixed pop-catch body: the incoming-lanes @catchPopFrame@
-- variant. Discards, in order, the pop-catch @Info@, the compiled
-- catch @Info@, the trampoline @Info@ and the handler closure (each
-- @aload@ fiber, @popR@, @pop@), then the saved mask word (@aload@
-- fiber, @popW@, @pop2@), loads @Abi.RETURN@ (2) and returns. Result
-- registers pass through untouched; the body touches only the Haskell
-- stack. Unwind pops the same slots in this order
-- (@CatchFrame.unwind@), and the handler installs with the exception
-- in @r[0]@ and the closure in @r[1]@ under the raise-context mask;
-- no new RTS API is introduced.
catchPopOps :: [FinishedOp]
catchPopOps =
  [ FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual fiber "popW" "()J", FPop2
  , FLdcInt 2, FIReturn
  ]

-- | Nullary enter mirror of @Codegen.enterNullary@: the given code
-- loads the @io@ closure (conventionally @[FLoadRef slot]@), then
-- @aload@ fiber runs first, @Apply.applyVoid@ delivers the void step
-- and its status returns directly.
catchEnterOps :: [FinishedOp] -> [FinishedOp]
catchEnterOps ioCode =
  [FLoadRef 1] ++ ioCode
  ++ [ FInvokeStatic applyClass "applyVoid"
         "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
     , FIReturn
     ]
