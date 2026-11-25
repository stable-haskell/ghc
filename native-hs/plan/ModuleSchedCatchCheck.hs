-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Exact-sequence checks for the catch-frame emission helpers.
module Main (main) where

import Control.Monad (unless)
import FinishedMethod
import ModuleSchedCatch

main :: IO ()
main = do
  assert "push mirrors the emitCatch push section exactly"
    (catchPushOps trampolinePrefix pushSite == expectedPush)
  assert "push records the trampoline index, handler slot and ok label"
    (pushSite == CatchPush 7 5 "catch-ok-1")
  assert "pop body discards pop-catch, compiled, trampoline, handler, mask"
    (catchPopOps == expectedPop)
  assert "pop body ends with Abi.RETURN and ireturn"
    (drop (length catchPopOps - 2) catchPopOps == [FLdcInt 2, FIReturn])
  assert "enter runs the io closure through Apply.applyVoid"
    (catchEnterOps [FLoadRef 4] == expectedEnter)
  assert "trampoline prefix builds the Codegen.infoLoad shape"
    (catchTrampolinePrefix "hs/test/Test" 7 == trampolinePrefix)
  assert "push over the built prefix matches the emitCatch section"
    (catchPushOps (catchTrampolinePrefix "hs/test/Test" 7) pushSite == expectedPush)
  assert "well-formed push section validates"
    (checkCatchPush expectedPush pushSite == Right ())
  refuses "push with a constant mask refuses"
    "catch# push tail must read Fiber.mask then call CatchFrame.pushCompiled"
    (checkCatchPush constMaskPush pushSite)
  refuses "push with a forged mask field refuses"
    "catch# push must read the CURRENT mask from Fiber.mask, never a constant"
    (checkCatchPush forgedMaskPush pushSite)
  refuses "push with a forged pushCompiled descriptor refuses"
    "catch# push must install via CatchFrame.pushCompiled(Fiber,Info,Object,int)Z"
    (checkCatchPush forgedInstallPush pushSite)
  refuses "push with a forged trampoline index refuses"
    "catch# trampoline prefix must load infos index 7"
    (checkCatchPush (catchPushOps (catchTrampolinePrefix "hs/test/Test" 9) pushSite) pushSite)
  assert "well-formed pop body validates"
    (checkCatchPop expectedPop == Right ())
  refuses "pop via the wrong receiver refuses"
    "catch# pop body must discard compiled catch Info via Fiber.popR, never a bare pop"
    (checkCatchPop forgedReceiverPop)
  refuses "pop missing the handler unwind refuses"
    "catch# pop body is missing the unwind of handler closure"
    (checkCatchPop missingHandlerPop)
  refuses "pop missing the mask unwind refuses"
    "catch# pop body must unwind the saved mask word then return Abi.RETURN"
    (checkCatchPop missingMaskPop)
  assert "well-formed nullary enter validates"
    (checkCatchEnter expectedEnter == Right ())
  assert "trampoline body reserves the VOID marker before consuming r1"
    (catchTrampolineOps trampSite == expectedTrampoline)
  assert "trampoline records the handler local, exception local and void-ok label"
    (trampSite == CatchTrampoline 2 3 "catch-void-ok")
  assert "well-formed trampoline body validates"
    (checkCatchTrampoline expectedTrampoline trampSite == Right ())
  refuses "trampoline consuming r1 before the reserve refuses"
    "catch# trampoline must open by reserving the VOID marker (aload fiber, ldc 0, ldc 1, reserve)"
    (checkCatchTrampoline consumeBeforeReserve trampSite)
  refuses "trampoline consuming a register on the failure path refuses"
    "catch# trampoline reserve failure must be aload fiber, reserveFailed, ireturn into the void-ok label"
    (checkCatchTrampoline failureConsumesRegister trampSite)
  refuses "trampoline with swapped handler/exception lanes refuses"
    "catch# trampoline must bank the handler closure from r1 into the handler local"
    (checkCatchTrampoline swappedLaneTrampoline trampSite)
  refuses "trampoline with overlapping handler/exception locals refuses"
    "catch# trampoline handler and exception locals must be distinct"
    (checkCatchTrampoline expectedTrampoline (CatchTrampoline 2 2 "catch-void-ok"))
  refuses "trampoline clobbering the fiber local refuses"
    "catch# trampoline locals must be reference locals clear of the receiver and fiber (slot 2 or above)"
    (checkCatchTrampoline expectedTrampoline (CatchTrampoline 1 3 "catch-void-ok"))
  refuses "trampoline missing the VOID marker push refuses"
    "catch# trampoline must push the VOID marker then applyRef with nothing after the status return"
    (checkCatchTrampoline missingMarkerTrampoline trampSite)
  refuses "trampoline applying swapped handler/exception locals refuses"
    "catch# trampoline must apply the handler local to the exception local"
    (checkCatchTrampoline swappedOperandTrampoline trampSite)
  refuses "trampoline via a forged apply descriptor refuses"
    "catch# trampoline must run the handler through Apply.applyRef(Fiber,Object,Object)I"
    (checkCatchTrampoline forgedApplyTrampoline trampSite)
  refuses "two-closure enter refuses as non-nullary"
    "catch# handler enter is nullary: exactly one closure load, applyVoid, ireturn"
    (checkCatchEnter twoClosureEnter)
  refuses "enter via a forged apply descriptor refuses"
    "catch# handler enter must run the closure through Apply.applyVoid(Fiber,Object)I"
    (checkCatchEnter forgedApplyEnter)
  refuses "unknown handler ident refuses slot resolution"
    "catch# handler slot names nothing in scope"
    (resolveSlot [("io", 4)] "handler")
  assert "known handler ident resolves its slot"
    (resolveSlot [("io", 4), ("handler", 5)] "handler" == Right 5)
  putStrLn "ModuleSchedCatchCheck: catch-frame emission facts and refusals passed"
  where
    refuses label expected result = case result of
      Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
      Right _ -> fail (label ++ ": unexpectedly admitted")

pushSite :: CatchPush
pushSite = CatchPush 7 5 "catch-ok-1"

trampolinePrefix :: [FinishedOp]
trampolinePrefix =
  [ FLoadRef 0
  , FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 7
  , FArrayLoad
  ]

expectedPush :: [FinishedOp]
expectedPush =
  [ FLoadRef 1
  , FLoadRef 0
  , FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 7
  , FArrayLoad
  , FLoadRef 5
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "mask" "I"
  , FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled"
      "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z"
  , FIfNe "catch-ok-1"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "catch-ok-1"
  ]

expectedPop :: [FinishedOp]
expectedPop =
  [ FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popW" "()J", FPop2
  , FLdcInt 2, FIReturn
  ]

expectedEnter :: [FinishedOp]
expectedEnter =
  [ FLoadRef 1, FLoadRef 4
  , FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
  , FIReturn
  ]

trampSite :: CatchTrampoline
trampSite = CatchTrampoline 2 3 "catch-void-ok"

expectedTrampoline :: [FinishedOp]
expectedTrampoline =
  [ FLoadRef 1, FLdcInt 0, FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "catch-void-ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "catch-void-ok"
  , FLoadRef 1, FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
  , FStoreRef 2
  , FLoadRef 1, FLdcInt 0
  , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
  , FStoreRef 3
  , FLoadRef 1
  , FInvokeStatic "ghcjvm.rts.ApplyFrame" "voidFrame" "()Lghcjvm/rts/Info;"
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1, FLoadRef 2, FLoadRef 3
  , FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
  , FIReturn
  ]

-- | Trampoline consuming r1 before reserving the VOID marker: the
-- reserve failure could no longer leave r0/r1 untouched.
consumeBeforeReserve :: [FinishedOp]
consumeBeforeReserve =
  [ FLoadRef 1, FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
  , FStoreRef 2
  ] ++ expectedTrampoline

-- | Trampoline consuming a register on the reserve-failure path: the
-- untouched-failure return no longer preserves r0/r1.
failureConsumesRegister :: [FinishedOp]
failureConsumesRegister = take 5 expectedTrampoline
  ++ [ FLoadRef 1, FLdcInt 1
     , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
     , FStoreRef 2
     ]
  ++ drop 5 expectedTrampoline

-- | Trampoline banking r0 into the handler local and r1 into the
-- exception local: the lanes are swapped.
swappedLaneTrampoline :: [FinishedOp]
swappedLaneTrampoline = take 9 expectedTrampoline
  ++ [ FLoadRef 1, FLdcInt 0
     , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
     , FStoreRef 2
     , FLoadRef 1, FLdcInt 1
     , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
     , FStoreRef 3
     ]
  ++ drop 17 expectedTrampoline

-- | Trampoline applying the exception local as the function and the
-- handler local as the argument.
swappedOperandTrampoline :: [FinishedOp]
swappedOperandTrampoline = take 20 expectedTrampoline
  ++ [FLoadRef 1, FLoadRef 3, FLoadRef 2]
  ++ drop 23 expectedTrampoline

-- | Trampoline running the lane apply with no VOID marker installed:
-- the pending void the formal-2 handler expects has no frame.
missingMarkerTrampoline :: [FinishedOp]
missingMarkerTrampoline = take 17 expectedTrampoline ++ drop 20 expectedTrampoline

-- | Trampoline with a forged apply descriptor: same receiver and
-- name, wrong method type.
forgedApplyTrampoline :: [FinishedOp]
forgedApplyTrampoline = map forge expectedTrampoline
  where
    forge (FInvokeStatic "ghcjvm.rts.Apply" "applyRef" _) =
      FInvokeStatic "ghcjvm.rts.Apply" "applyRef" "(Lghcjvm/rts/Fiber;)I"
    forge op = op

-- | Push tail with the CURRENT mask read replaced by a constant word:
-- the shape check refuses before the forged install triple matters.
constMaskPush :: [FinishedOp]
constMaskPush =
  [ FLoadRef 1 ] ++ trampolinePrefix ++
  [ FLoadRef 5
  , FLoadRef 1, FLdcInt 0
  , FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled"
      "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z"
  , FIfNe "catch-ok-1"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "catch-ok-1"
  ]

-- | Push tail reading the mask field with the wrong descriptor: the
-- receiver triple no longer matches @Fiber.mask:I@.
forgedMaskPush :: [FinishedOp]
forgedMaskPush =
  [ FLoadRef 1 ] ++ trampolinePrefix ++
  [ FLoadRef 5
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "mask" "J"
  , FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled"
      "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z"
  , FIfNe "catch-ok-1"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "catch-ok-1"
  ]

-- | Push tail with a forged installer descriptor: same receiver and
-- name, wrong method type.
forgedInstallPush :: [FinishedOp]
forgedInstallPush = map forge expectedPush
  where
    forge (FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled" _) =
      FInvokeStatic "ghcjvm.rts.CatchFrame" "pushCompiled" "(Lghcjvm/rts/Fiber;)Z"
    forge op = op

-- | Pop body with the compiled-catch discard aimed at the wrong
-- receiver: the refusal names the skipped slot.
forgedReceiverPop :: [FinishedOp]
forgedReceiverPop =
  [ FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.FiberX" "popR" "()Ljava/lang/Object;", FPop
  ] ++ drop 6 expectedPop

-- | Pop body with the handler-closure discard removed: the unwind
-- jumps from the trampoline straight to the saved mask word.
missingHandlerPop :: [FinishedOp]
missingHandlerPop = take 9 expectedPop ++ drop 12 expectedPop

-- | Pop body with the saved-mask discard removed: the unwind returns
-- @Abi.RETURN@ with the install word still on the stack.
missingMaskPop :: [FinishedOp]
missingMaskPop = take 12 expectedPop ++ drop 15 expectedPop

-- | Enter tail loading two closures: arity 2 is the handler's shape,
-- never the nullary @io@ entry.
twoClosureEnter :: [FinishedOp]
twoClosureEnter =
  [ FLoadRef 1, FLoadRef 4, FLoadRef 5
  , FInvokeStatic "ghcjvm.rts.Apply" "applyVoid"
      "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
  , FIReturn
  ]

-- | Enter tail with a forged apply descriptor: same receiver and
-- name, wrong method type.
forgedApplyEnter :: [FinishedOp]
forgedApplyEnter = map forge expectedEnter
  where
    forge (FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" _) =
      FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;)I"
    forge op = op

-- | Handler slot resolution: the handler closure must name a local in
-- scope, exactly as @ExceptionFamily.emitCatch@ requires a
-- reference-lane handler local. Unknown idents refuse here, never in
-- the writer.
resolveSlot :: [(String, Int)] -> String -> Either String Int
resolveSlot scope ident = case lookup ident scope of
  Just slot -> Right slot
  Nothing -> Left "catch# handler slot names nothing in scope"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
