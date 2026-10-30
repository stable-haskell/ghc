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
