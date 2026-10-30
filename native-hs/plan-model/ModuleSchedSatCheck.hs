-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused sat-action capture facts and refusal controls.
-- |
-- | Array-alloc op proposal (exact text, shared with 'ModuleSchedSat'):
-- | the staged Pap construction needs three bounded additive 'FinishedOp'
-- | spellings -- @FNewWordArray Int@ (@new long[count]@ for @words@),
-- | @FNewRefArray Int@ (@new Object[count]@ for @refs@) and @FNewByteArray
-- | Int@ (@new byte[count]@ for @argReps@), each count an explicit @Int@
-- | immediate equal to its lane length and hence bounded by the sat
-- | free-list length (at most 62 slots); straight-line emission only, no
-- | loops, no new RTS interface, no hand-written runtime.
module Main (main) where

import Control.Monad (unless)
import Jstg.Ast
import ModuleSchedSat
import ModuleSchedSeq

main :: IO ()
main = do
  capture <- right "sat capture plan" (satCapturePlan miniScope miniSat)
  assert "action is the sat binder" (satAction capture == actIdent)
  assert "words precede refs in canonical order"
    (satFreeW capture == [wordIdent] && satFreeR capture == [refIdent])
  assert "arityLeft is the single VOID source formal" (satArityLeft capture == 1)
  assert "private info names the action with source formal arity one"
    (satPrivateInfo capture == ("act", 1, 1, 1))
  refusesPlan "unknown free ident refuses"
    "scheduling sat free variable zz is not in scope"
    (satCapturePlan miniScope (miniSat { schedSatFree = [unknownIdent] }))
  refusesPlan "VOID free refuses as unrepresentable"
    "scheduling sat free variable void is VOID and unrepresentable"
    (satCapturePlan voidScope (miniSat { schedSatFree = [voidFormalIdent] }))
  refusesPlan "ambiguous free ident refuses"
    "scheduling sat free variable wn is ambiguous in scope"
    (satCapturePlan ambiguousScope miniSat)
  refusesPlan "non-VOID sat formal refuses"
    "scheduling sat formal is not the single VOID source formal"
    (satCapturePlan miniScope (miniSat { schedSatFormal = refBinder }))
  assert "staged construction refuses without array-alloc ops"
    (satCaptureOps capture [(wordIdent, 2), (refIdent, 3)]
      == Left "scheduling sat capture needs array-alloc ops (proposed)")
  assert "missing slot refuses before construction"
    (satCaptureOps capture [(wordIdent, 2)]
      == Left "scheduling sat capture slot for free variable rm is missing")
  putStrLn "ModuleSchedSatCheck: sat capture facts and staged-construction refusals passed"

-- | A plan refusal must carry the exact scheduling message.
refusesPlan :: String -> String -> Either String SatCapture -> IO ()
refusesPlan label expected result = case result of
  Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
  Right _ -> fail (label ++ ": unexpectedly admitted")

wordIdent, refIdent, actIdent, unknownIdent, voidFormalIdent :: AstIdent
wordIdent = AstIdent BindingEntity Nothing Nothing "v" "wn" Nothing (Just 2)
refIdent = AstIdent BindingEntity Nothing Nothing "v" "rm" Nothing (Just 3)
actIdent = AstIdent BindingEntity Nothing Nothing "v" "act" Nothing (Just 1)
unknownIdent = AstIdent BindingEntity Nothing Nothing "v" "zz" Nothing (Just 9)
voidFormalIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 7)

wordBinder, refBinder, voidFormalBinder :: AstBinder
wordBinder = AstBinder wordIdent [AstRep "int"] Nothing
refBinder = AstBinder refIdent [AstRep "lifted"] Nothing
voidFormalBinder = AstBinder voidFormalIdent [] Nothing

-- | Synthetic sat: action @act@ capturing one word free and one ref free.
miniSat :: SchedSat
miniSat = SchedSat actIdent [wordIdent, refIdent] voidFormalBinder

-- | In-scope binders the parent supplies: the captured locals.
miniScope :: [AstBinder]
miniScope = [wordBinder, refBinder]

-- | The VOID formal is in scope here so the VOID-free refusal proves
-- representation, not scope.
voidScope :: [AstBinder]
voidScope = [wordBinder, refBinder, voidFormalBinder]

-- | Two binders sharing one FULL ident make resolution ambiguous.
ambiguousScope :: [AstBinder]
ambiguousScope = [wordBinder, wordBinder, refBinder]

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure
