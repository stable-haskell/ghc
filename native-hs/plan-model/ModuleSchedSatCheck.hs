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
import FinishedMethod (FinishedOp (..))
import Jstg.Ast
import Jstg.Json (parseJson)
import qualified LinkMetadata as LM
import ModuleSchedSat
import ModuleSchedSeq
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    [] -> pure ()
    [capturePath] -> checkCaptured capturePath
    _ -> fail "usage: ModuleSchedSatCheck [captured-scheduling-Main.jstg.json]"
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
  assert "sat capture builds the cloning Pap over the ref env"
    (satCaptureOps (SatCapture actIdent [] [refIdent] 1) [(refIdent, 3)] testSite == Right
      [ FNewWordArray 0, FStoreRef 4
      , FNewRefArray 1, FDup, FLdcInt 0, FLoadRef 3, FArrayStore, FStoreRef 5
      , FNewByteArray 1, FStoreRef 6
      , FNew "ghcjvm.rts.Pap", FDup
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 9, FArrayLoad
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 10, FArrayLoad
      , FLoadRef 4, FLoadRef 5, FLoadRef 6, FLdcInt 1
      , FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
          "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
      , FStoreRef 7
      ])
  assert "int captures refuse until word env byte tags exist"
    (satCaptureOps capture [(wordIdent, 2), (refIdent, 3)] testSite
      == Left "scheduling sat capture needs word env byte tags (proposed)")
  assert "missing slot refuses before construction"
    (satCaptureOps capture [(wordIdent, 2)] testSite
      == Left "scheduling sat capture slot for free variable rm is missing")
  putStrLn "ModuleSchedSatCheck: sat capture facts and refusals passed"

testSite :: SatCaptureSite
testSite = SatCaptureSite
  [FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 9, FArrayLoad]
  [FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 10, FArrayLoad]
  4 5 6 7

-- | The production capture resolves through the same plan: both sats
-- capture exactly the two unlifted MVar# refs (physical reference
-- lanes), the source formal arity stays one, and the private info
-- names the action with the two incoming env lanes.
checkCaptured :: FilePath -> IO ()
checkCaptured path = do
  raw <- readFile path
  value <- right "captured scheduling JSON" (parseJson raw)
  doc <- right "captured scheduling JSTG" (readAstDoc value)
  let main1 = LM.Identity "binding" "main" "Main" "main1" "v" Nothing Nothing
  sites <- right "captured main1 sites" (schedSeqSites doc main1)
  formals <- right "captured main1 formals" (schedSeqFormals doc main1)
  let sats = concatMap collectSats sites
      scope = formals ++ concatMap siteBinders sites
  assert "captured main1 binds two sat actions" (length sats == 2)
  plans <- mapM (right "captured sat plan" . satCapturePlan scope) sats
  assert "both sats capture the two MVar# refs and nothing else"
    (all (\p -> satFreeW p == [] && satFreeR p == [ipv5Ident, ipv3Ident]) plans)
  assert "captured arity stays the single VOID formal"
    (all ((== 1) . satArityLeft) plans)
  assert "captured private info names the action with env lanes"
    (all ((== ("main1_sat", 1, 0, 2)) . satPrivateInfo) plans)
  putStrLn "ModuleSchedSatCheck: captured main1 sat plans passed"
  where
    collectSats site = case schedScrut site of
      ScrutLetSat sat sub _ -> sat : concatMap collectSats sub
      _ -> []
    siteBinders site = case schedCase site of
      AstCase _ b _ alts ->
        b : concat [bs | AstAlt _ bs _ <- alts] ++ concatMap siteBinders (subSites site)
      _ -> concatMap siteBinders (subSites site)
    subSites site = case schedScrut site of
      ScrutLetSat _ sub _ -> sub
      _ -> []

ipv5Ident, ipv3Ident :: AstIdent
ipv5Ident = AstIdent BindingEntity Nothing Nothing "v" "ipv5" Nothing (Just 0)
ipv3Ident = AstIdent BindingEntity Nothing Nothing "v" "ipv3" Nothing (Just 0)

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
