-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused sat-action capture facts and refusal controls.
-- |
-- | The staged Pap construction rides the existing bounded array
-- | vocabulary: @FNewWordArray@\/@FNewRefArray@\/@FNewByteArray@ sized
-- | by the lane counts, @FArrayStoreLong@ word fills, @FArrayStore@
-- | ref fills, @FArrayStoreByte@ tag fills (word tag 1, ref tag 0,
-- | words-first order), then the cloning @Pap@ @new@\/@\<init\>@
-- | triple; a fully-empty sat instead shares the canonical empty
-- | environment through the admitted @Pap.ofFunction@ triple over the
-- | action row. Slot bounds, prefix presence and scratch disjointness
-- | refuse with named diagnostics.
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
      , FNewByteArray 1, FDup, FLdcInt 0, FLdcInt 0, FArrayStoreByte, FStoreRef 6
      , FNew "ghcjvm.rts.Pap", FDup
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 9, FArrayLoad
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 10, FArrayLoad
      , FLoadRef 4, FLoadRef 5, FLoadRef 6, FLdcInt 1
      , FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
          "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
      , FStoreRef 7
      ])
  assert "env tags match Abi REP_REF 0 and REP_INT 1"
    (repRefTag == 0 && repWordTag == 1)
  assert "word and ref frees capture with word-first tags in order"
    (satCaptureOps capture [(wordIdent, 2), (refIdent, 3)] testSite == Right
      [ FNewWordArray 1, FDup, FLdcInt 0, FLoadWord 2, FArrayStoreLong, FStoreRef 4
      , FNewRefArray 1, FDup, FLdcInt 0, FLoadRef 3, FArrayStore, FStoreRef 5
      , FNewByteArray 2
      , FDup, FLdcInt 0, FLdcInt 1, FArrayStoreByte
      , FDup, FLdcInt 1, FLdcInt 0, FArrayStoreByte
      , FStoreRef 6
      , FNew "ghcjvm.rts.Pap", FDup
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 9, FArrayLoad
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 10, FArrayLoad
      , FLoadRef 4, FLoadRef 5, FLoadRef 6, FLdcInt 1
      , FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
          "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
      , FStoreRef 7
      ])
  assert "both-REF main1 env captures with two ref tags"
    (satCaptureOps (SatCapture actIdent [] [ipv5Ident, ipv3Ident] 1) [(ipv5Ident, 2), (ipv3Ident, 3)] testSite == Right
      [ FNewWordArray 0, FStoreRef 4
      , FNewRefArray 2
      , FDup, FLdcInt 0, FLoadRef 2, FArrayStore
      , FDup, FLdcInt 1, FLoadRef 3, FArrayStore
      , FStoreRef 5
      , FNewByteArray 2
      , FDup, FLdcInt 0, FLdcInt 0, FArrayStoreByte
      , FDup, FLdcInt 1, FLdcInt 0, FArrayStoreByte
      , FStoreRef 6
      , FNew "ghcjvm.rts.Pap", FDup
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 9, FArrayLoad
      , FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 10, FArrayLoad
      , FLoadRef 4, FLoadRef 5, FLoadRef 6, FLdcInt 1
      , FInvokeSpecial "ghcjvm.rts.Pap" "<init>"
          "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
      , FStoreRef 7
      ])
  assert "fully-empty sat shares the canonical empty Pap"
    (satCaptureOps (SatCapture actIdent [] [] 1) [] testSite == Right
      [ FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 10, FArrayLoad
      , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
      , FStoreRef 7
      ])
  assert "missing slot refuses before construction"
    (satCaptureOps capture [(wordIdent, 2)] testSite
      == Left "scheduling sat capture slot for free variable rm is missing")
  refusesOps "fiber slot env refuses as outside method locals"
    "scheduling sat capture slot for free variable wn is outside method locals"
    (satCaptureOps capture [(wordIdent, 1), (refIdent, 3)] testSite)
  refusesOps "scratch slot at max_locals refuses"
    "scheduling sat capture action value slot 8 is outside method locals"
    (satCaptureOps capture [(wordIdent, 2), (refIdent, 3)] (testSite { satActionSlot = 8 }))
  refusesOps "aliased scratch slots refuse"
    "scheduling sat capture scratch slots must be pairwise distinct"
    (satCaptureOps capture [(wordIdent, 2), (refIdent, 3)] (testSite { satTagsSlot = 5 }))
  refusesOps "scratch slot colliding with the env refuses"
    "scheduling sat capture scratch slot 5 collides with an environment slot"
    (satCaptureOps (SatCapture actIdent [] [refIdent] 1) [(refIdent, 5)] testSite)
  refusesOps "empty descriptor prefix refuses"
    "scheduling sat capture Pap descriptor load prefix is empty"
    (satCaptureOps capture [(wordIdent, 2), (refIdent, 3)] (testSite { satDescCode = [] }))
  refusesOps "empty action prefix refuses"
    "scheduling sat capture action FUNCTION load prefix is empty"
    (satCaptureOps capture [(wordIdent, 2), (refIdent, 3)] (testSite { satFunCode = [] }))
  putStrLn "ModuleSchedSatCheck: sat capture facts and refusals passed"

testSite :: SatCaptureSite
testSite = SatCaptureSite
  [FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 9, FArrayLoad]
  [FLoadRef 0, FGetField "hs/test/Test" "infos" "[Lghcjvm/rts/Info;", FLdcInt 10, FArrayLoad]
  4 5 6 7 8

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

-- | An ops refusal must carry the exact scheduling message.
refusesOps :: String -> String -> Either String [FinishedOp] -> IO ()
refusesOps label expected result = case result of
  Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
  Right _ -> fail (label ++ ": unexpectedly admitted")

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
