-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the whole-entry int-forward wrapper lane
-- (@entrySuccess@, @entryHandlerDiscards@, @entryHandlerWrites@,
-- @entryRetryBypass@: direct owned-worker application on the void
-- token, int result).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@ worker\/wrapper split): binder representations,
-- @dont-care@ cost centres, the global @void#@ token, a dead int
-- formal, and the absent @dead_end@ on entries. The positives pin
-- recognition facts, the exact emitted op lists and the join
-- re-derivation; the refusal table pins the first deviation of every
-- non-member shape.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function)
  )
import Jstg.Ast
  ( AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (..)
  , Entity (BindingEntity)
  , binderIdent
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , CaseResume (..)
  )
import ModuleStmEntrySeqForward

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveLower
    , joinRoundTrip
    , refusalTable
    , lowerRefusalTable
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmEntrySeqForwardCheck: FAILED" >> ioError (userError "int-forward checks failed"))
  putStrLn "ModuleStmEntrySeqForwardCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

-- | Total final-op check: the method must end in @FIReturn@.
-- Replaces the partial @last (fmCode ...) == FIReturn@.
endsWithReturn :: [FinishedOp] -> Bool
endsWithReturn [] = False
endsWithReturn (x : xs) = go x xs
  where
    go cur [] = cur == FIReturn
    go cur (y : ys) = cur `seq` go y ys

voidFormal :: AstBinder
voidFormal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)) [] Nothing

dsFormal :: AstBinder
dsFormal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "ds" Nothing (Just 0)) [AstRep "int"] Nothing

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

contIdent :: AstIdent
contIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "forwardCont" Nothing (Just 0)

trivialRhs :: AstRhs
trivialRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
  (AstApp contIdent []) (Just [AstRep "lifted"]) Nothing

workerRhs :: AstRhs
workerRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
  (AstApp contIdent []) (Just [AstRep "int"]) Nothing

-- | The four production wrapper bindings, each a lifted reentrant
-- closure of one dead @ds@ int formal plus one erased void formal
-- whose body directly applies the owned @$w@ worker to the void
-- token. The wrappers differ only in worker identity; the shape is
-- otherwise identical.
quads :: [(String, String, Integer)]
quads =
  [ ("entrySuccess", "$wentrySuccess", 0)
  , ("entryHandlerDiscards", "$wentryHandlerDiscards", 1)
  , ("entryHandlerWrites", "$wentryHandlerWrites", 2)
  , ("entryRetryBypass", "$wentryRetryBypass", 3)
  ]

quadDoc :: String -> String -> Integer -> (AstDoc, LM.Identity, AstIdent, LM.Identity)
quadDoc entryName workerName ord = (doc, entryKey, workerIdent, workerKey)
  where
    entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" entryName Nothing (Just ord)
    entryKey = LM.Identity "binding" "test-unit" "Worker" entryName "v" (Just (fromInteger ord)) Nothing
    workerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" workerName Nothing (Just ord)
    workerKey = LM.Identity "binding" "test-unit" "Worker" workerName "v" (Just (fromInteger ord)) Nothing
    body = AstApp workerIdent [AstVar voidPrim]
    doc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder entryIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal] body (Just [AstRep "int"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [AstRep "lifted"] (Just True)) workerRhs]
      , AstBindGroup False [AstBind (AstBinder contIdent [AstRep "lifted"] (Just True)) trivialRhs]
      ] [] [] []

-- | Rebuild the first quad document around a variant entry body.
docWithBody :: AstExpr -> AstDoc
docWithBody body = case quadDoc "entrySuccess" "$wentrySuccess" 0 of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal] body (Just [AstRep "int"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs]
      , AstBindGroup False [AstBind (AstBinder contIdent [AstRep "lifted"] (Just True)) trivialRhs]
      ] cons tycons externals
  where
    entryIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "entrySuccess" Nothing (Just 0)
    workerIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wentrySuccess" Nothing (Just 0)

-- | Rebuild the first quad document around a variant entry closure.
docWithClosure :: AstRhs -> AstDoc
docWithClosure rhs = case quadDoc "entrySuccess" "$wentrySuccess" 0 of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True)) rhs]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs]
      , AstBindGroup False [AstBind (AstBinder contIdent [AstRep "lifted"] (Just True)) trivialRhs]
      ] cons tycons externals
  where
    entryIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "entrySuccess" Nothing (Just 0)
    workerIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wentrySuccess" Nothing (Just 0)

-- | Rebuild the first quad document around a variant worker closure.
docWithWorker :: AstRhs -> AstDoc
docWithWorker wrhs = case quadDoc "entrySuccess" "$wentrySuccess" 0 of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
            (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) wrhs]
      , AstBindGroup False [AstBind (AstBinder contIdent [AstRep "lifted"] (Just True)) trivialRhs]
      ] cons tycons externals
  where
    entryIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "entrySuccess" Nothing (Just 0)
    workerIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wentrySuccess" Nothing (Just 0)

quadReq :: LM.Identity -> LM.Identity -> (ModuleRequest, RefBodyAlt)
quadReq entryKey workerKey = (req, alt)
  where
    alt = RefCaseBodyAlt entryKey 41 Function 2 41 [workerKey] [] ["int", "void"] ["int"]
      [CaseWordResultResume 42 0 0 1]
    req = ModuleRequest "test-unit" "Worker"
      (replicate 64 'a') (replicate 64 'b') [entryKey] Nothing [] [] [] [] []
      [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 2)
          (Just ["int", "void"]) (Just ["int"]) Nothing Nothing [workerKey] Nothing
          (Just (BodyInfo "b41.info" ["int", "void"] [] Nothing))
      , ModuleBinding workerKey LM.KindFunction (Just 7) (Just 1)
          (Just ["void"]) Nothing Nothing Nothing [workerKey] Nothing Nothing
      ] [entryKey, workerKey] [] [] [alt]

positiveShape :: IO Bool
positiveShape = and <$> mapM checkOne quads
  where
    checkOne (entryName, workerName, ord) =
      let (doc, entryKey, workerIdent, workerKey) = quadDoc entryName workerName ord
          expected = ForwardShape entryKey workerIdent workerKey
      in and <$> sequence
        [ assert ("int-forward proves " ++ entryName)
            (forwardDiagnosis doc entryKey == Right expected)
        , assert ("int-forward facts carry " ++ entryName)
            (forwardFacts doc entryKey == Just expected)
        , assert ("int-forward shape selects " ++ entryName)
            (forwardShape doc entryKey)
        ]

positiveLower :: IO Bool
positiveLower = and <$> mapM lowerOne quads
  where
    lowerOne (entryName, workerName, ord) =
      let (doc, entryKey, _, workerKey) = quadDoc entryName workerName ord
          (req, alt) = quadReq entryKey workerKey
      in case lowerStmEntrySeqForwardMethods doc req alt of
        Left err -> assert ("int-forward lowering refused " ++ entryName ++ ": " ++ err) False
        Right [entry, resume] -> and <$> sequence
          [ assert ("entry method name and infos for " ++ entryName)
              (fmName entry == "b41" && fmInfos entry == take 1 (forwardMethodInfos 41))
          , assert ("resume method name and infos for " ++ entryName)
              (fmName resume == "b42" && fmInfos resume == forwardResumeInfos 41)
          , assert ("entry emits the worker capture plus the generic void transfer for " ++ entryName)
              (let code = concatMap show (fmCode entry)
               in all (`isInfixOf` code) ["ofFunction", "pushInfo", "applyVoid"]
                  && not ("FInvokeSpecial \"ghcjvm.rts.Pap\"" `isInfixOf` code))
          , assert ("entry carries no STM transaction frame for " ++ entryName)
              (not (any (`isInfixOf` concatMap show (fmCode entry))
                ["AtomicallyFrame", "enterNullaryAction", "newTVar"]))
          , assert ("resume stages the delivered word without casting for " ++ entryName)
              (let code = concatMap show (fmCode resume)
               in "FArrayLoadLong" `isInfixOf` code
                  && not ("CheckCast" `isInfixOf` code))
          , assert ("resume publishes the word and returns the enter status for " ++ entryName)
              (all (`isInfixOf` concatMap show (fmCode resume))
                ["FArrayStoreLong"]
                && endsWithReturn (fmCode resume)
                && FLdcInt 2 `elem` fmCode resume)
          ]
        Right _ -> assert ("int-forward lowers exactly two methods for " ++ entryName) False

joinRoundTrip :: IO Bool
joinRoundTrip = and <$> mapM joinOne quads
  where
    joinOne (entryName, workerName, ord) =
      let (doc, entryKey, _, workerKey) = quadDoc entryName workerName ord
          (req, alt) = quadReq entryKey workerKey
      in case lowerStmEntrySeqForwardMethods doc req alt of
        Left err -> assert ("int-forward join prelude refused " ++ entryName ++ ": " ++ err) False
        Right methods -> assert ("int-forward join re-derives the supplied methods for " ++ entryName)
          (checkStmEntrySeqForwardJoin doc req alt methods == Right ())

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "outside-module identity refuses"
      (forwardDiagnosis otherUnitDoc entryKey0
        == Left "stm entry-seq forward entry identity is outside the source module inventory")
  , assert "recursive group refuses"
      (forwardDiagnosis recursiveDoc entryKey0
        == Left "stm entry-seq forward source entry belongs to a recursive binding group")
  , assert "constructor right-hand side refuses (not a closure)"
      (forwardDiagnosis (docWithClosure conRhs) entryKey0
        == Left "stm entry-seq forward entry is not a closure")
  , assert "updatable closure refuses"
      (forwardDiagnosis (docWithClosure updatableRhs) entryKey0
        == Left "stm entry-seq forward entry is not a reentrant closure")
  , assert "unlifted binder refuses"
      (forwardDiagnosis unliftedDoc entryKey0
        == Left "stm entry-seq forward entry binder is not lifted")
  , assert "single-formal entry refuses"
      (forwardDiagnosis (docWithClosure singleFormalRhs) entryKey0
        == Left "stm entry-seq forward formals are not one int word plus one erased void token")
  , assert "swapped formals refuse"
      (forwardDiagnosis (docWithClosure swappedRhs) entryKey0
        == Left "stm entry-seq forward formals are not one int word plus one erased void token")
  , assert "dead int formal under another name admits (deadness is structural)"
      (forwardDiagnosis (docWithClosure liveNamedRhs) entryKey0
        == Right (ForwardShape entryKey0 workerIdent0 workerKey0))
  , assert "live int formal refuses (word formal used in body)"
      (forwardDiagnosis (docWithClosure liveUseRhs) entryKey0
        == Left "stm entry-seq forward int word formal is live in the wrapper body")
  , assert "lifted ds formal refuses"
      (forwardDiagnosis (docWithClosure liftedDsRhs) entryKey0
        == Left "stm entry-seq forward formals are not one int word plus one erased void token")
  , assert "lifted result refuses (entry result is the int word lane)"
      (forwardDiagnosis (docWithClosure liftedResultRhs) entryKey0
        == Left "stm entry-seq forward entry result is not the int word lane")
  , assert "dead-end marker refuses"
      (forwardDiagnosis (docWithClosure deadEndRhs) entryKey0
        == Left "stm entry-seq forward entry carries a dead-end marker")
  , assert "free variable refuses"
      (forwardDiagnosis (docWithClosure freeRhs) entryKey0
        == Left "stm entry-seq forward entry closes over a free variable")
  , assert "sat-let body refuses"
      (forwardDiagnosis (docWithBody satBody) entryKey0
        == Left "stm entry-seq forward body binds a sat let")
  , assert "non-application body refuses"
      (forwardDiagnosis (docWithBody nonAppBody) entryKey0
        == Left "stm entry-seq forward body is not the direct worker application")
  , assert "primop body refuses (no STM tail in the wrapper)"
      (forwardDiagnosis (docWithBody primopBody) entryKey0
        == Left "stm entry-seq forward body is not the direct worker application")
  , assert "two-argument application refuses"
      (forwardDiagnosis (docWithBody twoArgBody) entryKey0
        == Left "stm entry-seq forward application is not the single void application")
  , assert "non-void token refuses"
      (forwardDiagnosis (docWithBody badTokenBody) entryKey0
        == Left "stm entry-seq forward void token is not the erased void token")
  , assert "literal token refuses"
      (forwardDiagnosis (docWithBody litTokenBody) entryKey0
        == Left "stm entry-seq forward void token is not the erased void token")
  , assert "local worker refuses (must be the owned global)"
      (forwardDiagnosis (docWithBody localWorkerBody) entryKey0
        == Left "stm entry-seq forward worker is not an owned top-level value")
  , assert "outside-module worker refuses"
      (forwardDiagnosis (docWithBody foreignWorkerBody) entryKey0
        == Left "stm entry-seq forward worker is outside the source module")
  , assert "missing worker refuses"
      (forwardDiagnosis (docWithBody ghostWorkerBody) entryKey0
        == Left "stm entry-seq forward entry is missing from the source document")
  , assert "worker constructor refuses"
      (forwardDiagnosis (docWithWorker conRhs) entryKey0
        == Left "stm entry-seq forward worker is not a closure")
  , assert "worker updatable refuses"
      (forwardDiagnosis (docWithWorker updatableWorkerRhs) entryKey0
        == Left "stm entry-seq forward worker is not a reentrant closure")
  , assert "two-formal worker refuses"
      (forwardDiagnosis (docWithWorker twoFormalWorkerRhs) entryKey0
        == Left "stm entry-seq forward worker does not take exactly one erased void formal")
  ]
  where
    (doc0, entryKey0, workerIdent0, workerKey0) = quadDoc "entrySuccess" "$wentrySuccess" 0
    otherUnitDoc = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    recursiveDoc = case doc0 of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup True [AstBind (AstBinder entryIdentT [AstRep "lifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
                (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing)]
          ] cons tycons externals
    unliftedDoc = case doc0 of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder entryIdentT [AstRep "unlifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
                (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs]
          ] cons tycons externals
    entryIdentT = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "entrySuccess" Nothing (Just 0)
    conRhs = AstConRhs "current" workerIdent0 [] Nothing
    updatableRhs = AstClosure "updatable" "dont-care" [] [dsFormal, voidFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing
    singleFormalRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing
    swappedRhs = AstClosure "reentrant" "dont-care" [] [voidFormal, dsFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing
    liveNamedRhs = AstClosure "reentrant" "dont-care" [] [wwFormal, voidFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing
    wwFormal = local "ww" 4 ["int"]
    liveUseRhs = AstClosure "reentrant" "dont-care" [] [wwFormal, voidFormal]
      (AstApp workerIdent0 [AstVar (binderIdent wwFormal)]) (Just [AstRep "int"]) Nothing
    liftedDsRhs = AstClosure "reentrant" "dont-care" [] [local "ds" 4 ["lifted"], voidFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing
    liftedResultRhs = AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "lifted"]) Nothing
    deadEndRhs = AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) (Just True)
    freeRhs = AstClosure "reentrant" "dont-care" [binderIdent (local "cap" 9 ["lifted"])] [dsFormal, voidFormal]
      (AstApp workerIdent0 [AstVar voidPrim]) (Just [AstRep "int"]) Nothing
    satBind = AstBind (local "sat" 8 ["lifted"]) workerRhs
    satBody = AstLet False [satBind] (AstApp workerIdent0 [AstVar voidPrim])
    nonAppBody = AstLit (NumberLiteral "int" "7")
    primopBody =
      AstOp (PrimOp "newTVar#") [AstVar workerIdent0, AstVar voidPrim] [AstRep "unlifted"] Nothing
    twoArgBody = AstApp workerIdent0 [AstVar voidPrim, AstVar voidPrim]
    badTokenBody = AstApp workerIdent0 [AstVar (binderIdent (local "sat" 8 ["lifted"]))]
    litTokenBody = AstApp workerIdent0 [AstLitArg (NumberLiteral "int" "0")]
    localWorkerBody = AstApp (binderIdent (local "sat" 8 ["lifted"])) [AstVar voidPrim]
    foreignWorkerBody = AstApp
      (AstIdent BindingEntity (Just "other-unit") (Just "Worker") "v" "$wentrySuccess" Nothing (Just 0))
      [AstVar voidPrim]
    ghostWorkerBody = AstApp
      (AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wghost" Nothing (Just 0))
      [AstVar voidPrim]
    updatableWorkerRhs = AstClosure "updatable" "dont-care" [] [voidFormal]
      (AstApp contIdent []) (Just [AstRep "int"]) Nothing
    twoFormalWorkerRhs = AstClosure "reentrant" "dont-care" [] [local "tvf" 0 ["unlifted"], voidFormal]
      (AstApp contIdent []) (Just [AstRep "int"]) Nothing

lowerRefusalTable :: IO Bool
lowerRefusalTable = and <$> sequence
  [ assert "plain alternative refuses (no resume claim)"
      (isLeft (lowerStmEntrySeqForwardMethods doc0 req0 plainAlt))
  , assert "wrong resume label refuses"
      (isLeft (lowerStmEntrySeqForwardMethods doc0 req0 badResumeAlt))
  , assert "wrong resume word count refuses"
      (isLeft (lowerStmEntrySeqForwardMethods doc0 req0 badCountsAlt))
  , assert "lifted result spell refuses"
      (isLeft (lowerStmEntrySeqForwardMethods doc0 req0 intResultAlt))
  , assert "refs mismatch refuses"
      (isLeft (lowerStmEntrySeqForwardMethods doc0 req0 badRefsAlt))
  , assert "missing worker placement row refuses"
      (lowerStmEntrySeqForwardMethods doc0 noWorkerReq alt0
        == Left "stm entry-seq forward request has no worker placement row")
  , assert "worker outside the request inventory refuses"
      (lowerStmEntrySeqForwardMethods doc0 noWorkerCoverReq alt0
        == Left "stm entry-seq forward worker is not covered by the request inventory")
  , assert "colliding worker label refuses"
      (lowerStmEntrySeqForwardMethods doc0 collidingWorkerReq alt0
        == Left "stm entry-seq forward worker label collides with the resume placement")
  , assert "request module mismatch refuses"
      (lowerStmEntrySeqForwardMethods otherUnitDoc0 req0 alt0
        == Left "stm entry-seq forward request module differs from its source document")
  , assert "two-argument scrutinee refuses lowering"
      (lowerStmEntrySeqForwardMethods (docWithBody twoArgLowerBody) req0 alt0
        == Left "stm entry-seq forward application is not the single void application")
  , assert "sat-let body refuses lowering"
      (lowerStmEntrySeqForwardMethods (docWithBody satLowerBody) req0 alt0
        == Left "stm entry-seq forward body binds a sat let")
  ]
  where
    (doc0, entryKey0, _, workerKey0) = quadDoc "entrySuccess" "$wentrySuccess" 0
    (req0, alt0) = quadReq entryKey0 workerKey0
    otherUnitDoc0 = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    plainAlt = RefBodyAlt entryKey0 41 Function 2 41 [workerKey0] [] ["int", "void"] ["int"]
    badResumeAlt = RefCaseBodyAlt entryKey0 41 Function 2 41 [workerKey0] [] ["int", "void"] ["int"]
      [CaseResume 42 1 0]
    badCountsAlt = RefCaseBodyAlt entryKey0 41 Function 2 41 [workerKey0] [] ["int", "void"] ["int"]
      [CaseWordResultResume 42 0 0 0]
    intResultAlt = RefCaseBodyAlt entryKey0 41 Function 2 41 [workerKey0] [] ["int", "void"] ["lifted"]
      [CaseWordResultResume 42 0 0 1]
    badRefsAlt = RefCaseBodyAlt entryKey0 41 Function 2 41 [] [] ["int", "void"] ["int"]
      [CaseWordResultResume 42 0 0 1]
    noWorkerReq = req0
      { mrBindings = [row | row <- mrBindings req0, mbId row == entryKey0] }
    noWorkerCoverReq = noWorkerReq
      { mrInventory = [entryKey0] }
    collidingWorkerReq = req0
      { mrBindings = [entryRow0, collidingWorkerRow] }
    entryRow0 = ModuleBinding entryKey0 LM.KindFunction (Just 41) (Just 2)
      (Just ["int", "void"]) (Just ["int"]) Nothing Nothing [workerKey0] Nothing
      (Just (BodyInfo "b41.info" ["int", "void"] [] Nothing))
    collidingWorkerRow = ModuleBinding workerKey0 LM.KindFunction (Just 42) (Just 1)
      (Just ["void"]) Nothing Nothing Nothing [workerKey0] Nothing Nothing
    twoArgLowerBody = AstApp
      (AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wentrySuccess" Nothing (Just 0))
      [AstVar voidPrim, AstVar voidPrim]
    satLowerBody = AstLet False [AstBind (local "sat" 8 ["lifted"]) workerRhs]
      (AstApp
        (AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wentrySuccess" Nothing (Just 0))
        [AstVar voidPrim])

admissionsPin :: IO Bool
admissionsPin = assert "int-forward lane proposes no new runtime admission"
  (null proposedStmEntrySeqForwardAdmissions)
