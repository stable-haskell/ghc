-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the solo-rebox wrapper STM spine lane
-- (@bypassRight@: void-formal entry casing the void-only worker
-- result on @MkSolo#@, sat @I#@ rebox let, @MkSolo#@ terminal).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@ worker\/wrapper split): binder representations,
-- @dont-care@ cost centres, the global @void#@ token, and the absent
-- @dead_end@ on entries. The positives pin recognition facts, the
-- exact emitted op lists and the join re-derivation; the refusal table
-- pins the first deviation of every non-member shape, including the
-- Main run-continuation rebox tail that shares the inner shape.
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
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt)
  , AstConstructor (AstConstructor)
  , ConstructorLayout (FieldReps)
  , AstTycon (AstTycon)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , binderIdent
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , CaseResume (..)
  )
import ModuleStmEntrySeqRebox

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveLower
    , joinRoundTrip
    , refusalTable
    , lowerRefusalTable
    , mainNegative
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmEntrySeqReboxCheck: FAILED" >> ioError (userError "solo-rebox checks failed"))
  putStrLn "ModuleStmEntrySeqReboxCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- | Total final-op check: the method must end in @FIReturn@.
-- Replaces the partial @last (fmCode ...) == FIReturn@.
endsWithReturn :: [FinishedOp] -> Bool
endsWithReturn [] = False
endsWithReturn (x : xs) = go x xs
  where
    go cur [] = cur == FIReturn
    go cur (y : ys) = cur `seq` go y ys

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

unitHash :: AstIdent
unitHash = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "(##)" Nothing Nothing

iHashCon :: AstIdent
iHashCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

iHashId :: LM.Identity
iHashId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

-- | The canonical production-shaped document, parameterized by the
-- entry/worker names and every generated local name: the provider of
-- the positive plus the renamed positive proving generated names play
-- no role.
reboxDoc :: String -> String -> (String, String, String, String) -> (AstDoc, LM.Identity, AstIdent, LM.Identity)
reboxDoc entryName workerName (wildN, wwN, satN, voidN) =
  (doc, entryKey, workerIdent, workerKey)
  where
    entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" entryName Nothing (Just 0)
    entryKey = LM.Identity "binding" "test-unit" "Worker" entryName "v" (Just 0) Nothing
    workerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" workerName Nothing (Just 0)
    workerKey = LM.Identity "binding" "test-unit" "Worker" workerName "v" (Just 0) Nothing
    voidB = local voidN 0 []
    wildB = local wildN 0 ["int"]
    wwB = local wwN 0 ["int"]
    satB = local satN 0 ["lifted"]
    body = AstCase (AstApp workerIdent [AstVar voidPrim])
      wildB (MultiAlt 1)
      [AstAlt (DataAlt mkSoloCon) [wwB]
        (AstLet False [AstBind satB (AstConRhs "current" iHashCon [AstVar (binderIdent wwB)] Nothing)]
          (AstCon mkSoloCon [AstVar (binderIdent satB)] []))]
    workerBody = AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []
    doc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder entryIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [voidB] body (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [local voidN 1 []] workerBody (Just [AstRep "int"]) Nothing)]
      ] [AstConstructor iHashCon intTycon 1 1 (FieldReps [AstRep "int"])]
        [AstTycon intTycon [(iHashCon, 1)]] []

names0 :: (String, String, String, String)
names0 = ("wild", "ww", "bypassRight_sat", "void")

names1 :: (String, String, String, String)
names1 = ("w0", "w1", "box0", "v0")

canonDoc :: (AstDoc, LM.Identity, AstIdent, LM.Identity)
canonDoc = reboxDoc "bypassRight" "$wbypassRight" names0

reboxReq :: LM.Identity -> LM.Identity -> (ModuleRequest, RefBodyAlt)
reboxReq entryKey workerKey = (req, alt)
  where
    alt = RefCaseBodyAlt entryKey 21 Function 1 21 [workerKey] [] ["void"] ["lifted"]
      [CaseWordResultResume 22 0 0 1]
    req = ModuleRequest
      { mrUnit = "test-unit", mrModule = "Worker"
      , mrDocHash = replicate 64 'a', mrSrcHash = replicate 64 'b'
      , mrBlockEntries = [entryKey], mrProgramEntry = Nothing, mrImports = []
      , mrStatics = [], mrStaticDefs = [], mrConstructors = [LM.Constructor iHashId 1 ["int"]]
      , mrLiterals = []
      , mrBindings =
          [ ModuleBinding entryKey LM.KindFunction (Just 21) (Just 1)
              (Just ["void"]) (Just ["lifted"]) Nothing Nothing [workerKey] Nothing
              (Just (BodyInfo "b21.info" ["void"] [] Nothing))
          , ModuleBinding workerKey LM.KindFunction (Just 7) (Just 1)
              (Just ["void"]) (Just ["int"]) Nothing Nothing [] Nothing Nothing
          ]
      , mrInventory = [entryKey, workerKey], mrRefusedBindings = [], mrRefusedRefs = []
      , mrBodyAlts = [alt]
      }

positiveShape :: IO Bool
positiveShape = and <$> sequence
  [ checkNames "production names" "bypassRight" "$wbypassRight" names0
  , checkNames "renamed locals" "bypassRight" "$wbypassRight" names1
  ]
  where
    checkNames label entryName workerName names =
      let (doc, entryKey, _, workerKey) = reboxDoc entryName workerName names
      in and <$> sequence
        [ assert ("solo-rebox selects " ++ label)
            (reboxShape doc entryKey)
        , assert ("solo-rebox facts carry " ++ label)
            (case reboxFacts doc entryKey of
              Just shape -> rsEntry shape == entryKey && rsWorkerKey shape == workerKey
              Nothing -> False)
        , assert ("solo-rebox diagnosis proves " ++ label)
            (case reboxDiagnosis doc entryKey of
              Right shape -> rsWorkerKey shape == workerKey
              Left _ -> False)
        ]

positiveLower :: IO Bool
positiveLower =
  let (doc, entryKey, _, workerKey) = canonDoc
      (req, alt) = reboxReq entryKey workerKey
  in case lowerStmEntrySeqReboxMethods doc req alt of
    Left err -> assert ("solo-rebox lowering refused: " ++ err) False
    Right [entry, resume] -> and <$> sequence
      [ assert "entry method name and infos"
          (fmName entry == "b21" && fmInfos entry == take 1 (reboxMethodInfos 21))
      , assert "resume method name and infos"
          (fmName resume == "b22" && fmInfos resume == reboxResumeInfos 21)
      , assert "entry never checkcasts and reads no word bank"
          (not (any (`isInfixOf` concatMap show (fmCode entry)) ["CheckCast", "FArrayLoadLong", "Con$W1"]))
      , assert "entry emits the worker capture plus the void transfer"
          (all (`isInfixOf` concatMap show (fmCode entry))
            ["descriptor", "pushInfo", "applyVoid"])
      , assert "entry void transfer carries the exact slash descriptor triple"
          (show (FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
            `isInfixOf` concatMap show (fmCode entry))
      , assert "entry void transfer has no dotted package descriptor"
          (not ("(Lghcjvm.rts.Fiber;" `isInfixOf` concatMap show (fmCode entry)))
      , assert "entry carries no STM frame and no word transfer"
          (not (any (`isInfixOf` concatMap show (fmCode entry))
            ["AtomicallyFrame", "enterNullaryAction", "applyWord", "newTVar"]))
      , assert "entry returns the void-transfer status"
          (endsWithReturn (fmCode entry))
      , assert "resume stages the delivered word without casting"
          (let code = concatMap show (fmCode resume)
           in "FArrayLoadLong" `isInfixOf` code
              && not ("CheckCast" `isInfixOf` code))
      , assert "resume allocates the source I# cell with the 16-byte charge"
          (all (`isInfixOf` concatMap show (fmCode resume))
            ["Con$W1", "chargeAfterSuccess"])
      , assert "resume roots the box and returns status 1"
          (all (`isInfixOf` concatMap show (fmCode resume))
            ["FArrayStore"]
            && endsWithReturn (fmCode resume)
            && FLdcInt 1 `elem` fmCode resume)
      ]
    Right _ -> assert "solo-rebox lowers exactly two methods" False

joinRoundTrip :: IO Bool
joinRoundTrip =
  let (doc, entryKey, _, workerKey) = canonDoc
      (req, alt) = reboxReq entryKey workerKey
  in case lowerStmEntrySeqReboxMethods doc req alt of
    Left err -> assert ("solo-rebox join prelude refused: " ++ err) False
    Right methods -> assert "solo-rebox join re-derives the supplied methods"
      (checkStmEntrySeqReboxJoin doc req alt methods == Right ())

-- Canonical local binders (the production names) shared by the
-- refusal fixtures below.
voidB0 :: AstBinder
voidB0 = local "void" 0 []

wildB0 :: AstBinder
wildB0 = local "wild" 0 ["int"]

wwB0 :: AstBinder
wwB0 = local "ww" 0 ["int"]

satB0 :: AstBinder
satB0 = local "bypassRight_sat" 0 ["lifted"]

entryIdent0 :: AstIdent
entryIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bypassRight" Nothing (Just 0)

entryKey0 :: LM.Identity
entryKey0 = LM.Identity "binding" "test-unit" "Worker" "bypassRight" "v" (Just 0) Nothing

workerIdent0 :: AstIdent
workerIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wbypassRight" Nothing (Just 0)

innerLet0 :: AstExpr
innerLet0 = AstLet False [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent wwB0)] Nothing)]
  (AstCon mkSoloCon [AstVar (binderIdent satB0)] [])

innerCase0 :: AstIdent -> AstExpr
innerCase0 worker = AstCase (AstApp worker [AstVar voidPrim])
  wildB0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [wwB0] innerLet0]

canonBody0 :: AstExpr
canonBody0 = innerCase0 workerIdent0

workerRhs0 :: AstRhs
workerRhs0 = AstClosure "reentrant" "dont-care" [] [local "void" 1 []]
  (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) Nothing

-- | Rebuild the canonical document around a variant entry body.
docWithBody :: AstExpr -> AstDoc
docWithBody body = case canonDoc of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [voidB0] body (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs0]
      ] cons tycons externals

-- | Rebuild the canonical document around a variant worker closure.
docWithWorker :: AstRhs -> AstDoc
docWithWorker wrhs = case canonDoc of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [voidB0]
            canonBody0 (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) wrhs]
      ] cons tycons externals

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "outside-module identity refuses"
      (reboxDiagnosis otherUnitDoc entryKey0
        == Left "stm entry-seq rebox entry identity is outside the source module inventory")
  , assert "constructor right-hand side refuses (not a closure)"
      (reboxDiagnosis (docWithClosure conRhs) entryKey0
        == Left "stm entry-seq rebox entry is not a closure")
  , assert "updatable closure refuses"
      (reboxDiagnosis (docWithClosure updatableRhs) entryKey0
        == Left "stm entry-seq rebox entry is not a reentrant closure")
  , assert "two-formal entry refuses (handler shape)"
      (reboxDiagnosis (docWithClosure twoFormalRhs) entryKey0
        == Left "stm entry-seq rebox formals are not exactly one erased void token")
  , assert "int formal refuses (forward shape)"
      (reboxDiagnosis (docWithClosure intFirstRhs) entryKey0
        == Left "stm entry-seq rebox formals are not exactly one erased void token")
  , assert "int result refuses"
      (reboxDiagnosis (docWithClosure intResultRhs) entryKey0
        == Left "stm entry-seq rebox entry result is not lifted")
  , assert "dead-end marker refuses"
      (reboxDiagnosis (docWithClosure deadEndRhs) entryKey0
        == Left "stm entry-seq rebox entry carries a dead-end marker")
  , assert "free variable refuses"
      (reboxDiagnosis (docWithClosure freeRhs) entryKey0
        == Left "stm entry-seq rebox entry closes over a free variable")
  , assert "direct-application body refuses (forward shape)"
      (reboxDiagnosis (docWithBody directAppBody) entryKey0
        == Left "stm entry-seq rebox entry body is not the worker case")
  , assert "primop scrutinee refuses"
      (reboxDiagnosis (docWithBody primopBody) entryKey0
        == Left "stm entry-seq rebox scrutinee is not the direct worker application")
  , assert "two-argument worker application refuses"
      (reboxDiagnosis (docWithBody twoArgBody) entryKey0
        == Left "stm entry-seq rebox worker application is not the lone void-token application")
  , assert "non-void token refuses"
      (reboxDiagnosis (docWithBody badTokenBody) entryKey0
        == Left "stm entry-seq rebox worker application token is not the erased void token")
  , assert "lifted case binder refuses"
      (reboxDiagnosis (docWithBody liftedBinderBody) entryKey0
        == Left "stm entry-seq rebox case binder is not one int local")
  , assert "two alternatives refuse"
      (reboxDiagnosis (docWithBody twoAltBody) entryKey0
        == Left "stm entry-seq rebox case does not bind exactly one MkSolo alternative")
  , assert "other constructor refuses"
      (reboxDiagnosis (docWithBody otherConBody) entryKey0
        == Left "stm entry-seq rebox alternative does not case on MkSolo#")
  , assert "lifted int binder refuses"
      (reboxDiagnosis (docWithBody wwLiftedBody) entryKey0
        == Left "stm entry-seq rebox case int binder is not one int local")
  , assert "local worker refuses (must be the owned global)"
      (reboxDiagnosis (docWithBody localWorkerBody) entryKey0
        == Left "stm entry-seq rebox worker is not an owned top-level value")
  , assert "outside-module worker refuses"
      (reboxDiagnosis (docWithBody foreignWorkerBody) entryKey0
        == Left "stm entry-seq rebox worker is outside the source module")
  , assert "worker constructor refuses"
      (reboxDiagnosis (docWithWorker conRhs) entryKey0
        == Left "stm entry-seq rebox worker is not a closure")
  , assert "worker updatable refuses"
      (reboxDiagnosis (docWithWorker updatableWorkerRhs) entryKey0
        == Left "stm entry-seq rebox worker is not a reentrant closure")
  , assert "two-void worker refuses"
      (reboxDiagnosis (docWithWorker twoVoidWorkerRhs) entryKey0
        == Left "stm entry-seq rebox worker does not take exactly one erased void formal")
  , assert "worker lifted result refuses"
      (reboxDiagnosis (docWithWorker liftedWorkerRhs) entryKey0
        == Left "stm entry-seq rebox worker result is not int")
  , assert "worker free variable refuses (not a closed Pap)"
      (reboxDiagnosis (docWithWorker freeWorkerRhs) entryKey0
        == Left "stm entry-seq rebox worker closes over a free variable")
  , assert "missing sat let refuses"
      (reboxDiagnosis (docWithBody noLetBody) entryKey0
        == Left "stm entry-seq rebox alternative body is not the sat rebox let")
  , assert "recursive sat group refuses"
      (reboxDiagnosis (docWithBody recursiveLetBody) entryKey0
        == Left "stm entry-seq rebox sat rebox group is recursive")
  , assert "stale-word box refuses"
      (reboxDiagnosis (docWithBody staleBoxBody) entryKey0
        == Left "stm entry-seq rebox sat box does not wrap the delivered int")
  , assert "wrong-constructor terminal refuses"
      (reboxDiagnosis (docWithBody wrongTermBody) entryKey0
        == Left "stm entry-seq rebox terminal is not the MkSolo wrap of the reboxed int")
  ]
  where
    (doc0, _, _, _) = canonDoc
    otherUnitDoc = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    conRhs = AstConRhs "current" workerIdent0 [] Nothing
    updatableRhs = AstClosure "updatable" "dont-care" [] [voidB0]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    twoFormalRhs = AstClosure "reentrant" "dont-care" [] [local "ds" 0 ["lifted"], voidB0]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    intFirstRhs = AstClosure "reentrant" "dont-care" [] [local "ds" 4 ["int"], voidB0]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    intResultRhs = AstClosure "reentrant" "dont-care" [] [voidB0]
      canonBody0 (Just [AstRep "int"]) Nothing
    deadEndRhs = AstClosure "reentrant" "dont-care" [] [voidB0]
      canonBody0 (Just [AstRep "lifted"]) (Just True)
    freeRhs = AstClosure "reentrant" "dont-care" [binderIdent (local "cap" 9 ["lifted"])] [voidB0]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    directAppBody = AstApp workerIdent0 [AstVar voidPrim]
    primopBody = AstCase (AstOp (PrimOp "readTVar#") [AstVar voidPrim] [AstRep "lifted"] Nothing) wildB0 (MultiAlt 1)
      [AstAlt (DataAlt mkSoloCon) [wwB0] innerLet0]
    twoArgBody = innerCaseApp workerIdent0 [voidPrim, unitHash]
    badTokenBody = innerCaseApp workerIdent0 [binderIdent (local "sat" 8 ["lifted"])]
    liftedBinderBody = AstCase (AstApp workerIdent0 [AstVar voidPrim])
      (local "wild" 4 ["lifted"]) (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [wwB0] innerLet0]
    twoAltBody = AstCase (AstApp workerIdent0 [AstVar voidPrim])
      wildB0 (MultiAlt 1)
      [ AstAlt (DataAlt mkSoloCon) [wwB0] innerLet0
      , AstAlt (DataAlt mkSoloCon) [local "ww" 4 ["int"]] innerLet0
      ]
    otherConBody = AstCase (AstApp workerIdent0 [AstVar voidPrim])
      wildB0 (MultiAlt 1) [AstAlt (DataAlt iHashCon) [wwB0] innerLet0]
    wwLiftedBody = AstCase (AstApp workerIdent0 [AstVar voidPrim])
      wildB0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [local "ww2" 4 ["lifted"]] innerLet0]
    localWorkerBody = innerCaseApp (binderIdent (local "sat" 8 ["lifted"])) [voidPrim]
    foreignWorkerBody = innerCaseApp
      (AstIdent BindingEntity (Just "other-unit") (Just "Worker") "v" "$wbypassRight" Nothing (Just 0))
      [voidPrim]
    noLetBody = AstCase (AstApp workerIdent0 [AstVar voidPrim])
      wildB0 (MultiAlt 1)
      [AstAlt (DataAlt mkSoloCon) [wwB0]
        (AstCon mkSoloCon [AstVar (binderIdent wwB0)] [])]
    recursiveLetBody = AstCase (AstApp workerIdent0 [AstVar voidPrim])
      wildB0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [wwB0] recursiveLet0]
    recursiveLet0 = AstLet True [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent wwB0)] Nothing)]
      (AstCon mkSoloCon [AstVar (binderIdent satB0)] [])
    staleBoxBody = innerCaseApp workerIdent0 [voidPrim] `withInner`
      (AstLet False [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent wildB0)] Nothing)]
        (AstCon mkSoloCon [AstVar (binderIdent satB0)] []))
    wrongTermBody = innerCaseApp workerIdent0 [voidPrim] `withInner`
      (AstLet False [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent wwB0)] Nothing)]
        (AstCon iHashCon [AstVar (binderIdent satB0)] []))
    updatableWorkerRhs = AstClosure "updatable" "dont-care" [] [voidB0]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "0")] []) (Just [AstRep "int"]) Nothing
    twoVoidWorkerRhs = AstClosure "reentrant" "dont-care" [] [voidB0, local "void" 1 []]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "0")] []) (Just [AstRep "int"]) Nothing
    liftedWorkerRhs = AstClosure "reentrant" "dont-care" [] [voidB0]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "0")] []) (Just [AstRep "lifted"]) Nothing
    freeWorkerRhs = AstClosure "reentrant" "dont-care" [binderIdent (local "cap" 9 ["lifted"])] [voidB0]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "0")] []) (Just [AstRep "int"]) Nothing
    withInner outer inner = case outer of
      AstCase scrut bndr altType [AstAlt con binders _] ->
        AstCase scrut bndr altType [AstAlt con binders inner]
      _ -> outer
    innerCaseApp worker args = AstCase (AstApp worker (map AstVar args))
      wildB0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [wwB0] innerLet0]

-- | Rebuild the canonical document around a variant entry closure.
docWithClosure :: AstRhs -> AstDoc
docWithClosure rhs = case canonDoc of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True)) rhs]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs0]
      ] cons tycons externals

lowerRefusalTable :: IO Bool
lowerRefusalTable = and <$> sequence
  [ assert "plain alternative refuses (no resume claim)"
      (isLeft (lowerStmEntrySeqReboxMethods doc0 req0 plainAlt))
  , assert "wrong resume constructor refuses"
      (isLeft (lowerStmEntrySeqReboxMethods doc0 req0 badResumeAlt))
  , assert "wrong resume word count refuses"
      (isLeft (lowerStmEntrySeqReboxMethods doc0 req0 badCountsAlt))
  , assert "void-first formal spell refuses"
      (isLeft (lowerStmEntrySeqReboxMethods doc0 req0 voidArgAlt))
  , assert "int result spell refuses"
      (isLeft (lowerStmEntrySeqReboxMethods doc0 req0 intResultAlt))
  , assert "refs mismatch refuses"
      (isLeft (lowerStmEntrySeqReboxMethods doc0 req0 badRefsAlt))
  , assert "missing worker placement row refuses"
      (lowerStmEntrySeqReboxMethods doc0 noWorkerReq alt0
        == Left "stm entry-seq rebox request has no worker placement row")
  , assert "worker outside the request inventory refuses"
      (lowerStmEntrySeqReboxMethods doc0 noWorkerCoverReq alt0
        == Left "stm entry-seq rebox worker is not covered by the request inventory")
  , assert "colliding worker label refuses"
      (lowerStmEntrySeqReboxMethods doc0 collidingWorkerReq alt0
        == Left "stm entry-seq rebox worker label collides with the resume placement")
  , assert "request module mismatch refuses"
      (lowerStmEntrySeqReboxMethods otherUnitDoc0 req0 alt0
        == Left "stm entry-seq rebox request module differs from its source document")
  , assert "missing I# descriptor refuses"
      (lowerStmEntrySeqReboxMethods doc0 noCtorReq alt0
        == Left "stm entry-seq rebox request lacks the source I# descriptor")
  , assert "unbound box tycon refuses"
      (lowerStmEntrySeqReboxMethods noTyconDoc req0 alt0
        == Left "stm entry-seq rebox box tycon does not uniquely bind the box constructor")
  ]
  where
    (doc0, entryKey0_, _, workerKey0_) = canonDoc
    (req0, alt0) = reboxReq entryKey0_ workerKey0_
    otherUnitDoc0 = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    noTyconDoc = case doc0 of
      AstDoc version unit modul header items cons _ externals ->
        AstDoc version unit modul header items cons [] externals
    plainAlt = RefBodyAlt entryKey0_ 21 Function 1 21 [workerKey0_] [] ["void"] ["lifted"]
    badResumeAlt = RefCaseBodyAlt entryKey0_ 21 Function 1 21 [workerKey0_] [] ["void"] ["lifted"]
      [CaseResume 22 1 0]
    badCountsAlt = RefCaseBodyAlt entryKey0_ 21 Function 1 21 [workerKey0_] [] ["void"] ["lifted"]
      [CaseWordResultResume 22 0 0 0]
    voidArgAlt = RefCaseBodyAlt entryKey0_ 21 Function 1 21 [workerKey0_] [] ["lifted"] ["lifted"]
      [CaseWordResultResume 22 0 0 1]
    intResultAlt = RefCaseBodyAlt entryKey0_ 21 Function 1 21 [workerKey0_] [] ["void"] ["int"]
      [CaseWordResultResume 22 0 0 1]
    badRefsAlt = RefCaseBodyAlt entryKey0_ 21 Function 1 21 [] [] ["void"] ["lifted"]
      [CaseWordResultResume 22 0 0 1]
    noWorkerReq = req0
      { mrBindings = [row | row <- mrBindings req0, mbId row == entryKey0_] }
    noWorkerCoverReq = noWorkerReq
      { mrInventory = [entryKey0_] }
    collidingWorkerReq = req0
      { mrBindings = [entryRow0, collidingWorkerRow] }
    entryRow0 = ModuleBinding entryKey0_ LM.KindFunction (Just 21) (Just 1)
      (Just ["void"]) (Just ["lifted"]) Nothing Nothing [workerKey0_] Nothing
      (Just (BodyInfo "b21.info" ["void"] [] Nothing))
    collidingWorkerRow = ModuleBinding workerKey0_ LM.KindFunction (Just 22) (Just 1)
      (Just ["void"]) (Just ["int"]) Nothing Nothing [] Nothing Nothing
    noCtorReq = req0
      { mrConstructors = [] }

-- | The Main run-continuation rebox tail shares the inner shape (case
-- on an applied worker, sat @I#@ rebox let, @MkSolo#@ terminal) but
-- applies its worker to @[void#, (##)]@, never to the lone void
-- token. The rebox lane must refuse it at the worker-application gate
-- so Main keeps the family.
mainNegative :: IO Bool
mainNegative = and <$> sequence
  [ assert "Main rebox tail refuses (inner application passes no lone void token)"
      (reboxDiagnosis mainDoc mainKey
        == Left "stm entry-seq rebox worker application is not the lone void-token application")
  , assert "Main rebox tail is not the rebox shape"
      (not (reboxShape mainDoc mainKey))
  ]
  where
    mainEntry = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "runBypass1" Nothing (Just 0)
    mainKey = LM.Identity "binding" "test-unit" "Worker" "runBypass1" "v" (Just 0) Nothing
    mainWorker = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wrunBypass" Nothing (Just 0)
    mainWorkerRhs = AstClosure "reentrant" "dont-care" [] [voidB0, local "void" 1 []]
      (AstLit (NumberLiteral "int" "0")) (Just [AstRep "int"]) Nothing
    mainBody = innerCaseApp mainWorker [voidPrim, unitHash]
    mainDoc = case canonDoc of
      (AstDoc version unit modul header _ cons tycons externals, _, _, _) ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder mainEntry [AstRep "lifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [voidB0]
                mainBody (Just [AstRep "lifted"]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder mainWorker [AstRep "lifted"] (Just True)) mainWorkerRhs]
          ] cons tycons externals
    innerCaseApp worker args = AstCase (AstApp worker (map AstVar args))
      wildB0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [wwB0] innerLet0]

admissionsPin :: IO Bool
admissionsPin = assert "rebox lane proposes no new runtime admission"
  (null proposedStmEntrySeqReboxAdmissions)
