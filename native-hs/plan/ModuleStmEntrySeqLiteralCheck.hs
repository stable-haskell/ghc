-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the literal-worker lane (@$wbypassRight@:
-- nullary @MkSolo#@ wrap of an int literal, int result).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@ worker\/wrapper split): binder representations,
-- @dont-care@ cost centres, the void formal, and the absent
-- @dead_end@ on the entry. The positives pin recognition facts, the
-- exact emitted op list and the join re-derivation; the refusal table
-- pins the first deviation of every non-member shape.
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
  , AstRep (AstRep)
  , AstRhs (..)
  , Entity (BindingEntity, ConstructorEntity)
  , binderIdent
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmEntrySeqLiteral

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
  unless ok (hPutStrLn stderr "ModuleStmEntrySeqLiteralCheck: FAILED" >> ioError (userError "int-literal checks failed"))
  putStrLn "ModuleStmEntrySeqLiteralCheck: focused checks passed"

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

voidFormal :: AstBinder
voidFormal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)) [] Nothing

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

iCon :: AstIdent
iCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

-- | The production worker binding: a lifted reentrant closure of one
-- erased void formal whose body is the @MkSolo#@ wrap of the int
-- literal @11@, with int result.
workerDoc :: (AstDoc, LM.Identity)
workerDoc = (doc, entryKey)
  where
    entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wbypassRight" Nothing (Just 0)
    entryKey = LM.Identity "binding" "test-unit" "Worker" "$wbypassRight" "v" (Just 0) Nothing
    body = AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []
    doc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder entryIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [voidFormal] body (Just [AstRep "int"]) Nothing)]
      ] [] [] []

-- | Rebuild the worker document around a variant entry closure.
docWithClosure :: AstRhs -> AstDoc
docWithClosure rhs = case workerDoc of
  (AstDoc version unit modul header _ cons tycons externals, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True)) rhs]
      ] cons tycons externals
  where
    entryIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wbypassRight" Nothing (Just 0)

-- | Rebuild the worker document around a variant body.
docWithBody :: AstExpr -> AstDoc
docWithBody body = docWithClosure
  (AstClosure "reentrant" "dont-care" [] [voidFormal] body (Just [AstRep "int"]) Nothing)

workerReq :: LM.Identity -> (ModuleRequest, RefBodyAlt)
workerReq entryKey = (req, alt)
  where
    alt = RefBodyAlt entryKey 41 Function 1 41 [] [] ["void"] ["int"]
    req = ModuleRequest "test-unit" "Worker"
      (replicate 64 'a') (replicate 64 'b') [entryKey] Nothing [] [] [] [] []
      [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 1)
          (Just ["void"]) (Just ["int"]) Nothing Nothing [] Nothing
          (Just (BodyInfo "b41.info" ["void"] [] Nothing))
      ] [entryKey] [] [] [alt]

positiveShape :: IO Bool
positiveShape = do
  let (doc, entryKey) = workerDoc
      expected = LiteralShape entryKey 11
  and <$> sequence
    [ assert "literal worker proves the constant shape"
        (literalDiagnosis doc entryKey == Right expected)
    , assert "literal worker facts carry the shape"
        (literalFacts doc entryKey == Just expected)
    , assert "literal worker shape selects"
        (literalShape doc entryKey)
    ]

positiveLower :: IO Bool
positiveLower =
  let (doc, entryKey) = workerDoc
      (req, alt) = workerReq entryKey
  in case lowerStmEntrySeqLiteralMethods doc req alt of
    Left err -> assert ("literal lowering refused: " ++ err) False
    Right [entry] -> and <$> sequence
      [ assert "entry method name and single info row"
          (fmName entry == "b41" && fmInfos entry == take 1 (literalMethodInfos 41))
      , assert "entry method needs only the fiber local"
          (fmMaxLocals entry == 2)
      , assert "entry stages the literal word into the fiber bank"
          (all (`isInfixOf` concatMap show (fmCode entry))
            ["FLoadRef", "FGetField", "FLdcInt 0", "FLdcLong 11", "FArrayStoreLong"])
      , assert "entry returns the dispatcher enter status"
          (endsWithReturn (fmCode entry)
            && FLdcInt 2 `elem` fmCode entry)
      , assert "entry carries no frame, reserve or allocation"
          (not (any (`isInfixOf` concatMap show (fmCode entry))
            ["reserve", "pushInfo", "Apply", "Pap", "AtomicallyFrame", "CheckCast"]))
      ]
    Right _ -> assert "literal lowers exactly one method" False

joinRoundTrip :: IO Bool
joinRoundTrip =
  let (doc, entryKey) = workerDoc
      (req, alt) = workerReq entryKey
  in case lowerStmEntrySeqLiteralMethods doc req alt of
    Left err -> assert ("literal join prelude refused: " ++ err) False
    Right methods -> assert "literal join re-derives the supplied method"
      (checkStmEntrySeqLiteralJoin doc req alt methods == Right ())

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "outside-module identity refuses"
      (literalDiagnosis otherUnitDoc entryKey0
        == Left "stm entry-seq literal entry identity is outside the source module inventory")
  , assert "recursive group refuses"
      (literalDiagnosis (docWithRecursive True) entryKey0
        == Left "stm entry-seq literal source entry belongs to a recursive binding group")
  , assert "constructor right-hand side refuses (not a closure)"
      (literalDiagnosis (docWithClosure conRhs) entryKey0
        == Left "stm entry-seq literal entry is not a closure")
  , assert "updatable closure refuses"
      (literalDiagnosis (docWithClosure updatableRhs) entryKey0
        == Left "stm entry-seq literal entry is not a reentrant closure")
  , assert "unlifted binder refuses"
      (literalDiagnosis unliftedBinderDoc entryKey0
        == Left "stm entry-seq literal entry binder is not lifted")
  , assert "two-formal entry refuses"
      (literalDiagnosis (docWithClosure twoFormalRhs) entryKey0
        == Left "stm entry-seq literal entry does not take exactly one erased void formal")
  , assert "int formal refuses (void only)"
      (literalDiagnosis (docWithClosure intFormalRhs) entryKey0
        == Left "stm entry-seq literal entry does not take exactly one erased void formal")
  , assert "lifted result refuses"
      (literalDiagnosis (docWithClosure liftedResultRhs) entryKey0
        == Left "stm entry-seq literal entry result is not the int word lane")
  , assert "dead-end marker refuses"
      (literalDiagnosis (docWithClosure deadEndRhs) entryKey0
        == Left "stm entry-seq literal entry carries a dead-end marker")
  , assert "free variable refuses"
      (literalDiagnosis (docWithClosure freeRhs) entryKey0
        == Left "stm entry-seq literal entry closes over a free variable")
  , assert "other constructor refuses"
      (literalDiagnosis (docWithBody otherConBody) entryKey0
        == Left "stm entry-seq literal body is not the MkSolo# word wrap")
  , assert "variable wrap refuses (not a literal)"
      (literalDiagnosis (docWithBody varBody) entryKey0
        == Left "stm entry-seq literal body wraps a variable, not a literal")
  , assert "multi-argument constructor refuses"
      (literalDiagnosis (docWithBody multiArgBody) entryKey0
        == Left "stm entry-seq literal body is not the single literal application")
  , assert "application body refuses"
      (literalDiagnosis (docWithBody appBody) entryKey0
        == Left "stm entry-seq literal body is not the direct constructor application")
  , assert "non-int literal refuses"
      (literalDiagnosis (docWithBody wordLitBody) entryKey0
        == Left "stm entry-seq literal literal is not an int word value")
  , assert "out-of-range literal refuses"
      (literalDiagnosis (docWithBody hugeLitBody) entryKey0
        == Left "stm entry-seq literal literal is not an int word value")
  ]
  where
    (_, entryKey0) = workerDoc
    otherUnitDoc = case workerDoc of
      (AstDoc version _ modul header items cons tycons externals, _) ->
        AstDoc version "other-unit" modul header items cons tycons externals
    docWithRecursive rec = case workerDoc of
      (AstDoc version unit modul header _ cons tycons externals, _) ->
        AstDoc version unit modul header
          [ AstBindGroup rec [AstBind (AstBinder entryIdentT [AstRep "lifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [voidFormal]
                (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) Nothing)]
          ] cons tycons externals
    entryIdentT = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wbypassRight" Nothing (Just 0)
    conRhs = AstConRhs "dont-care" mkSoloCon [] Nothing
    updatableRhs = AstClosure "updatable" "dont-care" [] [voidFormal]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) Nothing
    unliftedBinderDoc = case workerDoc of
      (AstDoc version unit modul header _ cons tycons externals, _) ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder entryIdentT [AstRep "unlifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [voidFormal]
                (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) Nothing)]
          ] cons tycons externals
    twoFormalRhs = AstClosure "reentrant" "dont-care" [] [voidFormal, voidFormal]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) Nothing
    intFormalRhs = AstClosure "reentrant" "dont-care" []
      [AstBinder (AstIdent BindingEntity Nothing Nothing "v" "ww" Nothing (Just 0)) [AstRep "int"] Nothing, voidFormal]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) Nothing
    liftedResultRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "lifted"]) Nothing
    deadEndRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) (Just True)
    freeRhs = AstClosure "reentrant" "dont-care" [binderIdent voidFormal] [voidFormal]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []) (Just [AstRep "int"]) Nothing
    otherConBody = AstCon iCon [AstLitArg (NumberLiteral "int" "11")] []
    varBody = AstCon mkSoloCon [AstVar voidPrim] []
    multiArgBody = AstCon mkSoloCon
      [AstLitArg (NumberLiteral "int" "11"), AstLitArg (NumberLiteral "int" "12")] []
    appBody = AstApp entryIdentT [AstVar voidPrim]
    wordLitBody = AstCon mkSoloCon [AstLitArg (NumberLiteral "word" "11")] []
    hugeLitBody = AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "99999999999999999999")] []

lowerRefusalTable :: IO Bool
lowerRefusalTable = and <$> sequence
  [ assert "case alternative refuses (no resume claim here)"
      (isLeft (lowerStmEntrySeqLiteralMethods doc0 req0 caseAlt))
  , assert "int formal spell refuses"
      (isLeft (lowerStmEntrySeqLiteralMethods doc0 req0 intSpellAlt))
  , assert "lifted result spell refuses"
      (isLeft (lowerStmEntrySeqLiteralMethods doc0 req0 liftedResultAlt))
  , assert "request module mismatch refuses"
      (lowerStmEntrySeqLiteralMethods otherUnitDoc0 req0 alt0
        == Left "stm entry-seq literal request module differs from its source document")
  , assert "missing placement row refuses"
      (lowerStmEntrySeqLiteralMethods doc0 noRowReq alt0
        == Left "stm entry-seq literal request has no binding placement row")
  ]
  where
    (doc0, entryKey0) = workerDoc
    (req0, alt0) = workerReq entryKey0
    otherUnitDoc0 = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    caseAlt = RefCaseBodyAlt entryKey0 41 Function 1 41 [] [] ["void"] ["int"] []
    intSpellAlt = RefBodyAlt entryKey0 41 Function 1 41 [] [] ["int"] ["int"]
    liftedResultAlt = RefBodyAlt entryKey0 41 Function 1 41 [] [] ["void"] ["lifted"]
    noRowReq = req0
      { mrBindings = [] }

admissionsPin :: IO Bool
admissionsPin = assert "literal lane proposes no new runtime admission"
  (null proposedStmEntrySeqLiteralAdmissions)
