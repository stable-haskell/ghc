-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the nested-sat @catchSTM#@ spine
-- (@writeProtected@: two nested non-recursive sat lets, child in
-- action form, handler in handler form).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture: binder representations, @dont-care@\/@current@ cost
-- centres, @MkSolo#@\/@I#@ constructor identities, the @catchSTM#@
-- primop name, the global @void#@ token, and the absent @dead_end@
-- on entries. The positives pin recognition facts, the exact
-- emitted entry ops and private rows and the join re-derivation;
-- the refusal table pins the first deviation of every non-member
-- shape, including the dead-sat, swapped-operand and triple-sat
-- geometries the shared diagnosis admits but this lane refuses.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint)
  , MethodInfo (..)
  )
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (..)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (AlgAlt)
  , AstConstructor (AstConstructor)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , CaseResume (..)
  )
import ModuleStmApp (CatchStmAppShape (..), catchStmAppShape)
import ModuleSchedSat (captureSlotEnv)
import ModuleStmSatNest
import qualified ModuleStmAppLower as AppLower

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveLower
    , slotWidthLayout
    , privateRows
    , joinRoundTrip
    , refusalTable
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmSatNestCheck: FAILED" >> ioError (userError "nested-sat checks failed"))
  putStrLn "ModuleStmSatNestCheck: focused checks passed"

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

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

iConIdent :: AstIdent
iConIdent = AstIdent ConstructorEntity (Just "test-unit") (Just "Worker") "d" "I" Nothing (Just 0)

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

localIdent :: String -> Integer -> AstIdent
localIdent name ord = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)

global :: String -> Integer -> AstIdent
global name ord = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" name Nothing (Just ord)

top :: AstIdent -> AstBinder
top ident = AstBinder ident [AstRep "lifted"] (Just True)

entryIdent :: AstIdent
entryIdent = global "wprotEntry" 0

entryKey :: LM.Identity
entryKey = LM.Identity "binding" "test-unit" "Worker" "wprotEntry" "v" (Just 0) Nothing

childWorkerIdent :: AstIdent
childWorkerIdent = global "childWorker" 1

handlerWorkerIdent :: AstIdent
handlerWorkerIdent = global "handlerWorker" 2

contIdent :: AstIdent
contIdent = global "nestCont" 3

tvIdent :: AstIdent
tvIdent = localIdent "tv" 0

tvBinder :: AstBinder
tvBinder = local "tv" 0 ["unlifted"]

excBinder :: AstBinder
excBinder = local "exc" 0 ["lifted"]

satHIdent :: AstIdent
satHIdent = localIdent "wprotEntry_sat" 0

satCIdent :: AstIdent
satCIdent = localIdent "wprotEntry_sat" 2

wBind :: AstBinder
wBind = local "w" 0 ["int"]

trivialRhs :: AstRhs
trivialRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
  (AstApp contIdent []) (Just [AstRep "lifted"]) Nothing

-- | The handler-form sat body: a case over the exception formal
-- applying the owned handler worker, mirroring the production
-- case-tree shape at synthetic size.
handlerBody :: AstExpr
handlerBody =
  AstCase (AstApp (binderIdent excBinder) []) (local "dsH" 11 ["lifted"]) (AlgAlt iConIdent)
    [AstAlt (DataAlt iConIdent) [wBind]
      (AstApp handlerWorkerIdent [AstVar tvIdent, AstVar (binderIdent wBind)])]

handlerRhs :: AstRhs
handlerRhs = AstClosure "reentrant" "current" [tvIdent] [excBinder, local "void" 1 []]
  handlerBody (Just [AstRep "lifted"]) Nothing

childRhs :: AstRhs
childRhs = AstClosure "reentrant" "current" [tvIdent] [local "void" 2 []]
  (AstApp childWorkerIdent [AstVar tvIdent, AstVar voidPrim])
  (Just [AstRep "lifted"]) Nothing

stdCatchOp :: AstExpr
stdCatchOp = AstOp (PrimOp "catchSTM#")
  [AstVar satCIdent, AstVar satHIdent, AstVar voidPrim] [AstRep "lifted"] Nothing

stdBody :: AstExpr
stdBody = AstLet False [AstBind (top satHIdent) handlerRhs]
  (AstLet False [AstBind (top satCIdent) childRhs] stdCatchOp)

synthDoc :: AstDoc
synthDoc = docWithBody stdBody

-- | Rebuild the synthetic document around a variant entry body,
-- keeping the workers and constructor table identical.
docWithBody :: AstExpr -> AstDoc
docWithBody body = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (top entryIdent)
      (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal] body (Just [AstRep "lifted"]) Nothing)]
  , AstBindGroup False [AstBind (top childWorkerIdent) trivialRhs]
  , AstBindGroup False [AstBind (top handlerWorkerIdent) trivialRhs]
  , AstBindGroup False [AstBind (top contIdent) trivialRhs]
  ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])] [] []

nestAlt :: RefBodyAlt
nestAlt = RefBodyAlt entryKey 41 Function 2 41 [] [] ["unlifted", "void"] ["lifted"]

synthReq :: ModuleRequest
synthReq = ModuleRequest "test-unit" "Worker"
  (replicate 64 'a') (replicate 64 'b') [entryKey] Nothing [] [] [] [] []
  [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 2)
      (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b41.info" ["unlifted", "void"] [] Nothing))
  ] [entryKey] [] [] [nestAlt]

expectedShape :: CatchStmAppShape
expectedShape = CatchStmAppShape entryKey [satHIdent, satCIdent] [tvIdent, tvIdent] satCIdent satHIdent

positiveShape :: IO Bool
positiveShape = and <$> sequence
  [ assert "nested-sat proves the shared catchSTM shape"
      (catchStmAppShape synthDoc entryKey)
  , assert "nested-sat proves the exact sat order, captures, child and handler"
      (satNestDiagnosis synthDoc entryKey == Right expectedShape)
  , assert "nested-sat facts carry the shape"
      (satNestFacts synthDoc entryKey == Just expectedShape)
  , assert "nested-sat covers no operand refs (both Pap values are capture-materialized)"
      (satNestOperandRefs expectedShape == Just [])
  ]

positiveLower :: IO Bool
positiveLower = case lowerCatchStmSatNestMethod synthDoc synthReq nestAlt of
  Left err -> assert ("nested-sat lowering refused: " ++ err) False
  Right method -> and <$> sequence
    [ assert "entry method name and single info row (no double-filed private rows)"
        (fmName method == "b41"
          && fmInfos method == [MethodInfo 41 Function "b41" 2 0 1 0 0 False])
    , assert "entry method bound covers both capture sites"
        (fmMaxLocals method == 11)
    , assert "sole ref env slot packs at 2 with no word stores anywhere"
        (FStoreRef 2 `elem` fmCode method
          && FLoadRef 2 `elem` fmCode method
          && null [() | FStoreWord _ <- fmCode method])
    , assert "entry emits the two proposed effects"
        (all (`isInfixOf` concatMap show (fmCode method))
          ["CatchStmFrame", "enterNullaryAction", "descriptor"])
    , assert "entry materializes the two-arg handler Pap"
        (FLdcInt 2 `elem` fmCode method)
    , assert "entry installs the boolean-push failure branch and returns the status"
        (endsWithReturn (fmCode method)
          && "reserveFailed" `isInfixOf` concatMap show (fmCode method))
    ]

-- | The shared width-correct layout: words stride by two (JVM
-- longs), refs follow after the last word half. Two words plus one
-- ref land on 2/4/6 with five consumed slots, so the second word
-- never overlaps the first ref; a lone word takes slot 2 alone.
slotWidthLayout :: IO Bool
slotWidthLayout = and <$> sequence
  [ assert "two words plus one ref stride without overlap"
      (captureSlotEnv [localIdent "w0" 20, localIdent "w1" 21] [localIdent "r0" 22]
        == ([(localIdent "w0" 20, 2), (localIdent "w1" 21, 4), (localIdent "r0" 22, 6)], 5))
  , assert "a lone word takes slot 2 with two consumed slots"
      (captureSlotEnv [tvIdent] [] == ([(tvIdent, 2)], 2))
  , assert "no words leaves refs packed from slot 2"
      (captureSlotEnv [] [localIdent "r0" 22] == ([(localIdent "r0" 22, 2)], 1))
  ]

privateRows :: IO Bool
privateRows = assert "nested-sat files the child, handler-entry, force and word-result private rows"
  (stmSatNestPrivateMethodInfos synthDoc entryKey 41
    == Right [ MethodInfo 42 Function "wprotEntry_sat" 1 0 1 0 0 False
             , MethodInfo 43 Function "wprotEntry_sat" 2 0 2 0 0 False
             , MethodInfo 44 ReturnPoint "b44" 1 0 1 0 1 False
             , MethodInfo 45 ReturnPoint "b45" 1 1 0 0 0 False
             ])

joinRoundTrip :: IO Bool
joinRoundTrip = case lowerCatchStmSatNestMethod synthDoc synthReq nestAlt of
  Left err -> assert ("nested-sat join prelude refused: " ++ err) False
  Right method -> assert "nested-sat join re-derives the supplied method"
    (checkStmSatNestJoin synthDoc synthReq nestAlt method == Right ())

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "single sat is not the nested family"
      (satNestDiagnosis singleDoc entryKey
        == Left "stm catchSTM# nested sat family does not bind exactly two sats")
  , assert "single sat lowers outside the nested lane"
      (isLeft (lowerCatchStmSatNestMethod singleDoc synthReq nestAlt))
  , assert "triple sat is not the nested family"
      (satNestDiagnosis tripleDoc entryKey
        == Left "stm catchSTM# nested sat family does not bind exactly two sats")
  , assert "swapped child and handler refuses (handler form is not a sat action)"
      (satNestDiagnosis (docWithBody swappedBody) entryKey
        == Left "stm catchSTM# child is not a sat action")
  , assert "owned-global handler leaves a dead sat outside the operands"
      (satNestDiagnosis (docWithBody globalHandlerBody) entryKey
        == Left "stm catchSTM# nested sat family leaves a sat outside the primop operands")
  , assert "nested recursive group refuses"
      (satNestDiagnosis (docWithBody recursiveBody) entryKey
        == Left "stm catchSTM# nested sat group is recursive")
  , assert "nested let-no-escape body refuses"
      (satNestDiagnosis (docWithBody noEscapeBody) entryKey
        == Left "stm catchSTM# body is not an enclosing sat let")
  , assert "two-void handler sat refuses (exception formal must be lifted)"
      (satNestDiagnosis (docWithBody twoVoidHandlerBody) entryKey
        == Left "stm catchSTM# handler sat does not take the exception formal plus one erased void formal")
  , assert "worker-free handler body refuses"
      (satNestDiagnosis (docWithBody workerFreeBody) entryKey
        == Left "stm catchSTM# sat does not reference an owned worker")
  , assert "escaping capture refuses"
      (satNestDiagnosis (docWithBody escapeBody) entryKey
        == Left "stm catchSTM# sat captures an out-of-scope variable")
  , assert "non-void token refuses"
      (satNestDiagnosis (docWithBody nonVoidBody) entryKey
        == Left "stm catchSTM# void token is not the erased void#")
  , assert "wrong nested primop refuses"
      (satNestDiagnosis (docWithBody wrongPrimBody) entryKey
        == Left "stm catchSTM# body names a different primop: catch#")
  , assert "wrong nested arity refuses"
      (satNestDiagnosis (docWithBody wrongArityBody) entryKey
        == Left "stm catchSTM# application does not take exactly three operands")
  , assert "case alternative refuses (no plain application tail)"
      (isLeft (lowerCatchStmSatNestMethod synthDoc synthReq caseAlt))
  , assert "misspelled alternative refuses"
      (isLeft (lowerCatchStmSatNestMethod synthDoc synthReq badSpellsAlt))
  , assert "missing hashes refuse"
      (isLeft (lowerCatchStmSatNestMethod synthDoc synthReq
        { mrDocHash = "", mrSrcHash = "" } nestAlt))
  ]
  where
    singleDoc =
      docWithBody (AstLet False [AstBind (top satCIdent) childRhs] singleOp)
      where
        singleOp = AstOp (PrimOp "catchSTM#")
          [AstVar satCIdent, AstVar handlerWorkerIdent, AstVar voidPrim] [AstRep "lifted"] Nothing
    tripleDoc = docWithBody
      (AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet False [AstBind midBind midRhs]
          (AstLet False [AstBind (top satCIdent) childRhs] stdCatchOp)))
      where
        midBind = top (localIdent "wprotEntry_sat" 1)
        midRhs = AstClosure "reentrant" "current" [tvIdent] [local "void" 3 []]
          (AstApp childWorkerIdent [AstVar tvIdent, AstVar voidPrim])
          (Just [AstRep "lifted"]) Nothing
    swappedBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet False [AstBind (top satCIdent) childRhs] swappedOp)
      where
        swappedOp = AstOp (PrimOp "catchSTM#")
          [AstVar satHIdent, AstVar satCIdent, AstVar voidPrim] [AstRep "lifted"] Nothing
    globalHandlerBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet False [AstBind (top satCIdent) childRhs] globalOp)
      where
        globalOp = AstOp (PrimOp "catchSTM#")
          [AstVar satCIdent, AstVar handlerWorkerIdent, AstVar voidPrim] [AstRep "lifted"] Nothing
    recursiveBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet True [AstBind (top satCIdent) childRhs] stdCatchOp)
    noEscapeBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLetNoEscape False [AstBind (top satCIdent) childRhs] stdCatchOp)
    twoVoidHandlerBody =
      AstLet False [AstBind (top satHIdent) twoVoidRhs]
        (AstLet False [AstBind (top satCIdent) childRhs] stdCatchOp)
      where
        twoVoidRhs = AstClosure "reentrant" "current" [tvIdent] [local "void" 1 [], local "void" 4 []]
          (AstApp handlerWorkerIdent [AstVar tvIdent, AstVar voidPrim])
          (Just [AstRep "lifted"]) Nothing
    workerFreeBody =
      AstLet False [AstBind (top satHIdent) workerFreeRhs]
        (AstLet False [AstBind (top satCIdent) childRhs] stdCatchOp)
      where
        workerFreeRhs = AstClosure "reentrant" "current" [tvIdent] [excBinder, local "void" 1 []]
          (AstApp (binderIdent excBinder) []) (Just [AstRep "lifted"]) Nothing
    escapeBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet False [AstBind (top satCIdent) escapeRhs] stdCatchOp)
      where
        escapeRhs = AstClosure "reentrant" "current" [localIdent "stranger" 9] [local "void" 2 []]
          (AstApp childWorkerIdent [AstVar tvIdent, AstVar voidPrim])
          (Just [AstRep "lifted"]) Nothing
    nonVoidBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet False [AstBind (top satCIdent) childRhs] nonVoidOp)
      where
        nonVoidTok = localIdent "void" 5
        nonVoidOp = AstOp (PrimOp "catchSTM#")
          [AstVar satCIdent, AstVar satHIdent, AstVar nonVoidTok] [AstRep "lifted"] Nothing
    wrongPrimBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet False [AstBind (top satCIdent) childRhs] wrongPrimOp)
      where
        wrongPrimOp = AstOp (PrimOp "catch#")
          [AstVar satCIdent, AstVar satHIdent, AstVar voidPrim] [AstRep "lifted"] Nothing
    wrongArityBody =
      AstLet False [AstBind (top satHIdent) handlerRhs]
        (AstLet False [AstBind (top satCIdent) childRhs] wrongArityOp)
      where
        wrongArityOp = AstOp (PrimOp "catchSTM#")
          [AstVar satCIdent, AstVar voidPrim] [AstRep "lifted"] Nothing
    caseAlt = RefCaseBodyAlt entryKey 41 Function 2 41 [] [] ["unlifted", "void"] ["lifted"]
      [CaseResume 42 1 0]
    badSpellsAlt = RefBodyAlt entryKey 41 Function 2 41 [] [] ["void", "void"] ["lifted"]

admissionsPin :: IO Bool
admissionsPin = assert "nested-sat admissions are the sibling proposed triples"
  (all (`elem` AppLower.proposedStmAppAdmissions) proposedStmSatNestAdmissions)
