-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the STM primop-APPLICATION lowering: the direct
-- @catchRetry#@ application entry (capture witness @bypassProtected@)
-- minted as its exact one-method push-then-enter tail, the
-- fail-closed owed lanes (@catchSTM#@ sat family, @atomically#@,
-- @newTVar#@, @readTVarIO#@), the proposed RTS admissions and the
-- join re-derivation.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@ capture
-- (@-O1@): binder representations, @dont-care@ cost centres,
-- @MkSolo#@ constructor identities, @catchRetry#@\/@catchSTM#@\/
-- @atomically#@\/@newTVar#@\/@readTVarIO#@ primop names, the global
-- @void#@ token, and the absent @dead_end@ on application entries.
-- Operand and sat sub-bodies that the front end never inspects are
-- minimal synthetic closures; every SPINE field the classification or
-- lowering reads (closure headers, formal lists, primop operands,
-- result representations, cost centres, dead-end markers) mirrors the
-- capture field-for-field. The positives pin recognition facts, the
-- exact emitted op list, the closed lane infos and the join
-- re-derivation; the refusal tables pin the first deviation of every
-- non-member shape.
--
-- Main-document coverage: @Main.jstg.json@ exists under the expected
-- name and carries no primop sites (only cross-module @App@ wrappers
-- of the helper @$wentry*@ workers), so there is no Main-side
-- application fixture to pin; the helper-side @bypassProtected@
-- fixture below is the positive lane.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo, miFormalArity)
  )
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (AstApp, AstCase, AstLet, AstOp)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt)
  , Entity (BindingEntity, ConstructorEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmApp
  ( CatchRetryAppShape (..)
  , CatchStmAppShape (..)
  , atomicallyAppDiagnosis
  , catchRetryAppDiagnosis
  , catchRetryAppFacts
  , catchRetryAppShape
  , catchStmAppDiagnosis
  , newTVarAppDiagnosis
  , readTVarIOAppDiagnosis
  )
import ModuleStmAppLower

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveCatchRetry
    , refusalsCatchRetry
    , refusalsCatchRetryRequest
    , failClosedCatchStm
    , failClosedSkeletons
    , admissionsPin
    , joins
    ]
  unless ok (hPutStrLn stderr "ModuleStmAppLowerCheck: FAILED" >> ioError (userError "stm-app-lower checks failed"))
  putStrLn "ModuleStmAppLowerCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

-- | Reference-bank reads in generated code: @FGetField Fiber r@ loads.
-- An application-push tail materializes operands through the @infos@
-- window, never the bank, so the count must be zero.
countReads :: [FinishedOp] -> Int
countReads code = length [() | FGetField "ghcjvm.rts.Fiber" "r" _ <- code]

-- | Owned @infos@ loads: exactly the @Pap.ofFunction@ windows (three
-- for the catchRetry tail: left, right, then left again for entry).
countInfosLoads :: [FinishedOp] -> Int
countInfosLoads code = length [() | FGetField _ "infos" _ <- code]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

lifted :: AstRep
lifted = AstRep "lifted"

unlifted :: AstRep
unlifted = AstRep "unlifted"

intRep :: AstRep
intRep = AstRep "int"

-- ---------------------------------------------------------- fixture names

entryIdent :: AstIdent
entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bypassProtected" Nothing (Just 0)

entryKey :: LM.Identity
entryKey = LM.Identity "binding" "test-unit" "Worker" "bypassProtected" "v" (Just 0) Nothing

leftIdent :: AstIdent
leftIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bypassLeft" Nothing (Just 0)

leftKey :: LM.Identity
leftKey = LM.Identity "binding" "test-unit" "Worker" "bypassLeft" "v" (Just 0) Nothing

rightIdent :: AstIdent
rightIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bypassRight" Nothing (Just 0)

rightKey :: LM.Identity
rightKey = LM.Identity "binding" "test-unit" "Worker" "bypassRight" "v" (Just 0) Nothing

retryIdent :: AstIdent
retryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "retryBody" Nothing (Just 0)

bombIdent :: AstIdent
bombIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bomb" Nothing (Just 0)

voidIdent :: AstIdent
voidIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

etaIdent :: AstIdent
etaIdent = AstIdent BindingEntity Nothing Nothing "v" "eta" Nothing (Just 0)

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

otherIdent :: AstIdent
otherIdent = AstIdent BindingEntity Nothing Nothing "v" "other" Nothing (Just 11)

ghostIdent :: AstIdent
ghostIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "ghost" Nothing (Just 0)

otherKey :: LM.Identity
otherKey = LM.Identity "binding" "test-unit" "Worker" "other" "v" (Just 0) Nothing

-- ---------------------------------------------------------------- fixtures

-- | The @catchRetry#@ application spine, mirroring @bypassProtected@:
-- one erased @VOID@ formal, direct saturated application to two owned
-- globals plus the erased @void#@ token, lifted result, no dead-end
-- marker.
appBody :: AstExpr
appBody = AstOp (PrimOp "catchRetry#") [AstVar leftIdent, AstVar rightIdent, AstVar voidPrim] [lifted] Nothing

appRhs :: AstRhs
appRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder voidIdent [] Nothing]
  appBody (Just [lifted]) Nothing

-- | The left operand, mirroring @bypassLeft@: a direct @catchSTM#@
-- application of two owned globals. The front end refuses it (the
-- sat lane demands a sat let); it is present only so the entry has
-- owned operands, exactly as in the capture.
leftBody :: AstExpr
leftBody = AstOp (PrimOp "catchSTM#") [AstVar retryIdent, AstVar bombIdent, AstVar voidPrim] [lifted] Nothing

leftRhs :: AstRhs
leftRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder voidIdent [] Nothing]
  leftBody (Just [lifted]) Nothing

-- | The right operand header mirrors @bypassRight@ (lifted formal
-- plus @VOID@, lifted result, no dead-end marker); its case body is
-- a minimal synthetic wrapper application, which neither front end
-- nor lowering inspects.
rightRhs :: AstRhs
rightRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder etaIdent [lifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstApp leftIdent []) (Just [lifted]) Nothing

-- | Minimal synthetic operand workers: closed nullary-after-void
-- lifted closures. Bodies are uninspected; headers are plausible.
retryRhs :: AstRhs
retryRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstOp (PrimOp "retry#") [AstVar voidPrim] [lifted] Nothing)
  (Just [lifted]) (Just True)

bombRhs :: AstRhs
bombRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder etaIdent [lifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstOp (PrimOp "raise#") [AstVar etaIdent] [lifted] Nothing)
  (Just [lifted]) (Just True)

doc :: AstDoc
doc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True)) appRhs]
  , AstBindGroup False [AstBind (AstBinder leftIdent [lifted] (Just True)) leftRhs]
  , AstBindGroup False [AstBind (AstBinder rightIdent [lifted] (Just True)) rightRhs]
  , AstBindGroup False [AstBind (AstBinder retryIdent [lifted] (Just True)) retryRhs]
  , AstBindGroup False [AstBind (AstBinder bombIdent [lifted] (Just True)) bombRhs]
  ] [] [] []

appAlt :: RefBodyAlt
appAlt = RefBodyAlt entryKey 11 Function 1 11 [leftKey, rightKey] [] ["void"] ["lifted"]

entryBinding :: ModuleBinding
entryBinding = ModuleBinding entryKey LM.KindFunction (Just 11) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [leftKey, rightKey] Nothing
  (Just (BodyInfo "b11.info" ["void"] [] Nothing))

leftBinding :: ModuleBinding
leftBinding = ModuleBinding leftKey LM.KindFunction (Just 12) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing

rightBinding :: ModuleBinding
rightBinding = ModuleBinding rightKey LM.KindFunction (Just 13) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing

request :: ModuleRequest
request = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [entryKey, leftKey, rightKey] Nothing
  [] [] [] [] []
  [entryBinding, leftBinding, rightBinding]
  [entryKey, leftKey, rightKey] [] []
  [appAlt]

owner :: String
owner = "hs/test-unit/Worker"

expectedCode :: [FinishedOp]
expectedCode =
  [ FLabel "b11"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 12
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 13
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
  , FIfNe "b11ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b11ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 12
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
  , FIReturn
  ]

expected :: FinishedMethod
expected = FinishedMethod entryKey owner "b11" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 2 [MethodInfo 11 Function "b11" 1 0 0 0 0 False] expectedCode

positiveCatchRetry :: IO Bool
positiveCatchRetry = do
  shapeOk <- assert "catchRetry source shape selects the entry" (catchRetryAppShape doc entryKey)
  factsOk <- case catchRetryAppFacts doc entryKey of
    Just shape -> assert "catchRetry facts carry entry and both operand identities"
      (shape == CatchRetryAppShape entryKey leftIdent rightIdent)
    Nothing -> assert "catchRetry facts recognize the entry" False
  refsOk <- case catchRetryAppFacts doc entryKey of
    Just shape -> assert "catchRetry operand refs resolve in spine order"
      (catchRetryAppOperandRefs shape == Just [leftKey, rightKey])
    Nothing -> assert "catchRetry operand refs resolve" False
  crossOk <- and <$> sequence
    [ assert "catchRetry shape does not claim an unknown identity"
        (not (catchRetryAppShape doc otherKey))
    , assert "catchStm diagnosis refuses the catchRetry body"
        (isLeft (catchStmAppDiagnosis doc entryKey))
    , assert "atomically diagnosis refuses the catchRetry body"
        (isLeft (atomicallyAppDiagnosis doc entryKey))
    , assert "newTVar diagnosis refuses the catchRetry body"
        (isLeft (newTVarAppDiagnosis doc entryKey))
    , assert "readTVarIO diagnosis refuses the catchRetry body"
        (isLeft (readTVarIOAppDiagnosis doc entryKey))
    ]
  case lowerCatchRetryAppMethod doc request appAlt of
    Left err -> assert ("catchRetry lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "catchRetry emits the exact expected method field-for-field" (method == expected)
      , assert "catchRetry owner follows the source module" (fmOwner method == owner)
      , assert "catchRetry entry info is a 1-formal over the erased void" (fmInfos method == [MethodInfo 11 Function "b11" 1 0 0 0 0 False])
      , assert "catchRetry declared arity counts the erased void formal" (map miFormalArity (fmInfos method) == [1])
      , assert "catchRetry reads no reference bank slots" (countReads (fmCode method) == 0)
      , assert "catchRetry materializes exactly three Pap windows" (countInfosLoads (fmCode method) == 3)
      , assert "catchRetry installs the CatchRetryFrame push triple"
          (FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z" `elem` fmCode method)
      , assert "catchRetry enters through Stm.enterNullaryAction"
          (FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" `elem` fmCode method)
      , assert "catchRetry failure branch returns reserveFailed untouched"
          (drop (length (fmCode method) - 14) (fmCode method)
            == [ FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
               , FIfNe "b11ok", FLoadRef 1
               , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn, FLabel "b11ok"
               , FLoadRef 1
               , FLoadRef 0
               , FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 12, FArrayLoad
               , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
               , FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
               , FIReturn ])
      , assert "catchRetry writes no Fiber.next dispatch cell"
          (not (any isNextPut (fmCode method)))
      , assert "catchRetry loads no body Info outside Pap windows"
          (all isPapInfos (filter isInfosLoad (fmCode method)))
      , assert "catchRetry join re-derives the minted method"
          (checkStmAppJoin doc request appAlt method == Right ())
      , assert "catchRetry join refuses a tampered method"
          (isLeft (checkStmAppJoin doc request appAlt (method { fmCode = take (length (fmCode method) - 1) (fmCode method) ++ [FLdcInt 1, FIReturn] })))
      , pure shapeOk
      , pure factsOk
      , pure refsOk
      , pure crossOk
      ]
  where
    isNextPut (FPutField "ghcjvm.rts.Fiber" "next" _) = True
    isNextPut _ = False
    isInfosLoad (FGetField _ "infos" _) = True
    isInfosLoad _ = False
    isPapInfos (FGetField owner_ "infos" desc) = owner_ == owner && desc == "[Lghcjvm/rts/Info;"
    isPapInfos _ = False

-- ------------------------------------------------------- refusal helpers

onTopRhs :: (AstRhs -> AstRhs) -> String -> AstDoc -> AstDoc
onTopRhs f name d = d { astItems = map replace (astItems d) }
  where
    replace (AstBindGroup rec [AstBind binder rhs])
      | identName (binderIdent binder) == name = AstBindGroup rec [AstBind binder (f rhs)]
    replace item = item

onTopBinder :: (AstBinder -> AstBinder) -> String -> AstDoc -> AstDoc
onTopBinder f name d = d { astItems = map replace (astItems d) }
  where
    replace (AstBindGroup rec [AstBind binder rhs])
      | identName (binderIdent binder) == name = AstBindGroup rec [AstBind (f binder) rhs]
    replace item = item

setRecTop :: String -> Bool -> AstDoc -> AstDoc
setRecTop name rec d = d { astItems = map replace (astItems d) }
  where
    replace (AstBindGroup _ [b@(AstBind binder _)])
      | identName (binderIdent binder) == name = AstBindGroup rec [b]
    replace item = item

dropTop :: String -> AstDoc -> AstDoc
dropTop name d = d { astItems = filter keep (astItems d) }
  where
    keep (AstBindGroup _ [AstBind binder _]) = identName (binderIdent binder) /= name
    keep _ = True

dupTop :: String -> AstDoc -> AstDoc
dupTop name d = d { astItems = astItems d ++ filter match (astItems d) }
  where
    match (AstBindGroup _ [AstBind binder _]) = identName (binderIdent binder) == name
    match _ = False

setUpdate :: AstRhs -> AstRhs -> AstRhs
setUpdate val (AstClosure _ ccs free args body typeReps deadEnd) =
  AstClosure val ccs free args body typeReps deadEnd
setUpdate _ rhs = rhs

setArgs :: [AstBinder] -> AstRhs -> AstRhs
setArgs val (AstClosure update ccs free _ body typeReps deadEnd) =
  AstClosure update ccs free val body typeReps deadEnd
setArgs _ rhs = rhs

setTypeReps :: Maybe [AstRep] -> AstRhs -> AstRhs
setTypeReps val (AstClosure update ccs free args body _ deadEnd) =
  AstClosure update ccs free args body val deadEnd
setTypeReps _ rhs = rhs

setBody :: AstExpr -> AstRhs -> AstRhs
setBody val (AstClosure update ccs free args _ typeReps deadEnd) =
  AstClosure update ccs free args val typeReps deadEnd
setBody _ rhs = rhs

setBinderReps :: [AstRep] -> AstBinder -> AstBinder
setBinderReps reps b@AstBinder{} = b { binderReps = reps }

onEntryRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onEntryRhs f = onTopRhs f "bypassProtected"

voidBinder :: AstBinder
voidBinder = AstBinder voidIdent [] Nothing

liftedBinder :: AstBinder
liftedBinder = AstBinder otherIdent [lifted] Nothing

mkOpBody :: [AstArg] -> [AstRep] -> AstExpr
mkOpBody args reps = AstOp (PrimOp "catchRetry#") args reps Nothing

refusalsCatchRetry :: IO Bool
refusalsCatchRetry = and <$> sequence
  [ assert "wrong full entry identity refuses"
      (not (catchRetryAppShape doc otherKey))
  , assert "wrong entry ordinal refuses"
      (not (catchRetryAppShape doc (LM.Identity "binding" "test-unit" "Worker" "bypassProtected" "v" (Just 8) Nothing)))
  , assert "missing entry refuses"
      (catchRetryAppDiagnosis (dropTop "bypassProtected" doc) entryKey
        == Left "stm catchRetry# entry is missing from the source document")
  , assert "recursive group refuses"
      (catchRetryAppDiagnosis (setRecTop "bypassProtected" True doc) entryKey
        == Left "stm catchRetry# source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (catchRetryAppDiagnosis (dupTop "bypassProtected" doc) entryKey))
  , assert "non-reentrant closure refuses"
      (not (catchRetryAppShape (onEntryRhs (setUpdate "updatable") doc) entryKey))
  , assert "zero formals refuse"
      (not (catchRetryAppShape (onEntryRhs (setArgs []) doc) entryKey))
  , assert "two formals refuse"
      (not (catchRetryAppShape (onEntryRhs (setArgs [voidBinder, voidBinder]) doc) entryKey))
  , assert "non-erased formal refuses"
      (not (catchRetryAppShape (onEntryRhs (setArgs [liftedBinder]) doc) entryKey))
  , assert "non-lifted entry binder refuses"
      (not (catchRetryAppShape (onTopBinder (setBinderReps []) "bypassProtected" doc) entryKey))
  , assert "different primop refuses"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (AstOp (PrimOp "catchSTM#") [AstVar leftIdent, AstVar rightIdent, AstVar voidPrim] [lifted] Nothing)) doc) entryKey
        == Left "stm catchRetry# body names a different primop: catchSTM#")
  , assert "application body refuses"
      (not (catchRetryAppShape (onEntryRhs (setBody (AstApp leftIdent [])) doc) entryKey))
  , assert "case body refuses"
      (not (catchRetryAppShape (onEntryRhs (setBody (AstCase appBody (AstBinder voidIdent [] Nothing) (MultiAlt 0) [])) doc) entryKey))
  , assert "let body refuses"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (AstLet False [] appBody)) doc) entryKey
        == Left "stm catchRetry# application is not a direct saturated application")
  , assert "two operands refuse"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (mkOpBody [AstVar leftIdent, AstVar voidPrim] [lifted])) doc) entryKey
        == Left "stm catchRetry# application does not take exactly three operands")
  , assert "four operands refuse"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (mkOpBody [AstVar leftIdent, AstVar rightIdent, AstVar voidPrim, AstVar voidPrim] [lifted])) doc) entryKey
        == Left "stm catchRetry# application does not take exactly three operands")
  , assert "local left operand refuses"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (mkOpBody [AstVar voidIdent, AstVar rightIdent, AstVar voidPrim] [lifted])) doc) entryKey
        == Left "stm catchRetry# operand is not an owned global")
  , assert "unowned global operand refuses"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (mkOpBody [AstVar ghostIdent, AstVar rightIdent, AstVar voidPrim] [lifted])) doc) entryKey
        == Left "stm catchRetry# operand is not an owned global")
  , assert "local void token refuses"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (mkOpBody [AstVar leftIdent, AstVar rightIdent, AstVar voidIdent] [lifted])) doc) entryKey
        == Left "stm catchRetry# void token is not the erased void#")
  , assert "non-lifted result refuses"
      (catchRetryAppDiagnosis (onEntryRhs (setBody (mkOpBody [AstVar leftIdent, AstVar rightIdent, AstVar voidPrim] [])) doc) entryKey
        == Left "stm catchRetry# result is not lifted")
  ]

refusalsCatchRetryRequest :: IO Bool
refusalsCatchRetryRequest = and <$> sequence
  [ assert "non-plain alternative refuses"
      (isLeft (lowerCatchRetryAppMethod doc request caseAlt))
  , assert "module mismatch refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrModule = "Other" }) appAlt))
  , assert "empty hashes refuse"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrDocHash = "", mrSrcHash = "" }) appAlt))
  , assert "inventory gap refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrInventory = filter (/= entryKey) (mrInventory request) }) appAlt))
  , assert "block entry gap refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBlockEntries = [] }) appAlt))
  , assert "alternative gap refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBodyAlts = [] }) appAlt))
  , assert "label mismatch refuses"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaLabel = 12 })))
  , assert "info index mismatch refuses"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaInfoIndex = 10 })))
  , assert "arity mismatch refuses"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaArity = 2, rbaArgSpells = ["void", "void"] })))
  , assert "spell mismatch refuses"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaArgSpells = ["lifted"] })))
  , assert "result mismatch refuses"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaResultReps = ["int"] })))
  , assert "swapped operand refs refuse"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaRefs = [rightKey, leftKey] })))
  , assert "dropped operand ref refuses"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaRefs = [leftKey] })))
  , assert "captures refuse"
      (isLeft (lowerCatchRetryAppMethod doc request (appAlt { rbaCaptures = [leftKey] })))
  , assert "missing entry row refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [leftBinding, rightBinding] }) appAlt))
  , assert "duplicate entry row refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = mrBindings request ++ [entryBinding] }) appAlt))
  , assert "non-function entry row refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding { mbKind = LM.KindCaf }, leftBinding, rightBinding] }) appAlt))
  , assert "entry row with extra refs refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding { mbRefs = [leftKey, rightKey, leftKey] }, leftBinding, rightBinding] }) appAlt))
  , assert "missing entry metadata refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding { mbInfo = Nothing }, leftBinding, rightBinding] }) appAlt))
  , assert "wrong entry descriptor refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding { mbInfo = Just (BodyInfo "b10.info" ["void"] [] Nothing) }, leftBinding, rightBinding] }) appAlt))
  , assert "missing left row refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding, rightBinding] }) appAlt))
  , assert "duplicate left row refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = mrBindings request ++ [leftBinding] }) appAlt))
  , assert "non-function operand refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding, leftBinding { mbKind = LM.KindCaf }, rightBinding] }) appAlt))
  , assert "nullary operand refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding, leftBinding { mbArity = Just 0 }, rightBinding] }) appAlt))
  , assert "non-lifted operand refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding, leftBinding { mbResultReps = Just ["int"] }, rightBinding] }) appAlt))
  , assert "missing right row refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding, leftBinding] }) appAlt))
  , assert "uncovered operand refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrInventory = [entryKey, rightKey] }) appAlt))
  , assert "labelless operand refuses"
      (isLeft (lowerCatchRetryAppMethod doc (request { mrBindings = [entryBinding, leftBinding { mbLabel = Nothing }, rightBinding] }) appAlt))
  ]
  where
    caseAlt = RefCaseBodyAlt entryKey 11 Function 1 11 [leftKey, rightKey] [] ["void"] ["lifted"] []

-- --------------------------------------------- fail-closed catchSTM# lane

satEntryIdent :: AstIdent
satEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "successProtected" Nothing (Just 0)

satEntryKey :: LM.Identity
satEntryKey = LM.Identity "binding" "test-unit" "Worker" "successProtected" "v" (Just 0) Nothing

satChildIdent :: AstIdent
satChildIdent = AstIdent BindingEntity Nothing Nothing "v" "prot_sat" Nothing (Just 0)

satActionIdent :: AstIdent
satActionIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "successBody" Nothing (Just 0)

satHandlerIdent :: AstIdent
satHandlerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "handler" Nothing (Just 0)

tvFormalIdent :: AstIdent
tvFormalIdent = AstIdent BindingEntity Nothing Nothing "v" "tv" Nothing (Just 0)

-- | The sat-family spine, mirroring @successProtected@: two formals
-- (unlifted TVar plus @VOID@), one enclosing sat let capturing the TVar
-- formal and transitively applying an owned worker, then the
-- @catchSTM#@ application. The sat body below is simplified to a
-- direct application; the spine fields the front end reads (headers,
-- formals, captures-by-position, primop operands) mirror the capture.
satBody :: AstExpr
satBody = AstOp (PrimOp "catchSTM#") [AstVar satChildIdent, AstVar satHandlerIdent, AstVar voidPrim] [lifted] Nothing

satChildRhs :: AstRhs
satChildRhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder voidIdent [] Nothing]
  (AstApp satActionIdent [AstVar tvFormalIdent]) (Just [lifted]) Nothing

satEntryRhs :: AstRhs
satEntryRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstLet False [AstBind (AstBinder satChildIdent [lifted] Nothing) satChildRhs] satBody)
  (Just [lifted]) Nothing

satActionRhs :: AstRhs
satActionRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstApp satHandlerIdent []) (Just [lifted]) Nothing

satHandlerRhs :: AstRhs
satHandlerRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstOp (PrimOp "retry#") [AstVar voidPrim] [lifted] Nothing)
  (Just [lifted]) (Just True)

satDoc :: AstDoc
satDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder satEntryIdent [lifted] (Just True)) satEntryRhs]
  , AstBindGroup False [AstBind (AstBinder satActionIdent [lifted] (Just True)) satActionRhs]
  , AstBindGroup False [AstBind (AstBinder satHandlerIdent [lifted] (Just True)) satHandlerRhs]
  ] [] [] []

satAlt :: RefBodyAlt
satAlt = RefBodyAlt satEntryKey 21 Function 2 21 [] [] ["unlifted", "void"] ["lifted"]

failClosedCatchStm :: IO Bool
failClosedCatchStm = do
  proofOk <- case catchStmAppDiagnosis satDoc satEntryKey of
    Right shape -> assert "sat-family proof carries entry, sats, child and handler"
      (shape == CatchStmAppShape satEntryKey [satChildIdent] [tvFormalIdent] satChildIdent satHandlerIdent)
    Left err -> assert ("sat-family proof refused: " ++ err) False
  wiredOk <- case catchStmAppDiagnosis satDoc satEntryKey of
    Right shape -> assert "sat-family lowering fails closed with the owed message"
      (lowerCatchStmAppMethod satDoc satReq satAlt == Left (owedCatchStmSatMessage shape))
    Left err -> assert ("sat-family wiring refused: " ++ err) False
  directOk <- assert "direct catchSTM# without a sat let stays refused upstream"
    (catchStmAppDiagnosis doc leftKey
      == Left "stm catchSTM# application lacks its enclosing sat let")
  directLowerOk <- assert "direct catchSTM# lowering therefore reports the missing proof"
    (isLeft (lowerCatchStmAppMethod doc satReq satAlt))
  and <$> sequence [pure proofOk, pure wiredOk, pure directOk, pure directLowerOk]
  where
    satReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [satEntryKey] Nothing [] [] [] [] []
      [ModuleBinding satEntryKey LM.KindFunction (Just 21) (Just 2)
        (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b21.info" ["unlifted", "void"] [] Nothing))]
      [satEntryKey] [] [] [satAlt]

-- --------------------------------------- fail-closed skeleton lanes

skelActionIdent :: AstIdent
skelActionIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "act" Nothing (Just 0)

skelContIdent :: AstIdent
skelContIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "kont" Nothing (Just 0)

skelStaticIdent :: AstIdent
skelStaticIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "lvl" Nothing (Just 0)

skelTvIdent :: AstIdent
skelTvIdent = AstIdent BindingEntity Nothing Nothing "v" "stv" Nothing (Just 0)

dsIdent :: AstIdent
dsIdent = AstIdent BindingEntity Nothing Nothing "v" "ds" Nothing (Just 0)

ipvIdent :: AstIdent
ipvIdent = AstIdent BindingEntity Nothing Nothing "v" "ipv" Nothing (Just 0)

trivialRhs :: AstRhs
trivialRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstOp (PrimOp "retry#") [AstVar voidPrim] [lifted] Nothing)
  (Just [lifted]) (Just True)

-- | A minimal @atomically#@ skeleton, mirroring the @$wentryRetryBypass@
-- spine (void formal, lifted binder, single @atomically#@ scrutinee
-- over an owned action, @MkSolo#@ alternative): no outer @newTVar#@
-- case, no @readTVarIO#@, no integer arithmetic.
atomicEntryIdent :: AstIdent
atomicEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wentry" Nothing (Just 0)

atomicEntryKey :: LM.Identity
atomicEntryKey = LM.Identity "binding" "test-unit" "Worker" "wentry" "v" (Just 0) Nothing

atomicRhs :: AstRhs
atomicRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstCase
    (AstOp (PrimOp "atomically#") [AstVar skelActionIdent, AstVar voidPrim] [lifted] Nothing)
    (AstBinder dsIdent [lifted] Nothing) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [unlifted] Nothing] (AstApp skelContIdent [])])
  (Just [intRep]) Nothing

atomicDoc :: AstDoc
atomicDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder atomicEntryIdent [lifted] (Just True)) atomicRhs]
  , AstBindGroup False [AstBind (AstBinder skelActionIdent [lifted] (Just True)) trivialRhs]
  , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

atomicAlt :: RefBodyAlt
atomicAlt = RefBodyAlt atomicEntryKey 31 Function 1 31 [] [] ["void"] ["int"]

-- | A minimal @newTVar#@ skeleton: the entry body itself is a case on
-- @newTVar#@ over an owned static, mirroring the outer step of the
-- @$wentry*@ transact skeleton.
tvarEntryIdent :: AstIdent
tvarEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wnew" Nothing (Just 0)

tvarEntryKey :: LM.Identity
tvarEntryKey = LM.Identity "binding" "test-unit" "Worker" "wnew" "v" (Just 0) Nothing

tvarRhs :: AstRhs
tvarRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstCase
    (AstOp (PrimOp "newTVar#") [AstVar skelStaticIdent, AstVar voidPrim] [unlifted] Nothing)
    (AstBinder dsIdent [unlifted] Nothing) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [unlifted] Nothing] (AstApp skelContIdent [])])
  (Just [lifted]) Nothing

tvarDoc :: AstDoc
tvarDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder tvarEntryIdent [lifted] (Just True)) tvarRhs]
  , AstBindGroup False [AstBind (AstBinder skelStaticIdent [lifted] (Just True)) trivialRhs]
  , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

tvarAlt :: RefBodyAlt
tvarAlt = RefBodyAlt tvarEntryKey 32 Function 1 32 [] [] ["void"] ["lifted"]

-- | A minimal @readTVarIO#@ skeleton: the entry body is a case on
-- @readTVarIO#@ over a local @TVar@.
tioEntryIdent :: AstIdent
tioEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wread" Nothing (Just 0)

tioEntryKey :: LM.Identity
tioEntryKey = LM.Identity "binding" "test-unit" "Worker" "wread" "v" (Just 0) Nothing

tioRhs :: AstRhs
tioRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstCase
    (AstOp (PrimOp "readTVarIO#") [AstVar skelTvIdent, AstVar voidPrim] [lifted] Nothing)
    (AstBinder dsIdent [lifted] Nothing) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [lifted] Nothing] (AstApp skelContIdent [])])
  (Just [lifted]) Nothing

tioDoc :: AstDoc
tioDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder tioEntryIdent [lifted] (Just True)) tioRhs]
  , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

tioAlt :: RefBodyAlt
tioAlt = RefBodyAlt tioEntryKey 33 Function 1 33 [] [] ["void"] ["lifted"]

skelReq :: AstDoc -> LM.Identity -> Integer -> [String] -> RefBodyAlt -> ModuleRequest
skelReq _ key label spells alt = ModuleRequest "test-unit" "Worker"
  (replicate 64 'a') (replicate 64 'b') [key] Nothing [] [] [] [] []
  [ModuleBinding key LM.KindFunction (Just label) (Just 1)
    (Just ["void"]) (Just spells) Nothing Nothing [] Nothing
    (Just (BodyInfo ("b" ++ show label ++ ".info") ["void"] [] Nothing))]
  [key] [] [] [alt]

failClosedSkeletons :: IO Bool
failClosedSkeletons = do
  atomicOk <- case atomicallyAppDiagnosis atomicDoc atomicEntryKey of
    Right shape -> assert "atomically lowering fails closed with the owed message"
      (lowerAtomicallyAppMethod atomicDoc (skelReq atomicDoc atomicEntryKey 31 ["int"] atomicAlt) atomicAlt
        == Left (owedAtomicallyMessage shape))
    Left err -> assert ("atomically proof refused: " ++ err) False
  tvarOk <- case newTVarAppDiagnosis tvarDoc tvarEntryKey of
    Right shape -> assert "newTVar lowering fails closed with the owed message"
      (lowerNewTVarAppMethod tvarDoc (skelReq tvarDoc tvarEntryKey 32 ["lifted"] tvarAlt) tvarAlt
        == Left (owedNewTVarMessage shape))
    Left err -> assert ("newTVar proof refused: " ++ err) False
  tioOk <- case readTVarIOAppDiagnosis tioDoc tioEntryKey of
    Right shape -> assert "readTVarIO lowering fails closed with the owed message"
      (lowerReadTVarIOAppMethod tioDoc (skelReq tioDoc tioEntryKey 33 ["lifted"] tioAlt) tioAlt
        == Left (owedReadTVarIOMessage shape))
    Left err -> assert ("readTVarIO proof refused: " ++ err) False
  crossOk <- and <$> sequence
    [ assert "atomically proof refuses a two-site body"
        (isLeft (atomicallyAppDiagnosis doc entryKey))
    , assert "newTVar proof refuses a non-case body"
        (isLeft (newTVarAppDiagnosis doc entryKey))
    , assert "readTVarIO proof refuses a non-case body"
        (isLeft (readTVarIOAppDiagnosis doc entryKey))
    ]
  and <$> sequence [pure atomicOk, pure tvarOk, pure tioOk, pure crossOk]

admissionsPin :: IO Bool
admissionsPin = assert "proposed admissions name the exact verified RTS triples"
  (proposedStmAppAdmissions ==
    [ ("ghcjvm.rts.CatchRetryFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")
    , ("ghcjvm.rts.CatchStmFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")
    , ("ghcjvm.rts.AtomicallyFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")
    , ("ghcjvm.rts.Stm", "enterNullaryAction", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
    , ("ghcjvm.rts.Stm", "newTVar", "(Ljava/lang/Object;)Lghcjvm/rts/TVar;")
    , ("ghcjvm.rts.Stm", "readTVarIO", "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")
    ])

joins :: IO Bool
joins = and <$> sequence
  [ assert "join refuses a method for an owed sat-family alternative"
      (isLeft (checkStmAppJoin satDoc satJoinReq satAlt expected))
  , assert "join refuses a method for an unwitnessed alternative"
      (isLeft (checkStmAppJoin doc request appAlt { rbaLabel = 12, rbaInfoIndex = 12 } expected))
  , assert "join refuses a foreign-owner method"
      (isLeft (checkStmAppJoin doc request appAlt (expected { fmOwner = "hs/test-unit/Other" })))
  ]
  where
    satJoinReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [satEntryKey] Nothing [] [] [] [] []
      [ModuleBinding satEntryKey LM.KindFunction (Just 21) (Just 2)
        (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b21.info" ["unlifted", "void"] [] Nothing))]
      [satEntryKey] [] [] [satAlt]
