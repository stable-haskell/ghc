-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the STM primop-APPLICATION lowering: the direct
-- @catchRetry#@ application entry (capture witness @bypassProtected@)
-- minted as its exact one-method push-then-enter tail, the direct
-- @catchSTM#@ application entry (two owned globals, same frame role
-- over @CatchStmFrame.push@), the @catchSTM#@ sat-family entry (one
-- sat, owned-global handler, capture through the existing
-- sat-capture interface), the @atomically#@ skeleton entry with an
-- owned-global action (capture witness @$wentryRetryBypass@: one
-- object operand through @AtomicallyFrame.push@, same closed
-- bool-push window), the @newTVar#@ building block (capture witness
-- @$wentrySuccess@: con-static initial through the module @statics@
-- window, minted @TVar@ published to @Fiber.r[0]@, @Abi.RETURN@
-- status), the @readTVarIO#@ building block (entry @tv@ formal staged
-- from @r[0]@ through @checkcast TVar@, lifted result published back
-- to @r[0]@), the fail-closed remainder lanes (sat-action
-- @atomically#@, non-con-static @newTVar#@, non-formal @readTVarIO#@,
-- multi-sat families and sat-handlers), the proposed RTS admissions
-- and the join re-derivation.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@ capture
-- (@-O1@): binder representations, @dont-care@ cost centres,
-- @MkSolo#@ constructor identities, @catchRetry#@\/@catchSTM#@\/
-- @atomically#@\/@newTVar#@\/@readTVarIO#@ primop names, the global
-- @void#@ token, con-static @I#@ payloads, and the absent @dead_end@
-- on application entries. Operand and sat sub-bodies that the front
-- end never inspects are minimal synthetic closures; every SPINE
-- field the classification or lowering reads (closure headers, formal
-- lists, primop operands, result representations, cost centres,
-- dead-end markers) mirrors the capture field-for-field. The
-- positives pin recognition facts, the exact emitted op list, the
-- closed lane infos and the join re-derivation; the refusal tables
-- pin the first deviation of every non-member shape.
--
-- Main-document coverage: @Main.jstg.json@ exists under the expected
-- name and carries no primop sites (only cross-module @App@ wrappers
-- of the helper @$wentry*@ workers), so there is no Main-side
-- application fixture to pin; the helper-side @bypassProtected@,
-- @$wentryRetryBypass@ and @$wentrySuccess@ fixtures below are the
-- positive lanes.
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
  ( AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (AstApp, AstCase, AstLet, AstOp)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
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
  ( AtomicallyAppShape (..)
  , CatchRetryAppShape (..)
  , CatchStmAppShape (..)
  , NewTVarAppShape (..)
  , ReadTVarIOAppShape (..)
  , atomicallyAppDiagnosis
  , atomicallyAppFacts
  , atomicallyAppShape
  , catchRetryAppDiagnosis
  , catchRetryAppFacts
  , catchRetryAppShape
  , catchStmAppDiagnosis
  , newTVarAppDiagnosis
  , newTVarAppFacts
  , newTVarAppShape
  , readTVarIOAppDiagnosis
  , readTVarIOAppFacts
  , readTVarIOAppShape
  )
import ModuleStmAppLower

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveCatchRetry
    , refusalsCatchRetry
    , refusalsCatchRetryRequest
    , directPositive
    , directRefusals
    , directRequestRefusals
    , satPositive
    , satRefusals
    , satPrivateRow
    , crossFamilyRefusals
    , atomicallyPositive
    , atomicallyRefusals
    , atomicallyRequestRefusals
    , newTVarPositive
    , newTVarRefusals
    , newTVarRequestRefusals
    , readTVarIOPositive
    , readTVarIORefusals
    , readTVarIORequestRefusals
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

-- Note [Total tamper prefix]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Join-tamper fixtures drop the terminal op without 'init' (partial
-- on @[]@). 'totalInit' agrees with 'init' on every non-empty list
-- and yields @[]@ on @[]@.
totalInit :: [a] -> [a]
totalInit xs = take (length xs - 1) xs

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
          (isLeft (checkStmAppJoin doc request appAlt (method { fmCode = totalInit (fmCode method) ++ [FLdcInt 1, FIReturn] })))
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

setUpdate :: String -> AstRhs -> AstRhs
setUpdate val (AstClosure _ ccs free args body typeReps deadEnd) =
  AstClosure val ccs free args body typeReps deadEnd
setUpdate _ rhs = rhs

setArgs :: [AstBinder] -> AstRhs -> AstRhs
setArgs val (AstClosure update ccs free _ body typeReps deadEnd) =
  AstClosure update ccs free val body typeReps deadEnd
setArgs _ rhs = rhs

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

-- --------------------------------------------- direct catchSTM# lane

dirEntryIdent :: AstIdent
dirEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "directProtected" Nothing (Just 0)

dirEntryKey :: LM.Identity
dirEntryKey = LM.Identity "binding" "test-unit" "Worker" "directProtected" "v" (Just 0) Nothing

dirLeftIdent :: AstIdent
dirLeftIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "dirLeft" Nothing (Just 0)

dirLeftKey :: LM.Identity
dirLeftKey = LM.Identity "binding" "test-unit" "Worker" "dirLeft" "v" (Just 0) Nothing

dirRightIdent :: AstIdent
dirRightIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "dirRight" Nothing (Just 0)

dirRightKey :: LM.Identity
dirRightKey = LM.Identity "binding" "test-unit" "Worker" "dirRight" "v" (Just 0) Nothing

-- | The direct @catchSTM#@ spine: one erased @VOID@ formal, direct
-- saturated application to two owned globals plus @void#@, lifted
-- result, no dead-end marker.
dirBody :: AstExpr
dirBody = AstOp (PrimOp "catchSTM#") [AstVar dirLeftIdent, AstVar dirRightIdent, AstVar voidPrim] [lifted] Nothing

dirRhs :: AstRhs
dirRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder voidIdent [] Nothing]
  dirBody (Just [lifted]) Nothing

dirDoc :: AstDoc
dirDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder dirEntryIdent [lifted] (Just True)) dirRhs]
  , AstBindGroup False [AstBind (AstBinder dirLeftIdent [lifted] (Just True)) trivialRhs]
  , AstBindGroup False [AstBind (AstBinder dirRightIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

dirAlt :: RefBodyAlt
dirAlt = RefBodyAlt dirEntryKey 41 Function 1 41 [dirLeftKey, dirRightKey] [] ["void"] ["lifted"]

dirEntryBinding :: ModuleBinding
dirEntryBinding = ModuleBinding dirEntryKey LM.KindFunction (Just 41) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [dirLeftKey, dirRightKey] Nothing
  (Just (BodyInfo "b41.info" ["void"] [] Nothing))

dirLeftBinding :: ModuleBinding
dirLeftBinding = ModuleBinding dirLeftKey LM.KindFunction (Just 42) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing

dirRightBinding :: ModuleBinding
dirRightBinding = ModuleBinding dirRightKey LM.KindFunction (Just 43) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing

dirRequest :: ModuleRequest
dirRequest = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [dirEntryKey, dirLeftKey, dirRightKey] Nothing
  [] [] [] [] []
  [dirEntryBinding, dirLeftBinding, dirRightBinding]
  [dirEntryKey, dirLeftKey, dirRightKey] [] []
  [dirAlt]

isDirectCatchStm :: AstDoc -> LM.Identity -> Bool
isDirectCatchStm d k = either (const False) (const True) (catchStmDirectDiagnosis d k)

dirPushOp :: FinishedOp
dirPushOp = FInvokeStatic "ghcjvm.rts.CatchStmFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"

dirEnterOp :: FinishedOp
dirEnterOp = FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"

dirExpectedCode :: [FinishedOp]
dirExpectedCode =
  [ FLabel "b41"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 42
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 43
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , dirPushOp
  , FIfNe "b41ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b41ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 42
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , dirEnterOp
  , FIReturn
  ]

dirExpected :: FinishedMethod
dirExpected = FinishedMethod dirEntryKey owner "b41" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 2 [MethodInfo 41 Function "b41" 1 0 0 0 0 False] dirExpectedCode

directPositive :: IO Bool
directPositive = do
  shapeOk <- assert "direct catchSTM source shape selects the entry" (isDirectCatchStm dirDoc dirEntryKey)
  factsOk <- case catchStmDirectDiagnosis dirDoc dirEntryKey of
    Right shape -> assert "direct facts carry entry and both operand identities"
      (shape == CatchStmDirectShape dirEntryKey dirLeftIdent dirRightIdent)
    Left err -> assert ("direct facts refused: " ++ err) False
  refsOk <- case catchStmDirectDiagnosis dirDoc dirEntryKey of
    Right shape -> assert "direct operand refs resolve in spine order"
      (catchStmDirectOperandRefs shape == Just [dirLeftKey, dirRightKey])
    Left err -> assert ("direct operand refs refused: " ++ err) False
  crossOk <- and <$> sequence
    [ assert "direct shape does not claim an unknown identity"
        (not (isDirectCatchStm dirDoc otherKey))
    , assert "catchRetry diagnosis refuses the direct catchSTM body"
        (isLeft (catchRetryAppDiagnosis dirDoc dirEntryKey))
    , assert "sat diagnosis refuses the direct body without a sat let"
        (catchStmAppDiagnosis dirDoc dirEntryKey
          == Left "stm catchSTM# application lacks its enclosing sat let")
    , assert "atomically diagnosis refuses the direct body"
        (isLeft (atomicallyAppDiagnosis dirDoc dirEntryKey))
    ]
  case lowerCatchStmDirectMethod dirDoc dirRequest dirAlt of
    Left err -> assert ("direct lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "direct emits the exact expected method field-for-field" (method == dirExpected)
      , assert "direct installs the CatchStmFrame push triple" (dirPushOp `elem` fmCode method)
      , assert "direct installs no CatchRetryFrame push"
          (FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z" `notElem` fmCode method)
      , assert "direct enters through Stm.enterNullaryAction" (dirEnterOp `elem` fmCode method)
      , assert "direct reads no reference bank slots" (countReads (fmCode method) == 0)
      , assert "direct materializes exactly three Pap windows" (countInfosLoads (fmCode method) == 3)
      , assert "direct failure branch returns reserveFailed untouched"
          (drop (length (fmCode method) - 14) (fmCode method)
            == [ dirPushOp
               , FIfNe "b41ok", FLoadRef 1
               , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn, FLabel "b41ok"
               , FLoadRef 1
               , FLoadRef 0
               , FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 42, FArrayLoad
               , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
               , dirEnterOp
               , FIReturn ])
      , assert "direct join re-derives the minted method"
          (checkStmAppJoin dirDoc dirRequest dirAlt method == Right ())
      , assert "direct join refuses a method with the push removed"
          (isLeft (checkStmAppJoin dirDoc dirRequest dirAlt (method { fmCode = filter (/= dirPushOp) (fmCode method) })))
      , assert "direct join refuses a malformed branch target"
          (isLeft (checkStmAppJoin dirDoc dirRequest dirAlt (method { fmCode = map retarget (fmCode method) })))
      , assert "direct join refuses an altered re-entry operand"
          (isLeft (checkStmAppJoin dirDoc dirRequest dirAlt (method { fmCode = alterReentry (fmCode method) })))
      , pure shapeOk
      , pure factsOk
      , pure refsOk
      , pure crossOk
      ]
  where
    retarget (FIfNe _) = FIfNe "b41bogus"
    retarget op = op
    alterReentry code = prefix ++ map alter suffix
      where
        (prefix, suffix) = break (== FLabel "b41ok") code
        alter (FLdcInt 42) = FLdcInt 43
        alter op = op

onDirRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onDirRhs f = onTopRhs f "directProtected"

dirMkOpBody :: [AstArg] -> [AstRep] -> AstExpr
dirMkOpBody args reps = AstOp (PrimOp "catchSTM#") args reps Nothing

directRefusals :: IO Bool
directRefusals = and <$> sequence
  [ assert "wrong full entry identity refuses"
      (not (isDirectCatchStm dirDoc otherKey))
  , assert "wrong entry ordinal refuses"
      (not (isDirectCatchStm dirDoc (LM.Identity "binding" "test-unit" "Worker" "directProtected" "v" (Just 8) Nothing)))
  , assert "missing entry refuses"
      (catchStmDirectDiagnosis (dropTop "directProtected" dirDoc) dirEntryKey
        == Left "stm catchSTM# direct entry is missing from the source document")
  , assert "recursive group refuses"
      (catchStmDirectDiagnosis (setRecTop "directProtected" True dirDoc) dirEntryKey
        == Left "stm catchSTM# direct source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (catchStmDirectDiagnosis (dupTop "directProtected" dirDoc) dirEntryKey))
  , assert "non-reentrant closure refuses"
      (not (isDirectCatchStm (onDirRhs (setUpdate "updatable") dirDoc) dirEntryKey))
  , assert "two formals refuse"
      (not (isDirectCatchStm (onDirRhs (setArgs [voidBinder, voidBinder]) dirDoc) dirEntryKey))
  , assert "non-erased formal refuses"
      (not (isDirectCatchStm (onDirRhs (setArgs [liftedBinder]) dirDoc) dirEntryKey))
  , assert "non-lifted entry binder refuses"
      (not (isDirectCatchStm (onTopBinder (setBinderReps []) "directProtected" dirDoc) dirEntryKey))
  , assert "different primop refuses"
      (catchStmDirectDiagnosis (onDirRhs (setBody (AstOp (PrimOp "catchRetry#") [AstVar dirLeftIdent, AstVar dirRightIdent, AstVar voidPrim] [lifted] Nothing)) dirDoc) dirEntryKey
        == Left "stm catchSTM# direct body names a different primop: catchRetry#")
  , assert "application body refuses"
      (not (isDirectCatchStm (onDirRhs (setBody (AstApp dirLeftIdent [])) dirDoc) dirEntryKey))
  , assert "case body refuses"
      (not (isDirectCatchStm (onDirRhs (setBody (AstCase dirBody (AstBinder voidIdent [] Nothing) (MultiAlt 0) [])) dirDoc) dirEntryKey))
  , assert "let body refuses"
      (catchStmDirectDiagnosis (onDirRhs (setBody (AstLet False [] dirBody)) dirDoc) dirEntryKey
        == Left "stm catchSTM# direct application is not a direct saturated application")
  , assert "two operands refuse"
      (catchStmDirectDiagnosis (onDirRhs (setBody (dirMkOpBody [AstVar dirLeftIdent, AstVar voidPrim] [lifted])) dirDoc) dirEntryKey
        == Left "stm catchSTM# direct application does not take exactly three operands")
  , assert "local left operand refuses"
      (catchStmDirectDiagnosis (onDirRhs (setBody (dirMkOpBody [AstVar voidIdent, AstVar dirRightIdent, AstVar voidPrim] [lifted])) dirDoc) dirEntryKey
        == Left "stm catchSTM# direct operand is not an owned global")
  , assert "unowned global operand refuses"
      (catchStmDirectDiagnosis (onDirRhs (setBody (dirMkOpBody [AstVar ghostIdent, AstVar dirRightIdent, AstVar voidPrim] [lifted])) dirDoc) dirEntryKey
        == Left "stm catchSTM# direct operand is not an owned global")
  , assert "local void token refuses"
      (catchStmDirectDiagnosis (onDirRhs (setBody (dirMkOpBody [AstVar dirLeftIdent, AstVar dirRightIdent, AstVar voidIdent] [lifted])) dirDoc) dirEntryKey
        == Left "stm catchSTM# direct void token is not the erased void#")
  , assert "non-lifted result refuses"
      (catchStmDirectDiagnosis (onDirRhs (setBody (dirMkOpBody [AstVar dirLeftIdent, AstVar dirRightIdent, AstVar voidPrim] [])) dirDoc) dirEntryKey
        == Left "stm catchSTM# direct result is not lifted")
  , assert "production direct spine stays refused upstream"
      (catchStmAppDiagnosis doc leftKey
        == Left "stm catchSTM# application lacks its enclosing sat let")
  ]

directRequestRefusals :: IO Bool
directRequestRefusals = and <$> sequence
  [ assert "non-plain alternative refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc dirRequest caseDirectAlt))
  , assert "module mismatch refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrModule = "Other" }) dirAlt))
  , assert "empty hashes refuse"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrDocHash = "", mrSrcHash = "" }) dirAlt))
  , assert "inventory gap refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrInventory = filter (/= dirEntryKey) (mrInventory dirRequest) }) dirAlt))
  , assert "alternative gap refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrBodyAlts = [] }) dirAlt))
  , assert "label mismatch refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc dirRequest (dirAlt { rbaLabel = 42 })))
  , assert "arity mismatch refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc dirRequest (dirAlt { rbaArity = 2, rbaArgSpells = ["void", "void"] })))
  , assert "swapped operand refs refuse"
      (isLeft (lowerCatchStmDirectMethod dirDoc dirRequest (dirAlt { rbaRefs = [dirRightKey, dirLeftKey] })))
  , assert "dropped operand ref refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc dirRequest (dirAlt { rbaRefs = [dirLeftKey] })))
  , assert "captures refuse"
      (isLeft (lowerCatchStmDirectMethod dirDoc dirRequest (dirAlt { rbaCaptures = [dirLeftKey] })))
  , assert "missing entry row refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrBindings = [dirLeftBinding, dirRightBinding] }) dirAlt))
  , assert "non-function entry row refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrBindings = [dirEntryBinding { mbKind = LM.KindCaf }, dirLeftBinding, dirRightBinding] }) dirAlt))
  , assert "missing left row refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrBindings = [dirEntryBinding, dirRightBinding] }) dirAlt))
  , assert "nullary left operand refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrBindings = [dirEntryBinding, dirLeftBinding { mbArity = Just 0 }, dirRightBinding] }) dirAlt))
  , assert "missing right row refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrBindings = [dirEntryBinding, dirLeftBinding] }) dirAlt))
  , assert "uncovered right operand refuses"
      (isLeft (lowerCatchStmDirectMethod dirDoc (dirRequest { mrInventory = [dirEntryKey, dirLeftKey] }) dirAlt))
  ]
  where
    caseDirectAlt = RefCaseBodyAlt dirEntryKey 41 Function 1 41 [dirLeftKey, dirRightKey] [] ["void"] ["lifted"] []

-- ------------------------------------------------- sat catchSTM# lane

satHandlerKey :: LM.Identity
satHandlerKey = LM.Identity "binding" "test-unit" "Worker" "handler" "v" (Just 0) Nothing

-- | The sat entry alternative for lowering: the owned-global handler
-- is the only request reachability edge; the sat child rides the
-- capture Pap environment, never the refs.
satFullAlt :: RefBodyAlt
satFullAlt = RefBodyAlt satEntryKey 21 Function 2 21 [satHandlerKey] [] ["unlifted", "void"] ["lifted"]

satFullEntryBinding :: ModuleBinding
satFullEntryBinding = ModuleBinding satEntryKey LM.KindFunction (Just 21) (Just 2)
  (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [satHandlerKey] Nothing
  (Just (BodyInfo "b21.info" ["unlifted", "void"] [] Nothing))

satHandlerBinding :: ModuleBinding
satHandlerBinding = ModuleBinding satHandlerKey LM.KindFunction (Just 23) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing

satFullReq :: ModuleRequest
satFullReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [satEntryKey] Nothing
  [] [] [] [] []
  [satFullEntryBinding, satHandlerBinding]
  [satEntryKey, satHandlerKey] [] []
  [satFullAlt]

satPushOp :: FinishedOp
satPushOp = FInvokeStatic "ghcjvm.rts.CatchStmFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"

satEnterOp :: FinishedOp
satEnterOp = FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"

-- | The sat entry lowers to: bind the TVar formal from the @r@ bank,
-- capture the sat child through the cloning Pap constructor, install
-- @CatchStmFrame.push@ with the captured child and the handler Pap,
-- return @reserveFailed@ on @False@, else re-enter the captured child.
satExpectedCode :: [FinishedOp]
satExpectedCode =
  [ FLabel "b21"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FStoreRef 2
  , FNewWordArray 0
  , FStoreRef 3
  , FNewRefArray 1
  , FDup
  , FLdcInt 0
  , FLoadRef 2
  , FArrayStore
  , FStoreRef 4
  , FNewByteArray 1
  , FDup
  , FLdcInt 0
  , FLdcInt 0
  , FArrayStoreByte
  , FStoreRef 5
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 22
  , FArrayLoad
  , FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
  , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 22
  , FArrayLoad
  , FLoadRef 3
  , FLoadRef 4
  , FLoadRef 5
  , FLdcInt 1
  , FInvokeStatic "ghcjvm.rts.Pap" "ofN" "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)Lghcjvm/rts/Pap;"
  , FStoreRef 6
  , FLoadRef 1
  , FLoadRef 6
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 23
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , satPushOp
  , FIfNe "b21ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b21ok"
  , FLoadRef 1
  , FLoadRef 6
  , satEnterOp
  , FIReturn
  ]

-- The entry owns its own row only: the private FUNCTION row at
-- @L+1@ belongs solely to the sibling action method (which owns the
-- sat body), or the module uniqueness gate would trip on the
-- double-filed @L+1@ once the sibling lands.
satExpected :: FinishedMethod
satExpected = FinishedMethod satEntryKey owner "b21" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 7
  [ MethodInfo 21 Function "b21" 2 0 1 0 0 False
  ] satExpectedCode

satPositive :: IO Bool
satPositive = do
  proofOk <- case catchStmAppDiagnosis satDoc satEntryKey of
    Right shape -> assert "sat-family proof carries entry, sats, captures, child and handler"
      (shape == CatchStmAppShape satEntryKey [satChildIdent] [tvFormalIdent] satChildIdent satHandlerIdent)
    Left err -> assert ("sat-family proof refused: " ++ err) False
  refsOk <- case catchStmAppDiagnosis satDoc satEntryKey of
    Right shape -> assert "sat operand refs carry the owned handler only"
      (catchStmSatOperandRefs shape == Just [satHandlerKey])
    Left err -> assert ("sat operand refs refused: " ++ err) False
  crossOk <- and <$> sequence
    [ assert "catchRetry diagnosis refuses the sat body"
        (isLeft (catchRetryAppDiagnosis satDoc satEntryKey))
    , assert "direct diagnosis refuses the two-formal sat body at the formals gate"
        (catchStmDirectDiagnosis satDoc satEntryKey
          == Left "stm catchSTM# direct entry does not take exactly one erased void formal")
    , assert "atomically diagnosis refuses the sat body"
        (isLeft (atomicallyAppDiagnosis satDoc satEntryKey))
    ]
  case lowerCatchStmSatMethod satDoc satFullReq satFullAlt of
    Left err -> assert ("sat lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "sat emits the exact expected method field-for-field" (method == satExpected)
      , assert "sat entry owns only its own row; L+1 belongs to the sibling action method"
          (fmInfos method == [ MethodInfo 21 Function "b21" 2 0 1 0 0 False ])
      , assert "sat installs the CatchStmFrame push triple" (satPushOp `elem` fmCode method)
      , assert "sat enters through Stm.enterNullaryAction" (satEnterOp `elem` fmCode method)
      , assert "sat binds the free TVar once from the reference bank" (countReads (fmCode method) == 1)
      , assert "sat materializes exactly three infos windows" (countInfosLoads (fmCode method) == 3)
      , assert "sat failure branch returns reserveFailed untouched"
          (drop (length (fmCode method) - 10) (fmCode method)
            == [ satPushOp
               , FIfNe "b21ok", FLoadRef 1
               , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn, FLabel "b21ok"
               , FLoadRef 1
               , FLoadRef 6
               , satEnterOp
               , FIReturn ])
      , assert "sat writes no Fiber.next dispatch cell"
          (not (any isNextPut (fmCode method)))
      , assert "sat performs no raw stack pushes or pops"
          (not (any isRawStack (fmCode method)))
      , assert "sat join re-derives the minted method"
          (checkStmAppJoin satDoc satFullReq satFullAlt method == Right ())
      , assert "sat join refuses a method with the push removed"
          (isLeft (checkStmAppJoin satDoc satFullReq satFullAlt (method { fmCode = filter (/= satPushOp) (fmCode method) })))
      , assert "sat join refuses a malformed branch target"
          (isLeft (checkStmAppJoin satDoc satFullReq satFullAlt (method { fmCode = map retarget (fmCode method) })))
      , assert "sat join refuses an altered re-entry operand"
          (isLeft (checkStmAppJoin satDoc satFullReq satFullAlt (method { fmCode = alterReentry (fmCode method) })))
      , pure proofOk
      , pure refsOk
      , pure crossOk
      ]
  where
    isNextPut (FPutField "ghcjvm.rts.Fiber" "next" _) = True
    isNextPut _ = False
    isRawStack (FInvokeVirtual "ghcjvm.rts.Fiber" name _)
      | name `elem` ["pushR", "pushW", "pushInfo", "popR", "popW"] = True
    isRawStack _ = False
    retarget (FIfNe _) = FIfNe "b21bogus"
    retarget op = op
    alterReentry code = prefix ++ map alter suffix
      where
        (prefix, suffix) = break (== FLabel "b21ok") code
        alter (FLoadRef 6) = FLoadRef 5
        alter op = op

-- | A two-sat entry: both sats capture the TVar formal and the child
-- selects the first. Diagnosis succeeds; lowering refuses the second
-- environment with a precise message.
sat2ChildIdent :: AstIdent
sat2ChildIdent = AstIdent BindingEntity Nothing Nothing "v" "prot_sat2" Nothing (Just 0)

sat2ChildRhs :: AstRhs
sat2ChildRhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder voidIdent [] Nothing]
  (AstApp satActionIdent [AstVar tvFormalIdent]) (Just [lifted]) Nothing

satMultiEntryRhs :: AstRhs
satMultiEntryRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstLet False [ AstBind (AstBinder satChildIdent [lifted] Nothing) satChildRhs
                , AstBind (AstBinder sat2ChildIdent [lifted] Nothing) sat2ChildRhs
                ] satBody)
  (Just [lifted]) Nothing

satMultiDoc :: AstDoc
satMultiDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder satEntryIdent [lifted] (Just True)) satMultiEntryRhs]
  , AstBindGroup False [AstBind (AstBinder satActionIdent [lifted] (Just True)) satActionRhs]
  , AstBindGroup False [AstBind (AstBinder satHandlerIdent [lifted] (Just True)) satHandlerRhs]
  ] [] [] []

-- | A sat-handler entry: the handler operand names the sat, so no
-- owned handler Pap exists and the second capture stays owed.
satHandlerBody :: AstExpr
satHandlerBody = AstOp (PrimOp "catchSTM#") [AstVar satChildIdent, AstVar satChildIdent, AstVar voidPrim] [lifted] Nothing

satHandlerEntryRhs :: AstRhs
satHandlerEntryRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstLet False [AstBind (AstBinder satChildIdent [lifted] Nothing) satChildRhs] satHandlerBody)
  (Just [lifted]) Nothing

satHandlerDoc :: AstDoc
satHandlerDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder satEntryIdent [lifted] (Just True)) satHandlerEntryRhs]
  , AstBindGroup False [AstBind (AstBinder satActionIdent [lifted] (Just True)) satActionRhs]
  , AstBindGroup False [AstBind (AstBinder satHandlerIdent [lifted] (Just True)) satHandlerRhs]
  ] [] [] []

satRefusals :: IO Bool
satRefusals = and <$> sequence
  [ assert "multi-sat family proves but refuses lowering with a precise message"
      (lowerCatchStmSatMethod satMultiDoc satFullReq satFullAlt
        == Left "stm catchSTM# sat family does not bind exactly one sat action")
  , assert "multi-sat dispatcher reports the same refusal"
      (isLeft (lowerCatchStmAppMethod satMultiDoc satFullReq satFullAlt))
  , assert "sat-handler proves but refuses lowering with a precise message"
      (lowerCatchStmSatMethod satHandlerDoc satFullReq satFullAlt
        == Left "stm catchSTM# handler is not an owned global (sat-handler capture is owed)")
  , case catchStmAppDiagnosis satHandlerDoc satEntryKey of
      Right shape -> assert "sat-handler refs stay empty" (catchStmSatOperandRefs shape == Nothing)
      Left err -> assert ("sat-handler proof refused: " ++ err) False
  , assert "missing handler placement row refuses"
      (lowerCatchStmSatMethod satDoc satNoHandlerReq satFullAlt
        == Left "stm catchSTM# sat handler request has no operand placement row")
  , assert "handler label colliding with the private placement refuses"
      (lowerCatchStmSatMethod satDoc satCollisionReq satFullAlt
        == Left "stm catchSTM# sat handler label collides with the sat private placement")
  , assert "non-plain alternative refuses"
      (isLeft (lowerCatchStmSatMethod satDoc satFullReq caseSatAlt))
  , assert "module mismatch refuses"
      (isLeft (lowerCatchStmSatMethod satDoc (satFullReq { mrModule = "Other" }) satFullAlt))
  , assert "empty hashes refuse"
      (isLeft (lowerCatchStmSatMethod satDoc (satFullReq { mrDocHash = "", mrSrcHash = "" }) satFullAlt))
  , assert "alternative gap refuses"
      (isLeft (lowerCatchStmSatMethod satDoc (satFullReq { mrBodyAlts = [] }) satFullAlt))
  , assert "swapped handler ref refuses"
      (isLeft (lowerCatchStmSatMethod satDoc satFullReq (satFullAlt { rbaRefs = [satEntryKey] })))
  , assert "mismatched doc and alternative refuse"
      (isLeft (lowerCatchStmAppMethod doc satFullReq satFullAlt))
  ]
  where
    satNoHandlerReq = satFullReq { mrBindings = [satFullEntryBinding] }
    satCollisionReq = satFullReq { mrBindings = [satFullEntryBinding, satHandlerBinding { mbLabel = Just 22 }] }
    caseSatAlt = RefCaseBodyAlt satEntryKey 21 Function 2 21 [satHandlerKey] [] ["unlifted", "void"] ["lifted"] []

-- | The sat private FUNCTION row: the sibling action method's method
-- info at request @L+1@, derived from the same capture plan as the
-- entry. Exact row for the production-shape fixture, empty outside
-- the sat family, refusal on multi-sat and on label overflow.
satPrivateRow :: IO Bool
satPrivateRow = and <$> sequence
  [ assert "sat private row files the L+1 Function action info"
      (stmSatPrivateMethodInfos satDoc satEntryKey 21
        == Right [MethodInfo 22 Function "prot_sat" 1 0 1 0 0 False])
  , assert "sat private row is empty outside the sat family"
      (stmSatPrivateMethodInfos dirDoc dirEntryKey 11 == Right [])
  , assert "sat private row refuses a multi-sat family"
      (stmSatPrivateMethodInfos satMultiDoc satEntryKey 21
        == Left "stm catchSTM# sat private row needs exactly one sat action")
  , assert "sat private row refuses label overflow"
      (isLeft (stmSatPrivateMethodInfos satDoc satEntryKey 2147483647))
  ]

-- Retained pre-feature cross-family refusal controls. The former
-- unconditional "owed" refusals are covered by the new positive and
-- boundary checks now that those operations are implemented.
crossFamilyRefusals :: IO Bool
crossFamilyRefusals = and <$> sequence
  [ assert "atomically proof refuses a two-site body"
      (isLeft (atomicallyAppDiagnosis doc entryKey))
  , assert "newTVar proof refuses a non-case body"
      (isLeft (newTVarAppDiagnosis doc entryKey))
  , assert "readTVarIO proof refuses a non-case body"
      (isLeft (readTVarIOAppDiagnosis doc entryKey))
  ]

-- --------------------------------------- fail-closed skeleton lanes

-- --------------------------------------- atomically# skeleton lane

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

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

trivialRhs :: AstRhs
trivialRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstOp (PrimOp "retry#") [AstVar voidPrim] [lifted] Nothing)
  (Just [lifted]) (Just True)

-- | Replace the scrutinee of the entry case body (the skeleton
-- lanes all case on their primop scrutinee).
setScrut :: AstExpr -> AstRhs -> AstRhs
setScrut val (AstClosure update ccs free args (AstCase _ binder altTy alts) typeReps deadEnd) =
  AstClosure update ccs free args (AstCase val binder altTy alts) typeReps deadEnd
setScrut _ rhs = rhs

-- | Replace the case binder of the entry case body.
setCaseBinder :: AstBinder -> AstRhs -> AstRhs
setCaseBinder val (AstClosure update ccs free args (AstCase scrut _ altTy alts) typeReps deadEnd) =
  AstClosure update ccs free args (AstCase scrut val altTy alts) typeReps deadEnd
setCaseBinder _ rhs = rhs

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

atomicActionKey :: LM.Identity
atomicActionKey = LM.Identity "binding" "test-unit" "Worker" "act" "v" (Just 0) Nothing

-- | The atomically entry keeps its owned-global action as the only
-- request reachability edge; the case continuation is sibling-owned.
atomicAlt :: RefBodyAlt
atomicAlt = RefBodyAlt atomicEntryKey 31 Function 1 31 [atomicActionKey] [] ["void"] ["int"]

atomicEntryBinding :: ModuleBinding
atomicEntryBinding = ModuleBinding atomicEntryKey LM.KindFunction (Just 31) (Just 1)
  (Just ["void"]) (Just ["int"]) Nothing Nothing [atomicActionKey] Nothing
  (Just (BodyInfo "b31.info" ["void"] [] Nothing))

atomicActionBinding :: ModuleBinding
atomicActionBinding = ModuleBinding atomicActionKey LM.KindFunction (Just 32) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing

atomicReq :: ModuleRequest
atomicReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [atomicEntryKey, atomicActionKey] Nothing
  [] [] [] [] []
  [atomicEntryBinding, atomicActionBinding]
  [atomicEntryKey, atomicActionKey] [] []
  [atomicAlt]

atomicPushOp :: FinishedOp
atomicPushOp = FInvokeStatic "ghcjvm.rts.AtomicallyFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z"

atomicEnterOp :: FinishedOp
atomicEnterOp = FInvokeStatic "ghcjvm.rts.Stm" "enterNullaryAction" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"

-- | The atomically entry lowers to the same closed bool-push window
-- as the catchRetry lane with ONE object operand: the action Pap,
-- the install, the untouched @reserveFailed@ failure edge, then the
-- re-entry of the SAME action Pap.
atomicExpectedCode :: [FinishedOp]
atomicExpectedCode =
  [ FLabel "b31"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 32
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , atomicPushOp
  , FIfNe "b31ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b31ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 32
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , atomicEnterOp
  , FIReturn
  ]

atomicExpected :: FinishedMethod
atomicExpected = FinishedMethod atomicEntryKey owner "b31" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 2 [MethodInfo 31 Function "b31" 1 0 0 0 0 False] atomicExpectedCode

atomicallyPositive :: IO Bool
atomicallyPositive = do
  shapeOk <- assert "atomically source shape selects the entry" (atomicallyAppShape atomicDoc atomicEntryKey)
  factsOk <- case atomicallyAppFacts atomicDoc atomicEntryKey of
    Just shape -> assert "atomically facts carry entry, action and skeleton flags"
      (shape == AtomicallyAppShape atomicEntryKey skelActionIdent False False False)
    Nothing -> assert "atomically facts recognize the entry" False
  refsOk <- case atomicallyAppFacts atomicDoc atomicEntryKey of
    Just shape -> assert "atomically operand refs resolve to the owned action"
      (atomicallyAppOperandRefs shape == Just [atomicActionKey])
    Nothing -> assert "atomically operand refs resolve" False
  crossOk <- and <$> sequence
    [ assert "atomically shape does not claim an unknown identity"
        (not (atomicallyAppShape atomicDoc otherKey))
    , assert "catchRetry diagnosis refuses the atomically body"
        (isLeft (catchRetryAppDiagnosis atomicDoc atomicEntryKey))
    , assert "catchSTM diagnosis refuses the atomically body"
        (catchStmAppDiagnosis atomicDoc atomicEntryKey
          == Left "stm catchSTM# entry result is not lifted")
    , assert "newTVar diagnosis refuses the atomically scrutinee"
        (newTVarAppDiagnosis atomicDoc atomicEntryKey
          == Left "stm newTVar# scrutinee names a different primop: atomically#")
    , assert "readTVarIO diagnosis refuses the atomically scrutinee"
        (readTVarIOAppDiagnosis atomicDoc atomicEntryKey
          == Left "stm readTVarIO# scrutinee names a different primop: atomically#")
    ]
  case lowerAtomicallyAppMethod atomicDoc atomicReq atomicAlt of
    Left err -> assert ("atomically lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "atomically emits the exact expected method field-for-field" (method == atomicExpected)
      , assert "atomically installs the one-object AtomicallyFrame push triple" (atomicPushOp `elem` fmCode method)
      , assert "atomically installs no two-object push"
          (FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z" `notElem` fmCode method
            && FInvokeStatic "ghcjvm.rts.CatchStmFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z" `notElem` fmCode method)
      , assert "atomically enters through Stm.enterNullaryAction" (atomicEnterOp `elem` fmCode method)
      , assert "atomically reads no reference bank slots" (countReads (fmCode method) == 0)
      , assert "atomically materializes exactly two Pap windows" (countInfosLoads (fmCode method) == 2)
      , assert "atomically failure branch returns reserveFailed untouched"
          (drop (length (fmCode method) - 14) (fmCode method)
            == [ atomicPushOp
               , FIfNe "b31ok", FLoadRef 1
               , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn, FLabel "b31ok"
               , FLoadRef 1
               , FLoadRef 0
               , FGetField owner "infos" "[Lghcjvm/rts/Info;", FLdcInt 32, FArrayLoad
               , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
               , atomicEnterOp
               , FIReturn ])
      , assert "atomically writes no Fiber.next dispatch cell"
          (not (any isNextPut (fmCode method)))
      , assert "atomically join re-derives the minted method"
          (checkStmAppJoin atomicDoc atomicReq atomicAlt method == Right ())
      , assert "atomically join refuses a method with the push removed"
          (isLeft (checkStmAppJoin atomicDoc atomicReq atomicAlt (method { fmCode = filter (/= atomicPushOp) (fmCode method) })))
      , assert "atomically join refuses an altered push triple"
          (isLeft (checkStmAppJoin atomicDoc atomicReq atomicAlt (method { fmCode = map alterPush (fmCode method) })))
      , assert "atomically join refuses a malformed re-entry operand"
          (isLeft (checkStmAppJoin atomicDoc atomicReq atomicAlt (method { fmCode = alterReentry (fmCode method) })))
      , pure shapeOk
      , pure factsOk
      , pure refsOk
      , pure crossOk
      ]
  where
    isNextPut (FPutField "ghcjvm.rts.Fiber" "next" _) = True
    isNextPut _ = False
    alterPush op
      | op == atomicPushOp = FInvokeStatic "ghcjvm.rts.CatchRetryFrame" "push" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z"
      | otherwise = op
    alterReentry code = prefix ++ map alter suffix
      where
        (prefix, suffix) = break (== FLabel "b31ok") code
        alter (FLdcInt 32) = FLdcInt 33
        alter op = op

onAtomicRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onAtomicRhs f = onTopRhs f "wentry"

atomicMkOpBody :: [AstArg] -> [AstRep] -> AstExpr
atomicMkOpBody args reps = AstOp (PrimOp "atomically#") args reps Nothing

-- | A two-site entry: the outer @atomically#@ continuation cases on a
-- second @atomically#@ scrutinee. Diagnosis refuses the second site;
-- lowering never runs.
atomicTwoRhs :: AstRhs
atomicTwoRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstCase
    (AstOp (PrimOp "atomically#") [AstVar skelActionIdent, AstVar voidPrim] [lifted] Nothing)
    (AstBinder dsIdent [lifted] Nothing) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [unlifted] Nothing]
      (AstCase
        (AstOp (PrimOp "atomically#") [AstVar skelActionIdent, AstVar voidPrim] [lifted] Nothing)
        (AstBinder dsIdent [lifted] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [lifted] Nothing] (AstApp skelContIdent [])])])
  (Just [intRep]) Nothing

atomicTwoDoc :: AstDoc
atomicTwoDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder atomicEntryIdent [lifted] (Just True)) atomicTwoRhs]
  , AstBindGroup False [AstBind (AstBinder skelActionIdent [lifted] (Just True)) trivialRhs]
  , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

-- | A sat-action entry, mirroring the production @$wentrySuccess@
-- skeleton shape at the action position: the action is a local, so no
-- entry-time Pap exists and lowering stays fail-closed with the owed
-- message.
satAtomEntryIdent :: AstIdent
satAtomEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wentrySat" Nothing (Just 0)

satAtomEntryKey :: LM.Identity
satAtomEntryKey = LM.Identity "binding" "test-unit" "Worker" "wentrySat" "v" (Just 0) Nothing

satAtomRhs :: AstRhs
satAtomRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstCase
    (AstOp (PrimOp "atomically#") [AstVar skelTvIdent, AstVar voidPrim] [lifted] Nothing)
    (AstBinder dsIdent [lifted] Nothing) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [lifted] Nothing] (AstApp skelContIdent [])])
  (Just [intRep]) Nothing

satAtomDoc :: AstDoc
satAtomDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder satAtomEntryIdent [lifted] (Just True)) satAtomRhs]
  , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

satAtomAlt :: RefBodyAlt
satAtomAlt = RefBodyAlt satAtomEntryKey 34 Function 1 34 [] [] ["void"] ["int"]

atomicallyRefusals :: IO Bool
atomicallyRefusals = and <$> sequence
  [ assert "wrong full entry identity refuses"
      (not (atomicallyAppShape atomicDoc otherKey))
  , assert "missing entry refuses"
      (atomicallyAppDiagnosis (dropTop "wentry" atomicDoc) atomicEntryKey
        == Left "stm atomically# entry is missing from the source document")
  , assert "recursive group refuses"
      (atomicallyAppDiagnosis (setRecTop "wentry" True atomicDoc) atomicEntryKey
        == Left "stm atomically# source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (atomicallyAppDiagnosis (dupTop "wentry" atomicDoc) atomicEntryKey))
  , assert "non-reentrant closure refuses"
      (not (atomicallyAppShape (onAtomicRhs (setUpdate "updatable") atomicDoc) atomicEntryKey))
  , assert "two formals refuse"
      (not (atomicallyAppShape (onAtomicRhs (setArgs [voidBinder, voidBinder]) atomicDoc) atomicEntryKey))
  , assert "non-erased formal refuses"
      (not (atomicallyAppShape (onAtomicRhs (setArgs [liftedBinder]) atomicDoc) atomicEntryKey))
  , assert "non-lifted entry binder refuses"
      (not (atomicallyAppShape (onTopBinder (setBinderReps []) "wentry" atomicDoc) atomicEntryKey))
  , assert "different primop refuses"
      (atomicallyAppDiagnosis (onAtomicRhs (setScrut (AstOp (PrimOp "catchRetry#") [AstVar skelActionIdent, AstVar voidPrim] [lifted] Nothing)) atomicDoc) atomicEntryKey
        == Left "stm atomically# entry has no atomically# case scrutinee")
  , assert "application body refuses"
      (atomicallyAppDiagnosis (onAtomicRhs (setBody (AstApp skelActionIdent [])) atomicDoc) atomicEntryKey
        == Left "stm atomically# entry has no atomically# case scrutinee")
  , assert "two-site body refuses"
      (atomicallyAppDiagnosis atomicTwoDoc atomicEntryKey
        == Left "stm atomically# entry has more than one atomically# site")
  , assert "three operands refuse"
      (atomicallyAppDiagnosis (onAtomicRhs (setScrut (atomicMkOpBody [AstVar skelActionIdent, AstVar voidPrim, AstVar voidPrim] [lifted])) atomicDoc) atomicEntryKey
        == Left "stm atomically# application does not take exactly two operands")
  , assert "local void token refuses"
      (atomicallyAppDiagnosis (onAtomicRhs (setScrut (atomicMkOpBody [AstVar skelActionIdent, AstVar voidIdent] [lifted])) atomicDoc) atomicEntryKey
        == Left "stm atomically# void token is not the erased void#")
  , assert "non-lifted scrutinee result refuses"
      (atomicallyAppDiagnosis (onAtomicRhs (setScrut (atomicMkOpBody [AstVar skelActionIdent, AstVar voidPrim] [])) atomicDoc) atomicEntryKey
        == Left "stm atomically# result is not lifted")
  , case atomicallyAppDiagnosis satAtomDoc satAtomEntryKey of
      Right shape -> assert "sat-action entry proves but stays fail-closed with the owed message"
        (lowerAtomicallyAppMethod satAtomDoc satAtomReq satAtomAlt
          == Left (owedAtomicallyMessage shape))
      Left err -> assert ("sat-action proof refused: " ++ err) False
  , case atomicallyAppDiagnosis ghostActionDoc atomicEntryKey of
      Right _ -> assert "unowned global action stays fail-closed with the owed message"
        (isLeft (lowerAtomicallyAppMethod ghostActionDoc atomicReq atomicAlt))
      Left err -> assert ("unowned-action proof refused: " ++ err) False
  ]
  where
    satAtomReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [satAtomEntryKey] Nothing [] [] [] [] []
      [ModuleBinding satAtomEntryKey LM.KindFunction (Just 34) (Just 1)
        (Just ["void"]) (Just ["int"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b34.info" ["void"] [] Nothing))]
      [satAtomEntryKey] [] [] [satAtomAlt]
    ghostActionDoc = onAtomicRhs (setScrut (atomicMkOpBody [AstVar ghostIdent, AstVar voidPrim] [lifted])) atomicDoc

atomicallyRequestRefusals :: IO Bool
atomicallyRequestRefusals = and <$> sequence
  [ assert "non-plain alternative refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq caseAtomicAlt))
  , assert "module mismatch refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrModule = "Other" }) atomicAlt))
  , assert "empty hashes refuse"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrDocHash = "", mrSrcHash = "" }) atomicAlt))
  , assert "inventory gap refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrInventory = filter (/= atomicEntryKey) (mrInventory atomicReq) }) atomicAlt))
  , assert "block entry gap refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBlockEntries = [] }) atomicAlt))
  , assert "alternative gap refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBodyAlts = [] }) atomicAlt))
  , assert "label mismatch refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq (atomicAlt { rbaLabel = 32 })))
  , assert "info index mismatch refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq (atomicAlt { rbaInfoIndex = 30 })))
  , assert "arity mismatch refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq (atomicAlt { rbaArity = 2, rbaArgSpells = ["void", "void"] })))
  , assert "spell mismatch refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq (atomicAlt { rbaArgSpells = ["lifted"] })))
  , assert "result mismatch refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq (atomicAlt { rbaResultReps = ["lifted"] })))
  , assert "dropped action ref refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq (atomicAlt { rbaRefs = [] })))
  , assert "captures refuse"
      (isLeft (lowerAtomicallyAppMethod atomicDoc atomicReq (atomicAlt { rbaCaptures = [atomicActionKey] })))
  , assert "missing entry row refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBindings = [atomicActionBinding] }) atomicAlt))
  , assert "duplicate entry row refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBindings = mrBindings atomicReq ++ [atomicEntryBinding] }) atomicAlt))
  , assert "non-function entry row refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBindings = [atomicEntryBinding { mbKind = LM.KindCaf }, atomicActionBinding] }) atomicAlt))
  , assert "missing action row refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBindings = [atomicEntryBinding] }) atomicAlt))
  , assert "nullary action operand refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBindings = [atomicEntryBinding, atomicActionBinding { mbArity = Just 0 }] }) atomicAlt))
  , assert "non-lifted action operand refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBindings = [atomicEntryBinding, atomicActionBinding { mbResultReps = Just ["int"] }] }) atomicAlt))
  , assert "uncovered action operand refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrInventory = [atomicEntryKey] }) atomicAlt))
  , assert "labelless action operand refuses"
      (isLeft (lowerAtomicallyAppMethod atomicDoc (atomicReq { mrBindings = [atomicEntryBinding, atomicActionBinding { mbLabel = Nothing }] }) atomicAlt))
  ]
  where
    caseAtomicAlt = RefCaseBodyAlt atomicEntryKey 31 Function 1 31 [atomicActionKey] [] ["void"] ["int"] []

-- --------------------------------------- newTVar# building block

-- | A minimal @newTVar#@ skeleton: the entry body itself is a case on
-- @newTVar#@ over an owned con-static, mirroring the outer step of
-- the production @$wentrySuccess@ transact skeleton (initial @lvl1@,
-- an @I#@ con static).
tvarEntryIdent :: AstIdent
tvarEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wnew" Nothing (Just 0)

tvarEntryKey :: LM.Identity
tvarEntryKey = LM.Identity "binding" "test-unit" "Worker" "wnew" "v" (Just 0) Nothing

tvarStaticKey :: LM.Identity
tvarStaticKey = LM.Identity "binding" "test-unit" "Worker" "lvl" "v" (Just 0) Nothing

tvarStaticRhs :: AstRhs
tvarStaticRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "0")] Nothing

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
  , AstBindGroup False [AstBind (AstBinder skelStaticIdent [lifted] (Just True)) tvarStaticRhs]
  , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

-- | The newTVar entry keeps no operand refs: the initial value rides
-- the sibling-placed module @statics@ row, and the minted @TVar@
-- rides @Fiber.r[0]@. The declared result is the banked scrutinee
-- result (@unlifted@), not the entry closure @type_reps@.
tvarAlt :: RefBodyAlt
tvarAlt = RefBodyAlt tvarEntryKey 32 Function 1 32 [] [] ["void"] ["unlifted"]

tvarReq :: ModuleRequest
tvarReq = (skelReq tvarDoc tvarEntryKey 32 ["unlifted"] tvarAlt)
  { mrStatics = [LM.StaticEntry tvarStaticKey "static"]
  , mrInventory = [tvarEntryKey, tvarStaticKey]
  }

tvarNewOp :: FinishedOp
tvarNewOp = FInvokeStatic "ghcjvm.rts.Stm" "newTVar" "(Ljava/lang/Object;)Lghcjvm/rts/TVar;"

-- | The newTVar block mints the @TVar@ from the con-static @statics@
-- window, publishes it to @Fiber.r[0]@ through one bounded reference
-- local, and returns @Abi.RETURN@.
tvarExpectedCode :: [FinishedOp]
tvarExpectedCode =
  [ FLabel "b32"
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , tvarNewOp
  , FStoreRef 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 2
  , FArrayStore
  , FLdcInt 2
  , FIReturn
  ]

tvarExpected :: FinishedMethod
tvarExpected = FinishedMethod tvarEntryKey owner "b32" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 3 [MethodInfo 32 Function "b32" 1 0 0 0 0 False] tvarExpectedCode

newTVarPositive :: IO Bool
newTVarPositive = do
  shapeOk <- assert "newTVar source shape selects the entry" (newTVarAppShape tvarDoc tvarEntryKey)
  factsOk <- case newTVarAppFacts tvarDoc tvarEntryKey of
    Just shape -> assert "newTVar facts carry entry, initial and binder"
      (shape == NewTVarAppShape tvarEntryKey skelStaticIdent dsIdent)
    Nothing -> assert "newTVar facts recognize the entry" False
  crossOk <- and <$> sequence
    [ assert "newTVar shape does not claim an unknown identity"
        (not (newTVarAppShape tvarDoc otherKey))
    , assert "catchRetry diagnosis refuses the newTVar body"
        (isLeft (catchRetryAppDiagnosis tvarDoc tvarEntryKey))
    , assert "atomically diagnosis refuses the newTVar body"
        (isLeft (atomicallyAppDiagnosis tvarDoc tvarEntryKey))
    , assert "readTVarIO diagnosis refuses the newTVar scrutinee"
        (readTVarIOAppDiagnosis tvarDoc tvarEntryKey
          == Left "stm readTVarIO# scrutinee names a different primop: newTVar#")
    ]
  case lowerNewTVarAppMethod tvarDoc tvarReq tvarAlt of
    Left err -> assert ("newTVar lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "newTVar emits the exact expected method field-for-field" (method == tvarExpected)
      , assert "newTVar mints through the Stm.newTVar triple" (tvarNewOp `elem` fmCode method)
      , assert "newTVar reads the module statics window once"
          (length [() | FGetField _ "statics" _ <- fmCode method] == 1)
      , assert "newTVar mints no Pap window" (countInfosLoads (fmCode method) == 0)
      , assert "newTVar performs no frame install"
          (not (any isFrameInstall (fmCode method)))
      , assert "newTVar publishes the TVar to Fiber.r[0] and returns Abi.RETURN"
          (drop (length (fmCode method) - 7) (fmCode method)
            == [ FLoadRef 1
               , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
               , FLdcInt 0
               , FLoadRef 2
               , FArrayStore
               , FLdcInt 2
               , FIReturn ])
      , assert "newTVar join re-derives the minted method"
          (checkStmAppJoin tvarDoc tvarReq tvarAlt method == Right ())
      , assert "newTVar join refuses a method with the mint removed"
          (isLeft (checkStmAppJoin tvarDoc tvarReq tvarAlt (method { fmCode = filter (/= tvarNewOp) (fmCode method) })))
      , assert "newTVar join refuses an altered mint triple"
          (isLeft (checkStmAppJoin tvarDoc tvarReq tvarAlt (method { fmCode = map alterMint (fmCode method) })))
      , assert "newTVar join refuses a missing statics row"
          (isLeft (checkStmAppJoin tvarDoc (tvarReq { mrStatics = [] }) tvarAlt method))
      , pure shapeOk
      , pure factsOk
      , pure crossOk
      ]
  where
    isFrameInstall (FInvokeStatic o n _) = n == "push" && o `elem`
      ["ghcjvm.rts.CatchRetryFrame", "ghcjvm.rts.CatchStmFrame", "ghcjvm.rts.AtomicallyFrame"]
    isFrameInstall _ = False
    alterMint op
      | op == tvarNewOp = FInvokeStatic "ghcjvm.rts.Stm" "readTVarIO" "(Lghcjvm/rts/TVar;)Ljava/lang/Object;"
      | otherwise = op

onTvarRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onTvarRhs f = onTopRhs f "wnew"

tvarMkOpBody :: [AstArg] -> [AstRep] -> AstExpr
tvarMkOpBody args reps = AstOp (PrimOp "newTVar#") args reps Nothing

newTVarRefusals :: IO Bool
newTVarRefusals = and <$> sequence
  [ assert "wrong full entry identity refuses"
      (not (newTVarAppShape tvarDoc otherKey))
  , assert "missing entry refuses"
      (newTVarAppDiagnosis (dropTop "wnew" tvarDoc) tvarEntryKey
        == Left "stm newTVar# entry is missing from the source document")
  , assert "recursive group refuses"
      (newTVarAppDiagnosis (setRecTop "wnew" True tvarDoc) tvarEntryKey
        == Left "stm newTVar# source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (newTVarAppDiagnosis (dupTop "wnew" tvarDoc) tvarEntryKey))
  , assert "non-reentrant closure refuses"
      (not (newTVarAppShape (onTvarRhs (setUpdate "updatable") tvarDoc) tvarEntryKey))
  , assert "non-lifted entry binder refuses"
      (not (newTVarAppShape (onTopBinder (setBinderReps []) "wnew" tvarDoc) tvarEntryKey))
  , assert "application body refuses"
      (newTVarAppDiagnosis (onTvarRhs (setBody (AstApp skelContIdent [])) tvarDoc) tvarEntryKey
        == Left "stm newTVar# skeleton is not a case")
  , assert "different scrutinee primop refuses"
      (newTVarAppDiagnosis (onTvarRhs (setScrut (AstOp (PrimOp "atomically#") [AstVar skelActionIdent, AstVar voidPrim] [lifted] Nothing)) tvarDoc) tvarEntryKey
        == Left "stm newTVar# scrutinee names a different primop: atomically#")
  , assert "three operands refuse"
      (newTVarAppDiagnosis (onTvarRhs (setScrut (tvarMkOpBody [AstVar skelStaticIdent, AstVar voidPrim, AstVar voidPrim] [unlifted])) tvarDoc) tvarEntryKey
        == Left "stm newTVar# application does not take exactly two operands")
  , assert "local initial value refuses"
      (newTVarAppDiagnosis (onTvarRhs (setScrut (tvarMkOpBody [AstVar voidIdent, AstVar voidPrim] [unlifted])) tvarDoc) tvarEntryKey
        == Left "stm newTVar# initial value is not an owned static")
  , assert "unowned global initial proves but refuses lowering with a precise message"
      (lowerNewTVarAppMethod (onTvarRhs (setScrut (tvarMkOpBody [AstVar ghostIdent, AstVar voidPrim] [unlifted])) tvarDoc) tvarReq tvarAlt
        == Left "stm newTVar# initial value is not a top-level con-static binding")
  , assert "non-con-static initial proves but refuses lowering with a precise message"
      (lowerNewTVarAppMethod closureInitDoc tvarReq tvarAlt
        == Left "stm newTVar# initial value is not a top-level con-static binding")
  , assert "local void token refuses"
      (newTVarAppDiagnosis (onTvarRhs (setScrut (tvarMkOpBody [AstVar skelStaticIdent, AstVar voidIdent] [unlifted])) tvarDoc) tvarEntryKey
        == Left "stm newTVar# void token is not the erased void#")
  , assert "non-unlifted scrutinee result refuses"
      (newTVarAppDiagnosis (onTvarRhs (setScrut (tvarMkOpBody [AstVar skelStaticIdent, AstVar voidPrim] [lifted])) tvarDoc) tvarEntryKey
        == Left "stm newTVar# result is not unlifted")
  , assert "non-unlifted case binder refuses"
      (newTVarAppDiagnosis (onTvarRhs (setCaseBinder (AstBinder dsIdent [lifted] Nothing)) tvarDoc) tvarEntryKey
        == Left "stm newTVar# binder is not an unlifted local")
  ]
  where
    closureInitDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder tvarEntryIdent [lifted] (Just True))
          (setScrut (tvarMkOpBody [AstVar skelContIdent, AstVar voidPrim] [unlifted]) tvarRhs)]
      , AstBindGroup False [AstBind (AstBinder skelStaticIdent [lifted] (Just True)) tvarStaticRhs]
      , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
      ] [] [] []

newTVarRequestRefusals :: IO Bool
newTVarRequestRefusals = and <$> sequence
  [ assert "non-plain alternative refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq caseTvarAlt))
  , assert "module mismatch refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrModule = "Other" }) tvarAlt))
  , assert "empty hashes refuse"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrDocHash = "", mrSrcHash = "" }) tvarAlt))
  , assert "inventory gap refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrInventory = filter (/= tvarEntryKey) (mrInventory tvarReq) }) tvarAlt))
  , assert "block entry gap refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrBlockEntries = [] }) tvarAlt))
  , assert "alternative gap refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrBodyAlts = [] }) tvarAlt))
  , assert "label mismatch refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq (tvarAlt { rbaLabel = 33 })))
  , assert "info index mismatch refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq (tvarAlt { rbaInfoIndex = 31 })))
  , assert "arity mismatch refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq (tvarAlt { rbaArity = 2, rbaArgSpells = ["void", "void"] })))
  , assert "spell mismatch refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq (tvarAlt { rbaArgSpells = ["lifted"] })))
  , assert "result mismatch refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq (tvarAlt { rbaResultReps = ["lifted"] })))
  , assert "operand refs refuse"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq (tvarAlt { rbaRefs = [tvarStaticKey] })))
  , assert "captures refuse"
      (isLeft (lowerNewTVarAppMethod tvarDoc tvarReq (tvarAlt { rbaCaptures = [tvarStaticKey] })))
  , assert "missing entry row refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrBindings = [] }) tvarAlt))
  , assert "missing con-static slot refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrStatics = [] }) tvarAlt))
  , assert "wrong-lifetime con-static row refuses"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrStatics = [LM.StaticEntry tvarStaticKey "caf"] }) tvarAlt))
  , assert "duplicate con-static rows refuse"
      (isLeft (lowerNewTVarAppMethod tvarDoc (tvarReq { mrStatics = mrStatics tvarReq ++ [LM.StaticEntry tvarStaticKey "static"] }) tvarAlt))
  ]
  where
    caseTvarAlt = RefCaseBodyAlt tvarEntryKey 32 Function 1 32 [] [] ["void"] ["unlifted"] []

-- --------------------------------------- readTVarIO# building block

-- | A minimal @readTVarIO#@ block: the transact-worker shape with one
-- unlifted @tv@ formal plus the erased @VOID@ token, casing on
-- @readTVarIO#@ over the entry @tv@ formal itself.
tioEntryIdent :: AstIdent
tioEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wread" Nothing (Just 0)

tioEntryKey :: LM.Identity
tioEntryKey = LM.Identity "binding" "test-unit" "Worker" "wread" "v" (Just 0) Nothing

tioRhs :: AstRhs
tioRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder skelTvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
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

-- | The readTVarIO entry keeps no operand refs: the @TVar@ rides
-- @Fiber.r[0]@ and the lifted result is published back to @r[0]@.
tioAlt :: RefBodyAlt
tioAlt = RefBodyAlt tioEntryKey 33 Function 2 33 [] [] ["unlifted", "void"] ["lifted"]

tioReq :: ModuleRequest
tioReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [tioEntryKey] Nothing [] [] [] [] []
  [ModuleBinding tioEntryKey LM.KindFunction (Just 33) (Just 2)
    (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
    (Just (BodyInfo "b33.info" ["unlifted", "void"] [] Nothing))]
  [tioEntryKey] [] [] [tioAlt]

tioReadOp :: FinishedOp
tioReadOp = FInvokeStatic "ghcjvm.rts.Stm" "readTVarIO" "(Lghcjvm/rts/TVar;)Ljava/lang/Object;"

-- | The readTVarIO block stages the incoming @TVar@ from @r[0]@
-- through @checkcast TVar@, observes it, publishes the lifted result
-- back to @Fiber.r[0]@ through one bounded reference local, and
-- returns @Abi.RETURN@.
tioExpectedCode :: [FinishedOp]
tioExpectedCode =
  [ FLabel "b33"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FCheckCast "ghcjvm.rts.TVar"
  , FStoreRef 2
  , FLoadRef 2
  , tioReadOp
  , FStoreRef 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 2
  , FArrayStore
  , FLdcInt 2
  , FIReturn
  ]

tioExpected :: FinishedMethod
tioExpected = FinishedMethod tioEntryKey owner "b33" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 3 [MethodInfo 33 Function "b33" 2 0 1 0 0 False] tioExpectedCode

readTVarIOPositive :: IO Bool
readTVarIOPositive = do
  shapeOk <- assert "readTVarIO source shape selects the entry" (readTVarIOAppShape tioDoc tioEntryKey)
  factsOk <- case readTVarIOAppFacts tioDoc tioEntryKey of
    Just shape -> assert "readTVarIO facts carry entry, TVar and binder"
      (shape == ReadTVarIOAppShape tioEntryKey skelTvIdent dsIdent)
    Nothing -> assert "readTVarIO facts recognize the entry" False
  crossOk <- and <$> sequence
    [ assert "readTVarIO shape does not claim an unknown identity"
        (not (readTVarIOAppShape tioDoc otherKey))
    , assert "catchRetry diagnosis refuses the readTVarIO body"
        (isLeft (catchRetryAppDiagnosis tioDoc tioEntryKey))
    , assert "atomically diagnosis refuses the readTVarIO body"
        (isLeft (atomicallyAppDiagnosis tioDoc tioEntryKey))
    , assert "newTVar diagnosis refuses the readTVarIO scrutinee"
        (newTVarAppDiagnosis tioDoc tioEntryKey
          == Left "stm newTVar# scrutinee names a different primop: readTVarIO#")
    ]
  case lowerReadTVarIOAppMethod tioDoc tioReq tioAlt of
    Left err -> assert ("readTVarIO lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "readTVarIO emits the exact expected method field-for-field" (method == tioExpected)
      , assert "readTVarIO observes through the Stm.readTVarIO triple" (tioReadOp `elem` fmCode method)
      , assert "readTVarIO stages the TVar through the exact checkcast feed"
          (take 6 (fmCode method)
            == [ FLabel "b33"
               , FLoadRef 1
               , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
               , FLdcInt 0
               , FArrayLoad
               , FCheckCast "ghcjvm.rts.TVar" ])
      , assert "readTVarIO mints no Pap window" (countInfosLoads (fmCode method) == 0)
      , assert "readTVarIO performs no frame install"
          (not (any isFrameInstall (fmCode method)))
      , assert "readTVarIO publishes the result to Fiber.r[0] and returns Abi.RETURN"
          (drop (length (fmCode method) - 7) (fmCode method)
            == [ FLoadRef 1
               , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
               , FLdcInt 0
               , FLoadRef 2
               , FArrayStore
               , FLdcInt 2
               , FIReturn ])
      , assert "readTVarIO join re-derives the minted method"
          (checkStmAppJoin tioDoc tioReq tioAlt method == Right ())
      , assert "readTVarIO join refuses a method with the observe removed"
          (isLeft (checkStmAppJoin tioDoc tioReq tioAlt (method { fmCode = filter (/= tioReadOp) (fmCode method) })))
      , assert "readTVarIO join refuses an altered observe triple"
          (isLeft (checkStmAppJoin tioDoc tioReq tioAlt (method { fmCode = map alterRead (fmCode method) })))
      , assert "readTVarIO join refuses a malformed bank slot"
          (isLeft (checkStmAppJoin tioDoc tioReq tioAlt (method { fmCode = map alterSlot (fmCode method) })))
      , pure shapeOk
      , pure factsOk
      , pure crossOk
      ]
  where
    isFrameInstall (FInvokeStatic o n _) = n == "push" && o `elem`
      ["ghcjvm.rts.CatchRetryFrame", "ghcjvm.rts.CatchStmFrame", "ghcjvm.rts.AtomicallyFrame"]
    isFrameInstall _ = False
    alterRead op
      | op == tioReadOp = FInvokeStatic "ghcjvm.rts.Stm" "newTVar" "(Ljava/lang/Object;)Lghcjvm/rts/TVar;"
      | otherwise = op
    alterSlot (FStoreRef 2) = FStoreRef 3
    alterSlot op = op

onTioRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onTioRhs f = onTopRhs f "wread"

tioMkOpBody :: [AstArg] -> [AstRep] -> AstExpr
tioMkOpBody args reps = AstOp (PrimOp "readTVarIO#") args reps Nothing

-- | A non-formal-TVar entry: the @tv@ formal is a different local, so
-- the observed @TVar@ only exists mid-entry and lowering stays
-- fail-closed with the owed message.
tioFreeTvIdent :: AstIdent
tioFreeTvIdent = AstIdent BindingEntity Nothing Nothing "v" "stv2" Nothing (Just 0)

tioFreeRhs :: AstRhs
tioFreeRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tioFreeTvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstCase
    (AstOp (PrimOp "readTVarIO#") [AstVar skelTvIdent, AstVar voidPrim] [lifted] Nothing)
    (AstBinder dsIdent [lifted] Nothing) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [lifted] Nothing] (AstApp skelContIdent [])])
  (Just [lifted]) Nothing

tioFreeDoc :: AstDoc
tioFreeDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder tioEntryIdent [lifted] (Just True)) tioFreeRhs]
  , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
  ] [] [] []

tioFreeAlt :: RefBodyAlt
tioFreeAlt = RefBodyAlt tioEntryKey 35 Function 2 35 [] [] ["unlifted", "void"] ["lifted"]

readTVarIORefusals :: IO Bool
readTVarIORefusals = and <$> sequence
  [ assert "wrong full entry identity refuses"
      (not (readTVarIOAppShape tioDoc otherKey))
  , assert "missing entry refuses"
      (readTVarIOAppDiagnosis (dropTop "wread" tioDoc) tioEntryKey
        == Left "stm readTVarIO# entry is missing from the source document")
  , assert "recursive group refuses"
      (readTVarIOAppDiagnosis (setRecTop "wread" True tioDoc) tioEntryKey
        == Left "stm readTVarIO# source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (readTVarIOAppDiagnosis (dupTop "wread" tioDoc) tioEntryKey))
  , assert "non-reentrant closure refuses"
      (not (readTVarIOAppShape (onTioRhs (setUpdate "updatable") tioDoc) tioEntryKey))
  , assert "non-lifted entry binder refuses"
      (not (readTVarIOAppShape (onTopBinder (setBinderReps []) "wread" tioDoc) tioEntryKey))
  , assert "application body refuses"
      (readTVarIOAppDiagnosis (onTioRhs (setBody (AstApp skelContIdent [])) tioDoc) tioEntryKey
        == Left "stm readTVarIO# skeleton is not a case")
  , assert "different scrutinee primop refuses"
      (readTVarIOAppDiagnosis (onTioRhs (setScrut (AstOp (PrimOp "newTVar#") [AstVar skelStaticIdent, AstVar voidPrim] [unlifted] Nothing)) tioDoc) tioEntryKey
        == Left "stm readTVarIO# scrutinee names a different primop: newTVar#")
  , assert "three operands refuse"
      (readTVarIOAppDiagnosis (onTioRhs (setScrut (tioMkOpBody [AstVar skelTvIdent, AstVar voidPrim, AstVar voidPrim] [lifted])) tioDoc) tioEntryKey
        == Left "stm readTVarIO# application does not take exactly two operands")
  , assert "global TVar refuses"
      (readTVarIOAppDiagnosis (onTioRhs (setScrut (tioMkOpBody [AstVar skelActionIdent, AstVar voidPrim] [lifted])) tioDoc) tioEntryKey
        == Left "stm readTVarIO# TVar is not a local")
  , assert "local void token refuses"
      (readTVarIOAppDiagnosis (onTioRhs (setScrut (tioMkOpBody [AstVar skelTvIdent, AstVar voidIdent] [lifted])) tioDoc) tioEntryKey
        == Left "stm readTVarIO# void token is not the erased void#")
  , assert "non-lifted scrutinee result refuses"
      (readTVarIOAppDiagnosis (onTioRhs (setScrut (tioMkOpBody [AstVar skelTvIdent, AstVar voidPrim] [unlifted])) tioDoc) tioEntryKey
        == Left "stm readTVarIO# result is not lifted")
  , assert "non-lifted case binder refuses"
      (readTVarIOAppDiagnosis (onTioRhs (setCaseBinder (AstBinder dsIdent [unlifted] Nothing)) tioDoc) tioEntryKey
        == Left "stm readTVarIO# binder is not a lifted local")
  , assert "void-only formals refuse lowering with a precise message"
      (lowerReadTVarIOAppMethod voidOnlyDoc tioVoidReq tioVoidAlt
        == Left "stm readTVarIO# entry does not take one unlifted tv plus one erased void formal")
  , case readTVarIOAppDiagnosis tioFreeDoc tioEntryKey of
      Right shape -> assert "non-formal TVar proves but stays fail-closed with the owed message"
        (lowerReadTVarIOAppMethod tioFreeDoc tioFreeReq tioFreeAlt
          == Left (owedReadTVarIOMessage shape))
      Left err -> assert ("non-formal TVar proof refused: " ++ err) False
  ]
  where
    voidOnlyRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
      (AstCase
        (AstOp (PrimOp "readTVarIO#") [AstVar skelTvIdent, AstVar voidPrim] [lifted] Nothing)
        (AstBinder dsIdent [lifted] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [AstBinder ipvIdent [lifted] Nothing] (AstApp skelContIdent [])])
      (Just [lifted]) Nothing
    voidOnlyDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder tioEntryIdent [lifted] (Just True)) voidOnlyRhs]
      , AstBindGroup False [AstBind (AstBinder skelContIdent [lifted] (Just True)) trivialRhs]
      ] [] [] []
    tioVoidAlt = RefBodyAlt tioEntryKey 36 Function 1 36 [] [] ["void"] ["lifted"]
    tioVoidReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [tioEntryKey] Nothing [] [] [] [] []
      [ModuleBinding tioEntryKey LM.KindFunction (Just 36) (Just 1)
        (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b36.info" ["void"] [] Nothing))]
      [tioEntryKey] [] [] [tioVoidAlt]
    tioFreeReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [tioEntryKey] Nothing [] [] [] [] []
      [ModuleBinding tioEntryKey LM.KindFunction (Just 35) (Just 2)
        (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b35.info" ["unlifted", "void"] [] Nothing))]
      [tioEntryKey] [] [] [tioFreeAlt]

readTVarIORequestRefusals :: IO Bool
readTVarIORequestRefusals = and <$> sequence
  [ assert "non-plain alternative refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq caseTioAlt))
  , assert "module mismatch refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrModule = "Other" }) tioAlt))
  , assert "empty hashes refuse"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrDocHash = "", mrSrcHash = "" }) tioAlt))
  , assert "inventory gap refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrInventory = filter (/= tioEntryKey) (mrInventory tioReq) }) tioAlt))
  , assert "block entry gap refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrBlockEntries = [] }) tioAlt))
  , assert "alternative gap refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrBodyAlts = [] }) tioAlt))
  , assert "label mismatch refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq (tioAlt { rbaLabel = 34 })))
  , assert "info index mismatch refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq (tioAlt { rbaInfoIndex = 32 })))
  , assert "arity mismatch refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq (tioAlt { rbaArity = 1, rbaArgSpells = ["void"] })))
  , assert "spell mismatch refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq (tioAlt { rbaArgSpells = ["lifted", "void"] })))
  , assert "result mismatch refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq (tioAlt { rbaResultReps = ["int"] })))
  , assert "operand refs refuse"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq (tioAlt { rbaRefs = [tioEntryKey] })))
  , assert "captures refuse"
      (isLeft (lowerReadTVarIOAppMethod tioDoc tioReq (tioAlt { rbaCaptures = [tioEntryKey] })))
  , assert "missing entry row refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrBindings = [] }) tioAlt))
  , assert "non-function entry row refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrBindings = [tioEntryBinding { mbKind = LM.KindCaf }] }) tioAlt))
  , assert "missing entry metadata refuses"
      (isLeft (lowerReadTVarIOAppMethod tioDoc (tioReq { mrBindings = [tioEntryBinding { mbInfo = Nothing }] }) tioAlt))
  ]
  where
    tioEntryBinding = ModuleBinding tioEntryKey LM.KindFunction (Just 33) (Just 2)
      (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b33.info" ["unlifted", "void"] [] Nothing))
    caseTioAlt = RefCaseBodyAlt tioEntryKey 33 Function 2 33 [] [] ["unlifted", "void"] ["lifted"] []

skelReq :: AstDoc -> LM.Identity -> Integer -> [String] -> RefBodyAlt -> ModuleRequest
skelReq _ key label spells alt = ModuleRequest "test-unit" "Worker"
  (replicate 64 'a') (replicate 64 'b') [key] Nothing [] [] [] [] []
  [ModuleBinding key LM.KindFunction (Just label) (Just 1)
    (Just ["void"]) (Just spells) Nothing Nothing [] Nothing
    (Just (BodyInfo ("b" ++ show label ++ ".info") ["void"] [] Nothing))]
  [key] [] [] [alt]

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
  [ assert "join refuses a method for an unwitnessed sat alternative"
      (isLeft (checkStmAppJoin satDoc satJoinReq satAlt expected))
  , assert "join refuses a method for an unwitnessed alternative"
      (isLeft (checkStmAppJoin doc request appAlt { rbaLabel = 12, rbaInfoIndex = 12 } expected))
  , assert "join refuses a foreign-owner method"
      (isLeft (checkStmAppJoin doc request appAlt (expected { fmOwner = "hs/test-unit/Other" })))
  , assert "join re-derives the direct catchSTM lane"
      (checkStmAppJoin dirDoc dirRequest dirAlt dirExpected == Right ())
  , assert "join re-derives the sat catchSTM lane"
      (checkStmAppJoin satDoc satFullReq satFullAlt satExpected == Right ())
  , assert "join re-derives the atomically lane"
      (checkStmAppJoin atomicDoc atomicReq atomicAlt atomicExpected == Right ())
  , assert "join re-derives the newTVar lane"
      (checkStmAppJoin tvarDoc tvarReq tvarAlt tvarExpected == Right ())
  , assert "join re-derives the readTVarIO lane"
      (checkStmAppJoin tioDoc tioReq tioAlt tioExpected == Right ())
  , assert "join refuses a cross-lane supplied method"
      (isLeft (checkStmAppJoin atomicDoc atomicReq atomicAlt tvarExpected))
  , assert "join refuses a method for an owed sat-action atomically entry"
      (isLeft (checkStmAppJoin satAtomDoc satAtomJoinReq satAtomAlt atomicExpected))
  , assert "join refuses a method for an owed non-formal readTVarIO entry"
      (isLeft (checkStmAppJoin tioFreeDoc tioFreeJoinReq tioFreeAlt tioExpected))
  ]
  where
    satJoinReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [satEntryKey] Nothing [] [] [] [] []
      [ModuleBinding satEntryKey LM.KindFunction (Just 21) (Just 2)
        (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b21.info" ["unlifted", "void"] [] Nothing))]
      [satEntryKey] [] [] [satAlt]
    satAtomJoinReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [satAtomEntryKey] Nothing [] [] [] [] []
      [ModuleBinding satAtomEntryKey LM.KindFunction (Just 34) (Just 1)
        (Just ["void"]) (Just ["int"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b34.info" ["void"] [] Nothing))]
      [satAtomEntryKey] [] [] [satAtomAlt]
    tioFreeJoinReq = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
      [tioEntryKey] Nothing [] [] [] [] []
      [ModuleBinding tioEntryKey LM.KindFunction (Just 35) (Just 2)
        (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
        (Just (BodyInfo "b35.info" ["unlifted", "void"] [] Nothing))]
      [tioEntryKey] [] [] [tioFreeAlt]
