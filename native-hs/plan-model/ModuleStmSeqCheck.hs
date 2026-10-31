-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the STM terminal-worker family: a write-then-raise
-- worker (a @writeTVar#@ unit case continuing into a nullary raise CAF),
-- a nullary raise CAF over a con-static payload, and a nullary retry
-- worker, each minted as its exact one-method tail.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@ capture
-- (@-O1@): binder representations, @dont-care@\/@caf@ cost centres,
-- @(##)@\/@I#@ constructor identities, @writeTVar#@\/@raise#@\/@retry#@
-- primop names, the global @void#@ token, and the absent @dead_end@ on
-- the raise CAF. The positives pin recognition facts, the exact emitted
-- op lists, the closed lane infos and the join re-derivation; the
-- refusal table pins the first deviation of every non-member shape.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function, Thunk)
  , MethodInfo (MethodInfo, miFormalArity, miIncomingR, miKind)
  )
import Jstg.Ast
  ( AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (AstApp, AstCase, AstCon, AstOp)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astItems
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmSeq

main :: IO ()
main = do
  ok <- and <$> sequence [positiveWrite, positiveWriteValue, positiveWriteValueIndependent, positiveRaise, positiveRetry, refusals, refusalsWriteValue, refusalsRaise, refusalsRetry, refusalsRequest, refusalsRequestWriteValue, forwarderWriteValue, joins]
  unless ok (hPutStrLn stderr "ModuleStmSeqCheck: FAILED" >> ioError (userError "stm-seq checks failed"))
  putStrLn "ModuleStmSeqCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

-- | Reference-bank reads in generated code: @FGetField Fiber r@ loads.
-- A two-formal tail with an erased @VOID@ second formal must read
-- exactly one bank slot. A REF-only application therefore cannot
-- satisfy the declared arity 2 and stays a PAP at any conforming
-- @Apply@ caller; only REF+VOID completes the write-then-force tail.
countReads :: [FinishedOp] -> Int
countReads code = length [() | FGetField "ghcjvm.rts.Fiber" "r" _ <- code]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

lifted :: AstRep
lifted = AstRep "lifted"

unlifted :: AstRep
unlifted = AstRep "unlifted"

-- ---------------------------------------------------------- fixture names

writeIdent :: AstIdent
writeIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "discardBody" Nothing (Just 0)

writeKey :: LM.Identity
writeKey = LM.Identity "binding" "test-unit" "Worker" "discardBody" "v" (Just 0) Nothing

writeValIdent :: AstIdent
writeValIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "lvlWrite" Nothing (Just 4)

writeValKey :: LM.Identity
writeValKey = LM.Identity "binding" "test-unit" "Worker" "lvlWrite" "v" (Just 4) Nothing

raiseIdent :: AstIdent
raiseIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "raiseCaf" Nothing (Just 3)

raiseKey :: LM.Identity
raiseKey = LM.Identity "binding" "test-unit" "Worker" "raiseCaf" "v" (Just 3) Nothing

raisePayIdent :: AstIdent
raisePayIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "lvlRaise" Nothing (Just 2)

raisePayKey :: LM.Identity
raisePayKey = LM.Identity "binding" "test-unit" "Worker" "lvlRaise" "v" (Just 2) Nothing

retryIdent :: AstIdent
retryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "retryBody" Nothing (Just 9)

retryKey :: LM.Identity
retryKey = LM.Identity "binding" "test-unit" "Worker" "retryBody" "v" (Just 9) Nothing

tvIdent :: AstIdent
tvIdent = AstIdent BindingEntity Nothing Nothing "v" "tv" Nothing (Just 0)

voidIdent :: AstIdent
voidIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

caseIdent :: AstIdent
caseIdent = AstIdent BindingEntity Nothing Nothing "v" "s1" Nothing (Just 0)

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

unitCon :: AstIdent
unitCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

otherIdent :: AstIdent
otherIdent = AstIdent BindingEntity Nothing Nothing "v" "other" Nothing (Just 11)

-- ---------------------------------------------------------------- fixtures

writeScrut :: AstExpr
writeScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar writeValIdent, AstVar voidPrim] [] Nothing

writeCont :: AstExpr
writeCont = AstApp raiseIdent []

writeBody :: AstExpr
writeBody = AstCase writeScrut (AstBinder caseIdent [] Nothing) (MultiAlt 0)
  [AstAlt (DataAlt unitCon) [] writeCont]

writeRhs :: AstRhs
writeRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  writeBody (Just [lifted]) (Just True)

writeValRhs :: AstRhs
writeValRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "99")] Nothing

raiseRhs :: AstRhs
raiseRhs = AstClosure "updatable" "caf" [] []
  (AstOp (PrimOp "raise#") [AstVar raisePayIdent] [lifted] Nothing)
  (Just [lifted]) Nothing

raisePayRhs :: AstRhs
raisePayRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "42")] Nothing

retryRhs :: AstRhs
retryRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstOp (PrimOp "retry#") [AstVar voidPrim] [lifted] Nothing)
  (Just [lifted]) (Just True)

doc :: AstDoc
doc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder writeIdent [lifted] (Just True)) writeRhs]
  , AstBindGroup False [AstBind (AstBinder writeValIdent [lifted] (Just True)) writeValRhs]
  , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
  , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
  , AstBindGroup False [AstBind (AstBinder retryIdent [lifted] (Just True)) retryRhs]
  ] [] [] []

writeAlt :: RefBodyAlt
writeAlt = RefBodyAlt writeKey 7 Function 2 7 [] [] ["unlifted","void"] ["lifted"]

raiseAlt :: RefBodyAlt
raiseAlt = RefBodyAlt raiseKey 3 Thunk 0 3 [] [] [] ["lifted"]

retryAlt :: RefBodyAlt
retryAlt = RefBodyAlt retryKey 9 Function 1 9 [] [] ["void"] ["lifted"]

writeBinding :: ModuleBinding
writeBinding = ModuleBinding writeKey LM.KindFunction (Just 7) (Just 2)
  (Just ["unlifted","void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
  (Just (BodyInfo "b7.info" ["unlifted","void"] [] Nothing))

raiseBinding :: ModuleBinding
raiseBinding = ModuleBinding raiseKey LM.KindCaf (Just 3) Nothing
  Nothing (Just ["lifted"]) Nothing Nothing [] Nothing
  (Just (BodyInfo "b3.info" [] [] Nothing))

retryBinding :: ModuleBinding
retryBinding = ModuleBinding retryKey LM.KindFunction (Just 9) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
  (Just (BodyInfo "b9.info" ["void"] [] Nothing))

request :: ModuleRequest
request = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [writeKey, writeValKey, raiseKey, raisePayKey, retryKey] Nothing
  [] [LM.StaticEntry writeValKey "static", LM.StaticEntry raisePayKey "static", LM.StaticEntry raiseKey "caf"] [] [] []
  [writeBinding, raiseBinding, retryBinding]
  [writeKey, writeValKey, raiseKey, raisePayKey, retryKey] [] []
  [writeAlt, raiseAlt, retryAlt]

owner :: String
owner = "hs/test-unit/Worker"

expectedWriteCode :: [FinishedOp]
expectedWriteCode =
  [ FLabel "b7"
  , FLoadRef 1
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FCheckCast "ghcjvm.rts.TVar"
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 2
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
  , FIReturn
  ]

expectedRaiseCode :: [FinishedOp]
expectedRaiseCode =
  [ FLabel "b3"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 1
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.RaiseOps" "raise" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
  , FIReturn
  ]

expectedRetryCode :: [FinishedOp]
expectedRetryCode =
  [ FLabel "b9"
  , FLoadRef 1
  , FInvokeStatic "ghcjvm.rts.Stm" "retry" "(Lghcjvm/rts/Fiber;)I"
  , FIReturn
  ]

expectedWrite :: FinishedMethod
expectedWrite = FinishedMethod writeKey owner "b7" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 2 [MethodInfo 7 Function "b7" 2 0 1 0 0 False] expectedWriteCode

expectedRaise :: FinishedMethod
expectedRaise = FinishedMethod raiseKey owner "b3" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 2 [MethodInfo 3 Thunk "b3" 0 0 0 0 0 False] expectedRaiseCode

expectedRetry :: FinishedMethod
expectedRetry = FinishedMethod retryKey owner "b9" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 2 [MethodInfo 9 Function "b9" 1 0 0 0 0 False] expectedRetryCode

positiveWrite :: IO Bool
positiveWrite = do
  shapeOk <- assert "write source shape selects the entry" (stmWriteSeqShape doc writeKey)
  factsOk <- case stmWriteSeqFacts doc writeKey of
    Just shape -> assert "write facts carry entry, tv, value, target and source-derived spells"
      (shape == StmWriteSeqShape writeKey tvIdent writeValKey raiseKey ["unlifted","void"])
    Nothing -> assert "write facts recognize the entry" False
  crossOk <- and <$> sequence
    [ assert "write shape does not claim the raise CAF" (not (stmWriteSeqShape doc raiseKey))
    , assert "write shape does not claim the retry worker" (not (stmWriteSeqShape doc retryKey))
    , assert "write shape does not claim the con-static value" (not (stmWriteSeqShape doc writeValKey))
    , assert "write scrut shape holds on the entry" (stmWriteSeqScrutShape doc writeKey)
    , assert "raise shape does not claim the write entry" (not (stmRaiseCafShape doc writeKey))
    , assert "retry shape does not claim the write entry" (not (stmRetryShape doc writeKey))
    ]
  diagOk <- case stmWriteSeqDiagnosis doc writeKey of
    Right shape -> assert "write diagnosis agrees with facts"
      (shape == StmWriteSeqShape writeKey tvIdent writeValKey raiseKey ["unlifted","void"])
    Left err -> assert ("write diagnosis refused: " ++ err) False
  case lowerStmWriteTailMethod doc request writeAlt of
    Left err -> assert ("write lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "write emits the exact expected method field-for-field" (method == expectedWrite)
      , assert "write owner follows the source module" (fmOwner method == owner)
      , assert "write entry info is 2-formal 0W1R" (fmInfos method == [MethodInfo 7 Function "b7" 2 0 1 0 0 False])
      , assert "write declared arity counts the erased void formal" (map miFormalArity (fmInfos method) == [2])
      , assert "write declared arity exceeds banked lanes so REF-only stays a PAP"
          (case fmInfos method of [info] -> miFormalArity info > miIncomingR info; _ -> False)
      , assert "write tail returns the apply status, not CONTINUE 0"
          (drop (length (fmCode method) - 2) (fmCode method) == [FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I", FIReturn])
      , assert "write tail forces the canonical CAF cell, never a body Info"
          (FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I" `elem` fmCode method
            && not (any isNextPut (fmCode method))
            && not (any isInfosLoad (fmCode method)))
      , assert "write tail loads the registered CAF cell slot" (FLdcInt 2 `elem` fmCode method)
      , assert "write tail reads exactly one bank slot, never the erased void"
          (countReads (fmCode method) == 1)
      , assert "write reads the con-static value slot" (FLdcInt 0 `elem` fmCode method)
      , assert "write join re-derives the minted method"
          (checkStmSeqJoin doc request writeAlt method == Right ())
      , assert "write join refuses a tampered method"
          (isLeft (checkStmSeqJoin doc request writeAlt (method { fmCode = take (length (fmCode method) - 1) (fmCode method) ++ [FLdcInt 1, FIReturn] })))
      , pure shapeOk
      , pure factsOk
      , pure crossOk
      , pure diagOk
      ]
  where
    isNextPut (FPutField "ghcjvm.rts.Fiber" "next" _) = True
    isNextPut _ = False
    isInfosLoad (FGetField _ "infos" _) = True
    isInfosLoad _ = False

positiveRaise :: IO Bool
positiveRaise = do
  shapeOk <- assert "raise source shape selects the CAF" (stmRaiseCafShape doc raiseKey)
  factsOk <- case stmRaiseCafFacts doc raiseKey of
    Just shape -> assert "raise facts carry entry and payload"
      (shape == StmRaiseCafShape raiseKey raisePayKey)
    Nothing -> assert "raise facts recognize the CAF" False
  diagOk <- case stmRaiseCafDiagnosis doc raiseKey of
    Right shape -> assert "raise diagnosis agrees with facts"
      (shape == StmRaiseCafShape raiseKey raisePayKey)
    Left err -> assert ("raise diagnosis refused: " ++ err) False
  crossOk <- and <$> sequence
    [ assert "raise shape does not claim the write entry" (not (stmRaiseCafShape doc writeKey))
    , assert "raise shape does not claim the retry worker" (not (stmRaiseCafShape doc retryKey))
    , assert "raise shape does not claim the payload" (not (stmRaiseCafShape doc raisePayKey))
    ]
  case lowerStmRaiseCafMethod doc request raiseAlt of
    Left err -> assert ("raise lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "raise emits the exact expected method field-for-field" (method == expectedRaise)
      , assert "raise entry info is a nullary Thunk" (fmInfos method == [MethodInfo 3 Thunk "b3" 0 0 0 0 0 False])
      , assert "raise declares the canonical CAF kind" (map miKind (fmInfos method) == [Thunk])
      , assert "raise loads the payload slot" (FLdcInt 1 `elem` fmCode method)
      , assert "raise join re-derives the minted method"
          (checkStmSeqJoin doc request raiseAlt method == Right ())
      , assert "raise join refuses a tampered method"
          (isLeft (checkStmSeqJoin doc request raiseAlt (method { fmCode = take (length (fmCode method) - 1) (fmCode method) ++ [FLdcInt 1, FIReturn] })))
      , pure shapeOk
      , pure factsOk
      , pure diagOk
      , pure crossOk
      ]

positiveRetry :: IO Bool
positiveRetry = do
  shapeOk <- assert "retry source shape selects the worker" (stmRetryShape doc retryKey)
  factsOk <- case stmRetryFacts doc retryKey of
    Just shape -> assert "retry facts carry the entry and source-derived spells"
      (shape == StmRetryShape retryKey ["void"])
    Nothing -> assert "retry facts recognize the worker" False
  diagOk <- case stmRetryDiagnosis doc retryKey of
    Right shape -> assert "retry diagnosis agrees with facts"
      (shape == StmRetryShape retryKey ["void"])
    Left err -> assert ("retry diagnosis refused: " ++ err) False
  crossOk <- and <$> sequence
    [ assert "retry shape does not claim the write entry" (not (stmRetryShape doc writeKey))
    , assert "retry shape does not claim the raise CAF" (not (stmRetryShape doc raiseKey))
    ]
  admissionsOk <- assert "proposed admissions name the exact RTS triples" (proposedStmAdmissions ==
    [ ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")
    , ("ghcjvm.rts.Stm", "retry", "(Lghcjvm/rts/Fiber;)I")
    ])
  case lowerStmRetryMethod doc request retryAlt of
    Left err -> assert ("retry lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "retry emits the exact expected method field-for-field" (method == expectedRetry)
      , assert "retry entry info counts the void formal at 0W0R" (fmInfos method == [MethodInfo 9 Function "b9" 1 0 0 0 0 False])
      , assert "retry declared arity counts the erased void formal" (map miFormalArity (fmInfos method) == [1])
      , assert "retry join re-derives the minted method"
          (checkStmSeqJoin doc request retryAlt method == Right ())
      , assert "retry join refuses a tampered method"
          (isLeft (checkStmSeqJoin doc request retryAlt (method { fmCode = take (length (fmCode method) - 1) (fmCode method) ++ [FLdcInt 1, FIReturn] })))
      , pure shapeOk
      , pure factsOk
      , pure diagOk
      , pure crossOk
      , pure admissionsOk
      ]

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

setCcs :: String -> AstRhs -> AstRhs
setCcs val (AstClosure update _ free args body typeReps deadEnd) =
  AstClosure update val free args body typeReps deadEnd
setCcs _ rhs = rhs

setFree :: [AstIdent] -> AstRhs -> AstRhs
setFree val (AstClosure update ccs _ args body typeReps deadEnd) =
  AstClosure update ccs val args body typeReps deadEnd
setFree _ rhs = rhs

setArgs :: [AstBinder] -> AstRhs -> AstRhs
setArgs val (AstClosure update ccs free _ body typeReps deadEnd) =
  AstClosure update ccs free val body typeReps deadEnd
setArgs _ rhs = rhs

setTypeReps :: Maybe [AstRep] -> AstRhs -> AstRhs
setTypeReps val (AstClosure update ccs free args body _ deadEnd) =
  AstClosure update ccs free args body val deadEnd
setTypeReps _ rhs = rhs

setDeadEnd :: Maybe Bool -> AstRhs -> AstRhs
setDeadEnd val (AstClosure update ccs free args body typeReps _) =
  AstClosure update ccs free args body typeReps val
setDeadEnd _ rhs = rhs

setBody :: AstExpr -> AstRhs -> AstRhs
setBody val (AstClosure update ccs free args _ typeReps deadEnd) =
  AstClosure update ccs free args val typeReps deadEnd
setBody _ rhs = rhs

setBinderReps :: [AstRep] -> AstBinder -> AstBinder
setBinderReps reps b@AstBinder{} = b { binderReps = reps }

onWriteRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onWriteRhs f = onTopRhs f "discardBody"

onRaiseRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onRaiseRhs f = onTopRhs f "raiseCaf"

onRetryRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onRetryRhs f = onTopRhs f "retryBody"

tvBinder :: AstBinder
tvBinder = AstBinder tvIdent [unlifted] Nothing

voidBinder :: AstBinder
voidBinder = AstBinder voidIdent [] Nothing

liftedBinder :: AstBinder
liftedBinder = AstBinder otherIdent [lifted] Nothing

ghostIdent :: AstIdent
ghostIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "ghost" Nothing (Just 0)

otherKey :: LM.Identity
otherKey = LM.Identity "binding" "test-unit" "Worker" "other" "v" (Just 0) Nothing

intTyIdent :: AstIdent
intTyIdent = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

mkWriteCase :: AstExpr -> AstBinder -> [AstAlt] -> AstExpr
mkWriteCase scrut binder alts = AstCase scrut binder (MultiAlt 0) alts

writeAltUnit :: AstExpr -> AstAlt
writeAltUnit cont = AstAlt (DataAlt unitCon) [] cont

refusals :: IO Bool
refusals = and <$> sequence
  [ assert "wrong full entry identity refuses"
      (not (stmWriteSeqShape doc otherKey))
  , assert "wrong entry ordinal refuses"
      (not (stmWriteSeqShape doc (LM.Identity "binding" "test-unit" "Worker" "discardBody" "v" (Just 8) Nothing)))
  , assert "missing entry refuses"
      (stmWriteSeqDiagnosis (dropTop "discardBody" doc) writeKey
        == Left "stm write-seq entry is missing from the source document")
  , assert "recursive group refuses"
      (stmWriteSeqDiagnosis (setRecTop "discardBody" True doc) writeKey
        == Left "stm write-seq source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (stmWriteSeqDiagnosis (dupTop "discardBody" doc) writeKey))
  , assert "non-reentrant closure refuses"
      (not (stmWriteSeqShape (onWriteRhs (setUpdate "updatable") doc) writeKey))
  , assert "free variables refuse"
      (not (stmWriteSeqShape (onWriteRhs (setFree [tvIdent]) doc) writeKey))
  , assert "zero formals refuse"
      (not (stmWriteSeqShape (onWriteRhs (setArgs []) doc) writeKey))
  , assert "one formal refuses"
      (not (stmWriteSeqShape (onWriteRhs (setArgs [tvBinder]) doc) writeKey))
  , assert "three formals refuse"
      (not (stmWriteSeqShape (onWriteRhs (setArgs [tvBinder, voidBinder, voidBinder]) doc) writeKey))
  , assert "lifted tv formal refuses"
      (not (stmWriteSeqShape (onWriteRhs (setArgs [liftedBinder, voidBinder]) doc) writeKey))
  , assert "non-erased second formal refuses"
      (not (stmWriteSeqShape (onWriteRhs (setArgs [tvBinder, liftedBinder]) doc) writeKey))
  , assert "non-lifted result refuses"
      (not (stmWriteSeqShape (onWriteRhs (setTypeReps (Just [AstRep "int"])) doc) writeKey))
  , assert "missing dead-end marker refuses"
      (stmWriteSeqDiagnosis (onWriteRhs (setDeadEnd Nothing) doc) writeKey
        == Left "stm write-seq entry lacks the proven dead-end marker")
  , assert "non-lifted entry binder refuses"
      (not (stmWriteSeqShape (onTopBinder (setBinderReps []) "discardBody" doc) writeKey))
  , assert "readTVar scrutinee refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase readScrut (AstBinder caseIdent [] Nothing) [writeAltUnit writeCont])) doc) writeKey))
  , assert "non-empty scrutinee result refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase writeScrutResults (AstBinder caseIdent [] Nothing) [writeAltUnit writeCont])) doc) writeKey))
  , assert "foreign tv operand refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase foreignTvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit writeCont])) doc) writeKey))
  , assert "local value operand refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase localValScrut (AstBinder caseIdent [] Nothing) [writeAltUnit writeCont])) doc) writeKey))
  , assert "closure value operand refuses"
      (stmWriteSeqDiagnosis (onWriteRhs (setBody (mkWriteCase closureValScrut (AstBinder caseIdent [] Nothing) [writeAltUnit writeCont])) doc) writeKey
        == Left "stm write-seq value is not a top-level con-static binding")
  , assert "non-void token refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase badTokScrut (AstBinder caseIdent [] Nothing) [writeAltUnit writeCont])) doc) writeKey))
  , assert "non-erased case binder refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [lifted] Nothing) [writeAltUnit writeCont])) doc) writeKey))
  , assert "non-unit alternative refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [] Nothing) [intAlt])) doc) writeKey))
  , assert "extra unit binder refuses"
      (stmWriteSeqDiagnosis (onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [] Nothing) [boundUnitAlt])) doc) writeKey
        == Left "stm write-seq unit alternative carries binders")
  , assert "two alternatives refuse"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [] Nothing) [writeAltUnit writeCont, writeAltUnit writeCont])) doc) writeKey))
  , assert "non-case body refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody writeCont) doc) writeKey))
  , assert "applied continuation refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [] Nothing) [writeAltUnit appliedCont])) doc) writeKey))
  , assert "self-recursive continuation refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [] Nothing) [writeAltUnit selfCont])) doc) writeKey))
  , assert "non-owned continuation refuses"
      (not (stmWriteSeqShape (onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [] Nothing) [writeAltUnit ghostCont])) doc) writeKey))
  , assert "value continuation keeps the scrut shape"
      (stmWriteSeqScrutShape valueContDoc writeKey)
  , assert "value continuation is not a member"
      (not (stmWriteSeqShape valueContDoc writeKey))
  , assert "value continuation defers via the scrut shape"
      (lowerStmWriteTailMethod valueContDoc request writeAlt
        == Left "stm write-seq continuation is not a proven raise CAF worker; the writeTVar# scrut shape holds but value continuations stay deferred")
  ]
  where
    readScrut = AstOp (PrimOp "readTVar#") [AstVar tvIdent, AstVar writeValIdent, AstVar voidPrim] [] Nothing
    writeScrutResults = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar writeValIdent, AstVar voidPrim] [lifted] Nothing
    foreignTvScrut = AstOp (PrimOp "writeTVar#") [AstVar otherIdent, AstVar writeValIdent, AstVar voidPrim] [] Nothing
    localValScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar otherIdent, AstVar voidPrim] [] Nothing
    closureValScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar writeIdent, AstVar voidPrim] [] Nothing
    badTokScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar writeValIdent, AstVar otherIdent] [] Nothing
    intAlt = AstAlt (DataAlt intCon) [] writeCont
    boundUnitAlt = AstAlt (DataAlt unitCon) [AstBinder otherIdent [] Nothing] writeCont
    appliedCont = AstApp raiseIdent [AstVar tvIdent]
    selfCont = AstApp writeIdent []
    ghostCont = AstApp ghostIdent []
    valueContDoc = onWriteRhs (setBody (mkWriteCase writeScrut (AstBinder caseIdent [] Nothing) [writeAltUnit valueCont])) doc
    valueCont = AstCon intCon [AstLitArg (NumberLiteral "int" "7")] []

refusalsRaise :: IO Bool
refusalsRaise = and <$> sequence
  [ assert "raise wrong identity refuses"
      (not (stmRaiseCafShape doc otherKey))
  , assert "raise missing entry refuses"
      (stmRaiseCafDiagnosis (dropTop "raiseCaf" doc) raiseKey
        == Left "stm raise-caf entry is missing from the source document")
  , assert "raise recursive group refuses"
      (not (stmRaiseCafShape (setRecTop "raiseCaf" True doc) raiseKey))
  , assert "raise duplicate entry refuses"
      (isLeft (stmRaiseCafDiagnosis (dupTop "raiseCaf" doc) raiseKey))
  , assert "raise reentrant update refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setUpdate "reentrant") doc) raiseKey))
  , assert "raise non-caf cost centre refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setCcs "dont-care") doc) raiseKey))
  , assert "raise free variables refuse"
      (not (stmRaiseCafShape (onRaiseRhs (setFree [tvIdent]) doc) raiseKey))
  , assert "raise formal refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setArgs [voidBinder]) doc) raiseKey))
  , assert "raise non-lifted result refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setTypeReps (Just [AstRep "int"])) doc) raiseKey))
  , assert "raise refuted dead-end refuses"
      (stmRaiseCafDiagnosis (onRaiseRhs (setDeadEnd (Just False)) doc) raiseKey
        == Left "stm raise-caf dead-end marker is refuted")
  , assert "raise non-lifted binder refuses"
      (not (stmRaiseCafShape (onTopBinder (setBinderReps []) "raiseCaf" doc) raiseKey))
  , assert "raise raiseIO body refuses"
      (stmRaiseCafDiagnosis (onRaiseRhs (setBody raiseIOBody) doc) raiseKey
        == Left "stm raise-caf body is not the terminal raise# primop: raiseIO#")
  , assert "raise foreign primop refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setBody plusBody) doc) raiseKey))
  , assert "raise application body refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setBody writeCont) doc) raiseKey))
  , assert "raise local payload refuses"
      (stmRaiseCafDiagnosis (onRaiseRhs (setBody localPayBody) doc) raiseKey
        == Left "stm raise-caf payload is not a top-level binding")
  , assert "raise closure payload refuses"
      (stmRaiseCafDiagnosis (onRaiseRhs (setBody closurePayBody) doc) raiseKey
        == Left "stm raise-caf payload is not a top-level con-static binding")
  , assert "raise two operands refuse"
      (not (stmRaiseCafShape (onRaiseRhs (setBody twoOpBody) doc) raiseKey))
  , assert "raise empty result refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setBody emptyResBody) doc) raiseKey))
  , assert "raise tycon result refuses"
      (not (stmRaiseCafShape (onRaiseRhs (setBody tyconResBody) doc) raiseKey))
  ]
  where
    raiseIOBody = AstOp (PrimOp "raiseIO#") [AstVar raisePayIdent] [lifted] Nothing
    plusBody = AstOp (PrimOp "plusWord#") [AstVar raisePayIdent] [lifted] Nothing
    localPayBody = AstOp (PrimOp "raise#") [AstVar otherIdent] [lifted] Nothing
    closurePayBody = AstOp (PrimOp "raise#") [AstVar writeIdent] [lifted] Nothing
    twoOpBody = AstOp (PrimOp "raise#") [AstVar raisePayIdent, AstVar voidPrim] [lifted] Nothing
    emptyResBody = AstOp (PrimOp "raise#") [AstVar raisePayIdent] [] Nothing
    tyconResBody = AstOp (PrimOp "raise#") [AstVar raisePayIdent] [lifted] (Just intTyIdent)

refusalsRetry :: IO Bool
refusalsRetry = and <$> sequence
  [ assert "retry wrong identity refuses"
      (not (stmRetryShape doc otherKey))
  , assert "retry missing entry refuses"
      (stmRetryDiagnosis (dropTop "retryBody" doc) retryKey
        == Left "stm retry entry is missing from the source document")
  , assert "retry recursive group refuses"
      (not (stmRetryShape (setRecTop "retryBody" True doc) retryKey))
  , assert "retry duplicate entry refuses"
      (isLeft (stmRetryDiagnosis (dupTop "retryBody" doc) retryKey))
  , assert "retry updatable closure refuses"
      (not (stmRetryShape (onRetryRhs (setUpdate "updatable") doc) retryKey))
  , assert "retry free variables refuse"
      (not (stmRetryShape (onRetryRhs (setFree [tvIdent]) doc) retryKey))
  , assert "retry zero formals refuse"
      (not (stmRetryShape (onRetryRhs (setArgs []) doc) retryKey))
  , assert "retry two formals refuse"
      (not (stmRetryShape (onRetryRhs (setArgs [voidBinder, voidBinder]) doc) retryKey))
  , assert "retry lifted formal refuses"
      (not (stmRetryShape (onRetryRhs (setArgs [liftedBinder]) doc) retryKey))
  , assert "retry non-lifted result refuses"
      (not (stmRetryShape (onRetryRhs (setTypeReps (Just [AstRep "int"])) doc) retryKey))
  , assert "retry missing dead-end refuses"
      (stmRetryDiagnosis (onRetryRhs (setDeadEnd Nothing) doc) retryKey
        == Left "stm retry entry lacks the proven dead-end marker")
  , assert "retry non-lifted binder refuses"
      (not (stmRetryShape (onTopBinder (setBinderReps []) "retryBody" doc) retryKey))
  , assert "retry raise body refuses"
      (stmRetryDiagnosis (onRetryRhs (setBody raiseBody) doc) retryKey
        == Left "stm retry body is not the retry# primop: raise#")
  , assert "retry con-static operand refuses"
      (stmRetryDiagnosis (onRetryRhs (setBody staticOpBody) doc) retryKey
        == Left "stm retry operand is not the void token")
  , assert "retry local operand refuses"
      (not (stmRetryShape (onRetryRhs (setBody localOpBody) doc) retryKey))
  , assert "retry two operands refuse"
      (not (stmRetryShape (onRetryRhs (setBody twoOpBody) doc) retryKey))
  , assert "retry empty result refuses"
      (not (stmRetryShape (onRetryRhs (setBody emptyResBody) doc) retryKey))
  ]
  where
    raiseBody = AstOp (PrimOp "raise#") [AstVar voidPrim] [lifted] Nothing
    staticOpBody = AstOp (PrimOp "retry#") [AstVar writeValIdent] [lifted] Nothing
    localOpBody = AstOp (PrimOp "retry#") [AstVar otherIdent] [lifted] Nothing
    twoOpBody = AstOp (PrimOp "retry#") [AstVar voidPrim, AstVar voidPrim] [lifted] Nothing
    emptyResBody = AstOp (PrimOp "retry#") [AstVar voidPrim] [] Nothing

refusalsRequest :: IO Bool
refusalsRequest = and <$> sequence
  [ assert "write request module mismatch refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrModule = "Other" }) writeAlt))
  , assert "write missing hashes refuse"
      (isLeft (lowerStmWriteTailMethod doc (request { mrDocHash = "" }) writeAlt))
  , assert "write missing inventory refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrInventory = filter (/= writeKey) (mrInventory request) }) writeAlt))
  , assert "write missing block entry refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBlockEntries = [] }) writeAlt))
  , assert "write missing body alternative refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBodyAlts = [raiseAlt, retryAlt] }) writeAlt))
  , assert "write label and index mismatch refuses"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaLabel = 8 })))
  , assert "write contradictory arity refuses"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaArity = 3 })))
  , assert "write lanes-as-arity refuses: REF-only arity 1 cannot complete the two-formal tail"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaArity = 1, rbaArgSpells = ["unlifted"] })))
  , assert "write contradictory arg spells refuse"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaArgSpells = ["lifted"] })))
  , assert "write missing void spell refuses"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaArgSpells = ["unlifted"] })))
  , assert "write contradictory result refuses"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaResultReps = ["void"] })))
  , assert "write contradictory refs refuse"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaRefs = [writeValKey] })))
  , assert "write contradictory captures refuse"
      (isLeft (lowerStmWriteTailMethod doc request (writeAlt { rbaCaptures = [writeValKey] })))
  , assert "write missing binding row refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = [raiseBinding, retryBinding] }) writeAlt))
  , assert "write duplicate binding rows refuse"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = mrBindings request ++ [writeBinding] }) writeAlt))
  , assert "write non-function binding refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = [writeBinding { mbKind = LM.KindCaf }, raiseBinding, retryBinding] }) writeAlt))
  , assert "write binding arity mismatch refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = [writeBinding { mbArity = Just 3 }, raiseBinding, retryBinding] }) writeAlt))
  , assert "write missing body metadata refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = [writeBinding { mbInfo = Nothing }, raiseBinding, retryBinding] }) writeAlt))
  , assert "write metadata formal mismatch refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = [writeBinding { mbInfo = Just (BodyInfo "b7.info" ["lifted"] [] Nothing) }, raiseBinding, retryBinding] }) writeAlt))
  , assert "write missing target row refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = [writeBinding, retryBinding] }) writeAlt))
  , assert "write non-CAF target refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrBindings = [writeBinding, raiseBinding { mbKind = LM.KindFunction }, retryBinding] }) writeAlt))
  , assert "write missing target CAF cell refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrStatics = [LM.StaticEntry writeValKey "static", LM.StaticEntry raisePayKey "static"] }) writeAlt))
  , assert "write non-CAF target cell refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrStatics = [LM.StaticEntry writeValKey "static", LM.StaticEntry raisePayKey "static", LM.StaticEntry raiseKey "static"] }) writeAlt))
  , assert "write ambiguous target CAF cells refuse"
      (isLeft (lowerStmWriteTailMethod doc (request { mrStatics = mrStatics request ++ [LM.StaticEntry raiseKey "caf"] }) writeAlt))
  , assert "write missing value slot refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrStatics = [] }) writeAlt))
  , assert "write wrong-lifetime value row refuses"
      (isLeft (lowerStmWriteTailMethod doc (request { mrStatics = [LM.StaticEntry writeValKey "caf", LM.StaticEntry raisePayKey "static"] }) writeAlt))
  , assert "write duplicate value rows refuse"
      (isLeft (lowerStmWriteTailMethod doc (request { mrStatics = mrStatics request ++ [LM.StaticEntry writeValKey "static"] }) writeAlt))
  , assert "raise missing payload slot refuses"
      (isLeft (lowerStmRaiseCafMethod doc (request { mrStatics = [LM.StaticEntry writeValKey "static"] }) raiseAlt))
  , assert "raise wrong-lifetime payload row refuses"
      (isLeft (lowerStmRaiseCafMethod doc (request { mrStatics = [LM.StaticEntry writeValKey "static", LM.StaticEntry raisePayKey "closure"] }) raiseAlt))
  , assert "raise non-CAF binding refuses"
      (isLeft (lowerStmRaiseCafMethod doc (request { mrBindings = [writeBinding, raiseBinding { mbKind = LM.KindFunction }, retryBinding] }) raiseAlt))
  , assert "raise contradictory arity refuses"
      (isLeft (lowerStmRaiseCafMethod doc request (raiseAlt { rbaArity = 1 })))
  , assert "raise function-kind alternative refuses: CAF bodies enter through the Thunk cell"
      (isLeft (lowerStmRaiseCafMethod doc request (raiseAlt { rbaKind = Function })))
  , assert "raise missing binding row refuses"
      (isLeft (lowerStmRaiseCafMethod doc (request { mrBindings = [writeBinding, retryBinding] }) raiseAlt))
  , assert "raise contradictory label refuses"
      (isLeft (lowerStmRaiseCafMethod doc request (raiseAlt { rbaLabel = 4 })))
  , assert "retry contradictory arity refuses"
      (isLeft (lowerStmRetryMethod doc request (retryAlt { rbaArity = 2 })))
  , assert "retry lanes-as-arity refuses: arity 0 drops the counted void formal"
      (isLeft (lowerStmRetryMethod doc request (retryAlt { rbaArity = 0, rbaArgSpells = [] })))
  , assert "retry binding arity mismatch refuses"
      (isLeft (lowerStmRetryMethod doc (request { mrBindings = [writeBinding, raiseBinding, retryBinding { mbArity = Just 0 }] }) retryAlt))
  , assert "retry missing binding row refuses"
      (isLeft (lowerStmRetryMethod doc (request { mrBindings = [writeBinding, raiseBinding] }) retryAlt))
  , assert "retry duplicate binding rows refuse"
      (isLeft (lowerStmRetryMethod doc (request { mrBindings = mrBindings request ++ [retryBinding] }) retryAlt))
  , assert "retry missing body metadata refuses"
      (isLeft (lowerStmRetryMethod doc (request { mrBindings = [writeBinding, raiseBinding, retryBinding { mbInfo = Nothing }] }) retryAlt))
  , assert "retry contradictory result refuses"
      (isLeft (lowerStmRetryMethod doc request (retryAlt { rbaResultReps = ["int"] })))
  ]

joins :: IO Bool
joins = and <$> sequence
  [ assert "join rejects a cross-family method"
      (checkStmSeqJoin doc request writeAlt expectedRaise
        == Left "stm-seq supplied method disagrees with the re-derived method")
  , assert "join rejects an entry outside every family"
      (isLeft (checkStmSeqJoin (dropTop "retryBody" doc) request retryAlt expectedRetry))
  , assert "write join rejects a foreign owner method"
      (isLeft (checkStmSeqJoin doc request writeAlt (expectedWrite { fmOwner = "hs/test-unit/Other" })))
  ]

-- ------------------------------------------- write-then-value fixtures
--
-- Production @$wsuccessBody@ field-for-field (capture @00f3bcc6@):
-- reentrant @[tv, void]@ formals, @writeTVar# (tv, lvl, void#)@ with
-- empty result reps, a binderless @(##)@ alternative returning the
-- inline literal @MkSolo# 7@, @type_reps ["int"]@, NO @dead_end@
-- field. The written operand is the independently chosen con-static
-- @lvl7@; the continuation carries the independently chosen signed64
-- literal inline. The tail stores it in @Fiber.w[0]@ and returns
-- @Abi.RETURN@ (2), never the payload as the status.

soloCon :: AstIdent
soloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

wvIdent :: AstIdent
wvIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "successBody" Nothing (Just 0)

wvKey :: LM.Identity
wvKey = LM.Identity "binding" "test-unit" "Worker" "successBody" "v" (Just 0) Nothing

wvValIdent :: AstIdent
wvValIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "lvl7" Nothing (Just 7)

wvValKey :: LM.Identity
wvValKey = LM.Identity "binding" "test-unit" "Worker" "lvl7" "v" (Just 7) Nothing

wvScrut :: AstExpr
wvScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar wvValIdent, AstVar voidPrim] [] Nothing

wvCont :: AstExpr
wvCont = AstCon soloCon [AstLitArg (NumberLiteral "int" "7")] []

wvBody :: AstExpr
wvBody = AstCase wvScrut (AstBinder caseIdent [] Nothing) (MultiAlt 0)
  [AstAlt (DataAlt unitCon) [] wvCont]

wvRhs :: AstRhs
wvRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  wvBody (Just [AstRep "int"]) Nothing

wvValRhs :: AstRhs
wvValRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "7")] Nothing

wvDoc :: AstDoc
wvDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder wvIdent [lifted] (Just True)) wvRhs]
  , AstBindGroup False [AstBind (AstBinder wvValIdent [lifted] (Just True)) wvValRhs]
  ] [] [] []

wvAlt :: RefBodyAlt
wvAlt = RefBodyAlt wvKey 11 Function 2 11 [] [] ["unlifted","void"] ["int"]

wvBinding :: ModuleBinding
wvBinding = ModuleBinding wvKey LM.KindFunction (Just 11) (Just 2)
  (Just ["unlifted","void"]) (Just ["int"]) Nothing Nothing [] Nothing
  (Just (BodyInfo "b11.info" ["unlifted","void"] [] Nothing))

wvRequest :: ModuleRequest
wvRequest = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [wvKey, wvValKey] Nothing
  [] [LM.StaticEntry wvValKey "static"] [] [] []
  [wvBinding]
  [wvKey, wvValKey] [] []
  [wvAlt]

expectedWvCode :: [FinishedOp]
expectedWvCode =
  [ FLabel "b11"
  , FLoadRef 1
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FCheckCast "ghcjvm.rts.TVar"
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FLdcLong 7
  , FArrayStoreLong
  , FLdcInt 2
  , FIReturn
  ]

expectedWv :: FinishedMethod
expectedWv = FinishedMethod wvKey owner "b11" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 2 [MethodInfo 11 Function "b11" 2 0 1 0 0 False] expectedWvCode

positiveWriteValue :: IO Bool
positiveWriteValue = do
  shapeOk <- assert "write-value source shape selects the entry" (stmWriteValueShape wvDoc wvKey)
  factsOk <- case stmWriteValueFacts wvDoc wvKey of
    Just shape -> assert "write-value facts carry entry, tv, value, payload and source-derived spells"
      (shape == StmWriteValueShape wvKey tvIdent wvValKey 7 ["unlifted","void"])
    Nothing -> assert "write-value facts recognize the entry" False
  crossOk <- and <$> sequence
    [ assert "write-value shape does not claim the write-seq entry" (not (stmWriteValueShape doc writeKey))
    , assert "write-value shape does not claim the raise CAF" (not (stmWriteValueShape doc raiseKey))
    , assert "write-value shape does not claim the retry worker" (not (stmWriteValueShape doc retryKey))
    , assert "write-value shape does not claim the con-static value" (not (stmWriteValueShape wvDoc wvValKey))
    , assert "write-seq shape does not claim the value worker" (not (stmWriteSeqShape wvDoc wvKey))
    , assert "raise shape does not claim the value worker" (not (stmRaiseCafShape wvDoc wvKey))
    , assert "retry shape does not claim the value worker" (not (stmRetryShape wvDoc wvKey))
    ]
  diagOk <- case stmWriteValueDiagnosis wvDoc wvKey of
    Right shape -> assert "write-value diagnosis agrees with facts"
      (shape == StmWriteValueShape wvKey tvIdent wvValKey 7 ["unlifted","void"])
    Left err -> assert ("write-value diagnosis refused: " ++ err) False
  case lowerStmWriteValueMethod wvDoc wvRequest wvAlt of
    Left err -> assert ("write-value lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "write-value emits the exact expected method field-for-field" (method == expectedWv)
      , assert "write-value owner follows the source module" (fmOwner method == owner)
      , assert "write-value entry info is 2-formal 0W1R" (fmInfos method == [MethodInfo 11 Function "b11" 2 0 1 0 0 False])
      , assert "write-value declared arity counts the erased void formal" (map miFormalArity (fmInfos method) == [2])
      , assert "write-value declared arity exceeds banked lanes so REF-only stays a PAP"
          (case fmInfos method of [info] -> miFormalArity info > miIncomingR info; _ -> False)
      , assert "write-value tail stores the payload in w[0] and returns RETURN 2, never the payload as status"
          (drop (length (fmCode method) - 8) (fmCode method) == [FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V", FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0, FLdcLong 7, FArrayStoreLong, FLdcInt 2, FIReturn])
      , assert "write-value tail forces no CAF cell and mints no value: literal only"
          (not (any isApplyInvoke (fmCode method))
            && not (any isNextPut (fmCode method))
            && not (any isInfosLoad (fmCode method)))
      , assert "write-value tail reads exactly one bank slot, never the erased void"
          (countReads (fmCode method) == 1)
      , assert "write-value reads the con-static value slot" (FLdcInt 0 `elem` fmCode method)
      , assert "write-value join re-derives the minted method"
          (checkStmSeqJoin wvDoc wvRequest wvAlt method == Right ())
      , assert "write-value join refuses a tampered method"
          (isLeft (checkStmSeqJoin wvDoc wvRequest wvAlt (method { fmCode = take (length (fmCode method) - 1) (fmCode method) ++ [FLdcInt 1, FIReturn] })))
      , pure shapeOk
      , pure factsOk
      , pure crossOk
      , pure diagOk
      ]
  where
    isApplyInvoke (FInvokeStatic "ghcjvm.rts.Apply" _ _) = True
    isApplyInvoke _ = False
    isNextPut (FPutField "ghcjvm.rts.Fiber" "next" _) = True
    isNextPut _ = False
    isInfosLoad (FGetField _ "infos" _) = True
    isInfosLoad _ = False

-- | Discriminating changed-ABI coverage: the written operand and the
-- returned literal are independent. Writes the @lvl7@ con-static while
-- returning 2^40 (plus a negative edge and a small mismatch): the TVar
-- write stays pending in the emitted code while the word result rides
-- @Fiber.w[0]@ and the dispatcher status is @Abi.RETURN@ (2).
wvDocWithLit :: String -> AstDoc
wvDocWithLit lit = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder wvIdent [lifted] (Just True)) (wvRhsWithLit lit)]
  , AstBindGroup False [AstBind (AstBinder wvValIdent [lifted] (Just True)) wvValRhs]
  ] [] [] []
  where
    wvRhsWithLit l = AstClosure "reentrant" "dont-care" []
      [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
      (AstCase wvScrut (AstBinder caseIdent [] Nothing) (MultiAlt 0)
        [AstAlt (DataAlt unitCon) [] (AstCon soloCon [AstLitArg (NumberLiteral "int" l)] [])])
      (Just [AstRep "int"]) Nothing

positiveWriteValueIndependent :: IO Bool
positiveWriteValueIndependent = and <$> sequence
  [ case stmWriteValueFacts (wvDocWithLit "8") wvKey of
      Just shape -> assert "mismatched literal is admitted as the independent payload"
        (swvPayload shape == 8 && swvValue shape == wvValKey)
      Nothing -> assert "mismatched literal is admitted as the independent payload" False
  , case lowerStmWriteValueMethod (wvDocWithLit "1099511627776") wvRequest wvAlt of
      Left err -> assert ("2^40 lowering refused: " ++ err) False
      Right method -> and <$> sequence
        [ assert "2^40 payload rides w[0] as a full signed64 long"
            (FLdcLong 1099511627776 `elem` fmCode method)
        , assert "2^40 tail keeps the TVar write pending before the word store"
            (drop (length (fmCode method) - 8) (fmCode method) == [FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V", FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0, FLdcLong 1099511627776, FArrayStoreLong, FLdcInt 2, FIReturn])
        , assert "2^40 join re-derives the minted method"
            (checkStmSeqJoin (wvDocWithLit "1099511627776") wvRequest wvAlt method == Right ())
        ]
  , case lowerStmWriteValueMethod (wvDocWithLit "-5") wvRequest wvAlt of
      Left err -> assert ("negative-edge lowering refused: " ++ err) False
      Right method -> and <$> sequence
        [ assert "negative payload rides w[0] as a signed64 long"
            (FLdcLong (-5) `elem` fmCode method)
        , assert "negative tail returns the dispatcher status RETURN 2"
            (drop (length (fmCode method) - 2) (fmCode method) == [FLdcInt 2, FIReturn])
        ]
  ]

onWvRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onWvRhs f = onTopRhs f "successBody"

refusalsWriteValue :: IO Bool
refusalsWriteValue = and <$> sequence
  [ assert "write-value wrong full entry identity refuses"
      (not (stmWriteValueShape wvDoc otherKey))
  , assert "write-value missing entry refuses"
      (stmWriteValueDiagnosis (dropTop "successBody" wvDoc) wvKey
        == Left "stm write-value entry is missing from the source document")
  , assert "write-value recursive group refuses"
      (not (stmWriteValueShape (setRecTop "successBody" True wvDoc) wvKey))
  , assert "write-value duplicate entry refuses"
      (isLeft (stmWriteValueDiagnosis (dupTop "successBody" wvDoc) wvKey))
  , assert "write-value non-reentrant closure refuses"
      (not (stmWriteValueShape (onWvRhs (setUpdate "updatable") wvDoc) wvKey))
  , assert "write-value free variables refuse"
      (not (stmWriteValueShape (onWvRhs (setFree [tvIdent]) wvDoc) wvKey))
  , assert "write-value zero formals refuse"
      (not (stmWriteValueShape (onWvRhs (setArgs []) wvDoc) wvKey))
  , assert "write-value one formal refuses"
      (not (stmWriteValueShape (onWvRhs (setArgs [tvBinder]) wvDoc) wvKey))
  , assert "write-value three formals refuse"
      (not (stmWriteValueShape (onWvRhs (setArgs [tvBinder, voidBinder, voidBinder]) wvDoc) wvKey))
  , assert "write-value lifted tv formal refuses"
      (not (stmWriteValueShape (onWvRhs (setArgs [liftedBinder, voidBinder]) wvDoc) wvKey))
  , assert "write-value non-erased second formal refuses"
      (not (stmWriteValueShape (onWvRhs (setArgs [tvBinder, liftedBinder]) wvDoc) wvKey))
  , assert "write-value lifted result refuses"
      (not (stmWriteValueShape (onWvRhs (setTypeReps (Just [lifted])) wvDoc) wvKey))
  , assert "write-value dead-end marker refuses"
      (stmWriteValueDiagnosis (onWvRhs (setDeadEnd (Just True)) wvDoc) wvKey
        == Left "stm write-value entry carries a dead-end marker")
  , assert "write-value refuted dead-end still refuses"
      (not (stmWriteValueShape (onWvRhs (setDeadEnd (Just False)) wvDoc) wvKey))
  , assert "write-value non-lifted entry binder refuses"
      (not (stmWriteValueShape (onTopBinder (setBinderReps []) "successBody" wvDoc) wvKey))
  , assert "write-value readTVar scrutinee refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase readScrut (AstBinder caseIdent [] Nothing) [writeAltUnit wvCont])) wvDoc) wvKey))
  , assert "write-value non-empty scrutinee result refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase wvScrutResults (AstBinder caseIdent [] Nothing) [writeAltUnit wvCont])) wvDoc) wvKey))
  , assert "write-value foreign tv operand refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase foreignTvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit wvCont])) wvDoc) wvKey))
  , assert "write-value local value operand refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase localValScrut (AstBinder caseIdent [] Nothing) [writeAltUnit wvCont])) wvDoc) wvKey))
  , assert "write-value closure value operand refuses"
      (stmWriteValueDiagnosis (onWvRhs (setBody (mkWriteCase closureValScrut (AstBinder caseIdent [] Nothing) [writeAltUnit wvCont])) wvDoc) wvKey
        == Left "stm write-value value is not a top-level con-static binding")
  , assert "write-value non-con-static value refuses"
      (stmWriteValueDiagnosis thunkValDoc wvKey
        == Left "stm write-value value is not a top-level con-static binding")
  , assert "write-value non-void token refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase badTokScrut (AstBinder caseIdent [] Nothing) [writeAltUnit wvCont])) wvDoc) wvKey))
  , assert "write-value non-erased case binder refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [lifted] Nothing) [writeAltUnit wvCont])) wvDoc) wvKey))
  , assert "write-value non-unit alternative refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [intAlt])) wvDoc) wvKey))
  , assert "write-value extra unit binder refuses"
      (stmWriteValueDiagnosis (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [boundUnitAlt])) wvDoc) wvKey
        == Left "stm write-value unit alternative carries binders")
  , assert "write-value two alternatives refuse"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit wvCont, writeAltUnit wvCont])) wvDoc) wvKey))
  , assert "write-value non-case body refuses"
      (not (stmWriteValueShape (onWvRhs (setBody wvCont) wvDoc) wvKey))
  , assert "write-value application continuation refuses"
      (stmWriteValueDiagnosis (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit appCont])) wvDoc) wvKey
        == Left "stm write-value continuation is not the exact literal MkSolo# value")
  , assert "write-value boxed-con continuation refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit boxedCont])) wvDoc) wvKey))
  , assert "write-value variable continuation refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit varCont])) wvDoc) wvKey))
  , assert "write-value non-int literal refuses"
      (stmWriteValueDiagnosis (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit wordCont])) wvDoc) wvKey
        == Left "stm write-value value literal is not a signed64 number literal")
  , assert "write-value out-of-signed64 literal refuses"
      (not (stmWriteValueShape (onWvRhs (setBody (mkWriteCase wvScrut (AstBinder caseIdent [] Nothing) [writeAltUnit bigCont])) wvDoc) wvKey))
  ]
  where
    readScrut = AstOp (PrimOp "readTVar#") [AstVar tvIdent, AstVar wvValIdent, AstVar voidPrim] [] Nothing
    wvScrutResults = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar wvValIdent, AstVar voidPrim] [lifted] Nothing
    foreignTvScrut = AstOp (PrimOp "writeTVar#") [AstVar otherIdent, AstVar wvValIdent, AstVar voidPrim] [] Nothing
    localValScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar otherIdent, AstVar voidPrim] [] Nothing
    closureValScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar wvIdent, AstVar voidPrim] [] Nothing
    badTokScrut = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar wvValIdent, AstVar otherIdent] [] Nothing
    intAlt = AstAlt (DataAlt intCon) [] wvCont
    boundUnitAlt = AstAlt (DataAlt unitCon) [AstBinder otherIdent [] Nothing] wvCont
    appCont = AstApp raiseIdent []
    boxedCont = AstCon intCon [AstLitArg (NumberLiteral "int" "7")] []
    varCont = AstCon soloCon [AstVar tvIdent] []
    wordCont = AstCon soloCon [AstLitArg (NumberLiteral "word" "7")] []
    bigCont = AstCon soloCon [AstLitArg (NumberLiteral "int" "9223372036854775808")] []
    thunkValDoc = onTopRhs (const thunkValRhs) "lvl7" wvDoc
    thunkValRhs = AstClosure "thunk" "dont-care" [] [] (AstApp wvValIdent []) (Just [lifted]) Nothing

refusalsRequestWriteValue :: IO Bool
refusalsRequestWriteValue = and <$> sequence
  [ assert "write-value request module mismatch refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrModule = "Other" }) wvAlt))
  , assert "write-value missing hashes refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrDocHash = "" }) wvAlt))
  , assert "write-value missing inventory refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrInventory = filter (/= wvKey) (mrInventory wvRequest) }) wvAlt))
  , assert "write-value missing block entries refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBlockEntries = [] }) wvAlt))
  , assert "write-value missing body alternatives refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBodyAlts = [] }) wvAlt))
  , assert "write-value contradictory label refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc wvRequest (wvAlt { rbaLabel = 12 })))
  , assert "write-value contradictory arity refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc wvRequest (wvAlt { rbaArity = 3 })))
  , assert "write-value lanes-as-arity refuses: REF-only arity 1 cannot complete the two-formal tail"
      (isLeft (lowerStmWriteValueMethod wvDoc wvRequest (wvAlt { rbaArity = 1, rbaArgSpells = ["unlifted"] })))
  , assert "write-value contradictory arg spells refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc wvRequest (wvAlt { rbaArgSpells = ["unlifted"] })))
  , assert "write-value contradictory result refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc wvRequest (wvAlt { rbaResultReps = ["lifted"] })))
  , assert "write-value contradictory refs refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc wvRequest (wvAlt { rbaRefs = [wvValKey] })))
  , assert "write-value contradictory captures refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc wvRequest (wvAlt { rbaCaptures = [wvValKey] })))
  , assert "write-value missing binding row refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBindings = [] }) wvAlt))
  , assert "write-value duplicate binding rows refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBindings = mrBindings wvRequest ++ [wvBinding] }) wvAlt))
  , assert "write-value non-function binding refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBindings = [wvBinding { mbKind = LM.KindCaf }] }) wvAlt))
  , assert "write-value binding arity mismatch refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBindings = [wvBinding { mbArity = Just 3 }] }) wvAlt))
  , assert "write-value missing body metadata refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBindings = [wvBinding { mbInfo = Nothing }] }) wvAlt))
  , assert "write-value metadata formal mismatch refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrBindings = [wvBinding { mbInfo = Just (BodyInfo "b11.info" ["lifted"] [] Nothing) }] }) wvAlt))
  , assert "write-value missing value slot refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrStatics = [] }) wvAlt))
  , assert "write-value wrong-lifetime value row refuses"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrStatics = [LM.StaticEntry wvValKey "caf"] }) wvAlt))
  , assert "write-value duplicate value rows refuse"
      (isLeft (lowerStmWriteValueMethod wvDoc (wvRequest { mrStatics = mrStatics wvRequest ++ [LM.StaticEntry wvValKey "static"] }) wvAlt))
  , assert "write-value join rejects a cross-family method"
      (isLeft (checkStmSeqJoin wvDoc wvRequest wvAlt expectedWrite))
  ]

-- | Bounded forwarder regression on REAL lowering output (not hand
-- JSON): the REF-only op prefix provably cannot satisfy the declared
-- formal arity (PAP by the Apply protocol), and the full tail
-- completes with the exact payload identity. Declaration/order pins
-- alone are not execution: these asserts are structural facts about
-- the minted op stream (arity counts, the literal identity, op
-- order), not a run. JVM execution belongs to the installed
-- acceptance run; nothing here claims the tail was executed.
forwarderWriteValue :: IO Bool
forwarderWriteValue = case lowerStmWriteValueMethod wvDoc wvRequest wvAlt of
  Left err -> assert ("write-value lowering refused: " ++ err) False
  Right method -> case stmWriteValueFacts wvDoc wvKey of
    Nothing -> assert "write-value facts recognize the entry" False
    Just shape -> and <$> sequence
      [ assert "REF-only stays a PAP: declared arity 2 exceeds the one banked lane"
          (case fmInfos method of
            [info] -> miFormalArity info == 2 && miIncomingR info == 1 && miFormalArity info > miIncomingR info
            _ -> False)
      , assert "REF-only op prefix banks one lane against two declared formals"
          (countReads (fmCode method) == 1 && swvPayload shape == 7)
      , assert "full tail stores the payload in w[0] and returns RETURN 2"
          (drop (length (fmCode method) - 8) (fmCode method)
            == [FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V", FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0, FLdcLong (swvPayload shape), FArrayStoreLong, FLdcInt 2, FIReturn])
      , assert "payload identity matches the inline literal, independent of the written con-static"
          (swvPayload shape == 7 && FLdcLong 7 `elem` fmCode method)
      , assert "forwarder output joins through re-derivation"
          (checkStmSeqJoin wvDoc wvRequest wvAlt method == Right ())
      ]
