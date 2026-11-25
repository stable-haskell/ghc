-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for STM primop-application shapes: a @catchSTM#@
-- protected application with enclosing sats, a direct @catchRetry#@
-- application, an @atomically#@ case scrutinee with the
-- transact-then-observe skeleton, and the @newTVar#@\/@readTVarIO#@
-- case skeletons.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @main@, module @CatchStmEntry@); no fixture files, no JVM
-- execution. The fixtures mirror the captured
-- @CatchStmEntry.jstg.json@ field-for-field (binder reps, @ccs@
-- strings, primop names, constructor identities, void-token shape)
-- in reduced form: single-sat @catchSTM#@, direct @catchRetry#@,
-- full-skeleton @atomically#@, and standalone @newTVar#@\/@readTVarIO#@
-- cases. The positive pins recognition facts (entry, sat, capture,
-- child\/handler\/action identities, skeleton flags), the exact
-- deferral\/facts messages, and 'summarizeStmAppDiagnosis' routing
-- (including the composed-skeleton priority of @atomically#@ over
-- @newTVar#@); the refusal table pins the first deviation of every
-- non-member shape.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt, DefaultAlt)
  , AstAltType (MultiAlt, PrimAlt)
  , AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (..)
  , Entity (BindingEntity, ConstructorEntity)
  )
import ModuleStmApp

main :: IO ()
main = do
  ok <- and <$> sequence [positive, refusals]
  unless ok (hPutStrLn stderr "ModuleStmAppCheck: FAILED" >> ioError (userError "stm app checks failed"))
  putStrLn "ModuleStmAppCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

lifted :: AstRep
lifted = AstRep "lifted"

unlifted :: AstRep
unlifted = AstRep "unlifted"

intRep :: AstRep
intRep = AstRep "int"

-- ------------------------------------------------ identities

global :: String -> Integer -> AstIdent
global name ord =
  AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" name Nothing (Just ord)

local :: String -> Integer -> AstIdent
local name ord = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)

voidTok :: AstIdent
voidTok =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

voidArg :: AstArg
voidArg = AstVar voidTok

iCon :: AstIdent
iCon =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "I#" Nothing Nothing

soloCon :: AstIdent
soloCon =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "MkSolo#" Nothing Nothing

lvlIdent :: AstIdent
lvlIdent = global "lvl" 0

workerIdent :: AstIdent
workerIdent = global "childWorker" 0

handlerIdent :: AstIdent
handlerIdent = global "handlerWorker" 1

leftIdent :: AstIdent
leftIdent = global "leftWorker" 2

rightIdent :: AstIdent
rightIdent = global "rightWorker" 3

actionIdent :: AstIdent
actionIdent = global "actionWorker" 4

satIdent :: AstIdent
satIdent = local "protEntry_sat" 0

tvIdent :: AstIdent
tvIdent = local "tv" 0

catchKey :: LM.Identity
catchKey = LM.Identity "binding" "main" "CatchStmEntry" "protEntry" "v" (Just 10) Nothing

retryKey :: LM.Identity
retryKey = LM.Identity "binding" "main" "CatchStmEntry" "retryEntry" "v" (Just 11) Nothing

atomicKey :: LM.Identity
atomicKey = LM.Identity "binding" "main" "CatchStmEntry" "atomicEntry" "v" (Just 12) Nothing

tvarKey :: LM.Identity
tvarKey = LM.Identity "binding" "main" "CatchStmEntry" "tvarEntry" "v" (Just 13) Nothing

tioKey :: LM.Identity
tioKey = LM.Identity "binding" "main" "CatchStmEntry" "tioEntry" "v" (Just 14) Nothing

plainKey :: LM.Identity
plainKey = LM.Identity "binding" "main" "CatchStmEntry" "plainWorker" "v" (Just 20) Nothing

-- ------------------------------------------------ shared binders

tvBinder :: AstBinder
tvBinder = AstBinder tvIdent [unlifted] Nothing

voidBinder :: Integer -> AstBinder
voidBinder ord = AstBinder (local "void" ord) [] Nothing

topBinder :: AstIdent -> [AstRep] -> Maybe Bool -> AstBinder
topBinder ident reps _ = AstBinder ident reps (Just True)

trivialWorker :: AstIdent -> AstBind
trivialWorker ident =
  AstBind (topBinder ident [lifted] Nothing)
    (AstClosure "reentrant" "dont-care" [] [voidBinder 0]
      (AstLit (NumberLiteral "int" "7"))
      (Just [lifted]) Nothing)

-- ------------------------------------------------ catchSTM# fixture

catchEntryIdent :: AstIdent
catchEntryIdent = global "protEntry" 10

satBinder :: AstBinder
satBinder = AstBinder satIdent [lifted] Nothing

satRhs :: AstRhs
satRhs = AstClosure "reentrant" "current" [tvIdent] [voidBinder 1]
  (AstApp workerIdent [AstVar tvIdent, voidArg])
  (Just [lifted]) Nothing

satBind :: AstBind
satBind = AstBind satBinder satRhs

stdCatchArgs :: [AstArg]
stdCatchArgs = [AstVar satIdent, AstVar handlerIdent, voidArg]

stdCatchOp :: AstExpr
stdCatchOp = AstOp (PrimOp "catchSTM#") stdCatchArgs [lifted] Nothing

stdCatchBody :: AstExpr
stdCatchBody = AstLet False [satBind] stdCatchOp

catchEntryBind :: AstBind
catchEntryBind = AstBind (topBinder catchEntryIdent [lifted] Nothing)
  (AstClosure "reentrant" "dont-care" [] [tvBinder, voidBinder 0]
    stdCatchBody
    (Just [lifted]) Nothing)

-- ------------------------------------------------ catchRetry# fixture

retryEntryIdent :: AstIdent
retryEntryIdent = global "retryEntry" 11

retryEntryBind :: AstBind
retryEntryBind = AstBind (topBinder retryEntryIdent [lifted] Nothing)
  (AstClosure "reentrant" "dont-care" [] [voidBinder 0]
    (AstOp (PrimOp "catchRetry#")
      [AstVar leftIdent, AstVar rightIdent, voidArg] [lifted] Nothing)
    (Just [lifted]) Nothing)

-- ------------------------------------------------ atomically# fixture

atomicEntryIdent :: AstIdent
atomicEntryIdent = global "atomicEntry" 12

atomSatIdent :: AstIdent
atomSatIdent = local "atomicEntry_sat" 0

ipv1Ident :: AstIdent
ipv1Ident = local "ipv1" 0

atomSatBind :: AstBind
atomSatBind = AstBind (AstBinder atomSatIdent [lifted] Nothing)
  (AstClosure "reentrant" "current" [ipv1Ident] [voidBinder 1]
    (AstApp actionIdent [AstVar ipv1Ident, voidArg])
    (Just [lifted]) Nothing)

arithPlus :: AstExpr
arithPlus = AstCase
  (AstOp (PrimOp "+#")
    [AstVar (local "mulTmp" 0), AstLitArg (NumberLiteral "int" "7")] [intRep] Nothing)
  (AstBinder (local "plusTmp" 0) [intRep] Nothing)
  (PrimAlt intRep)
  [AstAlt DefaultAlt [] (AstCon soloCon [AstVar (local "plusTmp" 0)] [])]

arithMul :: AstExpr
arithMul = AstCase
  (AstOp (PrimOp "*#")
    [AstLitArg (NumberLiteral "int" "3"), AstLitArg (NumberLiteral "int" "100")] [intRep] Nothing)
  (AstBinder (local "mulTmp" 0) [intRep] Nothing)
  (PrimAlt intRep)
  [AstAlt DefaultAlt [] arithPlus]

readCase :: AstExpr
readCase = AstCase
  (AstOp (PrimOp "readTVarIO#") [AstVar ipv1Ident, voidArg] [lifted] Nothing)
  (AstBinder (local "ds2" 0) [lifted] Nothing)
  (MultiAlt 1)
  [AstAlt (DataAlt soloCon) [AstBinder (local "resBox" 0) [lifted] Nothing] arithMul]

atomCase :: AstExpr
atomCase = AstCase
  (AstOp (PrimOp "atomically#") [AstVar atomSatIdent, voidArg] [lifted] Nothing)
  (AstBinder (local "ds1" 0) [lifted] Nothing)
  (MultiAlt 1)
  [AstAlt (DataAlt soloCon) [AstBinder (local "ipv3" 0) [lifted] Nothing] readCase]

atomicBody :: AstExpr
atomicBody = AstCase
  (AstOp (PrimOp "newTVar#") [AstVar lvlIdent, voidArg] [unlifted] Nothing)
  (AstBinder (local "ds" 0) [unlifted] Nothing)
  (MultiAlt 1)
  [AstAlt (DataAlt soloCon) [AstBinder ipv1Ident [unlifted] Nothing]
    (AstLet False [atomSatBind] atomCase)]

atomicEntryBind :: AstBind
atomicEntryBind = AstBind (topBinder atomicEntryIdent [lifted] Nothing)
  (AstClosure "reentrant" "dont-care" [] [voidBinder 0]
    atomicBody
    (Just [intRep]) Nothing)

-- ------------------------------------------------ newTVar#/readTVarIO# fixtures

tvarEntryIdent :: AstIdent
tvarEntryIdent = global "tvarEntry" 13

tvarEntryBind :: AstBind
tvarEntryBind = AstBind (topBinder tvarEntryIdent [lifted] Nothing)
  (AstClosure "reentrant" "dont-care" [] [voidBinder 0]
    (AstCase
      (AstOp (PrimOp "newTVar#") [AstVar lvlIdent, voidArg] [unlifted] Nothing)
      (AstBinder (local "ds" 1) [unlifted] Nothing)
      (MultiAlt 1)
      [AstAlt (DataAlt soloCon) [AstBinder (local "ipv" 1) [unlifted] Nothing]
        (AstCon soloCon [AstVar (local "ipv" 1)] [])])
    (Just [lifted]) Nothing)

tioEntryIdent :: AstIdent
tioEntryIdent = global "tioEntry" 14

tioTvIdent :: AstIdent
tioTvIdent = local "tv" 1

tioEntryBind :: AstBind
tioEntryBind = AstBind (topBinder tioEntryIdent [lifted] Nothing)
  (AstClosure "reentrant" "dont-care" []
    [AstBinder tioTvIdent [unlifted] Nothing, voidBinder 0]
    (AstCase
      (AstOp (PrimOp "readTVarIO#") [AstVar tioTvIdent, voidArg] [lifted] Nothing)
      (AstBinder (local "ds" 2) [lifted] Nothing)
      (MultiAlt 1)
      [AstAlt (DataAlt soloCon) [AstBinder (local "val" 0) [lifted] Nothing]
        (AstCon soloCon [AstVar (local "val" 0)] [])])
    (Just [lifted]) Nothing)

-- ------------------------------------------------ document assembly

lvlBind :: AstBind
lvlBind = AstBind (topBinder lvlIdent [lifted] Nothing)
  (AstConRhs "dont-care" iCon [AstLitArg (NumberLiteral "int" "0")] Nothing)

plainBind :: AstBind
plainBind = trivialWorker (global "plainWorker" 20)

doc :: AstDoc
doc = AstDoc "2.2-draft" "main" "CatchStmEntry" []
  [ AstBindGroup False [lvlBind]
  , AstBindGroup False [trivialWorker workerIdent]
  , AstBindGroup False [trivialWorker handlerIdent]
  , AstBindGroup False [trivialWorker leftIdent]
  , AstBindGroup False [trivialWorker rightIdent]
  , AstBindGroup False [trivialWorker actionIdent]
  , AstBindGroup False [catchEntryBind]
  , AstBindGroup False [retryEntryBind]
  , AstBindGroup False [atomicEntryBind]
  , AstBindGroup False [tvarEntryBind]
  , AstBindGroup False [tioEntryBind]
  , AstBindGroup False [plainBind]
  ] [] [] []

-- | Replace the body of the named top-level closure entry.
replaceBody :: AstIdent -> AstExpr -> AstDoc -> AstDoc
replaceBody target body current = current { astItems = map replace (astItems current) }
  where
    replace :: AstItem -> AstItem
    replace (AstBindGroup rec [AstBind binder rhs]) | binderIdent binder == target =
      AstBindGroup rec [AstBind binder (withBody rhs)]
    replace item = item
    withBody :: AstRhs -> AstRhs
    withBody (AstClosure update ccs free args _ typeReps deadEnd) =
      AstClosure update ccs free args body typeReps deadEnd
    withBody con@(AstConRhs _ _ _ _) = con

-- | Replace the right-hand side of the named sat binding wherever it
-- is bound: top-level binds and lets nested under closure bodies. The
-- fixture sats live in their entry's enclosing let, not at top level,
-- so a top-level-only traversal would rewrite nothing and the refusal
-- would go untested. At most the sat's own binding is rewritten.
replaceSatRhs :: AstIdent -> AstRhs -> AstDoc -> AstDoc
replaceSatRhs target rhs current = current { astItems = map replaceItem (astItems current) }
  where
    replaceItem :: AstItem -> AstItem
    replaceItem (AstBindGroup rec binds) = AstBindGroup rec (map replaceBind binds)
    replaceItem string@(AstString _ _) = string
    replaceBind :: AstBind -> AstBind
    replaceBind (AstBind binder currentRhs)
      | binderIdent binder == target = AstBind binder rhs
      | otherwise = AstBind binder (replaceRhs currentRhs)
    replaceRhs :: AstRhs -> AstRhs
    replaceRhs (AstClosure update ccs free args body typeReps deadEnd) =
      AstClosure update ccs free args (replaceExpr body) typeReps deadEnd
    replaceRhs con@(AstConRhs _ _ _ _) = con
    replaceExpr :: AstExpr -> AstExpr
    replaceExpr (AstApp fun args) = AstApp fun args
    replaceExpr lit@(AstLit _) = lit
    replaceExpr con@(AstCon _ _ _) = con
    replaceExpr (AstOp op args reps meta) = AstOp op args reps meta
    replaceExpr (AstCase scrut binder altTy alts) =
      AstCase (replaceExpr scrut) binder altTy (map replaceAlt alts)
    replaceExpr (AstLet rec binds body) =
      AstLet rec (map replaceBind binds) (replaceExpr body)
    replaceExpr (AstLetNoEscape rec binds body) =
      AstLetNoEscape rec (map replaceBind binds) (replaceExpr body)
    replaceExpr (AstTick tag body) = AstTick tag (replaceExpr body)
    replaceAlt :: AstAlt -> AstAlt
    replaceAlt (AstAlt con binders altRhs) = AstAlt con binders (replaceExpr altRhs)

onEntryGroup :: Bool -> AstIdent -> AstDoc -> AstDoc
onEntryGroup rec target current = current { astItems = map replace (astItems current) }
  where
    replace :: AstItem -> AstItem
    replace (AstBindGroup _ [b@(AstBind binder _)]) | binderIdent binder == target =
      AstBindGroup rec [b]
    replace item = item

dropEntry :: AstIdent -> AstDoc -> AstDoc
dropEntry target current = current { astItems = filter keep (astItems current) }
  where
    keep :: AstItem -> Bool
    keep (AstBindGroup _ [AstBind binder _]) = binderIdent binder /= target
    keep _ = True

docWithDuplicate :: AstDoc -> AstDoc
docWithDuplicate current = current { astItems = astItems current ++ [AstBindGroup False [catchEntryBind]] }

-- ------------------------------------------------ expected messages

expectedCatchDeferral :: String
expectedCatchDeferral =
  "stm catchSTM# protected application at protEntry deferred:"
  ++ " S4 lowering must use CatchFrame.pushCompiled with StmTxn nest/merge/restore"
  ++ " plus return-merge and trampoline-restore; STM_RETRY propagates past the handler;"
  ++ " dispatch lowering is deferred, never silently admitted"

expectedRetryDeferral :: String
expectedRetryDeferral =
  "stm catchRetry# application at retryEntry deferred:"
  ++ " S4 lowering must use CatchRetryFrame.push with Stm.enterNullaryAction phase protocol;"
  ++ " dispatch lowering is deferred, never silently admitted"

expectedAtomicDeferral :: String
expectedAtomicDeferral =
  "stm atomically# application at atomicEntry deferred: action atomicEntry_sat;"
  ++ " skeleton outer newTVar case yes, readTVarIO observe yes, int arithmetic yes;"
  ++ " S4 lowering must use AtomicallyFrame.push with Stm.enterNullaryAction"
  ++ " and park/resume discipline; dispatch lowering is deferred, never silently admitted"

expectedTvarFacts :: String
expectedTvarFacts =
  "stm newTVar# case skeleton recorded at tvarEntry:"
  ++ " initial value lvl, TVar binder ds; skeleton facts only, no S4 dispatch lowering"

expectedTioFacts :: String
expectedTioFacts =
  "stm readTVarIO# case skeleton recorded at tioEntry:"
  ++ " TVar tv, binder ds; skeleton facts only, no S4 dispatch lowering"

positive :: IO Bool
positive = do
  shapeOk <- assert "catchSTM shape selects the entry" (catchStmAppShape doc catchKey)
  factsOk <- case catchStmAppFacts doc catchKey of
    Just shape -> assert "catchSTM facts carry sats, captures, child and handler"
      (shape == CatchStmAppShape catchKey [satIdent] [tvIdent] satIdent handlerIdent)
    Nothing -> assert "catchSTM facts recognize the entry" False
  catchSumOk <- assert "catchSTM summarize reports the deferral"
    (summarizeStmAppDiagnosis doc catchKey == Just expectedCatchDeferral)
  retryFactsOk <- case catchRetryAppFacts doc retryKey of
    Just shape -> assert "catchRetry facts carry the owned globals"
      (shape == CatchRetryAppShape retryKey leftIdent rightIdent)
    Nothing -> assert "catchRetry facts recognize the entry" False
  retrySumOk <- assert "catchRetry summarize reports the deferral"
    (summarizeStmAppDiagnosis doc retryKey == Just expectedRetryDeferral)
  atomicFactsOk <- case atomicallyAppFacts doc atomicKey of
    Just shape -> assert "atomically facts carry the action and full skeleton"
      (shape == AtomicallyAppShape atomicKey atomSatIdent True True True)
    Nothing -> assert "atomically facts recognize the entry" False
  atomicSumOk <- assert "atomically summarize prefers the composed skeleton"
    (summarizeStmAppDiagnosis doc atomicKey == Just expectedAtomicDeferral)
  tvarFactsOk <- case newTVarAppFacts doc tvarKey of
    Just shape -> assert "newTVar facts carry the static and binder"
      (shape == NewTVarAppShape tvarKey lvlIdent (local "ds" 1))
    Nothing -> assert "newTVar facts recognize the entry" False
  tvarSumOk <- assert "newTVar summarize reports the facts message"
    (summarizeStmAppDiagnosis doc tvarKey == Just expectedTvarFacts)
  tioFactsOk <- case readTVarIOAppFacts doc tioKey of
    Just shape -> assert "readTVarIO facts carry the local and binder"
      (shape == ReadTVarIOAppShape tioKey tioTvIdent (local "ds" 2))
    Nothing -> assert "readTVarIO facts recognize the entry" False
  tioSumOk <- assert "readTVarIO summarize reports the facts message"
    (summarizeStmAppDiagnosis doc tioKey == Just expectedTioFacts)
  plainOk <- assert "plain worker is outside the STM family"
    (summarizeStmAppDiagnosis doc plainKey == Nothing
      && not (catchStmAppShape doc plainKey)
      && not (catchRetryAppShape doc plainKey)
      && not (atomicallyAppShape doc plainKey)
      && not (newTVarAppShape doc plainKey)
      && not (readTVarIOAppShape doc plainKey))
  otherOk <- assert "catchSTM shape does not claim the retry entry"
    (not (catchStmAppShape doc retryKey))
  pure (and [shapeOk, factsOk, catchSumOk, retryFactsOk, retrySumOk
    , atomicFactsOk, atomicSumOk, tvarFactsOk, tvarSumOk
    , tioFactsOk, tioSumOk, plainOk, otherOk])

-- ------------------------------------------------ refusal mutants

escapeSatRhs :: AstRhs
escapeSatRhs = AstClosure "reentrant" "current" [local "stranger" 9] [voidBinder 1]
  (AstApp workerIdent [AstVar tvIdent, voidArg])
  (Just [lifted]) Nothing

catchOpWith :: [AstArg] -> [AstRep] -> String -> AstExpr
catchOpWith args reps name = AstOp (PrimOp name) args reps Nothing

tvarCaseWith :: AstExpr -> AstBinder -> AstExpr
tvarCaseWith scrut binder = AstCase scrut binder (MultiAlt 1)
  [AstAlt (DataAlt soloCon) [AstBinder (local "ipv" 1) [unlifted] Nothing]
    (AstCon soloCon [AstVar (local "ipv" 1)] [])]

tvarBinder :: AstBinder
tvarBinder = AstBinder (local "ds" 1) [unlifted] Nothing

refusals :: IO Bool
refusals = and <$> sequence
  [ assert "wrong primop refuses"
      (catchStmAppDiagnosis
        (replaceBody catchEntryIdent
          (AstLet False [satBind] (catchOpWith stdCatchArgs [lifted] "catch#")) doc) catchKey
        == Left "stm catchSTM# body names a different primop: catch#")
  , assert "wrong arity refuses"
      (catchStmAppDiagnosis
        (replaceBody catchEntryIdent
          (AstLet False [satBind]
            (catchOpWith [AstVar satIdent, voidArg] [lifted] "catchSTM#")) doc) catchKey
        == Left "stm catchSTM# application does not take exactly three operands")
  , assert "direct application without sat let refuses"
      (catchStmAppDiagnosis
        (replaceBody catchEntryIdent
          (catchOpWith [AstVar workerIdent, AstVar handlerIdent, voidArg] [lifted] "catchSTM#") doc)
          catchKey
        == Left "stm catchSTM# application lacks its enclosing sat let")
  , assert "direct application summarizes the missing-sat refusal"
      (summarizeStmAppDiagnosis
        (replaceBody catchEntryIdent
          (catchOpWith [AstVar workerIdent, AstVar handlerIdent, voidArg] [lifted] "catchSTM#") doc)
          catchKey
        == Just "stm catchSTM# application lacks its enclosing sat let")
  , assert "escaping capture mutant changes the nested sat"
      (replaceSatRhs satIdent escapeSatRhs doc /= doc)
  , assert "escaping capture refuses"
      (catchStmAppDiagnosis (replaceSatRhs satIdent escapeSatRhs doc) catchKey
        == Left "stm catchSTM# sat captures an out-of-scope variable")
  , assert "non-void token refuses"
      (catchStmAppDiagnosis
        (replaceBody catchEntryIdent
          (AstLet False [satBind]
            (catchOpWith [AstVar satIdent, AstVar handlerIdent, AstVar (local "void" 5)]
              [lifted] "catchSTM#")) doc) catchKey
        == Left "stm catchSTM# void token is not the erased void#")
  , assert "non-lifted result refuses"
      (catchStmAppDiagnosis
        (replaceBody catchEntryIdent
          (AstLet False [satBind] (catchOpWith stdCatchArgs [intRep] "catchSTM#")) doc) catchKey
        == Left "stm catchSTM# result is not lifted")
  , assert "recursive group refuses"
      (catchStmAppDiagnosis (onEntryGroup True catchEntryIdent doc) catchKey
        == Left "stm catchSTM# source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (catchStmAppDiagnosis (docWithDuplicate doc) catchKey))
  , assert "duplicate entry summarizes the refusal"
      (summarizeStmAppDiagnosis (docWithDuplicate doc) catchKey
        == Just "stm application entry is not unique in the source document")
  , assert "missing entry refuses"
      (catchStmAppDiagnosis (dropEntry catchEntryIdent doc) catchKey
        == Left "stm catchSTM# entry is missing from the source document")
  , assert "missing entry summarizes to Nothing"
      (summarizeStmAppDiagnosis (dropEntry catchEntryIdent doc) catchKey == Nothing)
  , assert "outside-module identity is not claimed"
      (not (catchStmAppShape doc
        (LM.Identity "binding" "main" "Other" "protEntry" "v" (Just 10) Nothing))
        && summarizeStmAppDiagnosis doc
          (LM.Identity "binding" "main" "Other" "protEntry" "v" (Just 10) Nothing)
          == Nothing)
  , assert "catchRetry let-wrapped body refuses"
      (catchRetryAppDiagnosis
        (replaceBody retryEntryIdent
          (AstLet False [satBind]
            (AstOp (PrimOp "catchRetry#")
              [AstVar leftIdent, AstVar rightIdent, voidArg] [lifted] Nothing)) doc)
          retryKey
        == Left "stm catchRetry# application is not a direct saturated application")
  , assert "catchRetry non-global operand refuses"
      (catchRetryAppDiagnosis
        (replaceBody retryEntryIdent
          (AstOp (PrimOp "catchRetry#")
            [AstVar (local "x" 0), AstVar rightIdent, voidArg] [lifted] Nothing) doc)
          retryKey
        == Left "stm catchRetry# operand is not an owned global")
  , assert "catchRetry wrong primop refuses"
      (catchRetryAppDiagnosis
        (replaceBody retryEntryIdent
          (AstOp (PrimOp "catchSTM#")
            [AstVar leftIdent, AstVar rightIdent, voidArg] [lifted] Nothing) doc)
          retryKey
        == Left "stm catchRetry# body names a different primop: catchSTM#")
  , assert "atomically without scrutinee refuses"
      (atomicallyAppDiagnosis
        (replaceBody atomicEntryIdent (AstLit (NumberLiteral "int" "1")) doc) atomicKey
        == Left "stm atomically# entry has no atomically# case scrutinee")
  , assert "atomically wrong arity refuses"
      (atomicallyAppDiagnosis
        (replaceBody atomicEntryIdent
          (AstCase
            (AstOp (PrimOp "atomically#")
              [AstVar atomSatIdent, AstVar atomSatIdent, voidArg] [lifted] Nothing)
            (AstBinder (local "ds1" 0) [lifted] Nothing)
            (MultiAlt 1)
            [AstAlt (DataAlt soloCon) [AstBinder (local "ipv3" 0) [lifted] Nothing] readCase])
          doc) atomicKey
        == Left "stm atomically# application does not take exactly two operands")
  , assert "atomically non-void token refuses"
      (atomicallyAppDiagnosis
        (replaceBody atomicEntryIdent
          (AstCase
            (AstOp (PrimOp "atomically#")
              [AstVar atomSatIdent, AstVar (local "void" 5)] [lifted] Nothing)
            (AstBinder (local "ds1" 0) [lifted] Nothing)
            (MultiAlt 1)
            [AstAlt (DataAlt soloCon) [AstBinder (local "ipv3" 0) [lifted] Nothing] readCase])
          doc) atomicKey
        == Left "stm atomically# void token is not the erased void#")
  , assert "newTVar wrong primop refuses"
      (newTVarAppDiagnosis
        (replaceBody tvarEntryIdent
          (tvarCaseWith
            (AstOp (PrimOp "readTVarIO#") [AstVar lvlIdent, voidArg] [lifted] Nothing)
            tvarBinder) doc) tvarKey
        == Left "stm newTVar# scrutinee names a different primop: readTVarIO#")
  , assert "newTVar lifted result refuses"
      (newTVarAppDiagnosis
        (replaceBody tvarEntryIdent
          (tvarCaseWith
            (AstOp (PrimOp "newTVar#") [AstVar lvlIdent, voidArg] [lifted] Nothing)
            tvarBinder) doc) tvarKey
        == Left "stm newTVar# result is not unlifted")
  , assert "newTVar literal initial refuses"
      (newTVarAppDiagnosis
        (replaceBody tvarEntryIdent
          (tvarCaseWith
            (AstOp (PrimOp "newTVar#")
              [AstLitArg (NumberLiteral "int" "0"), voidArg] [unlifted] Nothing)
            tvarBinder) doc) tvarKey
        == Left "stm newTVar# initial value is not an owned static")
  , assert "readTVarIO global TVar refuses"
      (readTVarIOAppDiagnosis
        (replaceBody tioEntryIdent
          (AstCase
            (AstOp (PrimOp "readTVarIO#") [AstVar lvlIdent, voidArg] [lifted] Nothing)
            (AstBinder (local "ds" 2) [lifted] Nothing)
            (MultiAlt 1)
            [AstAlt (DataAlt soloCon) [AstBinder (local "val" 0) [lifted] Nothing]
              (AstCon soloCon [AstVar (local "val" 0)] [])]) doc) tioKey
        == Left "stm readTVarIO# TVar is not a local")
  , assert "readTVarIO non-lifted result refuses"
      (readTVarIOAppDiagnosis
        (replaceBody tioEntryIdent
          (AstCase
            (AstOp (PrimOp "readTVarIO#") [AstVar tioTvIdent, voidArg] [intRep] Nothing)
            (AstBinder (local "ds" 2) [lifted] Nothing)
            (MultiAlt 1)
            [AstAlt (DataAlt soloCon) [AstBinder (local "val" 0) [lifted] Nothing]
              (AstCon soloCon [AstVar (local "val" 0)] [])]) doc) tioKey
        == Left "stm readTVarIO# result is not lifted")
  , assert "readTVarIO non-void token refuses"
      (readTVarIOAppDiagnosis
        (replaceBody tioEntryIdent
          (AstCase
            (AstOp (PrimOp "readTVarIO#")
              [AstVar tioTvIdent, AstVar (local "void" 5)] [lifted] Nothing)
            (AstBinder (local "ds" 2) [lifted] Nothing)
            (MultiAlt 1)
            [AstAlt (DataAlt soloCon) [AstBinder (local "val" 0) [lifted] Nothing]
              (AstCon soloCon [AstVar (local "val" 0)] [])]) doc) tioKey
        == Left "stm readTVarIO# void token is not the erased void#")
  ]

