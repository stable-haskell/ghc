-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the whole-entry STM retry-bypass spine
-- (@$entryRetryBypass@: direct @atomically#@, no @newTVar#@) and
-- for the retry-bypass branch method (@bypassRight@: worker case
-- plus inline @I#@ rebox, ending in the @MkSolo#@ terminal).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@): binder representations, @dont-care@ cost centres,
-- @MkSolo#@ constructor identities, primop names, the global @void#@
-- token, and the absent @dead_end@ on entries. The positives pin
-- recognition facts, the exact emitted op lists and the join
-- re-derivation; the refusal table pins the first deviation of
-- every non-member shape.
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
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt, AlgAlt)
  , AstConstructor (AstConstructor)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , CaseResume (..)
  )
import ModuleStmEntrySeqBypass
import qualified ModuleStmAppLower as AppLower

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveLower
    , joinRoundTrip
    , refusalTable
    , admissionsPin
    , branchPositiveShape
    , branchRefusalTable
    , branchPositiveLower
    , branchJoinRoundTrip
    , branchLowerRefusalTable
    ]
  unless ok (hPutStrLn stderr "ModuleStmEntrySeqBypassCheck: FAILED" >> ioError (userError "retry-bypass checks failed"))
  putStrLn "ModuleStmEntrySeqBypassCheck: focused checks passed"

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

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

iConIdent :: AstIdent
iConIdent = AstIdent ConstructorEntity (Just "test-unit") (Just "Worker") "d" "I" Nothing (Just 0)

iTyconIdent :: AstIdent
iTyconIdent = AstIdent TyconEntity (Just "test-unit") (Just "Worker") "t" "Int" Nothing Nothing

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

entryIdent :: AstIdent
entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wentryBypass" Nothing (Just 0)

entryKey :: LM.Identity
entryKey = LM.Identity "binding" "test-unit" "Worker" "wentryBypass" "v" (Just 0) Nothing

workerIdent :: AstIdent
workerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bypassWorker" Nothing (Just 0)

workerKey :: LM.Identity
workerKey = LM.Identity "binding" "test-unit" "Worker" "bypassWorker" "v" (Just 0) Nothing

contIdent :: AstIdent
contIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bypassCont" Nothing (Just 0)

trivialRhs :: AstRhs
trivialRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
  (AstApp contIdent []) (Just [AstRep "lifted"]) Nothing

workerRhs :: AstRhs
workerRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
  (AstApp contIdent []) (Just [AstRep "lifted"]) Nothing

soloCase :: AstExpr -> AstBinder -> AstBinder -> AstExpr -> AstExpr
soloCase scrut dsBind altBind cont =
  AstCase scrut dsBind (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [altBind] cont]

boxBind, rBind :: AstBinder
boxBind = local "box" 2 ["lifted"]
rBind = local "r" 3 ["int"]

entryBody :: AstExpr
entryBody =
  soloCase
    (AstOp (PrimOp "atomically#") [AstVar workerIdent, AstVar voidPrim] [AstRep "lifted"] Nothing)
    (local "ds1" 11 ["lifted"]) boxBind
    (AstCase (AstApp (binderIdent boxBind) []) (local "dsA" 12 ["lifted"]) (AlgAlt iConIdent)
      [AstAlt (DataAlt iConIdent) [rBind] terminal])
  where
    terminal = AstCon mkSoloCon [AstVar (binderIdent rBind)] []

synthDoc :: AstDoc
synthDoc = docWithBody entryBody workerRhs

-- | Rebuild the synthetic document around a variant entry body
-- and\/or worker right-hand side, keeping identities and the
-- constructor table identical.
docWithBody :: AstExpr -> AstRhs -> AstDoc
docWithBody body wrhs = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder entryIdent [AstRep "lifted"] (Just True))
      (AstClosure "reentrant" "dont-care" [] [voidFormal] body (Just [AstRep "int"]) Nothing)]
  , AstBindGroup False [AstBind (AstBinder workerIdent [AstRep "lifted"] (Just True)) wrhs]
  , AstBindGroup False [AstBind (AstBinder contIdent [AstRep "lifted"] (Just True)) trivialRhs]
  ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])] [] []

entryAlt :: RefBodyAlt
entryAlt = RefCaseBodyAlt entryKey 41 Function 1 41 [workerKey] [] ["void"] ["int"]
  [CaseResume 42 1 0, CaseResume 43 1 0]

-- | The synthetic document with the box constructor declared lazy
-- (one @lifted@ field instead of one @int@ field): the unbox
-- position must refuse, so a thunk box never reaches the terminal
-- unbox and its cast.
lazyBoxDoc :: AstDoc
lazyBoxDoc = case synthDoc of
  AstDoc version unit modul header items _ tycons externals ->
    AstDoc version unit modul header items
      [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "lifted"])]
      tycons externals

synthReq :: ModuleRequest
synthReq = ModuleRequest "test-unit" "Worker"
  (replicate 64 'a') (replicate 64 'b') [entryKey] Nothing [] [] [] [] []
  [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 1)
      (Just ["void"]) (Just ["int"]) Nothing Nothing [workerKey] Nothing
      (Just (BodyInfo "b41.info" ["void"] [] Nothing))
  , ModuleBinding workerKey LM.KindFunction (Just 7) (Just 1)
      (Just ["void"]) Nothing Nothing Nothing [workerKey] Nothing Nothing
  ] [entryKey, workerKey] [] [] [entryAlt]

expectedShape :: BypassShape
expectedShape = BypassShape entryKey workerIdent workerKey
  (binderIdent rBind) iConIdent

positiveShape :: IO Bool
positiveShape = assert "retry-bypass proves the direct-atomically shape"
  (bypassDiagnosis synthDoc entryKey == Right expectedShape)

positiveLower :: IO Bool
positiveLower = case lowerStmEntrySeqBypassMethods synthDoc synthReq entryAlt of
  Left err -> assert ("retry-bypass lowering refused: " ++ err) False
  Right [entry, force, terminal] -> and <$> sequence
    [ assert "entry method name and infos"
        (fmName entry == "b41" && fmInfos entry == take 1 (bypassMethodInfos 41))
    , assert "resume method names and infos"
        (all (\(got, want) -> fmName got == want)
          (zip [force, terminal] ["b42", "b43"])
          && concatMap fmInfos [force, terminal] == bypassResumeInfos 41)
    , assert "entry emits the two proposed effects"
        (let code = concatMap show (fmCode entry)
         in all (`isInfixOf` code) ["AtomicallyFrame", "enterNullaryAction", "ofFunction"]
            && not ("descriptor" `isInfixOf` code))
    , assert "entry installs the kept-frame resume"
        ("pushInfo" `isInfixOf` concatMap show (fmCode entry))
    , assert "entry allocates no TVar"
        (not (any (`isInfixOf` concatMap show (fmCode entry)) ["newTVar", "readTVarIO"]))
    , assert "force stages the box and ENTERs without casting"
        (let code = concatMap show (fmCode force)
         in all (`isInfixOf` code) ["pushInfo", "FLdcInt 1"]
            && not ("CheckCast" `isInfixOf` code))
    , assert "force stages array,index,value in order"
        (bypassStageWindow `bypassSublistOf` fmCode force)
    , assert "terminal publishes the unboxed word"
        (all (`isInfixOf` concatMap show (fmCode terminal)) ["Con$W1", "FArrayStoreLong"])
    , assert "terminal carries no arithmetic"
        (not (any (`isInfixOf` concatMap show (fmCode terminal)) ["FLMul", "FLAdd"]))
    , assert "terminal returns the dispatcher status"
        (endsWithReturn (fmCode terminal)
          && FLdcInt 2 `elem` fmCode terminal)
    ]
  Right _ -> assert "retry-bypass lowers exactly three methods" False

-- | The exact ordered stage window (@aastore@ consumes
-- array,index,value in that order).
bypassStageWindow :: [FinishedOp]
bypassStageWindow =
  [ FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FArrayStore
  ]

bypassSublistOf :: Eq a => [a] -> [a] -> Bool
bypassSublistOf needle haystack = any (bypassIsPrefixOf needle) (bypassTails haystack)

bypassIsPrefixOf :: Eq a => [a] -> [a] -> Bool
bypassIsPrefixOf [] _ = True
bypassIsPrefixOf _ [] = False
bypassIsPrefixOf (x : xs) (y : ys) = x == y && bypassIsPrefixOf xs ys

bypassTails :: [a] -> [[a]]
bypassTails [] = [[]]
bypassTails l@(_ : xs) = l : bypassTails xs

joinRoundTrip :: IO Bool
joinRoundTrip = case lowerStmEntrySeqBypassMethods synthDoc synthReq entryAlt of
  Left err -> assert ("retry-bypass join prelude refused: " ++ err) False
  Right methods -> assert "retry-bypass join re-derives the supplied methods"
    (checkStmEntrySeqBypassJoin synthDoc synthReq entryAlt methods == Right ())

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "plain alternative refuses (no resume claim)"
      (isLeft (lowerStmEntrySeqBypassMethods synthDoc synthReq plainAlt))
  , assert "wrong resume label refuses"
      (isLeft (lowerStmEntrySeqBypassMethods synthDoc synthReq badResumeAlt))
  , assert "wrong resume counts refuse"
      (isLeft (lowerStmEntrySeqBypassMethods synthDoc synthReq badCountsAlt))
  , assert "transact-then-observe skeleton is not the bypass family"
      (isLeft (bypassDiagnosis transactDoc entryKey))
  , assert "local action operand refuses (action must be the owned global)"
      (isLeft (bypassDiagnosis (docWithBody localActionBody workerRhs) entryKey))
  , assert "non-void token refuses"
      (isLeft (bypassDiagnosis (docWithBody badVoidBody workerRhs) entryKey))
  , assert "undeclared unbox constructor refuses"
      (isLeft (bypassDiagnosis (docWithBody badUnboxBody workerRhs) entryKey))
  , assert "lazy-box unbox constructor refuses (never casts a thunk)"
      (isLeft (bypassDiagnosis lazyBoxDoc entryKey))
  , assert "lazy-box lowering refuses before any method is minted"
      (isLeft (lowerStmEntrySeqBypassMethods lazyBoxDoc synthReq entryAlt))
  , assert "stale-binder terminal refuses"
      (isLeft (bypassDiagnosis (docWithBody staleTerminalBody workerRhs) entryKey))
  , assert "arithmetic tail refuses"
      (isLeft (bypassDiagnosis (docWithBody arithBody workerRhs) entryKey))
  , assert "two-formal worker refuses"
      (isLeft (bypassDiagnosis (docWithBody entryBody twoFormalWorkerRhs) entryKey))
  ]
  where
    plainAlt = RefBodyAlt entryKey 41 Function 1 41 [workerKey] [] ["void"] ["int"]
    badResumeAlt = RefCaseBodyAlt entryKey 41 Function 1 41 [workerKey] [] ["void"] ["int"]
      [CaseResume 43 1 0]
    badCountsAlt = RefCaseBodyAlt entryKey 41 Function 1 41 [workerKey] [] ["void"] ["int"]
      [CaseResume 42 1 1]
    -- A transact-then-observe lookalike: the outer @newTVar#@ case
    -- whose continuation is the bypass body.
    transactDoc =
      let tvBind = local "tv" 0 ["unlifted"]
          initIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "bypassInit" Nothing (Just 0)
          outer =
            soloCase
              (AstOp (PrimOp "newTVar#") [AstVar initIdent, AstVar voidPrim] [AstRep "unlifted"] Nothing)
              (local "ds0" 10 ["unlifted"]) tvBind entryBody
      in docWithBody outer workerRhs
    satLocal = local "sat" 9 ["lifted"]
    localActionBody =
      soloCase
        (AstOp (PrimOp "atomically#") [AstVar (binderIdent satLocal), AstVar voidPrim] [AstRep "lifted"] Nothing)
        (local "ds1" 11 ["lifted"]) boxBind
        (AstCase (AstApp (binderIdent boxBind) []) (local "dsA" 12 ["lifted"]) (AlgAlt iConIdent)
          [AstAlt (DataAlt iConIdent) [rBind]
            (AstCon mkSoloCon [AstVar (binderIdent rBind)] [])])
    badVoidBody =
      soloCase
        (AstOp (PrimOp "atomically#") [AstVar workerIdent, AstVar (binderIdent satLocal)] [AstRep "lifted"] Nothing)
        (local "ds1" 11 ["lifted"]) boxBind
        (AstCase (AstApp (binderIdent boxBind) []) (local "dsA" 12 ["lifted"]) (AlgAlt iConIdent)
          [AstAlt (DataAlt iConIdent) [rBind]
            (AstCon mkSoloCon [AstVar (binderIdent rBind)] [])])
    badUnboxBody =
      soloCase
        (AstOp (PrimOp "atomically#") [AstVar workerIdent, AstVar voidPrim] [AstRep "lifted"] Nothing)
        (local "ds1" 11 ["lifted"]) boxBind
        (AstCase (AstApp (binderIdent boxBind) []) (local "dsA" 12 ["lifted"]) (AlgAlt mkSoloCon)
          [AstAlt (DataAlt mkSoloCon) [rBind]
            (AstCon mkSoloCon [AstVar (binderIdent rBind)] [])])
    staleTerminalBody =
      soloCase
        (AstOp (PrimOp "atomically#") [AstVar workerIdent, AstVar voidPrim] [AstRep "lifted"] Nothing)
        (local "ds1" 11 ["lifted"]) boxBind
        (AstCase (AstApp (binderIdent boxBind) []) (local "dsA" 12 ["lifted"]) (AlgAlt iConIdent)
          [AstAlt (DataAlt iConIdent) [rBind]
            (AstCon mkSoloCon [AstVar (binderIdent boxBind)] [])])
    arithBody =
      soloCase
        (AstOp (PrimOp "atomically#") [AstVar workerIdent, AstVar voidPrim] [AstRep "lifted"] Nothing)
        (local "ds1" 11 ["lifted"]) boxBind
        (AstCase (AstApp (binderIdent boxBind) []) (local "dsA" 12 ["lifted"]) (AlgAlt iConIdent)
          [AstAlt (DataAlt iConIdent) [rBind]
            (AstCase
              (AstOp (PrimOp "*#") [AstVar (binderIdent rBind), AstLitArg (NumberLiteral "int" "2")] [AstRep "int"] Nothing)
              (local "m" 6 ["int"]) (MultiAlt 1)
              [AstAlt (DataAlt mkSoloCon) [local "mAlt" 7 ["int"]]
                (AstCon mkSoloCon [AstVar (binderIdent rBind)] [])])])
    twoFormalWorkerRhs = AstClosure "reentrant" "dont-care" [] [local "tvf" 0 ["unlifted"], voidFormal]
      (AstApp contIdent []) (Just [AstRep "lifted"]) Nothing

admissionsPin :: IO Bool
admissionsPin = assert "retry-bypass admissions are the sibling proposed triples"
  (all (`elem` AppLower.proposedStmAppAdmissions) proposedStmEntrySeqBypassAdmissions)

-- ------------------------------------------------- branch value

branchIdent :: AstIdent
branchIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wentryBranch" Nothing (Just 0)

branchKey :: LM.Identity
branchKey = LM.Identity "binding" "test-unit" "Worker" "wentryBranch" "v" (Just 0) Nothing

branchWorkerIdent :: AstIdent
branchWorkerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "branchWorker" Nothing (Just 0)

branchWorkerKey :: LM.Identity
branchWorkerKey = LM.Identity "binding" "test-unit" "Worker" "branchWorker" "v" (Just 0) Nothing

branchIntBind :: AstBinder
branchIntBind = local "ww1" 5 ["int"]

branchSatBind :: AstBinder
branchSatBind = local "wentryBranch_sat" 0 ["lifted"]

branchBody :: AstExpr
branchBody =
  AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [branchIntBind]
      (AstLet False [AstBind branchSatBind branchBoxRhs] branchTerminal)]
  where
    branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
    branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []

-- | Rebuild the synthetic document around the branch entry, keeping
-- the worker and constructor table identical.
branchDocWithBody :: AstExpr -> AstDoc
branchDocWithBody body = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder branchIdent [AstRep "lifted"] (Just True))
      (AstClosure "reentrant" "dont-care" [] [voidFormal] body (Just [AstRep "lifted"]) Nothing)]
  , AstBindGroup False [AstBind (AstBinder branchWorkerIdent [AstRep "lifted"] (Just True)) workerRhs]
  ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])]
    [AstTycon iTyconIdent [(iConIdent, 1)]] []

branchDoc :: AstDoc
branchDoc = branchDocWithBody branchBody

twoArgBranchBody :: AstExpr
twoArgBranchBody =
  AstCase (AstApp branchWorkerIdent [AstVar voidPrim, AstVar voidPrim])
    (local "wild" 6 ["int"]) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [branchIntBind]
      (AstLet False [AstBind branchSatBind branchBoxRhs] branchTerminal)]
  where
    branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
    branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []

recursiveBoxBranchBody :: AstExpr
recursiveBoxBranchBody =
  AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
    [AstAlt (DataAlt mkSoloCon) [branchIntBind]
      (AstLet True [AstBind branchSatBind branchBoxRhs] branchTerminal)]
  where
    branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
    branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []

lazyBoxBranchDoc :: AstDoc
lazyBoxBranchDoc = case branchDoc of
  AstDoc version unit modul header items _ tycons externals ->
    AstDoc version unit modul header items
      [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "lifted"])]
      tycons externals

directConBranchBody :: AstExpr
directConBranchBody = AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "11")] []

expectedBranchShape :: BypassBranchShape
expectedBranchShape = BypassBranchShape branchKey branchWorkerIdent branchWorkerKey
  (binderIdent branchIntBind) iConIdent

branchPositiveShape :: IO Bool
branchPositiveShape = and <$> sequence
  [ assert "retry-bypass branch proves the worker-call rebox shape"
      (bypassBranchDiagnosis branchDoc branchKey == Right expectedBranchShape)
  , assert "retry-bypass branch facts carry the shape"
      (bypassBranchFacts branchDoc branchKey == Just expectedBranchShape)
  , assert "retry-bypass branch shape selects the entry"
      (bypassBranchShape branchDoc branchKey)
  , assert "retry-bypass entry is not the branch family"
      (isLeft (bypassBranchDiagnosis synthDoc entryKey))
  , assert "retry-bypass branch is not the entry family"
      (isLeft (bypassDiagnosis branchDoc branchKey))
  ]

branchRefusalTable :: IO Bool
branchRefusalTable = and <$> sequence
  [ assert "int result refuses (branch value is the lifted box)"
      (bypassBranchDiagnosis (branchDocWithReps (Just [AstRep "int"])) branchKey
        == Left "stm retry-bypass branch value result is not lifted")
  , assert "two-formal entry refuses"
      (bypassBranchDiagnosis twoFormalBranchDoc branchKey
        == Left "stm retry-bypass branch value does not take exactly one erased void formal")
  , assert "dead-end marker refuses"
      (bypassBranchDiagnosis deadEndBranchDoc branchKey
        == Left "stm retry-bypass branch value carries a dead-end marker")
  , assert "free variable refuses"
      (bypassBranchDiagnosis freeBranchDoc branchKey
        == Left "stm retry-bypass branch value closes over a free variable")
  , assert "primop scrutinee refuses"
      (bypassBranchDiagnosis (branchDocWithBody primopBranchBody) branchKey
        == Left "stm retry-bypass branch scrutinee is not the worker application")
  , assert "two-argument scrutinee refuses"
      (bypassBranchDiagnosis (branchDocWithBody twoArgBranchBody) branchKey
        == Left "stm retry-bypass branch scrutinee is not the single void application")
  , assert "wrong alternative constructor refuses"
      (bypassBranchDiagnosis (branchDocWithBody wrongAltBranchBody) branchKey
        == Left "stm retry-bypass branch alternative does not case on MkSolo#")
  , assert "non-void token refuses"
      (bypassBranchDiagnosis (branchDocWithBody badVoidBranchBody) branchKey
        == Left "stm retry-bypass branch void token is not the erased void token")
  , assert "local worker refuses (action must be the owned global)"
      (bypassBranchDiagnosis (branchDocWithBody localWorkerBranchBody) branchKey
        == Left "stm retry-bypass branch worker is not an owned top-level value")
  , assert "two-bind box let refuses"
      (bypassBranchDiagnosis (branchDocWithBody twoBoxBranchBody) branchKey
        == Left "stm retry-bypass branch box let does not bind exactly one box")
  , assert "recursive box group refuses"
      (bypassBranchDiagnosis (branchDocWithBody recursiveBoxBranchBody) branchKey
        == Left "stm retry-bypass branch box group is recursive")
  , assert "stale-binder box refuses"
      (bypassBranchDiagnosis (branchDocWithBody staleBoxBranchBody) branchKey
        == Left "stm retry-bypass branch box does not wrap the unboxed int")
  , assert "lazy-box constructor refuses (never casts a thunk)"
      (bypassBranchDiagnosis lazyBoxBranchDoc branchKey
        == Left "stm retry-bypass branch box constructor is not a source-declared single-int constructor")
  , assert "stale-binder terminal refuses"
      (bypassBranchDiagnosis (branchDocWithBody staleTerminalBranchBody) branchKey
        == Left "stm retry-bypass terminal is not the MkSolo wrap of the unboxed int")
  , assert "direct constructor body refuses (no enclosing worker case)"
      (bypassBranchDiagnosis (branchDocWithBody directConBranchBody) branchKey
        == Left "stm retry-bypass branch value body is not the worker case")
  ]
  where
    branchDocWithReps :: Maybe [AstRep] -> AstDoc
    branchDocWithReps reps = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder branchIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [voidFormal] branchBody reps Nothing)]
      , AstBindGroup False [AstBind (AstBinder branchWorkerIdent [AstRep "lifted"] (Just True)) workerRhs]
      ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])] [] []
    twoFormalBranchDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder branchIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [local "tvf" 0 ["unlifted"], voidFormal]
            branchBody (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder branchWorkerIdent [AstRep "lifted"] (Just True)) workerRhs]
      ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])] [] []
    deadEndBranchDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder branchIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [voidFormal] branchBody (Just [AstRep "lifted"]) (Just True))]
      , AstBindGroup False [AstBind (AstBinder branchWorkerIdent [AstRep "lifted"] (Just True)) workerRhs]
      ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])] [] []
    freeBranchDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder branchIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [binderIdent (local "tv" 9 ["unlifted"])] [voidFormal]
            branchBody (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder branchWorkerIdent [AstRep "lifted"] (Just True)) workerRhs]
      ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])] [] []
    primopBranchBody =
      AstCase (AstOp (PrimOp "catchSTM#")
        [AstVar branchWorkerIdent, AstVar voidPrim, AstVar voidPrim] [AstRep "lifted"] Nothing)
        (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind branchBoxRhs] branchTerminal)]
      where
        branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
        branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []
    wrongAltBranchBody =
      AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt iConIdent) [branchIntBind]
          (AstLet False [AstBind branchSatBind branchBoxRhs] branchTerminal)]
      where
        branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
        branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []
    badVoidBranchBody =
      AstCase (AstApp branchWorkerIdent [AstVar (binderIdent branchSatBind)])
        (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind branchBoxRhs] branchTerminal)]
      where
        branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
        branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []
    localSatBind = local "sat" 9 ["lifted"]
    localWorkerBranchBody =
      AstCase (AstApp (binderIdent localSatBind) [AstVar voidPrim])
        (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind branchBoxRhs] branchTerminal)]
      where
        branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
        branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []
    twoBoxBranchBody =
      AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind branchBoxRhs, AstBind localSatBind workerRhs] branchTerminal)]
      where
        branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
        branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []
    staleBoxBranchBody =
      AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind staleBoxRhs] branchTerminal)]
      where
        staleBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent localSatBind)] Nothing
        branchTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []
    staleTerminalBranchBody =
      AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind branchBoxRhs] staleTerminal)]
      where
        branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
        staleTerminal = AstCon mkSoloCon [AstVar (binderIdent branchIntBind)] []
-- ------------------------------------------------- branch lowering

branchCtorId :: LM.Identity
branchCtorId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

branchAlt :: RefBodyAlt
branchAlt = RefCaseBodyAlt branchKey 51 Function 1 51 [branchWorkerKey] [] ["void"] ["lifted"]
  [CaseWordResultResume 52 0 0 1]

branchEntryRow :: ModuleBinding
branchEntryRow = ModuleBinding branchKey LM.KindFunction (Just 51) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [branchWorkerKey] Nothing
  (Just (BodyInfo "b51.info" ["void"] [] Nothing))

branchWorkerRow :: ModuleBinding
branchWorkerRow = ModuleBinding branchWorkerKey LM.KindFunction (Just 7) (Just 1)
  (Just ["void"]) Nothing Nothing Nothing [branchWorkerKey] Nothing Nothing

branchReq :: ModuleRequest
branchReq = ModuleRequest "test-unit" "Worker"
  (replicate 64 'a') (replicate 64 'b') [branchKey] Nothing [] [] [] [LM.Constructor branchCtorId 1 ["int"]] []
  [branchEntryRow, branchWorkerRow] [branchKey, branchWorkerKey] [] [] [branchAlt]

-- | The request carrying a variant body alternative under test.
branchReqFor :: RefBodyAlt -> ModuleRequest
branchReqFor alt_ = branchReq { mrBodyAlts = [alt_] }

branchPositiveLower :: IO Bool
branchPositiveLower = case lowerBypassBranchMethods branchDoc branchReq branchAlt of
  Left err -> assert ("retry-bypass branch lowering refused: " ++ err) False
  Right [entry, resume] -> and <$> sequence
    [ assert "branch entry method name and infos"
        (fmName entry == "b51" && fmInfos entry == take 1 (bypassBranchMethodInfos 51))
    , assert "branch resume method name and infos"
        (fmName resume == "b52" && fmInfos resume == bypassBranchResumeInfos 51)
    , assert "branch entry emits the worker capture plus the generic void transfer"
        (let code = concatMap show (fmCode entry)
         in all (`isInfixOf` code) ["ofFunction", "pushInfo", "applyVoid"]
            && not ("FInvokeSpecial \"ghcjvm.rts.Pap\"" `isInfixOf` code))
    , assert "branch entry carries no STM transaction frame"
        (not (any (`isInfixOf` concatMap show (fmCode entry))
          ["AtomicallyFrame", "enterNullaryAction", "newTVar"]))
    , assert "branch resume stages the delivered word without casting"
        (let code = concatMap show (fmCode resume)
         in "FArrayLoadLong" `isInfixOf` code
            && not ("CheckCast" `isInfixOf` code))
    , assert "branch resume allocates the source I# cell with charge"
        (all (`isInfixOf` concatMap show (fmCode resume))
          ["Con$W1", "chargeAfterSuccess", "FArrayStore"])
    , assert "branch resume roots the box and returns the enter status"
        (endsWithReturn (fmCode resume)
          && FLdcInt 1 `elem` fmCode resume)
    ]
  Right _ -> assert "retry-bypass branch lowers exactly two methods" False

branchJoinRoundTrip :: IO Bool
branchJoinRoundTrip = case lowerBypassBranchMethods branchDoc branchReq branchAlt of
  Left err -> assert ("retry-bypass branch join prelude refused: " ++ err) False
  Right methods -> assert "retry-bypass branch join re-derives the supplied methods"
    (checkStmEntrySeqBypassBranchJoin branchDoc branchReq branchAlt methods == Right ())

branchLowerRefusalTable :: IO Bool
branchLowerRefusalTable = and <$> sequence
  [ assert "plain alternative refuses (no resume claim)"
      (isLeft (lowerBypassBranchMethods branchDoc (branchReqFor plainBranchAlt) plainBranchAlt))
  , assert "ref resume carrier refuses (branch resume is the word-result carrier)"
      (isLeft (lowerBypassBranchMethods branchDoc (branchReqFor refCarrierAlt) refCarrierAlt))
  , assert "wrong result-word count refuses"
      (isLeft (lowerBypassBranchMethods branchDoc (branchReqFor wrongWordsAlt) wrongWordsAlt))
  , assert "int result spell refuses (branch value is the lifted box)"
      (isLeft (lowerBypassBranchMethods branchDoc (branchReqFor intResultAlt) intResultAlt))
  , assert "missing I# descriptor refuses"
      (lowerBypassBranchMethods branchDoc (branchReq { mrConstructors = [] }) branchAlt
        == Left "stm retry-bypass branch request lacks the source I# descriptor")
  , assert "ambiguous I# descriptor refuses"
      (lowerBypassBranchMethods branchDoc
        (branchReq { mrConstructors = [LM.Constructor branchCtorId 1 ["int"], LM.Constructor branchCtorId 1 ["int"]] })
        branchAlt
        == Left "stm retry-bypass branch request I# descriptor is ambiguous")
  , assert "wrong-tag I# descriptor refuses"
      (lowerBypassBranchMethods branchDoc
        (branchReq { mrConstructors = [LM.Constructor branchCtorId 2 ["int"]] }) branchAlt
        == Left "stm retry-bypass branch request I# descriptor disagrees with the source layout")
  , assert "colliding worker label refuses"
      (lowerBypassBranchMethods branchDoc collidingWorkerReq branchAlt
        == Left "stm retry-bypass branch worker label collides with the resume placement")
  , assert "two-argument scrutinee refuses lowering (worker-case geometry)"
      (lowerBypassBranchMethods (branchDocWithBody twoArgBranchBody) branchReq branchAlt
        == Left "stm retry-bypass branch scrutinee is not the single void application")
  , assert "direct constructor body refuses lowering (no enclosing worker case)"
      (lowerBypassBranchMethods (branchDocWithBody directConBranchBody) branchReq branchAlt
        == Left "stm retry-bypass branch value body is not the worker case")
  , assert "free-variable branch refuses lowering"
      (lowerBypassBranchMethods freeBranchLowerDoc branchReq branchAlt
        == Left "stm retry-bypass branch value closes over a free variable")
  , assert "recursive box group refuses lowering"
      (lowerBypassBranchMethods (branchDocWithBody recursiveBoxBranchBody) branchReq branchAlt
        == Left "stm retry-bypass branch box group is recursive")
  , assert "lazy-box branch refuses lowering before any method is minted"
      (lowerBypassBranchMethods lazyBoxBranchDoc branchReq branchAlt
        == Left "stm retry-bypass branch box constructor is not a source-declared single-int constructor")
  , assert "declared-but-not-single-int box constructor refuses (box-constructor source-declaredness)"
      (bypassBranchDiagnosis (branchDocWithBody boxConMkSoloBranchBody) branchKey
        == Left "stm retry-bypass branch box constructor is not a source-declared single-int constructor")
  , assert "non-MkSolo terminal refuses"
      (bypassBranchDiagnosis (branchDocWithBody nonSoloTerminalBranchBody) branchKey
        == Left "stm retry-bypass terminal is not the MkSolo wrap of the unboxed int")
  , assert "wrong-tag tycon binding refuses lowering"
      (lowerBypassBranchMethods badTagTyconDoc branchReq branchAlt
        == Left "stm retry-bypass branch box tycon does not uniquely bind the box constructor")
  ]
  where
    plainBranchAlt = RefBodyAlt branchKey 51 Function 1 51 [branchWorkerKey] [] ["void"] ["lifted"]
    refCarrierAlt = RefCaseBodyAlt branchKey 51 Function 1 51 [branchWorkerKey] [] ["void"] ["lifted"]
      [CaseResume 52 1 0]
    wrongWordsAlt = RefCaseBodyAlt branchKey 51 Function 1 51 [branchWorkerKey] [] ["void"] ["lifted"]
      [CaseWordResultResume 52 0 0 0]
    intResultAlt = RefCaseBodyAlt branchKey 51 Function 1 51 [branchWorkerKey] [] ["void"] ["int"]
      [CaseWordResultResume 52 0 0 1]
    collidingWorkerReq = branchReq
      { mrBindings = [branchEntryRow, collidingWorkerRow] }
    collidingWorkerRow = ModuleBinding branchWorkerKey LM.KindFunction (Just 52) (Just 1)
      (Just ["void"]) Nothing Nothing Nothing [branchWorkerKey] Nothing Nothing
    freeBranchLowerDoc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder branchIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [binderIdent (local "tv" 9 ["unlifted"])] [voidFormal]
            branchBody (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder branchWorkerIdent [AstRep "lifted"] (Just True)) workerRhs]
      ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])]
        [AstTycon iTyconIdent [(iConIdent, 1)]] []
    badTagTyconDoc = case branchDoc of
      AstDoc version unit modul header items cons _ externals ->
        AstDoc version unit modul header items cons [AstTycon iTyconIdent [(iConIdent, 2)]] externals
    boxConMkSoloBranchBody =
      AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind boxMkSoloRhs] branchBoxTerminal)]
      where
        boxMkSoloRhs = AstConRhs "current" mkSoloCon [AstVar (binderIdent branchIntBind)] Nothing
        branchBoxTerminal = AstCon mkSoloCon [AstVar (binderIdent branchSatBind)] []
    nonSoloTerminalBranchBody =
      AstCase (AstApp branchWorkerIdent [AstVar voidPrim]) (local "wild" 6 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [branchIntBind]
          (AstLet False [AstBind branchSatBind branchBoxRhs] nonSoloTerminal)]
      where
        branchBoxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent branchIntBind)] Nothing
        nonSoloTerminal = AstCon iConIdent [AstVar (binderIdent branchSatBind)] []
