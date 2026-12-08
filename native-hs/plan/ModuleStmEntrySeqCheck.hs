-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the whole-entry STM sequencing spine.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@, helper SHA
-- @00f3bcc630685bbb3d42604c818f23c13832781f44d617afa0de25c290b2f248@):
-- binder representations, @dont-care@ cost centres, @MkSolo#@
-- constructor identities, primop names, the global @void#@ token, and
-- the absent @dead_end@ on entries. The arithmetic tail follows the
-- pinned capture: @PrimAlt Int@ with one binderless @DefaultAlt@,
-- the int on the case binder, and the terminal @MkSolo#@ wrap of the
-- @+#@ case binder. The positives pin recognition facts, the exact
-- emitted op lists (including the force-before-unbox chain: neither
-- force resume casts, each box is unboxed only after its entry
-- returns the forced value) and the join re-derivation; the refusal
-- table pins the first deviation of every non-member shape,
-- including the pre-correction @MultiAlt@\/@MkSolo#@ arithmetic guess
-- and lazy-box unbox positions that never reach a cast.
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
  , AstAltCon (DataAlt, DefaultAlt)
  , AstAltType (MultiAlt, AlgAlt, PrimAlt)
  , AstConstructor (AstConstructor)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , CaseResume (CaseResume, CaseWordResume)
  )
import ModuleStmEntrySeq
import qualified ModuleStmAppLower as AppLower

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveLower
    , joinRoundTrip
    , refusalTable
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmEntrySeqCheck: FAILED" >> ioError (userError "entry-seq checks failed"))
  putStrLn "ModuleStmEntrySeqCheck: focused checks passed"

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

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

entryIdent :: AstIdent
entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wentrySeq" Nothing (Just 0)

entryKey :: LM.Identity
entryKey = LM.Identity "binding" "test-unit" "Worker" "wentrySeq" "v" (Just 0) Nothing

workerIdent :: AstIdent
workerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "seqWorker" Nothing (Just 0)

workerKey :: LM.Identity
workerKey = LM.Identity "binding" "test-unit" "Worker" "seqWorker" "v" (Just 0) Nothing

contIdent :: AstIdent
contIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "seqCont" Nothing (Just 0)

initialIdent :: AstIdent
initialIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "seqInit" Nothing (Just 0)

initialKey :: LM.Identity
initialKey = LM.Identity "binding" "test-unit" "Worker" "seqInit" "v" (Just 0) Nothing

trivialRhs :: AstRhs
trivialRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
  (AstApp contIdent []) (Just [AstRep "lifted"]) Nothing

workerRhs :: AstRhs
workerRhs = AstClosure "reentrant" "dont-care" [] [local "tvf" 0 ["unlifted"], voidFormal]
  (AstApp contIdent [AstVar (binderIdent (local "tvf" 0 ["unlifted"]))]) (Just [AstRep "lifted"]) Nothing

soloCase :: AstExpr -> AstBinder -> AstBinder -> AstExpr -> AstExpr
soloCase scrut dsBind altBind cont =
  AstCase scrut dsBind (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [altBind] cont]

-- | One captured arithmetic step: the int result rides the case
-- binder, the alternative is the single binderless @DefaultAlt@
-- under @PrimAlt Int@ (helper SHA @00f3bcc6@).
primCase :: AstExpr -> AstBinder -> AstExpr -> AstExpr
primCase scrut resBind cont =
  AstCase scrut resBind (PrimAlt (AstRep "int")) [AstAlt DefaultAlt [] cont]

tvBind, satBind, rBoxBind, rBind, cBoxBind, cBind, mBind, sBind :: AstBinder
tvBind = local "tv" 0 ["unlifted"]
satBind = local "sat" 1 ["lifted"]
rBoxBind = local "rBox" 2 ["lifted"]
rBind = local "r" 3 ["int"]
cBoxBind = local "cBox" 4 ["lifted"]
cBind = local "c" 5 ["int"]
mBind = local "m" 6 ["int"]
sBind = local "s" 7 ["int"]

entryBody :: AstExpr
entryBody = entryBodyWith arithCont
  where
    arithCont =
      primCase
        (AstOp (PrimOp "*#") [AstVar (binderIdent rBind), AstLitArg (NumberLiteral "int" "100")] [AstRep "int"] Nothing)
        mBind
        (primCase
          (AstOp (PrimOp "+#") [AstVar (binderIdent mBind), AstVar (binderIdent cBind)] [AstRep "int"] Nothing)
          sBind
          (AstCon mkSoloCon [AstVar (binderIdent sBind)] []))

-- | The entry spine above a variant arithmetic tail, so refusal rows
-- pin the first deviation of every non-member tail shape.
entryBodyWith :: AstExpr -> AstExpr
entryBodyWith arithCont =
  soloCase
    (AstOp (PrimOp "newTVar#") [AstVar initialIdent, AstVar voidPrim] [AstRep "unlifted"] Nothing)
    (local "ds0" 10 ["unlifted"]) tvBind
    (AstLet False [AstBind satBind satRhs] satCont)
  where
    satRhs = AstClosure "reentrant" "dont-care" [binderIdent tvBind] [voidFormal]
      (AstApp workerIdent [AstVar (binderIdent tvBind), AstVar voidPrim])
      (Just [AstRep "lifted"]) Nothing
    satCont =
      soloCase
        (AstOp (PrimOp "atomically#") [AstVar (binderIdent satBind), AstVar voidPrim] [AstRep "lifted"] Nothing)
        (local "ds1" 11 ["lifted"]) rBoxBind
        (AstCase (AstApp (binderIdent rBoxBind) []) (local "dsA" 12 ["lifted"]) (AlgAlt iConIdent)
          [AstAlt (DataAlt iConIdent) [rBind] readCont])
    readCont =
      soloCase
        (AstOp (PrimOp "readTVarIO#") [AstVar (binderIdent tvBind), AstVar voidPrim] [AstRep "lifted"] Nothing)
        (local "ds2" 13 ["lifted"]) cBoxBind
        (AstCase (AstApp (binderIdent cBoxBind) []) (local "dsB" 14 ["lifted"]) (AlgAlt iConIdent)
          [AstAlt (DataAlt iConIdent) [cBind] arithCont])

synthDoc :: AstDoc
synthDoc = docWithBody entryBody

-- | Rebuild the synthetic document around a variant entry body,
-- keeping the worker, initial value and constructor table identical.
docWithBody :: AstExpr -> AstDoc
docWithBody body = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder entryIdent [AstRep "lifted"] (Just True))
      (AstClosure "reentrant" "dont-care" [] [voidFormal] body (Just [AstRep "int"]) Nothing)]
  , AstBindGroup False [AstBind (AstBinder workerIdent [AstRep "lifted"] (Just True)) workerRhs]
  , AstBindGroup False [AstBind (AstBinder initialIdent [AstRep "lifted"] (Just True)) trivialRhs]
  , AstBindGroup False [AstBind (AstBinder contIdent [AstRep "lifted"] (Just True)) trivialRhs]
  ] [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "int"])] [] []

-- | The synthetic document with the box constructor declared lazy
-- (one @lifted@ field instead of one @int@ field): the unbox
-- positions must refuse, so a thunk box never reaches the
-- force-chain unbox and its cast.
lazyBoxDoc :: AstDoc
lazyBoxDoc = case synthDoc of
  AstDoc version unit modul header items _ tycons externals ->
    AstDoc version unit modul header items
      [AstConstructor iConIdent iConIdent 1 1 (FieldReps [AstRep "lifted"])]
      tycons externals

entryAlt :: RefBodyAlt
entryAlt = RefCaseBodyAlt entryKey 41 Function 1 41 [workerKey, initialKey] [] ["void"] ["int"]
  (entrySeqResumes 41)

synthReq :: ModuleRequest
synthReq = ModuleRequest "test-unit" "Worker"
  (replicate 64 'a') (replicate 64 'b') [entryKey] Nothing [] [LM.StaticEntry initialKey "static"] [] [] []
  [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 1)
      (Just ["void"]) (Just ["int"]) Nothing Nothing [workerKey, initialKey] Nothing
      (Just (BodyInfo "b41.info" ["void"] [] Nothing))
  , ModuleBinding workerKey LM.KindFunction (Just 7) (Just 2)
      (Just ["unlifted", "void"]) Nothing Nothing Nothing [workerKey] Nothing Nothing
  ] [entryKey, workerKey, initialKey] [] [] [entryAlt]

expectedShape :: EntrySeqShape
expectedShape = EntrySeqShape entryKey workerIdent workerKey initialIdent initialKey
  (binderIdent tvBind) (binderIdent satBind)
  (binderIdent rBind) (binderIdent cBind) 100 (binderIdent sBind) iConIdent

positiveShape :: IO Bool
positiveShape = assert "entry-seq proves the transact-then-observe shape"
  (entrySeqDiagnosis synthDoc entryKey == Right expectedShape)

positiveLower :: IO Bool
positiveLower = case lowerStmEntrySeqMethods synthDoc synthReq entryAlt of
  Left err -> assert ("entry-seq lowering refused: " ++ err) False
  Right [entry, forceAtom, forceRead, terminal] -> and <$> sequence
    [ assert "entry method name and infos"
        (fmName entry == "b41" && fmInfos entry == take 1 (entrySeqMethodInfos 41))
    , assert "resume method names and infos"
        (all (\(got, want) -> fmName got == want)
          (zip [forceAtom, forceRead, terminal] ["b42", "b43", "b44"])
          && concatMap fmInfos [forceAtom, forceRead, terminal] == entrySeqResumeInfos 41)
    , assert "entry emits the four proposed effects"
        (all (`isInfixOf` concatMap show (fmCode entry))
          ["AtomicallyFrame", "enterNullaryAction", "newTVar", "descriptor"])
    , assert "entry installs the kept-frame resume"
        ("pushInfo" `isInfixOf` concatMap show (fmCode entry))
    , assert "force-atom stages the box and ENTERs without casting"
        (let code = concatMap show (fmCode forceAtom)
         in all (`isInfixOf` code) ["pushInfo", "FLdcInt 1"]
            && not ("CheckCast" `isInfixOf` code)
            && not ("readTVarIO" `isInfixOf` code))
    , assert "force-atom stages array,index,value in order"
        (entrySeqStageWindow `entrySeqSublistOf` fmCode forceAtom)
    , assert "force-read observes then stages the second ENTER with one unbox"
        (let code = concatMap show (fmCode forceRead)
         in all (`isInfixOf` code) ["readTVarIO", "pushW", "pushInfo", "FLdcInt 1", "CheckCast", "ghcjvm.rts.TVar"])
    , assert "terminal replays source arithmetic and publishes the word"
        (all (`isInfixOf` concatMap show (fmCode terminal)) ["FLMul", "FLAdd", "FArrayStoreLong"])
    , assert "terminal returns the dispatcher status"
        (endsWithReturn (fmCode terminal)
          && FLdcInt 2 `elem` fmCode terminal)
    ]
  Right _ -> assert "entry-seq lowers exactly four methods" False

-- | The exact ordered stage window (@aastore@ consumes
-- array,index,value in that order).
entrySeqStageWindow :: [FinishedOp]
entrySeqStageWindow =
  [ FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FArrayStore
  ]

entrySeqSublistOf :: Eq a => [a] -> [a] -> Bool
entrySeqSublistOf needle haystack = any (entrySeqIsPrefixOf needle) (entrySeqTails haystack)

entrySeqIsPrefixOf :: Eq a => [a] -> [a] -> Bool
entrySeqIsPrefixOf [] _ = True
entrySeqIsPrefixOf _ [] = False
entrySeqIsPrefixOf (x : xs) (y : ys) = x == y && entrySeqIsPrefixOf xs ys

entrySeqTails :: [a] -> [[a]]
entrySeqTails [] = [[]]
entrySeqTails l@(_ : xs) = l : entrySeqTails xs

joinRoundTrip :: IO Bool
joinRoundTrip = case lowerStmEntrySeqMethods synthDoc synthReq entryAlt of
  Left err -> assert ("entry-seq join prelude refused: " ++ err) False
  Right methods -> assert "entry-seq join re-derives the supplied methods"
    (checkStmEntrySeqJoin synthDoc synthReq entryAlt methods == Right ())

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "plain alternative refuses (no resume claim)"
      (isLeft (lowerStmEntrySeqMethods synthDoc synthReq plainAlt))
  , assert "wrong resume claim refuses"
      (isLeft (lowerStmEntrySeqMethods synthDoc synthReq badResumeAlt))
  , assert "word resume with a saved ref refuses (frozen CaseWordResume shape)"
      (isLeft (lowerStmEntrySeqMethods synthDoc synthReq savedRefWordAlt))
  , assert "retry-bypass skeleton is not the family"
      (isLeft (entrySeqDiagnosis synthDoc bypassKey))
  , assert "pre-correction MultiAlt multiply tail refuses"
      (isLeft (entrySeqDiagnosis (docWithBody (entryBodyWith multiAltArith)) entryKey))
  , assert "pre-correction MultiAlt add tail refuses"
      (isLeft (entrySeqDiagnosis (docWithBody (entryBodyWith multiAltAdd)) entryKey))
  , assert "arithmetic alt binder refuses (result must ride the case binder)"
      (isLeft (entrySeqDiagnosis (docWithBody (entryBodyWith altBinderArith)) entryKey))
  , assert "DataAlt arithmetic alternative refuses"
      (isLeft (entrySeqDiagnosis (docWithBody (entryBodyWith dataAltArith)) entryKey))
  , assert "wrong PrimAlt rep refuses"
      (isLeft (entrySeqDiagnosis (docWithBody (entryBodyWith wrongRepArith)) entryKey))
  , assert "stale-binder terminal refuses"
      (isLeft (entrySeqDiagnosis (docWithBody (entryBodyWith staleTerminal)) entryKey))
  , assert "lazy-box unbox constructor refuses (never casts a thunk)"
      (isLeft (entrySeqDiagnosis lazyBoxDoc entryKey))
  , assert "lazy-box lowering refuses before any method is minted"
      (isLeft (lowerStmEntrySeqMethods lazyBoxDoc synthReq entryAlt))
  , assert "nested sat catchSTM body is not the transact-then-observe family"
      (entrySeqDiagnosis (docWithBody nestedCatchBody) entryKey
        == Left "stm atomically# entry has no atomically# case scrutinee")
  , assert "worker-case branch value body is not the transact-then-observe family"
      (entrySeqDiagnosis (docWithBody branchValueBody) entryKey
        == Left "stm atomically# entry has no atomically# case scrutinee")
  ]
  where
    plainAlt = RefBodyAlt entryKey 41 Function 1 41 [workerKey, initialKey] [] ["void"] ["int"]
    badResumeAlt = RefCaseBodyAlt entryKey 41 Function 1 41 [workerKey, initialKey] [] ["void"] ["int"]
      [CaseResume 43 1 1]
    savedRefWordAlt = RefCaseBodyAlt entryKey 41 Function 1 41 [workerKey, initialKey] [] ["void"] ["int"]
      [CaseResume 42 1 1, CaseResume 43 1 1, CaseWordResume 44 1 1 1]
    bypassKey = LM.Identity "binding" "test-unit" "Worker" "seqCont" "v" (Just 0) Nothing
    mulScrut = AstOp (PrimOp "*#") [AstVar (binderIdent rBind), AstLitArg (NumberLiteral "int" "100")] [AstRep "int"] Nothing
    addScrut = AstOp (PrimOp "+#") [AstVar (binderIdent mBind), AstVar (binderIdent cBind)] [AstRep "int"] Nothing
    goodAdd = primCase addScrut sBind (AstCon mkSoloCon [AstVar (binderIdent sBind)] [])
    -- The pre-correction guess: @MultiAlt@\/@MkSolo#@ with the
    -- result on an alternative binder.
    multiAltArith =
      soloCase mulScrut (local "ds3" 15 ["int"]) mBind goodAdd
    multiAltAdd =
      primCase mulScrut mBind
        (soloCase addScrut (local "ds4" 16 ["int"]) sBind
          (AstCon mkSoloCon [AstVar (binderIdent sBind)] []))
    -- @PrimAlt@\/@DefaultAlt@ but the result rides an alternative
    -- binder instead of the case binder.
    altBinderArith =
      AstCase mulScrut (local "ds3" 15 ["int"]) (PrimAlt (AstRep "int"))
        [AstAlt DefaultAlt [mBind] goodAdd]
    -- @PrimAlt@ with a data alternative.
    dataAltArith =
      AstCase mulScrut mBind (PrimAlt (AstRep "int"))
        [AstAlt (DataAlt mkSoloCon) [] goodAdd]
    -- @PrimAlt@ over the wrong representation.
    wrongRepArith =
      AstCase mulScrut mBind (PrimAlt (AstRep "word"))
        [AstAlt DefaultAlt [] goodAdd]
    -- The terminal wraps a stale binder instead of the @+#@ case
    -- binder.
    staleTerminal =
      primCase mulScrut mBind
        (primCase addScrut sBind (AstCon mkSoloCon [AstVar (binderIdent mBind)] []))
    -- A nested sat spine ending in a @catchSTM#@ primop (the
    -- write-protected geometry): no @atomically#@ site, so the
    -- transact-then-observe gate refuses before any placement.
    nestedCatchBody =
      AstLet False [AstBind satBind satRhs] nestedCatchOp
      where
        satRhs = AstClosure "reentrant" "dont-care" [binderIdent tvBind] [voidFormal]
          (AstApp workerIdent [AstVar (binderIdent tvBind), AstVar voidPrim])
          (Just [AstRep "lifted"]) Nothing
        nestedCatchOp = AstOp (PrimOp "catchSTM#")
          [AstVar (binderIdent satBind), AstVar workerIdent, AstVar voidPrim]
          [AstRep "lifted"] Nothing
    -- A worker-case branch value ending in a constructor (the
    -- retry-bypass 11 value path): no @atomically#@ site, so the
    -- transact-then-observe gate refuses before any placement.
    branchValueBody =
      AstCase (AstApp workerIdent [AstVar voidPrim])
        (local "wild" 8 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [rBind]
          (AstLet False [AstBind satBind boxRhs] boxTerminal)]
      where
        boxRhs = AstConRhs "current" iConIdent [AstVar (binderIdent rBind)] Nothing
        boxTerminal = AstCon mkSoloCon [AstVar (binderIdent satBind)] []

admissionsPin :: IO Bool
admissionsPin = assert "entry-seq admissions are the sibling proposed triples"
  (all (`elem` AppLower.proposedStmAppAdmissions) proposedStmEntrySeqAdmissions)
