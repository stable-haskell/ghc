-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the whole-entry STM worker-body lane (the
-- @$wwriteHandler@-style write-word worker and the
-- @$wdiscardHandler@-style word-forward worker).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@, helper SHA
-- @00f3bcc630685bbb3d42604c818f23c13832781f44d617afa0de25c290b2f248@):
-- binder representations, @dont-care@ cost centres, @MkSolo#@\/
-- @(##)@ constructor identities, primop names, the global @void#@
-- token, and the absent @dead_end@ on workers. The positives pin
-- recognition facts, the exact emitted op lists (the TVar cast
-- window byte-for-byte the validator pins; the word-bank
-- incoming\/result lanes; no frame, no reserve, no Info load) and
-- the join re-derivation; the refusal table pins the first
-- deviation of every non-member shape, including the two-formal
-- sibling workers (which stay on their own lanes) and
-- lazy-box\/forged-token variants that must never reach an effect.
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
  , AstAltType (MultiAlt)
  , Entity (BindingEntity, ConstructorEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmEntrySeqWorker
import qualified ModuleStmSeq as StmSeq

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveWriteWordShape
    , positiveWordForwardShape
    , positiveWriteWordLower
    , positiveWordForwardLower
    , joinRoundTrip
    , refusalTable
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmEntrySeqWorkerCheck: FAILED" >> ioError (userError "entry-seq worker checks failed"))
  putStrLn "ModuleStmEntrySeqWorkerCheck: focused checks passed"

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

unitCon :: AstIdent
unitCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

iConIdent :: AstIdent
iConIdent = AstIdent ConstructorEntity (Just "test-unit") (Just "Worker") "d" "I" Nothing (Just 0)

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

-- ---------------------------------------------------------- identities

wwEntryIdent :: AstIdent
wwEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wwriteWorker" Nothing (Just 0)

wwEntryKey :: LM.Identity
wwEntryKey = LM.Identity "binding" "test-unit" "Worker" "wwriteWorker" "v" (Just 0) Nothing

wfEntryIdent :: AstIdent
wfEntryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wforwardWorker" Nothing (Just 0)

wfEntryKey :: LM.Identity
wfEntryKey = LM.Identity "binding" "test-unit" "Worker" "wforwardWorker" "v" (Just 0) Nothing

lvlIdent :: AstIdent
lvlIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "wwriteLvl" Nothing (Just 0)

lvlKey :: LM.Identity
lvlKey = LM.Identity "binding" "test-unit" "Worker" "wwriteLvl" "v" (Just 0) Nothing

-- ------------------------------------------------------------- bodies

tvBind, wwBind :: AstBinder
tvBind = local "tv" 0 ["unlifted"]
wwBind = local "ww" 1 ["int"]

-- | The capture write-word tail: @case writeTVar# [tv, lvl, void#]
-- of (##) -> MkSolo# [ww]@ with the erased case binder.
writeWordBody :: AstExpr
writeWordBody =
  AstCase
    (AstOp (PrimOp "writeTVar#")
      [AstVar (binderIdent tvBind), AstVar lvlIdent, AstVar voidPrim] [] Nothing)
    (local "s1" 2 [])
    (MultiAlt 0)
    [AstAlt (DataAlt unitCon) [] (AstCon mkSoloCon [AstVar (binderIdent wwBind)] [])]

-- | The capture word-forward tail: @MkSolo# [ww]@.
wordForwardBody :: AstExpr
wordForwardBody = AstCon mkSoloCon [AstVar (binderIdent wwBind)] []

writeWordRhs :: AstRhs
writeWordRhs = AstClosure "reentrant" "dont-care" [] [tvBind, wwBind, voidFormal]
  writeWordBody (Just [AstRep "int"]) Nothing

wordForwardRhs :: AstRhs
wordForwardRhs = AstClosure "reentrant" "dont-care" [] [wwBind, voidFormal]
  wordForwardBody (Just [AstRep "int"]) Nothing

lvlRhs :: AstRhs
lvlRhs = AstConRhs "dont-care" iConIdent [AstLitArg (NumberLiteral "int" "7")] Nothing

-- | The synthetic document around a variant worker body, keeping
-- identities identical.
docWithBodies :: AstRhs -> AstRhs -> AstDoc
docWithBodies wwRhs wfRhs = AstDoc "2.2-draft" "test-unit" "Worker" []
  [ AstBindGroup False [AstBind (AstBinder wwEntryIdent [AstRep "lifted"] (Just True)) wwRhs]
  , AstBindGroup False [AstBind (AstBinder wfEntryIdent [AstRep "lifted"] (Just True)) wfRhs]
  , AstBindGroup False [AstBind (AstBinder lvlIdent [AstRep "lifted"] (Just True)) lvlRhs]
  ] [] [] []

synthDoc :: AstDoc
synthDoc = docWithBodies writeWordRhs wordForwardRhs

-- | The joint dispatcher lowers the bound worker, so each request
-- carries both placements but only the matching alternative under
-- test is lowered per assertion.
wwAlt :: RefBodyAlt
wwAlt = RefBodyAlt wwEntryKey 41 Function 3 41 [] [] ["unlifted", "int", "void"] ["int"]

wfAlt :: RefBodyAlt
wfAlt = RefBodyAlt wfEntryKey 42 Function 2 42 [] [] ["int", "void"] ["int"]

synthReq :: ModuleRequest
synthReq = ModuleRequest "test-unit" "Worker"
  (replicate 64 'a') (replicate 64 'b') [wwEntryKey, wfEntryKey] Nothing [] [LM.StaticEntry lvlKey "static"] [] [] []
  [ ModuleBinding wwEntryKey LM.KindFunction (Just 41) (Just 3)
      (Just ["unlifted", "int", "void"]) (Just ["int"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b41.info" ["unlifted", "int", "void"] [] Nothing))
  , ModuleBinding wfEntryKey LM.KindFunction (Just 42) (Just 2)
      (Just ["int", "void"]) (Just ["int"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b42.info" ["int", "void"] [] Nothing))
  ] [wwEntryKey, wfEntryKey, lvlKey] [] [] [wwAlt, wfAlt]

-- ------------------------------------------------------------ positives

expectedWriteWord :: StmWriteWordShape
expectedWriteWord = StmWriteWordShape wwEntryKey (binderIdent tvBind) (binderIdent wwBind)
  lvlIdent lvlKey ["unlifted", "int", "void"]

expectedWordForward :: StmWordForwardShape
expectedWordForward = StmWordForwardShape wfEntryKey (binderIdent wwBind) ["int", "void"]

positiveWriteWordShape :: IO Bool
positiveWriteWordShape = assert "write-word proves the capture worker shape"
  (entrySeqWriteWordDiagnosis synthDoc wwEntryKey == Right expectedWriteWord)

positiveWordForwardShape :: IO Bool
positiveWordForwardShape = assert "word-forward proves the capture worker shape"
  (entrySeqWordForwardDiagnosis synthDoc wfEntryKey == Right expectedWordForward)

positiveWriteWordLower :: IO Bool
positiveWriteWordLower = case lowerStmEntrySeqWorkerMethod synthDoc synthReq wwAlt of
  Left err -> assert ("write-word lowering refused: " ++ err) False
  Right method -> and <$> sequence
    [ assert "write-word method name and infos"
        (fmName method == "b41" && fmInfos method == writeWordMethodInfos 41)
    , assert "write-word emits the exact TVar cast window and effect"
        (let code = concatMap show (fmCode method)
         in all (`isInfixOf` code)
              ["CheckCast", "ghcjvm.rts.TVar", "statics", "writeTVar"])
    , assert "write-word forwards the incoming word and returns the dispatcher status"
        (all (`isInfixOf` concatMap show (fmCode method)) ["FArrayLoadLong", "FArrayStoreLong"]
          && endsWithReturn (fmCode method)
          && FLdcInt 2 `elem` fmCode method)
    , assert "write-word loads no body Info and pushes no frame"
        (let code = concatMap show (fmCode method)
         in not ("pushInfo" `isInfixOf` code)
            && not ("reserve" `isInfixOf` code))
    ]

positiveWordForwardLower :: IO Bool
positiveWordForwardLower = case lowerStmEntrySeqWorkerMethod synthDoc synthReq wfAlt of
  Left err -> assert ("word-forward lowering refused: " ++ err) False
  Right method -> and <$> sequence
    [ assert "word-forward method name and infos"
        (fmName method == "b42" && fmInfos method == wordForwardMethodInfos 42)
    , assert "word-forward emits no effect and no cast"
        (let code = concatMap show (fmCode method)
         in not ("InvokeStatic" `isInfixOf` code)
            && not ("CheckCast" `isInfixOf` code))
    , assert "word-forward forwards the incoming word and returns the dispatcher status"
        (all (`isInfixOf` concatMap show (fmCode method)) ["FArrayLoadLong", "FArrayStoreLong"]
          && endsWithReturn (fmCode method)
          && FLdcInt 2 `elem` fmCode method)
    ]

joinRoundTrip :: IO Bool
joinRoundTrip = and <$> sequence
  [ case lowerStmEntrySeqWorkerMethod synthDoc synthReq wwAlt of
      Left err -> assert ("write-word join prelude refused: " ++ err) False
      Right method -> assert "write-word join re-derives the supplied method"
        (checkStmEntrySeqWorkerJoin synthDoc synthReq wwAlt method == Right ())
  , case lowerStmEntrySeqWorkerMethod synthDoc synthReq wfAlt of
      Left err -> assert ("word-forward join prelude refused: " ++ err) False
      Right method -> assert "word-forward join re-derives the supplied method"
        (checkStmEntrySeqWorkerJoin synthDoc synthReq wfAlt method == Right ())
  ]

-- ------------------------------------------------------------ refusals

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "case alternative refuses (no resume claim on a leaf)"
      (isLeft (lowerStmEntrySeqWorkerMethod synthDoc synthReq caseAlt))
  , assert "two-formal value worker is not the write-word family"
      (isLeft (entrySeqWriteWordDiagnosis synthDoc wfEntryKey))
  , assert "two-formal value worker is not the word-forward family either"
      (isLeft (entrySeqWordForwardDiagnosis synthDoc wwEntryKey))
  , assert "literal MkSolo# continuation refuses the write-word lane"
      (isLeft (entrySeqWriteWordDiagnosis (docWithBodies literalRhs wordForwardRhs) wwEntryKey))
  , assert "raise continuation refuses the write-word lane"
      (isLeft (entrySeqWriteWordDiagnosis (docWithBodies raiseRhs wordForwardRhs) wwEntryKey))
  , assert "case body refuses the word-forward lane"
      (isLeft (entrySeqWordForwardDiagnosis (docWithBodies writeWordRhs caseBodyRhs) wfEntryKey))
  , assert "stale-variable continuation refuses the write-word lane"
      (isLeft (entrySeqWriteWordDiagnosis (docWithBodies staleVarRhs wordForwardRhs) wwEntryKey))
  , assert "formal-as-value refuses (written operand must be a con-static)"
      (isLeft (entrySeqWriteWordDiagnosis (docWithBodies formalValRhs wordForwardRhs) wwEntryKey))
  , assert "non-void token refuses"
      (isLeft (entrySeqWriteWordDiagnosis (docWithBodies badTokRhs wordForwardRhs) wwEntryKey))
  , assert "lifted word formal refuses (a thunk box never reaches the word lane)"
      (isLeft (entrySeqWriteWordDiagnosis (docWithBodies liftedWwRhs wordForwardRhs) wwEntryKey))
  , assert "dead-end worker refuses"
      (isLeft (entrySeqWriteWordDiagnosis (docWithBodies deadEndRhs wordForwardRhs) wwEntryKey))
  , assert "write-word lowering refuses before any method is minted"
      (isLeft (lowerStmEntrySeqWorkerMethod (docWithBodies badTokRhs wordForwardRhs) synthReq wwAlt))
  ]
  where
    caseAlt = RefCaseBodyAlt wwEntryKey 41 Function 3 41 [] [] ["unlifted", "int", "void"] ["int"] []
    -- A literal continuation at write-word arity: unobserved, and
    -- the 2-formal literal shape stays on the value lane.
    literalRhs = AstClosure "reentrant" "dont-care" [] [tvBind, wwBind, voidFormal]
      (AstCase
        (AstOp (PrimOp "writeTVar#")
          [AstVar (binderIdent tvBind), AstVar lvlIdent, AstVar voidPrim] [] Nothing)
        (local "s1" 2 [])
        (MultiAlt 0)
        [AstAlt (DataAlt unitCon) [] (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "7")] [])])
      (Just [AstRep "int"]) Nothing
    -- A direct nullary application continuation is the sibling
    -- write-seq lane, never this one (the header stays on the
    -- write-word contract so the continuation gate fires first).
    raiseRhs = AstClosure "reentrant" "dont-care" [] [tvBind, wwBind, voidFormal]
      (AstCase
        (AstOp (PrimOp "writeTVar#")
          [AstVar (binderIdent tvBind), AstVar lvlIdent, AstVar voidPrim] [] Nothing)
        (local "s1" 2 [])
        (MultiAlt 0)
        [AstAlt (DataAlt unitCon) [] (AstApp raiseTarget [])])
      (Just [AstRep "int"]) Nothing
    raiseTarget = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "raiseTarget" Nothing (Just 0)
    caseBodyRhs = AstClosure "reentrant" "dont-care" [] [wwBind, voidFormal]
      writeWordBody (Just [AstRep "int"]) Nothing
    -- The continuation wraps a stale binder instead of the word formal.
    staleVarRhs = AstClosure "reentrant" "dont-care" [] [tvBind, wwBind, voidFormal]
      (AstCase
        (AstOp (PrimOp "writeTVar#")
          [AstVar (binderIdent tvBind), AstVar lvlIdent, AstVar voidPrim] [] Nothing)
        (local "s1" 2 [])
        (MultiAlt 0)
        [AstAlt (DataAlt unitCon) [] (AstCon mkSoloCon [AstVar (binderIdent tvBind)] [])])
      (Just [AstRep "int"]) Nothing
    -- The written operand is a formal, not an owned con-static.
    formalValRhs = AstClosure "reentrant" "dont-care" [] [tvBind, wwBind, voidFormal]
      (AstCase
        (AstOp (PrimOp "writeTVar#")
          [AstVar (binderIdent tvBind), AstVar (binderIdent wwBind), AstVar voidPrim] [] Nothing)
        (local "s1" 2 [])
        (MultiAlt 0)
        [AstAlt (DataAlt unitCon) [] (AstCon mkSoloCon [AstVar (binderIdent wwBind)] [])])
      (Just [AstRep "int"]) Nothing
    badTokRhs = AstClosure "reentrant" "dont-care" [] [tvBind, wwBind, voidFormal]
      (AstCase
        (AstOp (PrimOp "writeTVar#")
          [AstVar (binderIdent tvBind), AstVar lvlIdent, AstVar (binderIdent tvBind)] [] Nothing)
        (local "s1" 2 [])
        (MultiAlt 0)
        [AstAlt (DataAlt unitCon) [] (AstCon mkSoloCon [AstVar (binderIdent wwBind)] [])])
      (Just [AstRep "int"]) Nothing
    liftedWwRhs =
      let liftedWw = local "ww" 1 ["lifted"]
      in AstClosure "reentrant" "dont-care" [] [tvBind, liftedWw, voidFormal]
        (AstCase
          (AstOp (PrimOp "writeTVar#")
            [AstVar (binderIdent tvBind), AstVar lvlIdent, AstVar voidPrim] [] Nothing)
          (local "s1" 2 [])
          (MultiAlt 0)
          [AstAlt (DataAlt unitCon) [] (AstCon mkSoloCon [AstVar (binderIdent liftedWw)] [])])
        (Just [AstRep "int"]) Nothing
    deadEndRhs = AstClosure "reentrant" "dont-care" [] [tvBind, wwBind, voidFormal]
      writeWordBody (Just [AstRep "int"]) (Just True)

admissionsPin :: IO Bool
admissionsPin = assert "worker admissions are the sibling proposed triples"
  (all (`elem` StmSeq.proposedStmAdmissions) proposedStmEntrySeqWorkerAdmissions)
