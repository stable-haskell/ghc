-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for terminal-forward lowering: a closed reentrant
-- closure with one lifted local formal plus one erased @VOID@ formal whose
-- direct tail application forwards that lifted formal to a proven terminal
-- @raise#@ worker (the @$wbomb@ family), minted as a @setNext@ dispatch
-- through the module @infos@ window naming the source-proven placed callee
-- info plus the @CONTINUE@ epilogue.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. The positive pins recognition facts (entry, callee and
-- formal identities, the exact dispatch sequence, the 2-formal @0W1R@
-- info with the erased @VOID@ counted per ADR 0018) and the refusal
-- table pins the first deviation of every non-member shape.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo, miFormalArity, miIncomingR)
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleTerminalForward

main :: IO ()
main = do
  ok <- and <$> sequence [positive, refusals]
  unless ok (hPutStrLn stderr "ModuleTerminalForwardCheck: FAILED" >> ioError (userError "terminal forward checks failed"))
  putStrLn "ModuleTerminalForwardCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

lifted :: AstRep
lifted = AstRep "lifted"

entryIdent :: AstIdent
entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "forwardWorker" Nothing (Just 3)

entryKey :: LM.Identity
entryKey = LM.Identity "binding" "test-unit" "Worker" "forwardWorker" "v" (Just 3) Nothing

calleeIdent :: AstIdent
calleeIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "raiseWorker" Nothing (Just 4)

calleeKey :: LM.Identity
calleeKey = LM.Identity "binding" "test-unit" "Worker" "raiseWorker" "v" (Just 4) Nothing

formalIdent :: AstIdent
formalIdent = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 5)

formalBinder :: AstBinder
formalBinder = AstBinder formalIdent [lifted] Nothing

voidIdent :: AstIdent
voidIdent = AstIdent BindingEntity Nothing Nothing "v" "s" Nothing (Just 7)

voidBinder :: AstBinder
voidBinder = AstBinder voidIdent [] Nothing

raiseFormalIdent :: AstIdent
raiseFormalIdent = AstIdent BindingEntity Nothing Nothing "v" "e" Nothing (Just 6)

entryRhs :: AstRhs
entryRhs = AstClosure "reentrant" "dont-care" [] [formalBinder, voidBinder]
  (AstApp calleeIdent [AstVar formalIdent])
  (Just [lifted]) (Just True)

calleeRhs :: AstRhs
calleeRhs = AstClosure "reentrant" "dont-care" [] [AstBinder raiseFormalIdent [lifted] Nothing]
  (AstOp (PrimOp "raise#") [AstVar raiseFormalIdent] [lifted] Nothing)
  (Just [lifted]) (Just True)

entryBind :: AstBind
entryBind = AstBind (AstBinder entryIdent [lifted] (Just True)) entryRhs

calleeBind :: AstBind
calleeBind = AstBind (AstBinder calleeIdent [lifted] (Just True)) calleeRhs

doc :: AstDoc
doc = AstDoc "2.2-draft" "test-unit" "Worker" []
  [AstBindGroup False [entryBind], AstBindGroup False [calleeBind]] [] [] []

alt :: RefBodyAlt
alt = RefBodyAlt entryKey 7 Function 2 7 [] [] ["lifted","void"] ["lifted"]

entryBinding :: ModuleBinding
entryBinding = ModuleBinding entryKey LM.KindFunction (Just 7) (Just 2)
  (Just ["lifted","void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
  (Just (BodyInfo "b7.info" ["lifted","void"] [] Nothing))

calleeBinding :: ModuleBinding
calleeBinding = ModuleBinding calleeKey LM.KindFunction (Just 3) (Just 1)
  (Just ["lifted"]) (Just ["lifted"]) Nothing Nothing [] Nothing
  (Just (BodyInfo "b3.info" ["lifted"] [] Nothing))

request :: ModuleRequest
request = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [entryKey] Nothing [] [] [] [] [] [entryBinding, calleeBinding]
  [entryKey, calleeKey] [] [] [alt]

expectedCode :: [FinishedOp]
expectedCode =
  [ FLabel "b7"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField "hs/test-unit/Worker" "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 3
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

positive :: IO Bool
positive = do
  shapeOk <- assert "forward source shape selects the entry" (terminalForwardShape doc entryKey)
  factsOk <- case terminalForwardFacts doc entryKey of
    Just shape -> assert "forward facts carry the raise callee, lifted formal and source-derived spells"
      (tfsEntry shape == entryKey && tfsCallee shape == calleeKey && tfsFormal shape == formalIdent
        && tfsSpells shape == ["lifted","void"])
    Nothing -> assert "forward facts recognize the entry" False
  calleeOk <- assert "forward shape does not claim the raise callee itself"
    (not (terminalForwardShape doc calleeKey))
  case lowerTerminalForwardMethod doc request alt of
    Left err -> assert ("forward lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "forward emits the exact setNext plus CONTINUE sequence" (fmCode method == expectedCode)
      , assert "forward entry info is 2-formal 0W1R"
          (fmInfos method == [MethodInfo 7 Function "b7" 2 0 1 0 0 False])
      , assert "forward declared arity counts the erased void formal" (map miFormalArity (fmInfos method) == [2])
      , assert "forward declared arity exceeds banked lanes so REF-only stays a PAP"
          (case fmInfos method of [info] -> miFormalArity info > miIncomingR info; _ -> False)
      , assert "forward preserves the already banked REF without re-reading a bank or materializing VOID"
          (countReads (fmCode method) == 0)
      , assert "forward owner follows source module" (fmOwner method == "hs/test-unit/Worker")
      , assert "forward emitted method passes the admitted finished-method validator"
          (validateFinishedMethod [fmBinding method] [(fmBinding method, 7)] [method] method == Right ())
      , assert "forward returns CONTINUE status 0"
          (drop (length (fmCode method) - 2) (fmCode method) == [FLdcInt 0, FIReturn])
      , assert "forward dispatches through setNext exactly once naming the placed callee"
          (count (FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;") (fmCode method) == 1
            && FLdcInt 3 `elem` fmCode method)
      , assert "forward join re-derives the minted method"
          (checkTerminalForwardJoin doc request alt method == Right ())
      , assert "forward join refuses a tampered method"
          (isLeft (checkTerminalForwardJoin doc request alt (method { fmCode = dropLastOp (fmCode method) ++ [FLdcInt 1, FIReturn] })))
      , pure shapeOk
      , pure factsOk
      , pure calleeOk
      ]

refusals :: IO Bool
refusals = and <$> sequence
  [ assert "wrong full entry identity refuses"
      (not (terminalForwardShape doc (LM.Identity "binding" "test-unit" "Worker" "other" "v" (Just 3) Nothing)))
  , assert "wrong entry ordinal refuses"
      (not (terminalForwardShape doc (LM.Identity "binding" "test-unit" "Worker" "forwardWorker" "v" (Just 8) Nothing)))
  , assert "recursive group refuses"
      (terminalForwardDiagnosis (onEntryGroup True doc) entryKey
        == Left "terminal forward source entry belongs to a recursive binding group")
  , assert "missing entry refuses"
      (terminalForwardDiagnosis (dropEntry doc) entryKey
        == Left "terminal forward entry is missing from the source document")
  , assert "duplicate entry refuses"
      (isLeft (terminalForwardDiagnosis (docWithDuplicate doc) entryKey))
  , assert "non-reentrant closure refuses"
      (not (terminalForwardShape (onEntryRhs (setClosureUpdate "updatable") doc) entryKey))
  , assert "free variables refuse"
      (not (terminalForwardShape (onEntryRhs (setClosureFree [formalIdent]) doc) entryKey))
  , assert "zero formals refuse"
      (not (terminalForwardShape (onEntryRhs (setClosureArgs []) doc) entryKey))
  , assert "two lifted formals refuse"
      (not (terminalForwardShape (onEntryRhs (setClosureArgs [formalBinder, formalBinder]) doc) entryKey))
  , assert "non-erased void formal refuses"
      (not (terminalForwardShape (onEntryRhs (setClosureArgs [formalBinder, AstBinder formalIdent [lifted] Nothing]) doc) entryKey))
  , assert "unlifted formal representation refuses"
      (not (terminalForwardShape (onEntryRhs (setClosureArgs [AstBinder formalIdent [AstRep "int"] Nothing, voidBinder]) doc) entryKey))
  , assert "non-local formal refuses"
      (not (terminalForwardShape (onEntryRhs (setClosureArgs [AstBinder entryIdent [lifted] Nothing, voidBinder]) doc) entryKey))
  , assert "forwarded void actual refuses"
      (not (terminalForwardShape (onEntryBody (AstApp calleeIdent [AstVar voidIdent]) doc) entryKey))
  , assert "self-recursive callee refuses"
      (not (terminalForwardShape (onEntryBody (AstApp entryIdent [AstVar formalIdent]) doc) entryKey))
  , assert "operand of another variable refuses"
      (not (terminalForwardShape (onEntryBody (AstApp calleeIdent [AstVar raiseFormalIdent]) doc) entryKey))
  , assert "literal operand refuses"
      (not (terminalForwardShape (onEntryBody (AstApp calleeIdent [AstLitArg (NumberLiteral "int" "1")]) doc) entryKey))
  , assert "primop body is not a forward"
      (not (terminalForwardShape (onEntryBody (AstOp (PrimOp "raise#") [AstVar formalIdent] [lifted] Nothing) doc) entryKey))
  , assert "missing dead-end marker refuses"
      (terminalForwardDiagnosis (onEntryRhs (setClosureDeadEnd Nothing) doc) entryKey
        == Left "terminal forward entry lacks the proven dead-end marker")
  , assert "callee without raise shape refuses"
      (not (terminalForwardShape (onCalleeRhs (setClosureBody (AstApp entryIdent [AstVar raiseFormalIdent])) doc) entryKey))
  , assert "callee with foreign primop refuses"
      (not (terminalForwardShape (onCalleeRhs (setClosureBody (AstOp (PrimOp "plusWord#") [AstVar raiseFormalIdent] [lifted] Nothing)) doc) entryKey))
  , assert "missing callee refuses"
      (not (terminalForwardShape (dropCalleeEntry doc) entryKey))
  , assert "contradictory arity metadata refuses"
      (isLeft (lowerTerminalForwardMethod doc request (alt { rbaArity = 3 })))
  , assert "lanes-as-arity refuses: REF-only arity 1 cannot complete the two-formal forward"
      (isLeft (lowerTerminalForwardMethod doc request (alt { rbaArity = 1, rbaArgSpells = ["lifted"] })))
  , assert "missing void spell refuses"
      (isLeft (lowerTerminalForwardMethod doc request (alt { rbaArgSpells = ["lifted"] })))
  , assert "contradictory label/index metadata refuses"
      (isLeft (lowerTerminalForwardMethod doc request (alt { rbaLabel = 8 })))
  , assert "contradictory refs metadata refuses"
      (isLeft (lowerTerminalForwardMethod doc request
        (alt { rbaRefs = [LM.Identity "binding" "test-unit" "Worker" "dep" "v" Nothing Nothing] })))
  , assert "contradictory result metadata refuses"
      (isLeft (lowerTerminalForwardMethod doc request (alt { rbaResultReps = ["void"] })))
  , assert "request module mismatch refuses"
      (isLeft (lowerTerminalForwardMethod doc (request { mrModule = "Other" }) alt))
  , assert "missing binding row refuses"
      (isLeft (lowerTerminalForwardMethod doc (request { mrBindings = [calleeBinding] }) alt))
  , assert "missing callee row refuses"
      (isLeft (lowerTerminalForwardMethod doc (request { mrBindings = [entryBinding] }) alt))
  ]

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

-- | Total list init: all but the last op; the empty method stays
-- empty. Replaces the former partial @init@ site with the same value
-- on every non-empty input.
dropLastOp :: [FinishedOp] -> [FinishedOp]
dropLastOp ops = take (length ops - 1) ops

-- | Reference-bank reads in generated code: @FGetField Fiber r@ loads.
-- A two-formal forwarder with an erased @VOID@ second formal must read
-- exactly one bank slot. A REF-only application therefore cannot
-- satisfy the declared arity 2 and stays a PAP at any conforming
-- @Apply@ caller; only REF+VOID completes and runs the body.
countReads :: [FinishedOp] -> Int
countReads code = length [() | FGetField "ghcjvm.rts.Fiber" "r" _ <- code]

onEntryGroup :: Bool -> AstDoc -> AstDoc
onEntryGroup rec d = d { astItems = map replace (astItems d) }
  where
    replace (AstBindGroup _ [b@(AstBind binder _)]) | binderIdent binder == entryIdent =
      AstBindGroup rec [b]
    replace item = item

onEntryRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onEntryRhs f d = d { astItems = map replace (astItems d) }
  where
    replace (AstBindGroup rec [AstBind binder rhs]) | binderIdent binder == entryIdent =
      AstBindGroup rec [AstBind binder (f rhs)]
    replace item = item

onEntryBody :: AstExpr -> AstDoc -> AstDoc
onEntryBody body = onEntryRhs (setClosureBody body)

-- | Total closure-field setters for the fixture transforms. Each proves
-- the 'AstClosure' constructor with an equation match before updating,
-- so strict -Wincomplete-record-updates accepts them; any other
-- right-hand side passes through unchanged (the entries under test are
-- always closures, so behavior there is exact).
setClosureUpdate :: String -> AstRhs -> AstRhs
setClosureUpdate val rhs@AstClosure{} = rhs { closureUpdate = val }
setClosureUpdate _ rhs = rhs

setClosureFree :: [AstIdent] -> AstRhs -> AstRhs
setClosureFree val rhs@AstClosure{} = rhs { closureFree = val }
setClosureFree _ rhs = rhs

setClosureArgs :: [AstBinder] -> AstRhs -> AstRhs
setClosureArgs val rhs@AstClosure{} = rhs { closureArgs = val }
setClosureArgs _ rhs = rhs

setClosureDeadEnd :: Maybe Bool -> AstRhs -> AstRhs
setClosureDeadEnd val rhs@AstClosure{} = rhs { closureDeadEnd = val }
setClosureDeadEnd _ rhs = rhs

setClosureBody :: AstExpr -> AstRhs -> AstRhs
setClosureBody val rhs@AstClosure{} = rhs { closureBody = val }
setClosureBody _ rhs = rhs

onCalleeRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
onCalleeRhs f d = d { astItems = map replace (astItems d) }
  where
    replace (AstBindGroup rec [AstBind binder rhs]) | binderIdent binder == calleeIdent =
      AstBindGroup rec [AstBind binder (f rhs)]
    replace item = item

dropCallee :: AstDoc -> AstDoc
dropCallee d = d { astItems = filter keep (astItems d) }
  where
    keep (AstBindGroup _ [AstBind binder _]) = binderIdent binder /= calleeIdent
    keep _ = True

dropEntry :: AstDoc -> AstDoc
dropEntry d = d { astItems = filter keep (astItems d) }
  where
    keep (AstBindGroup _ [AstBind binder _]) = binderIdent binder /= entryIdent
    keep _ = True

dropCalleeEntry :: AstDoc -> AstDoc
dropCalleeEntry = dropCallee

docWithDuplicate :: AstDoc -> AstDoc
docWithDuplicate d = d { astItems = astItems d ++ [AstBindGroup False [entryBind]] }
