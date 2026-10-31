-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the REF/REF/VOID forwarding source family:
-- a closed reentrant closure with exactly three formals (two lifted
-- locals plus the erased VOID) whose direct tail application forwards
-- both references by full identity plus @void#@ to an owned global
-- carrying the identical formal shape (the captured @Main.child@
-- shape: @eta0:lifted@, @eta1:lifted@, @void:VOID@, tail
-- @AstApp Main.child [eta0,eta1,void#]@, physical 0W2R).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @main@, module @Main@); no fixture files, no JVM execution,
-- no method minted. The positive pins recognition facts (formal3,
-- physical 0W2R, full-identity forwarding, VOID erasure); the refusal
-- table pins the exact diagnosis of every deviation; the priority
-- pins prove the old VOID-only lane is untouched (old probe declines
-- to claim, old lowering keeps its exact refusal, banks unchanged)
-- and record the existing Apply plus explicit-stack status (Apply
-- keeps the exact-arity owned function on the direct-call path, so the
-- recognized tail declines as out-of-lane, never a contradiction).
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod (FinishedMethod (..), FinishedOp (..), InfoKind (..), MethodInfo (..))
import Jstg.Ast
  ( AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (..)
  )
import ModuleApplyTailLower (applyValueCallee)
import ModuleRefTailJoin
  ( RefJoinRefusal (..)
  , classifyRefForward
  , refBodyShape
  , refForwardAttempt
  , refForwardTailAttempt
  )
import ModuleRefTailLower
  ( RefContext (..)
  , RefForwardFacts (..)
  , RefInfoDecl (..)
  , lowerRefForwardMethod
  , lowerRefTailMethod
  , refForwardDeclined
  , refForwardDiagnosis
  , refForwardFacts
  , voidPrimIdentity
  )
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  ok <- and <$> sequence [positive, oldPriority, taxonomy, emitter, multiRowCallee, refusals, totality]
  unless ok (hPutStrLn stderr "ModuleRefTailForwardCheck: FAILED" >> ioError (userError "forward family checks failed"))
  putStrLn "ModuleRefTailForwardCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

assertDiagnosis :: String -> AstDoc -> AstItem -> String -> IO Bool
assertDiagnosis label doc item expected = case refForwardDiagnosis doc item of
  Left got -> assert (label ++ " (got: " ++ got ++ ")") (got == expected)
  Right facts -> assert (label ++ " unexpectedly recognized: " ++ show facts) False

lifted :: AstRep
lifted = AstRep "lifted"

eta0 :: AstIdent
eta0 = AstIdent BindingEntity Nothing Nothing "v" "eta0" Nothing (Just 0)

eta1 :: AstIdent
eta1 = AstIdent BindingEntity Nothing Nothing "v" "eta1" Nothing (Just 1)

eta2 :: AstIdent
eta2 = AstIdent BindingEntity Nothing Nothing "v" "eta2" Nothing (Just 2)

voidLocal :: AstIdent
voidLocal = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

childIdent :: AstIdent
childIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "child" Nothing Nothing

childKey :: LM.Identity
childKey = LM.Identity "binding" "main" "Main" "child" "v" Nothing Nothing

ghostIdent :: AstIdent
ghostIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "ghost" Nothing Nothing

foreignIdent :: AstIdent
foreignIdent = AstIdent BindingEntity (Just "other") (Just "Main") "v" "child" Nothing Nothing

otherIdent :: AstIdent
otherIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "other" Nothing Nothing

conTopIdent :: AstIdent
conTopIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "conTop" Nothing Nothing

mkConIdent :: AstIdent
mkConIdent = AstIdent ConstructorEntity (Just "main") (Just "Main") "d" "Mk" Nothing Nothing

topBinder :: AstBinder
topBinder = AstBinder childIdent [lifted] (Just True)

childFormals :: [AstBinder]
childFormals =
  [ AstBinder eta0 [lifted] Nothing
  , AstBinder eta1 [lifted] Nothing
  , AstBinder voidLocal [] Nothing
  ]

childBody :: AstExpr
childBody = AstApp childIdent [AstVar eta0, AstVar eta1, AstVar voidPrimIdentity]

childRhs :: AstRhs
childRhs = AstClosure "reentrant" "dont-care" [] childFormals childBody (Just [lifted]) Nothing

childBind :: AstBind
childBind = AstBind topBinder childRhs

childItem :: AstItem
childItem = AstBindGroup False [childBind]

childDoc :: AstDoc
childDoc = AstDoc "2.2-draft" "main" "Main" [] [childItem] [] [] []

expectedFacts :: RefForwardFacts
expectedFacts = RefForwardFacts childKey childKey [eta0, eta1] 0 2

declinedText :: String
declinedText = "ref forward REF/REF/VOID tail needs explicit-stack forwarding for 2 physical ref(s): Apply keeps the exact-arity function on the direct path"

-- | Rewrite the single closure right-hand side of one item.
withRhs :: (AstRhs -> AstRhs) -> AstItem -> AstItem
withRhs change (AstBindGroup rec [AstBind binder rhs]) = AstBindGroup rec [AstBind binder (change rhs)]
withRhs _ item = item

withBody :: (AstExpr -> AstExpr) -> AstItem -> AstItem
withBody change = withRhs (\rhs -> case rhs of
  AstClosure u c f as body r d -> AstClosure u c f as (change body) r d
  other -> other)

withArgs :: ([AstBinder] -> [AstBinder]) -> AstItem -> AstItem
withArgs change = withRhs (\rhs -> case rhs of
  AstClosure u c f as body r d -> AstClosure u c f (change as) body r d
  other -> other)

withTop :: (AstBinder -> AstBinder) -> AstItem -> AstItem
withTop change (AstBindGroup rec [AstBind binder rhs]) = AstBindGroup rec [AstBind (change binder) rhs]
withTop _ item = item

setBody :: AstExpr -> AstItem -> AstItem
setBody expr = withBody (const expr)

callBody :: AstIdent -> [AstArg] -> AstExpr
callBody fun args = AstApp fun args

-- | The exact captured positive: @Main.child@ forwards @eta0@, @eta1@
-- by full identity plus the erased @void#@ to itself at arity 3.
positive :: IO Bool
positive = do
  recognized <- assert "canonical self tail recognizes with formal3 and physical 0W2R"
    (refForwardDiagnosis childDoc childItem == Right expectedFacts)
  total <- assert "recognition is total over the diagnosis"
    (refForwardFacts childDoc childItem == Just expectedFacts)
  pure (recognized && total)

-- | Old-family priority: the VOID-only probe never claims the
-- two-reference caller, the old lowering keeps its exact refusal, the
-- banks are untouched, and Apply keeps the exact-arity owned function
-- on the direct-call path.
oldPriority :: IO Bool
oldPriority = do
  probe <- assert "old probe does not claim the forwarding family"
    (refBodyShape childDoc childKey == Nothing)
  lowering <- assert "old lowering keeps refusing the forwarding caller"
    (lowerRefTailMethod fwdCtx (replicate 64 'a') (replicate 64 'b') childDoc childItem
      == Left "ref tail closure formals are not VOID-only")
  apply <- assert "Apply keeps the exact-arity owned function on the direct path"
    (not (applyValueCallee childDoc childIdent 3))
  pure (probe && lowering && apply)
  where
    fwdCtx = RefContext [] [] [] [RefInfoDecl childKey Function 3 0 "b0"] [] []

-- | Join taxonomy: the recognized tail declines (never lowers, never
-- contradicts), and every message classifies as a scope decline.
taxonomy :: IO Bool
taxonomy = do
  facts <- case refForwardAttempt childDoc childItem of
    Right recognized -> pure recognized
    Left refusal -> ioError (userError ("forwarding family did not recognize: " ++ show refusal))
  factsOk <- assert "join attempt carries the physical facts" (facts == expectedFacts)
  decline <- assert "decline names explicit-stack forwarding and Apply status"
    (refForwardDeclined facts == declinedText)
  scope <- assert "decline stays a scope decline"
    (classifyRefForward (refForwardDeclined facts) == RefScopeDecline declinedText)
  pure (factsOk && decline && scope)

-- | Runnable emission: the recognized tail mints exactly one method
-- with formal arity 3 and incoming 0W2R, keeping @f.r0@/@f.r1@
-- untouched in source order (no banks, VOID erased) and transferring
-- through the SOURCE-PROVEN placed callee info to @CONTINUE@.
emitter :: IO Bool
emitter = do
  let ctx = RefContext [] [] [] [RefInfoDecl childKey Function 3 0 "b0"] [] []
      ha = replicate 64 'a'
      hb = replicate 64 'b'
  case lowerRefForwardMethod ctx ha hb childDoc childItem of
    Left err -> assert ("forwarding emitter lowers: " ++ err) False
    Right fm -> and <$> sequence
      [ assert "emitter binds the caller" (fmBinding fm == childKey)
      , assert "emitter names the placed label" (fmName fm == "b0")
      , assert "emitter keeps the Fiber descriptor" (fmDescriptor fm == "(Lghcjvm/rts/Fiber;)I")
      , assert "emitter keeps two physical locals" (fmMaxLocals fm == 2)
      , assert "emitter carries formal3 incoming0W2R" (fmInfos fm == [MethodInfo 0 Function "e" 3 0 2 0 0 False])
      , assert "emitter transfers through the placed callee info to CONTINUE" (fmCode fm ==
          [ FLabel "e"
          , FLoadRef 1
          , FLoadRef 0
          , FGetField "hs/main/Main" "infos" "[Lghcjvm/rts/Info;"
          , FLdcInt 0
          , FArrayLoad
          , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
          , FLdcInt 0
          , FIReturn
          ])
      ]

-- | Multi-row callee: the placed entry carries the entry FUNCTION row
-- plus resume rows (entry last, so a first/head guess would miss it)
-- and a same-label non-FUNCTION decoy. The attempt must resolve the
-- unique FUNCTION row by exact placed label, name and index and mint
-- the same method as the singleton direct lowering. A stale entry row
-- (no exact match) and duplicate entry rows (ambiguous match) must
-- both refuse instead of guessing.
multiRowEntry :: MethodInfo
multiRowEntry = MethodInfo 0 Function "b0" 3 0 2 0 0 False

multiRowInfos :: [MethodInfo]
multiRowInfos =
  [ MethodInfo 2 Function "b2" 3 0 2 0 0 False
  , MethodInfo 1 Function "b1" 3 0 2 0 0 False
  , MethodInfo 0 Thunk "b0" 0 0 0 0 0 False
  , multiRowEntry
  ]

multiRowCallee :: IO Bool
multiRowCallee = do
  let ha = replicate 64 'a'
      hb = replicate 64 'b'
      singleCtx = RefContext [] [] [] [RefInfoDecl childKey Function 3 0 "b0"] [] []
      target infs = (childKey, 0, infs)
  resolved <- case refForwardTailAttempt childDoc [] [] [target multiRowInfos] (target multiRowInfos) ha hb of
    Just (Right [viaJoin]) -> case lowerRefForwardMethod singleCtx ha hb childDoc childItem of
      Right direct -> assert "multi-row callee resolves the unique FUNCTION entry row" (viaJoin == direct)
      Left err -> assert ("singleton direct lowering unexpectedly refused: " ++ err) False
    other -> assert ("multi-row callee attempt refused: " ++ show other) False
  wrong <- assertAttemptRefusal "stale entry row refuses without a declared info"
    [target [MethodInfo 9 Function "b9" 3 0 2 0 0 False]] ha hb
  ambiguous <- assertAttemptRefusal "duplicate entry rows refuse without a declared info"
    [target [multiRowEntry, multiRowEntry]] ha hb
  pure (resolved && wrong && ambiguous)
  where
    assertAttemptRefusal label entries ha hb =
      case refForwardTailAttempt childDoc [] [] entries (childKey, 0, []) ha hb of
        Just (Left (RefJoinContradiction got)) ->
          assert (label ++ " (got: " ++ got ++ ")")
            (got == "ref forward caller has no declared info: " ++ LM.prettyIdentity childKey)
        other -> assert (label ++ " unexpectedly resolved: " ++ show other) False

-- | One named deviation: the document, the selected item, and its exact
-- diagnosis. Rows needing a second binding carry their own document.
refusals :: IO Bool
refusals = and <$> mapM run refusalRows
  where
    run (label, doc, item, expected) = assertDiagnosis label doc item expected

refusalRows :: [(String, AstDoc, AstItem, String)]
refusalRows =
  [ ("swapped refs refuse", childDoc
    , withBody swapRefs childItem
    , "ref forward actual 0 does not forward formal 0 by full identity")
  , ("ordinal-shifted formal refuses by full identity", childDoc
    , withBody shiftOrdinal childItem
    , "ref forward actual 0 does not forward formal 0 by full identity")
  , ("literal at a ref position refuses", childDoc
    , setBody (callBody childIdent [AstLitArg (NumberLiteral "int" "7"), AstVar eta1, AstVar voidPrimIdentity]) childItem
    , "ref forward spine carries a non-variable actual")
  , ("void at a ref position refuses", childDoc
    , setBody (callBody childIdent [AstVar voidPrimIdentity, AstVar eta1, AstVar voidPrimIdentity]) childItem
    , "ref forward actual 0 does not forward formal 0 by full identity")
  , ("value at the void position refuses", childDoc
    , setBody (callBody childIdent [AstVar eta0, AstVar eta1, AstVar eta1]) childItem
    , "ref forward actual 2 is not the erased void#")
  , ("short spine refuses", childDoc
    , setBody (callBody childIdent [AstVar eta0, AstVar eta1]) childItem
    , "ref forward spine is not exactly 3 actuals: 2")
  , ("four formals refuse", childDoc
    , withArgs (++ [AstBinder voidLocal [] Nothing]) childItem
    , "ref forward caller does not carry exactly 3 formals: 4")
  , ("lifted third formal refuses", childDoc
    , withArgs (const [AstBinder eta0 [lifted] Nothing, AstBinder eta1 [lifted] Nothing, AstBinder eta2 [lifted] Nothing]) childItem
    , "ref forward formal 2 is not the erased VOID shape")
  , ("void first formal refuses", childDoc
    , withArgs (const [AstBinder voidLocal [] Nothing, AstBinder eta1 [lifted] Nothing, AstBinder voidLocal [] Nothing]) childItem
    , "ref forward formals 0 and 1 are not lifted local values")
  , ("aliased ref formals refuse", childDoc
    , withArgs (const [AstBinder eta0 [lifted] Nothing, AstBinder eta0 [lifted] Nothing, AstBinder voidLocal [] Nothing]) childItem
    , "ref forward ref formals are not distinct")
  , ("capture refuses", childDoc
    , withRhs captureEta0 childItem
    , "ref forward closure captures 1 free variable(s)")
  , ("recursive group refuses", childDoc
    , AstBindGroup True [childBind]
    , "ref forward group is not a single non-recursive binding")
  , ("multi group refuses", childDoc
    , AstBindGroup False [childBind, childBind]
    , "ref forward group is not a single non-recursive binding")
  , ("string item refuses", childDoc
    , AstString topBinder "00"
    , "ref forward group is not a single non-recursive binding")
  , ("updatable caller refuses", childDoc
    , withRhs toUpdatable childItem
    , "ref forward caller is not a reentrant closure")
  , ("non-owned callee refuses", childDoc
    , setBody (callBody foreignIdent [AstVar eta0, AstVar eta1, AstVar voidPrimIdentity]) childItem
    , "ref forward callee is not an owned global")
  , ("void callee refuses", childDoc
    , setBody (callBody voidPrimIdentity [AstVar eta0, AstVar eta1, AstVar voidPrimIdentity]) childItem
    , "ref forward callee is the erased void#")
  , ("unknown callee refuses", childDoc
    , setBody (callBody ghostIdent [AstVar eta0, AstVar eta1, AstVar voidPrimIdentity]) childItem
    , "ref forward callee has no proven closure in the validated document")
  , ("case body refuses", childDoc
    , setBody (AstLit (NumberLiteral "int" "0")) childItem
    , "ref forward body is not a direct application")
  , ("int result refuses", childDoc
    , withRhs toIntResult childItem
    , "ref forward closure result rep is not lifted")
  , ("dead end refuses", childDoc
    , withRhs toDeadEnd childItem
    , "ref forward closure has a dead end")
  , ("unexported caller refuses", childDoc
    , withTop (\b -> b { binderExported = Nothing }) childItem
    , "ref forward caller is not an exported-present lifted top-level value")
  , ("callee without the triple shape refuses", otherDoc
    , otherCaller
    , "ref forward callee does not carry the [lifted, lifted, VOID] formal shape")
  , ("constructor callee refuses", conDoc
    , conCaller
    , "ref forward callee is not a function closure")
  ]
  where
    swapRefs (AstApp fun [a0, a1, a2]) = AstApp fun [a1, a0, a2]
    swapRefs other = other
    shiftOrdinal (AstApp fun [AstVar _, a1, a2]) =
      AstApp fun [AstVar (eta0 { identOrdinal = Just 9 }), a1, a2]
    shiftOrdinal other = other
    captureEta0 rhs = case rhs of
      AstClosure u c _ as body r d -> AstClosure u c [eta0] as body r d
      other -> other
    toUpdatable rhs = case rhs of
      AstClosure _ c f as body r d -> AstClosure "updatable" c f as body r d
      other -> other
    toIntResult rhs = case rhs of
      AstClosure u c f as body _ d -> AstClosure u c f as body (Just [AstRep "int"]) d
      other -> other
    toDeadEnd rhs = case rhs of
      AstClosure u c f as body r _ -> AstClosure u c f as body r (Just True)
      other -> other
    otherRhs = AstClosure "reentrant" "dont-care" [] [AstBinder eta0 [lifted] Nothing]
      (AstApp otherIdent [AstVar eta0]) (Just [lifted]) Nothing
    otherItem = AstBindGroup False [AstBind (AstBinder otherIdent [lifted] (Just True)) otherRhs]
    otherCaller = setBody (callBody otherIdent [AstVar eta0, AstVar eta1, AstVar voidPrimIdentity]) childItem
    otherDoc = AstDoc "2.2-draft" "main" "Main" [] [childItem, otherItem] [] [] []
    conItem = AstBindGroup False
      [AstBind (AstBinder conTopIdent [lifted] (Just True)) (AstConRhs "caf" mkConIdent [] Nothing)]
    conCaller = setBody (callBody conTopIdent [AstVar eta0, AstVar eta1, AstVar voidPrimIdentity]) childItem
    conDoc = AstDoc "2.2-draft" "main" "Main" [] [childItem, conItem] [] [] []

-- | Totality: the family never claims a constructor static item.
totality :: IO Bool
totality = assertDiagnosis "constructor static item refuses"
  childDoc
  (AstBindGroup False [AstBind topBinder (AstConRhs "caf" mkConIdent [] Nothing)])
  "ref forward constructor static has no forwarding tail"
