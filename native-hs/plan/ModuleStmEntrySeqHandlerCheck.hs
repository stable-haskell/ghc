-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the discard-handler STM spine lane
-- (@discardHandler@: outer @alg Int@ unbox case on the applied lifted
-- formal, inner direct worker-application case on the unboxed word,
-- sat @I#@ rebox let, @MkSolo#@ terminal).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@ worker\/wrapper split): binder representations,
-- @dont-care@ cost centres, the global @void#@ token, and the absent
-- @dead_end@ on entries. The positives pin recognition facts, the
-- exact emitted op lists and the join re-derivation; the refusal table
-- pins the first deviation of every non-member shape, including the
-- Main run-continuation rebox tail that shares the outer shape.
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
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (AlgAlt, MultiAlt)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstConstructor (AstConstructor)
  , AstDoc (..)
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (..)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps, UnboxedLayout)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , binderIdent
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , CaseResume (..)
  )
import ModuleStmEntrySeqHandler

-- Note [Total terminal-op checks]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Method shapes are pinned by their terminal op ('FIReturn'), but the
-- lowering under test may legitimately produce zero methods on refusal
-- paths. 'last' is partial and would crash the check on @[]@, turning a
-- clean assertion failure into an exception. 'endsOp' compares
-- @take 1 (reverse ops)@ against the expected terminal instead, which
-- agrees with @last@ on every non-empty list and yields 'False' on @[]@.

-- | Total terminal-op check: 'True' iff the op list ends in the expected
-- terminal op (See Note [Total terminal-op checks]).
endsOp :: FinishedOp -> [FinishedOp] -> Bool
endsOp want ops = take 1 (reverse ops) == [want]

-- | Negative leg: 'endsOp' refuses the empty method list with 'False'
-- instead of crashing like 'last'.
endsOpTotal :: IO Bool
endsOpTotal = assert "endsOp is total on empty code" (not (endsOp FIReturn []))

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveLower
    , forceBeforeUnbox
    , endsOpTotal
    , joinRoundTrip
    , refusalTable
    , lowerRefusalTable
    , mainNegative
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmEntrySeqHandlerCheck: FAILED" >> ioError (userError "discard-handler checks failed"))
  putStrLn "ModuleStmEntrySeqHandlerCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

voidFormal :: AstBinder
voidFormal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)) [] Nothing

dsFormal :: AstBinder
dsFormal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "ds" Nothing (Just 0)) [AstRep "lifted"] Nothing

wwFormal :: AstBinder
wwFormal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "ww" Nothing (Just 0)) [AstRep "int"] Nothing

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

iHashCon :: AstIdent
iHashCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

soloTycon :: AstIdent
soloTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing

iHashId :: LM.Identity
iHashId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

-- | The canonical production-shaped document, parameterized by the
-- entry/worker names and every generated local name: the provider of
-- the positive plus the renamed positive proving generated names play
-- no role.
handlerDoc :: String -> String -> (String, String, String, String, String, String) -> (AstDoc, LM.Identity, AstIdent, LM.Identity, AstIdent)
handlerDoc entryName workerName (dsN, wildN, wwN, wild1N, ww2N, satN) =
  (doc, entryKey, workerIdent, workerKey, ww2Ident)
  where
    entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" entryName Nothing (Just 0)
    entryKey = LM.Identity "binding" "test-unit" "Worker" entryName "v" (Just 0) Nothing
    workerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" workerName Nothing (Just 0)
    workerKey = LM.Identity "binding" "test-unit" "Worker" workerName "v" (Just 0) Nothing
    dsB = local dsN 0 ["lifted"]
    wildB = local wildN 0 ["lifted"]
    wwB = local wwN 0 ["int"]
    ww2Ident = binderIdent (local ww2N 0 ["int"])
    body = AstCase (AstApp (binderIdent dsB) [])
      wildB (AlgAlt intTycon)
      [AstAlt (DataAlt iHashCon) [wwB]
        (AstCase (AstApp workerIdent [AstVar (binderIdent wwB), AstVar voidPrim])
          (local wild1N 0 ["int"]) (MultiAlt 1)
          [AstAlt (DataAlt mkSoloCon) [local ww2N 0 ["int"]]
            (AstLet False [AstBind (local satN 0 ["lifted"])
              (AstConRhs "current" iHashCon [AstVar ww2Ident] Nothing)]
              (AstCon mkSoloCon [AstVar (binderIdent (local satN 0 ["lifted"]))] []))])]
    workerBody = AstCon mkSoloCon [AstVar (binderIdent wwFormal)] []
    doc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder entryIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [dsB, voidFormal] body (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [wwFormal, voidFormal] workerBody (Just [AstRep "int"]) Nothing)]
      ] [ AstConstructor iHashCon intTycon 1 1 (FieldReps [AstRep "int"])
        , AstConstructor mkSoloCon soloTycon 1 1 (UnboxedLayout "tuple")
        ]
        [AstTycon intTycon [(iHashCon, 1)]] []

names0 :: (String, String, String, String, String, String)
names0 = ("ds", "wild", "ww", "wild1", "ww2", "discardHandler_sat")

names1 :: (String, String, String, String, String, String)
names1 = ("arg0", "b0", "w1", "b1", "w2", "box0")

canonDoc :: (AstDoc, LM.Identity, AstIdent, LM.Identity, AstIdent)
canonDoc = handlerDoc "discardHandler" "$wdiscardHandler" names0

handlerReq :: LM.Identity -> LM.Identity -> (ModuleRequest, RefBodyAlt)
handlerReq entryKey workerKey = (req, alt)
  where
    alt = RefCaseBodyAlt entryKey 41 Function 2 41 [workerKey] [] ["lifted", "void"] ["lifted"]
      [CaseResume 42 1 0, CaseWordResultResume 43 0 0 1]
    req = ModuleRequest
      { mrUnit = "test-unit", mrModule = "Worker"
      , mrDocHash = replicate 64 'a', mrSrcHash = replicate 64 'b'
      , mrBlockEntries = [entryKey], mrProgramEntry = Nothing, mrImports = []
      , mrStatics = [], mrStaticDefs = [], mrConstructors = [LM.Constructor iHashId 1 ["int"]]
      , mrLiterals = []
      , mrBindings =
          [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 2)
              (Just ["lifted", "void"]) (Just ["lifted"]) Nothing Nothing [workerKey] Nothing
              (Just (BodyInfo "b41.info" ["lifted", "void"] [] Nothing))
          , ModuleBinding workerKey LM.KindFunction (Just 7) (Just 2)
              (Just ["int", "void"]) Nothing Nothing Nothing [workerKey] Nothing Nothing
          ]
      , mrInventory = [entryKey, workerKey], mrRefusedBindings = [], mrRefusedRefs = []
      , mrBodyAlts = [alt]
      }

positiveShape :: IO Bool
positiveShape = and <$> sequence
  [ checkNames "production names" names0
  , checkNames "renamed locals" names1
  ]
  where
    checkNames label names =
      let (doc, entryKey, workerIdent, workerKey, ww2Ident) =
            handlerDoc "discardHandler" "$wdiscardHandler" names
          expected = HandlerShape entryKey workerIdent workerKey ww2Ident iHashCon
      in and <$> sequence
        [ assert ("discard-handler proves " ++ label)
            (handlerDiagnosis doc entryKey == Right expected)
        , assert ("discard-handler facts carry " ++ label)
            (handlerFacts doc entryKey == Just expected)
        , assert ("discard-handler shape selects " ++ label)
            (handlerShape doc entryKey)
        ]

positiveLower :: IO Bool
positiveLower =
  let (doc, entryKey, _, workerKey, _) = canonDoc
      (req, alt) = handlerReq entryKey workerKey
  in case lowerStmEntrySeqHandlerMethods doc req alt of
    Left err -> assert ("discard-handler lowering refused: " ++ err) False
    Right [entry, force, resume] -> and <$> sequence
      [ assert "entry method name and infos"
          (fmName entry == "b41" && fmInfos entry == take 1 (handlerMethodInfos 41))
      , assert "force method name and infos"
          (fmName force == "b42" && fmInfos force == take 1 (handlerResumeInfos 41))
      , assert "result method name and infos"
          (fmName resume == "b43" && fmInfos resume == drop 1 (handlerResumeInfos 41))
      , assert "entry never checkcasts the lifted box"
          (not ("CheckCast" `isInfixOf` concatMap show (fmCode entry)))
      , assert "entry installs the force point and ENTERs the staged box"
          (all (`isInfixOf` concatMap show (fmCode entry))
            ["pushInfo", "FArrayStore"]
            && endsOp FIReturn (fmCode entry)
            && FLdcInt 1 `elem` fmCode entry)
      , assert "entry carries no STM transaction frame and no worker transfer"
          (not (any (`isInfixOf` concatMap show (fmCode entry))
            ["AtomicallyFrame", "enterNullaryAction", "newTVar", "applyWord", "applyVoid", "Con$W1"]))
      , assert "force unboxes only after the ENTER marker pop"
          (let code = concatMap show (fmCode force)
           in "Con$W1" `isInfixOf` code && "CheckCast" `isInfixOf` code && "popR" `isInfixOf` code)
      , assert "force emits the worker capture plus the word-then-void transfer"
          (all (`isInfixOf` concatMap show (fmCode force))
            ["descriptor", "pushInfo", "applyWord", "applyVoid"])
      , assert "force returns the void-transfer status"
          (endsOp FIReturn (fmCode force))
      , assert "force guards the prefix word apply to RETURN"
          (let code = fmCode force
           in FDup `elem` code
              && FLdcInt (-2) `elem` code
              && FIAdd `elem` code
              && length [() | FIfEq _ <- code] == 1
              && FPop `elem` code)
      , assert "result stages the delivered word without casting"
          (let code = concatMap show (fmCode resume)
           in "FArrayLoadLong" `isInfixOf` code
              && not ("CheckCast" `isInfixOf` code))
      , assert "result allocates the source I# cell with the 16-byte charge"
          (all (`isInfixOf` concatMap show (fmCode resume))
            ["Con$W1", "chargeAfterSuccess"])
      , assert "result roots the box and returns status 1"
          (all (`isInfixOf` concatMap show (fmCode resume))
            ["FArrayStore"]
            && endsOp FIReturn (fmCode resume)
            && FLdcInt 1 `elem` fmCode resume)
      ]
    Right _ -> assert "discard-handler lowers exactly three methods" False

-- | The lazy-box regression: the emission must force before it
-- unboxes, on production names and on renamed locals alike. The entry
-- carries no checkcast on either spelling (a thunk exception never
-- reaches an unbox), while the force resume carries exactly the one
-- post-force @Con$W1@ unbox. The stage window is pinned as an exact
-- ordered op stream (array,index,value for @aastore@), never as a
-- substring bag. This pins the emission shape, never an exception
-- name or a caller-HNF assumption.
forceBeforeUnbox :: IO Bool
forceBeforeUnbox = and <$> sequence
  [ checkNames "production names" names0
  , checkNames "renamed locals" names1
  ]
  where
    stageWindow =
      [ FLoadRef 1
      , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      , FLdcInt 0
      , FLoadRef 1
      , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      , FLdcInt 0
      , FArrayLoad
      , FArrayStore
      ]
    sublistOf :: Eq a => [a] -> [a] -> Bool
    sublistOf needle haystack = any (isPrefixOf needle) (tails haystack)
      where
        isPrefixOf [] _ = True
        isPrefixOf _ [] = False
        isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
        tails [] = [[]]
        tails l@(_ : xs) = l : tails xs
    checkNames label names =
      let (doc, entryKey, _, workerKey, _) =
            handlerDoc "discardHandler" "$wdiscardHandler" names
          (req, alt) = handlerReq entryKey workerKey
      in case lowerStmEntrySeqHandlerMethods doc req alt of
        Left err -> assert ("discard-handler force lowering refused " ++ label ++ ": " ++ err) False
        Right [entry, force, _] ->
          let entryCode = concatMap show (fmCode entry)
              forceCode = concatMap show (fmCode force)
          in and <$> sequence
            [ assert ("entry never unboxes " ++ label)
                (not ("CheckCast" `isInfixOf` entryCode || "Con$W1" `isInfixOf` entryCode))
            , assert ("entry stages array,index,value in order " ++ label)
                (stageWindow `sublistOf` fmCode entry)
            , assert ("entry ENTERs the staged box " ++ label)
                (all (`isInfixOf` entryCode) ["pushInfo", "FArrayStore"]
                  && FLdcInt 1 `elem` fmCode entry
                  && endsOp FIReturn (fmCode entry))
            , assert ("force unboxes exactly once after the marker pop " ++ label)
                (all (`isInfixOf` forceCode) ["popR", "Con$W1"]
                  && length [() | FCheckCast _ <- fmCode force] == 1)
            ]
        Right _ -> assert ("discard-handler force shape is not three methods " ++ label) False

joinRoundTrip :: IO Bool
joinRoundTrip =
  let (doc, entryKey, _, workerKey, _) = canonDoc
      (req, alt) = handlerReq entryKey workerKey
  in case lowerStmEntrySeqHandlerMethods doc req alt of
    Left err -> assert ("discard-handler join prelude refused: " ++ err) False
    Right methods -> assert "discard-handler join re-derives the supplied methods"
      (checkStmEntrySeqHandlerJoin doc req alt methods == Right ())

-- Canonical local binders (the production names) shared by the
-- refusal fixtures below.
dsB0, wildB0, wwB0, wild1B0, ww2B0, satB0 :: AstBinder
dsB0 = local "ds" 0 ["lifted"]
wildB0 = local "wild" 0 ["lifted"]
wwB0 = local "ww" 0 ["int"]
wild1B0 = local "wild1" 0 ["int"]
ww2B0 = local "ww2" 0 ["int"]
satB0 = local "discardHandler_sat" 0 ["lifted"]

voidFormal2 :: AstBinder
voidFormal2 = local "void" 1 []

entryIdent0 :: AstIdent
entryIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "discardHandler" Nothing (Just 0)

workerIdent0 :: AstIdent
workerIdent0 = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wdiscardHandler" Nothing (Just 0)

entryKey0 :: LM.Identity
entryKey0 = LM.Identity "binding" "test-unit" "Worker" "discardHandler" "v" (Just 0) Nothing

innerLet0 :: AstExpr
innerLet0 = AstLet False [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent ww2B0)] Nothing)]
  (AstCon mkSoloCon [AstVar (binderIdent satB0)] [])

innerCase0 :: AstIdent -> AstExpr
innerCase0 worker = AstCase (AstApp worker [AstVar (binderIdent wwB0), AstVar voidPrim])
  wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] innerLet0]

outerCase0 :: AstExpr -> AstExpr
outerCase0 scrut = AstCase scrut wildB0 (AlgAlt intTycon)
  [AstAlt (DataAlt iHashCon) [wwB0] (innerCase0 workerIdent0)]

canonBody0 :: AstExpr
canonBody0 = outerCase0 (AstApp (binderIdent dsB0) [])

workerRhs0 :: AstRhs
workerRhs0 = AstClosure "reentrant" "dont-care" [] [wwFormal, voidFormal]
  (AstCon mkSoloCon [AstVar (binderIdent wwFormal)] []) (Just [AstRep "int"]) Nothing

-- | Rebuild the canonical document around a variant entry body.
docWithBody :: AstExpr -> AstDoc
docWithBody body = case canonDoc of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal] body (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs0]
      ] cons tycons externals

-- | Rebuild the canonical document around a variant entry closure.
docWithClosure :: AstRhs -> AstDoc
docWithClosure rhs = case canonDoc of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True)) rhs]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs0]
      ] cons tycons externals

-- | Rebuild the canonical document around a variant worker closure.
docWithWorker :: AstRhs -> AstDoc
docWithWorker wrhs = case canonDoc of
  (AstDoc version unit modul header _ cons tycons externals, _, _, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True))
          (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
            canonBody0 (Just [AstRep "lifted"]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) wrhs]
      ] cons tycons externals

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "outside-module identity refuses"
      (handlerDiagnosis otherUnitDoc entryKey0
        == Left "stm entry-seq handler entry identity is outside the source module inventory")
  , assert "recursive group refuses"
      (handlerDiagnosis recursiveDoc entryKey0
        == Left "stm entry-seq handler source entry belongs to a recursive binding group")
  , assert "constructor right-hand side refuses (not a closure)"
      (handlerDiagnosis (docWithClosure conRhs) entryKey0
        == Left "stm entry-seq handler entry is not a closure")
  , assert "updatable closure refuses"
      (handlerDiagnosis (docWithClosure updatableRhs) entryKey0
        == Left "stm entry-seq handler entry is not a reentrant closure")
  , assert "unlifted binder refuses"
      (handlerDiagnosis unliftedDoc entryKey0
        == Left "stm entry-seq handler entry binder is not lifted")
  , assert "single-formal entry refuses"
      (handlerDiagnosis (docWithClosure singleFormalRhs) entryKey0
        == Left "stm entry-seq handler formals are not one lifted box plus one erased void token")
  , assert "swapped formals refuse"
      (handlerDiagnosis (docWithClosure swappedRhs) entryKey0
        == Left "stm entry-seq handler formals are not one lifted box plus one erased void token")
  , assert "int-first formal refuses (the forward wrapper shape)"
      (handlerDiagnosis (docWithClosure intFirstRhs) entryKey0
        == Left "stm entry-seq handler formals are not one lifted box plus one erased void token")
  , assert "int result refuses"
      (handlerDiagnosis (docWithClosure intResultRhs) entryKey0
        == Left "stm entry-seq handler entry result is not lifted")
  , assert "unlifted result refuses"
      (handlerDiagnosis (docWithClosure unliftedResultRhs) entryKey0
        == Left "stm entry-seq handler entry result is not lifted")
  , assert "dead-end marker refuses"
      (handlerDiagnosis (docWithClosure deadEndRhs) entryKey0
        == Left "stm entry-seq handler entry carries a dead-end marker")
  , assert "free variable refuses"
      (handlerDiagnosis (docWithClosure freeRhs) entryKey0
        == Left "stm entry-seq handler entry closes over a free variable")
  , assert "direct-application body refuses (the forward wrapper shape)"
      (handlerDiagnosis (docWithBody directAppBody) entryKey0
        == Left "stm entry-seq handler entry body is not the outer unbox case")
  , assert "literal body refuses"
      (handlerDiagnosis (docWithBody litBody) entryKey0
        == Left "stm entry-seq handler entry body is not the outer unbox case")
  , assert "global-function scrutinee refuses"
      (handlerDiagnosis (docWithBody globalScrutBody) entryKey0
        == Left "stm entry-seq handler outer scrutinee is not the bare ds application")
  , assert "multi-argument ds application refuses"
      (handlerDiagnosis (docWithBody multiArgBody) entryKey0
        == Left "stm entry-seq handler outer scrutinee is not the bare ds application")
  , assert "primop scrutinee refuses"
      (handlerDiagnosis (docWithBody primopBody) entryKey0
        == Left "stm entry-seq handler outer scrutinee is not the applied lifted formal")
  , assert "int outer binder refuses"
      (handlerDiagnosis (docWithBody intBinderBody) entryKey0
        == Left "stm entry-seq handler outer case binder is not one lifted local")
  , assert "multi alternative type refuses (not the Int case)"
      (handlerDiagnosis (docWithBody multiTypeBody) entryKey0
        == Left "stm entry-seq handler outer case is not the Int case")
  , assert "other outer constructor refuses"
      (handlerDiagnosis (docWithBody otherConBody) entryKey0
        == Left "stm entry-seq handler outer alternative does not case on I#")
  , assert "two outer alternatives refuse"
      (handlerDiagnosis (docWithBody twoAltBody) entryKey0
        == Left "stm entry-seq handler outer case does not bind exactly one I# alternative")
  , assert "lifted outer int binder refuses"
      (handlerDiagnosis (docWithBody wwLiftedBody) entryKey0
        == Left "stm entry-seq handler outer int binder is not one int local")
  , assert "primop inner scrutinee refuses"
      (handlerDiagnosis (docWithBody innerPrimopBody) entryKey0
        == Left "stm entry-seq handler inner scrutinee is not the worker application")
  , assert "three-argument worker application refuses"
      (handlerDiagnosis (docWithBody threeArgBody) entryKey0
        == Left "stm entry-seq handler inner worker application is not the word-plus-void application")
  , assert "literal void actual refuses"
      (handlerDiagnosis (docWithBody litTokenBody) entryKey0
        == Left "stm entry-seq handler inner worker application is not the word-plus-void application")
  , assert "stale-word application refuses"
      (handlerDiagnosis (docWithBody staleWordBody) entryKey0
        == Left "stm entry-seq handler inner worker application does not pass the unboxed word")
  , assert "non-void token refuses"
      (handlerDiagnosis (docWithBody badTokenBody) entryKey0
        == Left "stm entry-seq handler inner void token is not the erased void token")
  , assert "lifted inner binder refuses"
      (handlerDiagnosis (docWithBody innerBinderLiftedBody) entryKey0
        == Left "stm entry-seq handler inner case binder is not one int local")
  , assert "other inner constructor refuses"
      (handlerDiagnosis (docWithBody innerOtherConBody) entryKey0
        == Left "stm entry-seq handler inner alternative does not case on MkSolo#")
  , assert "two inner alternatives refuse"
      (handlerDiagnosis (docWithBody innerTwoAltBody) entryKey0
        == Left "stm entry-seq handler inner case does not bind exactly one MkSolo alternative")
  , assert "lifted inner int binder refuses"
      (handlerDiagnosis (docWithBody ww2LiftedBody) entryKey0
        == Left "stm entry-seq handler inner int binder is not one int local")
  , assert "local worker refuses (must be the owned global)"
      (handlerDiagnosis (docWithBody localWorkerBody) entryKey0
        == Left "stm entry-seq handler worker is not an owned top-level value")
  , assert "outside-module worker refuses"
      (handlerDiagnosis (docWithBody foreignWorkerBody) entryKey0
        == Left "stm entry-seq handler worker is outside the source module")
  , assert "missing worker refuses"
      (handlerDiagnosis (docWithBody ghostWorkerBody) entryKey0
        == Left "stm entry-seq handler worker is missing from the source document")
  , assert "worker constructor refuses"
      (handlerDiagnosis (docWithWorker conRhs) entryKey0
        == Left "stm entry-seq handler worker is not a closure")
  , assert "worker updatable refuses"
      (handlerDiagnosis (docWithWorker updatableWorkerRhs) entryKey0
        == Left "stm entry-seq handler worker is not a reentrant closure")
  , assert "two-void worker refuses"
      (handlerDiagnosis (docWithWorker twoVoidWorkerRhs) entryKey0
        == Left "stm entry-seq handler worker does not take exactly one int word plus one erased void formal")
  , assert "single-void worker refuses"
      (handlerDiagnosis (docWithWorker singleVoidWorkerRhs) entryKey0
        == Left "stm entry-seq handler worker does not take exactly one int word plus one erased void formal")
  , assert "missing sat let refuses"
      (handlerDiagnosis (docWithBody noLetBody) entryKey0
        == Left "stm entry-seq handler inner alternative body is not the sat rebox let")
  , assert "recursive sat group refuses"
      (handlerDiagnosis (docWithBody recursiveLetBody) entryKey0
        == Left "stm entry-seq handler sat rebox group is recursive")
  , assert "two-bind sat let refuses"
      (handlerDiagnosis (docWithBody twoBindLetBody) entryKey0
        == Left "stm entry-seq handler sat rebox let does not bind exactly one box")
  , assert "stale-word box refuses"
      (handlerDiagnosis (docWithBody staleBoxBody) entryKey0
        == Left "stm entry-seq handler sat box does not wrap the inner int")
  , assert "closure box refuses"
      (handlerDiagnosis (docWithBody closureBoxBody) entryKey0
        == Left "stm entry-seq handler sat box is not a constructor right-hand side")
  , assert "wrong-constructor terminal refuses"
      (handlerDiagnosis (docWithBody wrongTermBody) entryKey0
        == Left "stm entry-seq handler terminal is not the MkSolo wrap of the reboxed int")
  , assert "unboxed-word terminal refuses (skips the rebox)"
      (handlerDiagnosis (docWithBody directTermBody) entryKey0
        == Left "stm entry-seq handler terminal is not the MkSolo wrap of the reboxed int")
  ]
  where
    (doc0, _, _, _, _) = canonDoc
    otherUnitDoc = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    recursiveDoc = case doc0 of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup True [AstBind (AstBinder entryIdent0 [AstRep "lifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
                canonBody0 (Just [AstRep "lifted"]) Nothing)]
          ] cons tycons externals
    unliftedDoc = case doc0 of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder entryIdent0 [AstRep "unlifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
                canonBody0 (Just [AstRep "lifted"]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder workerIdent0 [AstRep "lifted"] (Just True)) workerRhs0]
          ] cons tycons externals
    conRhs = AstConRhs "current" workerIdent0 [] Nothing
    updatableRhs = AstClosure "updatable" "dont-care" [] [dsFormal, voidFormal]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    singleFormalRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    swappedRhs = AstClosure "reentrant" "dont-care" [] [voidFormal, dsFormal]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    intFirstRhs = AstClosure "reentrant" "dont-care" [] [local "ds" 4 ["int"], voidFormal]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    intResultRhs = AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
      canonBody0 (Just [AstRep "int"]) Nothing
    unliftedResultRhs = AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
      canonBody0 (Just [AstRep "unlifted"]) Nothing
    deadEndRhs = AstClosure "reentrant" "dont-care" [] [dsFormal, voidFormal]
      canonBody0 (Just [AstRep "lifted"]) (Just True)
    freeRhs = AstClosure "reentrant" "dont-care" [binderIdent (local "cap" 9 ["lifted"])] [dsFormal, voidFormal]
      canonBody0 (Just [AstRep "lifted"]) Nothing
    directAppBody = AstApp workerIdent0 [AstVar voidPrim]
    litBody = AstLit (NumberLiteral "int" "7")
    globalScrutBody = outerCase0 (AstApp workerIdent0 [])
    multiArgBody = outerCase0 (AstApp (binderIdent dsB0) [AstVar voidPrim])
    primopBody = outerCase0
      (AstOp (PrimOp "readTVarIO#") [AstVar voidPrim] [AstRep "lifted"] Nothing)
    intBinderBody = AstCase (AstApp (binderIdent dsB0) [])
      (local "wild" 4 ["int"]) (AlgAlt intTycon)
      [AstAlt (DataAlt iHashCon) [wwB0] (innerCase0 workerIdent0)]
    multiTypeBody = AstCase (AstApp (binderIdent dsB0) [])
      wildB0 (MultiAlt 1)
      [AstAlt (DataAlt iHashCon) [wwB0] (innerCase0 workerIdent0)]
    otherConBody = AstCase (AstApp (binderIdent dsB0) [])
      wildB0 (AlgAlt intTycon)
      [AstAlt (DataAlt mkSoloCon) [wwB0] (innerCase0 workerIdent0)]
    twoAltBody = AstCase (AstApp (binderIdent dsB0) [])
      wildB0 (AlgAlt intTycon)
      [ AstAlt (DataAlt iHashCon) [wwB0] (innerCase0 workerIdent0)
      , AstAlt (DataAlt iHashCon) [local "ww" 4 ["int"]] (innerCase0 workerIdent0)
      ]
    wwLiftedBody = AstCase (AstApp (binderIdent dsB0) [])
      wildB0 (AlgAlt intTycon)
      [AstAlt (DataAlt iHashCon) [local "ww" 4 ["lifted"]] (innerCase0 workerIdent0)]
    innerPrimopBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      AstCase (AstOp (PrimOp "catchSTM#") [AstVar voidPrim] [AstRep "lifted"] Nothing)
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] innerLet0]
    threeArgBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (innerCaseApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim, AstVar voidPrim])
    litTokenBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (innerCaseApp workerIdent0 [AstVar (binderIdent wwB0), AstLitArg (NumberLiteral "int" "0")])
    staleWordBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (innerCaseApp workerIdent0 [AstVar voidPrim, AstVar voidPrim])
    badTokenBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (innerCaseApp workerIdent0 [AstVar (binderIdent wwB0), AstVar (binderIdent (local "sat" 8 ["lifted"]))])
    innerBinderLiftedBody = AstCase (AstApp (binderIdent dsB0) [])
      wildB0 (AlgAlt intTycon)
      [AstAlt (DataAlt iHashCon) [wwB0]
        (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
          (local "wild1" 4 ["lifted"]) (MultiAlt 1)
          [AstAlt (DataAlt mkSoloCon) [ww2B0] innerLet0])]
    innerOtherConBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt iHashCon) [ww2B0] innerLet0])
    innerTwoAltBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1)
        [ AstAlt (DataAlt mkSoloCon) [ww2B0] innerLet0
        , AstAlt (DataAlt mkSoloCon) [local "ww2" 4 ["int"]] innerLet0
        ])
    ww2LiftedBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [local "ww2" 4 ["lifted"]] innerLet0])
    localWorkerBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (innerCaseApp (binderIdent (local "sat" 8 ["lifted"])) [AstVar (binderIdent wwB0), AstVar voidPrim])
    foreignWorkerBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (innerCaseApp
        (AstIdent BindingEntity (Just "other-unit") (Just "Worker") "v" "$wdiscardHandler" Nothing (Just 0))
        [AstVar (binderIdent wwB0), AstVar voidPrim])
    ghostWorkerBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (innerCaseApp
        (AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wghost" Nothing (Just 0))
        [AstVar (binderIdent wwB0), AstVar voidPrim])
    noLetBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [ww2B0]
          (AstCon mkSoloCon [AstVar (binderIdent ww2B0)] [])])
    recursiveLetBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] recursiveLet0])
    recursiveLet0 = AstLet True [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent ww2B0)] Nothing)]
      (AstCon mkSoloCon [AstVar (binderIdent satB0)] [])
    twoBindLetBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] twoBindLet0])
    twoBindLet0 = AstLet False
      [ AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent ww2B0)] Nothing)
      , AstBind (local "sat2" 8 ["lifted"]) (AstConRhs "current" iHashCon [AstVar (binderIdent ww2B0)] Nothing)
      ] (AstCon mkSoloCon [AstVar (binderIdent satB0)] [])
    staleBoxBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] staleLet0])
    staleLet0 = AstLet False [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent wwB0)] Nothing)]
      (AstCon mkSoloCon [AstVar (binderIdent satB0)] [])
    closureBoxBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] closureLet0])
    closureBoxBodyRhs = AstClosure "reentrant" "current" [] [voidFormal]
      (AstApp workerIdent0 []) (Just [AstRep "lifted"]) Nothing
    closureLet0 = AstLet False [AstBind satB0 closureBoxBodyRhs]
      (AstCon mkSoloCon [AstVar (binderIdent satB0)] [])
    wrongTermBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] wrongLet0])
    wrongLet0 = AstLet False [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent ww2B0)] Nothing)]
      (AstCon iHashCon [AstVar (binderIdent satB0)] [])
    directTermBody = outerCase0 (AstApp (binderIdent dsB0) []) `withInner`
      (AstCase (AstApp workerIdent0 [AstVar (binderIdent wwB0), AstVar voidPrim])
        wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] directLet0])
    directLet0 = AstLet False [AstBind satB0 (AstConRhs "current" iHashCon [AstVar (binderIdent ww2B0)] Nothing)]
      (AstCon mkSoloCon [AstVar (binderIdent ww2B0)] [])
    updatableWorkerRhs = AstClosure "updatable" "dont-care" [] [wwFormal, voidFormal]
      (AstCon mkSoloCon [AstVar (binderIdent wwFormal)] []) (Just [AstRep "int"]) Nothing
    twoVoidWorkerRhs = AstClosure "reentrant" "dont-care" [] [voidFormal, voidFormal2]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "0")] []) (Just [AstRep "int"]) Nothing
    singleVoidWorkerRhs = AstClosure "reentrant" "dont-care" [] [voidFormal]
      (AstCon mkSoloCon [AstLitArg (NumberLiteral "int" "0")] []) (Just [AstRep "int"]) Nothing
    withInner outer inner = case outer of
      AstCase scrut bndr altType [AstAlt con binders _] ->
        AstCase scrut bndr altType [AstAlt con binders inner]
      _ -> outer
    innerCaseApp worker args = AstCase (AstApp worker args)
      wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] innerLet0]

lowerRefusalTable :: IO Bool
lowerRefusalTable = and <$> sequence
  [ assert "plain alternative refuses (no resume claim)"
      (isLeft (lowerStmEntrySeqHandlerMethods doc0 req0 plainAlt))
  , assert "wrong resume constructor refuses"
      (isLeft (lowerStmEntrySeqHandlerMethods doc0 req0 badResumeAlt))
  , assert "wrong resume word count refuses"
      (isLeft (lowerStmEntrySeqHandlerMethods doc0 req0 badCountsAlt))
  , assert "int-first formal spell refuses"
      (isLeft (lowerStmEntrySeqHandlerMethods doc0 req0 intArgAlt))
  , assert "int result spell refuses"
      (isLeft (lowerStmEntrySeqHandlerMethods doc0 req0 intResultAlt))
  , assert "refs mismatch refuses"
      (isLeft (lowerStmEntrySeqHandlerMethods doc0 req0 badRefsAlt))
  , assert "missing worker placement row refuses"
      (lowerStmEntrySeqHandlerMethods doc0 noWorkerReq alt0
        == Left "stm entry-seq handler request has no worker placement row")
  , assert "worker outside the request inventory refuses"
      (lowerStmEntrySeqHandlerMethods doc0 noWorkerCoverReq alt0
        == Left "stm entry-seq handler worker is not covered by the request inventory")
  , assert "colliding worker label refuses"
      (lowerStmEntrySeqHandlerMethods doc0 collidingWorkerReq alt0
        == Left "stm entry-seq handler worker label collides with the resume placement")
  , assert "colliding worker label refuses on the result resume"
      (lowerStmEntrySeqHandlerMethods doc0 collidingWorkerReq2 alt0
        == Left "stm entry-seq handler worker label collides with the resume placement")
  , assert "request module mismatch refuses"
      (lowerStmEntrySeqHandlerMethods otherUnitDoc0 req0 alt0
        == Left "stm entry-seq handler request module differs from its source document")
  , assert "direct-application body refuses lowering"
      (lowerStmEntrySeqHandlerMethods (docWithBody directLowerBody) req0 alt0
        == Left "stm entry-seq handler entry body is not the outer unbox case")
  , assert "missing I# descriptor refuses"
      (lowerStmEntrySeqHandlerMethods doc0 noCtorReq alt0
        == Left "stm entry-seq handler request lacks the source I# descriptor")
  , assert "unbound box tycon refuses"
      (lowerStmEntrySeqHandlerMethods noTyconDoc req0 alt0
        == Left "stm entry-seq handler box tycon does not uniquely bind the box constructor")
  ]
  where
    (doc0, entryKey0_, _, workerKey0_, _) = canonDoc
    (req0, alt0) = handlerReq entryKey0_ workerKey0_
    otherUnitDoc0 = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    noTyconDoc = case doc0 of
      AstDoc version unit modul header items cons _ externals ->
        AstDoc version unit modul header items cons [] externals
    plainAlt = RefBodyAlt entryKey0_ 41 Function 2 41 [workerKey0_] [] ["lifted", "void"] ["lifted"]
    badResumeAlt = RefCaseBodyAlt entryKey0_ 41 Function 2 41 [workerKey0_] [] ["lifted", "void"] ["lifted"]
      [CaseResume 42 1 0]
    badCountsAlt = RefCaseBodyAlt entryKey0_ 41 Function 2 41 [workerKey0_] [] ["lifted", "void"] ["lifted"]
      [CaseWordResultResume 42 0 0 0]
    intArgAlt = RefCaseBodyAlt entryKey0_ 41 Function 2 41 [workerKey0_] [] ["int", "void"] ["lifted"]
      [CaseResume 42 1 0, CaseWordResultResume 43 0 0 1]
    intResultAlt = RefCaseBodyAlt entryKey0_ 41 Function 2 41 [workerKey0_] [] ["lifted", "void"] ["int"]
      [CaseResume 42 1 0, CaseWordResultResume 43 0 0 1]
    badRefsAlt = RefCaseBodyAlt entryKey0_ 41 Function 2 41 [] [] ["lifted", "void"] ["lifted"]
      [CaseResume 42 1 0, CaseWordResultResume 43 0 0 1]
    noWorkerReq = req0
      { mrBindings = [row | row <- mrBindings req0, mbId row == entryKey0_] }
    noWorkerCoverReq = noWorkerReq
      { mrInventory = [entryKey0_] }
    collidingWorkerReq = req0
      { mrBindings = [entryRow0, collidingWorkerRow] }
    collidingWorkerReq2 = req0
      { mrBindings = [entryRow0, collidingWorkerRow2] }
    entryRow0 = ModuleBinding entryKey0_ LM.KindFunction (Just 41) (Just 2)
      (Just ["lifted", "void"]) (Just ["lifted"]) Nothing Nothing [workerKey0_] Nothing
      (Just (BodyInfo "b41.info" ["lifted", "void"] [] Nothing))
    collidingWorkerRow = ModuleBinding workerKey0_ LM.KindFunction (Just 42) (Just 2)
      (Just ["int", "void"]) Nothing Nothing Nothing [workerKey0_] Nothing Nothing
    collidingWorkerRow2 = ModuleBinding workerKey0_ LM.KindFunction (Just 43) (Just 2)
      (Just ["int", "void"]) Nothing Nothing Nothing [workerKey0_] Nothing Nothing
    noCtorReq = req0
      { mrConstructors = [] }
    directLowerBody = AstApp workerIdent0 [AstVar voidPrim]

-- | The Main run-continuation rebox tail shares the outer shape (two
-- formals, outer @alg Int@ case on the applied lifted formal, sat
-- @I#@ rebox let, @MkSolo#@ terminal) but suspends on @$wrun*@ applied
-- to @[void#, (##)]@, never to the unboxed word. The handler lane must
-- refuse it at the word-passing gate so Main keeps the family.
mainNegative :: IO Bool
mainNegative = and <$> sequence
  [ assert "Main rebox tail refuses (inner application passes no unboxed word)"
      (handlerDiagnosis mainDoc mainKey
        == Left "stm entry-seq handler inner worker application does not pass the unboxed word")
  , assert "Main rebox tail is not the handler shape"
      (not (handlerShape mainDoc mainKey))
  ]
  where
    mainEntry = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "runSuccess1" Nothing (Just 0)
    mainKey = LM.Identity "binding" "test-unit" "Worker" "runSuccess1" "v" (Just 0) Nothing
    mainWorker = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wrunSuccess" Nothing (Just 0)
    unitHash = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "(##)" Nothing Nothing
    mainWorkerRhs = AstClosure "reentrant" "dont-care" [] [voidFormal, voidFormal2]
      (AstLit (NumberLiteral "int" "0")) (Just [AstRep "int"]) Nothing
    mainInner = AstCase (AstApp mainWorker [AstVar voidPrim, AstVar unitHash])
      wild1B0 (MultiAlt 1) [AstAlt (DataAlt mkSoloCon) [ww2B0] innerLet0]
    mainBody = AstCase (AstApp (binderIdent dsB0) [])
      wildB0 (AlgAlt intTycon) [AstAlt (DataAlt iHashCon) [wwB0] mainInner]
    mainDoc = case canonDoc of
      (AstDoc version unit modul header _ cons tycons externals, _, _, _, _) ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder mainEntry [AstRep "lifted"] (Just True))
              (AstClosure "reentrant" "dont-care" [] [dsB0, voidFormal]
                mainBody (Just [AstRep "lifted"]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder mainWorker [AstRep "lifted"] (Just True)) mainWorkerRhs]
          ] cons tycons externals

admissionsPin :: IO Bool
admissionsPin = assert "handler lane proposes no new runtime admission"
  (null proposedStmEntrySeqHandlerAdmissions)
