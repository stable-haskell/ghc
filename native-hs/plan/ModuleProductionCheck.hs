-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Production-path regression coverage for the generic native module
-- seam: hand-built documents through the committed entry points
-- ('nativeUniqueAdmitted', 'collectEntryMethods' with the
-- 'verifyEntrySelection' agreement it enforces, 'matchContinuation'
-- and 'validateFinishedMethod'), the production carriers they feed
-- ('collectionGeometry', 'resumeIndexFor', the canonical geometry
-- bytes) and the envelope refusal gate ('produceEnvelope'), plus
-- the frozen-pair resume profile ('pairResumeMethodInfo' carries
-- the frozen descriptor arity 1 literally; 'checkPairResumeInfo'
-- refuses a mutated formal or a swapped entry descriptor). A
-- companion real-pair section admits the smallest genuine frame pair
-- through the actual projection, relocation and match path end to
-- end beside the hand-built unit constructor.
--
-- Two hand-built modules drive the whole path from the bound document
-- to the envelope carriers: a Hello-shaped five-method profile (whose
-- geometry bytes must stay byte-identical) and a generic entry/resume
-- pair (a pure callee plus a v1.11 frame-continuation caller) joined
-- through the collection seam. Refusal rows pin every production
-- refusal axis: unsupported plan gates and formal spells decline,
-- self-contradictory documents are invalid, unplaced import transfers
-- refuse, duplicate bindings refuse, and a continuation entry without
-- its single FUNCTION info refuses. Per-method role validation runs
-- against the seam-derived context (the placed identities and labels
-- plus the allocated resume index), never an invented list.
--
-- Hand-built documents guard the machinery, never source agreement:
-- only fresh GHC output proves the latter. No fixture is read, no
-- code is executed, and no stdout prediction is staked here (the
-- committed NoInlineWorker UNVERIFIED predictions stand untouched).
-- 'verifyEntrySelection' is exercised through 'collectEntryMethods'
-- (it is not exported); no existing check is modified.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf, zip4)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint)
  , MethodInfo (..)
  , validateFinishedMethod
  )
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DefaultAlt)
  , AstAltType (PrimAlt)
  , AstBind (AstBind)
  , AstBinder (AstBinder)
  , AstArg (AstLitArg, AstVar)
  , AstDoc (AstDoc)
  , AstExpr (AstApp, AstCase, AstLit, AstOp)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  , readAstDoc
  )
import Jstg.Json (parseJson)
import ModuleBody (BodyRole (EntryBlock, ResumeBlock))
import ModuleCollection
  ( CollectionGeometry (..)
  , ContinueSpec (..)
  , abExported
  , abIdentity
  , binaryOwner
  , collectEntryMethods
  , collectionGeometry
  , encodeCollectionGeometry
  , matchContinuation
  , matchPairContinuation
  , nativeUniqueAdmitted
  , parseCollectionGeometry
  , relocatePairPlans
  , resumeIndexFor
  , validateRoutedRequest
  )
import ModuleEnvelope
  ( Envelope (..)
  , EnvelopeRefusal (..)
  , checkPairResumeInfo
  , pairResumeMethodInfo
  , produceEnvelope
  , produceEnvelopeNative
  )
import ModuleProduce (bindingPlacement)
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , ProgramEntry (..)
  , RefBodyAlt (..)
  )
import ModuleScaffold (lowerContinue)
import PlanAdmission
  ( MethodSpec (..)
  , WantedWorker (..)
  )
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , SlotDecl (..)
  , SlotType (TyLong)
  , TargetBinding (..)
  , WorkerIdent (..)
  , exactReserved
  , planGate
  , planGateV111
  , planGateV15
  )
import PlanRoute (classifyFrameWorker)

main :: IO ()
main = do
  helloProfileAdmission
  genericPairAssembly
  refusalRows
  roleValidationRows
  pairResumeFormalControls
  pairRealPathControls
  nativeDocControl
  helloNativeDocControl
  helloRoutedControls
  putStrLn "ModuleProductionCheck: production-path checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

requireRight :: String -> Either String a -> IO a
requireRight _ (Right value) = pure value
requireRight label (Left why) = ioError (userError (label ++ ": " ++ why))

isUnsupported :: Either EnvelopeRefusal a -> Bool
isUnsupported (Left (UnsupportedShape _)) = True
isUnsupported _ = False

isInvalid :: Either EnvelopeRefusal a -> Bool
isInvalid (Left (InvalidDocument _)) = True
isInvalid _ = False

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

owner :: String
owner = "hs/u/Main"

workerIdent, mainIdent, printIdent, importIdent, ghostIdent :: LM.Identity
workerIdent = LM.Identity "binding" "u" "Main" "worker" "v" Nothing Nothing
mainIdent = LM.Identity "binding" "u" "Main" "main" "v" Nothing Nothing
printIdent = LM.Identity "binding" "u" "Main" "print1" "v" Nothing Nothing
importIdent = LM.Identity "binding" "b" "Ext" "ext" "v" Nothing Nothing
ghostIdent = LM.Identity "binding" "u" "Main" "ghost" "v" Nothing Nothing

workerAst, mainAst, printAst :: AstIdent
workerAst = AstIdent BindingEntity (Just "u") (Just "Main") "v" "worker" Nothing Nothing
mainAst = AstIdent BindingEntity (Just "u") (Just "Main") "v" "main" Nothing Nothing
printAst = AstIdent BindingEntity (Just "u") (Just "Main") "v" "print1" Nothing Nothing

workerClosure :: AstRhs
workerClosure =
  AstClosure "reentrant" "dont-care" [] [] (AstLit (NumberLiteral "int" "1"))
    (Just [AstRep "int"]) Nothing

caseBinder :: AstBinder
caseBinder =
  AstBinder (AstIdent BindingEntity Nothing Nothing "v" "r" Nothing Nothing)
    [AstRep "int"] Nothing

mainClosure :: AstRhs
mainClosure =
  AstClosure "reentrant" "dont-care" [] []
    (AstCase (AstApp workerAst []) caseBinder (PrimAlt (AstRep "int"))
      [AstAlt DefaultAlt [] (AstLit (NumberLiteral "int" "0"))])
    (Just [AstRep "lifted"]) Nothing

printItem, workerGroup, mainGroup :: AstItem
printItem = AstString (AstBinder printAst [AstRep "addr"] (Just True)) "TX"
workerGroup =
  AstBindGroup False [AstBind (AstBinder workerAst [AstRep "lifted"] (Just True)) workerClosure]
mainGroup =
  AstBindGroup False [AstBind (AstBinder mainAst [AstRep "lifted"] (Just True)) mainClosure]

prodDoc :: AstDoc
prodDoc =
  AstDoc "2.2-draft" "u" "Main" [] [printItem, workerGroup, mainGroup] [] [] []

dupDoc :: AstDoc
dupDoc =
  AstDoc "2.2-draft" "u" "Main" [] [printItem, workerGroup, workerGroup, mainGroup]
    [] [] []

callerWorker, calleeWorker :: WorkerIdent
callerWorker = WorkerIdent "u" "Main" "main" "v"
calleeWorker = WorkerIdent "u" "Main" "worker" "v"

calleeTb, importTb :: TargetBinding
calleeTb =
  TargetBinding "binding" "u" "Main" "worker" "v" Nothing Nothing
    (MethodRef owner "b0") (owner ++ ".class")
importTb =
  TargetBinding "binding" "b" "Ext" "ext" "v" Nothing Nothing
    (MethodRef owner "b9") (owner ++ ".class")

calleePlan :: Plan
calleePlan =
  Plan calleeWorker (MethodRef owner "b0") docHash srcHash exactReserved []
    [OLabel "b0" [0, 1], OLdcInt 2, OIReturn]
    (Admission calleeWorker docHash srcHash planGate)

entryCode :: TargetBinding -> [Op]
entryCode tb =
  [ OLabel "e" [0, 1]
  , OALoad 1, OLdcInt 0, OLdcInt 1, OReserve 0 1
  , OIfeq "f", OGoto "ok"
  , OLabel "f" [0, 1], OALoad 1, OReserveFailed, OIReturn
  , OLabel "ok" [0, 1]
  , OALoad 1, OALoad 0, OResumeInfo "s", OPushInfo
  , OALoad 1, OALoad 0, OGetCalleeInfo tb, OPutNext, OLdcInt 0, OIReturn
  , OLabel "s" [0, 1], OALoad 1, OPopInfo, OLdcInt 0, OIReturn
  ]

entryPlan :: Plan
entryPlan =
  Plan callerWorker (MethodRef owner "b1") docHash srcHash exactReserved []
    (entryCode calleeTb)
    (Admission callerWorker docHash srcHash planGateV111)

importEntryPlan :: Plan
importEntryPlan = entryPlan { pCode = entryCode importTb }

printImport :: LM.Import
printImport = LM.Import importIdent 1 ["lifted"] Nothing

workerBinding, mainBinding :: ModuleBinding
workerBinding =
  ModuleBinding workerIdent LM.KindFunction (Just 0) (Just 1) (Just ["word"])
    Nothing Nothing Nothing [] (Just calleePlan) Nothing
mainBinding =
  ModuleBinding mainIdent LM.KindFunction (Just 1) (Just 1) (Just ["word"])
    Nothing Nothing Nothing [] (Just entryPlan) Nothing

prodRequest :: ModuleRequest
prodRequest = ModuleRequest
  { mrUnit = "u"
  , mrModule = "Main"
  , mrDocHash = docHash
  , mrSrcHash = srcHash
  , mrBlockEntries = [mainIdent]
  , mrProgramEntry = Just (ProgramEntry mainIdent "Main")
  , mrImports = [printImport]
  , mrStatics = [LM.StaticEntry printIdent "addr"]
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = [workerBinding, mainBinding]
  , mrInventory = [printIdent, workerIdent, mainIdent]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  -- Scalar-only fixture: every binding carries an embedded plan, so
  -- no body alternative rides along.
  , mrBodyAlts = []
  }

mysteryReq, disagreeReq, dupLabelReq :: ModuleRequest
mysteryReq =
  prodRequest { mrBindings = [workerBinding, mainBinding { mbArgReps = Just ["mystery"] }] }
disagreeReq = prodRequest
  { mrBindings = [workerBinding { mbBody = Just (calleePlan { pWorker = callerWorker }) }, mainBinding] }
dupLabelReq = prodRequest { mrBindings = [workerBinding, mainBinding, mainBinding] }

helloLabels :: [Integer]
helloLabels = [0, 1, 2, 3, 4]

helloIdent :: Integer -> LM.Identity
helloIdent label = LM.Identity "binding" "u" "Hello" ("h" ++ show label) "v" Nothing Nothing

helloIdents :: [LM.Identity]
helloIdents = map helloIdent helloLabels

helloGroup :: Integer -> AstItem
helloGroup label = AstBindGroup False
  [AstBind
    (AstBinder
      (AstIdent BindingEntity (Just "u") (Just "Hello") "v" ("h" ++ show label) Nothing Nothing)
      [AstRep "lifted"] (Just True))
    (AstClosure "reentrant" "dont-care" [] []
      (AstLit (NumberLiteral "int" "0")) (Just [AstRep "int"]) Nothing)]

helloDoc :: AstDoc
helloDoc = AstDoc "2.2-draft" "u" "Hello" [] (map helloGroup helloLabels) [] [] []

helloPlan :: Integer -> Plan
helloPlan label =
  let name = "h" ++ show label
      worker = WorkerIdent "u" "Hello" name "v"
  in Plan worker (MethodRef "hs/u/Hello" ("b" ++ show label)) docHash srcHash
    exactReserved [] [OLabel ("b" ++ show label) [0, 1], OLdcInt label, OIReturn]
    (Admission worker docHash srcHash planGate)

helloBinding :: Integer -> ModuleBinding
helloBinding label =
  ModuleBinding (helloIdent label) LM.KindFunction (Just label) (Just 1)
    (Just ["lifted"]) Nothing Nothing Nothing [] (Just (helloPlan label)) Nothing

helloRequest :: ModuleRequest
helloRequest = ModuleRequest
  { mrUnit = "u"
  , mrModule = "Hello"
  , mrDocHash = docHash
  , mrSrcHash = srcHash
  , mrBlockEntries = [helloIdent 0]
  , mrProgramEntry = Just (ProgramEntry (helloIdent 0) "Hello")
  , mrImports = []
  , mrStatics = []
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings = map helloBinding helloLabels
  , mrInventory = helloIdents
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  -- Scalar-only fixture: every binding carries an embedded plan, so
  -- no body alternative rides along.
  , mrBodyAlts = []
  }

pureMethod, entryMethod, resumeMethod, papMethod, popNoPopMethod :: FinishedMethod
pureMethod = FinishedMethod workerIdent owner "b0" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 0 Function "b0" 1 0 0 0 0 False]
  [FLabel "e", FLdcInt 0, FIReturn]
entryMethod = FinishedMethod mainIdent owner "b1" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 3 [MethodInfo 1 Function "b1" 1 1 0 0 0 False]
  [ FLabel "e", FLoadRef 1, FLdcInt 0, FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  ]
resumeMethod = FinishedMethod mainIdent owner "b3" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 3 ReturnPoint "b3" 0 0 0 0 0 False]
  [ FLabel "e", FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop, FAReturn
  ]
papMethod = FinishedMethod workerIdent owner "b0" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 0 Function "b0" 1 0 0 0 0 False]
  [ FLabel "e"
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 9
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , FAReturn
  ]
popNoPopMethod = resumeMethod
  { fmCode =
      [ FLabel "e", FLoadRef 1
      , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      , FIReturn
      ]
  }

returnPointInfo :: MethodInfo
returnPointInfo = MethodInfo 1 ReturnPoint "b1" 1 1 0 0 0 False

mainPlacedOf
  :: [(LM.Identity, Integer, Maybe Plan, [MethodInfo])]
  -> IO (LM.Identity, Integer, Maybe Plan, [MethodInfo])
mainPlacedOf placed =
  case [entry | entry@(ident, _, _, _) <- placed, ident == mainIdent] of
    [found] -> pure found
    _ -> ioError (userError "pair selection places the entry exactly once")

-- | Scalar-only test entries carry embedded plans; unwrap one for the
-- frame-guard call sites (the guard itself only ever sees scalar
-- frame candidates).
requirePlanEntry :: String -> (LM.Identity, Integer, Maybe Plan, [MethodInfo]) -> IO (LM.Identity, Integer, Plan, [MethodInfo])
requirePlanEntry label entry = case entry of
  (ident, entryLabel, Just plan, infos) -> pure (ident, entryLabel, plan, infos)
  _ -> ioError (userError (label ++ ": entry without an embedded plan"))

helloProfileAdmission :: IO ()
helloProfileAdmission = do
  admitted <- requireRight "hello-profile admission" (nativeUniqueAdmitted helloDoc)
  assert "hello-profile admits five bindings in document order"
    (map abIdentity admitted == helloIdents)
  assert "hello-profile binders carry the exported flag"
    (all abExported admitted)
  placed <-
    requireRight "hello-profile selection" (collectEntryMethods helloDoc helloRequest)
  assert "hello-profile places b0..b4"
    ([label | (_, label, _, _) <- placed] == helloLabels)
  geo <- requireRight "hello-profile geometry" (collectionGeometry helloRequest)
  assert "hello-profile owner is binary slash form" (cgOwner geo == "hs/u/Hello")
  assert "hello-profile entry is label 0" (cgEntryLabel geo == 0)
  assert "hello-profile places five methods" (length (cgMethods geo) == 5)
  assert "hello-profile dotted modules map to binary slash form"
    (binaryOwner "ghc-internal" "GHC.Internal.CString"
      == "hs/ghc-internal/GHC/Internal/CString")
  let bytes = encodeCollectionGeometry geo
  back <- requireRight "hello-profile geometry parses" (parseCollectionGeometry bytes)
  assert "hello-profile geometry round-trips" (back == geo)
  assert "hello-profile geometry re-encodes byte-identically"
    (encodeCollectionGeometry back == bytes)

genericPairAssembly :: IO ()
genericPairAssembly = do
  admitted <- requireRight "pair admission" (nativeUniqueAdmitted prodDoc)
  assert "pair admits string, worker and entry in document order"
    (map abIdentity admitted == [printIdent, workerIdent, mainIdent])
  placed <- requireRight "pair selection" (collectEntryMethods prodDoc prodRequest)
  geo <- requireRight "pair geometry" (collectionGeometry prodRequest)
  assert "pair owner is binary slash form" (cgOwner geo == owner)
  assert "pair entry is label 1" (cgEntryLabel geo == 1)
  assert "pair carries the declared import" (cgImports geo == [importIdent])
  assert "pair carries the print static" (cgStatics geo == [printIdent])
  assert "resume index sits above every placed label" (resumeIndexFor geo 1 == 3)
  mainPlaced <- mainPlacedOf placed
  mainEntry <- requirePlanEntry "pair continuation" mainPlaced
  spec <- requireRight "pair continuation"
    (matchContinuation prodDoc geo placed mainEntry)
  assert "continuation entry label" (csEntryLabel spec == 1)
  assert "continuation resume name" (csResumeName spec == "s")
  assert "continuation resume index" (csResumeIndex spec == 3)
  assert "continuation saves no words" (csSavedW spec == 0)
  assert "continuation callee label" (csCalleeLabel spec == 0)
  assert "continuation print strings" (csStrings spec == [("TX", 0)])
  let bytes = encodeCollectionGeometry geo
  back <- requireRight "pair geometry parses" (parseCollectionGeometry bytes)
  assert "pair geometry round-trips" (back == geo)
  assert "pair geometry re-encodes byte-identically"
    (encodeCollectionGeometry back == bytes)

refusalRows :: IO ()
refusalRows = do
  placed <- requireRight "refusal selection" (collectEntryMethods prodDoc prodRequest)
  geo <- requireRight "refusal geometry" (collectionGeometry prodRequest)
  (_, _, _, placedInfos) <- mainPlacedOf placed
  assert "generic pair declines the envelope: unsupported shape"
    (isUnsupported (produceEnvelope docHash srcHash prodDoc))
  assert "duplicated inventory is an invalid document"
    (isInvalid (produceEnvelope docHash srcHash dupDoc))
  let tailGatePlan =
        entryPlan { pAdmission = (pAdmission entryPlan) { aGate = planGateV15 } }
  assert "tail gate declines the continuation seam"
    (isLeft (matchContinuation prodDoc geo placed (mainIdent, 1, tailGatePlan, placedInfos)))
  assert "unknown formal spell declines placement"
    (isLeft (collectEntryMethods prodDoc mysteryReq))
  assert "foreign worker disagrees with the placed identity"
    (isLeft (collectEntryMethods prodDoc disagreeReq))
  assert "unplaced import transfer refuses the continuation"
    (isLeft (matchContinuation prodDoc geo placed (mainIdent, 1, importEntryPlan, placedInfos)))
  assert "duplicated labels refuse placement"
    (isLeft (collectEntryMethods prodDoc dupLabelReq))
  assert "continuation without info refuses"
    (isLeft (matchContinuation prodDoc geo placed (mainIdent, 1, entryPlan, [])))
  assert "continuation with a return-point info refuses"
    (isLeft
      (matchContinuation prodDoc geo placed (mainIdent, 1, entryPlan, [returnPointInfo])))

validateRole
  :: [LM.Identity] -> [(LM.Identity, Integer)] -> [FinishedMethod] -> FinishedMethod -> IO ()
validateRole provided labels methods method =
  case validateFinishedMethod provided labels methods method of
    Right () -> pure ()
    Left why -> ioError (userError ("role rejects " ++ fmName method ++ ": " ++ why))

roleValidationRows :: IO ()
roleValidationRows = do
  placed <- requireRight "role selection" (collectEntryMethods prodDoc prodRequest)
  geo <- requireRight "role geometry" (collectionGeometry prodRequest)
  mainPlaced <- mainPlacedOf placed
  mainEntry <- requirePlanEntry "role continuation" mainPlaced
  spec <- requireRight "role continuation"
    (matchContinuation prodDoc geo placed mainEntry)
  let provided = [workerIdent, mainIdent]
      labels =
        [(ident, label) | (ident, label, _, _) <- placed]
          ++ [(mainIdent, csResumeIndex spec)]
      methods = [pureMethod, entryMethod, resumeMethod]
  mapM_ (validateRole provided labels methods) methods
  assert "dotted owner refuses"
    (isLeft
      (validateFinishedMethod provided labels methods
        (pureMethod { fmOwner = "hs/u/Bad.Mod" })))
  assert "name without a recorded label refuses"
    (isLeft
      (validateFinishedMethod provided labels methods (pureMethod { fmName = "b7" })))
  assert "duplicated info declaration refuses"
    (isLeft
      (validateFinishedMethod provided labels (methods ++ [resumeMethod]) resumeMethod))
  assert "pap call without a declared info refuses"
    (isLeft (validateFinishedMethod provided labels methods papMethod))
  assert "popR without pop refuses"
    (isLeft (validateFinishedMethod provided labels methods popNoPopMethod))
  assert "unknown binding refuses"
    (isLeft
      (validateFinishedMethod provided labels methods
        (pureMethod { fmBinding = ghostIdent })))

-- | Frozen-pair resume formal profile: the authoritative entry info
-- in the frozen FUNCTION arity2/W2/R0 shape and the matched
-- continuation spec with the frozen saved-word count. Resume name
-- and index are the authoritative allocated labels, matching the
-- bridge convention (resume above every placed label).
pairEntryInfo :: MethodInfo
pairEntryInfo = MethodInfo 1 Function "b1" 2 2 0 0 0 False

pairSpec :: ContinueSpec
pairSpec = ContinueSpec
  { csEntryLabel = 1
  , csResumeName = "b3"
  , csResumeIndex = 3
  , csSavedW = 1
  , csCalleeLabel = 0
  , csEntryOps = []
  , csResumeOps = []
  , csStrings = []
  }

-- | Frozen-pair resume formal controls: the pair emission carries
-- the frozen descriptor arity literally (formal 1 with incoming
-- 1W/0R and saved 1W/0R), never the generic arity-0 reconstruction,
-- and the pair agreement accepts exactly that shape while refusing
-- a mutated formal (0, 2) or the swapped entry-shaped descriptor in
-- the resume slot.
pairResumeFormalControls :: IO ()
pairResumeFormalControls = do
  emitted <- requireRight "pair resume emission" (pairResumeMethodInfo pairEntryInfo pairSpec)
  assert "pair resume carries the frozen formal 1" (miFormalArity emitted == 1)
  assert "pair resume carries one incoming word, no refs"
    (miIncomingW emitted == 1 && miIncomingR emitted == 0)
  assert "pair resume carries one saved word, no refs"
    (miSavedW emitted == 1 && miSavedR emitted == 0)
  assert "pair resume repeats the entry capture width"
    (miCaptureFullWidth emitted == miCaptureFullWidth pairEntryInfo)
  requireRight "pair resume agreement accepts the frozen shape"
    (checkPairResumeInfo pairSpec pairEntryInfo emitted "pair")
  assert "pair resume agreement refuses formal 0"
    (isLeft (checkPairResumeInfo pairSpec pairEntryInfo (emitted { miFormalArity = 0 }) "pair"))
  assert "pair resume agreement refuses formal 2"
    (isLeft (checkPairResumeInfo pairSpec pairEntryInfo (emitted { miFormalArity = 2 }) "pair"))
  assert "pair resume agreement refuses the swapped entry descriptor"
    (isLeft (checkPairResumeInfo pairSpec pairEntryInfo pairEntryInfo "pair"))

-- | Frame-shaped pair document: the smallest real pair the bridge
-- admits. The caller is the frozen two-Int#-to-Int# frame shape (a
-- case on one direct unary call of the callee with a direct Int#
-- addition continuation) and the callee is the frozen unary Int#
-- plus-one shape, both with the exact binder and identity discipline
-- the frozen projector demands (exported lifted top binders, local
-- int formals with distinct canonical ordinals). The print string
-- rides along so the matched spec resolves strings exactly like the
-- generic profile.
pairFrameFirstIdent, pairFrameCallIdent, pairFrameResultIdent, pairFrameCalleeIdent :: AstIdent
pairFrameFirstIdent = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 1)
pairFrameCallIdent = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 2)
pairFrameResultIdent = AstIdent BindingEntity Nothing Nothing "v" "r" Nothing (Just 3)
pairFrameCalleeIdent = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 4)

pairFrameFirstArg, pairFrameCallArg, pairFrameResultBinder, pairFrameCalleeArg :: AstBinder
pairFrameFirstArg = AstBinder pairFrameFirstIdent [AstRep "int"] Nothing
pairFrameCallArg = AstBinder pairFrameCallIdent [AstRep "int"] Nothing
pairFrameResultBinder = AstBinder pairFrameResultIdent [AstRep "int"] Nothing
pairFrameCalleeArg = AstBinder pairFrameCalleeIdent [AstRep "int"] Nothing

pairFrameCalleeClosure :: AstRhs
pairFrameCalleeClosure =
  AstClosure "reentrant" "dont-care" [] [pairFrameCalleeArg]
    (AstOp (PrimOp "+#")
      [AstVar pairFrameCalleeIdent, AstLitArg (NumberLiteral "int" "1")]
      [AstRep "int"] Nothing)
    (Just [AstRep "int"]) Nothing

pairFrameCallerClosure :: AstRhs
pairFrameCallerClosure =
  AstClosure "reentrant" "dont-care" [] [pairFrameFirstArg, pairFrameCallArg]
    (AstCase (AstApp workerAst [AstVar pairFrameCallIdent]) pairFrameResultBinder
      (PrimAlt (AstRep "int"))
      [AstAlt DefaultAlt []
        (AstOp (PrimOp "+#")
          [AstVar pairFrameFirstIdent, AstVar pairFrameResultIdent]
          [AstRep "int"] Nothing)])
    (Just [AstRep "int"]) Nothing

pairFrameDoc :: AstDoc
pairFrameDoc =
  AstDoc "2.2-draft" "u" "Main" []
    [ printItem
    , AstBindGroup False
        [AstBind (AstBinder workerAst [AstRep "lifted"] (Just True)) pairFrameCalleeClosure]
    , AstBindGroup False
        [AstBind (AstBinder mainAst [AstRep "lifted"] (Just True)) pairFrameCallerClosure]
    ] [] [] []

-- | Selection-shaped query for the frame projection: the caller
-- identity plus the method spec the envelope route derives for the
-- authoritative entry label (owner law, canonical @b1@ name, the
-- word-bank pair), so the check projects exactly what the bridge
-- would project for this placement.
pairFrameWant :: WantedWorker
pairFrameWant = WantedWorker "u" "Main" "main" "v"

pairFrameMethod :: MethodSpec
pairFrameMethod = MethodSpec owner "b1" 0 1

-- | Placed-worker resolver for the frame projection: exactly the
-- placed worker resolves to its pinned (owner, @b0@) target,
-- mirroring the production selection-derived resolver; the projector
-- re-verifies every callee field itself.
pairFrameResolve :: AstIdent -> Either String TargetBinding
pairFrameResolve ident
  | ident == workerAst = Right calleeTb
  | otherwise = Left "pair frame callee is not the placed worker"

-- | Source-derived callee plan for the frame pair: the AST callee is
-- the unary Int# plus-one shape (one int formal, @x +# 1@), so the
-- embedded plan reads the word formal from bank 0, adds the literal 1
-- and writes the result word back, returning the constant status. The
-- generic constant-status plan ('calleePlan', no formal and no result
-- write) stays untouched for the generic pair.
pairFrameCalleePlan :: Plan
pairFrameCalleePlan =
  Plan calleeWorker (MethodRef owner "b0") docHash srcHash exactReserved
    [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
    [ OLabel "b0" [0, 1]
    , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
    , OLLoad 2, OLdcLong 1, OLAdd, OLStore 4
    , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
    , OLdcInt 2, OIReturn
    ]
    (Admission calleeWorker docHash srcHash planGate)

-- | Pair-frame worker binding: exactly the generic worker binding with
-- the source-derived callee plan above.
pairFrameWorkerBinding :: ModuleBinding
pairFrameWorkerBinding = workerBinding { mbBody = Just pairFrameCalleePlan }

-- | Request carrying the relocated entry half: the worker binding is
-- the pair-frame pure callee (the source-derived formal-plus-one plan
-- with its result write, not the generic constant-status plan), and
-- the caller binding declares the two word-bank formals the frozen
-- entry shape carries, so placement derives the frozen FUNCTION
-- arity-2 entry descriptor.
pairFrameRequest :: Plan -> ModuleRequest
pairFrameRequest entryHalf = ModuleRequest
  { mrUnit = "u"
  , mrModule = "Main"
  , mrDocHash = docHash
  , mrSrcHash = srcHash
  , mrBlockEntries = [mainIdent]
  , mrProgramEntry = Just (ProgramEntry mainIdent "Main")
  , mrImports = [printImport]
  , mrStatics = [LM.StaticEntry printIdent "addr"]
  , mrStaticDefs = []
  , mrConstructors = []
  , mrLiterals = []
  , mrBindings =
      [ pairFrameWorkerBinding
      , ModuleBinding mainIdent LM.KindFunction (Just 1) (Just 2)
          (Just ["word", "word"]) Nothing Nothing Nothing [] (Just entryHalf) Nothing
      ]
  , mrInventory = [printIdent, workerIdent, mainIdent]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  -- Scalar-only fixture: every binding carries an embedded plan, so
  -- no body alternative rides along.
  , mrBodyAlts = []
  }

-- | Real-pair resume controls: the smallest genuine pair through the
-- actual projection path. The frozen projector admits the
-- frame-shaped document ('classifyFrameWorker' with the
-- selection-shaped query and the placed-worker resolver, exactly as
-- the pair bridge calls it), checked relocation pins the admitted
-- halves onto the authoritative entry/resume labels, and the matched
-- spec comes out of 'matchPairContinuation' over the relocated
-- halves — never out of the hand-built unit constructor above. The
-- emitted resume must carry the frozen literal formal 1 with
-- incoming 1W/0R and saved 1W/0R end to end, and the agreement must
-- refuse the formal-0, formal-2 and swapped-entry mutants there too.
-- Entry and resume labels come from the authoritative
-- 'bindingPlacement' the production bridge uses (callee 0, caller
-- entry 1, resume 2), never a hardcoded pair or the legacy
-- 'resumeIndexFor'; the placed labels must equal that placement.
-- The section then assembles the finished pair through the existing
-- emission ('lowerContinue' plus the pair-specific resume info),
-- validates both methods as their own module context and demands
-- exact equality with a re-derivation from the same validated halves
-- (the d911 join rule). The full 'assemblePairCollection' join stays
-- shared-code owned (see the GOAL29 report for the boundary).
pairRealPathControls :: IO ()
pairRealPathControls = do
  admittedPair <- requireRight "pair frame projection"
    (classifyFrameWorker pairFrameWant pairFrameMethod docHash srcHash pairFrameResolve pairFrameDoc)
  (calleeEntry, calleeBlocks, calleeRoles) <- requireRight "pair authoritative callee placement"
    (bindingPlacement pairFrameDoc workerIdent)
  (entryGlobal, blockGlobals, blockRoles) <- requireRight "pair authoritative caller placement"
    (bindingPlacement pairFrameDoc mainIdent)
  assert "pair authoritative callee is label 0" (calleeEntry == 0)
  assert "pair authoritative callee is a single entry block"
    ((calleeBlocks, calleeRoles) == ([0], [EntryBlock]))
  assert "pair authoritative caller entry is label 1" (entryGlobal == 1)
  resumeGlobal <- case (blockGlobals, blockRoles) of
    ([entryBlock, resumeBlock], [EntryBlock, ResumeBlock])
      | entryBlock == entryGlobal -> pure resumeBlock
    _ -> ioError (userError "pair authoritative caller placement is not one entry plus one resume block")
  assert "pair authoritative resume is label 2" (resumeGlobal == 2)
  (entryHalf, resumeHalf) <- requireRight "pair frame relocation"
    (relocatePairPlans admittedPair [(workerIdent, calleeEntry), (mainIdent, entryGlobal)] owner docHash srcHash entryGlobal resumeGlobal)
  let pairReq = pairFrameRequest entryHalf
  placed <- requireRight "pair request selection" (collectEntryMethods pairFrameDoc pairReq)
  geo <- requireRight "pair request geometry" (collectionGeometry pairReq)
  assert "pair request places callee and caller"
    ([label | (_, label, _, _) <- placed] == [calleeEntry, entryGlobal])
  assert "pair request owner is binary slash form" (cgOwner geo == owner)
  assert "pair request entry is the authoritative entry label" (cgEntryLabel geo == entryGlobal)
  assert "pair authoritative resume collides with no placed label"
    (resumeGlobal `notElem` [label | (_, label, _, _) <- placed])
  (placedIdent, placedLabel, placedPlanMaybe, placedInfos) <- mainPlacedOf placed
  placedPlan <- case placedPlanMaybe of
    Just plan -> pure plan
    Nothing -> ioError (userError "pair request places the caller plan")
  assert "pair request places the caller identity" (placedIdent == mainIdent)
  assert "pair request places the authoritative entry label" (placedLabel == entryGlobal)
  assert "pair placed plan is the admitted entry half" (placedPlan == entryHalf)
  entryInfo <- case placedInfos of
    [single] -> pure single
    _ -> ioError (userError "pair request places exactly one entry FUNCTION info")
  assert "pair request derives the frozen entry descriptor" (entryInfo == pairEntryInfo)
  spec <- requireRight "pair continuation match"
    (matchPairContinuation pairFrameDoc geo placed (mainIdent, entryGlobal, resumeGlobal, entryHalf, resumeHalf) placedInfos)
  assert "pair match carries the authoritative entry label" (csEntryLabel spec == entryGlobal)
  assert "pair match carries the authoritative resume label" (csResumeIndex spec == resumeGlobal)
  assert "pair match carries the resume name" (csResumeName spec == "return_point")
  assert "pair match saves one word" (csSavedW spec == 1)
  assert "pair match resolves the callee label" (csCalleeLabel spec == calleeEntry)
  assert "pair match recovers the relocated entry region" (csEntryOps spec == pCode entryHalf)
  assert "pair match recovers the relocated resume region" (csResumeOps spec == pCode resumeHalf)
  assert "pair match resolves the print string" (csStrings spec == [("TX", 0)])
  emitted <- requireRight "pair resume emission" (pairResumeMethodInfo entryInfo spec)
  assert "pair resume carries the frozen formal 1" (miFormalArity emitted == 1)
  assert "pair resume carries one incoming word, no refs"
    (miIncomingW emitted == 1 && miIncomingR emitted == 0)
  assert "pair resume carries one saved word, no refs"
    (miSavedW emitted == 1 && miSavedR emitted == 0)
  assert "pair resume repeats the entry capture width"
    (miCaptureFullWidth emitted == miCaptureFullWidth entryInfo)
  requireRight "pair resume agreement accepts the frozen shape"
    (checkPairResumeInfo spec entryInfo emitted "pair")
  assert "pair resume agreement refuses formal 0"
    (isLeft (checkPairResumeInfo spec entryInfo (emitted { miFormalArity = 0 }) "pair"))
  assert "pair resume agreement refuses formal 2"
    (isLeft (checkPairResumeInfo spec entryInfo (emitted { miFormalArity = 2 }) "pair"))
  assert "pair resume agreement refuses the swapped entry descriptor"
    (isLeft (checkPairResumeInfo spec entryInfo entryInfo "pair"))
  lowered <- requireRight "pair finished lowering"
    (lowerContinue geo (mainIdent, entryGlobal, placedPlan, placedInfos) spec)
  (entryM, resumeGeneric) <- case lowered of
    [first, second] -> pure (first, second)
    _ -> ioError (userError "pair finished lowering is not one entry plus one resume method")
  assert "pair lowering emits the entry under the authoritative entry label"
    (fmName entryM == "b" ++ show entryGlobal)
  assert "pair lowering emits the resume under the authoritative resume label"
    (fmName resumeGeneric == "b" ++ show resumeGlobal)
  resumeInfo <- requireRight "pair finished resume info" (pairResumeMethodInfo entryInfo spec)
  assert "pair finished resume repeats the validated emission" (resumeInfo == emitted)
  let finishedPair = [entryM, resumeGeneric { fmInfos = [resumeInfo] }]
  requireRight "pair finished resume agreement"
    (checkPairResumeInfo spec entryInfo resumeInfo "pair finished")
  let provided = [workerIdent, mainIdent]
      labelMap =
        [(workerIdent, calleeEntry), (mainIdent, entryGlobal), (mainIdent, resumeGlobal)]
  mapM_ (validateRole provided labelMap finishedPair) finishedPair
  specAgain <- requireRight "pair continuation re-match"
    (matchPairContinuation pairFrameDoc geo placed (mainIdent, entryGlobal, resumeGlobal, entryHalf, resumeHalf) placedInfos)
  assert "pair re-match repeats the validated spec" (specAgain == spec)
  loweredAgain <- requireRight "pair finished re-lowering"
    (lowerContinue geo (mainIdent, entryGlobal, placedPlan, placedInfos) specAgain)
  resumeInfoAgain <- requireRight "pair finished resume re-info"
    (pairResumeMethodInfo entryInfo specAgain)
  (entryM2, resumeGeneric2) <- case loweredAgain of
    [first, second] -> pure (first, second)
    _ -> ioError (userError "pair finished re-lowering is not one entry plus one resume method")
  assert "pair finished methods equal the re-derived assembly"
    (finishedPair == [entryM2, resumeGeneric2 { fmInfos = [resumeInfoAgain] }])

-- | End-to-end native control on a non-fastpath document: the
-- @ref-tail-native-doc@ fixture carries a renamed helper and entry in
-- a different module, so it never takes the Hello fastpath. Driving
-- 'produceEnvelopeNative' over it must route both tail closures
-- through the REF lane (partition before scalar selection), produce
-- both body alternatives, lower them (imported and owned callees),
-- and re-derive plus exact-compare them at assembly. Helper-only
-- self-equality cannot catch a global ordering or assembly gap; this
-- control does.
nativeDocControl :: IO ()
nativeDocControl = do
  text <- readFile "tests/e2e/fixtures-finished-method/ref-tail-native-doc.jstg.json"
  raw <- case parseJson text of
    Left why -> ioError (userError ("native doc fixture is not JSON: " ++ why))
    Right jv -> pure jv
  doc <- case readAstDoc raw of
    Left why -> ioError (userError ("native doc fixture is not JSTG: " ++ why))
    Right d -> pure d
  env <- case produceEnvelopeNative docHash srcHash raw doc of
    Left refusal -> ioError (userError ("native doc envelope refused: " ++ show refusal))
    Right e -> pure e
  assert "native doc lowers both tail methods in placement order"
    (map fmName (envMethods env) == ["b0", "b1"])
  assert "native doc entry is main at label 1" (envEntryLabel env == 1)
  let byName name = [m | m <- envMethods env, fmName m == name]
  imported <- case byName "b0" of
    [m] -> pure m
    _ -> ioError (userError "native doc has no unique b0 method")
  assert "native doc imported call dispatches through the imports window"
    (hasNativeImportsWindow 0 (fmCode imported))
  owned <- case byName "b1" of
    [m] -> pure m
    _ -> ioError (userError "native doc has no unique b1 method")
  assert "native doc owned call dispatches through the infos window"
    (hasNativeInfosWindow (fmCode owned))
  -- The import fixture carries refusal shapes (an undeclared import
  -- callee and an unknown argument rep): driving the same native
  -- entry point over it must refuse as an invalid document, proving
  -- the negative path runs through the same production callgraph.
  importText <- readFile "tests/e2e/fixtures-finished-method/ref-tail-import.jstg.json"
  importRaw <- case parseJson importText of
    Left why -> ioError (userError ("import fixture is not JSON: " ++ why))
    Right jv -> pure jv
  importDoc <- case readAstDoc importRaw of
    Left why -> ioError (userError ("import fixture is not JSTG: " ++ why))
    Right d -> pure d
  assert "native entry refuses the import refusal shapes"
    (case produceEnvelopeNative docHash srcHash importRaw importDoc of
      Left _ -> True
      Right _ -> False)
  where
    hasNativeImportsWindow idx code =
      any isImportsField code && any isIdx code
      where
        isImportsField (FGetField _ field _) = field == "imports"
        isImportsField _ = False
        isIdx (FLdcInt n) = n == idx
        isIdx _ = False
    hasNativeInfosWindow code = any isInfosField code
      where
        isInfosField (FGetField _ field _) = field == "infos"
        isInfosField _ = False

-- | Canonical Hello end-to-end control through the native collection
-- route: the vendored @hello-main.jstg.json@ document is NOT
-- Hello-shaped (eleven bindings, not the exact five), so it takes the
-- generic join. Every code binding is a closed direct tail
-- application, so each must lower through the REF lane — including
-- @main1@, whose operands are the imported @stdout@ thunk value, the
-- owned @main2@ CAF value, the imported @True@ constructor value and
-- the erased @void#@. The producer must mint the imported-value static
-- rows (document-external order, after the local statics, the owned
-- CAF cell and the address rows), @main1@ must dispatch through the
-- imports window at the @hPutStr2@ position, and the assembly must
-- re-derive the same methods. Table positions are read off the
-- envelope and then pinned to their deterministic values, so the
-- control names the contract instead of hardcoding it blindly.
helloNativeDocControl :: IO ()
helloNativeDocControl = do
  text <- readFile "tests/e2e/fixtures-finished-method/hello-main.jstg.json"
  raw <- case parseJson text of
    Left why -> ioError (userError ("hello fixture is not JSON: " ++ why))
    Right jv -> pure jv
  doc <- case readAstDoc raw of
    Left why -> ioError (userError ("hello fixture is not JSTG: " ++ why))
    Right d -> pure d
  env <- case produceEnvelopeNative docHash srcHash raw doc of
    Left refusal -> ioError (userError ("hello native envelope refused: " ++ show refusal))
    Right e -> pure e
  let methods = envMethods env
      byBinderName name = [m | m <- methods, LM.identName (fmBinding m) == name]
  assert "hello native envelope lowers five tail methods" (length methods == 5)
  main1 <- case byBinderName "main1" of
    [m] -> pure m
    _ -> ioError (userError "hello native envelope has no unique main1 method")
  hPutStr2Pos <- case [n | (n, i) <- zip [0 :: Int ..] (envImports env), LM.identName i == "hPutStr2"] of
    [n] -> pure n
    _ -> ioError (userError "hello native envelope has no unique hPutStr2 import")
  assert "hPutStr2 rides callable imports position 1" (hPutStr2Pos == 1)
  assert "native Hello runtime imports exclude value cells"
    (map LM.identName (envImports env) == ["unpackCString#", "hPutStr2", "runMainIO1"])
  assert "main1 dispatches through the imports window at hPutStr2"
    (hasTableLoad "imports" hPutStr2Pos (fmCode main1))
  let slotOf ident = case [n | (n, i) <- zip [0 :: Int ..] (envStatics env), i == ident] of
        [n] -> Right n
        _ -> Left ("hello native envelope has no unique static: " ++ LM.prettyIdentity ident)
      stdoutIdent = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing
      trueIdent = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing
  stdoutSlot <- either (ioError . userError) pure (slotOf stdoutIdent)
  trueSlot <- either (ioError . userError) pure (slotOf trueIdent)
  assert "stdout rides statics slot 7" (stdoutSlot == 7)
  assert "True rides statics slot 8" (trueSlot == 8)
  assert "main1 banks the stdout slot" (hasTableLoad "statics" stdoutSlot (fmCode main1))
  assert "main1 banks the True slot" (hasTableLoad "statics" trueSlot (fmCode main1))
  entry <- case [m | m <- methods, LM.identModule (fmBinding m) == ":Main", LM.identName (fmBinding m) == "main"] of
    [m] -> pure m
    _ -> ioError (userError "hello native envelope has no unique :Main.main method")
  assert "recorded entry resolves to the :Main.main method" (fmBinding entry == envEntry env)
  assert "envelope entry is the root at its label"
    (fmName entry == "b" ++ show (envEntryLabel env))
  where
    -- One table-window load: @aload_0@, the named module array, the
    -- exact slot index, @aaload@, consecutively. The quadruple is
    -- specific enough that stray @ldc@ constants elsewhere in the
    -- method cannot satisfy it.
    hasTableLoad field idx code = any match (zip4 code (drop 1 code) (drop 2 code) (drop 3 code))
      where
        match (FLoadRef 0, FGetField _ f _, FLdcInt n, FArrayLoad) = f == field && n == idx
        match _ = False

-- | Routed-mirror mixed fixtures: one closed REF tail binding, one
-- address binding and one static binding over a document carrying the
-- REF closure and the address string item. The REF body is a closed
-- self tail call, so every reference resolves inside the request's
-- own pools; the address bytes are even-length hexadecimal ("5458",
-- the ASCII of the TX test string). Constructor identity and
-- definition back the static row.
refTailRoutedIdent, hexRoutedIdent, conRoutedIdent, staticRoutedIdent :: LM.Identity
refTailRoutedIdent = LM.Identity "binding" "u" "Main" "main" "v" Nothing Nothing
hexRoutedIdent = LM.Identity "binding" "u" "Main" "hexstr" "v" Nothing Nothing
conRoutedIdent = LM.Identity "constructor" "u" "Main" "MkTest" "v" Nothing Nothing
staticRoutedIdent = LM.Identity "binding" "u" "Main" "teststatic" "v" Nothing Nothing

refTailRoutedAst, hexRoutedAst, voidRoutedAst :: AstIdent
refTailRoutedAst = AstIdent BindingEntity (Just "u") (Just "Main") "v" "main" Nothing Nothing
hexRoutedAst = AstIdent BindingEntity (Just "u") (Just "Main") "v" "hexstr" Nothing Nothing
voidRoutedAst = AstIdent BindingEntity (Just "u") (Just "Main") "v" "void" Nothing Nothing

hexRoutedItem :: AstItem
hexRoutedItem = AstString (AstBinder hexRoutedAst [AstRep "addr"] (Just True)) "5458"

refTailRoutedClosure :: AstRhs
refTailRoutedClosure =
  AstClosure "reentrant" "dont-care" [] [AstBinder voidRoutedAst [] (Just False)]
    (AstApp refTailRoutedAst []) (Just [AstRep "lifted"]) Nothing

refTailRoutedGroup :: AstItem
refTailRoutedGroup =
  AstBindGroup False [AstBind (AstBinder refTailRoutedAst [AstRep "lifted"] (Just True)) refTailRoutedClosure]

mixedRoutedDoc :: AstDoc
mixedRoutedDoc =
  AstDoc "2.2-draft" "u" "Main" [] [refTailRoutedGroup, hexRoutedItem] [] [] []

mixedRoutedReq :: ModuleRequest
mixedRoutedReq = ModuleRequest
  { mrUnit = "u"
  , mrModule = "Main"
  , mrDocHash = docHash
  , mrSrcHash = srcHash
  , mrBlockEntries = [refTailRoutedIdent]
  , mrProgramEntry = Just (ProgramEntry refTailRoutedIdent "Main")
  , mrImports = []
  , mrStatics =
      [ LM.StaticEntry hexRoutedIdent "addr"
      , LM.StaticEntry staticRoutedIdent "static"
      ]
  , mrStaticDefs = [LM.StaticDef staticRoutedIdent conRoutedIdent []]
  , mrConstructors = [LM.Constructor conRoutedIdent 0 []]
  , mrLiterals = []
  , mrBindings =
      [ ModuleBinding refTailRoutedIdent LM.KindFunction (Just 5) (Just 1) (Just ["word"])
          Nothing Nothing Nothing [refTailRoutedIdent] Nothing (Just refTailRoutedInfo)
      , ModuleBinding hexRoutedIdent LM.KindAddr Nothing Nothing Nothing
          Nothing (Just "5458") Nothing [] Nothing Nothing
      , ModuleBinding staticRoutedIdent LM.KindStatic Nothing Nothing Nothing
          Nothing Nothing Nothing [] Nothing Nothing
      ]
  , mrInventory = [refTailRoutedIdent, hexRoutedIdent, staticRoutedIdent]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = [refTailRoutedAlt]
  }
  where
    refTailRoutedInfo = BodyInfo "mixed-routed-test" ["word"] [] Nothing
    refTailRoutedAlt = RefBodyAlt refTailRoutedIdent 5 Function 1 5 [refTailRoutedIdent] [] ["word"] []

-- | Routed-mirror mixed positive: a REF tail binding plus address and
-- static bindings validate through the routed mirror. Static and
-- address rows carry no body, label or placement by construction, so
-- the placed-entry guard must not fire for them; the REF binding pins
-- its recorded label against the actual placement.
helloRoutedControls :: IO ()
helloRoutedControls = do
  placed <- requireRight "mixed request selection"
    (collectEntryMethods mixedRoutedDoc mixedRoutedReq)
  geo <- requireRight "mixed request geometry" (collectionGeometry mixedRoutedReq)
  requireRight "routed mirror accepts mixed REF+static bindings"
    (validateRoutedRequest mixedRoutedDoc geo placed mixedRoutedReq)
  -- A displaced alternative label keeps every other agreement green
  -- but names no placed method: the mirror must refuse at the placed
  -- guard with the disagreement named, proving the guard is live for
  -- executables rather than a vacuous pass. The tampered placement
  -- stands in for a stale or hand-built layout reaching the join; in
  -- production the placement always derives from the same request.
  let displaced =
        [ if i == refTailRoutedIdent then (i, 7, x, y) else (i, l, x, y)
        | (i, l, x, y) <- placed
        ]
  case validateRoutedRequest mixedRoutedDoc geo displaced mixedRoutedReq of
    Left msg -> assert "displaced alt label refuses at the placed guard"
      ("disagrees with the placed method" `isInfixOf` msg)
    Right _ -> ioError (userError "displaced alt label unexpectedly validated")
