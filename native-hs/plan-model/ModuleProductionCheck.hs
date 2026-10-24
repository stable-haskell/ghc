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
-- refuses a mutated formal or a swapped entry descriptor).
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
  , AstDoc (AstDoc)
  , AstExpr (AstApp, AstCase, AstLit)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstLiteral (NumberLiteral)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  )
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
  , nativeUniqueAdmitted
  , parseCollectionGeometry
  , resumeIndexFor
  )
import ModuleEnvelope
  ( EnvelopeRefusal (..)
  , checkPairResumeInfo
  , pairResumeMethodInfo
  , produceEnvelope
  )
import ModuleRequest
  ( ModuleBinding (..)
  , ModuleRequest (..)
  , ProgramEntry (..)
  )
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , TargetBinding (..)
  , WorkerIdent (..)
  , exactReserved
  , planGate
  , planGateV111
  , planGateV15
  )

main :: IO ()
main = do
  helloProfileAdmission
  genericPairAssembly
  refusalRows
  roleValidationRows
  pairResumeFormalControls
  putStrLn "ModuleProductionCheck: production-path checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft _ = False

requireRight :: String -> Either String a -> IO a
requireRight label (Right value) = pure value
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
  :: [(LM.Identity, Integer, Plan, [MethodInfo])]
  -> IO (LM.Identity, Integer, Plan, [MethodInfo])
mainPlacedOf placed =
  case [entry | entry@(ident, _, _, _) <- placed, ident == mainIdent] of
    [found] -> pure found
    _ -> ioError (userError "pair selection places the entry exactly once")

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
  spec <- requireRight "pair continuation"
    (matchContinuation prodDoc geo placed mainPlaced)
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
  spec <- requireRight "role continuation"
    (matchContinuation prodDoc geo placed mainPlaced)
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
