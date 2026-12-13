-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native finished-module envelope producer: the Haskell-owned
-- whole-module record the Java side consumes WITHOUT Java STG
-- lowering, for the validated fresh @Main.jstg.json@ Hello shape and
-- for generic documents the collection seam admits.
--
-- Admission reuses the reviewed machinery, never reimplements it:
-- the caller parses the document to 'AstDoc', and 'produceEnvelope'
-- first admits the bound document inventory document-driven through
-- the generic collection seam ('nativeUniqueAdmitted': every
-- top-level item admitted exactly once over complete full
-- identities, never from a caller list), then selects the join route
-- from the document's ACTUAL declared operators (the admitted
-- callable-import triple plus the five admitted tail targets, in the
-- PlanRoute discipline of selecting by real document content, never
-- by flag or fallback). Hello-shaped documents take the exact join
-- ('lowerHelloTailCalls' plus 'assembleModule', which resolves the
-- tables internally through 'resolveTailTables' and re-lowers the
-- bound document at its binding gate) with byte-identical bytes;
-- anything else selects the generic collection route below, which
-- joins through the real terminal: the 'ModuleProduce' request
-- construction over per-binding emitter plans classified document-
-- driven through the collection seam, entry and resume methods
-- lowered through the existing scaffold paths, and the existing
-- 'assembleCollection' join, followed by the checked mechanical
-- envelope consumer. The envelope invents no block plans and
-- re-lowers nothing in Java: this binding is Haskell-side only, and
-- any collection refusal yields no envelope. Anything else — a wrong
-- inventory, a foreign owner, a table disagreement — refuses with
-- 'Left' and yields no envelope, so no refused row can ever be
-- emitted: any admission refusal aborts the whole envelope.
--
-- Extraction afterwards reads only admitted facts. Methods plus the
-- imports, statics and data tables come from the assembly; manifest
-- binding rows cover all eleven document bindings (code rows take
-- kind, label, arity and representation lists from the binder and
-- closure records, with CAF rows carrying no @result_reps@;
-- string items are address rows with the 'AstString' bytes;
-- constructor right-hand sides are static rows); references follow
-- the document's own reference info under the 'ModuleProduce'
-- cross-reference rules (global bindings and constructors resolve
-- through the address, constructor, binding and import pools with
-- imports refused, exactly as 'staticArgOf' classifies them; closure
-- references are the callee plus the variable spine minus the
-- formals and minus the erased @void#@ value, exactly as
-- 'closureCaptures' collects them); constructor descriptors project
-- 'astConstructors' (tag plus field representations, unboxed layouts
-- refused, every constructor's tycon declared with a matching tag);
-- static definitions carry the constructor-argument shapes
-- 'staticArgOf' admits. Manifest statics-plan rows carry the
-- @Codegen.staticVal@ kinds (@addr@ for address bytes, @caf@ for the
-- own THUNK cell, @constructor@ for a constructor-entity value,
-- @binding@ for every other value), never the lifecycle flag. Those
-- 'ModuleProduce' rule. The request itself is built by reusing the
-- existing 'produceModule' construction (no second pipeline): the
-- envelope classifies one emitter plan per code binding through the
-- collection seam and supplies those plans as the backend block
-- plans, so every request value is produced, never invented.
--
-- Document and source digests are REAL byte hashes of the input
-- files. 'hashFileBytes' hashes a path through the external
-- @sha256sum@ program (the same digest program the native lanes
-- bind through their tool records; no Haskell digest helper and no
-- new crypto is introduced here), while 'hashInputText' hashes
-- snapshot bytes already read by piping them to the same program
-- over stdin with no second path open. The pure producer itself
-- only binds carried hashes, exactly like every other lane; both
-- CLIs hash the exact bytes they parse, so a self-reported hash
-- can never substitute for the file bytes.
module ModuleEnvelope
  ( envelopeSchema
  , envelopeProfile
  , envelopeCoverage
  , maxInputBytes
  , Envelope (..)
  , EnvelopeRefusal (..)
  , LibraryEnvelope (..)
  , produceEnvelope
  , produceEnvelopeNative
  , produceHelperEnvelope
  , pairResumeMethodInfo
  , checkPairResumeInfo
  , refusalMessage
  , encodeEnvelope
  , encodeLibraryEnvelope
  , encodeMainGroupInfo
  , hashFileBytes
  , hashInputArgs
  , hashInputArgsObserved
  , hashInputText
  , hashCleanupMicros
  , hashTotalMicros
  , readBoundedFile
  , CloseEvidence (..)
  , classifyCloseOutcome
  , classifyAbandonedWriteClose
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, catch, evaluate, mask, onException, try)
import GHC.IO.Exception (IOErrorType (ResourceVanished), ioe_type)
import Control.Monad (unless, when)
import Data.Char (ord)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, partition, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import ModuleBody (BodyRole (..))
import FinishedMethod
  ( FinishedMethod (..)
  , InfoKind (..)
  , MethodInfo (..)
  , encodeFinishedMethodValue
  , SpineMethodScope
  , encodeSpineMethodScope
  , fmBinding
  )
import Jstg.Ast
  ( AstArg (..)
  , AstBinder (..)
  , AstBind (..)
  , AstConstructor (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstExternal (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (..)
  , AstRep (..)
  , AstRhs (..)
  , AstTycon (..)
  , ConstructorLayout (..)
  , Entity (..)
  )
import Jstg.Json (JVal)
import Jstg.SrcLocRewrite (rewriteSrcLocFileArgs)
import IntNonTailCallFrame (idArity, idRefs, idSavedRefs, idSavedWords, idWords, resumeInfoDescriptor)
import FinishedBodyAdapter (adaptPureBody)
import ModuleCollection
  ( AdmittedBinding
  , BankGeometry (..)
  , CollectionGeometry (..)
  , CollectionMethod
  , ContinueSpec (..)
  , abIdentity
  , binaryOwner
  , cgMethods
  , classifySelectionVerdict
  , cmBinding
  , cmGeometry
  , cmKind
  , cmLabel
  , collectEntryMethods
  , collectionGeometry
  , collectionPlacements
  , isFrameOp
  , matchPairContinuation
  , nativeBankGeometry
  , nativeUniqueAdmitted
  , relocatePairPlans
  )
import Data.Maybe (isNothing)
import ModuleProduce (BlockPlans, ProducedModule (..), bindingPlacement, produceModule, staticCharLiteral)
import ModuleRefCaseLower (caseGlobalRefs, caseShape, caseSpineScopes, lowerRefCaseMethods, requestSpineScopes, unboxedCaseConstructor)
import ModuleSchedSeq (schedSeqShape)
import ModuleBoxedWordCall (boxedWordCallShape, lowerBoxedWordCallMethods)
import StaticImportSource (sourceStaticReference)
import StaticFpPayload (staticFpPayloadFor)
import ModuleApplyTailLower (staticWordLiteral)
import ModuleRefTailJoin (RefJoinRefusal (..), mainAttempt, mainJoinContext, refAdaptEntry, refBodyShape, refForwardTailAttempt, refTailAttempt)
import ModuleRefTailLower (RefInfoDecl (..), refForwardShape)
import ModuleRaiseTail (lowerRaiseTailMethod, raiseTailShape)
import ModuleTerminalForward (lowerTerminalForwardMethod, terminalForwardShape)
import ModuleStmSeq (lowerStmRaiseCafMethod, lowerStmRetryMethod, lowerStmWriteTailMethod, lowerStmWriteValueMethod, stmRaiseCafShape, stmRetryShape, stmWriteSeqShape, stmWriteValueShape)
import ModuleStmEntrySeqWorker (checkStmEntrySeqWorkerJoin, entrySeqWorkerShape, lowerStmEntrySeqWorkerMethod)
import ModuleStmEntrySeq (checkStmEntrySeqJoin, entrySeqShape, lowerStmEntrySeqMethods)
import ModuleStmEntrySeqBypass (bypassBranchShape, bypassShape, checkStmEntrySeqBypassBranchJoin, checkStmEntrySeqBypassJoin, lowerBypassBranchMethods, lowerStmEntrySeqBypassMethods)
import ModuleStmEntrySeqForward (checkStmEntrySeqForwardJoin, forwardShape, lowerStmEntrySeqForwardMethods)
import ModuleStmEntrySeqHandler (checkStmEntrySeqHandlerJoin, handlerShape, lowerStmEntrySeqHandlerMethods)
import ModuleStmEntrySeqRebox (checkStmEntrySeqReboxJoin, lowerStmEntrySeqReboxMethods, reboxShape)
import ModuleStmEntrySeqLiteral (checkStmEntrySeqLiteralJoin, literalShape, lowerStmEntrySeqLiteralMethods)
import ModuleStmMainLower (checkStmMainJoinWith, mainBindingItem, mainMain1Shape, mainRunContinuationShape, mainRunForwardShape, mainWMainShape, mainWRunImportShape)
import ModuleStmMainTables (mkMainTables)
import ModuleParkedInputLower
  ( lowerParkedInputMethods
  , parkedInputShape
  , parkedPrivateFunctionRows
  , parkedSpineScopes
  )
import ModuleStmApp (catchRetryAppShape, catchStmAppShape)
import ModuleStmAppLower (catchStmDirectDiagnosis, lowerCatchRetryAppMethod, lowerCatchStmDirectMethod, lowerCatchStmSatMethod, stmSatPrivateMethodInfos)
import ModuleStmSatActionLower (lowerCatchStmSatActionMethod)
import ModuleStmSatDirectApp (directAppShape, lowerCatchStmSatDirectAppMethod)
import ModuleStmSatNest (checkStmSatNestJoin, lowerCatchStmSatNestMethod, satNestShape, stmSatNestPrivateMethodInfos)
import ModuleStmNestedPrivateChild (checkNestedPrivateChildJoin, lowerNestedPrivateChildMethod)
import ModuleStmNestedPrivateHandler (checkNestedPrivateHandlerJoin, lowerNestedPrivateHandlerMethods)
import ModuleListConstructorLetLower (listConstructorLetShape)
import ModuleLazyListTakePlan (lazyListTakeSourceShape)
import ModuleLazyListTakeMethods (lowerLazyListTakeMethods)
import ModuleLexicalThunkMethods (lowerLexicalThunkMethods)
import ModuleAlgebraicCaseMethods (lowerAlgebraicEntryMethods)
import ModuleAlgebraicInfo
import ModuleAlgebraicSource
import ModuleConstructorWorkerPlan (constructorWorkerShape)
import ModuleLexicalCarrierContext (lexicalSourceShape, validateRequestFinishedMethodsWithScopes)
import ModuleLexicalInfo (LexicalInfo, encodeLexicalInfo)
import ModuleLocalFunctionInfo (LocalFunctionInfo (..), encodeLocalFunctionInfo)
import ModuleBodyLiteralPool (BodyLiteral, deriveBodyLiterals, encodeBodyLiteral)
import ModuleCandidateRequest (lifecycleWorkerShape, lowerLifecycleEntryMethods)
import ModuleListConstructorLetMethods (lowerListConstructorLetMethods)
import ModulePrivateInfo (PrivateInfo (..), closedLetShape)
import ModuleLocalThunkMethods (lowerClosedLetMethods)
import ModuleRequest (bodyAltAlgebraicInfos, bodyAltLexicalInfos, bodyAltLocalFunctionInfos, bodyAltPrivateInfos, encodePrivateInfo, ModuleBinding (..), ModuleRequest (..), ProgramEntry (..), RefBodyAlt (..))
import ModuleScaffold
  ( CollectionAssembly (..)
  , ModuleAssembly
  , asmFacts
  , asmImports
  , asmOwner
  , asmStatics
  , assembleCollection
  , assembleModule
  , continueOrRefuse
  , expectedBindings
  , expectedImports
  , expectedStatics
  , joinCafRegistrations
  , joinCafRegistrationsWithLocalFunctions
  , lowerContinue
  , mainCapturedPairs
  , mainGroupDecls
  , isMainAssemblyShape
  , sfDataOrder
  , voidIdentity
  )
import ModuleTailLower (helloCallableIdentities, lowerHelloTailCalls)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel (MethodRef (..), PJson (..), Plan, TargetBinding (..), pCode, pDocHash, pMethod, pSrcHash, planDescriptor, renderJson)
import PlanRoute (LaneVerdict (..), classifyFrameWorker)
import System.Exit (ExitCode (..))
import System.IO
  ( BufferMode (BlockBuffering)
  , Handle
  , IOMode (..)
  , hClose
  , hFlush
  , hGetContents
  , hPutStr
  , hSetBuffering
  , hSetEncoding
  , hSetNewlineMode
  , noNewlineTranslation
  , openFile
  , utf8
  )
import System.Posix.Signals (Signal, sigKILL, sigTERM, signalProcess)
import System.Process
  ( ProcessHandle
  , StdStream (CreatePipe)
  , createProcess
  , getPid
  , getProcessExitCode
  , proc
  , readProcess
  , std_in
  , std_out
  , waitForProcess
  )
import System.Timeout (timeout)

-- | Required envelope schema version. Version 1 is the first
-- finished-module envelope the Java side consumes.
envelopeSchema :: Integer
envelopeSchema = 1

-- | Direct @catchSTM#@ application predicate for the envelope guards:
-- the shape diagnosis admits, nothing else.
isDirectCatchStm :: AstDoc -> LM.Identity -> Bool
isDirectCatchStm doc ident =
  either (const False) (const True) (catchStmDirectDiagnosis doc ident)

-- | Required wire profile tag, distinct from the method profile and
-- the module request profile.
envelopeProfile :: String
envelopeProfile = "finished-module-v1"

-- | Required coverage marker. Only whole-module envelopes exist:
-- the inventory must agree and no refused row is ever emitted.
envelopeCoverage :: String
envelopeCoverage = "full"

-- | Input byte cap per file (1MiB): the AST preflight bound the
-- document already respects, applied here to both inputs before any
-- parse or hash work.
maxInputBytes :: Integer
maxInputBytes = 1048576

-- Note [Envelope resource limits]
-- The JSTG decoder envelopes bound the intake ('Jstg.Ast' caps the
-- decoded nodes, characters, depth and width, with the boot-archive
-- envelope admitting all 207 pinned GHC-9.14 modules). The producer
-- layer below needs the same discipline: 'admissionGate' admits the
-- document inventory, 'collectEntryMethods'/'collectionPlacements'
-- derive one placed row per binding, and each placed binding lowers
-- to entry plus resume methods with one provenance row, so a hostile
-- document (a deep DAG re-expanded per row, a 20k-binding module)
-- would otherwise turn the per-row scans below into quadratic time
-- and retain whole-module method lists across the join. The caps
-- below refuse such documents fail-closed ('UnsupportedShape': well
-- formed but outside the producer scope) while admitting every real
-- module with wide headroom: the largest in-repo fixture carries
-- 725 bindings, so the admission caps sit at 22x that scale and the
-- method cap covers entry plus resume rows per placement twice over.
envMaxAdmittedBindings :: Int
envMaxAdmittedBindings = 16384

envMaxPlacedRows :: Int
envMaxPlacedRows = 16384

envMaxLoweredMethods :: Int
envMaxLoweredMethods = 65536

envMaxProvenanceRows :: Int
envMaxProvenanceRows = 16384

-- | Fail-closed admission count: documents past the cap refuse with
-- the violated table and both counts named, instead of building
-- retention chains across the join. See Note [Envelope resource
-- limits].
checkEnvelopeCount :: String -> Int -> Int -> Either EnvelopeRefusal ()
checkEnvelopeCount what got cap =
  maybe (Right ()) (Left . UnsupportedShape) (envelopeCountRefusal what got cap)

-- | The same bound for the 'Either String' join paths below, which
-- keep their exact refusal shape.
checkEnvelopeCountString :: String -> Int -> Int -> Either String ()
checkEnvelopeCountString what got cap =
  maybe (Right ()) Left (envelopeCountRefusal what got cap)

envelopeCountRefusal :: String -> Int -> Int -> Maybe String
envelopeCountRefusal what got cap
  | got <= cap = Nothing
  | otherwise = Just ("envelope refuses oversized " ++ what
      ++ ": got " ++ show got ++ ", cap " ++ show cap)

-- | Order-preserving duplicate removal over the canonical
-- full-identity key (the same key 'LinkMetadata.checkDuplicates'
-- uses as its duplicate criterion): the exact output of
-- 'Data.List.nub' (first occurrences in order) in @O(n log n)@
-- instead of @O(n^2)@.
nubIdentities :: [LM.Identity] -> [LM.Identity]
nubIdentities = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member k seen = go seen xs
      | otherwise = x : go (Set.insert k seen) xs
      where
        k = LM.identityKey x

-- | Duplicate check over a projected key in @O(n log n)@: 'True'
-- exactly when 'Data.List.nub' would keep every element.
hasNoDupsOn :: Ord b => (a -> b) -> [a] -> Bool
hasNoDupsOn key xs = Set.size (Set.fromList (map key xs)) == length xs

-- Note [B3 Envelope Set Pools]
-- Reference-pool assembly used to re-scan constructor and runtime
-- pools with per-row 'nub' and per-row linear 'elem' probes:
-- @O(N^2)@ over static rows and binding references. 'nubIdentities'
-- (above) already dedups in @O(N log N)@ with first-occurrence
-- order, and 'collectionBindings' hoists the constructor key pool
-- into one 'Set', so every probe below is @O(log N)@
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

-- | One admitted envelope: the carried byte digests, the five
-- finished tail methods in @b0@..@b4@ order, the three imports, the
-- four statics and the six data bindings in table order, the
-- whole-program entry with its declaring module and method label,
-- and the manifest tables.
--
-- Main-assembly documents additionally carry @captured_thunk_infos@:
-- the source-proven OWN capture-THUNK @(owner, Info index)@ pairs the
-- native carrier validated ('mainCapturedPairs' over the authoritative
-- placement), so the mechanical Java consumer can tell owned captured
-- bodies apart from public entry methods. The key is omitted when
-- empty (schema stays @envelope_schema:1@, no nulls); absent means the
-- old entry rules apply.
--
-- Main-assembly documents also carry @main_group_infos@: one record
-- per Main-placed binding with the full ordered coordinator decl
-- labels from 'mainGroupDecls' (entry first, every extra decl in
-- dispatch order). STM helper bindings additionally carry @sat_labels@:
-- the source-proven private sat-action FUNCTION indices. The
-- mechanical Java consumer routes exactly these listed multi-method
-- groups ahead of its generic REF-case profile and validates method
-- order, entry kind, resume edges and capture membership against the
-- listed order. Both keys are omitted when empty; absent keeps the
-- generic profiles unchanged.
data Envelope = Envelope
  { envUnit :: String
  , envModule :: String
  , envOwner :: String
  , envDocHash :: String
  , envSrcHash :: String
  , envPrivateInfos :: [PrivateInfo]
  , envLexicalInfos :: [LexicalInfo]
  , envLocalFunctionInfos :: [LocalFunctionInfo]
  , envAlgebraicInfos :: [AlgebraicInfo]
  , envBodyLiterals :: [BodyLiteral]
  , envMethods :: [FinishedMethod]
  , envImports :: [LM.Identity]
  , envStatics :: [LM.Identity]
  , envDataBindings :: [LM.Identity]
  , envEntry :: LM.Identity
  , envEntryModule :: String
  , envEntryLabel :: Integer
  , envBindings :: [LM.Binding]
  , envImportRows :: [LM.Import]
  , envStaticRows :: [LM.StaticEntry]
  , envCtors :: [LM.Constructor]
  , envStaticDefs :: [LM.StaticDef]
  , envSpineScopes :: [SpineMethodScope]
  , envCapturedThunks :: [(LM.Identity, Integer)]
  , envMainGroups :: [(LM.Identity, [Integer], [Integer])]
  } deriving (Eq, Show)

-- | One admitted library envelope: the same carriers as 'Envelope'
-- but with no whole-program entry. The wire omits the @entry@ and
-- @entry_label@ keys (schema stays @envelope_schema:1@, no nulls), so
-- a helper can never carry a forged entry.
data LibraryEnvelope = LibraryEnvelope
  { libUnit :: String
  , libModule :: String
  , libOwner :: String
  , libDocHash :: String
  , libSrcHash :: String
  , libPrivateInfos :: [PrivateInfo]
  , libLexicalInfos :: [LexicalInfo]
  , libLocalFunctionInfos :: [LocalFunctionInfo]
  , libAlgebraicInfos :: [AlgebraicInfo]
  , libBodyLiterals :: [BodyLiteral]
  , libMethods :: [FinishedMethod]
  , libImports :: [LM.Identity]
  , libStatics :: [LM.Identity]
  , libDataBindings :: [LM.Identity]
  , libBindings :: [LM.Binding]
  , libImportRows :: [LM.Import]
  , libStaticRows :: [LM.StaticEntry]
  , libCtors :: [LM.Constructor]
  , libStaticDefs :: [LM.StaticDef]
  , libSpineScopes :: [SpineMethodScope]
  , libCapturedThunks :: [(LM.Identity, Integer)]
  , libMainGroups :: [(LM.Identity, [Integer], [Integer])]
  } deriving (Eq, Show)

-- | How the producer refused a document. An unsupported shape is
-- well-formed but outside the envelope scope (wrong inventory, a
-- foreign owner or table, a dead-end marker, a missing declaration,
-- an entry mismatch); drivers report it as a decline. An invalid
-- document contradicts itself (a malformed digest carrier, a
-- tycon/constructor table disagreement, an assembly-integrity
-- failure); drivers report it as an input failure. Both yield no
-- envelope.
data EnvelopeRefusal
  = UnsupportedShape String
  | InvalidDocument String
  deriving (Eq, Show)

-- | The refusal diagnostic. The wire carries no refusal: only
-- diagnostics render this.
refusalMessage :: EnvelopeRefusal -> String
refusalMessage (UnsupportedShape why) = why
refusalMessage (InvalidDocument why) = why

-- | The multiple-entry diagnostic shared by the helper entry gate and
-- the entryless consumer backstop: a helper carrying a recorded
-- program entry is well-formed but outside the helper scope.
multipleEntryMessage :: LM.Identity -> String
multipleEntryMessage ident =
  "envelope helper carries a program entry: multiple-entry helpers are outside the producer scope: "
    ++ LM.prettyIdentity ident

-- | Wrap a scope refusal: the document parses but the envelope
-- cannot name it.
unsupported :: Either String a -> Either EnvelopeRefusal a
unsupported = either (Left . UnsupportedShape) Right

-- | Wrap an integrity contradiction: the document disagrees with
-- itself or with its carriers.
invalid :: Either String a -> Either EnvelopeRefusal a
invalid = either (Left . InvalidDocument) Right

-- | Produce the envelope for one validated Hello document. Hashes
-- are carried, never computed: the CLI hashes the exact input bytes
-- and binds them here. Admission runs first and document-driven:
-- 'admissionGate' admits the bound top-level inventory through the
-- generic collection seam, then 'selectEnvelopeRoute' selects the
-- join from the document's actual declared operators. Hello-shaped
-- documents take 'helloEnvelope' (the exact join, byte-identical);
-- anything else selects the generic collection route, which refuses
-- here, so any collection refusal yields no envelope. Every
-- extraction below reads the admitted document and assembly; any
-- disagreement refuses the envelope with its kind, so drivers can
-- tell a scope decline from a self-contradictory document.
produceEnvelope :: String -> String -> AstDoc -> Either EnvelopeRefusal Envelope
produceEnvelope docHash srcHash rawDoc = do
  -- Normalize SrcLoc file positions before admission: the general
  -- producer treats store paths exactly like the pinned Hello join
  -- ('helloPackagedEnvelope'), so either native path emits the same
  -- relative 'libraries/...' bytes.
  let doc = rewriteSrcLocFileArgs rawDoc
  invalid (checkLowerHex "doc_sha256" docHash)
  invalid (checkLowerHex "source_sha256" srcHash)
  admitted <- admissionGate doc
  case selectEnvelopeRoute admitted doc of
    HelloRoute -> helloEnvelope docHash srcHash doc
    CollectionRoute reason -> Left (UnsupportedShape reason)

-- | Document-driven collection admission for one bound document:
-- every top-level item admitted exactly once over complete full
-- identities through the generic collection seam
-- ('nativeUniqueAdmitted'), never from a caller list. A duplicated
-- full identity contradicts the document itself (an invalid
-- document); any other inventory gap is well-formed but outside the
-- envelope scope (an unsupported shape). Both yield no envelope.
admissionGate :: AstDoc -> Either EnvelopeRefusal [AdmittedBinding]
admissionGate doc = case nativeUniqueAdmitted doc of
  Right admitted -> do
    -- See Note [Envelope resource limits].
    checkEnvelopeCount "admitted bindings" (length admitted) envMaxAdmittedBindings
    Right admitted
  Left why
    | "unique" `isInfixOf` why || "more than once" `isInfixOf` why ->
        Left (InvalidDocument ("envelope admission refuses the top-level inventory: " ++ why))
    | otherwise ->
        Left (UnsupportedShape ("envelope admission is outside the producer scope: " ++ why))

-- | One envelope join route, selected from the admitted document's
-- actual content, never by flag or fallback.
data EnvelopeRoute
  = HelloRoute
  | CollectionRoute String
  deriving (Eq, Show)

-- | Select the join from the document's ACTUAL declared operators:
-- the admitted callable-import triple in document order (the
-- operators the module really calls) plus all five admitted tail
-- targets. The probe leans toward the exact path on purpose: any
-- document the exact join ever admitted carries this triple, so a
-- probe success can only route Hello-shaped documents at the exact
-- join (which keeps its own gates and refusals), while a probe
-- failure names the generic collection route, which is outside the
-- envelope scope here. The lane-level PlanRoute projectors select
-- per-worker plans upstream through 'ModuleProduce' block plans;
-- the envelope invents no plans, so the generic route declines.
selectEnvelopeRoute :: [AdmittedBinding] -> AstDoc -> EnvelopeRoute
selectEnvelopeRoute admitted doc =
  case helloCallableIdentities doc of
    Left _ -> CollectionRoute "envelope collection route is outside the producer scope: callable imports are not the admitted triple"
    Right _
      | all (`elem` map abIdentity admitted) expectedBindings -> HelloRoute
      | otherwise -> CollectionRoute "envelope collection route is outside the producer scope: the five tail targets are not all admitted document bindings"

-- | Produce the envelope through the native module route: the
-- document-driven Hello join for Hello-shaped documents
-- (byte-identical to 'produceEnvelope'), and the generic collection
-- join below for anything else. The raw document value travels
-- alongside the decoded document because route classification reads
-- both (the lane projectors select over the raw value while the
-- typed projectors read the decoded document). Every existing
-- caller keeps 'produceEnvelope'.
produceEnvelopeNative :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal Envelope
produceEnvelopeNative docHash srcHash raw rawDoc = do
  -- Normalize SrcLoc file positions before admission: the general
  -- producer treats store paths exactly like the pinned Hello join
  -- ('helloPackagedEnvelope'), so either native path emits the same
  -- relative 'libraries/...' bytes.
  let doc = rewriteSrcLocFileArgs rawDoc
  invalid (checkLowerHex "doc_sha256" docHash)
  invalid (checkLowerHex "source_sha256" srcHash)
  admitted <- admissionGate doc
  case selectEnvelopeRoute admitted doc of
    HelloRoute -> helloEnvelope docHash srcHash doc
    CollectionRoute _ -> collectionEnvelope docHash srcHash raw doc

-- | The generic collection join: the admitted bindings select one
-- canonical per-method query each (worker from the recorded
-- identity, authoritative module-global entry label from the request
-- backend placement, owner from the owning document's global owner,
-- word banks proved from the declared formals below); the collection
-- seam classifies every
-- selection verdict-preservingly ('classifySelectionVerdict'): a
-- genuine scope decline ('OutsideNativeIR') is probed on the real
-- v1.11 frame path ('PlanRoute.classifyFrameWorker' with the
-- selection-derived resolver), while an ambiguous admission
-- ('AmbiguousLanes') or a refusing admission ('LaneLowerRefused')
-- is an integrity failure that refuses at once and never falls
-- through into the frame path;
-- while a frame binding admitted by the projector takes the pair
-- bridge (authoritative placement, checked relocation, pair
-- assembly); the request contract is built by reusing the existing
-- 'ModuleProduce' construction over the supplied per-binding block
-- plans (entry plus relocated resume halves, no second pipeline);
-- every placed entry is document-driven ('collectEntryMethods'
-- re-pins worker, identity and label agreement); entry and resume
-- methods lower through the pair bridge (pair guard plus the existing
-- emission) or the existing scaffold paths ('continueOrRefuse' for
-- frame continuations, the pure adapter otherwise); and the existing
-- 'assembleCollection'
-- joins the terminal, followed by the checked mechanical envelope
-- consumer. No Java lowering is ever consulted: scope declines name
-- their kind and integrity failures name their contradiction, so
-- drivers can tell the two apart.
--
-- Note [W154 entry STM coverage]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The collection route must cover every shape the producer mints a
-- body alternative for: 'assemblePlanned' ('ModuleProduce') mints
-- plan-less alternatives for the fourteen STM families
-- ('stmWriteSeqShape', 'stmWriteValueShape', 'entrySeqWorkerShape',
-- 'stmRaiseCafShape', 'stmRetryShape', 'catchRetryAppShape',
-- 'isDirectCatchStm', 'satNestShape', 'catchStmAppShape',
-- 'entrySeqShape', 'bypassBranchShape', 'bypassShape', 'forwardShape',
-- 'literalShape'), and the router ('isRefBinding') sends them down
-- the REF lane, so the collection lowering chain ('lowerOne') must
-- carry the same fourteen arms the library lane
-- ('helperLowerOrdinary') already carries. A covered binding whose
-- lowering fails contradicts its claimed source shape and stays an
-- invalid document. A plan-less entry with no alternative, or whose
-- alternative no probe claims, is instead a valid document outside
-- the producer scope: the envelope declines it ('UnsupportedShape',
-- exit 1) rather than reporting it as a self-contradiction
-- ('InvalidDocument', exit 3). The assembly re-derivation
-- ('ModuleRefTailJoin.refAdaptEntry') keeps the contradiction verdict
-- for the same spellings: there the pair bridge already proved the
-- shape, so disagreement contradicts the assembly inputs.
-- Note [W163 STM spine preemption]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The generic case arm ('caseShape') is structural: it accepts any
-- reentrant case body, including the transact-then-observe STM
-- spines. The REF proof behind it ('ModuleRefCaseLower') declines
-- primop scrutinees outside its narrow inline families, so a family
-- whose outer scrutinee is such a primop ('entrySeqShape' over
-- @newTVar#@, 'bypassShape' over @atomically#@) must be guarded
-- ahead of the generic case arm in both collection lowers
-- ('lowerOne' on the entry route, 'helperLowerOne' on the helper
-- route). Otherwise the binding dies with "REF case scrutinee is not
-- an application" instead of reaching its source-proven whole-spine
-- lowering (seen on the @CatchStmEntry.$wentrySuccess@ family). The
-- preemption is safe by family: the REF lane admits no primop
-- scrutinee outside its inline families, so no binding the generic
-- case arm can lower ever takes a preempting arm.
collectionEnvelope :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal Envelope
collectionEnvelope docHash srcHash raw doc = do
  classified <- unsupported (classifyItems doc)
  let codeBindings = [binding | binding@(DocCode _ _ _ _ _) <- classified]
  placements <- mapM (unsupported . placementFor) codeBindings
  -- Classify closed REF/VOID tail alternatives BEFORE any scalar
  -- selection query: 'nativeSelection'/'nativeBanks' rejects VOID/REF
  -- formals first, so a method-local probe inside 'lowerOne' would be
  -- too late (selection already failed upstream). REF bindings skip
  -- selection, planning and block plans entirely; the producer emits
  -- their body alternative from the same probe, so the two agree by
  -- construction. Nullary CAFs still need the scalar/frame plan
  -- first: only probe-claimed bodies take this lane. The Main
  -- sequencing driver, the Main unit continuation and the parked
  -- input families skip selection the same way: they lower through
  -- their proof-carrying lanes below ('lowerOne'), never through a
  -- scalar plan.
  let isRefBinding (_, binding) = lifecycleWorkerShape doc (docIdent binding) || listConstructorLetShape doc (docIdent binding) || closedLetShape doc (docIdent binding) || lazyListTakeSourceShape doc (docIdent binding) || lexicalSourceShape doc (docIdent binding) || constructorWorkerShape doc (docIdent binding) || algebraicTreeMainShape doc (docIdent binding) || algebraicFunctionShape doc (docIdent binding) || boxedWordCallShape doc (docIdent binding) || raiseTailShape doc (docIdent binding) || terminalForwardShape doc (docIdent binding) || stmWriteSeqShape doc (docIdent binding) || stmWriteValueShape doc (docIdent binding) || entrySeqWorkerShape doc (docIdent binding) || stmRaiseCafShape doc (docIdent binding) || stmRetryShape doc (docIdent binding) || catchRetryAppShape doc (docIdent binding) || isDirectCatchStm doc (docIdent binding) || satNestShape doc (docIdent binding) || catchStmAppShape doc (docIdent binding) || bypassBranchShape doc (docIdent binding) || bypassShape doc (docIdent binding) || forwardShape doc (docIdent binding) || literalShape doc (docIdent binding) || handlerShape doc (docIdent binding) || reboxShape doc (docIdent binding) || entrySeqShape doc (docIdent binding) || mainWRunImportShape doc (docIdent binding) || mainRunForwardShape doc (docIdent binding) || mainRunContinuationShape doc (docIdent binding) || mainWMainShape doc (docIdent binding) || mainMain1Shape doc (docIdent binding) || parkedInputShape doc (docIdent binding) || caseShape doc (docIdent binding) || case refForwardShape doc (docIdent binding) of
        Just _ -> True
        Nothing -> case refBodyShape doc (docIdent binding) of
          Just _ -> True
          Nothing -> False
      (_, scalarPlaced) = partition isRefBinding (zip placements codeBindings)
      scalarSelections = [(entryGlobal, binding) | ((_, entryGlobal, _, _), binding) <- scalarPlaced]
  selections <- mapM (unsupported . uncurry (nativeSelection doc)) scalarSelections
  planned <- mapM (attemptOne selections placements) selections
  blockPlans <- unsupported (pairBlockPlans placements planned)
  req <- requestFromProduce docHash srcHash doc blockPlans
  placed <- invalid (collectEntryMethods doc req)
  geo <- unsupported (collectionGeometry req)
  let pairs = [(ident, e, r, entryHalf, resumeHalf) | (ident, e, entryHalf, Just (r, resumeHalf)) <- planned]
  methods <- concat <$> mapM (lowerOne geo placed pairs req) placed
  casm <- if null pairs
    then assemblyFromJoin doc geo req methods
    else case assemblePairCollection doc req pairs methods of
      Left why -> Left (assemblyRefusal why)
      Right joined -> Right joined
  captured <- invalid (mainCapturedPairs doc placed)
  groups <- invalid (envelopeGroupProvenance doc req placed)
  checkGroupProvenance methods groups
  buildCollectionEnvelope doc req casm captured groups
  where
    attemptOne selections placements (ident, label, want, method) =
      case classifySelectionVerdict doc raw docHash srcHash want method of
        Right plan -> Right (ident, label, plan, Nothing)
        Left OutsideNativeIR -> attemptPair selections placements (ident, label, want, method)
        Left AmbiguousLanes ->
          Left (InvalidDocument ("envelope selection is ambiguous across lanes: " ++ LM.prettyIdentity ident))
        Left LaneLowerRefused ->
          Left (InvalidDocument ("envelope selection lowering refused: " ++ LM.prettyIdentity ident))
        Left (UniqueAdmitted _) ->
          Left (InvalidDocument ("envelope selection admits against its own verdict: " ++ LM.prettyIdentity ident))
    -- Pair bridge for a genuine scope decline only: the real v1.11
    -- path runs with the selection-derived resolver, so an admitted
    -- projection is proved against the bound document, never guessed.
    -- The frozen projector returns its ORIGINAL symbolic pair (entry
    -- plus resume bodies sharing worker, method, hashes and admission)
    -- with both frozen descriptors; the bridge validates and retains
    -- that pair, then derives physical entry-plus-resume plans through
    -- an explicit checked relocation onto the ONE authoritative block
    -- placement ('bindingPlacement' from the request backend: the
    -- entry global plus its resume global): owner, hashes, worker,
    -- slots, code, admission, callee and descriptors are preserved
    -- exactly, and only the method refs name the allocated physical
    -- labels. The relocated halves ride the request as the entry block
    -- plan plus the resume block plan — each naming its distinct
    -- module-global label, so the existing lookup gate stays exact
    -- with no exemption and no weakened shape — while the transient
    -- combined plan (entry code plus resume code) proves the pair
    -- guard and emission at the pair assembly beside the unchanged
    -- generic0 path. The frozen resume descriptor stays RETURN_POINT
    -- arity1/incoming1W0R/saved1W0R excluding the return Info, and its
    -- factory operands carry 1 explicitly. One allocator owns the
    -- entry/resume labels and Info slots: no extra resume index is
    -- derived anywhere on this path, the frozen pair is never
    -- mutated, and generic arity0 controls stay separate.
    attemptPair selections placements (ident, label, want, method) = do
      (_, entryGlobal, blockGlobals, roles) <- case [p | p@(i, _, _, _) <- placements, i == ident] of
        [found] -> Right found
        _ -> Left (InvalidDocument ("envelope pair placement without exactly one authoritative placement: " ++ LM.prettyIdentity ident))
      unless (entryGlobal == label)
        (Left (InvalidDocument ("envelope pair selection disagrees with the authoritative placement: " ++ LM.prettyIdentity ident)))
      (bridgeEntry, bridgeResume) <- case (blockGlobals, roles) of
        ([e, r], [EntryBlock, ResumeBlock]) -> Right (e, r)
        _ -> Left (UnsupportedShape ("envelope pair bridge needs exactly one entry plus one resume block: " ++ LM.prettyIdentity ident))
      pair <- case classifyFrameWorker want method docHash srcHash (resolveFrameCallee doc selections) doc of
        Right admitted -> Right admitted
        Left why -> Left (UnsupportedShape ("envelope pair bridge is outside the producer scope: "
          ++ LM.prettyIdentity ident ++ ": " ++ why))
      (entryHalf, resumeHalf) <- case relocatePairPlans pair [(i, l) | (i, l, _, _) <- selections] (binaryOwner (astUnit doc) (astModule doc)) docHash srcHash bridgeEntry bridgeResume of
        Right halves -> Right halves
        Left why -> Left (InvalidDocument ("envelope pair bridge contradicts its admitted pair: " ++ why))
      Right (ident, bridgeEntry, entryHalf, Just (bridgeResume, resumeHalf))
    placementFor binding = do
      let ident = docIdent binding
      (entryGlobal, blockGlobals, roles) <- bindingPlacement doc ident
      Right (ident, entryGlobal, blockGlobals, roles)
    lowerOne geo placed pairs req entry@(ident, _, _, _) = case [b | b@(i, _, _, _, _) <- pairs, i == ident] of
      -- Pair bindings always carry their twin plans: selection
      -- admitted them through the scalar bridge, so a plan-less pair
      -- entry contradicts the selection and refuses here.
      [(_, _, r, entryHalf, resumeHalf)] -> case entry of
        (_, _, Nothing, _) -> Left (InvalidDocument ("collection pair binding without an embedded entry plan: " ++ LM.prettyIdentity ident))
        (ident_, entryLabel_, Just plan_, infos_) -> pairLower doc geo placed r entryHalf resumeHalf (ident_, entryLabel_, plan_, infos_)
      -- A plan-less placement rides its body alternative: the probe
      -- must claim it too, or the producer's alternative and the
      -- envelope's classification disagree about the shape and the
      -- join refuses instead of lowering either. An engaged scope
      -- decline stays a scope decline, while a join contradiction
      -- (derived context or placement the document contradicts)
      -- refuses as an invalid document.
      -- No pair twin: the entry rides its body alternative or its
      -- scalar plan. Multiple pair twins contradict the selection
      -- and refuse as an invalid document, never a first-match
      -- scalar fallback.
      [] -> case entry of
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, lifecycleWorkerShape doc ident ->
          either (Left . InvalidDocument) Right (lowerLifecycleEntryMethods doc (binaryOwner (mrUnit req) (mrModule req)) docHash srcHash alt)
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, listConstructorLetShape doc ident ->
          either (Left . InvalidDocument) Right (lowerListConstructorLetMethods doc req alt)
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, closedLetShape doc ident ->
          either (Left . InvalidDocument) Right (lowerClosedLetMethods doc req alt)
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, lazyListTakeSourceShape doc ident ->
          either (Left . InvalidDocument) Right (lowerLazyListTakeMethods doc req alt)
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, not (null (bodyAltLexicalInfos alt)) ->
          either (Left . InvalidDocument) Right (lowerLexicalThunkMethods doc req alt)
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, constructorWorkerShape doc ident || algebraicTreeMainShape doc ident || algebraicFunctionShape doc ident ->
          either (Left . InvalidDocument) Right (lowerAlgebraicEntryMethods doc req alt)
        -- The imported word-call CAF family is disjoint from the
        -- established case lane and routes before it; its resume claim
        -- is the existing word-result carrier, not a new version.
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, boxedWordCallShape doc ident ->
          either (Left . InvalidDocument) Right (lowerBoxedWordCallMethods doc req alt)
    -- The discard handler re-derives through the same
    -- whole-handler lowering as the library lane above, so lowering
    -- and assembly agree by construction.
    -- The discard handler preempts the generic case alternative
    -- below for the same reason as the library lane above: the
    -- generic case classifier accepts the handler unwrap shape
    -- structurally but cannot lower the worker delegate.
        (_, _, Nothing, _) | Just handlerAlt <- lookupAlt ident, handlerShape doc ident ->
          case lowerStmEntrySeqHandlerMethods doc req handlerAlt of
            Right handlerMethods -> Right handlerMethods
            Left why -> Left (InvalidDocument ("library STM discard handler contradicts its source shape: " ++ why))
        -- The solo-rebox wrapper re-derives through the same
        -- whole-wrapper lowering as the library lane above, so
        -- lowering and assembly agree by construction.
        (_, _, Nothing, _) | Just reboxAlt <- lookupAlt ident, reboxShape doc ident ->
          case lowerStmEntrySeqReboxMethods doc req reboxAlt of
            Right reboxMethods -> Right reboxMethods
            Left why -> Left (InvalidDocument ("library STM solo-rebox contradicts its source shape: " ++ why))
        -- The STM Main families lower through the coordinator-derived
        -- attempt with the validated source-bound constructor tables
        -- ('ModuleStmMainTables.mkMainTables' over 'mrConstructors'),
        -- exactly as on the library lane. The arm sits ahead of the
        -- generic case arm below: the generic case classifier accepts
        -- the Main continuation and driver case spines structurally
        -- but cannot lower them, while the Main classifier proves
        -- each engaged binding exactly. Handler and rebox keep
        -- priority above, as on the library lane.
        (_, _, Nothing, _)
          | mainWRunImportShape doc ident || mainRunForwardShape doc ident
              || mainRunContinuationShape doc ident || mainWMainShape doc ident
              || mainMain1Shape doc ident ->
          case mainAttempt doc (mrImports req) (mrStatics req) (mrConstructors req) placedTriples entryTriple docHash srcHash of
            Nothing -> Left (InvalidDocument ("collection STM Main entry does not engage: " ++ LM.prettyIdentity ident))
            Just res -> case res of
              Right mainMethods -> Right mainMethods
              Left (RefScopeDecline why) -> Left (UnsupportedShape why)
              Left (RefJoinContradiction why) -> Left (InvalidDocument why)
        -- The parked input families lower through their source-proven
        -- whole-program lowering against the verified RTS legs,
        -- selected by body proof ('parkedInputShape'), never by
        -- fixture spelling. The arm sits just before the generic
        -- case fallback, which spuriously admits some parked shapes
        -- it cannot lower; the shapes are disjoint from every other
        -- lane by construction.
        (_, _, Nothing, _) | Just parkedAlt <- lookupAlt ident, parkedInputShape doc ident ->
          case lowerParkedInputMethods doc req parkedAlt of
            Right parkedMethods -> Right parkedMethods
            Left why -> Left (InvalidDocument ("collection parked input contradicts its source shape: " ++ why))
        -- The transact-then-observe entry-seq spine lowers through its
        -- source-proven whole-spine lowering ahead of the generic case
        -- arm below: the generic case classifier accepts the spine
        -- structurally (a case body) but the REF lane declines its
        -- @newTVar#@ primop scrutinee, so without preemption the
        -- binding dies with "REF case scrutinee is not an application"
        -- instead of lowering (the @CatchStmEntry.$wentrySuccess@
        -- family). Family plus order keeps both sides: the REF lane
        -- admits no primop scrutinee outside its narrow inline
        -- families, so no REF-lowered binding can take this arm.
        -- See Note [W163 STM spine preemption].
        (_, _, Nothing, _) | Just seqAlt <- lookupAlt ident, entrySeqShape doc ident ->
          case lowerStmEntrySeqMethods doc req seqAlt of
            Right seqMethods -> Right seqMethods
            Left why -> Left (InvalidDocument ("collection STM entry-seq contradicts its source shape: " ++ why))
        -- The no-newTVar retry-bypass entry lowers through its
        -- source-proven whole-entry lowering ahead of the generic case
        -- arm for the same reason as the entry-seq spine above: its
        -- outer @atomically#@ primop scrutinee is outside the REF
        -- lane, so without preemption it dies with "REF case
        -- scrutinee is not an application" (the
        -- @CatchStmEntry.$wentryRetryBypass@ family). The arm keeps its
        -- library-lane lowering and join check unchanged.
        -- See Note [W163 STM spine preemption].
        (_, _, Nothing, _) | Just bypassAlt <- lookupAlt ident, bypassShape doc ident ->
          case lowerStmEntrySeqBypassMethods doc req bypassAlt of
            Right bypassMethods -> case checkStmEntrySeqBypassJoin doc req bypassAlt bypassMethods of
              Right () -> Right bypassMethods
              Left why -> Left (InvalidDocument ("collection STM retry-bypass entry contradicts its source shape: " ++ why))
            Left why -> Left (InvalidDocument ("collection STM retry-bypass entry contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just alt <- lookupAlt ident, caseShape doc ident ->
          either (Left . InvalidDocument . ((LM.prettyIdentity ident ++ ": ") ++)) Right (lowerRefCaseMethods doc req alt)
        -- The exact terminal raise# worker lowers through its
        -- already-checked source lowering.
        (_, _, Nothing, _) | Just raiseAlt <- lookupAlt ident, raiseTailShape doc ident ->
          case lowerRaiseTailMethod doc req raiseAlt of
            Right raiseMethod -> Right [raiseMethod]
            Left why -> Left (InvalidDocument ("collection raise tail contradicts its source shape: " ++ why))
        -- The owned terminal-forward worker dispatches to its
        -- source-proven raise callee through its already-checked lowering.
        (_, _, Nothing, _) | Just fwdAlt <- lookupAlt ident, terminalForwardShape doc ident ->
          case lowerTerminalForwardMethod doc req fwdAlt of
            Right fwdMethod -> Right [fwdMethod]
            Left why -> Left (InvalidDocument ("collection terminal forward contradicts its source shape: " ++ why))
        -- The STM families lower through the same source-proven
        -- lowerings as the library lane. See Note [W154 entry STM coverage].
        -- The collection route mints the same body alternatives for
        -- them, so it lowers them the same way instead of falling
        -- through to the scope-decline below.
        (_, _, Nothing, _) | Just seqAlt <- lookupAlt ident, stmWriteSeqShape doc ident ->
          case lowerStmWriteTailMethod doc req seqAlt of
            Right seqMethod -> Right [seqMethod]
            Left why -> Left (InvalidDocument ("collection STM write-seq contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just cafAlt <- lookupAlt ident, stmRaiseCafShape doc ident ->
          case lowerStmRaiseCafMethod doc req cafAlt of
            Right cafMethod -> Right [cafMethod]
            Left why -> Left (InvalidDocument ("collection STM raise-CAF contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just retAlt <- lookupAlt ident, stmRetryShape doc ident ->
          case lowerStmRetryMethod doc req retAlt of
            Right retMethod -> Right [retMethod]
            Left why -> Left (InvalidDocument ("collection STM retry contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just valAlt <- lookupAlt ident, stmWriteValueShape doc ident ->
          case lowerStmWriteValueMethod doc req valAlt of
            Right valMethod -> Right [valMethod]
            Left why -> Left (InvalidDocument ("collection STM write-value contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just workerAlt <- lookupAlt ident, entrySeqWorkerShape doc ident ->
          case lowerStmEntrySeqWorkerMethod doc req workerAlt of
            Right workerMethod -> Right [workerMethod]
            Left why -> Left (InvalidDocument ("collection STM entry-seq worker contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just appAlt <- lookupAlt ident, catchRetryAppShape doc ident ->
          case lowerCatchRetryAppMethod doc req appAlt of
            Right appMethod -> Right [appMethod]
            Left why -> Left (InvalidDocument ("collection STM catchRetry# contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just dirAlt <- lookupAlt ident, isDirectCatchStm doc ident ->
          case lowerCatchStmDirectMethod doc req dirAlt of
            Right dirMethod -> Right [dirMethod]
            Left why -> Left (InvalidDocument ("collection STM catchSTM# contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just satAlt <- lookupAlt ident, satNestShape doc ident ->
          case lowerCatchStmSatNestMethod doc req satAlt of
            Right nestMethod -> case checkStmSatNestJoin doc req satAlt nestMethod of
              Right () -> case lowerNestedPrivateChildMethod doc req satAlt of
                Right childMethod -> case checkNestedPrivateChildJoin doc req satAlt childMethod of
                  Right () -> case lowerNestedPrivateHandlerMethods doc req satAlt of
                    Right handlerMethods -> case checkNestedPrivateHandlerJoin doc req satAlt handlerMethods of
                      Right () -> Right (nestMethod : childMethod : handlerMethods)
                      Left why -> Left (InvalidDocument ("collection STM nested-sat handler join contradicts its source shape: " ++ why))
                    Left why -> Left (InvalidDocument ("collection STM nested-sat handler contradicts its source shape: " ++ why))
                  Left why -> Left (InvalidDocument ("collection STM nested-sat child join contradicts its source shape: " ++ why))
                Left why -> Left (InvalidDocument ("collection STM nested-sat child contradicts its source shape: " ++ why))
              Left why -> Left (InvalidDocument ("collection STM nested-sat contradicts its source shape: " ++ why))
            Left why -> Left (InvalidDocument ("collection STM nested-sat contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just satAlt <- lookupAlt ident, catchStmAppShape doc ident ->
          case (,) <$> lowerCatchStmSatMethod doc req satAlt <*> lowerSatTailMethod doc req satAlt of
            Right (entryMethod, actionMethod) -> Right [entryMethod, actionMethod]
            Left why -> Left (InvalidDocument ("collection STM catchSTM# sat contradicts its source shape: " ++ why))
        -- The transact-then-observe entry-seq spine lowers through its
        -- source-proven whole-spine lowering, as on the library lane.
        (_, _, Nothing, _) | Just branchAlt <- lookupAlt ident, bypassBranchShape doc ident ->
          case lowerBypassBranchMethods doc req branchAlt of
            Right branchMethods -> case checkStmEntrySeqBypassBranchJoin doc req branchAlt branchMethods of
              Right () -> Right branchMethods
              Left why -> Left (InvalidDocument ("collection STM retry-bypass branch contradicts its source shape: " ++ why))
            Left why -> Left (InvalidDocument ("collection STM retry-bypass branch contradicts its source shape: " ++ why))
        -- The int-forward wrapper lowers through its source-proven
        -- whole-wrapper lowering, as on the library lane.
        (_, _, Nothing, _) | Just forwardAlt <- lookupAlt ident, forwardShape doc ident ->
          case lowerStmEntrySeqForwardMethods doc req forwardAlt of
            Right forwardMethods -> case checkStmEntrySeqForwardJoin doc req forwardAlt forwardMethods of
              Right () -> Right forwardMethods
              Left why -> Left (InvalidDocument ("collection STM int-forward wrapper contradicts its source shape: " ++ why))
            Left why -> Left (InvalidDocument ("collection STM int-forward wrapper contradicts its source shape: " ++ why))
        -- The nullary literal worker lowers through its source-proven
        -- single-method lowering, as on the library lane.
        (_, _, Nothing, _) | Just literalAlt <- lookupAlt ident, literalShape doc ident ->
          case lowerStmEntrySeqLiteralMethods doc req literalAlt of
            Right literalMethods -> case checkStmEntrySeqLiteralJoin doc req literalAlt literalMethods of
              Right () -> Right literalMethods
              Left why -> Left (InvalidDocument ("collection STM literal worker contradicts its source shape: " ++ why))
            Left why -> Left (InvalidDocument ("collection STM literal worker contradicts its source shape: " ++ why))
        (_, _, Nothing, _) | Just _ <- lookupAlt ident, Just _ <- refForwardShape doc ident ->
          case refForwardTailAttempt doc (mrImports req) (mrStatics req) placedTriples entryTriple docHash srcHash of
            Just (Right fwdMethods) -> Right fwdMethods
            Just (Left (RefScopeDecline why)) -> Left (UnsupportedShape why)
            Just (Left (RefJoinContradiction why)) -> Left (InvalidDocument why)
            Nothing -> Left (InvalidDocument ("collection forwarding entry does not engage: " ++ LM.prettyIdentity ident))
        (_, _, Nothing, _) -> case (lookupAlt ident, refBodyShape doc ident) of
          (Just _, Just _) -> case refTailAttempt doc (mrImports req) (mrStatics req) placedTriples entryTriple docHash srcHash of
            Just (Right refMethods) -> Right refMethods
            Just (Left (RefScopeDecline why)) -> Left (UnsupportedShape why)
            Just (Left (RefJoinContradiction why)) -> Left (InvalidDocument why)
            Nothing -> Left (InvalidDocument ("collection REF entry does not engage: " ++ LM.prettyIdentity ident))
          -- A plan-less entry the producer gave no body alternative
          -- for, or whose alternative no lane probe claims, is a valid
          -- document outside the producer scope. See Note [W154 entry STM coverage].
          -- Never a self-contradiction: the envelope declines it
          -- instead of reporting exit 3.
          (Nothing, _) -> Left (UnsupportedShape ("collection plan-less entry is outside the producer scope: " ++ LM.prettyIdentity ident))
          (Just _, Nothing) -> Left (UnsupportedShape ("collection REF alternative is outside the producer scope: " ++ LM.prettyIdentity ident))
        (_, _, Just plan, _) -> case lowerPlaced doc geo placed (ident, entryLabel, plan, entryInfos) of
          Right scalarMethods -> Right scalarMethods
          Left genericWhy -> Left (UnsupportedShape genericWhy)
      _ -> Left (InvalidDocument ("collection pair binding without exactly one pair entry: " ++ LM.prettyIdentity ident))
      where
        (_, entryLabel, _, entryInfos) = entry
        entryTriple = (ident, entryLabel, entryInfos)
        placedTriples = [(i, l, infs) | (i, l, _, infs) <- placed]
        lookupAlt i = case [a | a <- mrBodyAlts req, rbaIdent a == i] of
          [a] -> Just a
          _ -> Nothing

-- | Produce the envelope for one helper document of a multi-producer
-- run: helpers force the collection route with no program entry. A
-- helper matching the exact join refuses as out-of-scope (the exact
-- triple is the entry triple, never a forged entry); a helper
-- carrying a recorded entry refuses as multiple-entry. Anything else
-- joins through the entryless collection pipeline below, and the
-- library envelope omits the entry keys. Only the designated entry
-- triple may take HelloRoute.
produceHelperEnvelope :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal LibraryEnvelope
produceHelperEnvelope docHash srcHash raw rawDoc = do
  -- Normalize SrcLoc file positions before admission, like the pinned
  -- Hello join and the other general entries.
  let doc = rewriteSrcLocFileArgs rawDoc
  invalid (checkLowerHex "doc_sha256" docHash)
  invalid (checkLowerHex "source_sha256" srcHash)
  admitted <- admissionGate doc
  case selectEnvelopeRoute admitted doc of
    HelloRoute ->
      Left (UnsupportedShape "envelope helper is outside the producer scope: exact join is the entry triple, never a forged entry")
    CollectionRoute _ -> do
      case helperEntryPresent doc of
        Just ident -> Left (UnsupportedShape (multipleEntryMessage ident))
        Nothing -> pure ()
      helperCollectionEnvelope docHash srcHash raw doc

-- | The helper entry gate, mirroring the request backend's entry rule
-- document-side: the exact compiler-recorded root (entity @binding@,
-- unit @main@, module @:Main@, name @main@, namespace @v@,
-- unnumbered; the parent is not gated, exactly as on the backend
-- side) admitted as a runnable function or CAF. A runnable root in a
-- helper is a second program entry and refuses as multiple-entry;
-- anything else rides the entryless pipeline, and the consumer
-- re-checks the recorded request as a backstop.
helperEntryPresent :: AstDoc -> Maybe LM.Identity
helperEntryPresent doc =
  case [ident | AstBindGroup _ binds <- astItems doc, AstBind binder rhs <- binds, Just ident <- [toRoot binder], isPlannedRhs rhs] of
    [] -> Nothing
    (ident : _) -> Just ident
  where
    toRoot binder = case topIdent binder of
      Right (ident, _) | isRecordedRoot ident -> Just ident
      _ -> Nothing
    isRecordedRoot ident =
      LM.identEntity ident == "binding"
        && LM.identUnit ident == "main"
        && LM.identModule ident == ":Main"
        && LM.identName ident == "main"
        && LM.identNs ident == "v"
        && LM.identOrd ident == Nothing
    -- A dead-end marker never decides entry planning: a bottoming
    -- entry still executes its body when entered, so the shape gates
    -- below admit or refuse it on its own kind.
    isPlannedRhs (AstClosure "reentrant" _ _ (_ : _) _ (Just _) _) = True
    isPlannedRhs (AstClosure "updatable" "caf" _ [] _ (Just reps) _) =
      not (null reps)
    isPlannedRhs _ = False

-- | Route the sat tail for one single-sat @catchSTM#@ entry: a
-- direct-application sat lowers through the direct-app action, every
-- other sat shape through the case-analysis action. Both envelope
-- lanes (library and re-derivation) use this route, so they agree by
-- construction; each action refuses the other's family precisely.
lowerSatTailMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerSatTailMethod doc req satAlt =
  if directAppShape doc (rbaIdent satAlt)
    then lowerCatchStmSatDirectAppMethod doc req satAlt
    else lowerCatchStmSatActionMethod doc req satAlt

-- | Decline text for a helper module that owns no code binding.
codelessHelperMessage :: String
codelessHelperMessage =
  "envelope helper owns no code binding: a code-less library module has no entry method to collect"

-- Note [W179 code-less helper decline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A library module may legitimately own no code binding: a module that
-- only re-exports, declares data or classes, or carries instances and
-- @default@ declarations whose dictionaries are static. Its helper
-- document classifies to zero 'DocCode' items, so the entryless
-- collection produces an envelope with no methods. The Java consumer
-- (@ModuleCodeWriter.joinCollection@) refuses such a collection --
-- generated classes need at least one entry method -- and, because that
-- refusal happens in the consumer AFTER the producer already claimed
-- the module, it fails the whole link as @envelope failed: ProcExit 1@
-- instead of falling back to the legacy path.
--
-- The producer must therefore decide the scope itself: a helper with no
-- code binding is outside the envelope scope, so it declines with
-- 'UnsupportedShape' (exit 1, the driver's decline verdict) and the
-- legacy lowering handles the module. It is NOT an 'InvalidDocument':
-- the document is well formed. The test is on the document's real
-- content (classified code bindings), never on a module name.

-- | The entryless collection join for one helper document: the same
-- stages as 'collectionEnvelope' — admission, placements, the REF
-- partition, scalar selection, per-block plans, the validated request
-- and placed entries, including source-derived REF case return points.
-- Helpers never bridge the legacy scalar pairs or frames (a
-- genuine scope decline stays a scope decline), the request carries
-- no program entry, and the join and consumer are the entryless ones
-- below. The exact join never runs here: route selection forced this
-- path.
helperCollectionEnvelope :: String -> String -> JVal -> AstDoc -> Either EnvelopeRefusal LibraryEnvelope
helperCollectionEnvelope docHash srcHash raw doc = do
  classified <- unsupported (classifyItems doc)
  let codeBindings = [binding | binding@(DocCode _ _ _ _ _) <- classified]
  -- See Note [W179 code-less helper decline]
  when (null codeBindings) (Left (UnsupportedShape codelessHelperMessage))
  placements <- mapM (unsupported . placementFor) codeBindings
  -- As on the entry path, closed REF/VOID tail alternatives are
  -- classified before any scalar selection query. The Main
  -- sequencing driver, the Main unit continuation and the parked
  -- input families skip selection the same way: they lower through
  -- their proof-carrying lanes below ('helperLowerOne'), never
  -- through a scalar plan.
  let isRefBinding (_, binding) = lifecycleWorkerShape doc (docIdent binding) || listConstructorLetShape doc (docIdent binding) || closedLetShape doc (docIdent binding) || lazyListTakeSourceShape doc (docIdent binding) || lexicalSourceShape doc (docIdent binding) || constructorWorkerShape doc (docIdent binding) || algebraicTreeMainShape doc (docIdent binding) || algebraicFunctionShape doc (docIdent binding) || boxedWordCallShape doc (docIdent binding) || raiseTailShape doc (docIdent binding) || terminalForwardShape doc (docIdent binding) || stmWriteSeqShape doc (docIdent binding) || stmWriteValueShape doc (docIdent binding) || entrySeqWorkerShape doc (docIdent binding) || stmRaiseCafShape doc (docIdent binding) || stmRetryShape doc (docIdent binding) || catchRetryAppShape doc (docIdent binding) || isDirectCatchStm doc (docIdent binding) || satNestShape doc (docIdent binding) || catchStmAppShape doc (docIdent binding) || bypassBranchShape doc (docIdent binding) || bypassShape doc (docIdent binding) || forwardShape doc (docIdent binding) || literalShape doc (docIdent binding) || handlerShape doc (docIdent binding) || reboxShape doc (docIdent binding) || entrySeqShape doc (docIdent binding) || mainWRunImportShape doc (docIdent binding) || mainRunForwardShape doc (docIdent binding) || mainRunContinuationShape doc (docIdent binding) || mainWMainShape doc (docIdent binding) || mainMain1Shape doc (docIdent binding) || parkedInputShape doc (docIdent binding) || caseShape doc (docIdent binding) || case refForwardShape doc (docIdent binding) of
        Just _ -> True
        Nothing -> case refBodyShape doc (docIdent binding) of
          Just _ -> True
          Nothing -> False
      (_, scalarPlaced) = partition isRefBinding (zip placements codeBindings)
      scalarSelections = [(entryGlobal, binding) | ((_, entryGlobal, _, _), binding) <- scalarPlaced]
  selections <- mapM (unsupported . uncurry (nativeSelection doc)) scalarSelections
  planned <- mapM helperAttempt selections
  blockPlans <- unsupported (pairBlockPlans placements planned)
  req <- requestFromProduce docHash srcHash doc blockPlans
  case mrProgramEntry req of
    Just entry -> Left (UnsupportedShape (multipleEntryMessage (peWorker entry)))
    Nothing -> pure ()
  placed <- invalid (collectEntryMethods doc req)
  let placedTriples = [(i, l, infs) | (i, l, _, infs) <- placed]
  methods <- concat <$> mapM (helperLowerOne doc req placedTriples docHash srcHash) placed
  assemblyFromLibraryJoin doc req placed methods
  captured <- invalid (mainCapturedPairs doc placed)
  groups <- invalid (envelopeGroupProvenance doc req placed)
  checkGroupProvenance methods groups
  buildLibraryEnvelope doc req methods captured groups
  where
    placementFor binding = do
      let ident = docIdent binding
      (entryGlobal, blockGlobals, roles) <- bindingPlacement doc ident
      Right (ident, entryGlobal, blockGlobals, roles)
    helperAttempt (ident, label, want, method) =
      case classifySelectionVerdict doc raw docHash srcHash want method of
        Right plan -> Right (ident, label, plan, Nothing)
        Left OutsideNativeIR ->
          Left (UnsupportedShape ("envelope helper frame continuation is outside the producer scope: " ++ LM.prettyIdentity ident))
        Left AmbiguousLanes ->
          Left (InvalidDocument ("envelope selection is ambiguous across lanes: " ++ LM.prettyIdentity ident))
        Left LaneLowerRefused ->
          Left (InvalidDocument ("envelope selection lowering refused: " ++ LM.prettyIdentity ident))
        Left (UniqueAdmitted _) ->
          Left (InvalidDocument ("envelope selection admits against its own verdict: " ++ LM.prettyIdentity ident))

-- | Lower one helper entry: plan-less REF bindings re-derive through
-- the REF lane exactly as on the entry path; scalar entries lower
-- through the pure adapter (tail transfers refuse there with their
-- own seam named). Frame continuations have no entryless join and
-- stay a scope decline. The assembly re-derives through this same
-- function and exact-compares, so lowering and assembly agree by
-- construction.
helperLowerOne
  :: AstDoc
  -> ModuleRequest
  -> [(LM.Identity, Integer, [MethodInfo])]
  -> String
  -> String
  -> (LM.Identity, Integer, Maybe Plan, [MethodInfo])
  -> Either EnvelopeRefusal [FinishedMethod]
helperLowerOne doc req placedTriples docHash srcHash (ident, label, mplan, infos)
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, lifecycleWorkerShape doc ident] =
      either (Left . InvalidDocument) Right (lowerLifecycleEntryMethods doc (binaryOwner (mrUnit req) (mrModule req)) docHash srcHash alt)
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, listConstructorLetShape doc ident] =
      either (Left . InvalidDocument) Right (lowerListConstructorLetMethods doc req alt)
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, closedLetShape doc ident] =
      either (Left . InvalidDocument) Right (lowerClosedLetMethods doc req alt)
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, lazyListTakeSourceShape doc ident] =
      either (Left . InvalidDocument) Right (lowerLazyListTakeMethods doc req alt)
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, not (null (bodyAltLexicalInfos a))] =
      either (Left . InvalidDocument) Right (lowerLexicalThunkMethods doc req alt)
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, constructorWorkerShape doc ident || algebraicTreeMainShape doc ident || algebraicFunctionShape doc ident] =
      either (Left . InvalidDocument) Right (lowerAlgebraicEntryMethods doc req alt)
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, boxedWordCallShape doc ident] =
      either (Left . InvalidDocument) Right (lowerBoxedWordCallMethods doc req alt)
  -- The discard handler lowers through its source-proven
  -- whole-handler lowering: the entry method plus the single
  -- word-result resume method under the shared entry binding. This
  -- arm sits ahead of the generic case arm below as well as the Main
  -- run-continuation arm: the generic case classifier accepts the
  -- handler unwrap shape structurally but cannot lower the worker
  -- delegate, while the Main classifier matches the same outer
  -- family. Family plus order keeps all three sides.
  | [handlerAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, handlerShape doc ident] =
      case lowerStmEntrySeqHandlerMethods doc req handlerAlt of
        Right handlerMethods -> case checkStmEntrySeqHandlerJoin doc req handlerAlt handlerMethods of
          Right () -> Right handlerMethods
          Left why -> Left (InvalidDocument ("library STM discard handler contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM discard handler contradicts its source shape: " ++ why))
  -- The solo-rebox wrapper lowers through its source-proven
  -- whole-wrapper lowering: the entry method plus the single
  -- word-result resume method under the shared entry binding. This
  -- arm sits beside the handler arm above, ahead of the generic case
  -- arm below as well as the Main run-continuation arm: the generic
  -- case classifier accepts the rebox shape structurally but cannot
  -- lower the worker delegate, while the Main classifier matches the
  -- same inner family. Family plus order keeps all three sides.
  | [reboxAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, reboxShape doc ident] =
      case lowerStmEntrySeqReboxMethods doc req reboxAlt of
        Right reboxMethods -> case checkStmEntrySeqReboxJoin doc req reboxAlt reboxMethods of
          Right () -> Right reboxMethods
          Left why -> Left (InvalidDocument ("library STM solo-rebox contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM solo-rebox contradicts its source shape: " ++ why))
  -- The parked input families lower through their source-proven
  -- whole-program lowering against the verified RTS legs, selected
  -- by body proof ('parkedInputShape'), never by fixture spelling.
  -- The arm sits just before the generic case fallback, which
  -- spuriously admits some parked shapes it cannot lower; the
  -- shapes are disjoint from every other lane by construction.
  | [parkedAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, parkedInputShape doc ident] =
      case lowerParkedInputMethods doc req parkedAlt of
        Right parkedMethods -> Right parkedMethods
        Left why -> Left (InvalidDocument ("library parked input contradicts its source shape: " ++ why))
  -- The transact-then-observe entry-seq spine lowers through its
  -- source-proven whole-spine lowering ahead of the generic case arm
  -- below: the generic case classifier accepts the spine structurally
  -- (a case body) but the REF lane declines its @newTVar#@ primop
  -- scrutinee, so without preemption the binding dies with "REF case
  -- scrutinee is not an application" instead of lowering (the
  -- @CatchStmEntry.$wentrySuccess@ family). Family plus order keeps
  -- both sides: the REF lane admits no primop scrutinee outside its
  -- narrow inline families, so no REF-lowered binding can take this
  -- arm. See Note [W163 STM spine preemption].
  | [seqAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, entrySeqShape doc ident] =
      case lowerStmEntrySeqMethods doc req seqAlt of
        Right seqMethods -> Right seqMethods
        Left why -> Left (InvalidDocument ("library STM entry-seq contradicts its source shape: " ++ why))
  -- The no-newTVar retry-bypass entry lowers through its source-proven
  -- whole-entry lowering ahead of the generic case arm for the same
  -- reason as the entry-seq spine above: its outer @atomically#@
  -- primop scrutinee is outside the REF lane, so without preemption it
  -- dies with "REF case scrutinee is not an application" (the
  -- @CatchStmEntry.$wentryRetryBypass@ family). The arm keeps its
  -- library-lane lowering and join check unchanged.
  -- See Note [W163 STM spine preemption].
  | [bypassAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, bypassShape doc ident] =
      case lowerStmEntrySeqBypassMethods doc req bypassAlt of
        Right bypassMethods -> case checkStmEntrySeqBypassJoin doc req bypassAlt bypassMethods of
          Right () -> Right bypassMethods
          Left why -> Left (InvalidDocument ("library STM retry-bypass entry contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM retry-bypass entry contradicts its source shape: " ++ why))
  | [alt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, caseShape doc ident] =
      either (Left . InvalidDocument . ((LM.prettyIdentity ident ++ ": ") ++)) Right (lowerRefCaseMethods doc req alt)
  | [raiseAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, raiseTailShape doc ident] =
      case lowerRaiseTailMethod doc req raiseAlt of
        Right raiseMethod -> Right [raiseMethod]
        Left why -> Left (InvalidDocument ("library raise tail contradicts its source shape: " ++ why))
  | [fwdAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, terminalForwardShape doc ident] =
      case lowerTerminalForwardMethod doc req fwdAlt of
        Right fwdMethod -> Right [fwdMethod]
        Left why -> Left (InvalidDocument ("library terminal forward contradicts its source shape: " ++ why))
  | [seqAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, stmWriteSeqShape doc ident] =
      case lowerStmWriteTailMethod doc req seqAlt of
        Right seqMethod -> Right [seqMethod]
        Left why -> Left (InvalidDocument ("library STM write-seq contradicts its source shape: " ++ why))
  | [cafAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, stmRaiseCafShape doc ident] =
      case lowerStmRaiseCafMethod doc req cafAlt of
        Right cafMethod -> Right [cafMethod]
        Left why -> Left (InvalidDocument ("library STM raise-CAF contradicts its source shape: " ++ why))
  | [retAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, stmRetryShape doc ident] =
      case lowerStmRetryMethod doc req retAlt of
        Right retMethod -> Right [retMethod]
        Left why -> Left (InvalidDocument ("library STM retry contradicts its source shape: " ++ why))
  | [valAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, stmWriteValueShape doc ident] =
      case lowerStmWriteValueMethod doc req valAlt of
        Right valMethod -> Right [valMethod]
        Left why -> Left (InvalidDocument ("library STM write-value contradicts its source shape: " ++ why))
  | [workerAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, entrySeqWorkerShape doc ident] =
      case lowerStmEntrySeqWorkerMethod doc req workerAlt of
        Right workerMethod -> Right [workerMethod]
        Left why -> Left (InvalidDocument ("library STM entry-seq worker contradicts its source shape: " ++ why))
  | [appAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, catchRetryAppShape doc ident] =
      case lowerCatchRetryAppMethod doc req appAlt of
        Right appMethod -> Right [appMethod]
        Left why -> Left (InvalidDocument ("library STM catchRetry# contradicts its source shape: " ++ why))
  | [dirAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, isDirectCatchStm doc ident] =
      case lowerCatchStmDirectMethod doc req dirAlt of
        Right dirMethod -> Right [dirMethod]
        Left why -> Left (InvalidDocument ("library STM catchSTM# contradicts its source shape: " ++ why))
  | [satAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, satNestShape doc ident] =
      case lowerCatchStmSatNestMethod doc req satAlt of
        Right nestMethod -> case checkStmSatNestJoin doc req satAlt nestMethod of
          Right () -> case lowerNestedPrivateChildMethod doc req satAlt of
            Right childMethod -> case checkNestedPrivateChildJoin doc req satAlt childMethod of
              Right () -> case lowerNestedPrivateHandlerMethods doc req satAlt of
                Right handlerMethods -> case checkNestedPrivateHandlerJoin doc req satAlt handlerMethods of
                  Right () -> Right (nestMethod : childMethod : handlerMethods)
                  Left why -> Left (InvalidDocument ("library STM nested-sat handler join contradicts its source shape: " ++ why))
                Left why -> Left (InvalidDocument ("library STM nested-sat handler contradicts its source shape: " ++ why))
              Left why -> Left (InvalidDocument ("library STM nested-sat child join contradicts its source shape: " ++ why))
            Left why -> Left (InvalidDocument ("library STM nested-sat child contradicts its source shape: " ++ why))
          Left why -> Left (InvalidDocument ("library STM nested-sat contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM nested-sat contradicts its source shape: " ++ why))
  | [satAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, catchStmAppShape doc ident] =
      case (,) <$> lowerCatchStmSatMethod doc req satAlt <*> lowerSatTailMethod doc req satAlt of
        Right (entryMethod, actionMethod) -> Right [entryMethod, actionMethod]
        Left why -> Left (InvalidDocument ("library STM catchSTM# sat contradicts its source shape: " ++ why))
  -- The transact-then-observe entry-seq spine lowers through its
  -- source-proven whole-spine lowering: the entry method plus the
  -- resume method under the shared entry binding.
  | [branchAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, bypassBranchShape doc ident] =
      case lowerBypassBranchMethods doc req branchAlt of
        Right branchMethods -> case checkStmEntrySeqBypassBranchJoin doc req branchAlt branchMethods of
          Right () -> Right branchMethods
          Left why -> Left (InvalidDocument ("library STM retry-bypass branch contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM retry-bypass branch contradicts its source shape: " ++ why))
  -- The int-forward wrapper lowers through its source-proven
  -- whole-wrapper lowering: the entry method plus the single
  -- word-result resume method under the shared entry binding.
  | [forwardAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, forwardShape doc ident] =
      case lowerStmEntrySeqForwardMethods doc req forwardAlt of
        Right forwardMethods -> case checkStmEntrySeqForwardJoin doc req forwardAlt forwardMethods of
          Right () -> Right forwardMethods
          Left why -> Left (InvalidDocument ("library STM int-forward wrapper contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM int-forward wrapper contradicts its source shape: " ++ why))
  -- The nullary literal worker lowers through its source-proven
  -- single-method lowering under the shared entry binding.
  | [literalAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, literalShape doc ident] =
      case lowerStmEntrySeqLiteralMethods doc req literalAlt of
        Right literalMethods -> case checkStmEntrySeqLiteralJoin doc req literalAlt literalMethods of
          Right () -> Right literalMethods
          Left why -> Left (InvalidDocument ("library STM literal worker contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM literal worker contradicts its source shape: " ++ why))
  -- The STM Main families lower through the coordinator-derived
  -- attempt beside the REF attempts below, with the validated
  -- source-bound constructor tables ('ModuleStmMainTables.mkMainTables'
  -- over 'mrConstructors'). The lane engages only the five lowered
  -- shapes; anything else keeps its own verdict.
  | isNothing mplan
  , mainWRunImportShape doc ident || mainRunForwardShape doc ident
      || mainRunContinuationShape doc ident || mainWMainShape doc ident
      || mainMain1Shape doc ident =
      case mainAttempt doc (mrImports req) (mrStatics req) (mrConstructors req) placedTriples (ident, label, infos) docHash srcHash of
        Nothing -> Left (InvalidDocument ("library STM Main entry does not engage: " ++ LM.prettyIdentity ident))
        Just res -> case res of
          Right mainMethods -> Right mainMethods
          Left (RefScopeDecline why) -> Left (UnsupportedShape why)
          Left (RefJoinContradiction why) -> Left (InvalidDocument why)
  | otherwise = helperLowerOrdinary doc req placedTriples docHash srcHash (ident,label,mplan,infos)

-- Separate the ordinary fallback from accumulated family-pattern guards.
helperLowerOrdinary
  :: AstDoc -> ModuleRequest -> [(LM.Identity,Integer,[MethodInfo])]
  -> String -> String -> (LM.Identity,Integer,Maybe Plan,[MethodInfo])
  -> Either EnvelopeRefusal [FinishedMethod]
helperLowerOrdinary doc req placedTriples docHash srcHash (ident,label,mplan,infos) = case mplan of
    -- The discard handler and the solo-rebox wrapper re-derive through
    -- the same lowerings as the library lane above, ahead of every
    -- older arm exactly as there: the Main arm below matches the same
    -- outer unbox-case family structurally but cannot place a
    -- handler/rebox-owned binding.
    Nothing | Just handlerAlt <- lookupAlt ident, handlerShape doc ident ->
      case lowerStmEntrySeqHandlerMethods doc req handlerAlt of
        Right handlerMethods -> Right handlerMethods
        Left why -> Left (InvalidDocument ("library STM discard handler contradicts its source shape: " ++ why))
    Nothing | Just reboxAlt <- lookupAlt ident, reboxShape doc ident ->
      case lowerStmEntrySeqReboxMethods doc req reboxAlt of
        Right reboxMethods -> Right reboxMethods
        Left why -> Left (InvalidDocument ("library STM solo-rebox contradicts its source shape: " ++ why))
    -- The parked input families re-derive through the same
    -- proof-selected lowering as the library lane above, so
    -- lowering and assembly agree by construction.
    Nothing | Just parkedAlt <- lookupAlt ident, parkedInputShape doc ident ->
      case lowerParkedInputMethods doc req parkedAlt of
        Right parkedMethods -> Right parkedMethods
        Left why -> Left (InvalidDocument ("library parked input contradicts its source shape: " ++ why))
    Nothing | Just raiseAlt <- lookupAlt ident, raiseTailShape doc ident ->
      case lowerRaiseTailMethod doc req raiseAlt of
        Right raiseMethod -> Right [raiseMethod]
        Left why -> Left (InvalidDocument ("library raise tail contradicts its source shape: " ++ why))
    Nothing | Just fwdAlt <- lookupAlt ident, terminalForwardShape doc ident ->
      case lowerTerminalForwardMethod doc req fwdAlt of
        Right fwdMethod -> Right [fwdMethod]
        Left why -> Left (InvalidDocument ("library terminal forward contradicts its source shape: " ++ why))
    Nothing | Just seqAlt <- lookupAlt ident, stmWriteSeqShape doc ident ->
      case lowerStmWriteTailMethod doc req seqAlt of
        Right seqMethod -> Right [seqMethod]
        Left why -> Left (InvalidDocument ("library STM write-seq contradicts its source shape: " ++ why))
    Nothing | Just cafAlt <- lookupAlt ident, stmRaiseCafShape doc ident ->
      case lowerStmRaiseCafMethod doc req cafAlt of
        Right cafMethod -> Right [cafMethod]
        Left why -> Left (InvalidDocument ("library STM raise-CAF contradicts its source shape: " ++ why))
    Nothing | Just retAlt <- lookupAlt ident, stmRetryShape doc ident ->
      case lowerStmRetryMethod doc req retAlt of
        Right retMethod -> Right [retMethod]
        Left why -> Left (InvalidDocument ("library STM retry contradicts its source shape: " ++ why))
    Nothing | Just valAlt <- lookupAlt ident, stmWriteValueShape doc ident ->
      case lowerStmWriteValueMethod doc req valAlt of
        Right valMethod -> Right [valMethod]
        Left why -> Left (InvalidDocument ("library STM write-value contradicts its source shape: " ++ why))
    Nothing | Just workerAlt <- lookupAlt ident, entrySeqWorkerShape doc ident ->
      case lowerStmEntrySeqWorkerMethod doc req workerAlt of
        Right workerMethod -> Right [workerMethod]
        Left why -> Left (InvalidDocument ("library STM entry-seq worker contradicts its source shape: " ++ why))
    Nothing | Just appAlt <- lookupAlt ident, catchRetryAppShape doc ident ->
      case lowerCatchRetryAppMethod doc req appAlt of
        Right appMethod -> Right [appMethod]
        Left why -> Left (InvalidDocument ("library STM catchRetry# contradicts its source shape: " ++ why))
    Nothing | Just dirAlt <- lookupAlt ident, isDirectCatchStm doc ident ->
      case lowerCatchStmDirectMethod doc req dirAlt of
        Right dirMethod -> Right [dirMethod]
        Left why -> Left (InvalidDocument ("library STM catchSTM# contradicts its source shape: " ++ why))
    Nothing | Just satAlt <- lookupAlt ident, satNestShape doc ident ->
      case lowerCatchStmSatNestMethod doc req satAlt of
        Right nestMethod -> case checkStmSatNestJoin doc req satAlt nestMethod of
          Right () -> case lowerNestedPrivateChildMethod doc req satAlt of
            Right childMethod -> case checkNestedPrivateChildJoin doc req satAlt childMethod of
              Right () -> case lowerNestedPrivateHandlerMethods doc req satAlt of
                Right handlerMethods -> case checkNestedPrivateHandlerJoin doc req satAlt handlerMethods of
                  Right () -> Right (nestMethod : childMethod : handlerMethods)
                  Left why -> Left (InvalidDocument ("library STM nested-sat handler join contradicts its source shape: " ++ why))
                Left why -> Left (InvalidDocument ("library STM nested-sat handler contradicts its source shape: " ++ why))
              Left why -> Left (InvalidDocument ("library STM nested-sat child join contradicts its source shape: " ++ why))
            Left why -> Left (InvalidDocument ("library STM nested-sat child contradicts its source shape: " ++ why))
          Left why -> Left (InvalidDocument ("library STM nested-sat contradicts its source shape: " ++ why))
        Left why -> Left (InvalidDocument ("library STM nested-sat contradicts its source shape: " ++ why))
    Nothing | Just satAlt <- lookupAlt ident, catchStmAppShape doc ident ->
      case (,) <$> lowerCatchStmSatMethod doc req satAlt <*> lowerSatTailMethod doc req satAlt of
        Right (entryMethod, actionMethod) -> Right [entryMethod, actionMethod]
        Left why -> Left (InvalidDocument ("library STM catchSTM# sat contradicts its source shape: " ++ why))
    -- The transact-then-observe entry-seq spine re-derives through
    -- the same whole-spine lowering as the library lane above, so
    -- lowering and assembly agree by construction.
    Nothing | Just seqAlt <- lookupAlt ident, entrySeqShape doc ident ->
      case lowerStmEntrySeqMethods doc req seqAlt of
        Right seqMethods -> Right seqMethods
        Left why -> Left (InvalidDocument ("library STM entry-seq contradicts its source shape: " ++ why))
    -- The retry-bypass branch value re-derives through the same
    -- branch lowering as the library lane above, so lowering and
    -- assembly agree by construction.
    Nothing | Just branchAlt <- lookupAlt ident, bypassBranchShape doc ident ->
      case lowerBypassBranchMethods doc req branchAlt of
        Right branchMethods -> Right branchMethods
        Left why -> Left (InvalidDocument ("library STM retry-bypass branch contradicts its source shape: " ++ why))
    -- The no-newTVar retry-bypass entry re-derives through the same
    -- whole-entry lowering as the library lane above, so lowering
    -- and assembly agree by construction.
    Nothing | Just bypassAlt <- lookupAlt ident, bypassShape doc ident ->
      case lowerStmEntrySeqBypassMethods doc req bypassAlt of
        Right bypassMethods -> Right bypassMethods
        Left why -> Left (InvalidDocument ("library STM retry-bypass entry contradicts its source shape: " ++ why))
    -- The int-forward wrapper re-derives through the same
    -- whole-wrapper lowering as the library lane above, so lowering
    -- and assembly agree by construction.
    Nothing | Just forwardAlt <- lookupAlt ident, forwardShape doc ident ->
      case lowerStmEntrySeqForwardMethods doc req forwardAlt of
        Right forwardMethods -> Right forwardMethods
        Left why -> Left (InvalidDocument ("library STM int-forward wrapper contradicts its source shape: " ++ why))
    -- The nullary literal worker re-derives through the same
    -- single-method lowering as the library lane above, so lowering
    -- and assembly agree by construction.
    Nothing | Just literalAlt <- lookupAlt ident, literalShape doc ident ->
      case lowerStmEntrySeqLiteralMethods doc req literalAlt of
        Right literalMethods -> Right literalMethods
        Left why -> Left (InvalidDocument ("library STM literal worker contradicts its source shape: " ++ why))
    -- The STM Main families re-derive through the coordinator-derived
    -- attempt, beside the forwarding attempt below (library and
    -- collection routes alike), with the validated source-bound
    -- constructor tables. The lane engages only the five lowered
    -- shapes; scope declines stay scope declines and derivation
    -- contradictions refuse as invalid documents.
    Nothing | mainWRunImportShape doc ident || mainRunForwardShape doc ident
            || mainRunContinuationShape doc ident || mainWMainShape doc ident
            || mainMain1Shape doc ident ->
      case mainAttempt doc (mrImports req) (mrStatics req) (mrConstructors req) placedTriples entryTriple docHash srcHash of
        Nothing -> Left (InvalidDocument ("library STM Main entry does not engage: " ++ LM.prettyIdentity ident))
        Just res -> case res of
          Right mainMethods -> Right mainMethods
          Left (RefScopeDecline why) -> Left (UnsupportedShape why)
          Left (RefJoinContradiction why) -> Left (InvalidDocument why)
    Nothing | Just _ <- lookupAlt ident, Just _ <- refForwardShape doc ident ->
      case refForwardTailAttempt doc (mrImports req) (mrStatics req) placedTriples entryTriple docHash srcHash of
        Just (Right fwdMethods) -> Right fwdMethods
        Just (Left (RefScopeDecline why)) -> Left (UnsupportedShape why)
        Just (Left (RefJoinContradiction why)) -> Left (InvalidDocument why)
        Nothing -> Left (InvalidDocument ("library forwarding entry does not engage: " ++ LM.prettyIdentity ident))
    Nothing -> case (lookupAlt ident, refBodyShape doc ident) of
      (Just _, Just _) -> case refTailAttempt doc (mrImports req) (mrStatics req) placedTriples entryTriple docHash srcHash of
        Just (Right refMethods) -> Right refMethods
        Just (Left (RefScopeDecline why)) -> Left (UnsupportedShape why)
        Just (Left (RefJoinContradiction why)) -> Left (InvalidDocument why)
        Nothing -> Left (InvalidDocument ("library REF entry does not engage: " ++ LM.prettyIdentity ident))
      -- As on the collection route. See Note [W154 entry STM coverage].
      -- An unclaimed plan-less helper entry is outside the producer
      -- scope, never a self-contradiction.
      (Nothing, _) -> Left (UnsupportedShape ("library plan-less entry is outside the producer scope: " ++ LM.prettyIdentity ident))
      (Just _, Nothing) -> Left (UnsupportedShape ("library REF alternative is outside the producer scope: " ++ LM.prettyIdentity ident))
    Just plan
      | any isFrameOp (pCode plan) ->
          Left (UnsupportedShape ("library frame continuation is outside the producer scope: " ++ LM.prettyIdentity ident))
      | otherwise -> case adaptPureBody ident label infos plan of
          Right scalarMethod -> Right [scalarMethod]
          Left genericWhy -> Left (UnsupportedShape genericWhy)
  where
    entryTriple = (ident, label, infos)
    lookupAlt i = case [a | a <- mrBodyAlts req, rbaIdent a == i] of
      [a] -> Just a
      _ -> Nothing

-- | Join one entryless library collection beside the entry joins: the
-- same gates as 'assembleCollection' minus the entry — hashes, placed
-- entries, per-entry plans, method count, names and bindings, owner,
-- duplicates, tables, the CAF join, per-group agreement, finished
-- validation and re-derivation equality — but no recorded program
-- entry, no entry label and no dispatcher. The request carries no
-- entry (helpers refuse a recorded entry as multiple-entry
-- upstream), so the join pins the tables and methods only. Shared
-- checks keep their exact messages so the joins stay reviewably
-- identical; library-only checks name the library context.
assemblyFromLibraryJoin
  :: AstDoc
  -> ModuleRequest
  -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])]
  -> [FinishedMethod]
  -> Either EnvelopeRefusal ()
assemblyFromLibraryJoin doc req placed methods =
  case runLibraryJoin doc req placed methods of
    Left why -> Left (assemblyRefusal why)
    Right () -> Right ()

-- | The entryless library join derivation. Every failure is a
-- derivation string classified once through 'assemblyRefusal', exactly
-- as on the entry paths: the CAF scope gap declines, every other
-- disagreement contradicts the join inputs themselves.
runLibraryJoin :: AstDoc -> ModuleRequest -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [FinishedMethod] -> Either String ()
runLibraryJoin doc req placed methods = do
  let docHash = mrDocHash req
      srcHash = mrSrcHash req
      owner = binaryOwner (mrUnit req) (mrModule req)
      placedTriples = [(i, l, infs) | (i, l, _, infs) <- placed]
  unless (all ((== docHash) . fmDocHash) methods)
    (Left "library method doc_sha256 disagrees with the bound document hash")
  unless (all ((== srcHash) . fmSrcHash) methods)
    (Left "library method source_sha256 disagrees with the bound source hash")
  mapM_ (checkPairPlacedPlan docHash srcHash owner) placed
  rederived <- concat <$> mapM (rederive placedTriples docHash srcHash) placed
  unless (rederived == methods)
    (Left "library methods are not the re-derivation of the bound entry plans")
  -- The multi-method STM lanes join beside the method-equality gate
  -- above: both entry-seq methods join under the one binding through
  -- 'checkStmEntrySeqJoin', the nested-sat child action joins through
  -- 'checkNestedPrivateChildJoin' and the nested-sat handler triple
  -- through 'checkNestedPrivateHandlerJoin', and every Main-family
  -- supplied method joins through 'checkStmMainJoinWith' against the
  -- coordinator-derived context with the validated source-bound
  -- constructor tables, so a caller-supplied method can never slip in
  -- uncompared.
  mapM_ joinEntrySeq placed
  mapM_ joinBypassBranch placed
  mapM_ joinBypass placed
  mapM_ joinForward placed
  mapM_ joinLiteral placed
  mapM_ joinHandler placed
  mapM_ joinRebox placed
  mapM_ joinWorker placed
  mapM_ joinNestedPrivateChild placed
  mapM_ joinNestedPrivateHandler placed
  mapM_ (joinMainMethod placedTriples docHash srcHash) methods
  placements <- collectionPlacements req
  -- See Note [Envelope resource limits].
  checkEnvelopeCountString "placed rows" (length placed) envMaxPlacedRows
  let placedRows = buildPlacedRows [(LM.identityKey i, infs) | (i,_,Nothing,infs) <- placed]
      -- Total: explicit strict recursion over the placement rows (no bare 'foldl'').
      buildPlacedRows pairs = go Map.empty pairs
        where
          go acc [] = acc
          go acc ((k, v) : rest) =
            let acc' = Map.insertWith (++) k [v] acc
            in acc' `seq` go acc' rest
      -- One entry per placed binding: exactly one plan-less row with
      -- several infos contributes its full indices, anything else the
      -- module-global label. Order plays no role here (only the
      -- singleton row's infos are ever read).
      methodLabels cm = case Map.findWithDefault [] (LM.identityKey (cmBinding cm)) placedRows of
        [infos] | length infos > 1 -> map (toInteger . miIndex) infos
        _ -> [cmLabel cm]
      expectedNames = ["b"++show label | cm <- placements,label <- methodLabels cm]
      libraryExpectedBindings = [cmBinding cm | cm <- placements,_ <- methodLabels cm]
  unless (map fmName methods == expectedNames)
    (Left ("library methods are not the complete placed entry/resume labels in module-global order: got "
      ++ show (map fmName methods) ++ " want " ++ show expectedNames))
  unless (map fmBinding methods == libraryExpectedBindings)
    (Left "library bindings disagree with the placed methods")
  mapM_ (checkPairMethodOwner owner) methods
  pairCheckDuplicateDecls methods
  libraryCheckTables req
  () <$ joinCafRegistrationsWithLocalFunctions (concatMap bodyAltLocalFunctionInfos (mrBodyAlts req)) (concatMap bodyAltAlgebraicInfos (mrBodyAlts req)) (concatMap bodyAltPrivateInfos (mrBodyAlts req)) (concatMap bodyAltLexicalInfos (mrBodyAlts req)) (map LM.staticEntryId (mrStatics req)) methods
  let staticIds = map LM.staticEntryId (mrStatics req)
      -- Single entry-method index: one O(M) build plus O(1) probes
      -- instead of one O(M) scan per placement. Duplicates and gaps
      -- keep the exact refusal below (only singletons are read).
      entryIndex = buildEntryIndex [((LM.identityKey (fmBinding m), fmName m), m) | m <- methods]
      -- Total: explicit strict recursion over the lowered methods (no bare 'foldl'').
      buildEntryIndex pairs = go Map.empty pairs
        where
          go acc [] = acc
          go acc ((k, m) : rest) =
            let acc' = Map.insertWith (++) k [m] acc
            in acc' `seq` go acc' rest
  mapM_ (\cm -> case Map.findWithDefault [] (LM.identityKey (cmBinding cm), "b" ++ show (cmLabel cm)) entryIndex of
      [entry] -> checkOne staticIds (cm,entry)
      _ -> Left "library binding has no unique placed entry method") placements
  let provided = map cmBinding placements
      labelMap = [(cmBinding cm,label) | cm <- placements,label <- methodLabels cm]
  spineScopes <- requestSpineScopes doc (nubIdentities (map fmBinding methods))
  validateRequestFinishedMethodsWithScopes req provided labelMap spineScopes methods
  where
    rederive placedTriples_ docHash_ srcHash_ entry = case helperLowerOne doc req placedTriples_ docHash_ srcHash_ entry of
      Right ms -> Right ms
      Left refusal -> Left ("library assembly re-derivation disagrees: " ++ refusalMessage refusal)
    checkOne staticIds_ (cm, m) = checkPairSingleMethod cm (cmBinding cm `elem` staticIds_) m
    -- A binding owned end to end by an STM lane whose library arm
    -- precedes the Main arm: the Main join stands down for it, exactly
    -- as the library lane never engages the Main attempt there. The
    -- predicate list mirrors the library arm order above, so a method
    -- the STM lanes lowered can never be re-derived as Main.
    stmLaneOwns :: AstDoc -> LM.Identity -> Bool
    stmLaneOwns doc_ ident_ = handlerShape doc_ ident_ || reboxShape doc_ ident_
      || raiseTailShape doc_ ident_ || terminalForwardShape doc_ ident_
      || stmWriteSeqShape doc_ ident_ || stmRaiseCafShape doc_ ident_
      || stmRetryShape doc_ ident_ || stmWriteValueShape doc_ ident_
      || entrySeqWorkerShape doc_ ident_ || catchRetryAppShape doc_ ident_
      || isDirectCatchStm doc_ ident_ || satNestShape doc_ ident_
      || catchStmAppShape doc_ ident_ || bypassBranchShape doc_ ident_
      || bypassShape doc_ ident_ || forwardShape doc_ ident_
      || literalShape doc_ ident_ || entrySeqShape doc_ ident_
    joinEntrySeq (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, entrySeqShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _, _, _] -> case checkStmEntrySeqJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM entry-seq join contradicts its source shape: " ++ why)
          _ -> Left ("library STM entry-seq binding without exactly four joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM entry-seq binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    -- A dual-matching ident is owned end to end by the solo-rebox
    -- lane: Produce assembles the rebox alt and the library lane
    -- above lowers the rebox methods ahead of the bypass arm, and
    -- 'joinRebox' already validates that pair. Family plus order
    -- keeps both sides, so this join stands down for rebox-owned
    -- idents instead of re-deriving a competing pair.
    joinBypassBranch (ident, _, _, _)
      | reboxShape doc ident = Right ()
      | otherwise =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, bypassBranchShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _] -> case checkStmEntrySeqBypassBranchJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM retry-bypass branch join contradicts its source shape: " ++ why)
          _ -> Left ("library STM retry-bypass branch binding without exactly two joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM retry-bypass branch binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    joinBypass (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, bypassShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _, _] -> case checkStmEntrySeqBypassJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM retry-bypass entry join contradicts its source shape: " ++ why)
          _ -> Left ("library STM retry-bypass entry binding without exactly three joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM retry-bypass entry binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    joinForward (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, forwardShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _] -> case checkStmEntrySeqForwardJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM int-forward wrapper join contradicts its source shape: " ++ why)
          _ -> Left ("library STM int-forward wrapper binding without exactly two joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM int-forward wrapper binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    joinLiteral (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, literalShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_] -> case checkStmEntrySeqLiteralJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM literal worker join contradicts its source shape: " ++ why)
          _ -> Left ("library STM literal worker binding without exactly one joined method: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM literal worker binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    joinHandler (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, handlerShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _, _] -> case checkStmEntrySeqHandlerJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM discard handler join contradicts its source shape: " ++ why)
          _ -> Left ("library STM discard handler binding without exactly three joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM discard handler binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    joinRebox (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, reboxShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _] -> case checkStmEntrySeqReboxJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM solo-rebox join contradicts its source shape: " ++ why)
          _ -> Left ("library STM solo-rebox binding without exactly two joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM solo-rebox binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    joinWorker (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, entrySeqWorkerShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          [supplied] -> case checkStmEntrySeqWorkerJoin doc req alt supplied of
            Right () -> Right ()
            Left why -> Left ("library STM entry-seq worker join contradicts its source shape: " ++ why)
          _ -> Left ("library STM entry-seq worker binding without exactly one joined method: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM entry-seq worker binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    -- The nested-sat child action joins under the one binding through
    -- 'checkNestedPrivateChildJoin': the entry-adjacent slice position
    -- is the child at @E+1@, so the five-method slice destructures to
    -- exactly one child between the entry and the handler triple.
    joinNestedPrivateChild (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, satNestShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          [_entry, child, _, _, _] -> case checkNestedPrivateChildJoin doc req alt child of
            Right () -> Right ()
            Left why -> Left ("library STM nested-sat child join contradicts its source shape: " ++ why)
          _ -> Left ("library STM nested-sat binding without exactly five joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM nested-sat binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    -- The nested-sat handler triple joins under the one binding
    -- through 'checkNestedPrivateHandlerJoin': the slice positions
    -- past the entry and the child are the handler entry, force and
    -- word-result at @E+2@/@E+3@/@E+4@.
    joinNestedPrivateHandler (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, satNestShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          [_entry, _child, h1, h2, h3] -> case checkNestedPrivateHandlerJoin doc req alt [h1, h2, h3] of
            Right () -> Right ()
            Left why -> Left ("library STM nested-sat handler join contradicts its source shape: " ++ why)
          _ -> Left ("library STM nested-sat binding without exactly five joined methods: "
            ++ LM.prettyIdentity ident)
        _ -> Left ("library STM nested-sat binding without exactly one body alternative: "
          ++ LM.prettyIdentity ident)
    joinMainMethod placedTriples_ docHash_ srcHash_ m =
      let ident = fmBinding m
      in case mainBindingItem doc ident of
        Just item | mainWRunImportShape doc ident || mainRunForwardShape doc ident
            || mainRunContinuationShape doc ident || mainWMainShape doc ident
            || mainMain1Shape doc ident
          , not (stmLaneOwns doc ident) ->
          case mkMainTables doc (mrConstructors req) of
            Left why -> Left ("library STM Main join contradicts its source shape: STM Main constructor tables disagree with source: " ++ why)
            Right mctx -> case mainJoinContext doc (mrImports req) (mrStatics req) placedTriples_ ident of
              Left (RefScopeDecline why) -> Left ("library STM Main join contradicts its source shape: " ++ why)
              Left (RefJoinContradiction why) -> Left ("library STM Main join contradicts its source shape: " ++ why)
              Right (docCtx, _) -> case checkStmMainJoinWith docCtx mctx docHash_ srcHash_ doc item m of
                Right () -> Right ()
                Left why -> Left ("library STM Main join contradicts its source shape: " ++ why)
        _ -> Right ()

-- | Table placement for the library join: every table carries distinct
-- full identities, and the erased @void#@ value is admitted in
-- neither the imports nor the statics table.
libraryCheckTables :: ModuleRequest -> Either String ()
libraryCheckTables req = do
  mapM_ distinctTable [("imports", importIds), ("statics", staticIds), ("data bindings", dataIds)]
  unless (voidIdentity `notElem` importIds)
    (Left "library imports table carries the erased void#")
  unless (voidIdentity `notElem` staticIds)
    (Left "library statics table carries the erased void#")
  where
    importIds = map LM.importId (mrImports req)
    staticIds = map LM.staticEntryId (mrStatics req)
    dataIds = libraryDataBindings req
    distinctTable (what, ids) =
      unless (hasNoDupsOn LM.identityKey ids)
        (Left ("library " ++ what ++ " table is not distinct full identities"))

-- | Source-proven coordinator groups for the envelope wire, derived
-- in the exact guard priority order of the lowering lanes
-- ('helperLowerOne', with the Main arm at its 'lowerOne' position):
-- earlier non-STM-group lanes and the single-method worker lanes
-- contribute nothing; handler and rebox contribute their full
-- ordered Info indices; Main-assembly bindings contribute the
-- 'mainGroupDecls' order with no sat labels (ahead of parked/case,
-- whose generic classifier accepts Main spines structurally);
-- the sat-nest and catchSTM-apply lanes contribute their full
-- indices plus the source-proven private sat-action FUNCTION indices
-- ('stmSatNestPrivateMethodInfos' \/ 'stmSatPrivateMethodInfos');
-- bypass-branch, bypass, forward and entry-seq lanes contribute
-- their full indices. The first matching arm owns the binding;
-- anything unclaimed contributes nothing. Never derived from
-- emitted ops or method names.
envelopeGroupProvenance :: AstDoc -> ModuleRequest -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> Either String [(LM.Identity, [Integer], [Integer])]
envelopeGroupProvenance doc req placed =
  concat <$> mapM rowFor placed
  where
    rowFor (ident, label, _, infos)
      | any (\shape -> shape doc ident) [lifecycleWorkerShape, listConstructorLetShape, closedLetShape, lazyListTakeSourceShape]
        || any (not . null . bodyAltLexicalInfos) identAlts
        || any (\shape -> shape doc ident) [constructorWorkerShape, algebraicTreeMainShape, algebraicFunctionShape, boxedWordCallShape] = Right []
      | handlerShape doc ident || reboxShape doc ident =
          Right [(ident, infoIndices, []) | length infos > 1]
      -- Main-assembly bindings sit here, exactly as in 'lowerOne':
      -- the generic case classifier below accepts Main continuation
      -- and driver case spines structurally, so the Main arm must
      -- claim them first (handler and rebox keep priority above).
      | isMainAssemblyShape doc ident = do
          decls <- mainGroupDecls doc placed ident
          Right [(ident, [toInteger (ridInfoIndex decl) | decl <- decls], [])]
      | parkedInputShape doc ident || caseShape doc ident
        || any (\shape -> shape doc ident) [raiseTailShape, terminalForwardShape, stmWriteSeqShape, stmRaiseCafShape, stmRetryShape, stmWriteValueShape, entrySeqWorkerShape, catchRetryAppShape]
        || isDirectCatchStm doc ident = Right []
      | satNestShape doc ident = do
          satPrivs <- stmSatNestPrivateMethodInfos doc ident label
          Right [(ident, infoIndices, satFunctionIndices satPrivs)]
      | catchStmAppShape doc ident = do
          satPrivs <- stmSatPrivateMethodInfos doc ident label
          Right [(ident, infoIndices, satFunctionIndices satPrivs)]
      | any (\shape -> shape doc ident) [bypassBranchShape, bypassShape, forwardShape, entrySeqShape] =
          Right [(ident, infoIndices, []) | length infos > 1]
      | otherwise = Right []
      where
        identAlts = [a | a <- mrBodyAlts req, rbaIdent a == ident]
        infoIndices = [toInteger (miIndex info) | info <- infos]
        satFunctionIndices satPrivs = [toInteger (miIndex info) | info <- satPrivs, miKind info == Function]

-- | Fail-closed agreement between the projected coordinator groups
-- and the lowered methods: for every emitted row, the Info indices
-- of all same-binding lowered methods, in envelope order, must equal
-- the projected label list exactly.
checkGroupProvenance :: [FinishedMethod] -> [(LM.Identity, [Integer], [Integer])] -> Either EnvelopeRefusal ()
checkGroupProvenance methods groups = do
  -- See Note [Envelope resource limits].
  checkEnvelopeCount "lowered methods" (length methods) envMaxLoweredMethods
  checkEnvelopeCount "provenance rows" (length groups) envMaxProvenanceRows
  case [(ident, labels) | (ident, labels, _) <- groups, lookupLabels ident /= labels] of
    [] -> Right ()
    (ident, _):_ -> Left (InvalidDocument ("envelope group provenance contradicts lowered methods for: " ++ LM.prettyIdentity ident))
  where
    -- Single-pass method-label index over the lowered methods in
    -- envelope order, keyed by the canonical full-identity key: one
    -- O(M) build plus O(1) probes instead of one O(M) scan per group
    -- row. Each per-key list is accumulated by prepending and
    -- reversed once, so every probed label list keeps exact envelope
    -- order.
    labelIndex :: Map.Map String [Integer]
    labelIndex = Map.map reverse (buildLabels flattened)
      where
        flattened = [(LM.identityKey (fmBinding m), toInteger (miIndex info)) | m <- methods, info <- fmInfos m]
        -- Total: explicit strict recursion over the flattened labels (no bare 'foldl'').
        buildLabels pairs = go Map.empty pairs
          where
            go acc [] = acc
            go acc ((k, v) : rest) =
              let acc' = Map.insertWith (++) k [v] acc
              in acc' `seq` go acc' rest
    lookupLabels ident = Map.findWithDefault [] (LM.identityKey ident) labelIndex

-- | The complete CAF registration join validates each library cell:
-- the entryless consumer records registration through its tables.

-- | Data bindings for the entryless consumer, mirroring the shared
-- geometry derivation: the request's address and static rows in
-- request order.
libraryDataBindings :: ModuleRequest -> [LM.Identity]
libraryDataBindings req = [mbId binding | binding <- mrBindings req, isData binding]
  where
    isData binding = case mbKind binding of
      LM.KindAddr -> True
      LM.KindStatic -> True
      _ -> False

-- | The checked mechanical envelope consumer for the entryless
-- library join: the manifest rows are read off the admitted document
-- and the validated request exactly as on the entry path — code rows
-- take kind, label, arity and representation lists from the binder and
-- closure records, string items are address rows, constructor
-- right-hand sides are static rows, imports ride the request's
-- validated import rows, statics ride the request tables with the
-- envelope statics-plan kinds, constructors and static definitions
-- ride the validated request tables. There is no whole-program entry:
-- the request carries none (a recorded entry refuses as
-- multiple-entry here as a backstop), and the envelope carries no
-- entry keys. Any disagreement refuses as a self-contradiction.
buildLibraryEnvelope :: AstDoc -> ModuleRequest -> [FinishedMethod] -> [(LM.Identity, Integer)] -> [(LM.Identity, [Integer], [Integer])] -> Either EnvelopeRefusal LibraryEnvelope
buildLibraryEnvelope doc req methods captured groups = do
  case mrProgramEntry req of
    Just entry -> Left (UnsupportedShape (multipleEntryMessage (peWorker entry)))
    Nothing -> pure ()
  classified <- unsupported (classifyItems doc)
  exts <- unsupported (extDeclOf doc)
  ctors <- buildCtors doc
  bindings <- collectionBindings doc classified req ctors exts
  defs <- collectionDefs classified req
  let libraries = map LM.importId (mrImports req)
      statics = map LM.staticEntryId (mrStatics req)
      staticRows =
        [LM.StaticEntry ident (collectionStaticKindOf classified doc ident) | ident <- statics]
  bodyLiterals <- invalid (deriveBodyLiterals doc req)
  spineScopes <- deriveSpineScopes doc (mrBodyAlts req)
  parkedRows <- deriveParkedLocalRows doc (mrBodyAlts req)
  Right (LibraryEnvelope (astUnit doc) (astModule doc) (binaryOwner (mrUnit req) (mrModule req)) (mrDocHash req) (mrSrcHash req) (concatMap bodyAltPrivateInfos (mrBodyAlts req)) (concatMap bodyAltLexicalInfos (mrBodyAlts req)) (concatMap bodyAltLocalFunctionInfos (mrBodyAlts req) ++ parkedRows) (concatMap bodyAltAlgebraicInfos (mrBodyAlts req)) bodyLiterals methods
    libraries statics (libraryDataBindings req) bindings (runtimeImportRows req) staticRows ctors defs spineScopes captured groups)

-- | Request call sites retain a "void" placeholder per erased formal so
-- their logical arity and source argument agreement remain checkable. The
-- runtime manifest carries physical lanes, as Codegen does: erase only those
-- validated placeholders, without changing arity or result representations.
runtimeImportRows :: ModuleRequest -> [LM.Import]
runtimeImportRows req =
  [imp { LM.importArgReps = filter (/= "void") (LM.importArgReps imp) }
  | imp <- mrImports req]

-- | Derive one canonical selection from a code binding: the worker
-- replays the recorded identity; the label is the authoritative
-- module-global entry label from the request backend placement
-- ('bindingPlacement'), shared with relocation and the request so
-- the one allocator owns every label it uses; the owner is the OWNING
-- document's global owner -- the exact owner the request backend's
-- lookup gate requires ('binaryOwner' over the document's unit and
-- module, never over the binder's module, so a root recorded under
-- a synthetic module still joins its owning document); the method
-- name is the module-global label; the banks are the fixed word pair
-- proved from the declared formals below. The placement geometry
-- itself stays with the request backend ('collectionPlacements'
-- derives it from the validated request); this seam only derives the
-- classification query. Closures outside the function/CAF record
-- (reentrant nullary closures, updatable closures with formals) are
-- well-formed but outside the route scope.
nativeSelection :: AstDoc -> Integer -> DocBinding -> Either String (LM.Identity, Integer, WantedWorker, MethodSpec)
nativeSelection doc label binding = case binding of
  DocCode ident update formals _ _ -> do
    case (update, formals) of
      ("updatable", []) -> Right ()
      ("reentrant", _ : _) -> Right ()
      _ -> Left ("envelope native route closure kind is outside the producer scope: " ++ LM.identityKey ident)
    spells <- mapM (formalSpell ident) formals
    (bankX, bankY) <- nativeBanks ident spells
    let unit = LM.identUnit ident
        modul = LM.identModule ident
        want = WantedWorker unit modul (LM.identName ident) (LM.identNs ident)
        method = MethodSpec (binaryOwner (astUnit doc) (astModule doc)) ("b" ++ show label) bankX bankY
    Right (ident, label, want, method)
  _ -> Left "envelope native route selection expects code bindings only"

-- | Build the validated module request by reusing the existing
-- 'ModuleProduce' construction (no second pipeline): the classified
-- per-binding plans ride as the supplied backend block plans — the
-- entry plan under the entry block for every binding plus, for pair
-- bindings, the relocated resume half under the resume block — so
-- every request value is produced, never invented. A backend scope
-- gap (per-block plans the lane has no truthful source for, shapes
-- outside the v2 model) declines with its kind named; anything else
-- contradicts the bound document itself.
requestFromProduce :: String -> String -> AstDoc -> BlockPlans -> Either EnvelopeRefusal ModuleRequest
requestFromProduce docHash srcHash doc blockPlans =
  case produceModule doc docHash srcHash blockPlans of
    Left why -> Left (requestRefusal why)
    Right prod -> Right (pmRequest prod)

-- | Backend block plans for one envelope join: the entry plan under
-- the entry block for every binding, plus the relocated resume half
-- under the resume block for pair bindings (each half naming its
-- distinct module-global label, so the lookup gate stays exact with
-- no exemption). Non-pair bindings are single-block here: a
-- multi-block pure sibling is well-formed but outside the pair bridge
-- scope, so it refuses with its placement named instead of failing
-- the backend lookup downstream.
pairBlockPlans :: [(LM.Identity, Integer, [Integer], [BodyRole])] -> [(LM.Identity, Integer, Plan, Maybe (Integer, Plan))] -> Either String BlockPlans
pairBlockPlans placements planned = do
  placementIndex <- indexPlacements placements
  concat <$> mapM (one placementIndex) planned
  where
    -- Single authoritative-placement index: one O(P) build plus O(1)
    -- probes instead of one O(P) scan per planned row. Duplicate
    -- placements keep the exact refusal below. See Note [Envelope
    -- resource limits].
    indexPlacements rows =
      buildPlacements (Right Map.empty) [(LM.identityKey i, p) | p@(i, _, _, _) <- rows]
    -- Total: explicit strict recursion over the placement rows (no bare 'foldl'').
    buildPlacements acc [] = acc
    buildPlacements acc (pair : rest) =
      let acc' = insertPlacement acc pair
      in acc' `seq` buildPlacements acc' rest
    insertPlacement (Left e) _ = Left e
    insertPlacement (Right m) (k, p) = case Map.lookup k m of
      Just _ -> Left ("envelope block plans without exactly one authoritative placement: " ++ k)
      Nothing -> Right (Map.insert k p m)
    one placementIndex (ident, entryGlobal, entryPlan, mPair) = do
      (_, _, blockGlobals, _) <- case Map.lookup (LM.identityKey ident) placementIndex of
        Just found -> Right found
        _ -> Left ("envelope block plans without exactly one authoritative placement: " ++ LM.identityKey ident)
      case mPair of
        Just (resumeGlobal, resumePlan) -> do
          unless (blockGlobals == [entryGlobal, resumeGlobal])
            (Left ("envelope block plans disagree with the authoritative placement: " ++ LM.identityKey ident))
          Right [((ident, "b0"), entryPlan), ((ident, "b1"), resumePlan)]
        Nothing -> do
          unless (blockGlobals == [entryGlobal])
            (Left ("envelope pair bridge needs single-block siblings: " ++ LM.identityKey ident))
          Right [((ident, "b0"), entryPlan)]

-- | Refusal taxonomy for the request backend, mirroring the
-- admission gate: the backend's own scope phrasing declines, every
-- other disagreement is a self-contradiction.
requestRefusal :: String -> EnvelopeRefusal
requestRefusal why
  | "missing block plan from the emitter backend" `isInfixOf` why =
      UnsupportedShape ("envelope request needs per-block emitter plans: " ++ why)
  | "block plan name disagrees with module-global placement" `isInfixOf` why =
      UnsupportedShape ("envelope request needs per-block emitter plans: " ++ why)
  | "outside the producer scope" `isInfixOf` why =
      UnsupportedShape ("envelope request is outside the producer scope: " ++ why)
  | otherwise =
      InvalidDocument ("envelope request disagrees with itself: " ++ why)

-- | Selection-derived callee resolver for the v1.11 frame path: a
-- callee naming exactly one placed selection resolves to the pinned
-- module-global method pair (owner plus @b<label>@) with the
-- owner-qualified class entry, exactly as the collection join pins
-- it; anything else refuses, so the projector can never be handed an
-- invented target.
resolveFrameCallee :: AstDoc -> [(LM.Identity, Integer, WantedWorker, MethodSpec)] -> AstIdent -> Either String TargetBinding
resolveFrameCallee doc selections callee = do
  ident <- case globalRef "envelope frame callee" callee of
    Left why -> Left why
    Right found
      | LM.identEntity found == "binding" -> Right found
      | otherwise -> Left "envelope frame callee is not a binding"
  let owner = binaryOwner (astUnit doc) (astModule doc)
  case [label | (i, label, _, _) <- selections, i == ident] of
    [label] -> Right (TargetBinding "binding" (LM.identUnit ident) (LM.identModule ident)
      (LM.identName ident) (LM.identNs ident) (LM.identParent ident) (fmap toInteger (LM.identOrd ident))
      (MethodRef owner ("b" ++ show label)) (owner ++ ".class"))
    _ -> Left ("envelope frame callee is not exactly one placed selection: " ++ LM.prettyIdentity ident)

-- | Lower entry and resume methods for one placed entry through the
-- existing scaffold paths: frame continuations take the bounded
-- continuation path ('continueOrRefuse', which lowers entry plus
-- resume through 'lowerContinue'); every other entry adapts through
-- the pure adapter (tail transfers refuse there with their own v1.5
-- seam named).
lowerPlaced :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either String [FinishedMethod]
lowerPlaced doc geo placed entry@(ident, label, plan, infos)
  | any isFrameOp (pCode plan) = continueOrRefuse doc geo placed entry
  | otherwise = (: []) <$> adaptPureBody ident label infos plan

-- | Lower one pair binding through the transient combined plan: the
-- placed entry half plus the threaded resume half compose (in order)
-- into the combined body the pair guard proves; entry and resume
-- lower to distinct dispatchable methods under the authoritative
-- entry and resume labels through the existing emission. Guard and
-- emission failures name the v1.11 seam as scope declines, exactly
-- like the generic lowering. Placed-half forgery is the pair
-- assembly's contradiction to catch, never lowered here.
pairLower :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> Integer -> Plan -> Plan -> (LM.Identity, Integer, Plan, [MethodInfo]) -> Either EnvelopeRefusal [FinishedMethod]
pairLower doc geo placed resumeGlobal entryHalf resumeHalf entry@(ident, entryLabel, _, infos) =
  case matchPairContinuation doc geo placed (ident, entryLabel, resumeGlobal, entryHalf, resumeHalf) infos of
    Left why -> Left (UnsupportedShape why)
    Right spec -> case lowerPairContinue geo entry spec of
      Left why -> Left (UnsupportedShape why)
      Right methods -> Right methods

-- | Pair-specific resume MethodInfo: the RETURN_POINT info is built
-- from the ACTUAL frozen resume descriptor ('resumeInfoDescriptor'),
-- never reconstructed through the generic arity-0 path. Index, name
-- and allocation come from the matched spec; capture repeats the
-- entry closure's; every count is the frozen descriptor's own, with
-- the single incoming result word carried explicitly as the Info
-- factory operand (never a defaulted zero).
--
-- Arity convention, stated once for the f914 pair: the frozen
-- descriptor's @idArity 1@ is carried literally as @miFormalArity@.
-- @idArity@ and @idWords@ are distinct fields of the frozen
-- descriptor; the single incoming result word rides separately per
-- the frozen @idWords@. The spec's saved words must already agree
-- with the frozen descriptor, or emission refuses instead of
-- emitting a half-pinned pair.
pairResumeMethodInfo :: MethodInfo -> ContinueSpec -> Either String MethodInfo
pairResumeMethodInfo entryInfo spec = do
  unless (csSavedW spec == idSavedWords resumeInfoDescriptor)
    (Left ("pair resume emission disagrees with the frozen resume geometry: " ++ csResumeName spec))
  Right MethodInfo
    { miIndex = fromInteger (csResumeIndex spec)
    , miKind = ReturnPoint
    , miName = csResumeName spec
    , miFormalArity = idArity resumeInfoDescriptor
    , miIncomingW = idWords resumeInfoDescriptor
    , miIncomingR = idRefs resumeInfoDescriptor
    , miSavedW = idSavedWords resumeInfoDescriptor
    , miSavedR = idSavedRefs resumeInfoDescriptor
    , miCaptureFullWidth = miCaptureFullWidth entryInfo
    }

-- | Pair-specific continuation emission: entry and resume lower
-- through the existing 'lowerContinue', then the resume method's
-- info is replaced by the pair-specific info built from the frozen
-- descriptor above — the generic arity-0 reconstruction never rides
-- the pair artifact. (The replacement differs from the generic
-- emission in exactly the formal field, which carries the frozen
-- descriptor arity 1 literally; every other count already agrees
-- with the frozen shape.)
-- A shape change in the generic emission — not two methods, or the
-- entry without its placed info — refuses loudly instead of emitting
-- a half-pinned pair.
lowerPairContinue :: CollectionGeometry -> (LM.Identity, Integer, Plan, [MethodInfo]) -> ContinueSpec -> Either String [FinishedMethod]
lowerPairContinue geo entry spec = do
  methods <- lowerContinue geo entry spec
  case methods of
    [entryM, resumeM] -> case fmInfos entryM of
      [entryInfo] -> do
        resumeInfo <- pairResumeMethodInfo entryInfo spec
        Right [entryM, resumeM { fmInfos = [resumeInfo] }]
      _ -> Left ("pair emission without exactly one placed entry info: " ++ csResumeName spec)
    _ -> Left ("pair emission without exactly one entry plus one resume method: " ++ csResumeName spec)

-- | Join one pair module beside the unchanged generic0 path: the same
-- gates as 'assembleCollection' — geometry, hashes, placed entries,
-- per-entry plans, method count/names/bindings, owner, duplicates,
-- tables, entry, CAF join, per-group agreement, finished validation,
-- byte equality — but the per-pair labels, groups and agreement are
-- the authoritative ones (entry plus resume global), never an extra
-- derived index. Shared checks keep their exact messages so the two
-- joins stay reviewably identical; pair-only checks name the pair
-- context.
assemblePairCollection :: AstDoc -> ModuleRequest -> [(LM.Identity, Integer, Integer, Plan, Plan)] -> [FinishedMethod] -> Either String CollectionAssembly
assemblePairCollection doc req pairs methods = do
  geo <- collectionGeometry req
  let docHash = mrDocHash req
      srcHash = mrSrcHash req
  unless (all ((== docHash) . fmDocHash) methods)
    (Left "scaffold method doc_sha256 disagrees with the bound document hash")
  unless (all ((== srcHash) . fmSrcHash) methods)
    (Left "scaffold method source_sha256 disagrees with the bound source hash")
  placed <- collectEntryMethods doc req
  mapM_ (checkPairPlacedPlan docHash srcHash (binaryOwner (mrUnit req) (mrModule req))) placed
  adapted <- mapM (adaptPairPlaced doc geo req placed pairs) placed
  let freshMethods = concat adapted
      expectNames = concatMap (pairExpectedMethods pairs) (cgMethods geo)
      expectBindings = concatMap (pairExpectedBindings pairs) (cgMethods geo)
  unless (length methods == length expectNames)
    (Left "collection expects one entry method per placed binding plus one resume method per pair")
  unless (map fmName methods == expectNames)
    (Left "collection methods are not the placed entry labels in module-global order")
  mapM_ (checkPairMethodOwner (cgOwner geo)) methods
  unless (map fmBinding methods == expectBindings)
    (Left "collection bindings disagree with the placed methods")
  pairCheckDuplicateDecls methods
  pairCheckCollectionTables geo
  pairCheckCollectionEntry geo
  caf <- pairJoinCollectionCaf geo methods
  grouped <- pairGroupMethods pairs (cgMethods geo) methods
  mapM_ (checkPairPlacedMethod doc geo placed pairs) grouped
  let provided = map cmBinding (cgMethods geo)
      labelMap = [(cmBinding cm, l) | cm <- cgMethods geo, l <- pairMethodLabels pairs cm]
  spineScopes <- requestSpineScopes doc (nubIdentities (map fmBinding methods))
  validateRequestFinishedMethodsWithScopes req provided labelMap spineScopes methods
  unless (freshMethods == methods)
    (Left "collection methods are not the adaptation of the bound entry plans")
  pure (CollectionAssembly (cgOwner geo) docHash srcHash geo methods caf)

-- | Authoritative per-binding method labels: the entry global, plus
-- the resume global for pair bindings.
pairMethodLabels :: [(LM.Identity, Integer, Integer, Plan, Plan)] -> CollectionMethod -> [Integer]
pairMethodLabels pairs cm = cmLabel cm : [r | (i, _, r, _, _) <- pairs, i == cmBinding cm]

-- | Expected method names in module-global order for one placement.
pairExpectedMethods :: [(LM.Identity, Integer, Integer, Plan, Plan)] -> CollectionMethod -> [String]
pairExpectedMethods pairs cm = ["b" ++ show l | l <- pairMethodLabels pairs cm]

-- | Expected method bindings for one placement.
pairExpectedBindings :: [(LM.Identity, Integer, Integer, Plan, Plan)] -> CollectionMethod -> [LM.Identity]
pairExpectedBindings pairs cm = replicate (length (pairMethodLabels pairs cm)) (cmBinding cm)

-- | Split the joined methods by placement: one entry method per
-- placed binding plus one resume method per pair.
pairGroupMethods :: [(LM.Identity, Integer, Integer, Plan, Plan)] -> [CollectionMethod] -> [FinishedMethod] -> Either String [(CollectionMethod, [FinishedMethod])]
pairGroupMethods _ [] [] = Right []
pairGroupMethods pairs (cm : cms) ms = do
  let want = length (pairMethodLabels pairs cm)
      (mine, rest) = splitAt want ms
  unless (length mine == want)
    (Left ("collection methods do not split into one entry method per placed binding plus one resume method per pair: " ++ LM.prettyIdentity (cmBinding cm)))
  more <- pairGroupMethods pairs cms rest
  Right ((cm, mine) : more)
pairGroupMethods _ _ _ =
  Left "collection methods do not split into one entry method per placed binding plus one resume method per pair"

-- | Every bound entry plan agrees with the request it rides: its own
-- method ref names the collection owner, and its hashes bind the
-- bound document.
checkPairPlacedPlan :: String -> String -> String -> (LM.Identity, Integer, Maybe Plan, [MethodInfo]) -> Either String ()
checkPairPlacedPlan docHash srcHash owner (_, _, mplan, _) = case mplan of
  -- As on the generic path: the REF alternative's pins live at entry
  -- collection, validation, lowering and assembly re-derivation, so
  -- there is no plan owner or hash to check here.
  Nothing -> pure ()
  Just plan -> do
    unless (mOwner (pMethod plan) == owner)
      (Left ("collection entry plan owner disagrees with the module owner: " ++ mOwner (pMethod plan)))
    unless (pDocHash plan == docHash && pSrcHash plan == srcHash)
      (Left "collection entry plan hashes differ from the request")

-- | Every joined method lives under the collection owner.
checkPairMethodOwner :: String -> FinishedMethod -> Either String ()
checkPairMethodOwner owner m =
  unless (fmOwner m == owner)
    (Left ("foreign method owner: " ++ fmOwner m))

-- | Generic tail fallback for the pair assembly: adapt a plan-less,
-- non-pair, non-family entry through the reference lane. Scope declines
-- and join contradictions keep their exact messages; behavior is
-- identical to the former inline dispatch. Factored out so the dense
-- 'adaptPairPlaced' dispatch stays under the pattern-checker model cap.
adaptPairTailFallback :: AstDoc -> ModuleRequest -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, [MethodInfo]) -> Either String [FinishedMethod]
adaptPairTailFallback doc req placed (ident, label, infos) =
  case refAdaptEntry doc req [(i, l, inss) | (i, l, _, inss) <- placed] (ident, label, infos) of
    Left (RefScopeDecline msg) -> Left ("pair assembly REF re-derivation scope-declines: " ++ msg)
    Left (RefJoinContradiction msg) -> Left ("pair assembly REF re-derivation contradicts: " ++ msg)
    Right m -> Right [m]

-- | Imported word-call CAF family lane of the pair assembly: a plan-less
-- entry whose body matches the source-proven family re-derives through
-- its own checked lowering, never through the generic tail fallback,
-- which stays strict for its own lane.
rederivePairFamilyTail :: AstDoc -> ModuleRequest -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, [MethodInfo]) -> Either String [FinishedMethod]
rederivePairFamilyTail doc req placed (ident, label, infos) =
  case [a | a <- mrBodyAlts req, rbaIdent a == ident, boxedWordCallShape doc ident] of
    [familyAlt] -> case lowerBoxedWordCallMethods doc req familyAlt of
      Right ms -> Right ms
      Left why -> Left ("pair assembly REF re-derivation contradicts: " ++ why)
    _ -> adaptPairTailFallback doc req placed (ident, label, infos)

-- | Owned re-derivation lanes of the pair assembly: the exact raise#
-- worker through its checked lowering, then an owned terminal-forward
-- entry through its checked lowering, before the family/tail fallback.
-- Order and refusal messages match the former inline dispatch exactly.
rederivePairOwnedTail :: AstDoc -> ModuleRequest -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> (LM.Identity, Integer, [MethodInfo]) -> Either String [FinishedMethod]
rederivePairOwnedTail doc req placed (ident, label, infos) =
  case [a | a <- mrBodyAlts req, rbaIdent a == ident, raiseTailShape doc ident] of
    [raiseAlt] -> case lowerRaiseTailMethod doc req raiseAlt of
      Right m -> Right [m]
      Left why -> Left ("pair assembly REF re-derivation contradicts: " ++ why)
    _ -> case [a | a <- mrBodyAlts req, rbaIdent a == ident, terminalForwardShape doc ident] of
      [fwdAlt] -> case lowerTerminalForwardMethod doc req fwdAlt of
        Right m -> Right [m]
        Left why -> Left ("pair assembly terminal forward re-derivation contradicts: " ++ why)
      _ -> rederivePairFamilyTail doc req placed (ident, label, infos)

-- | Re-adapt every placed entry: pair bindings through the pair
-- guard and the existing emission, every other entry through the
-- pure adapter (tail transfers refuse there with their own v1.5 seam
-- named, exactly like the generic lowering).
adaptPairPlaced :: AstDoc -> CollectionGeometry -> ModuleRequest -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [(LM.Identity, Integer, Integer, Plan, Plan)] -> (LM.Identity, Integer, Maybe Plan, [MethodInfo]) -> Either String [FinishedMethod]
adaptPairPlaced doc geo req placed pairs entry@(ident, label, mplan, infos) =
  case [b | b@(i, _, _, _, _) <- pairs, i == ident] of
    -- Pair bindings always carry their twin plans: selection admitted
    -- them through the scalar bridge, so a plan-less pair entry
    -- contradicts the selection and refuses here.
    [(_, _, r, entryHalf, resumeHalf)] -> case entry of
      (_, _, Nothing, _) -> Left ("collection pair binding without an embedded entry plan: " ++ LM.prettyIdentity ident)
      (ident_, label_, Just plan_, infos_) -> case matchPairContinuation doc geo placed (ident_, label_, r, entryHalf, resumeHalf) infos_ of
        Left why -> Left why
        Right spec -> lowerPairContinue geo (ident_, label_, plan_, infos_) spec
    _ -> case mplan of
      Just plan | any isFrameOp (pCode plan) -> continueOrRefuse doc geo placed (ident, label, plan, infos)
      Just plan -> (: []) <$> adaptPureBody ident label infos plan
      -- A plan-less non-pair entry re-derives through the REF lane,
      -- exactly as on the generic path; the pair assembly's final
      -- equality compares it against the supplied method. The
      -- imported word-call CAF family re-derives through its own
      -- source-proven lowering instead, never through the generic
      -- tail fallback, which stays strict for its own lane.
      -- A plan-less non-pair entry re-derives through its own lane
      -- first (raise worker, then terminal forward) and then the
      -- family/tail fallback; see 'rederivePairOwnedTail', which keeps
      -- the order and refusal messages of the former inline dispatch.
      Nothing -> rederivePairOwnedTail doc req placed (ident, label, infos)

-- | No two joined methods declare the same (owner, index) info.
pairCheckDuplicateDecls :: [FinishedMethod] -> Either String ()
pairCheckDuplicateDecls methods = do
  let decls = [(fmOwner m, miIndex info) | m <- methods, info <- fmInfos m]
  unless (hasNoDupsOn id decls)
    (Left "scaffold carries a duplicate (owner,index) info declaration")

-- | Table placement for the pair join: every table carries distinct
-- full identities, and the erased @void#@ value is admitted in
-- neither the imports nor the statics table.
pairCheckCollectionTables :: CollectionGeometry -> Either String ()
pairCheckCollectionTables geo = do
  mapM_ distinctTable [("imports", cgImports geo), ("statics", cgStatics geo), ("data bindings", cgData geo)]
  unless (voidIdentity `notElem` cgImports geo)
    (Left "collection imports table carries the erased void#")
  unless (voidIdentity `notElem` cgStatics geo)
    (Left "collection statics table carries the erased void#")
  where
    distinctTable (what, ids) =
      unless (hasNoDupsOn LM.identityKey ids)
        (Left ("collection " ++ what ++ " table is not distinct full identities"))

-- | Entry placement: the recorded entry label resolves to exactly one
-- placed method label.
pairCheckCollectionEntry :: CollectionGeometry -> Either String ()
pairCheckCollectionEntry geo =
  unless (cgEntryLabel geo `elem` map cmLabel (cgMethods geo))
    (Left "collection entry label is not a placed method label")

-- | Pair collections retain every checked own-CAF registration.
pairJoinCollectionCaf :: CollectionGeometry -> [FinishedMethod] -> Either String [(LM.Identity, Int, Int)]
pairJoinCollectionCaf geo = joinCafRegistrations (cgStatics geo)

-- | One placed method agrees with its geometry: single dispatched
-- entries carry exactly one info with placement geometry, while pair
-- bindings carry the entry method plus the DISTINCT resume method
-- under the authoritative resume label.
checkPairPlacedMethod :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [(LM.Identity, Integer, Integer, Plan, Plan)] -> (CollectionMethod, [FinishedMethod]) -> Either String ()
checkPairPlacedMethod doc geo placed pairs (cm, ms) = do
  entry <- case [e | e@(i, _, _, _) <- placed, i == cmBinding cm] of
    [e] -> Right e
    _ -> Left ("collection placement without exactly one placed entry: " ++ LM.prettyIdentity (cmBinding cm))
  case ms of
    [m] -> checkPairSingleMethod cm (cmBinding cm `elem` cgStatics geo) m
    -- A plan-less REF entry is single-method by construction; a
    -- continuation pair for it contradicts the lane.
    [entryM, resumeM] -> case entry of
      (_, _, Nothing, _) -> Left ("collection pair binding without an embedded entry plan: " ++ LM.prettyIdentity (cmBinding cm))
      (ident, label, Just plan, infos) -> checkPairAgreement doc geo placed pairs cm (cmBinding cm `elem` cgStatics geo) (ident, label, plan, infos) entryM resumeM
    _ -> Left ("collection placement without one entry method or one entry/resume pair: " ++ LM.prettyIdentity (cmBinding cm))

-- | Per-method pair agreement for a single dispatched entry method:
-- exactly one info with placement geometry; a lone resume info
-- refuses here (it dispatches as its own method, joined through the
-- pair below).
checkPairSingleMethod :: CollectionMethod -> Bool -> FinishedMethod -> Either String ()
checkPairSingleMethod cm isCaf m = do
  let ctx = "collection." ++ fmName m
      methodGeo = cmGeometry cm
  unless (fmDescriptor m == planDescriptor)
    (Left ("method descriptor disagrees at " ++ ctx))
  case fmInfos m of
    [single] -> do
      when (miKind single == ReturnPoint)
        (Left ("info kind is a frame resume at " ++ ctx ++ ": resume methods dispatch through their continuation pair"))
      checkPairSingleInfo cm isCaf methodGeo ctx single
    _ -> Left ("method does not declare exactly one entry info at " ++ ctx)

-- | One placed entry info agrees with its geometry: the index is the
-- module-global label, kind, formal arity and incoming counts replay
-- the placement, and saved counts and capture replay the seam pins.
-- A THUNK off the static cell, or a non-THUNK on it, refuses at the
-- cell join.
checkPairSingleInfo :: CollectionMethod -> Bool -> BankGeometry -> String -> MethodInfo -> Either String ()
checkPairSingleInfo cm isCaf methodGeo ctx info = do
  unless (miIndex info == fromInteger (cmLabel cm))
    (Left ("info index disagrees at " ++ ctx))
  unless (miKind info == cmKind cm)
    (Left ("info kind disagrees at " ++ ctx))
  unless (miFormalArity info == bgFormalArity methodGeo)
    (Left ("info arity disagrees at " ++ ctx))
  unless (miIncomingW info == bgIncomingW methodGeo && miIncomingR info == bgIncomingR methodGeo)
    (Left ("info incoming counts disagree at " ++ ctx))
  unless (miSavedW info == bgSavedW methodGeo && miSavedR info == bgSavedR methodGeo)
    (Left ("info saved counts disagree at " ++ ctx ++ ": explicit stacks join on the v1.11 frame seam"))
  unless (miCaptureFullWidth info == bgCaptureFullWidth methodGeo)
    (Left ("info capture disagrees at " ++ ctx))
  unless ((miKind info == Thunk) == isCaf)
    (Left ("thunk placement disagrees with the static cell join at " ++ ctx))

-- | Pair agreement for one continuation: the entry method declares
-- the placed FUNCTION info under the authoritative entry label, and
-- the resume method — a DISTINCT dispatchable method under the
-- authoritative resume label — declares the RETURN_POINT resume info
-- whose geometry (one incoming result word, saved counts from the
-- entry's own pushes, zero arity, the entry's capture width) the
-- shared guard pins. The re-run guard proves the ACTUAL
-- native-resolved pair again at the join, and the placed entry plan
-- must be the admitted half itself, so a forged request cannot
-- smuggle a different body into the assembly.
checkPairAgreement :: AstDoc -> CollectionGeometry -> [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> [(LM.Identity, Integer, Integer, Plan, Plan)] -> CollectionMethod -> Bool -> (LM.Identity, Integer, Plan, [MethodInfo]) -> FinishedMethod -> FinishedMethod -> Either String ()
checkPairAgreement doc geo placed pairs cm isCaf (ident, _, plan, infos) entryM resumeM = do
  let ctx = "collection." ++ fmName entryM ++ "+" ++ fmName resumeM
      methodGeo = cmGeometry cm
  (entryGlobal, resumeGlobal, entryHalf, resumeHalf) <- case [(e, r, eh, rh) | (i, e, r, eh, rh) <- pairs, i == cmBinding cm] of
    [(e, r, eh, rh)] -> Right (e, r, eh, rh)
    _ -> Left ("collection pair placement without exactly one authoritative pair: " ++ LM.prettyIdentity (cmBinding cm))
  unless (entryGlobal == cmLabel cm)
    (Left ("pair entry label disagrees with the authoritative placement at " ++ ctx))
  unless (plan == entryHalf)
    (Left ("placed entry plan differs from the admitted pair half at " ++ ctx))
  spec <- case matchPairContinuation doc geo placed (ident, entryGlobal, resumeGlobal, entryHalf, resumeHalf) infos of
    Right s -> Right s
    Left err -> Left ("collection resume pair without a matched continuation at " ++ ctx ++ ": " ++ err)
  unless (csResumeIndex spec == resumeGlobal)
    (Left ("resume index disagrees with the allocated continuation label at " ++ ctx))
  unless (fmDescriptor entryM == planDescriptor)
    (Left ("entry method descriptor disagrees at " ++ ctx))
  unless (fmBinding entryM == cmBinding cm)
    (Left ("entry method binding disagrees at " ++ ctx))
  entryInfo <- case fmInfos entryM of
    [single] -> Right single
    _ -> Left ("entry method does not declare exactly one info at " ++ ctx)
  when (miKind entryInfo == ReturnPoint)
    (Left ("entry info kind is a frame resume at " ++ ctx))
  checkPairSingleInfo cm isCaf methodGeo ctx entryInfo
  unless (fmDescriptor resumeM == planDescriptor)
    (Left ("resume method descriptor disagrees at " ++ ctx))
  unless (fmBinding resumeM == cmBinding cm)
    (Left ("resume method binding disagrees at " ++ ctx))
  unless (fmName resumeM == "b" ++ show resumeGlobal)
    (Left ("resume method is not the allocated module-global label at " ++ ctx))
  case fmInfos resumeM of
    [resumeInfo] -> checkPairResumeInfo spec entryInfo resumeInfo ctx
    _ -> Left ("resume method does not declare exactly one info at " ++ ctx)

-- | Resume agreement for one continuation pair: the second info is
-- the authoritative RETURN_POINT resume with exactly the frozen
-- resume geometry (formal 1 carried literally from the frozen
-- descriptor, one incoming result word carrying the factory 1
-- explicitly, one saved word, no refs, the entry's capture width).
-- The arity demand is the frozen descriptor's own @idArity@ (see
-- 'pairResumeMethodInfo' for the one stated convention); the
-- incoming and saved counts are the frozen descriptor's own, never
-- a defaulted zero or a relaxed bound.
checkPairResumeInfo :: ContinueSpec -> MethodInfo -> MethodInfo -> String -> Either String ()
checkPairResumeInfo spec entryInfo info ctx = do
  unless (miKind info == ReturnPoint)
    (Left ("resume info kind is not a frame resume at " ++ ctx))
  unless (miIndex info == fromInteger (csResumeIndex spec))
    (Left ("resume info index disagrees at " ++ ctx))
  unless (miName info == csResumeName spec)
    (Left ("resume info name disagrees at " ++ ctx))
  unless (miFormalArity info == idArity resumeInfoDescriptor)
    (Left ("resume info arity disagrees at " ++ ctx))
  unless (miIncomingW info == idWords resumeInfoDescriptor && miIncomingR info == idRefs resumeInfoDescriptor)
    (Left ("resume info incoming counts disagree at " ++ ctx))
  unless (miSavedW info == idSavedWords resumeInfoDescriptor && miSavedR info == idSavedRefs resumeInfoDescriptor)
    (Left ("resume info saved counts disagree at " ++ ctx))
  unless (miCaptureFullWidth info == miCaptureFullWidth entryInfo)
    (Left ("resume info capture disagrees at " ++ ctx))

-- | Join through the existing 'assembleCollection': the bound
-- document, the validated request it was derived from, and the
-- methods lowered from its own placed plans. A CAF or entry scope
-- gap declines with its kind named; anything else (a re-adaptation
-- mismatch, a table or hash disagreement) contradicts the join
-- inputs themselves.
assemblyFromJoin :: AstDoc -> CollectionGeometry -> ModuleRequest -> [FinishedMethod] -> Either EnvelopeRefusal CollectionAssembly
assemblyFromJoin doc geo req methods = case assembleCollection doc geo req methods of
  Left why -> Left (assemblyRefusal why)
  Right casm -> Right casm

-- | Refusal taxonomy for the collection join: the join's own CAF and
-- entry scope gaps decline, every other disagreement is a
-- self-contradiction.
assemblyRefusal :: String -> EnvelopeRefusal
assemblyRefusal why
  | "is not exactly one static-bound method" `isInfixOf` why =
      UnsupportedShape ("envelope collection CAF join is outside the producer scope: " ++ why)
  | "is not a placed method label" `isInfixOf` why =
      UnsupportedShape ("envelope collection entry is outside the producer scope: " ++ why)
  | otherwise =
      InvalidDocument ("envelope collection assembly disagrees with itself: " ++ why)

-- | Declared spell of one formal: voids erase to the @"void"@
-- marker the bank mapping counts toward the arity with no physical
-- traffic; any other formal carries exactly one representation.
formalSpell :: LM.Identity -> AstBinder -> Either String String
formalSpell ident binder = case binderReps binder of
  [] -> Right "void"
  [rep] -> Right (repSpelling rep)
  _ -> Left ("envelope native route formal without exactly one representation: " ++ LM.identityKey ident)

-- | Prove the selection banks from the declared formals through the
-- collection seam's own bank mapping (single source of truth: one
-- spell is probed per formal position, never reclassified here). At
-- most two formals, every one on the word bank: the fixed pair every
-- projector pins. Anything else — a third formal, a reference or
-- erased formal, an unknown spell — is well-formed but outside the
-- route scope and refuses with its spell named.
nativeBanks :: LM.Identity -> [String] -> Either String (Integer, Integer)
nativeBanks ident spells = do
  unless (length spells <= 2)
    (Left ("envelope native route selection needs at most two formals: " ++ LM.prettyIdentity ident))
  mapM_ (requireWordBank ident) spells
  Right (0, 1)
  where
    requireWordBank ctx spell = case nativeBankGeometry ctx [spell] of
      Right geo
        | bgFormalArity geo == 1 && bgIncomingW geo == 1 && bgIncomingR geo == 0 -> Right ()
      _ -> Left ("envelope native route formal without a word bank: " ++ spell ++ " (" ++ LM.prettyIdentity ctx ++ ")")

-- | The checked mechanical envelope consumer for the generic
-- collection join: the manifest rows are read off the admitted
-- document and the validated request — code rows take kind, label,
-- arity and representation lists from the binder and closure
-- records (CAF rows carry no result reps) with references from the
-- request's own validated binding rows; string items are address
-- rows with the validated bytes; constructor right-hand sides are
-- static rows; imports ride the request's validated import rows;
-- statics ride the joined statics table with the envelope
-- statics-plan kinds; constructors and static definitions ride the
-- validated request tables. The whole-program entry is the
-- request's recorded ProgramEntry: the exact compiler-recorded
-- identity plus its declaring module — no binding-name guess, no
-- cached entry. Every agreement the join already pins is re-pinned
-- here (hashes, import identities, the entry method and the
-- static-definition coverage), and any disagreement refuses as a
-- self-contradiction: the consumer invents nothing and re-lowers
-- nothing.
-- | Source-proven spine scopes for the envelope seam: one record per
-- sequencing-spine body alternative, derived from the AST, liveness
-- and placed infos only. Non-spine modules yield @[]@ (the key is
-- then omitted from the wire). A derivation failure on a
-- spine-shaped alternative contradicts the placed envelope itself.
deriveSpineScopes :: AstDoc -> [RefBodyAlt] -> Either EnvelopeRefusal [SpineMethodScope]
deriveSpineScopes doc alts =
  case mapM one alts of
    Right scopess -> Right (concat scopess)
    Left why -> Left (InvalidDocument ("envelope spine scope disagrees with its placed info: " ++ why))
  where
    -- Parked suspension bindings derive their scopes from the same
    -- source proof the emitter uses (never the sequencing family);
    -- every other alternative keeps the exact previous behavior.
    one alt
      | parkedInputShape doc (rbaIdent alt) =
          case parkedSpineScopes doc (rbaIdent alt) (rbaLabel alt) of
            Right scopes -> Right scopes
            Left why -> Left why
      | schedSeqShape doc (rbaIdent alt) =
          case caseSpineScopes doc (rbaIdent alt) of
            Right scopes -> Right scopes
            Left why -> Left why
      | otherwise = Right []

-- | The envelope-carried parked private-function rows: the
-- source-derived sat-action row per parked binding that owns one,
-- assembled here (never attached by the producer), so every
-- envelope path joins the same record the scope derivation proves.
deriveParkedLocalRows :: AstDoc -> [RefBodyAlt] -> Either EnvelopeRefusal [LocalFunctionInfo]
deriveParkedLocalRows doc alts =
  case mapM one [a | a <- alts, parkedInputShape doc (rbaIdent a)] of
    Right rowss -> Right (concat rowss)
    Left why -> Left (InvalidDocument ("envelope parked row disagrees with its placed info: " ++ why))
  where
    one alt = case parkedPrivateFunctionRows doc (rbaIdent alt) (rbaLabel alt) of
      Right rows -> Right rows
      Left why -> Left why

buildCollectionEnvelope :: AstDoc -> ModuleRequest -> CollectionAssembly -> [(LM.Identity, Integer)] -> [(LM.Identity, [Integer], [Integer])] -> Either EnvelopeRefusal Envelope
buildCollectionEnvelope doc req casm captured groups = do
  classified <- unsupported (classifyItems doc)
  exts <- unsupported (extDeclOf doc)
  ctors <- buildCtors doc
  entry <- case mrProgramEntry req of
    Just recorded -> Right recorded
    Nothing -> Left (InvalidDocument "envelope collection entry is missing from the validated request")
  unless (not (null (peDeclaringModule entry)))
    (Left (InvalidDocument "envelope collection entry declaring module is empty"))
  let geo = cAsmGeometry casm
      methods = cAsmMethods casm
      entryId = peWorker entry
      entryLabel = cgEntryLabel geo
  unless (cAsmDocHash casm == mrDocHash req && cAsmSrcHash casm == mrSrcHash req)
    (Left (InvalidDocument "envelope collection assembly hashes disagree with the validated request"))
  unless (map LM.importId (mrImports req) == cgImports geo)
    (Left (InvalidDocument "envelope collection imports disagree with the validated request"))
  case [m | m <- methods, fmName m == "b" ++ show entryLabel, fmBinding m == entryId] of
    [_] -> Right ()
    _ -> Left (InvalidDocument "envelope collection entry does not resolve to exactly one method")
  bindings <- collectionBindings doc classified req ctors exts
  defs <- collectionDefs classified req
  let staticRows =
        [LM.StaticEntry ident (collectionStaticKindOf classified doc ident) | ident <- cgStatics geo]
  bodyLiterals <- invalid (deriveBodyLiterals doc req)
  spineScopes <- deriveSpineScopes doc (mrBodyAlts req)
  parkedRows <- deriveParkedLocalRows doc (mrBodyAlts req)
  Right (Envelope (astUnit doc) (astModule doc) (cgOwner geo) (mrDocHash req) (mrSrcHash req) (concatMap bodyAltPrivateInfos (mrBodyAlts req)) (concatMap bodyAltLexicalInfos (mrBodyAlts req)) (concatMap bodyAltLocalFunctionInfos (mrBodyAlts req) ++ parkedRows) (concatMap bodyAltAlgebraicInfos (mrBodyAlts req)) bodyLiterals methods
    (cgImports geo) (cgStatics geo) (cgData geo)
    entryId (peDeclaringModule entry) entryLabel bindings (runtimeImportRows req) staticRows ctors defs spineScopes captured groups)

-- | Manifest binding rows for the generic collection join, in
-- document order. String items are address rows with the validated
-- bytes; constructor right-hand sides are static rows resolving
-- through the static definition table; code rows take kind, label,
-- arity and representation lists from the binder and closure records
-- with references from the request's own validated binding rows
-- (the request backend's cross-reference computation, never a second
-- rule here). The label is the request-recorded module-global
-- label. A row disagreeing with its request row contradicts the
-- validated request itself.
collectionBindings :: AstDoc -> [DocBinding] -> ModuleRequest -> [LM.Constructor] -> [(LM.Identity, Integer, [String])] -> Either EnvelopeRefusal [LM.Binding]
collectionBindings doc classified req ctors extDecl = mapM row classified
  where
    addrIds = [ident | DocString ident _ <- classified]
    ctorIds = map LM.ctorId ctors
    -- One hoisted key pool serves every static-row constructor probe
    -- (See Note [B3 Envelope Set Pools]).
    ctorKeySet = Set.fromList (map LM.identityKey ctorIds)
    bindingIds = map docIdent classified
    importIds = [ident | (ident, _, _) <- extDecl]
    row binding = case binding of
      DocString ident bytes -> Right (LM.Binding
        { LM.bindingId = ident
        , LM.bindingRefs = []
        , LM.bindingKind = LM.KindAddr
        , LM.bindingLabel = Nothing
        , LM.bindingArity = Nothing
        , LM.bindingArgReps = Nothing
        , LM.bindingResultReps = Nothing
        , LM.bindingBytes = Just bytes
        , LM.bindingRefusal = Nothing
        })
      DocStatic ident con args -> do
        conIdent <- case ctorRef con of
          Left why -> Left (InvalidDocument why)
          Right found -> Right found
        unless (Set.member (LM.identityKey conIdent) ctorKeySet)
          (Left (InvalidDocument ("envelope collection static definition names an undeclared constructor: "
            ++ LM.identityKey conIdent)))
        staticArgs <- case staticFpArgs ctors conIdent (\n arg -> staticArgOf doc ident conIdent n addrIds ctorIds bindingIds importIds arg) args of
          Left why -> Left (InvalidDocument why)
          Right found -> Right found
        let refs = nubIdentities (conIdent : [arg | LM.ArgStatic arg _ <- staticArgs])
        mapM_ requireTop refs
        Right (LM.Binding
          { LM.bindingId = ident
          , LM.bindingRefs = refs
          , LM.bindingKind = LM.KindStatic
          , LM.bindingLabel = Nothing
          , LM.bindingArity = Nothing
          , LM.bindingArgReps = Nothing
          , LM.bindingResultReps = Nothing
          , LM.bindingBytes = Nothing
          , LM.bindingRefusal = Nothing
          })
      DocCode ident update formals resultReps body -> do
        request <- case [b | b <- mrBindings req, mbId b == ident] of
          [b] -> Right b
          _ -> Left (InvalidDocument ("envelope collection binding is not exactly one request row: "
            ++ LM.identityKey ident))
        label <- case mbLabel request of
          Just placed -> Right placed
          Nothing -> Left (InvalidDocument ("envelope collection binding without a module-global label: "
            ++ LM.identityKey ident))
        let runtimeIds = bindingIds ++ map LM.importId (mrImports req) ++ map LM.staticEntryId (mrStatics req)
            runtimeKeys = Set.fromList (map LM.identityKey runtimeIds)
            refs = nubIdentities (mbRefs request ++ [r | r <- caseGlobalRefs body, Set.member (LM.identityKey r) runtimeKeys, r /= voidIdentity])
        case (update, formals, mbKind request) of
          ("updatable", [], LM.KindCaf) -> Right (LM.Binding
            { LM.bindingId = ident
            , LM.bindingRefs = refs
            , LM.bindingKind = LM.KindCaf
            , LM.bindingLabel = Just (fromInteger label)
            , LM.bindingArity = Nothing
            , LM.bindingArgReps = Nothing
            , LM.bindingResultReps = Nothing
            , LM.bindingBytes = Nothing
            , LM.bindingRefusal = Nothing
            })
          ("reentrant", _ : _, LM.KindFunction) -> do
            spells <- case formalReps ident formals of
              Left why -> Left (UnsupportedShape why)
              Right found -> Right found
            Right (LM.Binding
              { LM.bindingId = ident
              , LM.bindingRefs = refs
              , LM.bindingKind = LM.KindFunction
              , LM.bindingLabel = Just (fromInteger label)
              , LM.bindingArity = Just (length formals)
              , LM.bindingArgReps = Just spells
              , LM.bindingResultReps = Just resultReps
              , LM.bindingBytes = Nothing
              , LM.bindingRefusal = Nothing
              })
          _ -> Left (InvalidDocument ("envelope collection closure kind disagrees with the validated request: "
            ++ LM.identityKey ident))
    requireTop ref =
      unless (not (null (LM.identUnit ref)) && not (null (LM.identModule ref)))
        (Left (InvalidDocument ("envelope collection reference without enclosing module: "
          ++ LM.prettyIdentity ref)))

-- | Static definitions for the generic collection join: the
-- validated request's own static definitions, checked to cover
-- exactly the document's constructor right-hand sides.
collectionDefs :: [DocBinding] -> ModuleRequest -> Either EnvelopeRefusal [LM.StaticDef]
collectionDefs classified req = do
  let defs = mrStaticDefs req
      statics = [ident | DocStatic ident _ _ <- classified]
  unless (length defs == length statics)
    (Left (InvalidDocument "envelope collection static definitions disagree with the document"))
  mapM_ requireDef statics
  pure defs
  where
    requireDef ident = case [d | d <- mrStaticDefs req, LM.staticDefId d == ident] of
      [_] -> Right ()
      _ -> Left (InvalidDocument ("envelope collection static definition is not exactly one request row: "
        ++ LM.identityKey ident))

-- | The exact Hello join, unchanged: the bound lowering plus the
-- assembly (which resolves the tables internally and re-lowers the
-- bound document at its binding gate), the unit/module header, the
-- whole-program entry and the manifest build. Byte-identical for
-- every document the exact path ever admitted.
helloEnvelope :: String -> String -> AstDoc -> Either EnvelopeRefusal Envelope
helloEnvelope docHash srcHash doc = do
  methods <- unsupported (lowerHelloTailCalls docHash srcHash doc expectedImports expectedStatics)
  asm <- invalid (assembleModule docHash srcHash doc expectedImports expectedStatics methods)
  unless (astUnit doc == "main" && astModule doc == "Main")
    (Left (UnsupportedShape "envelope expects unit main module Main"))
  entryId <- unsupported (resolveEntry methods)
  entryLabel <- unsupported (resolveEntryLabel methods entryId)
  buildEnvelope doc docHash srcHash asm methods entryId entryLabel

-- | A 64-character lowercase hex digest assertion.
checkLowerHex :: String -> String -> Either String ()
checkLowerHex ctx text =
  unless (length text == 64 && all isLowerHex text)
    (Left (ctx ++ " is not 64 lowercase hex"))
  where
    isLowerHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | The whole-program entry is the single @:Main.main@ method
-- binding; libraries (no such binding) and ambiguity refuse.
resolveEntry :: [FinishedMethod] -> Either String LM.Identity
resolveEntry methods =
  case [binding | binding <- map fmBinding methods
                , LM.identModule binding == ":Main"
                , LM.identName binding == "main"] of
    [one] -> Right one
    _ -> Left "envelope entry is not exactly one :Main.main method binding"

-- | The entry label is the entry's method position in @b0@..@b4@
-- order, read off the methods, never hardcoded.
resolveEntryLabel :: [FinishedMethod] -> LM.Identity -> Either String Integer
resolveEntryLabel methods entryId =
  case [label | (label, binding) <- zip [0 :: Integer ..] (map fmBinding methods)
              , binding == entryId] of
    [label] -> Right label
    _ -> Left "envelope entry does not resolve to exactly one method label"

-- | One classified top-level item in document order: a string item
-- with its bytes, a closure with its update flag, formals, declared
-- result spellings and body, or a constructor right-hand side with
-- its constructor reference and arguments.
data DocBinding
  = DocString LM.Identity String
  | DocCode LM.Identity String [AstBinder] [String] AstExpr
  | DocStatic LM.Identity AstIdent [AstArg]
  deriving (Eq, Show)

-- | Classify every top-level item. Every binding of every bind
-- group classifies on its own: GHC worker/worker splits and
-- recursive groups bind several binders in one group, and each
-- binder takes the same rule a singleton would. Recursive groups
-- are admitted only per binding for reentrant closures with
-- formals (or static constructor right-hand sides, which the
-- Linker holder protocol owns); a recursive group carrying any
-- other binding stays outside the producer scope. Their bound
-- source semantics stay in 'AstDoc' while this projection records
-- the individual binder and RHS. Strings keep their validated bytes.
-- A missing closure result declaration refuses, while an explicitly
-- empty list means VOID (zero result words) for functions with
-- formals and is retained as such.
-- A dead-end marker never decides classification: a bottoming
-- closure GHC proved never to return (a worker ending in an
-- 'error' call, a lifted bottoming CAF) still executes its body
-- when entered, so it lowers through the same lanes as any other
-- closure with that body shape. The downstream lanes (REF shapes,
-- scalar selection, case lowering) admit or refuse the body on its
-- own shape, fail-closed.
classifyItems :: AstDoc -> Either String [DocBinding]
classifyItems doc = concat <$> mapM classify (astItems doc)
  where
    classify item = case item of
      AstString binder bytes -> do
        (ident, _) <- topIdent binder
        Right [DocString ident bytes]
      AstBindGroup recursive binds -> case binds of
        [] -> Left "envelope refuses an empty bind group"
        _ -> mapM (classifyBind recursive) binds
    classifyBind recursive (AstBind binder rhs) = do
      unless (not recursive || isRecursiveFunction rhs || isRecursiveStatic rhs)
        (Left "envelope recursive group is outside the producer scope")
      (ident, _) <- topIdent binder
      case rhs of
        AstClosure update _ _ args body typeReps _ -> do
          case typeReps of
            Just reps | (update == "reentrant" && not (null args)) || not (null reps) ->
              Right (DocCode ident update args (map repSpelling reps) body)
            _ -> Left ("envelope closure without result representations: "
              ++ LM.identityKey ident)
        AstConRhs _ con args _ -> Right (DocStatic ident con args)
    -- Static constructor SCCs use the existing Linker holder protocol.
    isRecursiveStatic AstConRhs{} = True
    isRecursiveStatic _ = False
    isRecursiveFunction (AstClosure "reentrant" _ _ (_ : _) _ _ _) = True
    isRecursiveFunction _ = False

-- | Full identity plus declared representation spellings for one
-- top-level binder. Only named global value binders can be named in
-- any table.
topIdent :: AstBinder -> Either String (LM.Identity, [String])
topIdent binder = case binderIdent binder of
  AstIdent BindingEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul)
    , not (null name)
    , not (null ns) ->
        Right ( LM.Identity "binding" unit modul name ns
                  (fmap fromInteger ordNum) parent
              , map repSpelling (binderReps binder)
              )
  _ -> Left "envelope top-level binder is not a named global value"

-- | Identity of a reference that must name a table entry: locals
-- (formals and pattern variables) carry no unit or module and
-- refuse, since no table can name them. Constructor references keep
-- the constructor entity; tycon references refuse.
globalRef :: String -> AstIdent -> Either String LM.Identity
globalRef ctx ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "binding" unit modul name ns
          (fmap fromInteger ordNum) parent)
  AstIdent ConstructorEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "constructor" unit modul name ns
          (fmap fromInteger ordNum) parent)
  _ -> Left (ctx ++ " is not a named global binding or constructor")

-- | Constructor identity from a constructor-entity reference.
ctorRef :: AstIdent -> Either String LM.Identity
ctorRef ident = case ident of
  AstIdent ConstructorEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "constructor" unit modul name ns
          (fmap fromInteger ordNum) parent)
  _ -> Left "envelope constructor reference is not a named global constructor"

-- | Per-formal physical representation spellings: a formal with
-- no declared representations is VOID (erased before any machine
-- emission, contributing no word) and is dropped, so the list
-- carries only physical words while the arity stays logical; more
-- than one representation refuses, since the writer replays one
-- word per non-VOID argument.
formalReps :: LM.Identity -> [AstBinder] -> Either String [String]
formalReps ident args = concat <$> mapM one args
  where
    one binder = case binderReps binder of
      [] -> Right []
      [rep] -> Right [repSpelling rep]
      _ -> Left ("envelope formal without exactly one representation: "
        ++ LM.identityKey ident)

-- | Scope key of one identifier: local name, namespace and ordinal.
scopeKey :: AstIdent -> (String, String, Maybe Integer)
scopeKey ident = (identName ident, identNamespace ident, identOrdinal ident)

-- | Declared value representation spellings per top-level identity
-- key: a lifted closure is a lifted value even when it returns a
-- machine word, and an address item is an address value. Result
-- spellings stay with the sibling call table, which answers call
-- agreement; values replay binder spells, with empty meaning VOID.
type RepTable = [(String, [String])]

-- | Assemble the envelope from the admitted document and assembly.
buildEnvelope
  :: AstDoc
  -> String
  -> String
  -> ModuleAssembly
  -> [FinishedMethod]
  -> LM.Identity
  -> Integer
  -> Either EnvelopeRefusal Envelope
buildEnvelope doc docHash srcHash asm methods entryId entryLabel = do
  classified <- unsupported (classifyItems doc)
  exts <- unsupported (extDeclOf doc)
  ctors <- buildCtors doc
  let tops = [(LM.identityKey ident, reps) | (ident, reps) <- topReps classified]
      extTable = [(LM.identityKey ident, reps) | (ident, _, reps) <- exts]
      addrIds = [ident | DocString ident _ <- classified]
      ctorIds = map LM.ctorId ctors
      bindingIds = map docIdent classified
      importIds = [ident | (ident, _, _) <- exts]
  bindings <- unsupported (buildBindings doc ctors addrIds ctorIds bindingIds importIds classified)
  imports <- buildImportRows tops extTable exts (asmImports asm) classified
  defs <- invalid (buildStaticDefs doc classified ctors exts)
  let facts = asmFacts asm
      staticRows =
        [LM.StaticEntry ident (staticKindOf classified doc ident) | ident <- asmStatics asm]
  -- The declaring module is the owning document's module, never a
  -- guess stripped off the entry identity (R26114: OwningDoc.module()
  -- is separate, main-is-other included). Byte-identical on the Hello
  -- join, which admits only unit main / module Main documents.
  entryModule <- case astModule doc of
    [] -> Left (UnsupportedShape "envelope entry declaring module is empty")
    modul -> Right modul
  Right (Envelope (astUnit doc) (astModule doc) (asmOwner asm) docHash srcHash [] [] [] [] [] methods
    (asmImports asm) (asmStatics asm) (sfDataOrder facts)
    entryId entryModule entryLabel bindings imports staticRows ctors defs [] [] [])
  -- The legacy Hello join carries no captured THUNK provenance: its
  -- admission admits only the exact Hello triple and five tail
  -- targets, so Main-assembly shapes never travel this lane (they
  -- take the collection route above). The empty list keeps the wire
  -- byte-identical; a hybrid document reaching the Java consumer
  -- without the field stays under the old entry rules (fail-closed).

-- | Identity of one classified top-level item.
docIdent :: DocBinding -> LM.Identity
docIdent binding = case binding of
  DocString ident _ -> ident
  DocCode ident _ _ _ _ -> ident
  DocStatic ident _ _ -> ident

-- | Manifest statics-plan kind of one assembly static, mirroring
-- @Codegen.staticVal@: address bytes ride @addr@, and an own THUNK
-- cell or an imported nullary thunk rides @caf@. The external case
-- is read only from the exact external declaration in the bound AST;
-- constructor-entity values retain @constructor@ precedence.
staticKindOf :: [DocBinding] -> AstDoc -> LM.Identity -> String
staticKindOf rows doc target =
  case [binding | binding <- rows, docIdent binding == target] of
    [DocString _ _] -> "addr"
    [DocCode _ "updatable" [] _ _] -> "caf"
    [_] -> "binding"
    [] | LM.identEntity target == "constructor" -> "constructor"
      | isNullaryThunk -> "caf"
      | otherwise -> "binding"
    _ -> "binding"
  where
    isNullaryThunk = case
      [ (arity, lf)
      | AstExternal ident arity lf _ _ _ <- astExternals doc
      , globalRef "envelope external" ident == Right target
      ] of
        [(0, "thunk")] -> True
        _ -> False

-- | The collection-only lifted external value extension. Keep the exact
-- Hello consumer and established address/CAF/constructor/binding roles
-- unchanged. A closure row asserts only a uniquely declared lifted binding
-- value, never a callable signature or CAF lifecycle.
collectionStaticKindOf :: [DocBinding] -> AstDoc -> LM.Identity -> String
collectionStaticKindOf rows doc target
  | legacy == "binding", target `notElem` map docIdent rows
  , LM.identEntity target == "binding", LM.identNs target == "v"
  , not (null (LM.identUnit target)), not (null (LM.identModule target))
  , not (null (LM.identName target)), LM.identOrd target == Nothing
  , [(arity,lf,Just [AstRep "lifted"],dead)] <- declarations
  , dead /= Just True, not (arity == 0 && lf == "constructor") = "closure"
  | otherwise = legacy
  where
    legacy = staticKindOf rows doc target
    declarations = [(arity,lf,reps,dead)
      | AstExternal ident arity lf _ reps dead <- astExternals doc
      , globalRef "envelope external" ident == Right target]

-- | Declared binder spellings per top-level identity key: address
-- items denote addresses, closures replay their declared result
-- spellings as values, constructor cells denote lifted references.
topReps :: [DocBinding] -> [(LM.Identity, [String])]
topReps classified = concatMap one classified
  where
    one binding = case binding of
      DocString ident _ -> [(ident, ["addr"])]
      DocCode ident _ _ resultReps _ -> [(ident, resultReps)]
      DocStatic ident _ _ -> [(ident, ["lifted"])]

-- | Most external declarations the envelope scope ever reads at
-- once. The Hello document carries six; anything beyond this bound
-- refuses instead of allocating an unbounded declaration table.
maxExtDecls :: Integer
maxExtDecls = 32

-- | Declared externals with their arities and representation
-- spells. Representation spells are required here because both
-- calls and value uses replay them; a missing declaration refuses.
-- A dead-end marker never decides admission: a bottoming callee
-- GHC proved never to return (such as 'GHC.Internal.Err.error',
-- or a same-program helper the simplifier proved bottoming) is an
-- ordinary callable with proven arity and representations, and
-- calls to it lower through the existing call machinery with those
-- proven facts. Entering such a callee must still execute its
-- body, so the flag is an optimization license, never a scope
-- restriction.
extDeclOf :: AstDoc -> Either String [(LM.Identity, Integer, [String])]
extDeclOf doc = do
  let exts = astExternals doc
  unless (toInteger (length exts) <= maxExtDecls)
    (Left "envelope external declaration table is outside the producer scope")
  mapM convert exts
  where
    convert (AstExternal ident arity _ _ reps _) = do
      ext <- globalRef "envelope external" ident
      case reps of
        Just fields -> Right (ext, arity, map repSpelling fields)
        Nothing -> Left ("envelope external without declared representations: "
          ++ LM.identityKey ext)

-- | Manifest binding rows for all document bindings in document
-- order. Code rows take kind, label, arity and representation lists
-- from the binder and closure records; string items are address
-- rows with the validated bytes; constructor right-hand sides are
-- static rows resolving through the static definition table.
buildBindings
  :: AstDoc
  -> [LM.Constructor]
  -> [LM.Identity]
  -> [LM.Identity]
  -> [LM.Identity]
  -> [LM.Identity]
  -> [DocBinding]
  -> Either String [LM.Binding]
buildBindings doc ctors addrIds ctorIds bindingIds importIds classified = go (0 :: Integer) classified
  where
    go _ [] = Right []
    go label (binding : rest) = case binding of
      DocString ident bytes ->
        (addrRow ident bytes :) <$> go label rest
      DocStatic ident con args -> do
        row <- staticRow ident con args
        (row :) <$> go label rest
      DocCode ident update formals resultReps body -> do
        refs <- closureRefs formals body
        row <- codeRow (toInteger label) ident update formals resultReps refs
        (row :) <$> go (label + 1) rest
    addrRow ident bytes = LM.Binding
      { LM.bindingId = ident
      , LM.bindingRefs = []
      , LM.bindingKind = LM.KindAddr
      , LM.bindingLabel = Nothing
      , LM.bindingArity = Nothing
      , LM.bindingArgReps = Nothing
      , LM.bindingResultReps = Nothing
      , LM.bindingBytes = Just bytes
      , LM.bindingRefusal = Nothing
      }
    staticRow ident con args = do
      conIdent <- ctorRef con
      sargs <- staticFpArgs ctors conIdent (\n arg -> staticArgOf doc ident conIdent n addrIds ctorIds bindingIds importIds arg) args
      let refs = nubIdentities (conIdent : [arg | LM.ArgStatic arg _ <- sargs])
      mapM_ requireTop refs
      Right (LM.Binding
        { LM.bindingId = ident
        , LM.bindingRefs = refs
        , LM.bindingKind = LM.KindStatic
        , LM.bindingLabel = Nothing
        , LM.bindingArity = Nothing
        , LM.bindingArgReps = Nothing
        , LM.bindingResultReps = Nothing
        , LM.bindingBytes = Nothing
        , LM.bindingRefusal = Nothing
        })
    codeRow codeLabel ident update formals resultReps refs =
      case (update, formals) of
        ("updatable", []) -> Right (LM.Binding
          { LM.bindingId = ident
          , LM.bindingRefs = refs
          , LM.bindingKind = LM.KindCaf
          , LM.bindingLabel = Just (fromInteger codeLabel)
          , LM.bindingArity = Nothing
          , LM.bindingArgReps = Nothing
          , LM.bindingResultReps = Nothing
          , LM.bindingBytes = Nothing
          , LM.bindingRefusal = Nothing
          })
        ("reentrant", _ : _) -> do
          spells <- formalReps ident formals
          Right (LM.Binding
            { LM.bindingId = ident
            , LM.bindingRefs = refs
            , LM.bindingKind = LM.KindFunction
            , LM.bindingLabel = Just (fromInteger codeLabel)
            , LM.bindingArity = Just (length formals)
            , LM.bindingArgReps = Just spells
            , LM.bindingResultReps = Just resultReps
            , LM.bindingBytes = Nothing
            , LM.bindingRefusal = Nothing
            })
        _ -> Left ("envelope closure kind is outside the producer scope: "
          ++ LM.identityKey ident)
    requireTop ref =
      unless (not (null (LM.identUnit ref)) && not (null (LM.identModule ref)))
        (Left ("envelope reference without enclosing module: "
          ++ LM.prettyIdentity ref))

-- | All variable identities mentioned by value positions in one
-- admitted tail body: the callee plus the variable spine, minus the
-- erased @void#@ value (the Linker has no zero-width exemption, so
-- the envelope never emits it). Binders are excluded by the caller:
-- they bind, not reference.
closureRefs :: [AstBinder] -> AstExpr -> Either String [LM.Identity]
closureRefs formals body = case body of
  AstApp fun args -> do
    let bound = map (scopeKey . binderIdent) formals
        vars = fun : [var | AstVar var <- args]
        fresh = [var | var <- vars, scopeKey var `notElem` bound]
    nubIdentities . filter (/= voidIdentity) <$> mapM (globalRef "envelope reference") fresh
  _ -> Left "envelope closure body is not a saturated application"

-- | Physical value representations of one argument: scoped formals
-- first, then sibling declared results, then external declared
-- spells. A VOID spelling (a scoped binder or declaration with no
-- representations) contributes no word and is dropped, so the list
-- carries only physical words while the call arity stays logical.
-- Exactly one spell is otherwise required everywhere.
valueRepOf :: [((String, String, Maybe Integer), [String])] -> RepTable -> RepTable -> AstArg -> Either String [String]
valueRepOf scope tops exts arg = case arg of
  AstLitArg _ -> Left "envelope tail argument is not a variable"
  AstVar var -> case lookup (scopeKey var) scope of
    Just [rep] -> Right [rep]
    Just [] -> Right []
    Just _ -> Left "envelope scoped binder without exactly one representation"
    Nothing -> do
      ident <- globalRef "envelope argument" var
      let key = LM.identityKey ident
      case lookup key tops of
        Just [rep] -> Right [rep]
        Just [] -> Right []
        Just _ -> Left ("envelope referenced binding without exactly one value representation: " ++ key)
        Nothing -> case lookup key exts of
          Just [rep] -> Right [rep]
          Just [] -> Right []
          Just _ -> Left ("envelope referenced external without exactly one representation: " ++ key)
          Nothing -> Left ("envelope argument names nothing in scope: " ++ key)

-- | Static definition argument from a constructor argument. Only
-- the shapes the static-argument codec carries are admitted:
-- top-level references resolve to the address, constructor or
-- binding pool; @null-addr@ passes through; label literals intern
-- against the literal table. Number literals admit as static words,
-- and character literals admit as their codepoint word
-- (See Note [Static char literal] in ModuleProduce). String, float
-- and double literals have no static-argument shape and refuse, as
-- do unproven imports. Newly supported value references use an
-- exact source definition/constructor/field proof, never a widened
-- name pool.
staticArgOf
  :: AstDoc
  -> LM.Identity
  -> LM.Identity
  -> Int
  -> [LM.Identity]
  -> [LM.Identity]
  -> [LM.Identity]
  -> [LM.Identity]
  -> AstArg
  -> Either String LM.StaticArg
staticArgOf doc def con position addrIds ctorIds bindingIds _importIds arg = case arg of
  AstVar var -> do
    ident <- globalRef "envelope static argument" var
    let key = LM.identityKey ident
        member pool = key `elem` map LM.identityKey pool
    if member addrIds
      then Right (LM.ArgStatic ident "addr")
      else if member ctorIds
        then Right (LM.ArgStatic ident "constructor")
        else if member bindingIds
          then Right (LM.ArgStatic ident "binding")
          else fst <$> sourceStaticReference doc def con position var
  AstLitArg lit -> case lit of
    NumberLiteral{} -> LM.ArgWord . show <$> staticWordLiteral lit
    CharLiteral text -> LM.ArgWord . show <$> staticCharLiteral text
    NullAddrLiteral -> Right LM.ArgNullAddr
    LabelLiteral name _
      | not (null name) -> Right (LM.ArgLabel name)
      | otherwise -> Left "envelope static label argument is empty"
    _ -> Left "envelope constructor argument literal has no static-argument shape"


-- | Only all-FP source layouts enter this new literal-payload lane. Mixed
-- layouts remain unsupported here rather than inheriting legacy field/type
-- gaps. Non-FP arguments follow the unchanged, index-bound source converter.
staticFpArgs :: [LM.Constructor] -> LM.Identity -> (Int -> AstArg -> Either String LM.StaticArg)
  -> [AstArg] -> Either String [LM.StaticArg]
staticFpArgs ctors ident legacy args
  | not (any fpArg args) = sequence [legacy n arg | (n,arg) <- zip [0..] args]
  | otherwise = do
      fields <- case [LM.ctorFieldReps c | c <- ctors,LM.ctorId c==ident] of
        [sourceFields] -> Right sourceFields
        _ -> Left "static FP constructor needs one source field declaration"
      unless (length fields==length args) (Left "static FP constructor field/argument count disagrees")
      unless (all (`elem` ["float","double"]) fields)
        (Left "static FP literal lane requires an all-FP source constructor layout")
      sequence [convert field arg | (field,arg) <- zip fields args]
  where
    convert field (AstLitArg literal) = staticFpPayloadFor field literal
    convert _ _ = Left "static FP field requires its matching literal"
    fpArg (AstLitArg FloatBits{}) = True
    fpArg (AstLitArg DoubleBits{}) = True
    fpArg _ = False

-- | Import rows for the assembly imports in table order. Each
-- callable import contributes the agreed call arity and argument
-- spellings plus the agreed result spellings: all of its call
-- sites must agree, and the agreed result must match the
-- external's declared spells. VOID actuals contribute no word, so
-- the spelling list drops them while the arity stays logical.
buildImportRows
  :: RepTable
  -> RepTable
  -> [(LM.Identity, Integer, [String])]
  -> [LM.Identity]
  -> [DocBinding]
  -> Either EnvelopeRefusal [LM.Import]
buildImportRows tops exts extDecl importIds classified = mapM importRow importIds
  where
    importRow ident = do
      let key = LM.identityKey ident
      (_, declaredReps) <- case lookup key declared of
        Just found -> Right found
        Nothing -> Left (UnsupportedShape ("envelope import without a declared external: " ++ key))
      sites <- fmap concat (mapM (callSites key) classified)
      case sites of
        [] -> Left (UnsupportedShape ("envelope callable import without a call site: " ++ key))
        (first : rest) -> do
          mapM_ (agree key first) rest
          let (arity, argReps, expected) = first
          -- A call result disagreeing with the external declaration
          -- contradicts the document itself (the unpackCString# shape):
          -- an invalid document, never a scope decline.
          unless (expected == declaredReps)
            (Left (InvalidDocument ("envelope call result disagrees with the external declaration: " ++ key)))
          Right (LM.Import ident (fromInteger arity) argReps (Just expected))
    declared = [(LM.identityKey ident, (arity, reps)) | (ident, arity, reps) <- extDecl]
    agree key (arity, argReps, expected) (arity', argReps', expected')
      | arity == arity' && argReps == argReps' && expected == expected' = Right ()
      | otherwise = Left (UnsupportedShape ("envelope call sites of one import disagree: " ++ key))
    callSites key binding = case binding of
      DocCode _ _ formals resultReps body -> case body of
        AstApp fun args -> do
          funIdent <- case globalRef "envelope call target" fun of
            Left why -> Left (UnsupportedShape why)
            Right identFound -> Right identFound
          if LM.identityKey funIdent == key
            then do
              let scope = [(scopeKey (binderIdent formal), map repSpelling (binderReps formal))
                          | formal <- formals]
              argReps <- case concat <$> mapM (valueRepOf scope tops exts) args of
                Left why -> Left (UnsupportedShape why)
                Right reps -> Right reps
              Right [(toInteger (length args), argReps, resultReps)]
            else Right []
        _ -> Right []
      _ -> Right []

-- | Declared constructors with their tags and field
-- representations. Canonical zero/one unboxed case products have no
-- boxed row; other unboxed layouts refuse. Each boxed tycon is declared with
-- a matching tag, exactly as the ordinary producer demands:
-- admission never checks the tables, so this gate is load-bearing.
buildCtors :: AstDoc -> Either EnvelopeRefusal [LM.Constructor]
buildCtors doc = do
  tyconTable <- mapM convertTycon (astTycons doc)
  ctors <- mapM convert (filter (not . unboxedCaseConstructor) (astConstructors doc))
  mapM_ (checkTycon tyconTable) ctors
  pure ctors
  where
    convert (AstConstructor ident _ tag _ layout) = do
      con <- case ctorRef ident of
        Left why -> Left (InvalidDocument why)
        Right identFound -> Right identFound
      -- An unboxed layout is well-formed but outside the envelope
      -- scope: a decline, never an invalid document.
      reps <- case layout of
        FieldReps fields -> Right (map repSpelling fields)
        UnboxedLayout kind ->
          Left (UnsupportedShape ("envelope unboxed constructor layout is outside the producer scope: " ++ kind))
      Right (LM.Constructor con (fromInteger tag) reps)
    convertTycon (AstTycon ident entries) = do
      con <- case tyconRef ident of
        Left why -> Left (InvalidDocument why)
        Right identFound -> Right identFound
      tags <- mapM convertEntry entries
      Right (LM.identityKey con, tags)
    convertEntry (ident, tag) = do
      con <- case ctorRef ident of
        Left why -> Left (InvalidDocument why)
        Right identFound -> Right identFound
      Right (LM.identityKey con, tag)
    checkTycon table ctor = do
      tycon <- tyconOf ctor
      case lookup tycon table of
        Nothing -> Left (InvalidDocument "envelope constructor tycon is not declared")
        Just tags -> case lookup (LM.identityKey (LM.ctorId ctor)) tags of
          Just tag | tag == toInteger (LM.ctorTag ctor) -> Right ()
          Just _ -> Left (InvalidDocument "envelope constructor tag disagrees with its tycon table entry")
          Nothing -> Left (InvalidDocument "envelope constructor is missing from its tycon table entry")
    tyconOf ctor = do
      let matches =
            [ LM.identityKey ident
            | AstConstructor cid tycon _ _ _ <- astConstructors doc
            , sameCon cid (LM.ctorId ctor)
            , Right ident <- [tyconRef tycon]
            ]
      case matches of
        (key : _) -> Right key
        [] -> Left (InvalidDocument "envelope constructor lacks a declaration")
    sameCon cid con = case ctorRef cid of
      Right ident -> LM.identityKey ident == LM.identityKey con
      Left _ -> False

-- | Tycon identity from a tycon-entity reference. Tycons decode
-- through their own gate, never as constructors.
tyconRef :: AstIdent -> Either String LM.Identity
tyconRef ident = case ident of
  AstIdent TyconEntity (Just unit) (Just modul) ns name parent ordNum
    | not (null unit)
    , not (null modul) ->
        Right (LM.Identity "tycon" unit modul name ns
          (fmap fromInteger ordNum) parent)
  _ -> Left "envelope tycon reference is not a named global tycon"

-- | Static definitions for the constructor right-hand sides
-- carried by the document. The constructor must be declared; every
-- argument resolves against the address, constructor, binding or
-- import pools.
buildStaticDefs
  :: AstDoc
  -> [DocBinding]
  -> [LM.Constructor]
  -> [(LM.Identity, Integer, [String])]
  -> Either String [LM.StaticDef]
buildStaticDefs doc classified ctors extDecl = mapM staticDef statics
  where
    statics = [(ident, con, args) | DocStatic ident con args <- classified]
    addrIds = [ident | DocString ident _ <- classified]
    ctorIds = map LM.ctorId ctors
    bindingIds = map docIdent classified
    importIds = [ident | (ident, _, _) <- extDecl]
    staticDef (ident, con, args) = do
      conIdent <- ctorRef con
      unless (LM.identityKey conIdent `elem` map LM.identityKey ctorIds)
        (Left ("envelope static definition names an undeclared constructor: "
          ++ LM.identityKey conIdent))
      staticArgs <- staticFpArgs ctors conIdent (\n arg -> staticArgOf doc ident conIdent n addrIds ctorIds bindingIds importIds arg) args
      Right (LM.StaticDef ident conIdent staticArgs)

-- ------------------------------------------------------------ encoding

-- | Canonical JSON text of one envelope. Key order is sorted at
-- every level by construction.
encodeEnvelope :: Envelope -> String
encodeEnvelope = renderJson . encodeEnvelopeValue

-- | The envelope as a JSON value, for embedding and testing. Key
-- order at every level matches the Java side's manifest field
-- readers: sorted, with absent optionals omitted and no nulls.
encodeEnvelopeValue :: Envelope -> PJson
encodeEnvelopeValue env = PObj $ sortOn fst $
  [ ("class", PStr (envOwner env))
  , ("coverage", PStr envelopeCoverage)
  , ("data_bindings", PArr (map encodeIdentity (envDataBindings env)))
  , ("doc_sha256", PStr (envDocHash env))
  , ("entry", encodeEntry (envEntry env) (envEntryModule env))
  , ("entry_label", PInt (envEntryLabel env))
  , ("envelope_schema", PInt envelopeSchema)
  , ("imports", PArr (map encodeIdentity (envImports env)))
  , ("manifest", encodeManifest env)
  , ("methods", PArr (map encodeFinishedMethodValue (envMethods env)))
  , ("module", PStr (envModule env))
  , ("owner", PStr (envOwner env))
  ] ++ [("private_infos",PArr (map encodePrivateInfo (envPrivateInfos env))) | not (null (envPrivateInfos env))] ++
  [ ("profile", PStr envelopeProfile)
  , ("source_sha256", PStr (envSrcHash env))
  , ("statics", PArr (map encodeIdentity (envStatics env)))
  , ("unit", PStr (envUnit env))
  ] ++ [("lexical_infos",PArr (map (encodeLexicalInfo encodeIdentity) (envLexicalInfos env))) | not (null (envLexicalInfos env))]
    ++ [("local_function_infos",PArr (map (encodeLocalFunctionInfo encodeIdentity) (envLocalFunctionInfos env))) | not (null (envLocalFunctionInfos env))]
    ++ [("algebraic_infos",PArr (map (encodeAlgebraicInfo encodeIdentity) (envAlgebraicInfos env))) | not (null (envAlgebraicInfos env))]
    ++ [("body_literals",PArr (map (encodeBodyLiteral encodeIdentity) (envBodyLiterals env))) | not (null (envBodyLiterals env))]
    ++ [("spine_scopes",PArr (map encodeSpineMethodScope (envSpineScopes env))) | not (null (envSpineScopes env))]
    ++ [("captured_thunk_infos",PArr (map encodeCapturedThunkInfo (envCapturedThunks env))) | not (null (envCapturedThunks env))]
    ++ [("main_group_infos",PArr (map encodeMainGroupInfo (envMainGroups env))) | not (null (envMainGroups env))]

encodeEntry :: LM.Identity -> String -> PJson
encodeEntry ident modul = PObj
  [ ("declaring_module", PStr modul)
  , ("id", encodeIdentity ident)
  ]

-- | One source-proven captured-THUNK provenance row: the owning
-- binding identity in the existing full encoding and the Info index
-- of the OWN THUNK coordinator decl from 'mainGroupDecls'. The
-- envelope omits the whole @captured_thunk_infos@ key when the list
-- is empty (schema stays @envelope_schema:1@, no nulls), so every
-- existing consumer reads byte-identical bytes.
encodeCapturedThunkInfo :: (LM.Identity, Integer) -> PJson
encodeCapturedThunkInfo (owner, label) = PObj
  [ ("label", PInt label)
  , ("owner", encodeIdentity owner)
  ]

-- | One source-proven Main coordinator group: the owning binding
-- identity in the existing full encoding and the full ordered
-- coordinator decl labels from 'mainGroupDecls' (entry first, then
-- every extra decl in dispatch order, print bodies interleaved
-- exactly as emitted). The mechanical Java consumer routes exactly
-- these listed groups ahead of its generic REF-case profile. The
-- envelope omits the whole @main_group_infos@ key when the list is
-- empty (schema stays @envelope_schema:1@, no nulls).
encodeMainGroupInfo :: (LM.Identity, [Integer], [Integer]) -> PJson
encodeMainGroupInfo (owner, labels, satLabels) = PObj
  ([ ("labels", PArr (map PInt labels))
  , ("owner", encodeIdentity owner)
  ] ++ [("sat_labels", PArr (map PInt satLabels)) | not (null satLabels)])

encodeManifest :: Envelope -> PJson
encodeManifest env = PObj
  [ ("bindings", PArr (map encodeBinding (envBindings env)))
  , ("constructors", PArr (map encodeConstructor (envCtors env)))
  , ("imports", PArr (map encodeImport (envImportRows env)))
  , ("static_defs", PArr (map encodeStaticDef (envStaticDefs env)))
  , ("statics", PArr (map encodeStatic (envStaticRows env)))
  ]

-- | The library envelope as canonical bytes, for embedding and
-- testing. Key order matches 'encodeEnvelopeValue' with the entry
-- keys omitted, absent optionals omitted and no nulls.
encodeLibraryEnvelope :: LibraryEnvelope -> String
encodeLibraryEnvelope = renderJson . encodeLibraryEnvelopeValue

-- | The library envelope as a JSON value. The closed key set is the
-- entry key set minus @entry@ and @entry_label@, in the same sorted
-- order; the schema, profile and coverage ride unchanged.
encodeLibraryEnvelopeValue :: LibraryEnvelope -> PJson
encodeLibraryEnvelopeValue env = PObj $ sortOn fst $
  [ ("class", PStr (libOwner env))
  , ("coverage", PStr envelopeCoverage)
  , ("data_bindings", PArr (map encodeIdentity (libDataBindings env)))
  , ("doc_sha256", PStr (libDocHash env))
  , ("envelope_schema", PInt envelopeSchema)
  , ("imports", PArr (map encodeIdentity (libImports env)))
  , ("manifest", encodeLibraryManifest env)
  , ("methods", PArr (map encodeFinishedMethodValue (libMethods env)))
  , ("module", PStr (libModule env))
  , ("owner", PStr (libOwner env))
  ] ++ [("private_infos",PArr (map encodePrivateInfo (libPrivateInfos env))) | not (null (libPrivateInfos env))] ++
  [ ("profile", PStr envelopeProfile)
  , ("source_sha256", PStr (libSrcHash env))
  , ("statics", PArr (map encodeIdentity (libStatics env)))
  , ("unit", PStr (libUnit env))
  ] ++ [("lexical_infos",PArr (map (encodeLexicalInfo encodeIdentity) (libLexicalInfos env))) | not (null (libLexicalInfos env))]
    ++ [("local_function_infos",PArr (map (encodeLocalFunctionInfo encodeIdentity) (libLocalFunctionInfos env))) | not (null (libLocalFunctionInfos env))]
    ++ [("algebraic_infos",PArr (map (encodeAlgebraicInfo encodeIdentity) (libAlgebraicInfos env))) | not (null (libAlgebraicInfos env))]
    ++ [("body_literals",PArr (map (encodeBodyLiteral encodeIdentity) (libBodyLiterals env))) | not (null (libBodyLiterals env))]
    ++ [("spine_scopes",PArr (map encodeSpineMethodScope (libSpineScopes env))) | not (null (libSpineScopes env))]
    ++ [("captured_thunk_infos",PArr (map encodeCapturedThunkInfo (libCapturedThunks env))) | not (null (libCapturedThunks env))]
    ++ [("main_group_infos",PArr (map encodeMainGroupInfo (libMainGroups env))) | not (null (libMainGroups env))]

encodeLibraryManifest :: LibraryEnvelope -> PJson
encodeLibraryManifest env = PObj
  [ ("bindings", PArr (map encodeBinding (libBindings env)))
  , ("constructors", PArr (map encodeConstructor (libCtors env)))
  , ("imports", PArr (map encodeImport (libImportRows env)))
  , ("static_defs", PArr (map encodeStaticDef (libStaticDefs env)))
  , ("statics", PArr (map encodeStatic (libStaticRows env)))
  ]

-- | Full identity: the five required string fields with @ord@ and
-- @parent@ omitted when absent, mirroring the manifest codec key
-- order and meanings.
encodeIdentity :: LM.Identity -> PJson
encodeIdentity ident = PObj
  ( [ ("entity", PStr (LM.identEntity ident))
    , ("module", PStr (LM.identModule ident))
    , ("name", PStr (LM.identName ident))
    , ("ns", PStr (LM.identNs ident))
    ]
    ++ maybeField "ord" (fmap (PInt . toInteger) (LM.identOrd ident))
    ++ maybeField "parent" (fmap PStr (LM.identParent ident))
    ++ [("unit", PStr (LM.identUnit ident))]
  )

maybeField :: String -> Maybe PJson -> [(String, PJson)]
maybeField _ Nothing = []
maybeField key (Just value) = [(key, value)]

-- | Manifest binding rows: planned code rows carry label plus
-- arity and representation lists exactly for functions, with the
-- result representations riding along whenever the closure
-- declares them; CAF rows carry no @result_reps@; address rows
-- carry the validated bytes; static rows carry no executable body.
-- Key order is sorted within each kind.
encodeBinding :: LM.Binding -> PJson
encodeBinding binding = PObj $ case LM.bindingKind binding of
  LM.KindFunction ->
    [ ("arg_reps", PArr (map PStr (expectList "arg_reps" (LM.bindingArgReps binding))))
    , ("arity", PInt (expectNum "arity" (LM.bindingArity binding)))
    , ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "function")
    , ("label", PInt (expectNum "label" (LM.bindingLabel binding)))
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
    ++ maybeField "result_reps" (fmap (PArr . map PStr) (LM.bindingResultReps binding))
  LM.KindCaf ->
    [ ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "caf")
    , ("label", PInt (expectNum "label" (LM.bindingLabel binding)))
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
  -- A bottom CAF is the canonical ordinary CAF link kind: it
  -- encodes exactly as 'LM.KindCaf' plus @dead_end@:true, mirroring
  -- 'LM.bindingToJVal'. Plain CAF rows keep the legacy wire with no
  -- such key. (Bottom rows are refused as plan inputs in
  -- 'ModuleRequest'; envelopes only ever carry produced rows.)
  LM.KindBottomCaf ->
    [ ("dead_end", PBool True)
    , ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "caf")
    , ("label", PInt (expectNum "label" (LM.bindingLabel binding)))
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
  -- A forwarded function is a produced link row: it encodes
  -- exactly as 'LM.KindFunction' plus @forwarded@:true, mirroring
  -- 'LM.bindingToJVal'. Plain function rows keep the legacy wire
  -- with no such key, and the marker is never dropped by aliasing
  -- to the ordinary function arm. (Forwarded rows are refused as
  -- plan inputs in 'ModuleRequest'; envelopes only ever carry
  -- produced rows.)
  LM.KindForwardFunction ->
    [ ("arg_reps", PArr (map PStr (expectList "arg_reps" (LM.bindingArgReps binding))))
    , ("arity", PInt (expectNum "arity" (LM.bindingArity binding)))
    , ("forwarded", PBool True)
    , ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "function")
    , ("label", PInt (expectNum "label" (LM.bindingLabel binding)))
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
    ++ maybeField "result_reps" (fmap (PArr . map PStr) (LM.bindingResultReps binding))
  LM.KindStatic ->
    [ ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "static")
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
  LM.KindAddr ->
    [ ("bytes", PStr (expectStr "bytes" (LM.bindingBytes binding)))
    , ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "addr")
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]
  LM.KindRefused ->
    [ ("id", encodeIdentity (LM.bindingId binding))
    , ("kind", PStr "refused")
    , ("refs", PArr (map encodeIdentity (LM.bindingRefs binding)))
    ]

-- | Partial field accessors below are total on produced
-- envelopes: the producer builds exactly the matching shape per
-- kind, so a missing field is a programmer error, never a refusal.
expectList :: String -> Maybe [String] -> [String]
expectList _ (Just items) = items
expectList ctx Nothing = error ("ModuleEnvelope." ++ ctx ++ ": missing field on produced binding")

expectNum :: String -> Maybe Int -> Integer
expectNum _ (Just n) = toInteger n
expectNum ctx Nothing = error ("ModuleEnvelope." ++ ctx ++ ": missing field on produced binding")

expectStr :: String -> Maybe String -> String
expectStr _ (Just text) = text
expectStr ctx Nothing = error ("ModuleEnvelope." ++ ctx ++ ": missing field on produced binding")

encodeImport :: LM.Import -> PJson
encodeImport imp = PObj
  ( [ ("arg_reps", PArr (map PStr (LM.importArgReps imp)))
    , ("arity", PInt (toInteger (LM.importArity imp)))
    , ("id", encodeIdentity (LM.importId imp))
    ]
    ++ maybeField "result_reps" (fmap (PArr . map PStr) (LM.importResultReps imp))
  )

encodeStatic :: LM.StaticEntry -> PJson
encodeStatic entry = PObj
  [ ("id", encodeIdentity (LM.staticEntryId entry))
  , ("kind", PStr (LM.staticEntryKind entry))
  ]

encodeConstructor :: LM.Constructor -> PJson
encodeConstructor ctor = PObj
  [ ("field_reps", PArr (map PStr (LM.ctorFieldReps ctor)))
  , ("id", encodeIdentity (LM.ctorId ctor))
  , ("tag", PInt (toInteger (LM.ctorTag ctor)))
  ]

encodeStaticArg :: LM.StaticArg -> PJson
encodeStaticArg arg = case arg of
  LM.ArgWord word -> PObj [("word", PStr word)]
  LM.ArgNullAddr -> PObj [("null_addr", PBool True)]
  LM.ArgLabel name -> PObj [("label", PStr name)]
  LM.ArgStatic ident kind -> PObj [("kind", PStr kind), ("static", encodeIdentity ident)]

encodeStaticDef :: LM.StaticDef -> PJson
encodeStaticDef def = PObj
  [ ("args", PArr (map encodeStaticArg (LM.staticDefArgs def)))
  , ("con", encodeIdentity (LM.staticDefCon def))
  , ("id", encodeIdentity (LM.staticDefId def))
  ]

-- ------------------------------------------------------------ file bytes

-- | SHA-256 digest of the exact file bytes through the external
-- @sha256sum@ program (the digest program the native lanes bind;
-- no Haskell crypto is introduced here). The program must resolve
-- on @PATH@; a missing tool, an unreadable file, a failing run or
-- unparseable output refuses with 'Left'. The digest is lowercase
-- hex, exactly as the program prints it.
hashFileBytes :: FilePath -> FilePath -> IO (Either String String)
hashFileBytes tool path = do
  outcome <- try (readProcess tool ["--", path] "")
  case outcome of
    Left err -> pure (Left ("sha256sum failed on " ++ path ++ ": " ++ show (err :: IOException)))
    Right text -> pure (parseDigest path text)

-- | Parse @sha256sum@ output: the leading 64 lowercase hex chars.
parseDigest :: FilePath -> String -> Either String String
parseDigest path text = case words text of
  (token : _) | length token == 64 && all isLowerHex token -> Right token
  _ -> Left ("sha256sum output is not a 64-hex digest for " ++ path)
  where
    isLowerHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Read a file as strict UTF-8 text with an input byte cap: a
-- single owned open (no separate size stat), explicit 'utf8'
-- decoding (never locale-dependent) with no newline translation
-- (so the bytes hash back identically), fully forced before
-- close. Undecodable bytes and oversize inputs refuse with 'Left'
-- instead of parsing as mojito or hashing a truncation. The
-- caller parses AND hashes the returned snapshot: one open feeds
-- both, so the carried digests are same-byte proof.
readBoundedFile :: FilePath -> IO (Either String String)
readBoundedFile path = do
  outcome <- try (bracket (openFile path ReadMode) hClose readStrict)
  case outcome of
    Left err -> pure (Left ("cannot read file " ++ path ++ ": " ++ show (err :: IOException)))
    Right result -> pure result
  where
    readStrict handle = do
      hSetEncoding handle utf8
      hSetNewlineMode handle noNewlineTranslation
      body <- hGetContents handle
      drain 0 [] body
    drain :: Integer -> [Char] -> String -> IO (Either String String)
    drain _ acc [] = pure (Right (reverse acc))
    drain n acc (c : rest) =
      let n' = n + toInteger (utf8Width c)
      in if n' > maxInputBytes
           then pure (Left ("input exceeds the byte cap: " ++ path))
           else n' `seq` drain n' (c : acc) rest

-- | UTF-8 byte width of one decoded character: what the 'utf8'
-- codec re-emits for it, so the counted cap is a byte cap.
utf8Width :: Char -> Int
utf8Width c
  | o < 0x80 = 1
  | o < 0x800 = 2
  | o < 0x10000 = 3
  | otherwise = 4
  where
    o = ord c

-- | SHA-256 digest of snapshot bytes already read, piped to the
-- external @sha256sum@ program over stdin with no second path
-- open, so the digest binds the exact bytes the caller parsed.
-- The caller owns the snapshot: read it with 'readBoundedFile'
-- (explicit UTF-8, no newline translation) and hash the same
-- 'String' here with the same codec, and the piped bytes equal
-- the file bytes. A missing tool, a failed spawn, a nonzero exit,
-- an over-long output or unparseable output refuses with 'Left'.
-- The digest is lowercase hex, exactly as the program prints it.
--
-- Cleanup order is load-bearing: the input handle is never closed
-- before the child is signalled, because closing flushes buffered
-- bytes and blocks forever against a non-reading child, defeating
-- every deadline. Instead the owned child is SIGTERMed FIRST and
-- then SIGKILL-escalated through POSIX ('System.Posix.Signals',
-- i.e. the @unix@ package; a TERM-resistant child is never assumed
-- dead), both pipe ends are then closed each with its own bounded
-- deadline, and the exit is reaped with a short TERM-grace poll
-- plus a forceful SIGKILL-backed committed blocking reap. Every
-- blocking step is bounded and interruptible (never
-- uninterruptible), so an outer cancellation is delivered promptly
-- instead of wedged behind a flushing close; async failures
-- re-raise after the emergency cleanup, so a cancelled exchange
-- never reports a digest. The reap is confirmed: a child still
-- unreaped after escalation is reported as an honest unknown,
-- never claimed as reaped.
--
-- Owned-child signal policy (the exact surface this closure relies
-- on): every signal is 'signalProcess' applied to the pid read off
-- the owned still-unreaped child handle via 'getPid' on that path
-- — SIGTERM first, SIGKILL for the escalation and its force-reap
-- re-issue, SIGTERM-only for the grace re-signals. No
-- process-group kill, no @kill@ program, no shell, no pid-file or
-- table walk, and no signal after a confirmed reap. A zombie holds
-- its pid (the kernel cannot recycle the pid of an unreaped
-- child), so no signal here can name another process. No TERM or
-- KILL permission is claimed as granted: a failed TERM delivery (or
-- pid lookup), close or reap marks its step unclean and the outcome
-- reports honestly unknown, never a pass; the KILL escalation is
-- best-effort with the confirmed reap as the terminal evidence (a
-- failed escalation with a surviving child is unknown, while a
-- failed escalation followed by a confirmed reap is still a true
-- reap — the wait consumed exactly the owned handle). Where the
-- platform denies every signal, a resistant child survives and is
-- reported unknown instead of killed by an ungranted helper.
-- | Bounded exchange-phase budget for one piped digest exchange:
-- 40 seconds wall. A snapshot hashes in milliseconds once the
-- digest child drains; each phase below carries its own tighter
-- bound, with the write phase owning the tool-startup allowance.
-- This bounds the in-band work only: 'runPipe' runs under this
-- timeout, and the async emergency cleanup after an inner timeout
-- or an outer cancellation costs at most 'hashCleanupMicros' on
-- top, so the advertised whole-stage bound ('hashTotalMicros')
-- truthfully covers work PLUS cleanup instead of hiding the
-- post-timeout reconcile. Timing the whole pipe out at the total
-- and then reconciling outside it (up to total plus cleanup wall)
-- is the dishonest shape this bound replaces.
hashStageMicros :: Int
hashStageMicros = 40000000

-- | Bounded stdin write deadline: 30 seconds wall. A non-reading
-- child fills the pipe buffer and parks the writer; the bound turns
-- that wedge into a refusal, and the write-timeout disposal signals
-- FIRST (see 'cleanupAfterWriteTimeout') before releasing either pipe
-- end. The bound covers the digest tool's
-- own startup (a multicall dispatch plus exec, well under a second
-- alone but scheduler-latency dependent on a shared host) plus the
-- bulk transfer itself (milliseconds once the child drains), so
-- multi-hundred-kilobyte Tier-5 documents hash reliably while a
-- child that never reads still refuses with the identical
-- diagnostic, only later.
hashWriteMicros :: Int
hashWriteMicros = 30000000

-- | Bounded stdout first-byte deadline: 2 seconds wall. A child
-- that never outputs (a silent nonconsumer, or a hung tool that
-- already consumed the input) would otherwise park the lazy output
-- read until the whole-stage backstop; the bound turns that wedge
-- into a refusal while the tool is still expected to be instant.
hashReadMicros :: Int
hashReadMicros = 2000000

-- | Bounded single-handle close deadline: 2 seconds wall. Closing
-- the input handle flushes buffered bytes, which blocks exactly
-- when the child stopped reading; the bound turns that wedge into
-- an abandoned close (the child was already signalled) instead of
-- defeating the stage deadline.
hashCloseMicros :: Int
hashCloseMicros = 2000000

-- | Bounded stdout cap: 4096 characters. A real digest line is about
-- seventy characters; a flooding child hits the cap instead of
-- filling memory, and anything beyond it refuses as unbounded
-- output, never buffered.
maxDigestOutChars :: Int
maxDigestOutChars = 4096

-- | Bounded TERM-grace poll: 10 polls of 100ms (1 second wall)
-- before the forceful reap below. The child was already SIGTERMed
-- and SIGKILL-escalated before any close; the poll re-signals TERM
-- while the child stays alive (a TERM-resistant child is never
-- assumed dead, and only the owned still-unreaped handle is ever
-- signalled) and reaps the exit without an unbounded wait. The
-- grace stays short on purpose: past the SIGKILL escalation a
-- child is either already reaped or unkillable, so waiting longer
-- only delays the honest unknown. A child still unreaped at the
-- end of the grace is NOT yet reported: the forceful reap gets the
-- last word, and only then is the unknown honest.
hashCleanupPollMicros :: Int
hashCleanupPollMicros = 100000

-- | Number of escalation polls before the forceful reap.
hashCleanupPolls :: Int
hashCleanupPolls = 10

-- | Bounded SIGKILL-escalation deadline: 2 seconds wall. The target
-- is the owned pid only (see 'escalateKill' below): the pid comes
-- from 'getPid' on the still-unreaped child handle, so the kernel
-- cannot have recycled it. A POSIX @kill@ performs no blocking
-- operations, so the bound is a backstop, never a wait; a denied
-- or failed delivery settles at the reap below, never as a claimed
-- kill.
hashKillMicros :: Int
hashKillMicros = 2000000

-- | Bounded forceful-reap window: 3 seconds wall. By the time it
-- runs the owned child has been SIGTERMed and SIGKILL-escalated
-- (which no process can ignore or trap), so the committed blocking
-- reap here confirms the exit for certain: a child that died on
-- signal (a TERM-obedient child on TERM, a TERM-immune flooder on
-- the escalation) is reaped here, and only a child still alive
-- after this window is reported unknown. The wait stays
-- interruptible under the surrounding 'mask' (and is time-boxed
-- regardless), so an outer cancellation still lands.
hashForceMicros :: Int
hashForceMicros = 3000000

-- | Worst-case owned-child cleanup after any exit: two bounded
-- closes plus the TERM grace plus two bounded SIGKILL escalations
-- (one in 'cleanup', one re-escalation in 'forceReap') plus the
-- forceful reap window. Every failure path and the async emergency
-- path fit inside this, by construction from the bounds above.
hashCleanupMicros :: Int
hashCleanupMicros =
  2 * hashCloseMicros
    + hashCleanupPolls * hashCleanupPollMicros
    + 2 * hashKillMicros
    + hashForceMicros

-- | Honestly advertised whole-stage bound for one piped digest
-- exchange: the exchange-phase budget plus the worst-case cleanup,
-- so an inner timeout on any phase still reconciles the owned
-- child inside this wall total (at most the phase budget, then at
-- most one full cleanup from the emergency path). The 1MiB
-- snapshot normally hashes in milliseconds; only wedged children
-- approach the bound, and they refuse instead of hanging the stage.
hashTotalMicros :: Int
hashTotalMicros = hashStageMicros + hashCleanupMicros

-- Observed pipe-close evidence (never inferred): ClosedClean is a
-- completed release; CloseUnresolved is every other outcome (a wedged
-- close, any IO failure including a vanished reader, or an
-- inconsistent close outcome). Only ClosedClean can support a clean
-- input verdict. Rationale per the pinned base: with NoBuffering,
-- writes are synchronous, and an 'hClose' exception proves nothing
-- about the device release — with an empty buffer the exception can
-- be the device-close failure itself, and a flush failure can mask
-- the device-close failure — so a failed release is honestly
-- unknown, never evidenced abandonment. A top-level declaration
-- because Haskell does not allow data declarations in a where
-- clause; exported for the maintained check's discriminating
-- regression (the production mapping below is the single source).
data CloseEvidence = ClosedClean | CloseUnresolved deriving (Eq, Show)

-- | Pure production mapping for one release attempt: only a
-- completed release is clean; every failed or timed-out release is
-- unresolved — including a vanished-reader failure, which proves
-- nothing about the device release per the pinned base above.
-- 'closeReleased' below is the single caller, so the check pins the
-- exact production rule here instead of duplicating it.
classifyCloseOutcome :: Maybe (Either IOException ()) -> CloseEvidence
classifyCloseOutcome (Just (Right ())) = ClosedClean
classifyCloseOutcome _ = CloseUnresolved

-- | Pure verdict for one abandoned write-end release after a write
-- timeout: only a completed release is clean — plus, with a
-- CONFIRMED reap, the vanished-reader report (EPIPE into the dead
-- pipe, 'ResourceVanished' under the pinned handle semantics: the
-- buffer still held abandoned bytes for a refused digest, the
-- recipient is gone, and the device reports the dead pipe instead of
-- a release). The descriptor itself is released by the close either
-- way (a failed 'hClose' still closes the handle, so the EPIPE report
-- cannot hide a leaked descriptor behind a refused digest).
-- Without a confirmed reap — or on any wedged (timed-out) or
-- unrelated failure — the outcome stays unresolved: an unreaped child
-- or a parked flush is never a clean disposal. A top-level
-- declaration like 'classifyCloseOutcome'
-- above, exported for the maintained check's discriminating pins
-- (the production mapping below is the single source).
classifyAbandonedWriteClose :: Maybe (Either IOException ()) -> Bool -> CloseEvidence
classifyAbandonedWriteClose (Just (Right ())) _ = ClosedClean
classifyAbandonedWriteClose (Just (Left err)) True
  | ioe_type err == ResourceVanished = ClosedClean
classifyAbandonedWriteClose _ _ = CloseUnresolved

-- | SHA-256 digest of snapshot bytes already read, piped to the
-- external @sha256sum@ program with no extra arguments and no
-- second path open, so the digest binds the exact bytes the caller
-- parsed. This is the production entry: the tool runs as-is.
hashInputText :: FilePath -> String -> IO (Either String String)
hashInputText tool = hashInputArgs tool []

-- | SHA-256 digest of snapshot bytes already read, piped to the
-- external tool with the caller-supplied argument vector and no
-- second path open. Production passes no arguments; the test-only
-- callers stage TERM-obedient children (a silent sleeper, a
-- one-byte-then-silent stall) plus genuinely TERM-resistant ones
-- through a @sh -c@ trapping vector. The exchange, bounds, cleanup
-- and POSIX escalation+reap are exactly the production mechanism in
-- both cases: no separate supervisor and no shell-exec kill — the
-- SIGKILL escalation below is the production mechanism. A failed
-- TERM delivery, close or reap reports the honest unknown, never a
-- claimed reap; the KILL escalation is best-effort with the
-- confirmed reap as the terminal evidence.
hashInputArgs :: FilePath -> [String] -> String -> IO (Either String String)
hashInputArgs tool args text = do
  probeCell <- newIORef Nothing
  hashInputArgsObserved tool args text probeCell

-- | Traced entry for the cancellation controls: exactly
-- 'hashInputArgs', but records a non-blocking reaped probe for the
-- owned digest child in the caller cell at spawn. The probe names
-- the ORIGINAL child handle (never a follow-up digest), so a
-- cancelled exchange asserts its own child gone after the outer
-- timeout discards the result. Production ignores the cell (see
-- 'hashInputArgs'); only the check threads a live one.
hashInputArgsObserved
  :: FilePath -> [String] -> String
  -> IORef (Maybe (IO Bool))
  -> IO (Either String String)
hashInputArgsObserved tool args text probeCell = do
  outcome <- try runBounded
  case outcome of
    Left err -> pure (Left ("sha256sum pipe failed: " ++ show (err :: IOException)))
    Right result -> pure result
  where
    -- The whole stage is honestly bounded: the in-band pipe runs
    -- under the exchange budget, and the emergency reconcile after
    -- an inner timeout or an outer cancellation costs at most one
    -- cleanup on top, so every path lands inside 'hashTotalMicros'
    -- wall. The timeout path still reports its cleanup evidence:
    -- the emergency reconcile records its confirmed reap in the
    -- flag below (written synchronously before the timeout
    -- returns), so a timed-out exchange reports a reaped child as
    -- reaped and any other outcome as honestly unknown instead of
    -- silently dropping the evidence.
    runBounded = do
      reapedVar <- newIORef False
      mResult <- timeout hashStageMicros (runPipe reapedVar)
      case mResult of
        Nothing -> do
          reaped <- readIORef reapedVar
          pure (Left ("sha256sum pipe timed out" ++ reapNote reaped))
        Just result -> pure result
    -- The exchange runs masked but every exit SIGTERMs the owned
    -- child FIRST at its POSIX pid and SIGKILL-escalates a resistant
    -- one, bounded-closes both pipe ends AND confirms the reap: a
    -- write, encoding, read or cancellation failure still reconciles
    -- the owned digest child instead of leaking a zombie or a held
    -- pipe. Cleanup stays
    -- interruptible (plain 'mask', never uninterruptible), so an
    -- outer cancellation is delivered at the next bounded step
    -- instead of wedged behind a flushing close; the emergency path
    -- re-raises after reconciling, never reporting a digest for a
    -- cancelled exchange. The reaped probe is recorded at spawn, so
    -- even a result-discarding outer cancellation can assert the
    -- ORIGINAL child gone.
    runPipe reapedVar = mask $ \restore -> do
      (mIn, mOut, _, procHandle) <-
        createProcess (proc tool args) { std_in = CreatePipe, std_out = CreatePipe }
      case (mIn, mOut) of
        (Just hin, Just hout) -> do
          writeIORef probeCell (Just (pollReaped procHandle))
          restore (exchange hin hout procHandle)
            `onException` emergency reapedVar hin hout procHandle
        _ -> do
          _ <- cleanup Nothing Nothing procHandle
          pure (Left "sha256sum pipe handles are unavailable")
    -- Non-blocking reaped probe for the owned child: True only on
    -- a confirmed exit. An I/O failure while polling answers False:
    -- unconfirmable is unknown, never reaped.
    pollReaped :: ProcessHandle -> IO Bool
    pollReaped worker = do
      mCode <- try (getProcessExitCode worker) :: IO (Either IOException (Maybe ExitCode))
      case mCode of
        Right (Just _) -> pure True
        _ -> pure False
    exchange hin hout worker = do
      hSetEncoding hin utf8
      hSetNewlineMode hin noNewlineTranslation
      -- Block-buffered bulk write with an explicit flush inside the
      -- write deadline above: a completed flush leaves no user bytes
      -- pending, so the later close stays a pure release with nothing
      -- to reflush (see 'closeReleased'). Unbuffered per-character
      -- writes cannot push a multi-hundred-kilobyte doc (e.g. a Tier-5
      -- Main.jstg.json) through the pipe inside the deadline -- the
      -- syscall-per-character cost alone exceeds it -- so large real
      -- inputs timed out against a live reader. The flush parks (and
      -- refuses) exactly like the old unbuffered write when the child
      -- never reads, so the never-reader refusal tests are unchanged.
      hSetBuffering hin (BlockBuffering Nothing)
      written <- timeout hashWriteMicros (hPutStr hin text >> hFlush hin >> hClose hin)
      case written of
        Nothing -> do
          -- The buffer still holds abandoned bytes for a refused
          -- digest: reconcile through the reap-first disposal below,
          -- never through a close-first 'cleanup' whose flush would
          -- block behind a live non-reader or fail EPIPE after the
          -- child died while the reap below still confirms it gone.
          reaped <- cleanupAfterWriteTimeout hin hout worker
          pure (Left ("sha256sum pipe write timed out" ++ reapNote reaped))
        Just () -> do
          hSetEncoding hout utf8
          hSetNewlineMode hout noNewlineTranslation
          out <- hGetContents hout
          -- The whole bounded prefix (spine AND bytes) is forced
          -- INSIDE the read deadline: forcing only the first list
          -- constructor here and measuring the length outside it
          -- parks a one-byte-stalling child on no deadline until
          -- the whole-stage backstop. A stall after any byte count
          -- now refuses on this deadline instead.
          mPrefix <- timeout hashReadMicros (do
            let prefix = take (maxDigestOutChars + 1) out
            evaluate (foldr seq () prefix)
            pure prefix)
          case mPrefix of
            Nothing -> do
              -- The write step already closed the input: only the
              -- output handle is still owned here.
              reaped <- cleanup Nothing (Just hout) worker
              pure (Left ("sha256sum pipe read timed out" ++ reapNote reaped))
            Just prefix ->
              if length prefix > maxDigestOutChars
                then do
                  reaped <- cleanup Nothing (Just hout) worker
                  pure (Left ("sha256sum output exceeds the bound" ++ reapNote reaped))
                else do
                  -- The read end is never flushed (flushing a
                  -- read-only handle is an illegal operation):
                  -- only its completed release counts.
                  closeEv <- closeReleased hout
                  let closedClean = case closeEv of
                        ClosedClean -> True
                        _ -> False
                  mCode <- timeout hashForceMicros (try (waitForProcess worker) :: IO (Either IOException ExitCode))
                  case mCode of
                    Nothing -> do
                      reaped <- cleanup Nothing Nothing worker
                      pure (Left ("sha256sum exit wait timed out" ++ reapNote (closedClean && reaped)))
                    Just (Right code) -> case code of
                      ExitSuccess
                        -- A failed final close never yields a digest:
                        -- the bytes parsed but the cleanup did not
                        -- come back clean, so this is an honest
                        -- unknown, never a passing positive.
                        | closedClean -> pure (parseDigest "<sha256sum stdin>" prefix)
                        | otherwise -> pure (Left "sha256sum pipe close failed (cleanup unknown: digest child not reaped)")
                      ExitFailure status ->
                        pure (Left ("sha256sum refused stdin bytes (exit " ++ show status ++ ")"))
                    Just (Left _) -> do
                      -- The wait itself failed: reconcile what is
                      -- left (never abandon the child) but report
                      -- unknown regardless of what that finds.
                      _ <- cleanup Nothing Nothing worker
                      pure (Left "sha256sum exit wait failed (cleanup unknown: digest child not reaped)")
    -- Async emergency: reconcile the owned child (SIGTERM FIRST at
    -- the owned POSIX pid plus SIGKILL escalation, bounded closes,
    -- grace plus forceful reap), record the confirmed reap for the
    -- timeout path, then re-raise, so a cancelled exchange is never
    -- mistaken for a digest. The reconcile still runs synchronously
    -- to completion before the re-raise: by the time the
    -- cancellation is delivered, no pipe is held and the child is
    -- reaped or honestly unknown, never abandoned blind.
    emergency reapedVar hin hout worker = do
      reaped <- cleanup (Just hin) (Just hout) worker
      writeIORef reapedVar reaped
    -- Owned-child cleanup: SIGTERM FIRST at the owned POSIX pid (it
    -- never blocks; releasing a pipe end first could park behind a
    -- non-reading child), then the SIGKILL escalation of the owned
    -- pid (a TERM-resistant child is never assumed dead), then each
    -- pipe end released with its own bounded deadline (close-only;
    -- the read end is never flushed — see 'closeReleased'), then
    -- the TERM-grace poll plus the forceful committed reap below.
    -- Every reconciled path below passes already-released ends (a
    -- timed-out write, whose buffer still holds abandoned bytes,
    -- never reports through this path — see
    -- 'cleanupAfterWriteTimeout'); only the async emergency path can
    -- arrive with a pending write buffer, and its close stays
    -- conservatively unresolved here. Every step is exception-safe
    -- and the whole runs interruptible, so an outer cancellation
    -- still lands. Returns True only on a confirmed reap with every
    -- observed step clean: both pipe ends need completed releases.
    -- A failed TERM delivery (or pid lookup), a failed grace
    -- re-signal, any failed close (including a vanished-reader
    -- failure, which proves nothing about the device release per the
    -- pinned base), or any poll/reap failure is an honest unknown,
    -- never a claimed reap. The KILL
    -- escalation is best-effort: its outcome is settled by the
    -- confirmed reap that follows. Every signal here names only the owned still-unreaped
    -- handle's pid: the entry signal runs before any reap on its
    -- path, the escalation runs before any release on its path,
    -- the grace re-signal runs only while the poll still observes
    -- the child alive, and no path signals after a confirmed reap.
    cleanup mIn mOut worker = do
      termClean <- trySignal worker sigTERM
      escalateKill worker
      inEv <- case mIn of
        Just handle -> closeReleased handle
        Nothing -> pure ClosedClean
      outEv <- case mOut of
        Just handle -> closeReleased handle
        Nothing -> pure ClosedClean
      (mCode, graceClean) <- reapBounded worker hashCleanupPolls
      let reaped = case mCode of
            Just _ -> True
            Nothing -> False
          -- Only completed releases support a clean verdict: any
          -- failed close (wedged, timed-out, vanished reader, or
          -- unrelated failure) keeps the honest unknown. A
          -- vanished-reader failure proves nothing about the device
          -- release per the pinned base, so it never counts as
          -- evidenced abandonment, regardless of the exit code.
          inClean = case inEv of
            ClosedClean -> True
            CloseUnresolved -> False
          outClean = case outEv of
            ClosedClean -> True
            CloseUnresolved -> False
      pure (termClean && graceClean && inClean && outClean && reaped)
    -- Write-timeout disposal: the write end still holds abandoned
    -- buffered bytes (the bulk write above was killed mid-flush), so
    -- a close-first order would flush them into the pipe — blocking
    -- behind a still-live non-reader, or failing with a vanished
    -- reader (EPIPE) after the child died. Neither outcome proves
    -- anything about the child, so this path reaps FIRST (TERM, KILL
    -- escalation, then the bounded grace plus forceful reap) and only
    -- then releases the pipe ends: after a confirmed reap the
    -- recipient is gone and the pipe reports the dead reader, so the
    -- abandoned bytes are undeliverable and the vanished-reader
    -- failure on the write end is the expected device report, not a
    -- cleanup hole — see 'disposeAbandonedWriteEnd'. A genuinely
    -- unreaped child, a failed TERM delivery or grace re-signal, or
    -- any wedged or timed-out release stays the honest unknown:
    -- every step keeps the 'cleanup' contract above, only the order
    -- moves (reap before release, so a release can never park behind
    -- or flush into the child this path is reconciling).
    cleanupAfterWriteTimeout :: Handle -> Handle -> ProcessHandle -> IO Bool
    cleanupAfterWriteTimeout hin hout worker = do
      termClean <- trySignal worker sigTERM
      escalateKill worker
      (mCode, graceClean) <- reapBounded worker hashCleanupPolls
      let reaped = case mCode of
            Just _ -> True
            Nothing -> False
      outEv <- closeReleased hout
      inEv <- disposeAbandonedWriteEnd hin reaped
      let outClean = case outEv of
            ClosedClean -> True
            CloseUnresolved -> False
          inClean = case inEv of
            ClosedClean -> True
            CloseUnresolved -> False
      pure (termClean && graceClean && inClean && outClean && reaped)
    -- Release of the write end after a write timeout: the buffer
    -- holds abandoned bytes for a refused digest, so the release must
    -- not deliver them. After a CONFIRMED reap the recipient is gone
    -- and the device reports the vanished reader (EPIPE fast — a dead
    -- pipe never parks a flush); the failed close still releases the
    -- descriptor, so 'classifyAbandonedWriteClose' counts exactly that
    -- report as a completed release. Without a confirmed reap — or on
    -- any wedged (timed-out) or unrelated failure — the outcome stays
    -- unresolved: an unreaped child or a parked flush is never a clean
    -- disposal. Runs inside the single close deadline above, so no
    -- bound moves.
    disposeAbandonedWriteEnd :: Handle -> Bool -> IO CloseEvidence
    disposeAbandonedWriteEnd handle reaped = do
      outcome <- closeAttempt handle
      pure (classifyAbandonedWriteClose outcome reaped)
    -- One owned-pid signal attempt, reporting cleanliness: the pid
    -- comes from 'getPid' on the still-unreaped owned handle, so
    -- the kernel cannot have recycled it, and a failed delivery is
    -- an honest unknown below, never silently dropped. No TERM or
    -- KILL permission is claimed as granted: where the platform
    -- denies the signal this answers False and the outcome reports
    -- unknown. Pinned to 'IOException' through the handler below, so
    -- no pid type is named and no extension is needed.
    trySignal :: ProcessHandle -> Signal -> IO Bool
    trySignal worker sig =
      (do
        mPid <- getPid worker
        case mPid of
          Just pid -> (signalProcess sig pid >> pure True) `catch` refuseSignal
          Nothing -> pure False)
      `catch` refuseSignal
      where
        refuseSignal :: IOException -> IO Bool
        refuseSignal _ = pure False
    -- One bounded close attempt shared by the releases: the attempt
    -- is close-only, never a flush, inside the single close deadline
    -- above, so no bound moves.
    closeAttempt :: Handle -> IO (Maybe (Either IOException ()))
    closeAttempt handle =
      timeout hashCloseMicros (try (hClose handle) :: IO (Either IOException ()))
    -- Bounded release reporting observed evidence (see the top-level
    -- 'CloseEvidence'): the release is close-only, never a flush.
    -- Flushing here would be wrong twice over: on every path that
    -- reaches this release the write end carries no buffered bytes
    -- (the in-band write flushes explicitly before closing inside
    -- its own deadline, so the buffer is empty at release; a
    -- timed-out write never reaches this release — see
    -- 'disposeAbandonedWriteEnd'), and flushing the read end is
    -- an illegal operation that would fail a healthy release (the
    -- v38 positive regression). Only the completed release counts.
    -- A handle-state read after a failed release proves nothing
    -- about the device close, so the verdict never consults one:
    -- a completed release is clean and every failed release
    -- (including a vanished reader, which per the pinned base can
    -- be the device-close failure itself or mask it) stays
    -- unresolved. Ownership is threaded by the caller (an
    -- already-closed handle is passed as 'Nothing', never
    -- re-closed). The mapping is 'classifyCloseOutcome' above, so
    -- the check pins the exact production rule.
    closeReleased :: Handle -> IO CloseEvidence
    closeReleased handle = do
      outcome <- closeAttempt handle
      pure (classifyCloseOutcome outcome)
    -- Bounded reap with TERM-grace plus a committed forceful reap:
    -- the SIGKILL escalation already ran in 'cleanup', so while the
    -- child stays alive the poll only re-signals TERM (the first
    -- signal may have raced the spawn, and a TERM-resistant child
    -- is never assumed dead; only the owned still-unreaped handle
    -- is ever signalled) without an unbounded wait; once the grace
    -- is spent the cleanup commits to a blocking reap inside the
    -- force window instead of abandoning the child. Reports the
    -- confirmed exit code with the grace signals' own cleanliness,
    -- or Nothing: any I/O failure while polling still runs the
    -- reap to completion below (never abandons the child) but
    -- poisons the verdict to Nothing — a later confirmed exit
    -- cannot retroactively clean a failed poll, so no unknown ever
    -- becomes a pass here. A grace re-signal that itself fails is
    -- the same kind of hole: signal cleanliness is preserved
    -- independently of the exit code, and a failed grace keeps the
    -- honest unknown even when the reap below confirms an exit.
    reapBounded worker pollsLeft = do
      poll <- try (getProcessExitCode worker) :: IO (Either IOException (Maybe ExitCode))
      case poll of
        Right (Just code) -> pure (Just code, True)
        Right Nothing
          | pollsLeft <= 0 -> do
              mCode <- forceReap worker
              pure (mCode, True)
          | otherwise -> do
              clean <- graceSignal worker
              threadDelay hashCleanupPollMicros
              (mCode, restClean) <- reapBounded worker (pollsLeft - 1)
              pure (mCode, clean && restClean)
        Left _
          | pollsLeft <= 0 -> do
              -- A failed poll poisons the verdict even when the
              -- forceful reap below confirms an exit: the reap still
              -- runs to completion (the child is never abandoned)
              -- but its code is evidence with a hole in it, so the
              -- report stays the honest unknown.
              _ <- forceReap worker
              pure (Nothing, False)
          | otherwise -> do
              _ <- graceSignal worker
              threadDelay hashCleanupPollMicros
              _ <- reapBounded worker (pollsLeft - 1)
              pure (Nothing, False)
    -- One grace re-signal reporting its own cleanliness: a child
    -- that already exited needs no signal (a clean skip, never a
    -- failure — the poll above only just observed it alive), while
    -- an attempted delivery the platform refuses is a hole the
    -- cleanup verdict must not waive. The pid type is never named
    -- (see 'trySignal'): only its absence is observed.
    graceSignal :: ProcessHandle -> IO Bool
    graceSignal worker = do
      gone <- try (fmap isNothing (getPid worker)) :: IO (Either IOException Bool)
      case gone of
        Right True -> pure True
        Right False -> trySignal worker sigTERM
        Left _ -> pure False
    -- Forceful escalation: re-issue SIGKILL to the owned pid (the
    -- first escalation may have raced the spawn or a denial, and a
    -- TERM-resistant child is never assumed dead), then one
    -- committed blocking reap inside the force window.
    -- 'waitForProcess' definitively reaps the child, so success
    -- here is the confirmed exit code (true liveness: the wait
    -- consumed exactly the owned handle); expiry (or an I/O failure
    -- on the wait) is the honest unknown. Time-boxed and
    -- interruptible, reusing the same owned process handle and the
    -- same note contract as every other path. No signal is sent
    -- after the wait: signalling a reaped pid could name a recycled
    -- process.
    forceReap worker = do
      escalateKill worker
      mCode <- timeout hashForceMicros (try (waitForProcess worker) :: IO (Either IOException ExitCode))
      case mCode of
        Just (Right code) -> pure (Just code)
        _ -> pure Nothing
    -- Owned SIGKILL escalation through POSIX: the target is the
    -- 'getPid' pid of the still-unreaped owned handle (see
    -- 'trySignal'), so the helper can only ever name our child —
    -- an unreaped pid cannot be recycled by the kernel, and no
    -- signal runs after a confirmed reap on any path. No
    -- process-group kill, no table walk, no signal to anything
    -- else, no shell: the KILL delivery itself runs under the
    -- escalation deadline above (a backstop, never a wait), and a
    -- denied or failed delivery settles at the reap, never as a
    -- claimed kill. The test-only vectors pair this with @exec@
    -- single-process children, so the owned pid IS the resistant
    -- process and a confirmed reap is true liveness with no
    -- orphanable grandchild behind it.
    escalateKill :: ProcessHandle -> IO ()
    escalateKill worker = do
      _ <- timeout hashKillMicros (trySignal worker sigKILL)
      pure ()
    reapNote True = " (digest child reaped)"
    reapNote False = " (cleanup unknown: digest child not reaped)"


