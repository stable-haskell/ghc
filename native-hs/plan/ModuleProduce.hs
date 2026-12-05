-- SPDX-License-Identifier: Apache-2.0
-- | Structural whole-module producer: validated JSTG 'AstDoc' plus
-- caller-supplied per-block 'Plan's assemble into the frozen v2
-- finished-module request and its additive body contracts.
--
-- The producer owns every table meaning and cross-check; it never
-- trusts a caller-supplied list where the document settles the fact:
--
-- * the binding inventory is recomputed from the document's own
--   top-level binders, so a co-omitted entry cannot pass;
-- * every call target, constructor use, static argument and entry
--   resolves against the document's bindings, declared constructors,
--   declared externals or the accompanying import rows;
-- * block plans arrive from the code-emitter backend keyed by
--   (binding, local block label); a missing block plan refuses loudly
--   instead of falling back to Java STG lowering. Local labels are
--   lookup keys only: every looked-up plan must name its
--   module-global placement (generated-class owner plus the
--   document-order @"b"@-global label carried on the binding row), so
--   a plan naming a local label refuses at the lookup gate;
--
-- Scope is exactly the observed capture shapes (@Main.jstg.json@,
-- pinned GHC 9.14 -O0 -no-link, JSTG 2.2-draft): string items,
-- constructor right-hand sides, reentrant closures with formals,
-- updatable nullary CAFs, external references, and case-split bodies
-- with default/data/literal alternatives. Anything else — ticks,
-- lets, foreign or primcall operations, single-entry or jumped-to
-- updates, unboxed constructor layouts, rubbish literals, nested
-- calls in argument position, unproven constructor reference arguments,
-- or a missing exported flag — refuses explicitly. The plan bodies
-- themselves stay the emitter lane's work behind 'BlockPlans'.
--
-- Updatable nullary CAFs additionally register one Loader cell row
-- each in the statics table (kind @caf@, no constructor definition:
-- cells carry no payload, mirroring the envelope's static kind for
-- the own THUNK cell); the collection CAF join resolves exactly one
-- such method identity through that table, and any other CAF
-- population refuses there. Generated owners map dotted declaring
-- modules to slash binary form, never raw @A.B@.
module ModuleProduce
  ( BlockPlans
  , ProducedModule (..)
  , assembleConstructors
  , assembleImports
  , assembleLiterals
  , assembleStatics
  , bindingPlacement
  , produceModule
  , refImportSites
  , refValueStatics
  , skeletonPlacement
  , staticCharLiteral
  , topBindings
  , nubIdentKeyed
  ) where

import FinishedMethod (InfoKind (Function, Thunk))
import Control.Monad (unless, when)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt, DefaultAlt, LitAlt)
  , AstArg (AstLitArg, AstVar)
  , AstBinder
  , AstBind (AstBind)
  , AstConstructor (AstConstructor)
  , AstDoc
  , AstExpr (AstApp, AstCase, AstCon, AstLet, AstLetNoEscape, AstLit, AstOp, AstTick)
  , AstExternal (AstExternal)
  , AstIdent
  , AstItem (AstBindGroup, AstString)
  , AstLiteral (CharLiteral, DoubleBits, FloatBits, LabelLiteral, NullAddrLiteral, NumberLiteral, RubbishLiteral, StringLiteral)
  , AstOperation (PrimOp)
  , AstRhs (AstClosure, AstConRhs)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps, UnboxedLayout)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astConstructors
  , astExternals
  , astItems
  , astModule
  , astTycons
  , astUnit
  , binderExported
  , binderIdent
  , binderReps
  , identEntity
  , identModule
  , identName
  , identNamespace
  , identOrdinal
  , identParent
  , identUnit
  , repSpelling
  )
import ModuleBody
  ( BodyBlock (BodyBlock)
  , BodyContract (BodyContract)
  , BodyRole (EntryBlock, ResumeBlock)
  , CallFun (CallBinding, CallValue, CallPrimop)
  , CallSite (CallSite)
  , ConUse (ConUse, cuCon)
  , UpdateKind (Reentrant, Updatable)
  , validateBodyContract
  )
import ModuleCandidateRequest (lifecycleCandidate, lifecycleWorkerShape)
import ModuleCollection
  ( abIdentity
  , admitTopIdentity
  , binaryOwner
  , entitySpelling
  , nativeUniqueAdmitted
  , validateSpecialModule
  )
import StaticImportSource
import ModuleRequest
import ModuleLocalFunctionInfo (LocalFunctionInfo (lfiLabel), deriveLexicalInfosWithMembers, lexicalRouteIsStandalone)
import Data.Maybe (isNothing, isJust, fromMaybe)
import ModuleListConstructorLetLower
import ModuleAlgebraicInfo
import ModuleAlgebraicSource
import ModuleConstructorWorkerPlan (constructorWorkerShape,lowerConstructorWorkerPlan,workerConstructorRows,workerArity)
import ModuleLexicalInfo
import ModulePrivateInfo
import ModuleRefCaseLower (caseShape, supportedCaseShape, caseResumeLayout, caseGlobalRefs, unboxedCaseConstructor, schedPrivateCount)
import ModuleParkedInputLower (parkedBlockLayout, parkedFormalSpell, parkedInputShape, parkedPrivateCount)
import ModuleSchedSeq (schedSeqShape)
import ModuleRefTailLower (refForwardShape)
import ModuleRaiseTail (raiseTailShape)
import ModuleTerminalForward (TerminalForwardShape (tfsSpells), terminalForwardFacts, terminalForwardShape)
import ModuleStmSeq (StmRetryShape (srsSpells), StmWriteSeqShape (swsSpells), StmWriteValueShape (swvSpells), stmRaiseCafShape, stmRetryFacts, stmRetryShape, stmWriteSeqFacts, stmWriteSeqShape, stmWriteValueFacts, stmWriteValueShape)
import ModuleStmEntrySeq (entrySeqFacts, entrySeqOperandRefs, entrySeqResumes, entrySeqShape)
import ModuleStmEntrySeqBypass (bypassBranchFacts, bypassBranchOperandRefs, bypassBranchShape, bypassFacts, bypassOperandRefs, bypassResumes, bypassShape)
import ModuleStmEntrySeqForward (forwardFacts, forwardOperandRefs, forwardResumes, forwardShape)
import ModuleStmEntrySeqHandler (handlerFacts, handlerOperandRefs, handlerResumes, handlerShape)
import ModuleStmEntrySeqRebox (reboxFacts, reboxOperandRefs, reboxResumes, reboxShape)
import ModuleStmEntrySeqLiteral (literalFacts, literalOperandRefs, literalShape)
import ModuleStmEntrySeqWorker (StmWordForwardShape (..), StmWriteWordShape (..), entrySeqWordForwardFacts, entrySeqWorkerShape, entrySeqWriteWordFacts)
import ModuleStmMainLower (MainBindingKind (..), MainWMainProof (..), MainWMainTail (..), classifyMainBinding, mainMain1Proof, mainMain1Shape, mainRunContProof, mainRunContinuationShape, mainRunForwardShape, mainWMainProof, mainWMainShape, mainWRunCallee, mainWRunImportShape, mwmLevels, owedRunContinuationMessage, owedWRunFormalsMessage, printCallImportContracts, printValueStaticKeys)
import ModuleStmSatNest (satNestFacts, satNestOperandRefs, satNestShape)
import ModuleStmApp (catchRetryAppFacts, catchRetryAppShape, catchStmAppDiagnosis, catchStmAppShape, summarizeStmAppDiagnosis)
import ModuleStmAppLower (catchRetryAppOperandRefs, catchStmDirectDiagnosis, catchStmDirectOperandRefs, catchStmSatOperandRefs, entryClosureFormals, formalSpell)
import ModuleBoxedWordCall (analyzeBoxedWordCall, boxedWordCallShape, bwcCallee)
import ModuleFpFmaCallLower (fpFmaCallShape)
import ModuleDoubleFmaCallLower (doubleFmaCallShape)
import ModuleLazyListTakePlan (lazyListTakeSourceShape, lowerLazyListTakePlan, lazyListTakeSourceConstructors, lazyListTakeRefs)
import ModuleFpFmaLower (fpFmaShape)
import StaticFpPayload (staticFpPayloadFor)
import ModuleApplyTailLower (applyValueCallee, staticWordLiteral)
import ModuleRefTailJoin (RefBodyShape (..), refBodyShape)
import ModuleRefTailLower (voidPrimIdentity, externalFunctionValue)
import PlanModel (Plan, mName, mOwner, pDocHash, pMethod, pSrcHash)

-- Note [B3 Produce Key Pools]
-- Reference assembly used to dedup with 'nub' and probe call
-- targets with per-node linear 'elem' scans: @O(N^2)@ over module
-- bindings and body nodes. 'nubIdentKeyed' dedups in @O(N log N)@
-- over the canonical identity key with first-occurrence order, and
-- 'caseCalleeSet' funnels the per-node callee probe into one 'Set'
-- (See Note [B3 Native Plan Core Perf] in PlanModel).

-- | Order-preserving dedup over the canonical identity key: the
-- exact output of the old 'nub' in @O(N log N)@.
nubIdentKeyed :: [LM.Identity] -> [LM.Identity]
nubIdentKeyed = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member k seen = go seen xs
      | otherwise = x : go (Set.insert k seen) xs
      where
        k = LM.identityKey x

-- | Direct @catchSTM#@ application predicate for the producer guards:
-- the shape diagnosis admits, nothing else.
isDirectCatchStm :: AstDoc -> LM.Identity -> Bool
isDirectCatchStm doc ident =
  either (const False) (const True) (catchStmDirectDiagnosis doc ident)

-- | Per-block method plans supplied by the code-emitter backend,
-- keyed by (binding identity, producer-assigned block label).
type BlockPlans = [((LM.Identity, String), Plan)]

-- | The assembled outcome: the frozen v2 request plus one body
-- contract per planned (function/caf) binding.
data ProducedModule = ProducedModule
  { pmRequest :: ModuleRequest
  , pmContracts :: [BodyContract]
  } deriving (Eq, Show)

-- | Assemble a whole module from its validated document. Document and
-- source hashes bind every embedded plan; block plans come from the
-- emitter backend and are looked up, never invented.
produceModule :: AstDoc -> String -> String -> BlockPlans -> Either String ProducedModule
produceModule doc docHash srcHash plans = do
  checkHex64 "doc_sha256" docHash
  checkHex64 "source_sha256" srcHash
  admitted <- nativeUniqueAdmitted doc
  tops <- topBindings doc
  unless (map abIdentity admitted == [ident | (ident, _, _) <- tops])
    (Left "admission inventory disagrees with the top-level inventory")
  let inventory = [ident | (ident, _, _) <- tops]
      globalOwner = binaryOwner (astUnit doc) (astModule doc)
  ctors <- assembleConstructors doc
  entry <- programEntry doc tops
  (sib, skels, globals, extDecl) <- skeletonPlacement tops doc
  refCalls <- refImportSites doc tops extDecl
  imports <- assembleImports doc extDecl skels refCalls
  staticImports <- sourceStaticImports doc
  (statics, staticDefs) <- assembleStatics doc tops imports ctors
  refValues <- refValueStatics doc tops
  let refVals = refValues ++ [row | row <- staticImportRows staticImports, row `notElem` refValues]
  let staticsPlus = statics ++ refVals
      inventoryPlus = inventory ++ map LM.staticEntryId refVals
  lits <- assembleLiterals tops
  assembled <- mapM (assemblePlanned doc docHash srcHash plans inventory imports ctors sib extDecl skels globals globalOwner (stringIdsOf tops)) tops
  let request = ModuleRequest
        { mrUnit = astUnit doc
        , mrModule = astModule doc
        , mrDocHash = docHash
        , mrSrcHash = srcHash
        , mrBlockEntries = [ident | (ident, _, (_, True)) <- tops]
        , mrProgramEntry = entry
        , mrImports = imports
        , mrStatics = staticsPlus
        , mrStaticDefs = staticDefs
        , mrConstructors = ctors
        , mrLiterals = lits
        , mrBindings = [binding | (_, binding, _, _) <- assembled]
        , mrInventory = inventoryPlus
        , mrRefusedBindings = []
        , mrRefusedRefs = []
        -- Body alternatives ride only on plan-less REF bindings; every
        -- scalar binding carries an embedded plan and no alternative,
        -- enforced by 'requirePlanned' at validation.
        , mrBodyAlts = [alt | (_, _, _, Just alt) <- assembled]
        }
  -- Request-lane reconciliation: bindings whose bodies are
  -- import-wrapper transfers cannot pass the frozen request
  -- validator (its target gate pins own owner/unit/module, which no
  -- genuine import target satisfies by construction), so modules
  -- carrying them validate through the typed request mirror, which
  -- routes each embedded body by entry kind and is otherwise the
  -- frozen validator with the same checks and messages. Modules
  -- without special entries validate exactly as before.
  validateSpecialModule doc request
  let provided = inventoryPlus
      importIds = map LM.importId imports
      contracts = [contract | (_, _, Just contract, _) <- assembled]
  mapM_ (validateBodyContract provided importIds ctors) contracts
  pure (ProducedModule request contracts)

-- | External declared representation spells keyed by identity.
extReps :: [(LM.Identity, Integer, [String])] -> [(String, [String])]
extReps exts = [(LM.identityKey ident, reps) | (ident, _, reps) <- exts]

-- | Whether a top-level item takes an executable method plan:
-- reentrant closures with formals and updatable nullary CAFs. Strings
-- and constructor statics carry no code and never take a plan.
isPlannedItem :: TopItem -> Bool
isPlannedItem (TopClosure (FunClass _ _ _ _) _) = True
isPlannedItem (TopClosure (CafClass _ _) _) = True
isPlannedItem _ = False

-- | Assign module-global block labels across the planned skeletons in
-- document order: every block (entry first, then resume blocks) takes
-- the next global label, and each binding maps to its entry label plus
-- its per-block globals. Backend 'BlockPlans' keys stay per-binding
-- local labels, but every looked-up plan must name its module-global
-- label -- a local @bN@ label is never module-global placement, so a
-- plan naming one refuses at the lookup gate below instead of joining
-- under a colliding name.
assignGlobalLabels :: [(LM.Identity, [SkBlock])] -> [(String, (Integer, [Integer]))]
assignGlobalLabels skels = go 0 skels
  where
    go _ [] = []
    go next ((ident, blocks) : rest) =
      let count = toInteger (length blocks)
          labels = [next .. next + count - 1]
      in (LM.identityKey ident, (next, labels)) : go (next + count) rest

-- | Skeleton plus module-global labels for every planned binding:
-- the one authoritative block placement 'produceModule' joins. The
-- sibling, value and external tables derive from the same top-level
-- inventory in the same order, so selection, relocation and the
-- request share the placement instead of re-deriving labels.
skeletonPlacement
  :: [(LM.Identity, [String], (TopItem, Bool))]
  -> AstDoc
  -> Either String ([(String, ([String], Bool))], [(LM.Identity, [SkBlock])], [(String, (Integer, [Integer]))], [(LM.Identity, Integer, [String])])
skeletonPlacement tops doc = do
  sib <- sibTable tops
  val <- valTable tops
  extDecl <- extTable doc
  let plannedPairs = [(ident, item) | (ident, _, (item, _)) <- tops, isPlannedItem item]
  rawSkels <- mapM (\pair@(ident,_) -> if lifecycleWorkerShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if listConstructorLetShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if closedLetShape doc ident then do
    plan <- closedLetSource doc ident
    pure (ident, [SkBlock EntryBlock [] [] [] | _ <- closedLetMethods plan])
    else if lazyListTakeSourceShape doc ident then
    pure (ident, [SkBlock EntryBlock [] [] [], SkBlock EntryBlock [] [] []])
    -- The imported word-call CAF family is disjoint from the
    -- established case lanes (a PrimAlt-Int DEFAULT/I# body, never an
    -- algebraic or unboxed shape): it takes exactly one entry plus one
    -- word-result resume block, ahead of the scalar pair selection.
    else if boxedWordCallShape doc ident then
      pure (ident, [SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The terminal raise# worker rides an explicit single-block body
    -- alternative (no emitter plan): it must never reach the scalar
    -- skeleton below. The scheduling spine keeps its established
    -- supported-case skeleton (entry plus resumes plus private rows).
    else if raiseTailShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    -- The terminal-forward worker rides the same single-block body
    -- alternative as the raise worker it forwards to: one entry block,
    -- no resume blocks, no emitter plan.
    else if terminalForwardShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    -- The STM terminal-worker shapes ride exact single-block body
    -- alternatives with no emitter plan (like the raise/forward
    -- workers): their case scrutinee carries no result
    -- representations, so they must never reach the scalar skeleton
    -- extraction below, which would refuse the VOID-result primop.
    else if stmWriteSeqShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if stmWriteValueShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    -- The transact-then-observe worker bodies (write-word and
    -- word-forward) ride single-block entries: their void-result
    -- primop scrutinee must never reach the scalar skeleton
    -- extraction below, exactly like the sibling write guards above.
    else if entrySeqWorkerShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if stmRaiseCafShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if stmRetryShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if catchRetryAppShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if isDirectCatchStm doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    -- The sat-family @catchSTM#@ entry reserves its entry block plus
    -- the sibling sat-action private slot at @L+1@: the sat action
    -- MethodInfo lives at the private slot (see
    -- 'stmSatPrivateMethodInfos'), so a single-block skeleton would
    -- hand the next top-level entry the same @L+1@ global and trip
    -- the pair/global uniqueness gate. The assembler pins
    -- @labels == [label, label + 1]@ against this reservation.
    --
    -- The nested-sat @catchSTM#@ entry reserves its entry block plus
    -- FOUR sibling private slots at @L+1@ (child action), @L+2@
    -- (handler entry), @L+3@ (handler force) and @L+4@ (handler
    -- word-result): the four private MethodInfos live at the private
    -- slots (see 'stmSatNestPrivateMethodInfos'), so a shorter
    -- reservation would hand the next top-level entry a global a
    -- private row already claims. This guard precedes the single-sat
    -- guard: the lanes are disjoint by sat count (two versus one).
    -- The assembler pins
    -- @labels == [label, label + 1, label + 2, label + 3, label + 4]@
    -- against this reservation.
    else if satNestShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock EntryBlock [] [] [], SkBlock EntryBlock [] [] [], SkBlock EntryBlock [] [] [], SkBlock EntryBlock [] [] []])
    else if catchStmAppShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock EntryBlock [] [] []])
    -- The transact-then-observe entry-seq spine reserves its entry
    -- block plus its three resume blocks at @L+1@/@L+2@/@L+3@: the
    -- force-atom, force-read and terminal resume MethodInfos live at
    -- the resume slots (see 'entrySeqResumeInfos'), so the assembler
    -- pins @labels == [label, label + 1, label + 2, label + 3]@
    -- here. A shorter skeleton would hand a later top-level entry a
    -- global a resume row already claims and trip the pair/global
    -- uniqueness gate.
    else if entrySeqShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] [], SkBlock ResumeBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The retry-bypass branch value owns the entry block plus its
    -- single worker-case resume row at @L+1@: the box let is a
    -- constructor RHS allocated inline (see 'bypassBranchDiagnosis'),
    -- so no private row admits. The assembler pins
    -- @labels == [label, label + 1]@ against this reservation, beside
    -- the entry-seq guard and ahead of the STM diagnosis refusal and
    -- the caseShape fallthrough. The discriminator is disjoint from
    -- 'entrySeqShape' by proven family (worker-case branch versus
    -- transact-then-observe spine), so neither lane swallows the
    -- other.
    else if bypassBranchShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The no-newTVar retry-bypass entry owns the entry block plus
    -- its force resume row at @L+1@ and its terminal resume row at
    -- @L+2@: the force resume enters the owned worker's STM action
    -- and the terminal reboxes the unboxed int (see
    -- 'bypassDiagnosis'). The assembler pins
    -- @labels == [label, label + 1, label + 2]@ against this
    -- reservation, beside the branch guard and ahead of the STM
    -- diagnosis refusal and the caseShape fallthrough. The
    -- discriminator is disjoint from 'bypassBranchShape' by proven
    -- family (atomically scrutinee versus worker-application
    -- scrutinee), so neither lane swallows the other.
    else if bypassShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The int-forward wrapper owns the entry block plus its single
    -- word-result resume row at @L+1@: the entry applies the owned
    -- $w worker to the void token and the resume publishes the
    -- delivered word (see 'forwardDiagnosis'). The assembler pins
    -- @labels == [label, label + 1]@ against this reservation,
    -- beside the bypass guards and ahead of the STM diagnosis
    -- refusal and the caseShape fallthrough. The discriminator is
    -- disjoint from the bypass lanes by proven family (direct worker
    -- application versus atomically scrutinee or worker-case
    -- scrutinee), so no lane can swallow another.
    else if forwardShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The nullary literal worker owns one entry block: the method
    -- stages the source literal into the word lane and returns
    -- (see 'literalDiagnosis'). The assembler pins
    -- @labels == [label]@ against this reservation, beside the
    -- forward guard and ahead of the STM diagnosis refusal and the
    -- caseShape fallthrough. The discriminator is disjoint from the
    -- other STM lanes by proven family (nullary literal con versus
    -- worker application or scrutinee case), so no lane can swallow
    -- another.
    else if literalShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    -- The discard handler owns the entry block plus its single
    -- word-result resume row at @L+1@: the entry unwraps the lifted
    -- formal, enters the owned worker with the word, and the resume
    -- reboxes the delivered word (see 'handlerDiagnosis'). The
    -- assembler pins @labels == [label, label + 1]@ against this
    -- reservation. This guard sits AHEAD of the Main run-continuation
    -- guard below: the Main classifier matches the same outer
    -- unbox-case family, but the handler requires the inner direct
    -- worker-application case plus the sat rebox terminal, which the
    -- Main sat-let tails lack (verified per binding against the Main
    -- capture). Family plus order keeps both sides.
    else if handlerShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The solo-rebox wrapper owns the entry block plus its single
    -- word-result resume row at @L+1@: the void-only worker case with
    -- the sat rebox let and the @MkSolo#@ terminal, which the Main
    -- rebox tails lack (their worker takes @[void#, (##)]@). Family
    -- plus order keeps both sides.
    else if reboxShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The STM Main wrapper and forward families ride single-block
    -- entries: each takes exactly one global and pins
    -- @labels == [label]@. A @run*1@ continuation entry reserves its
    -- entry block plus its two resume blocks at @L+1@/@L+2@: the
    -- coordinator-placed resume declarations (see 'mainExtraDecls')
    -- name the resume methods @b\<L+1\>@/@b\<L+2\>@, so a
    -- single-block skeleton would hand the next top-level entry the
    -- same @L+1@ global and trip the pair/global uniqueness gate.
    -- The assembler pins @labels == [label, label + 1, label + 2]@
    -- against this reservation.
    else if mainWRunImportShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if mainRunForwardShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if mainRunContinuationShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The sequencing driver reserves its entry block plus N worker
    -- resume blocks at @L+1..L+N@ plus three print rows per level
    -- after them (outer THUNK, inner THUNK, hput resume), so each
    -- level owns @L+N+3*(i-1)+{1,2,3}@. A shorter skeleton would hand
    -- a later top-level entry a global a resume row already claims.
    else if mainWMainShape doc ident then case mainWMainProof doc ident of
      Left why -> Left ("STM Main driver placement disagrees with source: " ++ why)
      Right proof -> pure (ident, SkBlock EntryBlock [] [] [] : replicate (4 * length (mwmLevels proof)) (SkBlock ResumeBlock [] [] []))
    -- The unit continuation keeps its entry block plus its single
    -- resume block at @L+1@ for the same uniqueness reason.
    else if mainMain1Shape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])
    -- The parked input families reserve the entry block plus one
    -- resume block per suspension site (see 'parkedResumeLayout'):
    -- the awaitPark yield, the readerChild wait/emit/put chain
    -- and the $wprog sat capture each own their resume globals,
    -- while the four foreign leaves ride single-block entries. A
    -- shorter skeleton would hand a later top-level entry a
    -- global a resume row already claims and trip the pair/global
    -- uniqueness gate. The discriminator is a whole-program body
    -- proof, disjoint from every STM/Main lane, so no other
    -- family can misroute here.
    -- The parked input families reserve the entry block, one
    -- resume block per suspension site, plus the $wprog
    -- sat-action private block: the private FUNCTION row lives
    -- at the global after the resumes (see 'parkedMethodInfos'),
    -- so the reservation must hold it or a later entry would
    -- claim a row a resume already owns.
    else if parkedInputShape doc ident then do
      layout <- case parkedBlockLayout doc ident of
        Left why -> Left ("internal: parked skeleton without a source-proven layout: " ++ LM.identityKey ident ++ ": " ++ why)
        Right found -> Right found
      privates <- case parkedPrivateCount doc ident of
        Left why -> Left ("internal: parked skeleton without a source-proven private count: " ++ LM.identityKey ident ++ ": " ++ why)
        Right found -> Right found
      pure (ident, SkBlock EntryBlock [] [] [] : [SkBlock ResumeBlock [] [] [] | _ <- layout]
        ++ replicate privates (SkBlock EntryBlock [] [] []))
    else if supportedCaseShape doc ident then do
    rs <- caseResumeLayout doc ident
    if schedSeqShape doc ident then do
      privates <- schedPrivateCount doc ident
      pure (ident, SkBlock EntryBlock [] [] [] : [SkBlock ResumeBlock [] [] [] | _ <- rs]
        ++ replicate privates (SkBlock EntryBlock [] [] []))
    else pure (ident, SkBlock EntryBlock [] [] [] : [SkBlock ResumeBlock [] [] [] | _ <- rs])
    else if lexicalShape doc ident then do
      (infos, locals)<-deriveLexicalInfosWithMembers doc ident 0
      let entryRows=[row | row<-infos, isNothing (lexicalInfoFunction row)]
          memberRows=[row | row<-infos, isJust (lexicalInfoFunction row)]
          rowBlock row=SkBlock (case row of LexicalThunkInfo{}->EntryBlock;LexicalResumeInfo{}->ResumeBlock) [] [] []
      pure (ident,SkBlock EntryBlock [] [] []
        :map rowBlock entryRows
        ++replicate (length locals) (SkBlock EntryBlock [] [] [])
        ++map rowBlock memberRows)
    else if constructorWorkerShape doc ident || algebraicTreeMainShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
    else if algebraicFunctionShape doc ident then do
      infos<-deriveAlgebraicFunctionInfos doc ident 0
      pure (ident,SkBlock EntryBlock [] [] []:[SkBlock (case row of AlgebraicThunkInfo{}->EntryBlock;AlgebraicResumeInfo{}->ResumeBlock) [] [] [] | row<-infos])
    else skeletonOf sib val (extReps extDecl) pair) plannedPairs
  -- Only the closed tail alternative owns generic value calls. Scalar
  -- skeletons retain their direct-call admission and import checks.
  let skels = [(ident, map (valueCalls ident) blocks) | (ident, blocks) <- rawSkels]
      valueCalls ident block = case refBodyShape doc ident of
        Nothing -> block
        Just _ -> block { skCalls = map generic (skCalls block) }
      generic (SkFun fun arity args results)
        | applyValueCallee doc fun arity = SkValue fun arity args results
      generic call = call
  pure (sib, skels, assignGlobalLabels skels, extDecl)

-- | Authoritative block placement for one planned binding: the
-- document-order entry global, the per-block module-global labels in
-- block order, and the skeleton roles in block order. The pair bridge
-- selects, relocates and requests against this placement before
-- projection, so the one allocator owns every label it uses.
bindingPlacement :: AstDoc -> LM.Identity -> Either String (Integer, [Integer], [BodyRole])
bindingPlacement doc ident = do
  tops <- topBindings doc
  (_, skels, globals, _) <- skeletonPlacement tops doc
  blocks <- case lookup ident skels of
    Just found -> Right found
    Nothing -> Left ("block placement without a planned binding: " ++ LM.identityKey ident)
  (entryGlobal, blockGlobals) <- case lookup (LM.identityKey ident) globals of
    Just found -> Right found
    Nothing -> Left ("internal: planned binding without a module-global placement: " ++ LM.identityKey ident)
  pure (entryGlobal, blockGlobals, map skRole blocks)

-- | Declared VALUE representations per top-level identity key: a
-- lifted closure is a lifted value even when it returns @Int#@, and an
-- address item is an address value. Result reps stay with the sibling
-- call table, which answers call agreement; values replay binder
-- spells, with empty meaning VOID.
valTable :: [(LM.Identity, [String], (TopItem, Bool))] -> Either String [(String, [String])]
valTable tops = mapM repOf tops
  where
    repOf (ident, reps, _) = case reps of
      [] -> Right (LM.identityKey ident, [])
      [rep] -> Right (LM.identityKey ident, [rep])
      _ -> Left ("top-level binder without exactly one value representation: " ++ LM.identityKey ident)

-- | Constructor identity from a constructor-entity identifier.
conIdentOf :: AstIdent -> Either String LM.Identity
conIdentOf ident = do
  unless (identEntity ident == ConstructorEntity)
    (Left "constructor reference names a non-constructor entity")
  unit <- requireField "constructor.unit" (identUnit ident)
  modul <- requireField "constructor.module" (identModule ident)
  pure (LM.Identity "constructor" unit modul
    (identName ident) (identNamespace ident)
    (fmap fromInteger (identOrdinal ident)) (identParent ident))

-- | Tycon identity from a tycon-entity identifier. The entity gate
-- stays closed: tycons decode through their own gate, never as
-- constructors, and the key stays producer-internal.
tyconIdentOf :: AstIdent -> Either String LM.Identity
tyconIdentOf ident = do
  unless (identEntity ident == TyconEntity)
    (Left "tycon reference names a non-tycon entity")
  unit <- requireField "tycon.unit" (identUnit ident)
  modul <- requireField "tycon.module" (identModule ident)
  pure (LM.Identity "tycon" unit modul
    (identName ident) (identNamespace ident)
    (fmap fromInteger (identOrdinal ident)) (identParent ident))

-- | Static definition argument from a constructor argument. Only
-- shapes the v2 static-argument codec can carry are admitted:
-- top-level references resolve to the address, constructor or
-- binding pool; @null-addr@ passes through; label literals intern
-- against the literal table. Number literals admit as static words,
-- and character literals admit as their codepoint word
-- (See Note [Static char literal]). String, float and double
-- literals have no static-argument shape and refuse. New external
-- value references require exact source-field provenance; callable imports
-- are not admitted as static constructor arguments.
staticArgOf :: AstDoc -> LM.Identity -> LM.Identity -> Int -> [LM.Identity] -> [LM.Identity] -> [LM.Identity] -> [LM.Identity] -> AstArg -> Either String LM.StaticArg
staticArgOf doc def con position addrIds ctorIds bindingIds _importIds (AstVar v) = do
  ident <- refIdent "static argument" v
  let key = LM.identityKey ident
      member pool = key `elem` map LM.identityKey pool
  if member addrIds
    then Right (LM.ArgStatic ident "addr")
    else if member ctorIds
      then Right (LM.ArgStatic ident "constructor")
      else if member bindingIds
        then Right (LM.ArgStatic ident "binding")
        else fst <$> sourceStaticReference doc def con position v
staticArgOf _ _ _ _ _ _ _ _ (AstLitArg lit@NumberLiteral{}) =
  LM.ArgWord . show <$> staticWordLiteral lit
staticArgOf _ _ _ _ _ _ _ _ (AstLitArg (CharLiteral text)) =
  LM.ArgWord . show <$> staticCharLiteral text
staticArgOf _ _ _ _ _ _ _ _ (AstLitArg NullAddrLiteral) = Right LM.ArgNullAddr
staticArgOf _ _ _ _ _ _ _ _ (AstLitArg (LabelLiteral name _)) = Right (LM.ArgLabel name)
staticArgOf _ _ _ _ _ _ _ _ (AstLitArg lit) =
  Left ("constructor argument literal has no static-argument shape (" ++ litKindOf lit ++ ")")

-- Note [Static char literal]
-- A 'CharLiteral' carries one Unicode codepoint: canonical JSTG JSON
-- spells the decimal codepoint text (see the @char@ arm of
-- 'readAstDoc'), while in-memory producers spell the character
-- itself (see 'ustgLitDoc'). Both spellings decode to the same
-- 32-bit codepoint word -- exactly how @C#@ fields and the RTS carry
-- @Char#@ -- so the static-argument codec admits the literal as
-- 'LM.ArgWord'. Anything else refuses fail-closed: an unparseable
-- spelling, or a codepoint outside 0..0x10FFFF, never becomes a
-- word, and every other non-word literal keeps its existing
-- refusal in 'staticArgOf'. 'ModuleEnvelope' reuses this decoder
-- (it shares the request construction); the Hello packager carries
-- its own copy because its build closure never imports this module.
staticCharLiteral :: String -> Either String Integer
staticCharLiteral text = case (reads text :: [(Integer, String)]) of
  [(n, "")] | n >= 0, n <= 0x10FFFF -> Right n
  _ -> case text of
    [c] -> Right (toInteger (fromEnum c))
    _ -> Left ("static char literal is not a Unicode codepoint: " ++ text)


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

-- | Identity of a reference that must name a table entry: locals
-- (formals, scrutinee and pattern variables) carry no unit or module
-- and refuse, since no table can name them.
refIdent :: String -> AstIdent -> Either String LM.Identity
refIdent ctx ident = do
  unit <- requireField (ctx ++ ".unit") (identUnit ident)
  modul <- requireField (ctx ++ ".module") (identModule ident)
  pure (LM.Identity (entitySpelling (identEntity ident)) unit modul
    (identName ident) (identNamespace ident)
    (fmap fromInteger (identOrdinal ident)) (identParent ident))

requireField :: String -> Maybe String -> Either String String
requireField _ (Just text)
  | not (null text) = Right text
requireField field _ = Left ("reference lacks " ++ field)

-- | Per-formal runtime representation spellings, one entry per
-- formal so positions stay aligned with the declared arity. A formal
-- with no declared representations is VOID (erased before any machine
-- emission) and contributes the @"void"@ spelling; more than one
-- representation refuses, since the writer replays one word per
-- argument. The observed Hello @main1@ carries exactly this shape: a
-- single VOID formal.
formalArgReps :: LM.Identity -> [AstBinder] -> Either String [String]
formalArgReps ident binders = concat <$> mapM one binders
  where
    one binder = case binderReps binder of
      [] -> Right ["void"]
      [rep] -> Right [repSpelling rep]
      _ -> Left ("formal without exactly one representation: " ++ LM.identityKey ident)

litKindOf :: AstLiteral -> String
litKindOf (NumberLiteral _ _) = "number"
litKindOf (CharLiteral _) = "char"
litKindOf (StringLiteral _) = "string"
litKindOf NullAddrLiteral = "null-addr"
litKindOf (FloatBits _) = "float-bits"
litKindOf (DoubleBits _) = "double-bits"
litKindOf (RubbishLiteral _) = "rubbish"
litKindOf (LabelLiteral _ _) = "label"

-- | 64-character hexadecimal document and source hashes, mirroring
-- the admission emitter's gate.
checkHex64 :: String -> String -> Either String ()
checkHex64 ctx text =
  unless (length text == 64 && all isHexChar text)
    (Left (ctx ++ " is not 64-hex"))
  where
    isHexChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- | Declared constructors with their tags and field representations.
-- Canonical zero/one unboxed products belong to source case bank contracts,
-- so they emit no boxed table row. Other unboxed layouts refuse.
-- Every constructor's tycon must be declared with a matching tag.
assembleConstructors :: AstDoc -> Either String [LM.Constructor]
assembleConstructors doc = do
  tyconTable <- mapM convertTycon (astTycons doc)
  ctors <- mapM convert (filter (not . unboxedCaseConstructor) (astConstructors doc))
  mapM_ (checkTycon tyconTable) ctors
  pure ctors
  where
    convert (AstConstructor ident _ tag _ layout) = do
      con <- conIdentOf ident
      reps <- case layout of
        FieldReps fields -> pure (map repSpelling fields)
        UnboxedLayout kind -> Left ("unboxed constructor layout is outside the producer scope: " ++ kind)
      pure (LM.Constructor con (fromInteger tag) reps)
    convertTycon (AstTycon ident entries) = do
      con <- tyconIdentOf ident
      tags <- mapM convertEntry entries
      pure (LM.identityKey con, tags)
    convertEntry (ident, tag) = do
      con <- conIdentOf ident
      pure (LM.identityKey con, tag)
    checkTycon table ctor = do
      tycon <- tyconOf (LM.ctorId ctor)
      case lookup tycon table of
        Nothing -> Left "constructor tycon is not declared"
        Just tags -> case lookup (LM.identityKey (LM.ctorId ctor)) tags of
          Just tag | tag == toInteger (LM.ctorTag ctor) -> Right ()
          Just _ -> Left "constructor tag disagrees with its tycon table entry"
          Nothing -> Left "constructor is missing from its tycon table entry"
    tyconOf con = do
      let matches =
            [ LM.identityKey ident
            | AstConstructor cid tycon _ _ _ <- astConstructors doc
            , sameCon cid con
            , Right ident <- [tyconIdentOf tycon]
            ]
      case matches of
        (key : _) -> Right key
        [] -> Left "constructor lacks a declaration"
    sameCon cid con = case conIdentOf cid of
      Right ident -> LM.identityKey ident == LM.identityKey con
      Left _ -> False

-- | Declared result representations per top-level identity key,
-- plus whether the binding is callable: functions and CAFs declare
-- their type reps; address bindings denote addresses; static
-- constructor cells denote lifted references.
sibTable :: [(LM.Identity, [String], (TopItem, Bool))] -> Either String [(String, ([String], Bool))]
sibTable tops = mapM repOf tops
  where
    repOf (ident, _, (item, _)) = case item of
      TopString _ -> Right (LM.identityKey ident, (["addr"], False))
      TopStatic _ _ -> Right (LM.identityKey ident, (["lifted"], False))
      TopClosure (FunClass _ _ _ resultReps) _ -> Right (LM.identityKey ident, (resultReps, True))
      TopClosure (CafClass _ resultReps) _ -> Right (LM.identityKey ident, (resultReps, True))

-- | Declared externals with their arities and representation spells.
-- Externals are global by the reader's gate; representation spells
-- are required here because both calls and value uses replay them.
-- A dead-end marker never decides admission: a bottoming callee GHC
-- proved never to return is an ordinary callable with proven arity
-- and representations, and calls to it lower through the existing
-- call machinery with those proven facts.
extTable :: AstDoc -> Either String [(LM.Identity, Integer, [String])]
extTable doc = do
  unless (length [() | AstExternal ident _ _ _ _ _ <- astExternals doc,
                      ident == voidPrimIdentity] <= 1)
    (Left "erased void# has duplicate external declarations")
  mapM convert (astExternals doc)
  where
    convert (AstExternal ident arity lifecycle details reps _) = do
      ext <- refIdent "external" ident
      -- This reserved value has no runtime cell. Validate its declaration
      -- before omitting its import below: erasure must not hide contradictory
      -- source metadata. Other identities, including namesakes, stay ordinary.
      when (ident == voidPrimIdentity) $
        unless (arity == 0 && lifecycle == "absent" && details == "other"
                && reps == Just [])
          (Left "erased void# has a contradictory external declaration")
      -- A missing representation list refuses: the declaration is
      -- absent. An empty list is the valid VOID shape (observed
      -- @void#@): it contributes the @"void"@ spelling, never a word.
      case reps of
        Just fields -> pure (ext, arity, map repSpelling fields)
        Nothing -> Left ("external without declared representations: " ++ LM.identityKey ext)

-- | Skeleton call before table resolution: the callee identity as
-- written, the call arity, the actual argument representation spells
-- and the use-site expected result spells.
data SkCall
  = SkFun AstIdent Int [String] [String]
  | SkValue AstIdent Int [String] [String]
  | SkPrim String Int [String] [String]
  deriving (Eq, Show)

-- | One structural block: its role, its call sites, the constructors
-- it allocates and the data alternatives it matches.
data SkBlock = SkBlock
  { skRole :: BodyRole
  , skCalls :: [SkCall]
  , skCons :: [AstIdent]
  , skAlts :: [AstIdent]
  } deriving (Eq, Show)

-- | Scope of representation spells for value resolution, keyed by
-- local name, namespace and ordinal.
type Scope = [((String, String, Maybe Integer), [String])]

-- | Representation environment for extraction: the local scope plus
-- the sibling and external declared spells.
data RepEnv = RepEnv
  { reScope :: Scope
  , reVal :: [(String, [String])]
  , reExt :: [(String, [String])]
  }

-- | Structural block segmentation of one planned binding body. Only
-- the observed shapes segment: a top-level case splits into an entry
-- block for the scrutinee plus one resume block per alternative;
-- anything else is a single entry block. Nested cases, lets and
-- ticks refuse.
extractSkeleton :: RepEnv -> [String] -> AstExpr -> Either String [SkBlock]
extractSkeleton env tailReps body = case body of
  AstCase scrut binder _ alts -> do
    bReps <- reqBinderReps "case binder" binder
    (calls, cons, _) <- headParts env bReps scrut
    -- The case binder scopes over the alternatives (not the
    -- scrutinee): a resume body may name it, so it joins the scope
    -- the alternatives segment against.
    let env' = env { reScope = (scopeKey (binderIdent binder), bReps) : reScope env }
    altBlocks <- mapM (altBlock env' tailReps bReps) alts
    pure (SkBlock EntryBlock calls cons [] : altBlocks)
  _ -> do
    (calls, cons, _) <- headParts env tailReps body
    pure [SkBlock EntryBlock calls cons []]

-- | One alternative becomes one resume block. Data alternatives must
-- name declared constructors; literal alternatives must agree with
-- the case binder spells.
altBlock :: RepEnv -> [String] -> [String] -> AstAlt -> Either String SkBlock
altBlock env tailReps bReps (AstAlt con binders rhs) = do
  dataCons <- case con of
    DefaultAlt -> pure []
    DataAlt c -> pure [c]
    LitAlt lit -> do
      r <- litRep lit
      unless (r `elem` bReps) (Left "literal alternative disagrees with the case binder")
      pure []
  bScope <- mapM altBinder binders
  (calls, cons, _) <- headParts (env { reScope = bScope ++ reScope env }) tailReps rhs
  pure (SkBlock ResumeBlock calls cons dataCons)
  where
    altBinder b = do
      reps <- reqBinderReps "pattern binder" b
      pure (scopeKey (binderIdent b), reps)

-- | Calls and constructor uses of one straight-line head: an
-- application, a primop, a constructor allocation, or a bare formal
-- scrutinee. Anything else refuses.
headParts :: RepEnv -> [String] -> AstExpr -> Either String ([SkCall], [AstIdent], [AstIdent])
headParts env expected expr = case expr of
  AstApp fun args -> do
    argReps <- mapM (valueRep env) args
    pure ([SkFun fun (length args) argReps expected], [], [])
  AstOp (PrimOp name) args reps _ -> do
    unless (not (null name)) (Left "primop without a name")
    argReps <- mapM (valueRep env) args
    let rreps = map repSpelling reps
    unless (not (null rreps)) (Left "primop without result representations")
    unless (rreps == expected) (Left "primop result disagrees with its use site")
    pure ([SkPrim name (length args) argReps rreps], [], [])
  AstOp _ _ _ _ -> Left "primcall and foreign operations are outside the producer scope"
  AstCon con args _ -> do
    mapM_ (valueRep env) args
    pure ([], [con], [])
  -- A bare variable body has no 'AstExpr' shape: the reader admits no
  -- variable expression tag, so this case is unreachable by construction.
  AstLit _ -> Left "literal body is outside the producer scope"
  AstCase _ _ _ _ -> Left "nested case is outside the producer scope"
  AstLet _ _ _ -> Left "let is outside the producer scope"
  AstLetNoEscape _ _ _ -> Left "let-no-escape is outside the producer scope"
  AstTick _ _ -> Left "tick is outside the producer scope"

scopeKey :: AstIdent -> (String, String, Maybe Integer)
scopeKey ident = (identName ident, identNamespace ident, identOrdinal ident)

-- | Binder representation spellings for one scope entry. Empty is
-- the valid VOID shape (erased before any machine emission); the
-- single live spelling replays one machine word.
reqBinderReps :: String -> AstBinder -> Either String [String]
reqBinderReps _ binder = Right (map repSpelling (binderReps binder))

-- | Resolve one skeleton call to a contract call site. Sibling
-- callees must be callable bindings whose declared result agrees
-- with the use site; external callees resolve against the import
-- rows. Anything else refuses: the writer never invents a target.
resolveCall
  :: [(String, ([String], Bool))]
  -> [(LM.Identity, Integer, [String])]
  -> [LM.Import]
  -> SkCall
  -> Either String CallSite
resolveCall sib extDecl imports call = case call of
  SkPrim name arity argReps resultReps ->
    Right (CallSite (CallPrimop name) arity argReps resultReps)
  SkValue fun arity argReps expected -> do
    ident <- refIdent "value application" fun
    Right (CallSite (CallValue ident) arity argReps expected)
  SkFun fun arity argReps expected -> do
    ident <- refIdent "call target" fun
    let key = LM.identityKey ident
    case lookup key sib of
      Just (reps, True) -> do
        unless (reps == expected)
          (Left ("call result disagrees with the callee declaration: " ++ key))
        Right (CallSite (CallBinding ident) arity argReps reps)
      Just (_, False) ->
        Left ("call target is not a callable binding: " ++ key)
      Nothing -> case lookup key extKeys of
        Just _ -> do
          let declared = importReps key
          unless (declared == expected)
            (Left ("call result disagrees with the external declaration: " ++ key))
          Right (CallSite (CallBinding ident) arity argReps declared)
        Nothing -> Left ("call target names nothing the module provides: " ++ key)
  where
    extKeys = [(LM.identityKey ident, reps) | (ident, _, reps) <- extDecl]
    importReps key = case [reps | imp <- imports, LM.identityKey (LM.importId imp) == key, Just reps <- [LM.importResultReps imp]] of
      (reps : _) -> reps
      [] -> []

-- | All variable identities mentioned by value positions in one
-- expression: call targets and arguments, constructor arguments,
-- scrutinees. Binders are excluded: they bind, not reference.
collectVars :: AstExpr -> [AstIdent]
collectVars expr = case expr of
  AstApp fun args -> fun : concatMap argVars args
  AstLit _ -> []
  AstCon con args _ -> con : concatMap argVars args
  AstOp _ args _ _ -> concatMap argVars args
  AstCase scrut _ _ alts -> collectVars scrut ++ concatMap altVars alts
  AstLet _ binds body -> concatMap bindVars binds ++ collectVars body
  AstLetNoEscape _ binds body -> concatMap bindVars binds ++ collectVars body
  AstTick _ body -> collectVars body
  where
    argVars (AstVar v) = [v]
    argVars (AstLitArg _) = []
    altVars (AstAlt con _ rhs) = altCon con ++ collectVars rhs
    altCon (DataAlt c) = [c]
    altCon _ = []
    bindVars (AstBind _ rhs) = collectFromRhs rhs
    collectFromRhs (AstClosure _ _ _ _ body _ _) = collectVars body
    collectFromRhs (AstConRhs _ con args _) = con : concatMap argVars args

-- | Binders bound inside one body: the case binder and scrutinee
-- binders, pattern binders and let-bound binders, recursively.
-- Anything referenced but bound by neither the formals nor this set
-- is a capture the writer must save.
collectBinders :: AstExpr -> [AstIdent]
collectBinders expr = case expr of
  AstApp _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp _ _ _ _ -> []
  AstCase scrut binder _ alts ->
    collectBinders scrut ++ binderIdent binder : concatMap altBinders alts
  AstLet _ binds rest -> concatMap bindBinders binds ++ collectBinders rest
  AstLetNoEscape _ binds rest -> concatMap bindBinders binds ++ collectBinders rest
  AstTick _ rest -> collectBinders rest
  where
    altBinders (AstAlt _ binders rhs) =
      map binderIdent binders ++ collectBinders rhs
    bindBinders (AstBind binder rhs) =
      binderIdent binder : collectFromRhs rhs
    collectFromRhs (AstClosure _ _ _ _ body _ _) = collectBinders body
    collectFromRhs (AstConRhs _ _ _ _) = []

-- | Skeleton segmentation for one planned binding: formal scope from
-- its argument binders, expected tail spells from its declared
-- result.
skeletonOf
  :: [(String, ([String], Bool))]
  -> [(String, [String])]
  -> [(String, [String])]
  -> (LM.Identity, TopItem)
  -> Either String (LM.Identity, [SkBlock])
skeletonOf _sib val ext (ident, item) = case item of
  TopClosure (FunClass _ args _ resultReps) rhs -> do
    scope <- formalScope args
    body <- closureBody ident rhs
    blocks <- withBinding ident (extractSkeleton (RepEnv scope val ext) resultReps body)
    pure (ident, blocks)
  TopClosure (CafClass _ resultReps) rhs -> do
    body <- closureBody ident rhs
    blocks <- withBinding ident (extractSkeleton (RepEnv [] val ext) resultReps body)
    pure (ident, blocks)
  _ -> Left ("internal: skeleton of an unplanned binding: " ++ LM.identityKey ident)

-- | Prefix a skeleton refusal with the planned binding key, so the
-- envelope diagnostic names the concrete poisoner instead of
-- reporting an anonymous scope violation. Admission behavior is
-- unchanged: failures still refuse, only with provenance.
withBinding :: LM.Identity -> Either String a -> Either String a
withBinding ident (Left e) = Left (LM.identityKey ident ++ ": " ++ e)
withBinding _ (Right x) = Right x

formalScope :: [AstBinder] -> Either String Scope
formalScope args = mapM entry args
  where
    entry binder = do
      reps <- reqBinderReps "formal" binder
      pure (scopeKey (binderIdent binder), reps)

closureBody :: LM.Identity -> AstRhs -> Either String AstExpr
closureBody _ (AstClosure _ _ _ _ body _ _) = Right body
closureBody ident _ = Left ("internal: planned binding without a closure body: " ++ LM.identityKey ident)

-- | Value representation of one argument: scoped formals and pattern
-- variables first, then sibling declared results, then external
-- declared spells. Exactly one spell is required everywhere: the
-- writer replays one machine word or reference per argument.
valueRep :: RepEnv -> AstArg -> Either String String
valueRep env arg = case arg of
  AstLitArg lit -> litRep lit
  AstVar v -> case lookup (scopeKey v) (reScope env) of
    Just [rep] -> Right rep
    Just [] -> Right "void"
    Just _ -> Left "scoped binder without exactly one representation"
    Nothing -> do
      ident <- refIdent "argument" v
      let key = LM.identityKey ident
      -- A sibling used as a VALUE replays its declared binder
      -- spell: a lifted closure stays lifted even when it returns
      -- @Int#@. Call agreement against result reps lives in
      -- 'resolveCall', not here.
      case lookup key (reVal env) of
        Just [rep] -> Right rep
        Just [] -> Right "void"
        Just _ -> Left ("referenced binding without exactly one value representation: " ++ key)
        Nothing -> case lookup key (reExt env) of
          Just [rep] -> Right rep
          Just [] -> Right "void"
          Just _ -> Left ("referenced external without exactly one representation: " ++ key)
          Nothing -> Left ("argument names nothing in scope: " ++ key)

-- | Machine representation of one literal value.
litRep :: AstLiteral -> Either String String
litRep (NumberLiteral typ _)
  | typ `elem` ["int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64", "float", "double"] = Right typ
  | otherwise = Left ("number literal without a representation spelling: " ++ typ)
litRep (CharLiteral _) = Right "word"
litRep (StringLiteral _) = Right "addr"
litRep NullAddrLiteral = Right "addr"
litRep (FloatBits _) = Right "float"
litRep (DoubleBits _) = Right "double"
litRep (LabelLiteral _ _) = Right "addr"
litRep (RubbishLiteral _) = Left "rubbish literal has no representation"

-- | Import rows from the declared externals plus every call site.
-- Each external called at least once contributes the agreed call
-- arity and representations: all of its call sites must agree, and
-- the agreed result must match the external's declared spells. An
-- external only referenced as a value contributes no runtime Info import:
-- its source-proven cell belongs in the statics table instead. Unused
-- declarations and the erased void# token likewise contribute no import.
-- Callable rows preserve external-declaration order. A called STM Main
-- @$wrun*@ callee instead agrees against its wrapper's declared CALL
-- result (see 'wrunWrapperResults'); every other callee agrees against
-- its own declared spells.
-- | Declared CALL results per STM Main @$wrun*@ callee, from the
-- classified document inventory: the wrapper binding's own declared
-- result (source-derived, never a generated name or a literal). The
-- agreement lane in 'assembleImports' checks @$wrun*@ rows against
-- these instead of the callee external's declared value reps.
wrunWrapperResults
  :: AstDoc
  -> [(LM.Identity, [String], (TopItem, Bool))]
  -> [(LM.Identity, [String])]
wrunWrapperResults doc tops =
  [(callee, closureResultReps cls)
  | (ident, _, (TopClosure cls _, _)) <- tops
  , mainWRunImportShape doc ident
  , Right callee <- [mainWRunCallee doc ident]]

assembleImports
  :: AstDoc
  -> [(LM.Identity, Integer, [String])]
  -> [(LM.Identity, [SkBlock])]
  -> [(AstIdent, Int, [String], [String])]
  -> Either String [LM.Import]
assembleImports doc extDecl skels refCalls = do
  tops <- topBindings doc
  let wrunAgreements = wrunWrapperResults doc tops
  when (any ((== voidPrimIdentity) . callFun) calls)
    (Left "erased void# cannot be an import callee")
  mapM (importRow wrunAgreements) [entry | entry@(ident, _, _) <- extDecl,
                         any ((== LM.identityKey ident) . funKey . callFun) calls]
  where
    callFun (fun, _, _, _) = fun
    calls =
      [ (fun, arity, argReps, expected)
      | (_, blocks) <- skels
      , SkBlock _ skcalls _ _ <- blocks
      , SkFun fun arity argReps expected <- skcalls
      ] ++ refCalls
    importRow agrees (ext, declaredArity, declaredReps) = do
      extKey <- Right (LM.identityKey ext)
      let sites = [(arity, argReps, expected) | (fun, arity, argReps, expected) <- calls, funKey fun == extKey]
      case sites of
        [] -> Left "internal: import without a source call site"
        (first : rest) -> do
          unless ([lf | AstExternal ident _ lf _ _ _ <- astExternals doc,
                        refIdent "external call" ident == Right ext] == ["function"])
            (Left ("called external is not a uniquely declared function: " ++ extKey))
          mapM_ (agree first) rest
          let (arity, argReps, expected) = first
          unless (toInteger arity == declaredArity)
            (Left ("call arity disagrees with the external declaration: " ++ extKey))
          case [wrapperResult | (callee, wrapperResult) <- agrees, callee == ext] of
            -- Scalar/REF lane, unchanged: the agreed result replays
            -- the callee's declared value reps.
            [] -> unless (expected == declaredReps)
              (Left ("call result disagrees with the external declaration: " ++ extKey))
            -- STM Main @$wrun*@ lane: the agreed result replays the
            -- wrapper's declared CALL result instead of the callee's
            -- value reps. The lowering's pre-existing @int@ pin stays
            -- the backstop behind this agreement.
            wrappers -> mapM_
              (\wrapperResult -> unless (expected == wrapperResult)
                (Left ("stm-main $wrun call result disagrees with the wrapper declaration: "
                  ++ extKey)))
              wrappers
          pure (LM.Import ext (fromInteger (toInteger arity)) argReps (Just expected))
      where
        agree (arity, argReps, expected) (arity', argReps', expected')
          | arity == arity' && argReps == argReps' && expected == expected' = Right ()
          | otherwise = Left "call sites of one external disagree"
    funKey fun = case refIdent "call target" fun of
      Right ident -> LM.identityKey ident
      Left _ -> ""

-- | Call sites for the closed REF/VOID tail lane: scalar skeletons
-- never see these bodies (no emitter plan exists for them), so
-- without this pass every import a REF body calls would ride a
-- value-use row with empty argument reps and the helper would refuse
-- the call on arity/rep disagreement. Each site records the spine
-- length, the operand-derived argument reps, and the declared result
-- reps; the existing agreement ('agree') and declaration checks then
-- validate REF sites exactly like scalar ones. Owned callees need no
-- row and emit none; unproven callees emit none here and refuse later
-- at request validation through the alternative's refs. The STM Main
-- @$wrun*@ import wrappers ride this pass too: their saturated
-- @(callee [void#])@ spine is likewise invisible to the scalar
-- skeleton (call-free single-block skeleton, no emitter plan), so
-- without this lane the agreed import row is never emitted. A
-- @$wrun*@ site records the WRAPPER's own declared result (see
-- 'wrunExpected'), never the callee's declared value reps. The Main
-- $wmain print drivers ride this pass too: each proven print driver
-- contributes its 'printCallImportContracts' rows (the nested
-- @itos@/@unpackAppendCString#@/@hPutStr2@ calls the scalar skeleton
-- never sees, since the driver owns a call-free multi-resume
-- skeleton with no emitter plan), so the lowering's import gate
-- finds every print callee. Selection is the proven driver shape
-- ('mainWMainShape' plus 'mainWMainProof'), never a name spelling;
-- non-driver bindings contribute no print row.
refImportSites
  :: AstDoc
  -> [(LM.Identity, [String], (TopItem, Bool))]
  -> [(LM.Identity, Integer, [String])]
  -> Either String [(AstIdent, Int, [String], [String])]
refImportSites doc tops extDecl = do
  refRows <- concat <$> mapM siteOf (refBodies ++ wrunBodies)
  printRows <- concat <$> mapM printSiteOf printDrivers
  pure (refRows ++ printRows)
  where
    printDrivers =
      [ident | (ident, _, (TopClosure _ _, _)) <- tops, mainWMainShape doc ident]
    printSiteOf ident = do
      proof <- mainWMainProof doc ident
      case mwmTail proof of
        -- A direct tail performs no print calls: the union owes no
        -- row, and the sibling contracts stay unconsulted, so
        -- direct-tail drivers assemble byte-identical to before.
        WMainDirect _ -> pure []
        WMainPrint _ -> do
          contracts <- printCallImportContracts doc ident
          pure [(fun, fromInteger arity, argReps, expected) | (fun, arity, argReps, expected) <- contracts]
    refBodies =
      [(ident, rhs) | (ident, _, (TopClosure _ rhs, _)) <- tops, isRefBody ident]
    -- The wrapper set is derived from the document shapes
    -- ('mainWRunImportShape', hence 'classifyMainBinding'), never a
    -- generated name; the spine agreement and the declaration checks
    -- below validate @$wrun*@ sites like scalar ones, except the
    -- recorded result comes from the wrapper's own declaration (see
    -- 'wrunExpected'), never the callee's value reps.
    wrunBodies =
      [(ident, rhs) | (ident, _, (TopClosure _ rhs, _)) <- tops, mainWRunImportShape doc ident]
    isRefBody ident = case refBodyShape doc ident of
      Just _ -> True
      Nothing -> False
    siteOf (ident, rhs) = do
      body <- closureBody ident rhs
      case body of
        AstApp fun args | applyValueCallee doc fun (length args) -> pure []
        AstApp fun args -> case refIdent "REF callee" fun of
          -- Local callee: the helper names it, and the alternative's
          -- refs refuse first at validation. No row is derivable.
          Left _ -> pure []
          Right calleeKey -> case [(arity, reps) | (e, arity, reps) <- extDecl, e == calleeKey] of
            -- Owned callee: resolves through declarations, needs no
            -- import row.
            [] -> pure []
            [(arity, resultReps)] -> do
              let spine = length args
              when (toInteger spine < arity)
                (Left ("REF application is partial: " ++ show spine
                  ++ " argument(s) for arity " ++ show arity))
              when (toInteger spine > arity)
                (Left ("REF application is oversaturated: " ++ show spine
                  ++ " argument(s) for arity " ++ show arity))
              argReps <- mapM (refOperandRep doc tops extDecl) args
              expected <- wrunExpected ident resultReps
              pure [(fun, spine, argReps, expected)]
            _ -> Left ("REF callee has duplicate external declarations: "
              ++ LM.identityKey calleeKey)
        -- Not an application: the probe excluded it, and so does this
        -- pass. Totality over the filtered bodies.
        _ -> pure []
    -- | Expected CALL result for one collected site: REF sites replay
    -- the callee's declared value reps, but an STM Main @$wrun*@
    -- wrapper site records the WRAPPER's own declared result. The
    -- callee external declares the closure value (@lifted@); the
    -- generated import must describe the CALL result (machine @int@,
    -- method descriptor @)I@), which the wrapper's own declaration
    -- carries and the lowering pins (@ModuleStmMainLower@ @$wrun
    -- import decl result disagrees with the int protocol@: a
    -- pre-existing exact pin this lane satisfies, never loosens). A
    -- wrapper whose declared result is not @int@ refuses here instead
    -- of emitting a row the lowering must reject.
    wrunExpected caller calleeReps
      | mainWRunImportShape doc caller = do
          wrapperResult <- wrapperDeclaredResult caller
          unless (wrapperResult == ["int"])
            (Left ("stm-main $wrun wrapper result disagrees with the int protocol: "
              ++ LM.identityKey caller))
          Right wrapperResult
      | otherwise = Right calleeReps
    -- | Declared result of one wrapper binding from the classified
    -- inventory (source-derived, never a literal).
    wrapperDeclaredResult caller =
      case [resultReps
           | (cand, _, (TopClosure cls _, _)) <- tops
           , cand == caller
           , resultReps <- [closureResultReps cls]] of
        (resultReps : _) -> Right resultReps
        [] -> Left ("$wrun wrapper without a declared result: "
          ++ LM.identityKey caller)

-- | Representation spelling of one REF spine operand: the erased
-- @void#@ is void, literals use the literal table, document strings
-- are addresses, closures and constructor statics ride lifted, and
-- 0-arity imports and uniquely source-proven lifted external functions
-- ride their static slots. Anything else refuses instead of minting a rep the
-- helper would have to second-guess.
refOperandRep
  :: AstDoc
  -> [(LM.Identity, [String], (TopItem, Bool))]
  -> [(LM.Identity, Integer, [String])]
  -> AstArg
  -> Either String String
refOperandRep doc tops extDecl arg = case arg of
  AstVar v | v == voidPrimIdentity -> Right "void"
  AstVar v -> case refIdent "REF operand" v of
    Left _ -> Left "REF call site operand is not a top-level value"
    Right key -> case itemOf key of
      Just (TopString _) -> Right "addr"
      Just (TopClosure _ _) -> Right "lifted"
      Just (TopStatic _ _) -> Right "lifted"
      Nothing | externalFunctionValue doc v -> Right "lifted"
      Nothing -> case [arity | (e, arity, _) <- extDecl, e == key] of
        [0] -> Right "lifted"
        _ -> Left ("REF call site operand is an imported function value: "
          ++ LM.identityKey key)
  AstLitArg lit -> litRep lit
  where
    itemOf key = case [item | (ident, _, (item, _)) <- tops, ident == key] of
      [item] -> Just item
      _ -> Nothing

-- | String-item identities from the classified inventory: the address
-- pool both static-row builders resolve static arguments against. The
-- document triples are the single source of truth; the sibling call
-- table is never consulted for pool membership.
stringIdsOf :: [(LM.Identity, [String], (TopItem, Bool))] -> [LM.Identity]
stringIdsOf tops = [ident | (ident, _, (TopString _, _)) <- tops]

-- | Static rows and definitions from constructor right-hand sides,
-- plus one Loader cell row per CAF binding in document order (kind
-- @caf@, no definition: cells carry no constructor payload) and one
-- address row per string item (kind @addr@, no definition: the
-- payload rides the binding bytes). The constructor must be
-- declared; every argument resolves against the address,
-- constructor, binding or import pools. Address rows keep print
-- strings in the statics table the continuation guard resolves
-- through: @cgData@ indexes stay metadata identities while the
-- Linker materializes the @kind=addr@ cells and the existing
-- statics window reads them. No runtime data ABI is invented.
assembleStatics
  :: AstDoc
  -> [(LM.Identity, [String], (TopItem, Bool))]
  -> [LM.Import]
  -> [LM.Constructor]
  -> Either String ([LM.StaticEntry], [LM.StaticDef])
assembleStatics doc tops imports ctors = do
  rows <- mapM staticRow statics
  pure (map fst rows ++ cafCells ++ addrRows, map snd rows)
  where
    statics =
      [ (ident, con, args)
      | (ident, _, (TopStatic con args, _)) <- tops
      ]
    addrIds = stringIdsOf tops
    addrRows = [LM.StaticEntry ident "addr" | ident <- addrIds]
    -- CAF cell registrations in document order: every updatable
    -- nullary closure is a Loader-registered static cell, resolved by
    -- the collection CAF join as a method identity through this
    -- table. Cells carry no constructor payload, so they contribute
    -- no static definition.
    cafCells =
      [ LM.StaticEntry ident "caf"
      | (ident, _, (TopClosure (CafClass _ _) _, _)) <- tops
      ]
    ctorIds = map LM.ctorId ctors
    bindingIds = [ident | (ident, _, _) <- tops]
    importIds = map LM.importId imports
    staticRow (ident, con, args) = do
      conIdent <- conIdentOf con
      unless (LM.identityKey conIdent `elem` map LM.identityKey ctorIds)
        (Left ("static definition names an undeclared constructor: " ++ LM.identityKey conIdent))
      staticArgs <- staticFpArgs ctors conIdent (\n arg -> staticArgOf doc ident conIdent n addrIds ctorIds bindingIds importIds arg) args
      pure (LM.StaticEntry ident "static", LM.StaticDef ident conIdent staticArgs)

-- | Imported value rows from admitted closure operands: every
-- source-proven external value actually used as an operand rides
-- a proven statics slot — 0-arity imported thunks as @caf@ cells
-- (Loader resident lookup, exactly like owned CAF cells) and imported
-- constructor values as @static@ rows (constructor nullary values,
-- exactly like the exact path's @True@ row). Rows follow document
-- external order, so the producer and the assembly re-derivation read
-- the same table with no second rule. Other lifted externals use @closure@
-- without asserting callable arity or CAF lifecycle. These generic external
-- rows must be unnumbered, matching the runtime resolver. The erased @void#@
-- is admitted in neither table. Rows carry no static definition; they
-- resolve through the Loader, never through a payload table. Their proof is
-- the exact source external declaration, not a runtime Info import row;
-- missing or contradictory declarations cannot mint a value cell.
refValueStatics
  :: AstDoc
  -> [(LM.Identity, [String], (TopItem, Bool))]
  -> Either String [LM.StaticEntry]
refValueStatics doc tops = do
  exts <- mapM convert (astExternals doc)
  used <- fmap nubIdentKeyed (concat <$> mapM bodyOperands refBodies)
  -- The sequencing spine lowers through its source-derived case lane,
  -- whose skeleton carries no calls: its global values (external calls,
  -- CAF workers, constructor cells) still need exact static rows, so
  -- the lane's own global-reference traversal joins the used set.
  -- The Main $wmain print drivers lower through their source-derived
  -- finale lane, whose skeleton carries no calls and whose print
  -- operands never appear as body operands: the proven per-driver
  -- 'printValueStaticKeys' join the used set, so the @[]@ nil, the
  -- @stdout@ handle, the @True@ flag and the per-level prefix slots
  -- get their declaration-derived kinds. Selection is the proven
  -- driver shape ('mainWMainShape' plus 'mainWMainProof'), never a
  -- name spelling; non-driver bindings contribute no print key.
  printKeys <- concat <$> mapM printKeysOf printDrivers
  let schedUsed = concat [caseGlobalRefs (closureBodyOf rhs) | (ident, rhs) <- refBodies, schedSeqShape doc ident]
      usedAll = used ++ schedUsed ++ printKeys
  let letUsed=concat [closedLetRefs plan | (ident,_)<-refBodies,Right plan<-[closedLetSource doc ident]]
        ++concat [refs | (ident,_)<-refBodies,Right refs<-[listConstructorLetRefs doc ident]]
        ++concat [lazyListTakeRefs plan | (ident,_)<-refBodies,Right plan<-[lowerLazyListTakePlan doc (lazyListTakeSourceConstructors doc) ident]]
        ++concat [refs | (ident,_)<-refBodies,Right refs<-[lexicalGlobalRefs doc ident]]
        ++concat [refs | (ident,_)<-refBodies,algebraicFunctionShape doc ident,Right refs<-[algebraicFunctionRefs doc ident]]
  pure [ LM.StaticEntry ident kind
       | (ident, arity, lf, reps) <- exts
       , ident `elem` (usedAll++letUsed)
       , kind <- case (lf, arity, reps) of
           ("thunk", 0, Just ["lifted"]) -> ["caf"]
           ("constructor", 0, Just ["lifted"]) -> ["static"]
           (_, _, Just ["lifted"]) | LM.identOrd ident == Nothing -> ["closure"]
           _ -> []
       ]
  where
    convert (AstExternal extIdent arity lf _ reps _) = do
      ext <- refIdent "external value" extIdent
      pure (ext, arity, lf, fmap (map repSpelling) reps)
    refBodies =
      [(ident, rhs) | (ident, _, (TopClosure _ rhs, _)) <- tops]
    printDrivers = [ident | (ident, _) <- refBodies, mainWMainShape doc ident]
    printKeysOf ident = do
      proof <- mainWMainProof doc ident
      case mwmTail proof of
        -- A direct tail stages no print values: the used set stays
        -- exactly as before for direct-tail drivers.
        WMainDirect _ -> pure []
        WMainPrint _ -> printValueStaticKeys doc ident
    bodyOperands (ident, rhs) = do
      body <- closureBody ident rhs
      pure (operands body)
    caseCallees = nubIdentKeyed [k | (ident,rhs) <- refBodies, caseShape doc ident,
      k <- caseGlobalRefs (closureBodyOf rhs)]
    -- One pooled 'Set' serves the per-node callee probe instead of a
    -- per-node linear scan (See Note [B3 Produce Key Pools]).
    caseCalleeSet = Set.fromList (map LM.identityKey caseCallees)
    closureBodyOf (AstClosure _ _ _ _ body _ _) = body
    closureBodyOf _ = AstApp voidPrimIdentity []
    caseCallee fun = maybe False (\k -> Set.member (LM.identityKey k) caseCalleeSet) (toKey fun)
    operands body = case body of
      AstApp fun args -> argKeys args ++
        [key | applyValueCallee doc fun (length args) || caseCallee fun, Just key <- [toKey fun]]
      AstOp _ args _ _ -> argKeys args
      AstCon _ args _ -> argKeys args
      AstCase scrut _ _ alts -> operands scrut ++ concat [operands rhs | AstAlt _ _ rhs <- alts]
      AstLet False binds rest -> concat [argKeys args | AstBind _ (AstConRhs _ _ args _) <- binds]
        ++ concat [operands nestedBody | AstBind _ (AstClosure _ _ _ _ nestedBody _ _) <- binds]
        ++ operands rest
      _ -> [] -- Other body shapes are refused by skeleton extraction.
    argKeys args = [key | AstVar v <- args, Just key <- [toKey v]]
    toKey v = case refIdent "REF value operand" v of
      Right key -> Just key
      Left _ -> Nothing

-- | Interned label literals from static constructor arguments. Only
-- label literals intern: every other literal kind in a static
-- payload already refused in 'staticArgOf'.
assembleLiterals
  :: [(LM.Identity, [String], (TopItem, Bool))]
  -> Either String [LiteralEntry]
assembleLiterals tops =
  pure (nubOrd [LiteralEntry name "label" name | (_, _, (TopStatic _ args, _)) <- tops, AstLitArg (LabelLiteral name _) <- args])
  where
    -- Order-preserving dedup over label text in one pass
    -- (See Note [B3 Produce Key Pools]).
    nubOrd = go Set.empty
    go _ [] = []
    go seen (e@(LiteralEntry name _ _) : rest)
      | Set.member name seen = go seen rest
      | otherwise = e : go (Set.insert name seen) rest

-- | The compiler-recorded whole-program entry: the exact GHC-exported
-- ROOT_MAIN root binder identity (entity @binding@, unit @main@,
-- module @:Main@, name @main@, namespace @v@, unnumbered -- the fixed
-- module GHC records even under @-main-is@), admitted FUNCTION/THUNK.
-- This is never a guess at @Main.main@: the identity test is exact,
-- and the owning document module rides separately (even when it is
-- not @Main@). The method label resolves by exact identity match
-- downstream ('collectionGeometry' pins the recorded worker to
-- exactly one placed method). Libraries omit the root; a recorded
-- root that is neither a function nor a CAF, or more than one
-- runnable root, refuses in 'Either', never by crashing.
programEntry :: AstDoc -> [(LM.Identity, [String], (TopItem, Bool))] -> Either String (Maybe ProgramEntry)
programEntry doc tops = case (shaped, runnable) of
  ([], _) -> Right Nothing
  (_, [ident]) -> Right (Just (ProgramEntry ident (astModule doc)))
  (first : _, []) -> Left ("program entry root is neither a function nor a CAF: "
    ++ LM.prettyIdentity first ++ " in " ++ astModule doc)
  _ -> Left "ambiguous program entry: more than one runnable :Main.main binding"
  where
    shaped = [ident | (ident, _, _) <- tops, isRootMain ident]
    runnable = [ident | (ident, _, (item, _)) <- tops, isRootMain ident, isPlannedItem item]

-- | The exact GHC-exported ROOT_MAIN root binder identity, mirroring
-- the Java entry authority (@Main.recordEntry@: entity @binding@,
-- unit @main@, module @:Main@, name @main@, namespace @v@,
-- unnumbered, admitted FUNCTION/THUNK). The parent is not gated,
-- exactly as on the Java side; executability is gated separately by
-- 'isPlannedItem' at the 'programEntry' call site.
isRootMain :: LM.Identity -> Bool
isRootMain ident =
  LM.identEntity ident == "binding"
  && LM.identUnit ident == "main"
  && LM.identModule ident == ":Main"
  && LM.identName ident == "main"
  && LM.identNs ident == "v"
  && LM.identOrd ident == Nothing

-- | One classified top-level item: a string item with its hex bytes,
-- a static constructor right-hand side with its raw constructor
-- reference and arguments (the static definition is built once the
-- binding pools exist), or a closure with its kind data.
data TopItem
  = TopString String
  | TopStatic AstIdent [AstArg]
  | TopClosure ClosureClass AstRhs
  deriving (Eq, Show)

-- | Closure classification that the v2 binding kinds can carry:
-- cost-centre tag, argument binders, argument and result
-- representation spells.
data ClosureClass
  = FunClass String [AstBinder] [String] [String]
  | CafClass String [String]
  deriving (Eq, Show)

-- | Declared result representations of one classified closure: the
-- CALL result a saturated application must agree against (and, for
-- STM Main @$wrun*@ wrappers, the source of the generated import
-- row's expected result).
closureResultReps :: ClosureClass -> [String]
closureResultReps (FunClass _ _ _ resultReps) = resultReps
closureResultReps (CafClass _ resultReps) = resultReps

-- | Top-level items in document order with their full identities and
-- export flags. A binder without unit or module cannot be named in
-- any table and refuses: only genuine top-level bindings are
-- admissible here.
topBindings :: AstDoc -> Either String [(LM.Identity, [String], (TopItem, Bool))]
topBindings doc = concat <$> mapM item (astItems doc)
  where
    item (AstString binder bytes) = do
      ident <- topIdent "string item" binder
      exported <- requireExported ident binder
      pure [(ident, map repSpelling (binderReps binder), (TopString bytes, exported))]
    item (AstBindGroup _ binds) = case binds of
      [] -> Left "producer refuses an empty bind group"
      _ -> mapM classifyBind binds
    classifyBind (AstBind binder rhs) = do
      ident <- topIdent "binding" binder
      exported <- requireExported ident binder
      classified <- classifyRhs doc ident rhs
      pure (ident, map repSpelling (binderReps binder), (classified, exported))

-- | Full identity for a top-level binder. Local binders (formals,
-- scrutinee and pattern variables) carry no unit or module and can
-- never appear here. The gate is the shared collection admission
-- ('admitTopIdentity'), so the producer inventory and the collection
-- inventory cannot drift.
topIdent :: String -> AstBinder -> Either String LM.Identity
topIdent ctx binder = do
  (ident, _) <- admitTopIdentity ctx binder
  pure ident

-- | Exportedness is compiler-recorded: an absent flag refuses rather
-- than guessing root membership.
requireExported :: LM.Identity -> AstBinder -> Either String Bool
requireExported ident binder = case binderExported binder of
  Just flag -> Right flag
  Nothing -> Left ("binding lacks the compiler-recorded exported flag: " ++ LM.identityKey ident)

-- | Right-hand side classification to the shapes the v2 envelope can
-- carry. Constructor bodies become static rows; reentrant closures
-- with formals become functions; updatable nullary CAFs become CAFs.
-- Reentrant functions keep a present empty result list as a known
-- zero-lane (VOID) result; an omitted list is still unknown. CAFs
-- retain the existing nonempty result requirement.
classifyRhs :: AstDoc -> LM.Identity -> AstRhs -> Either String TopItem
classifyRhs _doc ident rhs = case rhs of
  AstConRhs _ con args ticks -> do
    _ <- conIdentOf con
    unless (ticks == Nothing || ticks == Just [])
      (Left ("ticked constructor body is outside the producer scope: " ++ LM.identityKey ident))
    pure (TopStatic con args)
  AstClosure update ccs _ args _ reps _ -> do
    -- A dead-end marker never decides classification: a bottoming
    -- closure GHC proved never to return still executes its body
    -- when entered, so it classifies by its closure kind exactly
    -- like any other closure. Bodies no lane supports (primop tails
    -- without a dedicated lowering, unshaped STM dispatch) still
    -- refuse downstream at selection and lowering, fail-closed.
    argSpells <- formalArgReps ident args
    case (update, ccs, args) of
      ("reentrant", _, _ : _) -> do
        resultReps <- requireKnownResultReps ident reps
        pure (TopClosure (FunClass ccs args argSpells (map repSpelling resultReps)) rhs)
      ("updatable", "caf", []) -> do
        resultReps <- requireReps ident reps
        pure (TopClosure (CafClass ccs (map repSpelling resultReps)) rhs)
      ("reentrant", _, []) -> Left ("reentrant body without formals is outside the producer scope: " ++ LM.identityKey ident)
      ("updatable", _, _ : _) -> Left ("non-CAF updatable body is outside the producer scope: " ++ LM.identityKey ident)
      _ -> Left ("closure kind is outside the producer scope: " ++ LM.identityKey ident
        ++ " (" ++ update ++ "/" ++ ccs ++ ")")
  where
    requireReps _ (Just reps)
      | not (null reps) = Right reps
    requireReps ident_ _ = Left ("binding lacks compiler-recorded result representations: " ++ LM.identityKey ident_)
    -- A present empty declaration is the compiler's known zero-lane
    -- (VOID) result. It is valid for functions and remains distinct
    -- from an omitted, unknown declaration. CAF admission keeps its
    -- existing nonempty result requirement above.
    requireKnownResultReps _ (Just reps) = Right reps
    requireKnownResultReps ident_ Nothing =
      Left ("binding lacks compiler-recorded result representations: " ++ LM.identityKey ident_)

-- | Assemble one classified top-level item into its request binding
-- plus, for planned closures, its body contract. Block plans come
-- from the emitter backend keyed by (binding, local block label); a
-- missing block plan refuses and names the gap instead of falling
-- back to Java STG lowering. Every looked-up plan must name the
-- binding's module-global placement (generated-class owner plus the
-- @"b"@-global label): local block labels are lookup keys only, never
-- placement, so a plan carrying a local name refuses here instead of
-- joining under a colliding method name.
assemblePlanned
  :: AstDoc
  -> String
  -> String
  -> BlockPlans
  -> [LM.Identity]
  -> [LM.Import]
  -> [LM.Constructor]
  -> [(String, ([String], Bool))]
  -> [(LM.Identity, Integer, [String])]
  -> [(LM.Identity, [SkBlock])]
  -> [(String, (Integer, [Integer]))]
  -> String
  -> [LM.Identity]
  -> (LM.Identity, [String], (TopItem, Bool))
  -> Either String (LM.Identity, ModuleBinding, Maybe BodyContract, Maybe RefBodyAlt)
assemblePlanned doc docHash srcHash plans inventory imports ctors sib extDecl skels globals globalOwner stringIds (ident, _, (item, _)) = case item of
  TopString bytes -> do
    -- Empty is even-length and valid: the empty string is a real item.
    unless (even (length bytes))
      (Left ("string item without even-length bytes: " ++ LM.identityKey ident))
    let binding = ModuleBinding ident LM.KindAddr Nothing Nothing Nothing
          Nothing (Just bytes) Nothing [] Nothing Nothing
    pure (ident, binding, Nothing, Nothing)
  TopStatic con args -> do
    (_, def) <- staticRow con args
    let refs = nubIdentKeyed (LM.staticDefCon def : staticArgIdents def)
    mapM_ requireTop refs
    -- Static rows resolve through the static definition table plus
    -- refs; they carry no executable body and never a dummy plan.
    let binding = ModuleBinding ident LM.KindStatic Nothing Nothing Nothing
          Nothing Nothing Nothing refs Nothing Nothing
    pure (ident, binding, Nothing, Nothing)
  TopClosure cls rhs -> case lookup (LM.identityKey ident) globals of
    Nothing -> Left ("internal: planned binding without a module-global placement: " ++ LM.identityKey ident)
    Just (entryGlobal, blockGlobals) ->
      -- The retained ByteArray lifecycle worker rides its explicit
      -- family body alternative, never a scalar plan: the probe and
      -- the candidate are the same ones the envelope agrees
      -- against, so producer and envelope agree by construction
      -- instead of by duplicated shape tests.
      if lifecycleWorkerShape doc ident then assembleLifecycleAlt ident entryGlobal blockGlobals
      else if listConstructorLetShape doc ident then assembleListAlt ident entryGlobal blockGlobals
      else if closedLetShape doc ident then assembleLetAlt ident entryGlobal blockGlobals
      else if boxedWordCallShape doc ident then assembleBoxedWordCallAlt ident entryGlobal blockGlobals
      -- The solo-rebox wrapper claims its exact shape before the
      -- generic case assembler below: the generic case classifier
      -- accepts the rebox structurally (worker case, sat let,
      -- terminal) but builds a plain alternative with no resume
      -- claim, which the envelope then refuses. The rebox
      -- discriminator (lone void formal plus direct worker case)
      -- keeps every other case out.
      else if reboxShape doc ident then assembleReboxAlt ident entryGlobal blockGlobals
      -- The parked input families claim their exact shape before
      -- the generic case assembler below: the generic classifier
      -- accepts nested-case spines structurally but builds a
      -- plain alternative with no resume claim, which the scalar
      -- skeleton cannot even extract. The discriminator is a
      -- whole-program body proof, never a name hook.
      else if parkedInputShape doc ident then assembleParkedAlt ident entryGlobal blockGlobals cls rhs
      -- The STM Main families assemble through their exact shapes
      -- below, ahead of the REF probes: the generic case classifier
      -- structurally accepts the Main unit-continuation case spine (a
      -- unit case over the saturated VOID-returning driver application
      -- validates and lays out one resume), but the case lane cannot
      -- lower it -- the entry must push its resume frame and enter the
      -- proven driver (see 'mainExtraDecls'/'lowerMainMain1General').
      -- Handler and rebox keep priority above, as on the envelope lane
      -- (see the Main-before-case order in 'ModuleEnvelope'). Without
      -- this exclusion the producer mints a 'RefCaseBodyAlt' for
      -- @main1@, the collection agrees it via 'caseMethodInfos', and
      -- the placed triple carries a spurious second (case-resume) info
      -- that 'mainJoinContext' rightly refuses.
      else if supportedCaseShape doc ident
        && not (mainWRunImportShape doc ident
          || mainRunForwardShape doc ident
          || mainRunContinuationShape doc ident
          || mainWMainShape doc ident
          || mainMain1Shape doc ident)
      then assembleCaseAlt ident entryGlobal blockGlobals cls rhs
      else if lazyListTakeSourceShape doc ident then assembleLazyAlt ident entryGlobal blockGlobals
      else if lexicalShape doc ident then assembleLexicalAlt ident entryGlobal blockGlobals
      else if constructorWorkerShape doc ident then assembleConstructorWorkerAlt ident entryGlobal
      else if algebraicTreeMainShape doc ident then assembleTreeMainAlt ident entryGlobal
      else if algebraicFunctionShape doc ident then assembleAlgebraicAlt ident entryGlobal blockGlobals
      else if raiseTailShape doc ident then assembleRaiseAlt ident entryGlobal blockGlobals
      else if terminalForwardShape doc ident then assembleTerminalForwardAlt ident entryGlobal blockGlobals
      else if stmWriteSeqShape doc ident then assembleStmWriteTailAlt ident entryGlobal blockGlobals
      else if stmWriteValueShape doc ident then assembleStmWriteValueAlt ident entryGlobal blockGlobals
      else if entrySeqWorkerShape doc ident then assembleStmEntrySeqWorkerAlt ident entryGlobal blockGlobals
      else if stmRaiseCafShape doc ident then assembleStmRaiseCafAlt ident entryGlobal blockGlobals
      else if stmRetryShape doc ident then assembleStmRetryAlt ident entryGlobal blockGlobals
      else if catchRetryAppShape doc ident then assembleCatchRetryAppAlt ident entryGlobal blockGlobals
      else if isDirectCatchStm doc ident then assembleCatchStmDirectAlt ident entryGlobal blockGlobals
      else if satNestShape doc ident then assembleSatNestAlt ident entryGlobal blockGlobals
      else if catchStmAppShape doc ident then assembleCatchStmSatAlt ident entryGlobal blockGlobals
      -- The transact-then-observe entry-seq spine assembles before
      -- the STM diagnosis refusal below (which names these entries
      -- as outside the producer scope) and before the caseShape
      -- fallthrough. Its discriminator is disjoint from the Main
      -- run*1 shapes, so neither lane can swallow the other.
      else if entrySeqShape doc ident then assembleEntrySeqAlt ident entryGlobal blockGlobals
      else if bypassBranchShape doc ident then assembleBypassBranchAlt ident entryGlobal blockGlobals
      -- The no-newTVar retry-bypass entry assembles beside the branch
      -- lane above and ahead of the STM diagnosis refusal below. Its
      -- discriminator is disjoint from the branch lane by proven
      -- family, so order between the two cannot misroute.
      else if bypassShape doc ident then assembleBypassAlt ident entryGlobal blockGlobals
      -- The int-forward wrapper assembles beside the bypass lanes
      -- and ahead of the STM diagnosis refusal below. Its
      -- discriminator is disjoint from the bypass lanes by proven
      -- family, so order between them carries no misroute meaning.
      else if forwardShape doc ident then assembleIntForwardAlt ident entryGlobal blockGlobals
      -- The nullary literal worker assembles beside the forward lane
      -- and ahead of the STM diagnosis refusal below. Its
      -- discriminator is disjoint from the other STM lanes by proven
      -- family, so order between them carries no misroute meaning.
      else if literalShape doc ident then assembleLiteralAlt ident entryGlobal blockGlobals
      -- The discard handler assembles beside the STM lanes and ahead
      -- of the Main guards below, preempting the Main
      -- run-continuation claim for this exact worker-delegate shape.
      else if handlerShape doc ident then assembleHandlerAlt ident entryGlobal blockGlobals
      -- The STM Main families assemble beside the STM application
      -- lane, ahead of the REF probes below: the wrappers would
      -- otherwise match the VOID-only REF probe. Each discriminator
      -- is disjoint by classification.
      else if mainWRunImportShape doc ident then assembleMainWRunImport ident entryGlobal blockGlobals
      else if mainRunForwardShape doc ident then assembleMainRunForward ident entryGlobal blockGlobals
      else if mainRunContinuationShape doc ident then assembleMainRunContinuation ident entryGlobal blockGlobals
      else if mainWMainShape doc ident then assembleMainWMainDriver ident entryGlobal blockGlobals
      else if mainMain1Shape doc ident then assembleMainMain1 ident entryGlobal blockGlobals
      else if isJust (summarizeStmAppDiagnosis doc ident) then Left ("STM application dispatch is outside the producer scope: " ++ LM.identityKey ident ++ ": " ++ fromMaybe "internal: STM diagnosis vanished" (summarizeStmAppDiagnosis doc ident))
      else if caseShape doc ident then assembleCaseAlt ident entryGlobal blockGlobals cls rhs
      else case refForwardShape doc ident of
        Just (_, _) -> assembleForwardAlt ident entryGlobal cls rhs
        Nothing -> case refBodyShape doc ident of
          Just (RefBodyShape _ kind arity) -> assembleRefAlt ident entryGlobal cls rhs kind arity
          Nothing -> assembleClosure entryGlobal blockGlobals cls rhs
  where
    addrIds = stringIds
    staticRow con args = do
      conIdent <- conIdentOf con
      unless (LM.identityKey conIdent `elem` map (LM.identityKey . LM.ctorId) ctors)
        (Left ("static definition names an undeclared constructor: " ++ LM.identityKey conIdent))
      let ctorIds = map LM.ctorId ctors
          bindingIds = inventory
          importIds = map LM.importId imports
      staticArgs <- staticFpArgs ctors conIdent (\n arg -> staticArgOf doc ident conIdent n addrIds ctorIds bindingIds importIds arg) args
      pure (LM.StaticEntry ident "static", LM.StaticDef ident conIdent staticArgs)
    staticArgIdents def = [i | LM.ArgStatic i _ <- LM.staticDefArgs def]
    requireTop ref =
      unless (not (null (LM.identUnit ref)) && not (null (LM.identModule ref)))
        (Left ("reference without enclosing module: " ++ LM.prettyIdentity ref))
    assembleClosure entryGlobal blockGlobals cls rhs = do
      (update, ccs, formals, argSpells, resultReps) <- closureShape cls
      blocks <- lookupSkeleton ident skels
      resolved <- mapM resolveBlock (zip3 ["b" ++ show n | n <- [0 :: Int ..]] blockGlobals blocks)
      entryPlan <- lookupPlan ident "b0" entryGlobal
      captures <- closureCaptures formals rhs
      refs <- bindingRefs captures resolved
      let binding = ModuleBinding ident (if isFun cls then LM.KindFunction else LM.KindCaf)
            (Just entryGlobal)
            (if isFun cls then Just (toInteger (length formals)) else Nothing)
            (if isFun cls then Just argSpells else Nothing)
            (if isFun cls then Just resultReps else Nothing)
            Nothing Nothing refs entryPlan
            (Just (BodyInfo ("b" ++ show entryGlobal ++ ".info")
              (if isFun cls then argSpells else [])
              captures
              (if length resolved > 1 then Just ident else Nothing)))
      contract <- assembleContract ident update ccs captures resolved
      pure (ident, binding, Just contract, Nothing)
    -- | Assemble a closed REF/VOID tail binding (GOAL29 d911): the
    -- request binding carries the placement facts the envelope and
    -- assembly re-derive the method against, and the body alternative
    -- carries the same facts for the wire. No skeleton, plan or
    -- contract is consulted: a missing emitter plan never fails a
    -- lane the scalar pipeline cannot carry. Refs are every global
    -- the tail spine mentions (direct callee, owned-function
    -- operands, captures); the erased @void#@ is filtered because it
    -- is never a reachability edge and is admitted in neither table.
    -- A non-top-level spine variable refuses loudly instead of
    -- silently dropping an edge.
    assembleRefAlt ident_ label cls_ rhs_ kind_ arity_ = do
      (_, _, formals, argSpells, resultReps) <- closureShape cls_
      -- The infos index rides the module-global placement label: it
      -- must fit a native Int, so the conversion is checked, never
      -- silently truncating.
      labelInt <- case (label >= 0, label <= toInteger (maxBound :: Int)) of
        (True, True) -> Right (fromInteger label)
        _ -> Left ("internal: REF placement label out of Int range: " ++ show label)
      body <- closureBody ident_ rhs_
      (callee, operands) <- case body of
        AstApp fun args_ -> Right (fun, args_)
        _ -> Left ("internal: REF alternative without a direct application: " ++ LM.identityKey ident_)
      spine <- mapM (refIdent "REF spine")
        [v | v <- callee : [i | AstVar i <- operands], v /= voidPrimIdentity]
      captures <- closureCaptures formals rhs_
      refs <- bindingRefs (spine ++ captures) []
      let fun_ = case cls_ of FunClass _ _ _ _ -> True; _ -> False
          binding = ModuleBinding ident_ (if fun_ then LM.KindFunction else LM.KindCaf)
            (Just label)
            (if fun_ then Just (toInteger arity_) else Nothing)
            (if fun_ then Just argSpells else Nothing)
            (if fun_ then Just resultReps else Nothing)
            Nothing Nothing refs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info")
              (if fun_ then argSpells else [])
              captures
              Nothing))
          alt = RefBodyAlt ident_ label kind_ arity_ labelInt refs captures
            (if fun_ then argSpells else [])
            resultReps
      pure (ident_, binding, Nothing, Just alt)
    -- | Assemble a runnable REF/REF/VOID forwarding binding: a plain
    -- function alternative of arity 3 (two lifted refs plus erased
    -- VOID). The spine carries only the owned callee global; the two
    -- forwarded actuals are caller locals and never reachability
    -- edges. No skeleton, plan or contract is consulted.
    assembleForwardAlt ident_ label cls_ rhs_ = do
      (_, _, formals, argSpells, resultReps) <- closureShape cls_
      labelInt <- case (label >= 0, label <= toInteger (maxBound :: Int)) of
        (True, True) -> Right (fromInteger label)
        _ -> Left ("internal: REF placement label out of Int range: " ++ show label)
      body <- closureBody ident_ rhs_
      callee <- case body of
        AstApp fun _ -> Right fun
        _ -> Left ("internal: REF alternative without a direct application: " ++ LM.identityKey ident_)
      spine <- mapM (refIdent "REF spine") [callee]
      captures <- closureCaptures formals rhs_
      refs <- bindingRefs (spine ++ captures) []
      let fun_ = case cls_ of FunClass _ _ _ _ -> True; _ -> False
          binding = ModuleBinding ident_ (if fun_ then LM.KindFunction else LM.KindCaf)
            (Just label)
            (if fun_ then Just 3 else Nothing)
            (if fun_ then Just argSpells else Nothing)
            (if fun_ then Just resultReps else Nothing)
            Nothing Nothing refs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info")
              (if fun_ then argSpells else [])
              captures
              Nothing))
          alt = RefBodyAlt ident_ label Function 3 labelInt refs captures
            (if fun_ then argSpells else [])
            resultReps
      pure (ident_, binding, Nothing, Just alt)
    -- | Assemble the terminal raise# worker alternative: the single entry
    -- label, a FUNCTION row of arity 1 over lifted formal/result, no
    -- refs or captures. The envelope lowers it through the already-checked
    -- 'lowerRaiseTailMethod'; no skeleton, plan or contract is consulted.
    assembleRaiseAlt ident_ label labels = do
      unless (labels==[label]) (Left "raise tail global placement disagrees with source")
      unless (raiseTailShape doc ident_) (Left ("internal: raise tail placement without a source-proven shape: " ++ LM.identityKey ident_))
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["lifted"]) (Just ["lifted"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") ["lifted"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 1 (fromInteger label) [] [] ["lifted"] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- | Assemble the terminal-forward worker alternative: the single entry
    -- label, a FUNCTION row of physical arity 1 over the lifted formal and
    -- result (the VOID formal is erased and banks nothing), no refs or
    -- captures. The envelope lowers it through the already-checked
    -- 'lowerTerminalForwardMethod'; no skeleton, plan or contract is consulted.
    assembleTerminalForwardAlt ident_ label labels = do
      unless (labels==[label]) (Left "terminal forward global placement disagrees with source")
      spells <- case terminalForwardFacts doc ident_ of
        Just shape -> Right (tfsSpells shape)
        Nothing -> Left ("internal: terminal forward placement without a source-proven shape: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length spells))) (Just spells) (Just ["lifted"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length spells) (fromInteger label) [] [] spells ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- | Assemble the STM write-seq tail alternative: the single entry
    -- label, a FUNCTION row of physical arity 1 over the unlifted TVar
    -- formal (the VOID formal is erased and banks nothing), no refs or
    -- captures. The envelope lowers it through the already-checked
    -- 'lowerStmWriteTailMethod'; no skeleton, plan or contract is consulted.
    assembleStmWriteTailAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM write-seq global placement disagrees with source")
      spells <- case stmWriteSeqFacts doc ident_ of
        Just shape -> Right (swsSpells shape)
        Nothing -> Left ("internal: STM write-seq placement without a source-proven shape: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length spells))) (Just spells) (Just ["lifted"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length spells) (fromInteger label) [] [] spells ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- | Assemble the STM write-then-value alternative: the single entry
    -- label, a FUNCTION row of physical arity 1 over the unlifted TVar
    -- formal (the VOID formal is erased and banks nothing) returning
    -- @int@, no refs or captures. The envelope lowers it through the
    -- already-checked 'lowerStmWriteValueMethod'; no skeleton, plan or
    -- contract is consulted.
    assembleStmWriteValueAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM write-value global placement disagrees with source")
      spells <- case stmWriteValueFacts doc ident_ of
        Just shape -> Right (swvSpells shape)
        Nothing -> Left ("internal: STM write-value placement without a source-proven shape: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length spells))) (Just spells) (Just ["int"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length spells) (fromInteger label) [] [] spells ["int"]
      pure (ident_,binding,Nothing,Just alt)
    -- Assemble the STM entry-seq worker alternative: the single entry
    -- label, a FUNCTION row over the worker formals returning @int@,
    -- no refs or captures. The envelope lowers it through the
    -- already-checked 'lowerStmEntrySeqWorkerMethod'; no skeleton,
    -- plan or contract is consulted.
    assembleStmEntrySeqWorkerAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM entry-seq worker global placement disagrees with source")
      spells <- case entrySeqWriteWordFacts doc ident_ of
        Just shape -> Right (swwSpells shape)
        Nothing -> case entrySeqWordForwardFacts doc ident_ of
          Just shape -> Right (swfSpells shape)
          Nothing -> Left ("internal: STM entry-seq worker placement without a source-proven shape: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length spells))) (Just spells) (Just ["int"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length spells) (fromInteger label) [] [] spells ["int"]
      pure (ident_,binding,Nothing,Just alt)
    -- | Assemble the STM terminal raise-CAF alternative: the single
    -- entry label, a CAF row with no formals whose code is an exact
    -- raise of an owned constructor static. The envelope lowers it
    -- through the already-checked 'lowerStmRaiseCafMethod'; no
    -- skeleton, plan or contract is consulted.
    assembleStmRaiseCafAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM raise-CAF global placement disagrees with source")
      unless (stmRaiseCafShape doc ident_) (Left ("internal: STM raise-CAF placement without a source-proven shape: " ++ LM.identityKey ident_))
      let binding=ModuleBinding ident_ LM.KindCaf (Just label) Nothing Nothing Nothing Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") [] [] Nothing))
          alt=RefBodyAlt ident_ label Thunk 0 (fromInteger label) [] [] [] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- | Assemble the STM terminal retry alternative: the single entry
    -- label, a FUNCTION row of physical arity 0 (the sole VOID formal
    -- is erased and banks nothing). The envelope lowers it through the
    -- already-checked 'lowerStmRetryMethod'; no skeleton, plan or
    -- contract is consulted.
    assembleStmRetryAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM retry global placement disagrees with source")
      spells <- case stmRetryFacts doc ident_ of
        Just shape -> Right (srsSpells shape)
        Nothing -> Left ("internal: STM retry placement without a source-proven shape: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length spells))) (Just spells) (Just ["lifted"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length spells) (fromInteger label) [] [] spells ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- | Assemble the direct STM catchRetry# application: the single
    -- entry label, a FUNCTION row of physical arity 0 (the sole VOID
    -- formal is erased and banks nothing) whose refs are the left/right
    -- operand identities in spine order. The operand workers must be
    -- placed with labels by their owning outcome first; absence
    -- refuses in the assembler. The envelope lowers it through the
    -- already-checked 'lowerCatchRetryAppMethod'; no skeleton, plan or
    -- contract is consulted.
    assembleCatchRetryAppAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM catchRetry# global placement disagrees with source")
      shape <- case catchRetryAppFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM catchRetry# placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case catchRetryAppOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM catchRetry# operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- Direct @catchSTM#@ application: the same single-void-formal
    -- reentrant entry contract as the catchRetry lane, but the
    -- scrutinee is the direct saturated @catchSTM#@ application to two
    -- owned-global operands (child, handler) in position order. The
    -- operand workers must be placed with labels by their owning
    -- outcome first; absence refuses in the assembler. The envelope
    -- lowers it through the already-checked
    -- 'lowerCatchStmDirectMethod'; no skeleton, plan or contract is
    -- consulted.
    assembleCatchStmDirectAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM catchSTM# global placement disagrees with source")
      shape <- case catchStmDirectDiagnosis doc ident_ of
        Right shape -> Right shape
        Left why -> Left ("internal: STM catchSTM# placement without a source-proven shape: " ++ LM.identityKey ident_ ++ ": " ++ why)
      operandRefs <- case catchStmDirectOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM catchSTM# operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- Sat-family @catchSTM#@ application: the same contract shape as
    -- the direct lane, but the scrutinee is the sat-let spine and the
    -- handler is the single owned-global operand. The operand worker
    -- must be placed with a label by its owning outcome first; absence
    -- refuses in the assembler. The envelope lowers the entry through
    -- the already-checked 'lowerCatchStmSatMethod' and the sibling
    -- action through the new 'lowerCatchStmSatActionMethod'; the
    -- collection files the sibling private row at @L+1@. The skeleton
    -- reserves the entry plus the private slot, and the labels pin
    -- both: a single-block placement (which would hand the next top
    -- entry the same @L+1@ global the sat action MethodInfo claims)
    -- refuses here. No plan or contract is consulted.
    assembleCatchStmSatAlt ident_ label labels = do
      unless (labels==[label,label+1]) (Left "STM catchSTM# sat global placement disagrees with source")
      shape <- case catchStmAppDiagnosis doc ident_ of
        Right shape -> Right shape
        Left why -> Left ("internal: STM catchSTM# sat placement without a source-proven shape: " ++ LM.identityKey ident_ ++ ": " ++ why)
      handlerKey <- case catchStmSatOperandRefs shape of
        Just [key] -> Right key
        Just _ -> Left ("internal: STM catchSTM# sat handler refs disagree with the single owned global: " ++ LM.identityKey ident_)
        Nothing -> Left ("internal: STM catchSTM# sat handler is not an owned global: " ++ LM.identityKey ident_)
      formals <- entryClosureFormals "stm catchSTM# sat" doc ident_
      let spells = map formalSpell formals
          binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length formals))) (Just spells) (Just ["lifted"]) Nothing Nothing [handlerKey] Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length formals) (fromInteger label) [handlerKey] [] spells ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- Nested-sat STM @catchSTM#@: the entry plus its four private
    -- rows (child action at @L+1@, handler entry at @L+2@, handler
    -- force at @L+3@, handler word-result at @L+4@) own five
    -- contiguous module-global labels. The shape re-proves from source
    -- through the nested-sat diagnosis (exactly two sats, disjoint
    -- from the single-sat lane by sat count); both frame operands are
    -- capture-materialized sat @Pap@ values, so the body alternative
    -- carries no operand refs. No skeleton, plan or contract is
    -- consulted.
    assembleSatNestAlt ident_ label labels = do
      unless (labels==[label,label+1,label+2,label+3,label+4]) (Left "STM nested-sat placement needs the entry plus its four private labels")
      shape <- case satNestFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM nested-sat placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case satNestOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM nested-sat operands are not top-level values: " ++ LM.identityKey ident_)
      formals <- entryClosureFormals "stm catchSTM# nested sat" doc ident_
      let spells = map formalSpell formals
          binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length formals))) (Just spells) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length formals) (fromInteger label) operandRefs [] spells ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- Transact-then-observe entry-seq spine: the entry plus its
    -- three resumes (force-atom, force-read, terminal) own four
    -- contiguous module-global labels. The shape and the operand
    -- pair (action worker, con-static initial value, in spine order)
    -- re-prove from source; the body alternative carries the three
    -- case-resume rows of the resume protocol. No skeleton, plan or
    -- contract is consulted.
    -- Retry-bypass branch value: the entry plus its single
    -- worker-case resume row own two contiguous module-global
    -- labels. The shape re-proves from source through
    -- 'bypassBranchDiagnosis' (exactly one MkSolo# alternative over
    -- the owned worker application, one non-recursive constructor
    -- box let, the MkSolo# terminal); the entry body alternative
    -- carries only the worker operand ref (the box constructor flows
    -- through the lowering request, never the body plan). No
    -- skeleton, plan or contract is consulted.
    assembleBypassBranchAlt ident_ label labels = do
      unless (labels==[label,label+1]) (Left "STM retry-bypass branch placement needs the entry plus its resume label")
      shape <- case bypassBranchFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM retry-bypass branch placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case bypassBranchOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM retry-bypass branch operands are not top-level values: " ++ LM.identityKey ident_)
      formals <- entryClosureFormals "stm retry-bypass branch" doc ident_
      let spells = map formalSpell formals
          binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length formals))) (Just spells) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length formals) (fromInteger label) operandRefs [] spells ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- Retry-bypass entry: the entry plus its force resume row at
    -- @L+1@ and its terminal resume row at @L+2@ own three
    -- contiguous module-global labels. The shape re-proves from
    -- source through 'bypassDiagnosis' (exactly one erased void
    -- formal, int result, one atomically# site over the owned
    -- worker, the int unbox, the MkSolo# terminal, no newTVar /
    -- readTVarIO / int-arithmetic sites); the entry body
    -- alternative carries the two case-resume rows of the resume
    -- protocol. No skeleton, plan or contract is consulted.
    assembleBypassAlt ident_ label labels = do
      unless (labels==[label,label+1,label+2]) (Left "STM retry-bypass entry placement needs the entry plus its two resume labels")
      shape <- case bypassFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM retry-bypass entry placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case bypassOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM retry-bypass entry operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["int"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefCaseBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["int"]
            (bypassResumes (toInteger label))
      pure (ident_,binding,Nothing,Just alt)
    -- Int-forward wrapper: the entry plus its single word-result
    -- resume row at @L+1@ own two contiguous module-global labels.
    -- The shape re-proves from source through 'forwardDiagnosis'
    -- (exactly two formals — a provably dead int word plus one
    -- erased void — int result, direct owned-worker application on
    -- the void token, no sat/newTVar/readTVarIO/arithmetic sites);
    -- the entry body alternative carries the single case-resume row
    -- of the resume protocol. No skeleton, plan or contract is
    -- consulted.
    assembleIntForwardAlt ident_ label labels = do
      unless (labels==[label,label+1]) (Left "STM int-forward wrapper placement needs the entry plus its resume label")
      shape <- case forwardFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM int-forward placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case forwardOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM int-forward operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["int","void"]) (Just ["int"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["int","void"] [] Nothing))
          alt=RefCaseBodyAlt ident_ label Function 2 (fromInteger label) operandRefs [] ["int","void"] ["int"]
            (forwardResumes (toInteger label))
      pure (ident_,binding,Nothing,Just alt)
    -- Nullary literal worker: the entry owns one module-global
    -- label. The shape re-proves from source through
    -- 'literalDiagnosis' (exactly one erased void formal, int
    -- result, direct @MkSolo#@ application over exactly one int
    -- number literal, no free variables or primop sites); the entry
    -- body alternative is a plain resumeless alternative. No
    -- skeleton, plan or contract is consulted.
    -- Discard handler: the entry plus its single word-result resume
    -- row at @L+1@ own two contiguous module-global labels. The
    -- shape re-proves from source through 'handlerDiagnosis'
    -- (lifted reentrant closure of a lifted formal plus an erased
    -- void, lifted result, outer I# unbox case over the applied
    -- formal, inner direct worker-application case with the sat I#
    -- rebox let and the MkSolo# terminal); the entry body
    -- alternative carries the single case-resume row of the resume
    -- protocol. No skeleton, plan or contract is consulted.
    assembleHandlerAlt ident_ label labels = do
      unless (labels==[label,label+1,label+2]) (Left "STM discard handler placement needs the entry plus its two resume labels")
      shape <- case handlerFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM handler placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case handlerOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM handler operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["lifted","void"]) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["lifted","void"] [] Nothing))
          alt=RefCaseBodyAlt ident_ label Function 2 (fromInteger label) operandRefs [] ["lifted","void"] ["lifted"]
            (handlerResumes (toInteger label))
      pure (ident_,binding,Nothing,Just alt)
    assembleReboxAlt ident_ label labels = do
      unless (labels==[label,label+1]) (Left "STM solo-rebox placement needs the entry plus its one resume label")
      shape <- case reboxFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM rebox placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case reboxOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM rebox operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefCaseBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["lifted"]
            (reboxResumes (toInteger label))
      pure (ident_,binding,Nothing,Just alt)
    assembleLiteralAlt ident_ label labels = do
      unless (labels==[label]) (Left "STM literal worker placement needs exactly its entry label")
      shape <- case literalFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM literal placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case literalOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM literal operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["int"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["int"]
      pure (ident_,binding,Nothing,Just alt)
    assembleEntrySeqAlt ident_ label labels = do
      unless (labels==[label,label+1,label+2,label+3]) (Left "STM entry-seq placement needs the entry plus its three resume labels")
      shape <- case entrySeqFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM entry-seq placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case entrySeqOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM entry-seq operands are not top-level values: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["int"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefCaseBodyAlt ident_ label Function 1 (fromInteger label) operandRefs [] ["void"] ["int"]
            (entrySeqResumes (toInteger label))
      pure (ident_,binding,Nothing,Just alt)
    -- STM Main @$wrun*@ import wrapper: a saturated imported
    -- FUNCTION tail with two erased VOID formals and @int@ result.
    -- The import proof resolves the helper callee; a wrapper whose
    -- proof fails refuses at once with its exact owed message
    -- instead of falling into the generic closure path. The envelope
    -- lowers it through the new bounded native family. No skeleton,
    -- plan or contract is consulted.
    assembleMainWRunImport ident_ label labels = do
      unless (labels==[label]) (Left "STM Main $wrun placement disagrees with source")
      case mainWRunCallee doc ident_ of
        Right _ -> pure ()
        Left _ -> case classifyMainBinding doc ident_ of
          Right (KindWRunImport found) -> Left (owedWRunFormalsMessage ident_ found)
          _ -> Left ("internal: STM Main $wrun lacks its import proof: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["void","void"]) (Just ["int"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void","void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 2 (fromInteger label) [] [] ["void","void"] ["int"]
      pure (ident_,binding,Nothing,Just alt)
    -- STM Main @run*@ forward: the single-reference parallel of the
    -- existing REF/REF/VOID forward tail. The incoming lifted value
    -- rides @Fiber.r[0]@ through unchanged; the continuation key
    -- resolves from the classification payload and rides the refs so
    -- the envelope agrees it against the proven entry. No skeleton,
    -- plan or contract is consulted.
    assembleMainRunForward ident_ label labels = do
      unless (labels==[label]) (Left "STM Main run forward placement disagrees with source")
      contKey <- case classifyMainBinding doc ident_ of
        Right (KindRunForward found) -> Right found
        Right _ -> Left ("internal: STM Main run forward placement without a source-proven shape: " ++ LM.identityKey ident_)
        Left why -> Left ("internal: STM Main run forward placement without a source-proven shape: " ++ LM.identityKey ident_ ++ ": " ++ why)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["lifted","void"]) (Just ["lifted"]) Nothing Nothing [contKey] Nothing
            (Just (BodyInfo ("b"++show label++".info") ["lifted","void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 2 (fromInteger label) [contKey] [] ["lifted","void"] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- STM Main @run*1@ continuation: records the entry alternative
    -- only (arity 2, @["lifted","void"]@ formals, @["lifted"]@
    -- result). The two resume rows are coordinator-placed decls, never
    -- Produce bindings, but the skeleton reserves their blocks so the
    -- assembler pins @labels == [label, label + 1, label + 2]@: a
    -- single-block placement (which would hand the next top entry
    -- the same @L+1@ global the outer resume MethodInfo claims)
    -- refuses here. A continuation whose proof fails refuses at once
    -- with its exact owed message instead of falling into the
    -- generic closure path. No skeleton, plan or contract is
    -- consulted.
    assembleMainRunContinuation ident_ label labels = do
      unless (labels==[label,label+1,label+2]) (Left "STM Main run continuation placement disagrees with source")
      case mainRunContProof doc ident_ of
        Right _ -> pure ()
        Left why -> case classifyMainBinding doc ident_ of
          Right (KindRunContinuation scrut) -> Left (owedRunContinuationMessage ident_ scrut)
          _ -> Left ("internal: STM Main run continuation placement without a source-proven shape: " ++ LM.identityKey ident_ ++ ": " ++ why)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["lifted","void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") ["lifted","void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 2 (fromInteger label) [] [] ["lifted","void"] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- STM Main sequencing driver: the entry plus N worker resumes
    -- plus three print-stage resumes per level own 1+4N contiguous
    -- module-global labels. The worker count re-proves from source
    -- through the driver proof; the body alternative carries the
    -- worker idents as operand refs so the collection join sees the
    -- call edges. No skeleton, plan or contract is consulted.
    assembleMainWMainDriver ident_ label labels = do
      count <- case mainWMainProof doc ident_ of
        Right proof -> Right (length (mwmLevels proof))
        Left why -> Left ("internal: STM Main driver placement without a source-proven shape: " ++ LM.identityKey ident_ ++ ": " ++ why)
      unless (labels==[label..label+4*toInteger count]) (Left "STM Main driver placement disagrees with source")
      workers <- case mainWMainProof doc ident_ of
        Right proof -> Right (map fst (mwmLevels proof))
        Left why -> Left ("internal: STM Main driver placement without source-proven workers: " ++ LM.identityKey ident_ ++ ": " ++ why)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["lifted"]) Nothing Nothing workers Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 1 (fromInteger label) workers [] ["void"] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    -- STM Main unit continuation: the entry plus its single resume
    -- own two contiguous module-global labels. The shape re-proves
    -- from source through the unit proof. No skeleton, plan or
    -- contract is consulted.
    assembleMainMain1 ident_ label labels = do
      unless (labels==[label,label+1]) (Left "STM Main unit continuation placement disagrees with source")
      case mainMain1Proof doc ident_ of
        Right _ -> pure ()
        Left why -> Left ("internal: STM Main unit placement without a source-proven shape: " ++ LM.identityKey ident_ ++ ": " ++ why)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") ["void"] [] Nothing))
          alt=RefBodyAlt ident_ label Function 1 (fromInteger label) [] [] ["void"] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    assembleLazyAlt ident_ label labels = do
      plan <- lowerLazyListTakePlan doc ctors ident_
      rows <- sourcePrivateInfos doc ident_ label
      unless (labels == label:map piLabel rows) (Left "lazy-list source/private placement disagrees")
      let refs=lazyListTakeRefs plan
          binding=ModuleBinding ident_ LM.KindCaf (Just label) Nothing Nothing Nothing Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") [] [] Nothing))
          alt=RefLetBodyAlt ident_ label Thunk 0 (fromInteger label) refs [] [] ["lifted"] rows
      pure (ident_,binding,Nothing,Just alt)
    assembleLexicalAlt ident_ label labels = do
      (infos, localFunctions)<-deriveLexicalInfosWithMembers doc ident_ label
      let entryRows=[row | row<-infos, isNothing (lexicalInfoFunction row)]
          memberRows=[row | row<-infos, isJust (lexicalInfoFunction row)]
      uses<-deriveLiteralUses doc ident_ label
      refs<-lexicalGlobalRefs doc ident_
      unless (labels==[label]++map lexicalInfoLabel entryRows++map lfiLabel localFunctions++map lexicalInfoLabel memberRows) (Left "lexical/local-function global placement disagrees with source")
      let binding=ModuleBinding ident_ LM.KindCaf (Just label) Nothing Nothing Nothing Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") [] [] Nothing))
          alt=RefLexicalBodyAlt ident_ label Thunk 0 (fromInteger label) refs [] [] ["lifted"] infos localFunctions uses
      pure (ident_,binding,Nothing,Just alt)
    assembleConstructorWorkerAlt ident_ label = do
      rows<-workerConstructorRows doc
      plan<-lowerConstructorWorkerPlan doc rows ident_
      let arity=workerArity plan
          args=replicate arity "lifted"
          binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger arity)) (Just args) (Just ["lifted"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") args [] Nothing))
          alt=RefBodyAlt ident_ label Function arity (fromInteger label) [] [] args ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    assembleTreeMainAlt ident_ label = do
      refs<-algebraicTreeMainRefs doc ident_
      let binding=ModuleBinding ident_ LM.KindCaf (Just label) Nothing Nothing Nothing Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") [] [] Nothing))
          alt=RefBodyAlt ident_ label Thunk 0 (fromInteger label) refs [] [] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    assembleAlgebraicAlt ident_ label labels = do
      infos<-deriveAlgebraicFunctionInfos doc ident_ label
      refs<-algebraicFunctionRefs doc ident_
      unless (labels==label:map algebraicInfoLabel infos) (Left "algebraic source placement disagrees")
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1) (Just ["lifted"]) (Just ["lifted"]) Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") ["lifted"] [] (Just ident_)))
          alt=RefAlgebraicBodyAlt ident_ label Function 1 (fromInteger label) refs [] ["lifted"] ["lifted"] infos
      pure (ident_,binding,Nothing,Just alt)
    assembleLifecycleAlt ident_ label labels = do
      unless (labels==[label]) (Left "lifecycle global placement disagrees with source")
      alt<-lifecycleCandidate doc ident_ label globalOwner docHash srcHash
      -- The retained worker is closed apart from its single int
      -- formal: no sibling, import, constructor or static reference
      -- rides the row, and the erased state tokens never materialize.
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just 1)
            (Just ["int"]) (Just ["int"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") ["int"] [] Nothing))
      pure (ident_,binding,Nothing,Just alt)
    assembleListAlt ident_ label labels = do
      refs<-listConstructorLetRefs doc ident_
      unless (labels==[label]) (Left "list-let global placement disagrees with source")
      let binding=ModuleBinding ident_ LM.KindCaf (Just label) Nothing Nothing Nothing Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") [] [] Nothing))
          alt=RefBodyAlt ident_ label Thunk 0 (fromInteger label) refs [] [] ["lifted"]
      pure (ident_,binding,Nothing,Just alt)
    assembleLetAlt ident_ label labels = do
      plan <- closedLetSource doc ident_
      rows <- closedLetPrivateInfos doc ident_ label
      unless (labels==label:map piLabel rows) (Left "closed let global placement disagrees with source")
      let refs=closedLetRefs plan
          binding=ModuleBinding ident_ LM.KindCaf (Just label) Nothing Nothing Nothing Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") [] [] Nothing))
          alt=RefLetBodyAlt ident_ label Thunk 0 (fromInteger label) refs [] [] ["lifted"] rows
      pure (ident_,binding,Nothing,Just alt)
    -- | Assemble the imported word-call CAF alternative: the entry
    -- label plus exactly one word-result resume label from the
    -- authoritative block placement, the single imported callee as the
    -- only reference, and a CAF row with no arity or spellings. The
    -- analyzer re-proves the source shape, so producer and envelope
    -- agree by construction.
    assembleBoxedWordCallAlt ident_ label labels = do
      source <- analyzeBoxedWordCall doc ident_
      unless (labels == [label, label + 1])
        (Left "boxed word call global block placement disagrees")
      let refs = [bwcCallee source]
          binding = ModuleBinding ident_ LM.KindCaf (Just label) Nothing Nothing
            Nothing Nothing Nothing refs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info") [] [] (Just ident_)))
          alt = RefCaseBodyAlt ident_ label Thunk 0 (fromInteger label) refs [] [] ["lifted"]
            [CaseWordResultResume (label + 1) 0 0 1]
      pure (ident_, binding, Nothing, Just alt)
    assembleCaseAlt ident_ label labels cls_ rhs_ = do
      (_,_,formals,argSpells,resultReps) <- closureShape cls_
      layout <- caseResumeLayout doc ident_
      -- The sequencing spine allocates one private row per sat action
      -- plus two per catch# terminal after the resume blocks (the entry
      -- and resume Infos plus the private FUNCTION/catch rows the case
      -- lane allocates); the established families carry no private rows.
      privates <- if schedSeqShape doc ident_ then schedPrivateCount doc ident_ else pure 0
      unless (length labels == length layout + 1 + privates) (Left "REF case global block placement disagrees")
      let refs = caseGlobalRefs (closureBodyOf rhs_)
          resumes = [if fpFmaCallShape doc ident_ || doubleFmaCallShape doc ident_ then CaseWordResultResume l 0 0 1 else if savedW == 0 then CaseResume l incoming saved else CaseWordResume l incoming saved savedW | (l,(incoming,saved,savedW)) <- zip (drop 1 labels) layout]
          binding = ModuleBinding ident_ (if isFun cls_ then LM.KindFunction else LM.KindCaf) (Just label) (if isFun cls_ then Just (toInteger (length formals)) else Nothing)
            (if isFun cls_ then Just argSpells else Nothing) (if isFun cls_ then Just resultReps else Nothing) Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") argSpells [] (if fpFmaShape doc ident_ then Nothing else if isFun cls_ || not (null resumes) then Just ident_ else Nothing)))
          alt = if null resumes then RefBodyAlt ident_ label (if isFun cls_ then Function else Thunk) (length formals) (fromInteger label) refs [] argSpells resultReps
            else RefCaseBodyAlt ident_ label (if isFun cls_ then Function else Thunk) (length formals) (fromInteger label) refs [] argSpells resultReps resumes
      pure (ident_,binding,Nothing,Just alt)
    -- Parked input families (awaitPark, readerChild, $wprog and
    -- the four foreign leaves) assemble their source-proven body
    -- alternative here, ahead of the generic case lane. Formal
    -- spells replay the parked spelling (word/addr kept
    -- distinct), refs ride the body globals, and resume rows
    -- mirror the case lane. No skeleton, plan or contract is
    -- consulted.
    assembleParkedAlt ident_ label labels cls_ rhs_ = do
      (_, _, formals, _, resultReps) <- closureShape cls_
      let fun_ = isFun cls_
          spells = map parkedFormalSpell formals
      layout <- case parkedBlockLayout doc ident_ of
        Right found -> Right found
        Left why -> Left ("internal: parked placement without a source-proven layout: " ++ LM.identityKey ident_ ++ ": " ++ why)
      privates <- case parkedPrivateCount doc ident_ of
        Right found -> Right found
        Left why -> Left ("internal: parked placement without a source-proven private count: " ++ LM.identityKey ident_ ++ ": " ++ why)
      unless (labels == [label .. label + toInteger (length layout) + toInteger privates])
        (Left "parked placement needs the entry plus one label per resume and private row")
      let body = closureBodyOf rhs_
          refs = caseGlobalRefs body
          resumes = [if savedW == 0 then CaseResume l incoming saved else CaseWordResume l incoming saved savedW | (l,(incoming,saved,savedW)) <- zip (drop 1 labels) layout]
          binding = ModuleBinding ident_ (if fun_ then LM.KindFunction else LM.KindCaf) (Just label)
            (if fun_ then Just (toInteger (length formals)) else Nothing)
            (if fun_ then Just spells else Nothing)
            (if fun_ then Just resultReps else Nothing) Nothing Nothing refs Nothing
            (Just (BodyInfo ("b"++show label++".info") (if fun_ then spells else []) [] (if fun_ then Just ident_ else Nothing)))
          alt = if null resumes then RefBodyAlt ident_ label (if fun_ then Function else Thunk) (length formals) (fromInteger label) refs [] spells resultReps
            else RefCaseBodyAlt ident_ label (if fun_ then Function else Thunk) (length formals) (fromInteger label) refs [] spells resultReps resumes
      pure (ident_,binding,Nothing,Just alt)
    closureBodyOf (AstClosure _ _ _ _ body _ _) = body
    closureBodyOf _ = AstApp voidPrimIdentity []
    closureShape (FunClass c args spells resultReps) = Right (Reentrant, c, args, spells, resultReps)
    closureShape (CafClass c resultReps) = Right (Updatable, c, [], [], resultReps)
    isFun (FunClass _ _ _ _) = True
    isFun _ = False
    lookupSkeleton i table = case lookup i table of
      Just found -> Right found
      Nothing -> Left ("internal: skeleton missing for planned binding: " ++ LM.identityKey i)
    resolveBlock (blockLabel, globalLabel, SkBlock role calls cons alts) = do
      callSites <- mapM (resolveCall sib extDecl imports) calls
      conUses <- mapM conUseOf cons
      mapM_ altConOf alts
      plan <- lookupPlan ident blockLabel globalLabel
      pure (blockLabel, role, callSites, conUses, alts, plan)
    conUseOf con = do
      conIdent <- conIdentOf con
      case [ctor | ctor <- ctors, LM.identityKey (LM.ctorId ctor) == LM.identityKey conIdent] of
        (ctor : _) -> Right (ConUse conIdent (fromInteger (toInteger (LM.ctorTag ctor))) (LM.ctorFieldReps ctor))
        [] -> Left ("block uses an undeclared constructor: " ++ LM.identityKey conIdent)
    altConOf con = do
      conIdent <- conIdentOf con
      unless (LM.identityKey conIdent `elem` map (LM.identityKey . LM.ctorId) ctors)
        (Left ("alternative matches an undeclared constructor: " ++ LM.identityKey conIdent))
    lookupPlan binding blockLabel globalLabel = case lookup (binding, blockLabel) plans of
      Nothing -> Left ("missing block plan from the emitter backend: " ++ LM.identityKey binding ++ " " ++ blockLabel)
      Just plan -> do
        unless (mOwner (pMethod plan) == globalOwner)
          (Left ("block plan owner disagrees with module-global placement: " ++ LM.identityKey binding ++ " " ++ blockLabel))
        unless (mName (pMethod plan) == "b" ++ show globalLabel)
          (Left ("block plan name disagrees with module-global placement: " ++ LM.identityKey binding ++ " " ++ blockLabel ++ " (want b" ++ show globalLabel ++ ")"))
        unless (pDocHash plan == docHash && pSrcHash plan == srcHash)
          (Left ("block plan hashes differ from the request: " ++ LM.identityKey binding ++ " " ++ blockLabel))
        pure (Just plan)
    bindingRefs captures resolved = do
      -- Case-alternative constructor idents ride the resolved blocks
      -- as 'AstIdent'; they convert through the same 'conIdentOf' key
      -- 'altConOf' already validated them against, so both sides of
      -- the membership test are link-metadata identities and an
      -- unconvertible alternative refuses loudly instead of dropping
      -- a reference.
      altKeys <- mapM conIdentOf
        [con | (_, _, _, _, altCons, _) <- resolved, con <- altCons]
      let mentioned = captures ++ concatMap refIdents resolved ++ altKeys
      mapM_ requireTop mentioned
      pure (nubIdentKeyed mentioned)
      where
        refIdents (_, _, callSites, conUses, _, _) =
          [callIdent | CallSite (CallBinding callIdent) _ _ _ <- callSites]
            ++ [cuCon use | use <- conUses]
    closureCaptures formals rhs = do
      body <- closureBody ident rhs
      let bound = map scopeKey (map binderIdent formals ++ collectBinders body)
          candidates = collectVars body
      -- Captures are saved closure VALUES, hence bindings: constructor
      -- references are uses, not captures, and resolve through the
      -- provided constructors and con-use refs instead.
      pure (nubIdentKeyed [capIdent | v <- candidates, Right capIdent <- [refIdent "capture" v]
        , v /= voidPrimIdentity
        , scopeKey v `notElem` bound, identEntity v == BindingEntity])
    assembleContract binding update ccs captures resolved = case resolved of
      [] -> Left ("internal: contract without blocks: " ++ LM.identityKey binding)
      ((firstLabel, _, _, _, _, _) : _) -> do
        blocks <- mapM contractBlock resolved
        pure (BodyContract binding update ccs captures firstLabel blocks docHash srcHash)
      where
        contractBlock (blockLabel, role, callSites, conUses, _, Just plan) =
          Right (BodyBlock blockLabel role plan callSites conUses)
        contractBlock (blockLabel, _, _, _, _, Nothing) =
          Left ("internal: block without a plan: " ++ LM.identityKey binding ++ " " ++ blockLabel)

lexicalShape :: AstDoc -> LM.Identity -> Bool
lexicalShape doc ident=lexicalRouteIsStandalone doc ident
