-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the STM primop-APPLICATION family.
--
-- 'ModuleStmApp' classifies five application families in the captured
-- @CatchStmEntry@ frontend output (doc SHA
-- @00f3bcc630685bbb3d42604c818f23c13832781f44d617afa0de25c290b2f248@):
-- @catchSTM#@ protected applications, @catchRetry#@ applications,
-- @atomically#@ case scrutinees, and the @newTVar#@\/@readTVarIO#@
-- transact-then-observe building blocks. This module lowers the
-- IMPLEMENTED lane through the existing producer seam and fails
-- closed everywhere else. It never edits shared files, never invents
-- RTS APIs, and never weakens an existing refusal.
--
-- Implemented (each emits one entry 'FinishedMethod'): the direct
-- @catchRetry#@ application (capture witness @bypassProtected@: one
-- erased @VOID@ formal, direct saturated application to two owned
-- globals), the direct @catchSTM#@ application (two owned globals plus
-- the erased @void#@ token, e.g. the production @bypassLeft@ spine
-- read directly), and the @catchSTM#@ sat family with exactly one sat
-- and an owned-global handler (e.g. @successProtected@). One entry
-- method per application: materialize the operands as @Pap@ values
-- (owned globals through the owned @infos@ window plus
-- @Pap.ofFunction@; the sat child through the EXISTING sat-capture
-- interface: 'satCapturePlan', 'satPrivateInfo' and 'satCaptureOps',
-- never an invented runtime), install the frame push (atomic reserve
-- inside, boolean status), return @reserveFailed@ on @False@, else
-- enter the left\/child action through @Stm.enterNullaryAction@ and
-- return its status. The sat action method itself stays sibling-owned
-- (existing REF tail lowering over the sat body under the private
-- FUNCTION row at @entryLabel+1@); this module emits the entry only.
--
-- ADR0018 formal counting: the declared formal arity is 1 (@["void"]@)
-- while the physical lanes stay 0W0R (the erased formal banks
-- nothing). The method reads no @r@ bank slots: operands ride the
-- @infos@ table, never the Fiber bank. Reserve-before-claim lives
-- inside the RTS push (verified @CatchRetryFrame.push@ reserves
-- @(2,4)@ atomically before any mutation); the failure branch returns
-- the @reserveFailed@ status untouched, mirroring the @catchPushOps@
-- convention. Continuations re-enter through canonical RTS dispatch
-- only: @CatchRetryFrame.run@ merges the child transaction on normal
-- return, @unwind@ enters the right branch on @STM_RETRY@ (retaining
-- left reads) and propagates anything else with @currentTxn@
-- restored. The generated code writes no @Fiber.next@, loads no body
-- @Info@, and guesses no CAF\/direct @Info@.
--
-- Classified but OWED (fail-closed entry points below): the
-- multi-sat and sat-handler @catchSTM#@ shapes (the entry carries
-- exactly one capture environment and one owned-global handler), the
-- @atomically#@ skeletons (result
-- continuations need the S4 resume protocol: @newTVar#@ unboxed
-- case binders, @readTVarIO#@ observe cases and @*#@\/@+#@ integer
-- arithmetic across a kept frame), and the @newTVar#@\/@readTVarIO#@
-- building blocks (mid-entry effect sequencing over case scrutinees
-- with kept continuations, same owed resume protocol, plus
-- statics-table operand windows this slice does not own). A single
-- closed entry method cannot span a case scrutinee and its
-- continuations: @AtomicallyFrame@ re-entry (@reenter@,
-- @parkKeepingFrame@) is RTS-side and the generated resume methods do
-- not exist yet, so these lanes stay fail-closed with precise messages
-- rather than emitting a truncated entry. Multi-sat families and
-- sat-handlers likewise refuse with precise messages: the entry
-- carries exactly one capture environment and one owned handler.
--
-- Main-document finding: @Main.jstg.json@ exists under the expected
-- name in the capture @jstg\/@ directory. It contains NO primop
-- sites (verified: the document has no @primop@ operation): its
-- @$wrun*@\/@run*@ wrappers are cross-module @App@ nodes of the
-- helper @$wentry*@ workers, i.e. existing REF\/import lowering
-- territory, not this module.
--
-- RTS verification status (read-only sources under @jvm\/rts@):
-- @CatchStmFrame.push@, @CatchRetryFrame.push@, @AtomicallyFrame.push@,
-- @Stm.enterNullaryAction@, @Stm.newTVar@, @Stm.readTVarIO@,
-- @StmTxn.beginOrElse@\/@mergeChild@\/@commitChildEx@\/@mergeReads@,
-- @Stm.resumeIfPending@ and @CatchFrame.pushCompiled@ all exist with
-- the descriptors pinned in 'proposedStmAppAdmissions'. Naming drift
-- note: the S4 deferral messages name @CatchFrame.pushCompiled@, which
-- is the @catch#@ geometry (USER-exception mask transitions, no child
-- transaction). The STM-family frame is @CatchStmFrame.push@ (child
-- transaction nest on push, merge\/abort on return\/unwind, @STM_RETRY@
-- and async bypass of the handler); this lowering uses the STM-family
-- frame. Root to confirm the intended geometry if @pushCompiled@ was
-- meant literally for @catchSTM#@.
--
-- Waiting dependencies for the parent\/Root: writer admission of
-- 'proposedStmAppAdmissions' (none of the six triples is admitted
-- today; @CatchFrame.pushCompiled@, @Stm.writeTVar@ and @Stm.retry@
-- are, but none covers an application push or @enterNullaryAction@),
-- a @checkFrameDiscipline@ application-push role (boolean-push static
-- plus @IfNe@\/@reserveFailed@ branch with no raw push virtuals;
-- today any method carrying @reserveFailed@ without an explicit
-- @reserve@ refuses; the sat entry additionally binds its free
-- formals once each from the bank ahead of the capture window and
-- carries the private sat FUNCTION row beside its entry row),
-- sibling lowering of the operand workers (direct children, handlers
-- and every sat body: this module references their @infos@
-- declarations by label and never mints them), the sibling
-- sat-capture private FUNCTION row at @entryLabel+1@ plus the sat
-- action method under it (existing REF tail lowering over the sat
-- body), and the S4 resume protocol for the owed skeleton lanes.
{-
SEAM-PROPOSAL (plain text; the parent\/Root applies it to shared files;
this module applies nothing itself).

1. Produce dispatch (native-hs\/plan-model\/ModuleProduce.hs, guard
chain beside the stmRetryShape line; import
ModuleStmAppLower (catchRetryAppShape, catchRetryAppFacts,
catchRetryAppOperandRefs) and ModuleStmApp (catchRetryAppShape is
already classified there -- reuse that predicate, not a new one):

      else if catchRetryAppShape doc ident then assembleCatchRetryAppAlt ident entryGlobal blockGlobals

   Assembler (beside assembleStmRetryAlt):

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

   NOTE: operand workers (bypassLeft\/bypassRight and, later, sat
   bodies) must be placed with labels by their owning outcome BEFORE
   this assembler resolves operand labels; absence refuses below.

1b. Produce dispatch, direct @catchSTM#@ lane (same file, beside the
above; import ModuleStmAppLower (catchStmDirectDiagnosis,
catchStmDirectOperandRefs)):

      else if isDirectCatchStm doc ident then assembleCatchStmDirectAlt ident entryGlobal blockGlobals

   where isDirectCatchStm doc ident =
   either (const False) (const True) (catchStmDirectDiagnosis doc ident).
   Assembler mirrors assembleCatchRetryAppAlt with arity 1
   @["void"]@, refs from catchStmDirectOperandRefs, and the direct
   contract (single void formal, direct saturated @catchSTM#@ to two
   owned globals). Fails closed when either operand lacks a top-level
   identity.

1c. Produce dispatch, @catchSTM#@ sat lane (same file; import
ModuleStmApp (catchStmAppShape) and ModuleStmAppLower
(catchStmSatOperandRefs)):

      else if catchStmAppShape doc ident then assembleCatchStmSatAlt ident entryGlobal blockGlobals

   Assembler: placement label L; refs @[handlerKey]@ from
   catchStmSatOperandRefs (refuses a sat-handler: the entry carries
   exactly one owned-global handler); arity @length formals@ with
   spells read from the source closure formals (@[]@-rep formal spells
   @"void"@); alt @RefBodyAlt ident L Function arity L [handlerKey] []
   spells ["lifted"]@; binding row mirrors it with @BodyInfo@
   @("b"++show L++".info")@ over the same spells. The sibling
   sat-capture outcome places the private FUNCTION row at @L+1@ (name,
   formal arity, env lanes from 'satPrivateInfo') and lowers the sat
   action method under it via existing REF tail lowering; absence
   refuses in lowering below.

2. Envelope collection\/assembly gates
(native-hs\/plan-model\/ModuleEnvelope.hs; import ModuleStmApp
(catchStmAppShape) and ModuleStmAppLower (catchRetryAppShape,
catchStmDirectDiagnosis, lowerCatchRetryAppMethod,
lowerCatchStmDirectMethod, lowerCatchStmSatMethod)):

   helperLowerOne, beside the stmRetryShape guard:

  | [appAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, catchRetryAppShape doc ident] =
      case lowerCatchRetryAppMethod doc req appAlt of
        Right appMethod -> Right [appMethod]
        Left why -> Left (InvalidDocument ("library STM catchRetry# contradicts its source shape: " ++ why))

   helperLowerOrdinary, beside the stmRetryShape fallback guard:

    Nothing | Just appAlt <- lookupAlt ident, catchRetryAppShape doc ident ->
      case lowerCatchRetryAppMethod doc req appAlt of
        Right appMethod -> Right [appMethod]
        Left why -> Left (InvalidDocument ("library STM catchRetry# contradicts its source shape: " ++ why))

   Both helpers repeat the two @catchSTM#@ lanes beside the
   @catchRetry#@ guards: a direct lane guarded by the local direct
   predicate (@either (const False) (const True)
   (catchStmDirectDiagnosis doc ident)@) through
   lowerCatchStmDirectMethod, and a sat lane guarded by
   catchStmAppShape through lowerCatchStmSatMethod (each single
   method: @Right [method]@ on success, @InvalidDocument@ on @Left@).

3. Caller (collection join; parent places exactly): beside the
method-equality gate that compares re-derived methods, add:

      case checkStmAppJoin doc req appAlt suppliedMethod of
        Right () -> Right ()
        Left why -> Left (InvalidDocument ("library STM application join contradicts its source shape: " ++ why))

   using ModuleStmAppLower.checkStmAppJoin. The join already
   re-derives every implemented lane (@catchRetry#@ direct, @catchSTM#@
   direct, @catchSTM#@ sat) and refuses owed shapes; no further caller
   edit is needed for these lanes.

4. Validator (native-hs\/plan-model\/FinishedMethod.hs; Root review):
admit exactly ModuleStmAppLower.proposedStmAppAdmissions into
admittedStatics, and extend checkFrameDiscipline with the
application-push role: a method whose only frame carrier is a
boolean-returning application-push static (CatchStmFrame.push,
CatchRetryFrame.push, AtomicallyFrame.push) followed by the
IfNe\/reserveFailed-return branch and Stm.enterNullaryAction, with
no raw push virtuals and no pops, validates as an entry role. The
sat entry additionally binds each free formal once from the bank
(@r@ for reference lanes incl. @unlifted@, @w@ for @int@) into its
capture env slots ahead of the capture window, and carries two info
rows (entry plus the private sat FUNCTION row); both rows validate
as stated and the sibling owns the action method under the private
row.

5. Makefile (beside native-stm-seq-check-build):

.PHONY: native-stm-app-lower-check-build
.NOTPARALLEL: native-stm-app-lower-check-build
native-stm-app-lower-check-build: ## Strict STM application lowering checks (exact -i closure plan-model, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmapplowercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stmapp-lower-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-app-lower-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmAppLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-app-lower-check"
-}
module ModuleStmAppLower
  ( proposedStmAppAdmissions
  , CatchStmDirectShape (..)
  , catchStmDirectDiagnosis
  , catchStmDirectOperandRefs
  , catchStmSatOperandRefs
  , catchRetryAppOperandRefs
  , lowerCatchRetryAppMethod
  , lowerCatchStmDirectMethod
  , lowerCatchStmSatMethod
  , stmSatPrivateMethodInfos
  , entryClosureFormals
  , formalSpell
  , lowerCatchStmAppMethod
  , lowerAtomicallyAppMethod
  , lowerNewTVarAppMethod
  , lowerReadTVarIOAppMethod
  , owedCatchStmSatMessage
  , owedAtomicallyMessage
  , owedNewTVarMessage
  , owedReadTVarIOMessage
  , checkStmAppJoin
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstDoc
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (..)
  , AstOperation (..)
  , AstRep (..)
  , AstRhs (..)
  , Entity (BindingEntity)
  , astItems
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleSchedSat
  ( SatCapture (..)
  , SatCaptureSite (..)
  , satCaptureOps
  , satCapturePlan
  , satPrivateInfo
  )
import ModuleSchedSeq (SchedSat (..))
import ModuleStmApp
  ( AtomicallyAppShape (..)
  , CatchRetryAppShape (..)
  , CatchStmAppShape (..)
  , NewTVarAppShape (..)
  , ReadTVarIOAppShape (..)
  , atomicallyAppDiagnosis
  , catchRetryAppDiagnosis
  , catchStmAppDiagnosis
  , catchStmAppShape
  , newTVarAppDiagnosis
  , readTVarIOAppDiagnosis
  )

-- ------------------------------------------------------- RTS triples

-- | The exact runtime triples this lowering emits or names, each
-- verified against its @jvm\/rts@ source. None is admitted by the
-- shared validator today ('FinishedMethod.admittedStatics' covers
-- only @CatchFrame.pushCompiled@, @Stm.writeTVar@ and @Stm.retry@
-- plus the non-STM slices); the writer admits these through the
-- seam proposal, never here.
proposedStmAppAdmissions :: [(String, String, String)]
proposedStmAppAdmissions =
  [ catchRetryPushTriple
  , catchStmPushTriple
  , atomicallyPushTriple
  , enterNullaryTriple
  , newTVarTriple
  , readTVarIOTriple
  ]

-- | @CatchRetryFrame.push@ (@CatchRetryFrame.java@: atomic @(2,4)@
-- reserve, begins the left child, caller enters left afterward).
catchRetryPushTriple :: (String, String, String)
catchRetryPushTriple =
  ("ghcjvm.rts.CatchRetryFrame", "push"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")

-- | @CatchStmFrame.push@ (@CatchStmFrame.java@: atomic @(1,4)@
-- reserve, begins the child transaction, caller enters the action).
catchStmPushTriple :: (String, String, String)
catchStmPushTriple =
  ("ghcjvm.rts.CatchStmFrame", "push"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)Z")

-- | @AtomicallyFrame.push@ (@AtomicallyFrame.java@: atomic @(1,3)@
-- reserve, installs a fresh transaction, caller enters the action).
atomicallyPushTriple :: (String, String, String)
atomicallyPushTriple =
  ("ghcjvm.rts.AtomicallyFrame", "push"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")

-- | @Stm.enterNullaryAction@ (@Stm.java@: void-step entry of a
-- 1-void @Pap@, thunk or @FUNCTION@ info through @Apply.applyVoid@).
enterNullaryTriple :: (String, String, String)
enterNullaryTriple =
  ("ghcjvm.rts.Stm", "enterNullaryAction"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | @Stm.newTVar@ (@Stm.java@: allocate an unbound @TVar@; named for
-- the owed skeleton, emitted by no method here).
newTVarTriple :: (String, String, String)
newTVarTriple = ("ghcjvm.rts.Stm", "newTVar", "(Ljava/lang/Object;)Lghcjvm/rts/TVar;")

-- | @Stm.readTVarIO@ (@Stm.java@: acquire-read without a
-- transaction; named for the owed skeleton, emitted by no method
-- here).
readTVarIOTriple :: (String, String, String)
readTVarIOTriple =
  ("ghcjvm.rts.Stm", "readTVarIO", "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")

-- | The exact @Pap.ofFunction@ triple the @checkPapOperand@ window
-- requires: the owned @infos@ load plus @FLdcInt@ index must
-- immediately precede it, and the index must resolve to a declared
-- positive-arity @FUNCTION@ info in the supplied module context.
papTriple :: (String, String, String)
papTriple = ("ghcjvm.rts.Pap", "ofFunction", "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;")

-- ------------------------------------------------------- shared gates

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c

ownerOf :: AstDoc -> String
ownerOf doc = "hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc)

checkHashes :: String -> ModuleRequest -> Either String ()
checkHashes family req =
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left (family ++ " request lacks source and document hashes"))

checkPlacementCounts :: String -> ModuleRequest -> RefBodyAlt -> Either String ()
checkPlacementCounts family req alt =
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left (family ++ " source entry is not placed by the request inventory"))

checkLabelIndex :: String -> RefBodyAlt -> Either String Int
checkLabelIndex family alt = do
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left (family ++ " source label and info index disagree"))
  Right (fromInteger (rbaLabel alt))

-- | Only the plain constructor carries an application tail. The case,
-- let, lexical, algebraic and lifecycle constructors carry resumes or
-- private infos this lowering never reads; they refuse here.
isPlainAlt :: RefBodyAlt -> Bool
isPlainAlt RefBodyAlt{} = True
isPlainAlt _ = False

bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingIdentity _ = Nothing

-- | The operand reference pair the producer must cover: the left and
-- right @catchRetry#@ operand identities in spine order. 'Nothing'
-- when either operand is not a top-level value (unreachable for a
-- proven shape, which already demands owned globals).
catchRetryAppOperandRefs :: CatchRetryAppShape -> Maybe [LM.Identity]
catchRetryAppOperandRefs shape = case
  (bindingIdentity (craLeft shape), bindingIdentity (craRight shape)) of
    (Just left, Just right) -> Just [left, right]
    _ -> Nothing

-- | Materialize one owned function operand as a @Pap@: the owned
-- @infos@ load window plus @Pap.ofFunction@ that 'checkPapOperand'
-- agrees against the declared @FUNCTION@ infos of the supplied
-- module context. The index is the operand's placement label (the
-- assembly index rule: the infos index is the label).
papOf :: String -> Int -> [FinishedOp]
papOf owner idx =
  [ FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx
  , FArrayLoad
  , FInvokeStatic papOwner papName papDesc
  ]
  where
    (papOwner, papName, papDesc) = papTriple

-- ------------------------------------------------- catchRetry# lowering

-- | Re-derive the exact source proof and all request placement
-- metadata, then emit the complete entry method: the fiber, the left
-- and right operand @Pap@ values (owned @infos@ window plus
-- @Pap.ofFunction@ each), the exact @CatchRetryFrame.push@ install
-- through the boolean failure branch (untouched @reserveFailed@
-- return, mirroring @catchPushOps@), then the @Stm.enterNullaryAction@
-- entry of the left action plus the status return. The tail writes no
-- banks and performs no explicit reserve: the atomic @(2,4)@ reserve
-- lives inside @CatchRetryFrame.push@, so reserve-before-claim holds
-- without a separate claim step.
--
-- ADR0018 counts the erased @VOID@ formal: the declared formal arity
-- is 1 (@["void"]@) while the physical lanes stay 0W0R (neither the
-- formal nor the operands ride the Fiber bank).
--
-- Continuations re-enter through canonical RTS dispatch, never through
-- generated methods: @CatchRetryFrame.run@ merges the left child into
-- the outer transaction on normal return; @unwind@ enters the right
-- branch (retaining left reads) on @STM_RETRY@ and restores
-- @currentTxn@ while propagating anything else. The emitted method
-- writes no @Fiber.next@ and loads no body @Info@.
lowerCatchRetryAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchRetryAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm catchRetry# application alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm catchRetry# request module differs from its source document")
  checkHashes "stm catchRetry#" req
  checkPlacementCounts "stm catchRetry#" req alt
  shape <- catchRetryAppDiagnosis doc (rbaIdent alt)
  operandRefs <- case catchRetryAppOperandRefs shape of
    Just refs -> Right refs
    Nothing -> Left "stm catchRetry# operand identity is not a top-level value"
  label <- checkLabelIndex "stm catchRetry#" alt
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == operandRefs
      && null (rbaCaptures alt))
    (Left "stm catchRetry# body alternative disagrees with the source contract")
  entryRow <- case [row | row <- mrBindings req, mbId row == craEntry shape] of
    [row] -> Right row
    [] -> Left "stm catchRetry# request has no binding placement row"
    _ -> Left "stm catchRetry# request has duplicate binding placement rows"
  checkCatchRetryEntry shape alt operandRefs entryRow
  leftLabel <- operandLabel "stm catchRetry# left" req (operandRefs !! 0)
  rightLabel <- operandLabel "stm catchRetry# right" req (operandRefs !! 1)
  let owner = ownerOf doc
      okLabel = "b" ++ show label ++ "ok"
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      (pushOwner, pushName, pushDesc) = catchRetryPushTriple
      (enterOwner, enterName, enterDesc) = enterNullaryTriple
      code = [FLabel ("b" ++ show label)]
        ++ [FLoadRef 1]
        ++ papOf owner leftLabel
        ++ papOf owner rightLabel
        ++ [ FInvokeStatic pushOwner pushName pushDesc
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1
           ]
        ++ papOf owner leftLabel
        ++ [ FInvokeStatic enterOwner enterName enterDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (craEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkCatchRetryEntry _shape alt_ operandRefs_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == operandRefs_ && mbBody row == Nothing)
        (Left "stm catchRetry# binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm catchRetry# body metadata disagrees with its void-formal source closure")
        Nothing -> Left "stm catchRetry# binding placement lacks body metadata"

-- | Resolve one owned function operand to its @infos@ index: a
-- function placement row with a valid label, a positive formal arity
-- (the @checkPapOperand@ target rule) and a lifted result, covered
-- by the request inventory. The sibling outcome mints these rows;
-- absence fails closed here, never silently.
operandLabel :: String -> ModuleRequest -> LM.Identity -> Either String Int
operandLabel family req key = do
  unless (key `elem` mrInventory req)
    (Left (family ++ " operand is not covered by the request inventory"))
  case [row | row <- mrBindings req, mbId row == key] of
    [row] -> do
      unless (mbKind row == LM.KindFunction)
        (Left (family ++ " operand placement is not a function"))
      case mbLabel row of
        Just l | 0 <= l && l <= 2147483647 -> case mbArity row of
          Just a | a >= 1 -> case mbResultReps row of
            Just ["lifted"] -> Right (fromInteger l)
            _ -> Left (family ++ " operand result is not lifted")
          _ -> Left (family ++ " operand has no positive formal arity")
        _ -> Left (family ++ " operand has no valid label")
    [] -> Left (family ++ " request has no operand placement row")
    _ -> Left (family ++ " request has duplicate operand placement rows")

-- --------------------------------------------- catchSTM# direct lane

-- | Facts for a direct @catchSTM#@ application: the entry and the
-- owned-global child\/handler operand identities by position. This is
-- the sibling of the @catchRetry#@ direct shape: two owned globals
-- plus the erased @void#@ token, no enclosing sat let. 'ModuleStmApp'
-- still refuses this spine upstream (missing-sat message); the proof
-- here is local and mirrors the catchRetry discipline field for
-- field, so the Root geometry decision stays explicit.
data CatchStmDirectShape = CatchStmDirectShape
  { cddEntry :: LM.Identity
  , cddChild :: AstIdent
  , cddHandler :: AstIdent
  } deriving (Eq, Show)

-- | Diagnose one identity against the direct @catchSTM#@ family.
catchStmDirectDiagnosis :: AstDoc -> LM.Identity -> Either String CatchStmDirectShape
catchStmDirectDiagnosis doc wanted = do
  unless (inSourceModule doc wanted)
    (Left "stm catchSTM# direct entry identity is outside the source module inventory")
  (binder, rhs) <- lookupTopEntry "stm catchSTM# direct" doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left "stm catchSTM# direct entry is not a closure"
    AstClosure update _ _ args body typeReps _ -> do
      unless (update == "reentrant")
        (Left "stm catchSTM# direct entry is not a reentrant closure")
      unless (typeReps == Just [AstRep "lifted"])
        (Left "stm catchSTM# direct entry result is not lifted")
      unless (binderReps binder == [AstRep "lifted"])
        (Left "stm catchSTM# direct entry binder is not lifted")
      case args of
        [voidFormal] ->
          unless (isVoidBinder voidFormal)
            (Left "stm catchSTM# direct entry does not take exactly one erased void formal")
        _ -> Left "stm catchSTM# direct entry does not take exactly one erased void formal"
      case body of
        AstOp op opArgs reps _ -> case op of
          PrimOp name
            | name == "catchSTM#" -> checkDirectArgs wanted (ownedTopKeys doc) opArgs reps
            | otherwise -> Left ("stm catchSTM# direct body names a different primop: " ++ name)
          PrimCall _ _ -> Left "stm catchSTM# direct body names a different operation"
          ForeignDynamic _ _ -> Left "stm catchSTM# direct body names a different operation"
          ForeignStatic _ _ _ _ -> Left "stm catchSTM# direct body names a different operation"
        AstApp _ _ -> Left "stm catchSTM# direct body is not a primop application"
        AstLit _ -> Left "stm catchSTM# direct body is not a primop application"
        AstCon _ _ _ -> Left "stm catchSTM# direct body is not a primop application"
        AstCase _ _ _ _ -> Left "stm catchSTM# direct body is not a primop application"
        AstLet _ _ _ -> Left "stm catchSTM# direct application is not a direct saturated application"
        AstLetNoEscape _ _ _ -> Left "stm catchSTM# direct application is not a direct saturated application"
        AstTick _ _ -> Left "stm catchSTM# direct body is not a primop application"

checkDirectArgs :: LM.Identity -> [LM.Identity] -> [AstArg] -> [AstRep] -> Either String CatchStmDirectShape
checkDirectArgs wanted owned args reps = case args of
  [childArg, handlerArg, voidArg] -> do
    unless (reps == [AstRep "lifted"])
      (Left "stm catchSTM# direct result is not lifted")
    child <- case childArg of
      AstVar ident
        | isOwnedTop owned ident -> Right ident
        | otherwise -> Left "stm catchSTM# direct operand is not an owned global"
      AstLitArg _ -> Left "stm catchSTM# direct operand is not an owned global"
    handler <- case handlerArg of
      AstVar ident
        | isOwnedTop owned ident -> Right ident
        | otherwise -> Left "stm catchSTM# direct operand is not an owned global"
      AstLitArg _ -> Left "stm catchSTM# direct operand is not an owned global"
    case voidArg of
      AstVar ident ->
        unless (ident == directVoidToken)
          (Left "stm catchSTM# direct void token is not the erased void#")
      AstLitArg _ -> Left "stm catchSTM# direct void token is not the erased void#"
    Right (CatchStmDirectShape wanted child handler)
  _ -> Left "stm catchSTM# direct application does not take exactly three operands"

-- | The wanted identity names a top-level value of this document.
inSourceModule :: AstDoc -> LM.Identity -> Bool
inSourceModule doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && LM.identModule wanted == astModule doc
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | Locate one non-recursive top-level binding by full identity.
lookupTopEntry :: String -> AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
lookupTopEntry family doc wanted = case matches of
  [] -> Left (family ++ " entry is missing from the source document")
  [(False, binder, rhs)] -> Right (binder, rhs)
  [(True, _, _)] -> Left (family ++ " source entry belongs to a recursive binding group")
  _ -> Left (family ++ " entry is not unique in the source document")
  where
    matches :: [(Bool, AstBinder, AstRhs)]
    matches =
      [ row
      | AstBindGroup rec binds <- astItems doc
      , row@(_, binder, _) <- map (toRow rec) binds
      , bindingIdentity (binderIdent binder) == Just wanted
      ]
    toRow :: Bool -> AstBind -> (Bool, AstBinder, AstRhs)
    toRow rec (AstBind binder rhs) = (rec, binder, rhs)

-- | An erased local void formal: a local @v@-namespace binder with no
-- representations.
isVoidBinder :: AstBinder -> Bool
isVoidBinder (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | The erased global @void#@ token.
directVoidToken :: AstIdent
directVoidToken =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | Full identities of every top-level binding in the document.
ownedTopKeys :: AstDoc -> [LM.Identity]
ownedTopKeys doc =
  [ key
  | AstBindGroup _ binds <- astItems doc
  , AstBind binder _ <- binds
  , Just key <- [bindingIdentity (binderIdent binder)]
  ]

-- | True when the identity names an owned top-level binding.
isOwnedTop :: [LM.Identity] -> AstIdent -> Bool
isOwnedTop owned ident = case bindingIdentity ident of
  Just key -> key `elem` owned
  Nothing -> False

-- | The operand reference pair the producer must cover: the child and
-- handler @catchSTM#@ operand identities in spine order. 'Nothing'
-- when either operand is not a top-level value.
catchStmDirectOperandRefs :: CatchStmDirectShape -> Maybe [LM.Identity]
catchStmDirectOperandRefs shape = case
  (bindingIdentity (cddChild shape), bindingIdentity (cddHandler shape)) of
    (Just child, Just handler) -> Just [child, handler]
    _ -> Nothing

-- | Lower one direct @catchSTM#@ application through the exact frame
-- role: the receiver @Fiber@, both operands as @Pap@ values (owned
-- @infos@ window plus @Pap.ofFunction@ each), the exact
-- @CatchStmFrame.push@ install (atomic @(1,4)@ reserve inside) through
-- the boolean failure branch
-- (untouched @reserveFailed@ return), then the
-- @Stm.enterNullaryAction@ entry of the SAME child action plus the
-- status return. ADR0018 counts the erased @VOID@ formal: declared
-- arity 1 (@["void"]@), physical lanes 0W0R. No raw pushes, no pops,
-- no bank reads, no name-based bypass.
lowerCatchStmDirectMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchStmDirectMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm catchSTM# direct application alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm catchSTM# direct request module differs from its source document")
  checkHashes "stm catchSTM# direct" req
  checkPlacementCounts "stm catchSTM# direct" req alt
  shape <- catchStmDirectDiagnosis doc (rbaIdent alt)
  operandRefs <- case catchStmDirectOperandRefs shape of
    Just refs -> Right refs
    Nothing -> Left "stm catchSTM# direct operand identity is not a top-level value"
  label <- checkLabelIndex "stm catchSTM# direct" alt
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == operandRefs
      && null (rbaCaptures alt))
    (Left "stm catchSTM# direct body alternative disagrees with the source contract")
  entryRow <- case [row | row <- mrBindings req, mbId row == cddEntry shape] of
    [row] -> Right row
    [] -> Left "stm catchSTM# direct request has no binding placement row"
    _ -> Left "stm catchSTM# direct request has duplicate binding placement rows"
  checkDirectEntry shape alt operandRefs entryRow
  childLabel <- operandLabel "stm catchSTM# direct child" req (operandRefs !! 0)
  handlerLabel <- operandLabel "stm catchSTM# direct handler" req (operandRefs !! 1)
  let owner = ownerOf doc
      okLabel = "b" ++ show label ++ "ok"
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      (pushOwner, pushName, pushDesc) = catchStmPushTriple
      (enterOwner, enterName, enterDesc) = enterNullaryTriple
      code = [FLabel ("b" ++ show label)]
        ++ [FLoadRef 1]
        ++ papOf owner childLabel
        ++ papOf owner handlerLabel
        ++ [ FInvokeStatic pushOwner pushName pushDesc
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1
           ]
        ++ papOf owner childLabel
        ++ [ FInvokeStatic enterOwner enterName enterDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (cddEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkDirectEntry _shape alt_ operandRefs_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == operandRefs_ && mbBody row == Nothing)
        (Left "stm catchSTM# direct binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm catchSTM# direct body metadata disagrees with its void-formal source closure")
        Nothing -> Left "stm catchSTM# direct binding placement lacks body metadata"

-- ------------------------------------------------- catchSTM# sat lane

-- | The operand reference the sat entry keeps as request
-- reachability: the owned-global handler only. The sat child is a
-- source local whose value rides the capture @Pap@ environment, never
-- the refs. 'Nothing' when the handler is a sat (sat-handler capture
-- is owed) rather than an owned global.
catchStmSatOperandRefs :: CatchStmAppShape -> Maybe [LM.Identity]
catchStmSatOperandRefs shape = case bindingIdentity (csaHandler shape) of
  Just key -> Just [key]
  Nothing -> Nothing

-- | The source closure formals of one top-level entry.
entryClosureFormals :: String -> AstDoc -> LM.Identity -> Either String [AstBinder]
entryClosureFormals family doc wanted = do
  (_, rhs) <- lookupTopEntry family doc wanted
  case rhs of
    AstClosure _ _ _ args _ _ _ -> Right args
    AstConRhs _ _ _ _ -> Left (family ++ " entry is not a closure")

-- | The single erased void formal of the proven sat binding, read
-- from the source let (never guessed from the shape alone).
satVoidFormal :: AstDoc -> LM.Identity -> AstIdent -> Either String AstBinder
satVoidFormal doc entryIdent satIdent = do
  (_, rhs) <- lookupTopEntry "stm catchSTM# sat" doc entryIdent
  case rhs of
    AstConRhs _ _ _ _ -> Left "stm catchSTM# sat entry is not a closure"
    AstClosure _ _ _ _ body _ _ -> case body of
      AstLet False [AstBind binder satRhs] _
        | binderIdent binder == satIdent -> case satRhs of
            AstClosure _ _ _ satArgs _ _ _ -> case satArgs of
              [formal] | null (binderReps formal) -> Right formal
              _ -> Left "stm catchSTM# sat does not take exactly one erased void formal"
            AstConRhs _ _ _ _ -> Left "stm catchSTM# sat is not a closure"
      _ -> Left "stm catchSTM# sat binding disagrees with the proven shape"

-- | First index of an element in a list, 'Nothing' when absent.
listIndex :: Eq a => a -> [a] -> Maybe Int
listIndex target xs = go 0 xs
  where
    go _ [] = Nothing
    go n (y : ys)
      | target == y = Just n
      | otherwise = go (n + 1) ys

-- | Spell one source formal representation for the alt contract: the
-- erased void formal spells @"void"@, every other representation
-- spells itself.
formalSpell :: AstBinder -> String
formalSpell binder = case binderReps binder of
  [] -> "void"
  [AstRep spelling] -> spelling
  _ -> "unknown"

-- | Lower one @catchSTM#@ sat-family application through the exact
-- frame role: bind each free formal once from the bank into its
-- capture env slot, materialize the sat child through the EXISTING
-- capture interface ('satCapturePlan', 'satPrivateInfo',
-- 'satCaptureOps'), materialize the owned handler through the owned
-- @infos@ window plus @Pap.ofFunction@, install the exact
-- @CatchStmFrame.push@ (atomic @(1,4)@ reserve inside) through the
-- boolean failure branch (untouched @reserveFailed@ return), then the
-- @Stm.enterNullaryAction@ entry of the SAME sat child plus the
-- status return. Exactly one sat and one owned-global handler:
-- multi-sat families and sat-handlers refuse with precise messages.
-- The private FUNCTION row lives at @entryLabel+1@ (sibling-placed,
-- per the seam proposal); the sat action method under it stays
-- sibling-owned. No raw pushes, no pops, no name-based bypass: both
-- frame operands are source-bound @Pap@ values.
lowerCatchStmSatMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchStmSatMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm catchSTM# sat application alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm catchSTM# sat request module differs from its source document")
  checkHashes "stm catchSTM# sat" req
  checkPlacementCounts "stm catchSTM# sat" req alt
  shape <- catchStmAppDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex "stm catchSTM# sat" alt
  satIdent <- case csaSats shape of
    [one] -> Right one
    _ -> Left "stm catchSTM# sat family does not bind exactly one sat action"
  unless (csaChild shape == satIdent)
    (Left "stm catchSTM# child is not the single sat action")
  handlerKey <- case catchStmSatOperandRefs shape of
    Just [key] -> Right key
    _ -> Left "stm catchSTM# handler is not an owned global (sat-handler capture is owed)"
  formals <- entryClosureFormals "stm catchSTM# sat" doc (rbaIdent alt)
  let spells = map formalSpell formals
  unless (rbaKind alt == Function && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == [handlerKey]
      && null (rbaCaptures alt))
    (Left "stm catchSTM# sat body alternative disagrees with the source contract")
  satFormal <- satVoidFormal doc (rbaIdent alt) satIdent
  capture <- case satCapturePlan formals (SchedSat satIdent (csaCaptures shape) satFormal) of
    Right cap -> Right cap
    Left why -> Left ("stm catchSTM# sat capture disagrees with source: " ++ why)
  -- The sibling action method owns the private FUNCTION row at
  -- @L+1@ (derived from 'satPrivateInfo' exactly as the scheduling
  -- @schedPrivateRows@ do); the entry only reads that module-table
  -- slot through its @loadInfo@ prefixes and must not double-file the
  -- row in its own infos, or the module uniqueness gate trips once
  -- the sibling method lands. The arity is still proven here so a
  -- degenerate capture plan refuses at the entry.
  case satPrivateInfo capture of
    (_, actionArity, _, _) ->
      unless (actionArity == 1)
        (Left "stm catchSTM# sat action arity disagrees with source")
  handlerLabel <- operandLabel "stm catchSTM# sat handler" req handlerKey
  unless (toInteger label + 1 <= 2147483647)
    (Left "stm catchSTM# sat private placement exceeds Info-index bounds")
  let actionLabel = label + 1
  unless (handlerLabel /= actionLabel)
    (Left "stm catchSTM# sat handler label collides with the sat private placement")
  entryRow <- case [row | row <- mrBindings req, mbId row == csaEntry shape] of
    [row] -> Right row
    [] -> Left "stm catchSTM# sat request has no binding placement row"
    _ -> Left "stm catchSTM# sat request has duplicate binding placement rows"
  checkSatEntry shape spells handlerKey alt entryRow
  let owner = ownerOf doc
      okLabel = "b" ++ show label ++ "ok"
      freeW = satFreeW capture
      freeR = satFreeR capture
      slotEnv = zip (freeW ++ freeR) [2 ..]
      nFree = length freeW + length freeR
      wordsSlot = 2 + nFree
      refsSlot = 3 + nFree
      tagsSlot = 4 + nFree
      actionSlot = 5 + nFree
      maxLocals = 6 + nFree
  unless (maxLocals <= 64)
    (Left "stm catchSTM# sat capture exceeds the bounded slot count")
  let formalBankW = [binderIdent b | b <- formals, binderReps b == [AstRep "int"]]
      formalBankR = [binderIdent b | b <- formals, not (null (binderReps b)), binderReps b /= [AstRep "int"]]
  wordBinds <- mapM (bindWordOp formalBankW slotEnv) freeW
  refBinds <- mapM (bindRefOp formalBankR slotEnv) freeR
  let loadInfo idx =
        [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
        , FLdcInt idx, FArrayLoad
        ]
      site = SatCaptureSite
        (loadInfo actionLabel
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
             ])
        (loadInfo actionLabel)
        wordsSlot refsSlot tagsSlot actionSlot maxLocals
  captureOps <- case satCaptureOps capture slotEnv site of
    Right ops -> Right ops
    Left why -> Left ("stm catchSTM# sat capture disagrees with source: " ++ why)
  let (pushOwner, pushName, pushDesc) = catchStmPushTriple
      (enterOwner, enterName, enterDesc) = enterNullaryTriple
      code = [FLabel ("b" ++ show label)]
        ++ concat wordBinds ++ concat refBinds ++ captureOps
        ++ [FLoadRef 1, FLoadRef actionSlot]
        ++ papOf owner handlerLabel
        ++ [ FInvokeStatic pushOwner pushName pushDesc
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1
           , FLoadRef actionSlot
           ]
        ++ [ FInvokeStatic enterOwner enterName enterDesc
           , FIReturn
           ]
      wordIns = length [() | b <- formals, binderReps b == [AstRep "int"]]
      refIns = length [() | b <- formals, not (null (binderReps b)), binderReps b /= [AstRep "int"]]
      entryInfo = MethodInfo label Function ("b" ++ show label) (length formals) wordIns refIns 0 0 False
  Right (FinishedMethod
    (csaEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) maxLocals [entryInfo] code)
  where
    checkSatEntry _shape spells_ handlerKey_ alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length spells_)) && mbArgReps row == Just spells_
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [handlerKey_] && mbBody row == Nothing)
        (Left "stm catchSTM# sat binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == spells_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm catchSTM# sat body metadata disagrees with its source closure")
        Nothing -> Left "stm catchSTM# sat binding placement lacks body metadata"

-- | Bind one word-lane free formal from the @w@ bank into its capture
-- env slot.
bindWordOp :: [AstIdent] -> [(AstIdent, Int)] -> AstIdent -> Either String [FinishedOp]
bindWordOp bank slotEnv ident = do
  slot <- case lookup ident slotEnv of
    Just s -> Right s
    Nothing -> Left "stm catchSTM# sat free variable has no capture slot"
  idx <- case listIndex ident bank of
    Just i -> Right i
    Nothing -> Left "stm catchSTM# sat word free has no source bank lane"
  Right [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt idx, FArrayLoadLong, FStoreWord slot]

-- | Bind one reference-lane free formal from the @r@ bank into its
-- capture env slot.
bindRefOp :: [AstIdent] -> [(AstIdent, Int)] -> AstIdent -> Either String [FinishedOp]
bindRefOp bank slotEnv ident = do
  slot <- case lookup ident slotEnv of
    Just s -> Right s
    Nothing -> Left "stm catchSTM# sat free variable has no capture slot"
  idx <- case listIndex ident bank of
    Just i -> Right i
    Nothing -> Left "stm catchSTM# sat ref free has no source bank lane"
  Right [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt idx, FArrayLoad, FStoreRef slot]

-- ------------------------------------------- fail-closed owed families

-- | The sat private FUNCTION row at request @entryLabel+1@: the sibling
-- action method's method info, derived from the same capture plan as
-- the entry lowering. The name, formal arity and env lanes come from
-- 'satPrivateInfo' exactly as the scheduling @schedPrivateRows@ do;
-- the label is the request entry label plus one (the assembler places
-- the sibling slot contiguously and the collection join proves the
-- method names against these placed infos). Empty unless the identity
-- proves a sat-family @catchSTM#@ application. The sibling action
-- method owns this row; the entry must not double-file it (its own
-- infos carry only the entry row, or the module uniqueness gate
-- trips). The sibling action method itself stays owed: it binds the
-- captured TVar from the incoming reference bank, replays the
-- write-then-value worker spine (inline write plus @I#@\/@MkSolo#@
-- construction for the lifted result) and returns the dispatcher
-- status.
stmSatPrivateMethodInfos :: AstDoc -> LM.Identity -> Integer -> Either String [MethodInfo]
stmSatPrivateMethodInfos doc wanted entryLabel = case catchStmAppShape doc wanted of
  False -> Right []
  True -> do
    shape <- catchStmAppDiagnosis doc wanted
    satIdent <- case csaSats shape of
      [one] -> Right one
      _ -> Left "stm catchSTM# sat private row needs exactly one sat action"
    unless (csaChild shape == satIdent)
      (Left "stm catchSTM# sat private row child is not the single sat action")
    formals <- entryClosureFormals "stm catchSTM# sat private row" doc wanted
    satFormal <- satVoidFormal doc wanted satIdent
    capture <- case satCapturePlan formals (SchedSat satIdent (csaCaptures shape) satFormal) of
      Right cap -> Right cap
      Left why -> Left ("stm catchSTM# sat private capture disagrees with source: " ++ why)
    let (actionName, actionArity, actionW, actionR) = satPrivateInfo capture
    unless (actionArity == 1)
      (Left "stm catchSTM# sat private action arity disagrees with source")
    unless (entryLabel + 1 <= 2147483647)
      (Left "stm catchSTM# sat private placement exceeds Info-index bounds")
    Right [MethodInfo (fromInteger (entryLabel + 1)) Function actionName 1 actionW actionR 0 0 False]

-- | Owed-work message for a proven @catchSTM#@ sat-family shape: the
-- child is a local sat whose capturing @Pap@ materialization is the
-- sibling sat-capture outcome. No admitted bridge sets a @Pap@
-- environment today (@admittedStatics@ carries only the empty
-- @Pap.ofFunction@ and @Pap.descriptor@ factories), so lowering stops
-- here instead of emitting an operand-less push.
owedCatchStmSatMessage :: CatchStmAppShape -> String
owedCatchStmSatMessage shape =
  "stm catchSTM# protected application at " ++ LM.identName (csaEntry shape)
  ++ " is classified but not lowered: sat-child capture materialization"
  ++ " is the sibling sat-capture outcome (no admitted Pap-environment bridge);"
  ++ " entry plus continuations stay owed, never silently admitted"

-- | Owed-work message for a proven @atomically#@ skeleton: the result
-- continuation (unboxed @newTVar#@ case binders, @readTVarIO#@
-- observe cases, @*#@\/@+#@ integer arithmetic) needs the S4 resume
-- protocol that keeps a frame across the effect. @AtomicallyFrame@
-- re-entry (@reenter@, @parkKeepingFrame@) is RTS-side; the generated
-- resume methods do not exist yet.
owedAtomicallyMessage :: AtomicallyAppShape -> String
owedAtomicallyMessage shape =
  "stm atomically# application at " ++ LM.identName (aaaEntry shape)
  ++ " is classified but not lowered: transact-then-observe skeleton"
  ++ " (outer newTVar case " ++ yesNo (aaaHasNewTVarOuter shape)
  ++ ", readTVarIO observe " ++ yesNo (aaaHasReadTVarIO shape)
  ++ ", int arithmetic " ++ yesNo (aaaHasIntArith shape)
  ++ ") needs the S4 resume protocol; entry plus continuations stay owed"

-- | Owed-work message for a proven @newTVar#@ case skeleton: facts
-- only. Mid-entry effect sequencing (the unlifted @TVar@ binder
-- flowing into the @atomically#@ scrutinee) rides the same owed
-- resume protocol as the enclosing skeleton.
owedNewTVarMessage :: NewTVarAppShape -> String
owedNewTVarMessage shape =
  "stm newTVar# case skeleton at " ++ LM.identName (nvaEntry shape)
  ++ " is classified but not lowered: mid-entry effect sequencing"
  ++ " needs the S4 resume protocol; facts only, never a dispatch"

-- | Owed-work message for a proven @readTVarIO#@ case skeleton:
-- facts only, same owed resume protocol as the enclosing skeleton.
owedReadTVarIOMessage :: ReadTVarIOAppShape -> String
owedReadTVarIOMessage shape =
  "stm readTVarIO# case skeleton at " ++ LM.identName (rvaEntry shape)
  ++ " is classified but not lowered: mid-entry effect sequencing"
  ++ " needs the S4 resume protocol; facts only, never a dispatch"

yesNo :: Bool -> String
yesNo True = "yes"
yesNo False = "no"

-- | Dispatch target for the @catchSTM#@ protected family. Every
-- provable shape used to carry a sat-local child (the direct
-- owned-global shape was refused upstream by the missing-sat message,
-- so no proof reached lowering for it); the sat-child bridge was
-- owed, and this function never minted a method until it existed. Both
-- lanes are implemented now: the ModuleStmApp sat proof selects the
-- capture lane, a direct saturated application with no sat let selects
-- the direct lane, and anything else reports the sat proof's first
-- deviation, so upstream refusals stay stable. The owed sat-bridge
-- message below survives for API stability and still describes the
-- sibling-owned part of the work (private row plus action method).
lowerCatchStmAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchStmAppMethod doc req alt =
  case catchStmAppDiagnosis doc (rbaIdent alt) of
    Right _ -> lowerCatchStmSatMethod doc req alt
    Left satWhy ->
      case catchStmDirectDiagnosis doc (rbaIdent alt) of
        Right _ -> lowerCatchStmDirectMethod doc req alt
        Left _ -> Left satWhy

-- | Fail-closed dispatch target for the @atomically#@ skeleton
-- family: requires the front-end proof, then reports the owed resume
-- protocol. The push triple (@AtomicallyFrame.push@) and the enter
-- triple (@Stm.enterNullaryAction@) are verified and proposed, but the
-- result continuation has no resume method to return into, so no
-- entry method is minted.
lowerAtomicallyAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerAtomicallyAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm atomically# application alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm atomically# request module differs from its source document")
  shape <- atomicallyAppDiagnosis doc (rbaIdent alt)
  Left (owedAtomicallyMessage shape)

-- | Fail-closed dispatch target for the @newTVar#@ skeleton family:
-- requires the front-end proof, then reports the owed work.
lowerNewTVarAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerNewTVarAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm newTVar# skeleton alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm newTVar# request module differs from its source document")
  shape <- newTVarAppDiagnosis doc (rbaIdent alt)
  Left (owedNewTVarMessage shape)

-- | Fail-closed dispatch target for the @readTVarIO#@ skeleton
-- family: requires the front-end proof, then reports the owed work.
lowerReadTVarIOAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerReadTVarIOAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm readTVarIO# skeleton alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm readTVarIO# request module differs from its source document")
  shape <- readTVarIOAppDiagnosis doc (rbaIdent alt)
  Left (owedReadTVarIOMessage shape)

-- ------------------------------------------------------------------- join

-- | Assembly re-derivation: re-lower the bound entry through every
-- implemented application lowering (@catchRetry#@ direct, @catchSTM#@
-- direct, @catchSTM#@ sat) and demand exact method equality, so a
-- caller-supplied method can never slip in uncompared. The three
-- lanes are mutually exclusive by body shape (direct lanes demand a
-- saturated primop application of their own primop; the sat lane
-- demands the enclosing sat let), so at most one succeeds. Owed
-- families refuse here.
checkStmAppJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkStmAppJoin doc req alt supplied = do
  fresh <- case ( lowerCatchRetryAppMethod doc req alt
                , lowerCatchStmDirectMethod doc req alt
                , lowerCatchStmSatMethod doc req alt
                ) of
    (Right method, _, _) -> Right method
    (_, Right method, _) -> Right method
    (_, _, Right method) -> Right method
    (Left _, Left _, Left _) ->
      Left "stm-app supplied alternative matches no implemented application lowering"
  unless (fresh == supplied)
    (Left "stm-app supplied method disagrees with the re-derived method")
