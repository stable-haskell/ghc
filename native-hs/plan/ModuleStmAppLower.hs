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
-- IMPLEMENTED lanes through the existing producer seam and fails
-- closed everywhere else. It never edits shared files, never invents
-- RTS APIs, and never weakens an existing refusal.
--
-- Implemented (each emits one entry 'FinishedMethod'): the direct
-- @catchRetry#@ application (capture witness @bypassProtected@: one
-- erased @VOID@ formal, direct saturated application to two owned
-- globals), the direct @catchSTM#@ application (two owned globals plus
-- the erased @void#@ token, e.g. the production @bypassLeft@ spine
-- read directly), the @catchSTM#@ sat family with exactly one sat
-- and an owned-global handler (e.g. @successProtected@), the
-- @atomically#@ entry with an owned-global action (capture witness
-- @$wentryRetryBypass@: one erased @VOID@ formal, one @atomically#@
-- case scrutinee over the owned @bypassProtected@ action), the
-- @newTVar#@ building block (capture witness @$wentrySuccess@: one
-- erased @VOID@ formal, outer @newTVar#@ case over an owned con-static
-- initial), and the @readTVarIO#@ building block (transact-worker
-- shape: one unlifted @tv@ plus one erased @VOID@ formal, case on
-- @readTVarIO#@ over the entry @tv@ formal itself). One entry method
-- per application: materialize the operands as @Pap@ values (owned
-- globals through the owned @infos@ window plus
-- @Pap.ofFunction@; the sat child through the EXISTING sat-capture
-- interface: 'satCapturePlan', 'satPrivateInfo' and 'satCaptureOps',
-- never an invented runtime), install the frame push (atomic reserve
-- inside, boolean status), return @reserveFailed@ on @False@, else
-- enter the left\/child action through @Stm.enterNullaryAction@ and
-- return its status. The sat action method itself stays sibling-owned
-- (existing REF tail lowering over the sat body under the private
-- FUNCTION row at @entryLabel+1@); this module emits the entry only.
-- The @newTVar#@\/@readTVarIO#@ blocks perform their single effect
-- through @Stm.newTVar@\/@Stm.readTVarIO@ and bank the result (see the
-- result-bank contract below); their case continuations stay
-- sibling-owned, exactly like the push-lane continuations.
--
-- ADR0018 formal counting: the declared formal arity counts every
-- post-unarise formal including the erased @VOID@ token, while the
-- physical lanes bank only live values. The push lanes declare arity
-- 1 (@["void"]@) with physical 0W0R (the erased formal banks
-- nothing); the @readTVarIO#@ block declares arity 2
-- (@["unlifted","void"]@) with physical 0W1R (only the @TVar@ rides
-- @r[0]@, mirroring the sibling @ModuleStmSeq@ write tails). Push-lane
-- methods read no @r@ bank slots: operands ride the @infos@ table,
-- never the Fiber bank. Reserve-before-claim lives inside the RTS
-- push (verified @CatchRetryFrame.push@ reserves @(2,4)@,
-- @CatchStmFrame.push@ @(1,4)@ and @AtomicallyFrame.push@ @(1,3)@
-- atomically before any mutation); the failure branch returns the
-- @reserveFailed@ status untouched, mirroring the @catchPushOps@
-- convention. Continuations re-enter through canonical RTS dispatch
-- only: @CatchRetryFrame.run@ merges the left child into the outer
-- transaction on normal return; @unwind@ enters the right branch
-- (retaining left reads) on @STM_RETRY@ and restores @currentTxn@
-- while propagating anything else; @AtomicallyFrame.run@ commits (or
-- re-enters\/parks RTS-side via @reenter@\/@parkKeepingFrame@) without
-- any generated resume method. The generated code writes no
-- @Fiber.next@, loads no body @Info@, and guesses no CAF\/direct
-- @Info@.
--
-- Result-bank contract (building blocks): every generated @(Fiber)I@
-- method returns a dispatcher status, never a Haskell value. A word
-- result rides @Fiber.w[0]@ as signed64; a reference result rides
-- @Fiber.r[0]@. The @TVar@ minted by @Stm.newTVar@ is an unlifted
-- source rep but a runtime reference, so it rides @r[0]@
-- (@CatchStmFrame@ documents the same rule: the STM result in @r[0]@
-- passes through LIFTED or UNLIFTED untouched). Both blocks publish
-- through one bounded reference local (mirroring the
-- @checkMVarAllocWindows@ publish window: store, @Fiber.r[0]@
-- @aastore@) and return @Abi.RETURN@ (2) via @FLdcInt 2@ + @ireturn@.
-- The @readTVarIO#@ block stages its incoming @TVar@ from @r[0]@
-- through the exact @checkcast TVar@ feed the sibling write tails use
-- (Fiber @r@ array load, then the reviewed @Stm.readTVarIO@ feed the
-- seam proposal carries); the minted @TVar@ of the @newTVar#@ block
-- needs no cast. Neither block mints values through an RTS static.
--
-- Classified but OWED (fail-closed with precise messages): the
-- multi-sat and sat-handler @catchSTM#@ shapes (the entry carries
-- exactly one capture environment and one owned-global handler), the
-- sat-action @atomically#@ entries (the action is a let-bound sat
-- capturing the outer @newTVar#@ case binder, e.g. the production
-- @$wentrySuccess@ family: the captured value only exists after the
-- outer effect runs, so no entry-time @Pap@ exists; cross-effect
-- sequencing through the S4 resume protocol stays owed), the
-- @newTVar#@ entries over a non-con-static initial or without a
-- @static@-lifetime statics row (only con-statics carry the proven
-- module-@statics@ value window this slice reads; sibling statics
-- placement owns those rows), and the @readTVarIO#@ entries over a
-- @TVar@ that is not the entry @tv@ formal (a free or
-- case-bound @TVar@ only exists mid-entry; same owed resume
-- protocol). A single closed entry method never spans a case
-- scrutinee and its continuations: the generated case-alt resume
-- methods do not exist yet, so these lanes refuse with precise
-- messages rather than emitting a truncated entry. Multi-sat families
-- and sat-handlers likewise refuse: the entry carries exactly one
-- capture environment and one owned handler.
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
-- Waiting dependencies for the parent\/Root: writer admission of the
-- three newly USED triples from 'proposedStmAppAdmissions'
-- (@AtomicallyFrame.push@, @Stm.newTVar@, @Stm.readTVarIO@; the two
-- push triples plus @enterNullaryAction@ are already admitted) plus
-- the reviewed @Stm.readTVarIO@ feed in @checkTVarCastWindows@ (both
-- Haskell and Java mirrors; the window comment already anticipates
-- S4 entry lowerings extending it), sibling lowering of the operand
-- workers and the sibling sat-capture private FUNCTION row at
-- @entryLabel+1@ plus the sat action method under it (existing REF
-- tail lowering over the sat body), sibling placement of the
-- @newTVar#@ initial con-static @static@ rows, and the S4 resume
-- protocol for the owed remainder lanes. The @checkFrameDiscipline@
-- boolean-push role already pins the exact one- and two-object push
-- windows (receiver @Fiber@, source-bound @Pap@\/slot operands, one
-- frame-push static, @IfNe@ success edge, untouched @reserveFailed@
-- failure return, success edge re-entering the SAME first operand
-- through @Stm.enterNullaryAction@); no change is needed there for
-- these lanes.
{-
SEAM-PROPOSAL (plain text; the parent\/Root applies it to shared files;
this module applies nothing itself).

1. Produce dispatch (native-hs\/plan\/ModuleProduce.hs, guard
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

1d. Produce dispatch, @atomically#@ lane (same file, beside the
above; import ModuleStmApp (atomicallyAppFacts) and ModuleStmAppLower
(atomicallyAppOperandRefs)):

      else if atomicallyAppShape doc ident then assembleAtomicallyAppAlt ident entryGlobal blockGlobals

   Assembler: placement label L; refs @[actionKey]@ from
   atomicallyAppOperandRefs (refuses a sat/local action: only an
   owned-global action has an entry-time Pap); arity 1 @["void"]@,
   result @["int"]@ (the production @$wentry*@ workers return int);
   alt @RefBodyAlt ident L Function 1 L [actionKey] [] ["void"] ["int"]@;
   binding row mirrors it with @BodyInfo @("b"++show L++".info")@
   over @["void"]@. A sat-action entry refuses in lowering below with
   the owed message (cross-effect sequencing through the S4 resume
   protocol stays owed).

1e. Produce dispatch, @newTVar#@ lane (same file; import
ModuleStmApp (newTVarAppDiagnosis) -- refs are empty, the initial
rides the sibling-placed statics):

      else if newTVarAppShape doc ident then assembleNewTVarAlt ident entryGlobal blockGlobals

   Assembler: placement label L; arity 1 @["void"]@, result
   @["unlifted"]@ (the banked scrutinee result, not the entry closure
   @type_reps@, which covers the owed continuations too); alt
   @RefBodyAlt ident L Function 1 L [] [] ["void"] ["unlifted"]@;
   binding row mirrors it with @BodyInfo @("b"++show L++".info")@
   over @["void"]@. The sibling statics outcome places the initial
   con-static @static@ row; absence (or a non-con-static initial)
   refuses in lowering below.

1f. Produce dispatch, @readTVarIO#@ lane (same file; import
ModuleStmApp (readTVarIOAppDiagnosis) -- refs are empty, the TVar
rides @Fiber.r[0]@):

      else if readTVarIOAppShape doc ident then assembleReadTVarIOAlt ident entryGlobal blockGlobals

   Assembler: placement label L; arity 2 @["unlifted","void"]@ read
   from the source closure formals (the entry @tv@ formal plus the
   erased token), result @["lifted"]@; alt @RefBodyAlt ident L Function
   2 L [] [] ["unlifted","void"] ["lifted"]@; binding row mirrors it
   with @BodyInfo @("b"++show L++".info")@ over the same spells. A
   @TVar@ that is not the entry @tv@ formal refuses in lowering below
   (mid-entry sequencing stays owed).

   Skeleton layout (beside the stmRetryShape line in the block-layout
   guard): each new lane takes one EntryBlock, no resumes (entry-only
   methods; continuations are sibling-owned):

      else if atomicallyAppShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
      else if newTVarAppShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])
      else if readTVarIOAppShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])

   Dispatch order (beside assembleCatchRetryAppAlt): atomically before
   newTVar before readTVarIO, all before the summarizeStmAppDiagnosis
   catch-all, so no new lane falls into "outside the producer scope".
   An entry matching both atomically and newTVar (the production
   @$wentrySuccess@ family: outer @newTVar#@ case holding an
   @atomically#@ scrutinee) is placed once by the first matching arm;
   the join re-derives the same arm, so a cross-lane supplied method
   still refuses.

2. Envelope collection\/assembly gates
(native-hs\/plan\/ModuleEnvelope.hs; import ModuleStmApp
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
   The three building-block lanes join the same way beside those
   guards (import ModuleStmApp (atomicallyAppShape, newTVarAppShape,
   readTVarIOAppShape) and ModuleStmAppLower (lowerAtomicallyAppMethod,
   lowerNewTVarAppMethod, lowerReadTVarIOAppMethod)): an @atomically#@
   lane guarded by atomicallyAppShape through lowerAtomicallyAppMethod
   ("library STM atomically# contradicts its source shape"), a
   @newTVar#@ lane guarded by newTVarAppShape through
   lowerNewTVarAppMethod ("library STM newTVar# contradicts its source
   shape"), and a @readTVarIO#@ lane guarded by readTVarIOAppShape
   through lowerReadTVarIOAppMethod ("library STM readTVarIO#
   contradicts its source shape"). The @isRefBinding@ partitions (both
   entry and helper paths) and the dead-end gates admit the same three
   shapes beside the existing STM application shapes.

3. Caller (collection join; parent places exactly): beside the
method-equality gate that compares re-derived methods, add:

      case checkStmAppJoin doc req appAlt suppliedMethod of
        Right () -> Right ()
        Left why -> Left (InvalidDocument ("library STM application join contradicts its source shape: " ++ why))

   using ModuleStmAppLower.checkStmAppJoin. The join already
   re-derives every implemented lane (@catchRetry#@ direct, @catchSTM#@
   direct, @catchSTM#@ sat, @atomically#@, @newTVar#@, @readTVarIO#@)
   and refuses owed shapes; no further caller edit is needed for
   these lanes.

4. Validator (native-hs\/plan\/FinishedMethod.hs; Root review):
admit exactly the three newly USED triples from
ModuleStmAppLower.proposedStmAppAdmissions into admittedStatics
(beside the STM application slice; the two push triples plus
@enterNullaryAction@ are already admitted):

  , ("ghcjvm.rts.AtomicallyFrame", "push", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)Z")
  , ("ghcjvm.rts.Stm", "newTVar", "(Ljava/lang/Object;)Lghcjvm/rts/TVar;")
  , ("ghcjvm.rts.Stm", "readTVarIO", "(Lghcjvm/rts/TVar;)Ljava/lang/Object;")

and extend checkTVarCastWindows with the reviewed @Stm.readTVarIO@
feed (the window comment already anticipates S4 entry lowerings
extending it with their own reviewed shapes): beside the
@Stm.writeTVar@ feed, a @checkcast TVar@ fed by the Fiber @r@ array
load may feed @astore s@, @aload s@ (same bounded slot) and the
exact @Stm.readTVarIO (TVar)Object@ static. No checkFrameDiscipline
change is needed: the boolean-push role already pins the exact
one-object @AtomicallyFrame.push@ window (operand count from the
push triple), and the two building-block tails carry no frame
carrier at all. The Java mirror
(jvm\/compiler\/src\/ghcjvm\/compiler\/finished\/FinishedModuleReplay.java;
Root review) admits the same three triples in ADMITTED_STATICS
(beside the STM application slice) and the same @Stm.readTVarIO@
feed in its checkTVarCastWindows. No Makefile change is needed: the
existing native-stm-app-lower-check-build target already builds the
extended ModuleStmAppLowerCheck below. The sat entry additionally
binds its free formals once each from the bank ahead of the capture
window and carries two info rows (entry plus the private sat
FUNCTION row); both rows validate as stated and the sibling owns
the action method under the private row.

5. Makefile (beside native-stm-seq-check-build):

.PHONY: native-stm-app-lower-check-build
.NOTPARALLEL: native-stm-app-lower-check-build
native-stm-app-lower-check-build: ## Strict STM application lowering checks (exact -i closure plan, jstg, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmapplowercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stmapp-lower-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan -inative-hs/jstg -inative-hs/driver \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-app-lower-check \
	  -main-is Main \
	  native-hs/plan/ModuleStmAppLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-app-lower-check"
-}
module ModuleStmAppLower
  ( proposedStmAppAdmissions
  , CatchStmDirectShape (..)
  , catchStmDirectDiagnosis
  , catchStmDirectOperandRefs
  , atomicallyAppOperandRefs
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
import qualified Data.Map.Strict as Map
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
  , captureSlotEnv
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

-- | @Stm.newTVar@ (@Stm.java@: allocate a @TVar@ from the initial
-- value; emitted by the @newTVar#@ building-block tail, whose minted
-- @TVar@ then rides @Fiber.r[0]@ per the result-bank contract).
newTVarTriple :: (String, String, String)
newTVarTriple = ("ghcjvm.rts.Stm", "newTVar", "(Ljava/lang/Object;)Lghcjvm/rts/TVar;")

-- | @Stm.readTVarIO@ (@Stm.java@: acquire-read without a
-- transaction; emitted by the @readTVarIO#@ building-block tail over
-- the bank-staged @TVar@, whose lifted result then rides
-- @Fiber.r[0]@ per the result-bank contract).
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
  (leftRef, rightRef) <- case operandRefs of
    [first, second] -> Right (first, second)
    _ -> Left "stm catchRetry# operand refs are not the left/right pair"
  leftLabel <- operandLabel "stm catchRetry# left" req leftRef
  rightLabel <- operandLabel "stm catchRetry# right" req rightRef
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
  (childRef, handlerRef) <- case operandRefs of
    [first, second] -> Right (first, second)
    _ -> Left "stm catchSTM# direct operand refs are not the child/handler pair"
  childLabel <- operandLabel "stm catchSTM# direct child" req childRef
  handlerLabel <- operandLabel "stm catchSTM# direct handler" req handlerRef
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

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Binding emission runs in O(N log N). 'posIx' builds one strict
-- first-wins position index per sat bank/slot table (keyed on 'show'
-- spellings: 'AstIdent' is 'Eq'-only), so every per-free-variable
-- probe below is O(log N) instead of a linear 'lookup'/'listIndex'
-- scan. The first-wins order keeps 'lookup' semantics exactly on all
-- inputs, duplicates included. Emission order and refusal behavior
-- are unchanged.
posIx :: [AstIdent] -> Map.Map String Int
posIx xs = Map.fromList [(show ident, i) | (i, ident) <- zip [0..] (reverse xs)]
slotIx :: [(AstIdent, Int)] -> Map.Map String Int
slotIx env = Map.fromList [(show ident, s) | (ident, s) <- reverse env]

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
      -- Width-correct capture env shared with the nested-sat lane
      -- ('captureSlotEnv'): words stride by two, refs follow.
      (slotEnv, nFree) = captureSlotEnv freeW freeR
      wordsSlot = 2 + nFree
      refsSlot = 3 + nFree
      tagsSlot = 4 + nFree
      actionSlot = 5 + nFree
      maxLocals = 6 + nFree
  unless (maxLocals <= 64)
    (Left "stm catchSTM# sat capture exceeds the bounded slot count")
  let formalBankW = [binderIdent b | b <- formals, binderReps b == [AstRep "int"]]
      formalBankR = [binderIdent b | b <- formals, not (null (binderReps b)), binderReps b /= [AstRep "int"]]
  -- See Note [B3 Native Plan Stm Perf]: one index per bank/slot
  -- table serves every per-free-variable probe below.
  wordBinds <- mapM (bindWordOp (posIx formalBankW) (slotIx slotEnv)) freeW
  refBinds <- mapM (bindRefOp (posIx formalBankR) (slotIx slotEnv)) freeR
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
bindWordOp :: Map.Map String Int -> Map.Map String Int -> AstIdent -> Either String [FinishedOp]
bindWordOp bankIx slotTable ident = do
  slot <- case Map.lookup (show ident) slotTable of
    Just s -> Right s
    Nothing -> Left "stm catchSTM# sat free variable has no capture slot"
  idx <- case Map.lookup (show ident) bankIx of
    Just i -> Right i
    Nothing -> Left "stm catchSTM# sat word free has no source bank lane"
  Right [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt idx, FArrayLoadLong, FStoreWord slot]

-- | Bind one reference-lane free formal from the @r@ bank into its
-- capture env slot.
bindRefOp :: Map.Map String Int -> Map.Map String Int -> AstIdent -> Either String [FinishedOp]
bindRefOp bankIx slotTable ident = do
  slot <- case Map.lookup (show ident) slotTable of
    Just s -> Right s
    Nothing -> Left "stm catchSTM# sat free variable has no capture slot"
  idx <- case Map.lookup (show ident) bankIx of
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

-- | Owed-work message for a proven @atomically#@ skeleton whose
-- action has no entry-time @Pap@: a sat or local action (e.g. the
-- production @$wentrySuccess@ family, where the sat captures the
-- outer @newTVar#@ case binder). The captured value only exists after
-- the outer effect runs, so cross-effect sequencing through the S4
-- resume protocol stays owed; entry plus continuations stay owed.
owedAtomicallyMessage :: AtomicallyAppShape -> String
owedAtomicallyMessage shape =
  "stm atomically# application at " ++ LM.identName (aaaEntry shape)
  ++ " is classified but not lowered: transact-then-observe skeleton"
  ++ " (outer newTVar case " ++ yesNo (aaaHasNewTVarOuter shape)
  ++ ", readTVarIO observe " ++ yesNo (aaaHasReadTVarIO shape)
  ++ ", int arithmetic " ++ yesNo (aaaHasIntArith shape)
  ++ ") needs the S4 resume protocol; entry plus continuations stay owed"

-- | Retained deferral vocabulary for a proven @newTVar#@ case
-- skeleton: names the pre-lowering owed state (mid-entry effect
-- sequencing through the S4 resume protocol; facts only, never a
-- dispatch). Every currently provable con-static shape lowers
-- through 'lowerNewTVarAppMethod'; the remaining refusals
-- (non-con-static initial, statics placement gaps) carry precise
-- messages, so no current lowering path emits this text.
owedNewTVarMessage :: NewTVarAppShape -> String
owedNewTVarMessage shape =
  "stm newTVar# case skeleton at " ++ LM.identName (nvaEntry shape)
  ++ " is classified but not lowered: mid-entry effect sequencing"
  ++ " needs the S4 resume protocol; facts only, never a dispatch"

-- | Owed-work message for a proven @readTVarIO#@ case skeleton over
-- a @TVar@ that is not the entry @tv@ formal: facts only. A free or
-- case-bound @TVar@ only exists mid-entry, so the observe rides the
-- same owed resume protocol as the enclosing skeleton.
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

-- | The operand reference the @atomically#@ entry keeps as request
-- reachability: the owned-global protected action in spine order.
-- 'Nothing' when the action is not a top-level value (a sat action
-- or a local): sat-action capture across the outer @newTVar#@ case is
-- the owed cross-effect sequencing, never a guessed operand.
atomicallyAppOperandRefs :: AtomicallyAppShape -> Maybe [LM.Identity]
atomicallyAppOperandRefs shape = case bindingIdentity (aaaAction shape) of
  Just key -> Just [key]
  Nothing -> Nothing

-- | A top-level binding whose right-hand side is a static constructor
-- allocation (the @lvl@ family: @AstConRhs@ with @kind "con"@).
-- Only con-statics carry the proven module-@statics@ value window the
-- @newTVar#@ tail reads; anything else refuses below.
isConStatic :: AstDoc -> AstIdent -> Bool
isConStatic doc ident = any match (astItems doc)
  where
    match (AstBindGroup False [AstBind b (AstConRhs _ _ _ _)]) = binderIdent b == ident
    match _ = False

-- | Con-static slot: the exact index of the value identity in the
-- request statics, whose row must carry the @static@ lifetime. The
-- sibling statics outcome mints these rows; absence fails closed
-- here, never silently.
conStaticSlot :: String -> ModuleRequest -> LM.Identity -> Either String Int
conStaticSlot family req key =
  case [(n, LM.staticEntryKind row) | (n, row) <- zip [0..] (mrStatics req), LM.staticEntryId row == key] of
    [(slot, "static")] -> Right slot
    [] -> Left (family ++ " value has no con-static slot in the request statics")
    [(_, kind)] -> Left (family ++ " con-static row carries the wrong lifetime: " ++ kind)
    _ -> Left (family ++ " value has duplicate con-static rows in the request statics")

-- | A local @v@-namespace binder (no unit or module): the only shape
-- that may name the entry @tv@ formal of the @readTVarIO#@ block.
isLocalBinder :: AstBinder -> Bool
isLocalBinder (AstBinder ident _ _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | Lower one @atomically#@ skeleton entry with an owned-global
-- action through the exact frame role: the receiver @Fiber@, the
-- action as a @Pap@ (owned @infos@ window plus @Pap.ofFunction@),
-- the exact @AtomicallyFrame.push@ install (atomic @(1,3)@ reserve
-- inside, ONE object operand per the push triple) through the boolean
-- failure branch (untouched @reserveFailed@ return), then the
-- @Stm.enterNullaryAction@ entry of the SAME action plus the status
-- return. ADR0018 counts the erased @VOID@ formal: declared arity 1
-- (@["void"]@), physical lanes 0W0R. The declared result is @["int"]@,
-- matching the production @$wentry*@ workers. No raw pushes, no pops,
-- no bank reads, no name-based bypass. A sat or local action refuses
-- with the owed message: its @Pap@ only exists after the outer
-- @newTVar#@ effect runs.
lowerAtomicallyAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerAtomicallyAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm atomically# application alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm atomically# request module differs from its source document")
  checkHashes "stm atomically#" req
  checkPlacementCounts "stm atomically#" req alt
  shape <- atomicallyAppDiagnosis doc (rbaIdent alt)
  actionKey <- case atomicallyAppOperandRefs shape of
    Just [key] | key `elem` ownedTopKeys doc -> Right key
    _ -> Left (owedAtomicallyMessage shape)
  label <- checkLabelIndex "stm atomically#" alt
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["int"]
      && rbaRefs alt == [actionKey]
      && null (rbaCaptures alt))
    (Left "stm atomically# body alternative disagrees with the source contract")
  entryRow <- case [row | row <- mrBindings req, mbId row == aaaEntry shape] of
    [row] -> Right row
    [] -> Left "stm atomically# request has no binding placement row"
    _ -> Left "stm atomically# request has duplicate binding placement rows"
  checkAtomicallyEntry shape alt [actionKey] entryRow
  actionLabel <- operandLabel "stm atomically# action" req actionKey
  let owner = ownerOf doc
      okLabel = "b" ++ show label ++ "ok"
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      (pushOwner, pushName, pushDesc) = atomicallyPushTriple
      (enterOwner, enterName, enterDesc) = enterNullaryTriple
      code = [FLabel ("b" ++ show label)]
        ++ [FLoadRef 1]
        ++ papOf owner actionLabel
        ++ [ FInvokeStatic pushOwner pushName pushDesc
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1
           ]
        ++ papOf owner actionLabel
        ++ [ FInvokeStatic enterOwner enterName enterDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (aaaEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkAtomicallyEntry _shape alt_ operandRefs_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["int"]
          && mbRefs row == operandRefs_ && mbBody row == Nothing)
        (Left "stm atomically# binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm atomically# body metadata disagrees with its void-formal source closure")
        Nothing -> Left "stm atomically# binding placement lacks body metadata"

-- | Lower one @newTVar#@ building block: the initial value loads from
-- the sibling-placed module @statics@ window (con-static @static@
-- row, never a guessed address), the exact @Stm.newTVar@ mints the
-- @TVar@, and the tail publishes it to @Fiber.r[0]@ through one
-- bounded reference local and returns @Abi.RETURN@ (2) per the
-- result-bank contract. ADR0018 counts the erased @VOID@ formal: the
-- declared formal arity is 1 (@["void"]@) while the physical lanes
-- stay 0W0R; the declared result is @["unlifted"]@, the banked
-- scrutinee result. The tail writes no @Fiber.next@, loads no body
-- @Info@, pushes no frames and mints no @Pap@: only the already
-- admitted table, bank and static vocabulary. A non-con-static
-- initial or a missing statics row refuses with a precise message.
lowerNewTVarAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerNewTVarAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm newTVar# skeleton alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm newTVar# request module differs from its source document")
  checkHashes "stm newTVar#" req
  checkPlacementCounts "stm newTVar#" req alt
  shape <- newTVarAppDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex "stm newTVar#" alt
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["unlifted"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "stm newTVar# body alternative disagrees with the source contract")
  entryRow <- case [row | row <- mrBindings req, mbId row == nvaEntry shape] of
    [row] -> Right row
    [] -> Left "stm newTVar# request has no binding placement row"
    _ -> Left "stm newTVar# request has duplicate binding placement rows"
  checkNewTVarEntry alt entryRow
  initialKey <- case bindingIdentity (nvaInitial shape) of
    Just key -> Right key
    Nothing -> Left "stm newTVar# initial value is not a top-level value"
  unless (isConStatic doc (nvaInitial shape))
    (Left "stm newTVar# initial value is not a top-level con-static binding")
  valueSlot <- conStaticSlot "stm newTVar#" req initialKey
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      (newOwner, newName, newDesc) = newTVarTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt valueSlot
           , FArrayLoad
           , FInvokeStatic newOwner newName newDesc
           , FStoreRef 2
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FLoadRef 2
           , FArrayStore
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (nvaEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 3 [info] code)
  where
    checkNewTVarEntry alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["unlifted"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "stm newTVar# binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm newTVar# body metadata disagrees with its void-formal source closure")
        Nothing -> Left "stm newTVar# binding placement lacks body metadata"

-- | Lower one @readTVarIO#@ building block over the entry @tv@
-- formal: the incoming @TVar@ stages from @Fiber.r[0]@ through the
-- exact @checkcast TVar@ feed, the exact @Stm.readTVarIO@ observes
-- it, and the tail publishes the lifted result back to @Fiber.r[0]@
-- through one bounded reference local and returns @Abi.RETURN@ (2)
-- per the result-bank contract. ADR0018 counts every post-unarise
-- formal: the declared formal arity is 2 (@["unlifted","void"]@,
-- read from the source closure formals) while the incoming physical
-- lanes stay 0W1R (only the @TVar@ rides @r[0]@). The tail writes no
-- @Fiber.next@, loads no body @Info@, pushes no frames and mints no
-- @Pap@. A @TVar@ that is not the entry @tv@ formal refuses with the
-- owed message: its value only exists mid-entry.
lowerReadTVarIOAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerReadTVarIOAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm readTVarIO# skeleton alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm readTVarIO# request module differs from its source document")
  checkHashes "stm readTVarIO#" req
  checkPlacementCounts "stm readTVarIO#" req alt
  shape <- readTVarIOAppDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex "stm readTVarIO#" alt
  formals <- entryClosureFormals "stm readTVarIO#" doc (rbaIdent alt)
  tvFormal <- case formals of
    [first, second]
      | binderReps first == [AstRep "unlifted"] && isLocalBinder first
      , null (binderReps second) && isLocalBinder second -> Right first
    _ -> Left "stm readTVarIO# entry does not take one unlifted tv plus one erased void formal"
  unless (rvaTVar shape == binderIdent tvFormal)
    (Left (owedReadTVarIOMessage shape))
  let spells = map formalSpell formals
  unless (rbaKind alt == Function && rbaArity alt == length spells
      && rbaArgSpells alt == spells
      && rbaResultReps alt == ["lifted"]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "stm readTVarIO# body alternative disagrees with the source contract")
  entryRow <- case [row | row <- mrBindings req, mbId row == rvaEntry shape] of
    [row] -> Right row
    [] -> Left "stm readTVarIO# request has no binding placement row"
    _ -> Left "stm readTVarIO# request has duplicate binding placement rows"
  checkReadTVarIOEntry spells alt entryRow
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) (length spells) 0 1 0 0 False
      (readOwner, readName, readDesc) = readTVarIOTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FArrayLoad
           , FCheckCast "ghcjvm.rts.TVar"
           , FStoreRef 2
           , FLoadRef 2
           , FInvokeStatic readOwner readName readDesc
           , FStoreRef 2
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FLoadRef 2
           , FArrayStore
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (rvaEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 3 [info] code)
  where
    checkReadTVarIOEntry spells_ alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length spells_)) && mbArgReps row == Just spells_
          && mbResultReps row == Just ["lifted"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "stm readTVarIO# binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == spells_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "stm readTVarIO# body metadata disagrees with its tv-formal source closure")
        Nothing -> Left "stm readTVarIO# binding placement lacks body metadata"

-- ------------------------------------------------------------------- join

-- | Assembly re-derivation: re-lower the bound entry through every
-- implemented application lowering (@catchRetry#@ direct, @catchSTM#@
-- direct, @catchSTM#@ sat, @atomically#@, @newTVar#@, @readTVarIO#@)
-- and demand exact method equality, so a caller-supplied method can
-- never slip in uncompared. The lanes are mutually exclusive by body
-- shape (direct lanes demand a saturated primop application of their
-- own primop; the sat lane demands the enclosing sat let; the
-- building blocks demand their own case scrutinee), so at most one
-- succeeds on any production shape. Owed remainder lanes (sat-action
-- @atomically#@, non-con-static @newTVar#@, non-formal @readTVarIO#@,
-- multi-sat and sat-handler @catchSTM#@) refuse here.
checkStmAppJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkStmAppJoin doc req alt supplied = do
  fresh <- case ( lowerCatchRetryAppMethod doc req alt
                , lowerCatchStmDirectMethod doc req alt
                , lowerCatchStmSatMethod doc req alt
                , lowerAtomicallyAppMethod doc req alt
                , lowerNewTVarAppMethod doc req alt
                , lowerReadTVarIOAppMethod doc req alt
                ) of
    (Right method, _, _, _, _, _) -> Right method
    (_, Right method, _, _, _, _) -> Right method
    (_, _, Right method, _, _, _) -> Right method
    (_, _, _, Right method, _, _) -> Right method
    (_, _, _, _, Right method, _) -> Right method
    (_, _, _, _, _, Right method) -> Right method
    (Left _, Left _, Left _, Left _, Left _, Left _) ->
      Left "stm-app supplied alternative matches no implemented application lowering"
  unless (fresh == supplied)
    (Left "stm-app supplied method disagrees with the re-derived method")
