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
-- Implemented (emits 'FinishedMethod's): the direct @catchRetry#@
-- application (capture witness @bypassProtected@: one erased @VOID@
-- formal, direct saturated application to two owned globals). One
-- entry method per application: materialize both operands as @Pap@
-- values through the owned @infos@ window plus @Pap.ofFunction@,
-- install @CatchRetryFrame.push@ (atomic reserve inside, boolean status),
-- return @reserveFailed@ on @False@, else enter the left action
-- through @Stm.enterNullaryAction@ and return its status.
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
-- Classified but OWED (fail-closed entry points below): the @catchSTM#@
-- sat family (child is a local sat whose capturing @Pap@
-- materialization is the sibling sat-capture outcome; no admitted
-- bridge sets a @Pap@ environment), the @catchSTM#@ direct shape
-- (@bypassLeft@: the front end refuses it by the missing-sat message,
-- so no proof reaches lowering), the @atomically#@ skeletons (result
-- continuations need the S4 resume protocol: @newTVar#@ unboxed
-- case binders, @readTVarIO#@ observe cases and @*#@\/@+#@ integer
-- arithmetic across a kept frame), and the @newTVar#@\/@readTVarIO#@
-- building blocks (mid-entry effect sequencing, same resume gap).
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
-- @reserve@ refuses), sibling lowering of the operand workers
-- (@bypassLeft@, @bypassRight@ and every sat body: this module
-- references their @infos@ declarations by label and never mints
-- them), and the sibling sat-capture @Pap@-environment bridge for the
-- @catchSTM#@ sat family.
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

2. Envelope collection\/assembly gates
(native-hs\/plan-model\/ModuleEnvelope.hs; import
ModuleStmAppLower (catchRetryAppShape, lowerCatchRetryAppMethod)):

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

3. Caller (collection join; parent places exactly): beside the
method-equality gate that compares re-derived methods, add:

      case checkStmAppJoin doc req appAlt suppliedMethod of
        Right () -> Right ()
        Left why -> Left (InvalidDocument ("library STM application join contradicts its source shape: " ++ why))

   using ModuleStmAppLower.checkStmAppJoin.

4. Validator (native-hs\/plan-model\/FinishedMethod.hs; Root review):
admit exactly ModuleStmAppLower.proposedStmAppAdmissions into
admittedStatics, and extend checkFrameDiscipline with the
application-push role: a method whose only frame carrier is a
boolean-returning application-push static (CatchStmFrame.push,
CatchRetryFrame.push, AtomicallyFrame.push) followed by the
IfNe\/reserveFailed-return branch and Stm.enterNullaryAction, with
no raw push virtuals and no pops, validates as an entry role.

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
  , catchRetryAppOperandRefs
  , lowerCatchRetryAppMethod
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
  ( AstDoc
  , AstIdent (..)
  , Entity (BindingEntity)
  , astModule
  , astUnit
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmApp
  ( AtomicallyAppShape (..)
  , CatchRetryAppShape (..)
  , CatchStmAppShape (..)
  , NewTVarAppShape (..)
  , ReadTVarIOAppShape (..)
  , atomicallyAppDiagnosis
  , catchRetryAppDiagnosis
  , catchStmAppDiagnosis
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
    checkCatchRetryEntry shape_ alt_ operandRefs_ row = do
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

-- ------------------------------------------- fail-closed owed families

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

-- | Fail-closed dispatch target for the @catchSTM#@ protected
-- family: requires the front-end proof, then reports the owed work.
-- Every provable shape today carries a sat-local child (the direct
-- owned-global shape is refused upstream by the missing-sat message,
-- so no proof reaches lowering for it); the sat-child bridge is
-- owed, and this function never mints a method until it exists.
lowerCatchStmAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchStmAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left "stm catchSTM# application alternative is not a plain body alternative")
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "stm catchSTM# request module differs from its source document")
  shape <- catchStmAppDiagnosis doc (rbaIdent alt)
  Left (owedCatchStmSatMessage shape)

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

-- | Assembly re-derivation: re-lower the bound entry through the
-- implemented application lowering and demand exact method equality,
-- so a caller-supplied method can never slip in uncompared. Only the
-- @catchRetry#@ direct lane is implemented; every other family is
-- owed, so a supplied method for those shapes refuses here.
checkStmAppJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkStmAppJoin doc req alt supplied = do
  fresh <- case lowerCatchRetryAppMethod doc req alt of
    Right method -> Right method
    Left _ -> Left "stm-app supplied alternative matches no implemented application lowering"
  unless (fresh == supplied)
    (Left "stm-app supplied method disagrees with the re-derived method")
