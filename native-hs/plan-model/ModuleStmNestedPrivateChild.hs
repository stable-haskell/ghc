-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the nested-sat @catchSTM#@ child ACTION
-- method.
--
-- The sibling nested-sat entry lane ('ModuleStmSatNest') mints the
-- entry method (bind each free entry formal, materialize both sat
-- @Pap@ values, push the @CatchStmFrame@, enter the child action)
-- for every nested-sat @catchSTM#@ entry: it never inspects the sat
-- bodies. This module mints the SIBLING method under the shared entry
-- binding for the direct-application child family: the action at
-- @entryLabel+1@ that replays the SOURCE-PROVEN bounded closed
-- write-then-raise worker inline, then tail-applies the source-proven
-- raise CAF. No new RTS factory, no generic call API beyond the
-- admitted @Apply.applyVoid@ tail transfer. The raised exception
-- reaches the pushed @CatchStmFrame@ exactly as if the worker closure
-- had been entered: inlining a closed worker is control-equivalent to
-- calling it, and the worker needs no separate methods.
-- Explicit-stack discipline. Exact platform
-- @GHC9.14@\/@base4.22@\/@JSTG2.2draft@\/@RTS0.4draft@\/@Java25@\/
-- @macOSarm64@.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@, @-O1@
-- worker\/wrapper split) through the shared
-- 'ModuleStmNestedPrivate.nestedPrivateDiagnosis' proof:
--
-- @
-- writeProtected tv _ = let satH ... in
--                       let satC _ = discardBody tv void# in
--                       catchSTM# satC satH void#
-- discardBody tv void = case writeTVar# tv lvl4 void# of (##) -> lvl3
-- @
--
-- * the entry is a nested-sat @catchSTM#@ application (proven by the
--   shared private diagnosis: two sats, the child in action form, no
--   dead sat);
-- * the child sat is a lifted reentrant closure of exactly one erased
--   void formal, with lifted result, no dead-end marker, closing over
--   the entry tv;
-- * the child sat body is the DIRECT application of the owned
--   top-level write-then-raise worker ('ModuleStmSeq' proof) to
--   exactly the captured tv plus the void token (no case analysis —
--   a case-body child refuses with a precise message);
-- * the worker is a proven closed write-then-raise worker
--   ('ModuleStmSeq.stmWriteSeqDiagnosis': reentrant @[tv, void]@
--   formals, exact @writeTVar#@ scrutinee with the single binderless
--   @(##)@ alternative, direct nullary continuation into a proven
--   raise CAF).
--
-- Re-derivation contract: the child method name mints
-- @"b"++show childLabel@ with @childLabel = entry label + 1@ and the
-- method info from 'ModuleStmNestedPrivate.nestedChildInfo' on the
-- same capture plan the shared proof uses; @fmBinding@ is the entry
-- ident (shared with the entry method; the collection join expects
-- all private methods under one binding). Max locals 2 (slots: 0
-- module, 1 fiber; the effect is a straight-line stack window, no
-- word or box locals).
--
-- Method body, in exact order:
--
-- (a) TVar read from the incoming reference bank at the tv free-var
-- position: @[FLoadRef 1, FGetField Fiber r, FLdcInt tvRefIdx,
-- FArrayLoad, FCheckCast TVar]@. @tvRefIdx@ is the index of the
-- applied tv in the capture @freeR@ list; the tv must ride @freeR@ (a
-- word-lane TVar has no object to write) and the applied tv must be
-- the entry tv the worker proof writes.
-- (b) Written con-static window: @[FLoadRef 0, FGetField owner statics,
-- FLdcInt vslot, FArrayLoad]@ with @vslot@ from the request statics row
-- matching the worker's written con-static.
-- (c) @[FInvokeStatic Stm.writeTVar (Fiber,TVar,Object)V@ with the
-- fiber retained across the bank read.
-- (d) The canonical CAF tail of the source-proven raise CAF: the
-- Loader-registered static cell plus @Apply.applyVoid@ plus the status
-- return (the exact window 'ModuleStmSeq.lowerStmWriteTailMethod'
-- emits: the tail never loads a body @Info@ or sets @Fiber.next@
-- directly, and the reserve-before-claim headroom lives inside
-- @Apply.applyVoid@ itself).
--
-- Fail-closed lanes (never minted here): non-nested entries,
-- single-sat families, case-body child sats, tv targets outside the
-- reference capture lane, non-top-level workers, and every worker
-- outside the closed write-then-raise spine.
module ModuleStmNestedPrivateChild
  ( lowerNestedPrivateChildMethod
  , checkNestedPrivateChildJoin
  , proposedNestedPrivateChildAdmissions
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function)
  )
import Jstg.Ast
  ( AstDoc
  , astModule
  , astUnit
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleSchedSat
  ( SatCapture (satFreeR)
  )
import ModuleStmNestedPrivate
  ( NestedPrivateShape (..)
  , isPlainAlt
  , nestedChildInfo
  , nestedPrivateDiagnosis
  , nestedApplyVoidTriple
  , nestedWriteTVarTriple
  )
import qualified ModuleStmNestedPrivate as NestedPrivate
import qualified ModuleStmAppLower as AppLower
import ModuleStmSeq (conStaticSlot)

family :: String
family = "stm catchSTM# nested private child"

-- ------------------------------------------------------- shared gates

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c

ownerOf :: AstDoc -> String
ownerOf doc = "hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc)

checkHashes :: ModuleRequest -> Either String ()
checkHashes req =
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left (family ++ " request lacks source and document hashes"))

checkPlacementCounts :: ModuleRequest -> RefBodyAlt -> Either String ()
checkPlacementCounts req alt =
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left (family ++ " source entry is not placed by the request inventory"))

checkLabelIndex :: RefBodyAlt -> Either String Int
checkLabelIndex alt = do
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left (family ++ " source label and info index disagree"))
  Right (fromInteger (rbaLabel alt))

-- | First index of an element in a list, 'Nothing' when absent.
listIndex :: Eq a => a -> [a] -> Int -> Maybe Int
listIndex _ [] _ = Nothing
listIndex target (y : ys) n
  | target == y = Just n
  | otherwise = listIndex target ys (n + 1)

-- ------------------------------------------------- child lowering

-- | The re-derived source proof with all request placement metadata:
-- the shared nested private shape, the entry label, and the planned
-- child capture. Every lowering entry point runs this prelude, so a
-- forged alternative refuses before any method is minted.
childPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (NestedPrivateShape, Int)
childPrelude doc req alt = do
  unless (isPlainAlt alt)
    (Left (family ++ " application alternative is not a plain body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- nestedPrivateDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  formals <- AppLower.entryClosureFormals family doc (rbaIdent alt)
  let spells = map AppLower.formalSpell formals
  unless (rbaKind alt == Function && rbaArity alt == 2
      && rbaArgSpells alt == spells && spells == ["unlifted", "void"]
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == []
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  unless (toInteger label + 1 <= 2147483647)
    (Left (family ++ " private placement exceeds Info-index bounds"))
  entryRow <- case [row | row <- mrBindings req, mbId row == npsEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkChildEntry alt spells entryRow
  Right (shape, label)
  where
    checkChildEntry alt_ spells_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 2 && mbArgReps row == Just spells_
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == spells_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- | Re-derive the exact source proof and all request placement
-- metadata through the shared nested private prelude, then emit the
-- complete child action method: the @TVar@ bank read with the fiber
-- retained for the three-operand write, the exact @Stm.writeTVar@
-- effect through the module @statics@ window, then the canonical CAF
-- tail of the source-proven raise CAF through its Loader-registered
-- static cell plus the status return. The method reads no @infos@
-- window and writes no @Fiber.next@: the only table is @statics@
-- (written value plus raise CAF cell).
--
-- ADR 0018 counts the single erased @VOID@ formal: the declared
-- formal arity is 1 while the physical incoming lanes are the capture
-- environment from the same capture plan the shared proof uses.
lowerNestedPrivateChildMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerNestedPrivateChildMethod doc req alt = do
  (shape, label) <- childPrelude doc req alt
  let capture = npsChildCapture shape
  info <- case nestedChildInfo capture (toInteger label) of
    Right proven -> Right proven
    Left why -> Left (family ++ " child row disagrees with source: " ++ why)
  let childLabel = label + 1
  tvRefIdx <- case listIndex (npsTv shape) (satFreeR capture) 0 of
    Just idx -> Right idx
    Nothing -> Left (family ++ " tv target does not ride the reference capture environment")
  valueSlot <- conStaticSlot family req (npsChildWriteValue shape)
  cafSlot <- case
    [(slot, LM.staticEntryKind entry) | (slot, entry) <- zip [0..] (mrStatics req)
      , LM.staticEntryId entry == npsChildRaiseCaf shape] of
    [(slot, "caf")] -> Right slot
    [(_, kind)] -> Left (family ++ " raise target static row is not a CAF cell: " ++ kind)
    [] -> Left (family ++ " raise target has no static CAF cell row")
    _ -> Left (family ++ " raise target static CAF cell rows are ambiguous")
  let owner = ownerOf doc
      (writeOwner, writeName, writeDesc) = nestedWriteTVarTriple
      (applyOwner, applyName, applyDesc) = nestedApplyVoidTriple
      code = [FLabel ("b" ++ show childLabel)]
        ++ [ FLoadRef 1
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt tvRefIdx
           , FArrayLoad
           , FCheckCast "ghcjvm.rts.TVar"
           , FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt valueSlot
           , FArrayLoad
           , FInvokeStatic writeOwner writeName writeDesc
           , FLoadRef 1
           , FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt cafSlot
           , FArrayLoad
           , FInvokeStatic applyOwner applyName applyDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (npsEntry shape)
    owner
    ("b" ++ show childLabel) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)

-- | Assembly re-derivation: re-lower the bound entry through the
-- child action lowering and demand exact method equality, so a
-- caller-supplied method can never slip in uncompared.
checkNestedPrivateChildJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkNestedPrivateChildJoin doc req alt supplied = do
  fresh <- lowerNestedPrivateChildMethod doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied method disagrees with the re-derived method"))

-- | The proposed STM admissions this lane emits: none. The write
-- effect and the CAF tail transfer are already-admitted triples, so
-- the validator needs no new admission.
proposedNestedPrivateChildAdmissions :: [(String, String, String)]
proposedNestedPrivateChildAdmissions = NestedPrivate.proposedNestedPrivateAdmissions
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

The child action carries no new runtime triple (@Stm.writeTVar@ and
@Apply.applyVoid@ are already admitted), so the validator needs no
new admission.

1. Produce dispatch (native-hs\/plan-model\/ModuleProduce.hs): the
nested-sat placement owns FIVE contiguous labels (the entry plus its
four private rows), not three:

    assembleSatNestAlt ident_ label labels = do
      unless (labels == [label, label + 1, label + 2, label + 3, label + 4])
        (Left "STM nested-sat placement needs the entry plus its four private labels")

2. Envelope collection\/assembly gates
(native-hs\/plan-model\/ModuleEnvelope.hs; import
ModuleStmNestedPrivateChild (lowerNestedPrivateChildMethod,
checkNestedPrivateChildJoin)):

   Library lane, beside the sat-nest entry lane: a nested-sat lane
   lowering the child action at @entryLabel+1@:

    | Just childAlt <- ... (the SAME nested entry alt the entry lane uses)
      = case lowerNestedPrivateChildMethod doc req childAlt of
          Right childMethod -> case checkNestedPrivateChildJoin doc req childAlt childMethod of
            Right () -> Right [childMethod]
            Left why -> Left (...)

   Ordinary (assembly re-derivation) lane: same call, same shape.

   Collection join: the bound entry files all five rows (the entry
   row plus 'stmSatNestPrivateMethodInfos', which now carries the
   child, handler-entry, force and result rows); the child method
   joins under the one binding through
   'checkNestedPrivateChildJoin'.

3. Makefile (beside native-stm-sat-nest-check-build): an exact -i
closure build of
native-hs\/plan-model\/ModuleStmNestedPrivateChildCheck.hs with its
own owned obj\/dumps (pure legs, no tools needed).
-}
