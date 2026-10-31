-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Whole-entry STM worker-body lane for the transaction workers the
-- captured @CatchStmEntry@ frontend output applies inside its
-- @catchSTM#@ sats (@$wwriteHandler@, @$wdiscardHandler@ in the
-- production capture, doc SHA
-- @00f3bcc630685bbb3d42604c818f23c13832781f44d617afa0de25c290b2f248@).
--
-- SOURCE ONLY: this module recognizes exact 'Jstg.Ast' shapes and mints
-- complete methods through the EXISTING native scheduling\/case\/
-- capture machinery. It performs no producer\/collection\/envelope\/
-- validator edits (see the seam proposal below, which the parent
-- applies), never invents RTS APIs, and never weakens an existing
-- refusal.
--
-- Capture truth, verified field-for-field against the production
-- document (all five worker bindings below are non-recursive
-- top-level @reentrant@ closures with @free []@ and a lifted binder):
--
-- * @$wsuccessBody@: two formals (@tv@ @[unlifted]@ plus the erased
--   void formal), scrutinee @writeTVar# (tv, lvl, void#)@ with empty
--   result reps, the single binderless @(##)@ alternative, and the
--   VALUE continuation @MkSolo# [lit int 7]@ with @type_reps ["int"]@
--   and no @dead_end@ field. The written operand is the independently
--   chosen owned con-static @lvl@ (@I# 7@, boxed) while the returned
--   value is the independently chosen inline literal @7@: literal int
--   versus boxed. This shape already routes through the existing
--   'ModuleStmSeq.stmWriteValueDiagnosis' lane; this module refuses
--   it (arity gate) and never competes.
-- * @discardBody@: two formals (@tv@ @[unlifted]@ plus the erased
--   void formal), scrutinee @writeTVar# (tv, lvl4, void#)@ with empty
--   result reps, the single binderless @(##)@ alternative, and the
--   continuation @App lvl3 []@ with @type_reps ["lifted"]@ and
--   @dead_end true@. The written operand is the owned con-static
--   @lvl4@ (@I# 99@, boxed) and the target is the proven raise CAF
--   @lvl3@ (@updatable@, body @raise# [lvl2]@). This shape already
--   routes through the existing 'ModuleStmSeq.stmWriteSeqDiagnosis'
--   lane; this module refuses it (continuation gate) and never
--   competes.
-- * @$wwriteHandler@: THREE formals (@tv@ @[unlifted]@, @ww@
--   @[int]@, plus the erased void formal), scrutinee @writeTVar#
--   (tv, lvl, void#)@ with empty result reps, the single binderless
--   @(##)@ alternative, and the continuation @MkSolo# [ww]@ (the
--   unboxed-tuple wrap of the WORD formal, not a literal) with
--   @type_reps ["int"]@ and no @dead_end@ field. The written operand
--   is the owned con-static @lvl@ (@I# 7@, boxed) — the worker writes
--   the constant and returns its word argument. The three-formal
--   arity falls through both existing guards
--   ('ModuleStmSeq.sourceWriteValueParts' and 'sourceWriteParts'
--   demand exactly two formals) and the variable continuation falls
--   through 'ModuleStmSeq.valuePayload' (literal only), so the body
--   reaches the generic skeleton, whose 'headParts' refuses the
--   void-result primop with @primop without result representations@.
--   This is the write-word family this module owns.
-- * @$wdiscardHandler@: two formals (@ww@ @[int]@ plus the erased
--   void formal) with the direct constructor body @MkSolo# [ww]@
--   (no case, no primop), @type_reps ["int"]@ and no @dead_end@
--   field. No existing lane routes it: the constructor-worker lane
--   demands lifted fields over a boxed @DataCon@
--   ('ModuleConstructorWorkerPlan.lowerConstructorWorkerPlan' pins
--   @reps == replicate n "lifted"@, while @ww@ is @int@ and
--   @MkSolo#@ is the unboxed tuple); the REF\/forward probes demand
--   an @App@ body ('ModuleRefTailJoin.refBodyShape',
--   'ModuleRefTailLower.refForwardShape'); the terminal-forward lane
--   demands an @App@ body to a proven raise callee. It falls through
--   to the generic closure skeleton today. This is the word-forward
--   family this module owns.
-- * @discardHandler@: two formals (@ds@ @[lifted]@ plus the erased
--   void formal), the outer @case App ds of I# ww@ unbox with the
--   inner @case App $wdiscardHandler [ww, void#] of MkSolo# ww2@
--   delegate plus the @I#@ rebox and @MkSolo#@ wrap. The old
--   'ModuleRefCaseLower.caseShape' result gate admits it, but
--   'caseResumeLayout' refuses the inner case (@REF multi case does
--   not prove its unboxed result lanes@: the @MkSolo#@ alternative
--   binds the @int@ formal @ww2@, not a lifted lane), so the generic
--   skeleton refuses the nested case. It is the lifted wrapper of
--   the word-forward worker: its lowering belongs with the
--   @catchSTM#@-sat handler lane (the sibling @ModuleStmApp@ round,
--   which already owns the identical unbox-delegate-rebox spine
--   inside @successProtected@\/@writeProtected@), delegating to the
--   word-forward worker this module pins. It must not join the new
--   lane directly.
--
-- Lowering uses only existing RTS vocabulary: the exact
-- @Stm.writeTVar@ window the TVar cast-window validator pins
-- (byte-for-byte the 'ModuleStmSeq.lowerStmWriteValueMethod'
-- window), the word-bank read\/publish through @Fiber.w[0]@, and
-- @Abi.RETURN@ (2). The workers are leaves: no Haskell value waits
-- out an RTS call, no frame is pushed, no resume is installed, so no
-- explicit reserve precedes them and they mint no resume methods.
-- Lifted boxes never appear: the word formal rides the word bank
-- (never a cast box) and the unboxed-tuple wrap erases at lowering.
-- Method set: exactly one @Function@ method per worker under its own
-- binding. The collection join expects the single method under the
-- one binding through 'checkStmEntrySeqWorkerJoin'.
module ModuleStmEntrySeqWorker
  ( StmWriteWordShape (..)
  , entrySeqWriteWordShape
  , entrySeqWriteWordFacts
  , entrySeqWriteWordDiagnosis
  , StmWordForwardShape (..)
  , entrySeqWordForwardShape
  , entrySeqWordForwardFacts
  , entrySeqWordForwardDiagnosis
  , entrySeqWorkerShape
  , entrySeqWorkerResumes
  , writeWordMethodInfos
  , wordForwardMethodInfos
  , proposedStmEntrySeqWorkerAdmissions
  , lowerStmEntrySeqWriteWordMethod
  , lowerStmEntrySeqWordForwardMethod
  , lowerStmEntrySeqWorkerMethod
  , checkStmEntrySeqWorkerJoin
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
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstOperation (PrimOp)
  , AstRep (AstRep, repSpelling)
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt)
  , Entity (BindingEntity, ConstructorEntity)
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
  , CaseResume (..)
  , bodyAltResumes
  )

family :: String
family = "stm entry-seq worker"

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted global void operand. Same
-- spelling the sibling STM lanes pin.
voidGlobal :: AstIdent
voidGlobal =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | The unboxed-tuple result constructor every worker tail wraps
-- (same spelling the sibling STM lanes pin).
mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

-- | The unboxed-unit constructor of the @writeTVar#@ alternative
-- (same spelling the sibling STM lanes pin).
unitCon :: AstIdent
unitCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

-- ------------------------------------------------------- source gates

-- | The wanted identity names a top-level value of this document.
inModule :: AstDoc -> LM.Identity -> Bool
inModule doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && LM.identModule wanted == astModule doc
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | Locate one non-recursive top-level binding by full identity.
lookupTopEntry :: AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
lookupTopEntry doc wanted = case matches of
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

-- | A top-level value identity from a binding position.
bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingIdentity _ = Nothing

-- | A local @v@-namespace identity with no module qualification.
validLocal :: AstIdent -> Bool
validLocal ident = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && maybe True (\n -> n >= 0 && n <= 2147483647) ordinal
  _ -> False

-- | One unlifted local formal (the runtime @TVar#@).
validUnliftedLocal :: AstBinder -> Bool
validUnliftedLocal (AstBinder ident reps _) = validLocal ident && reps == [AstRep "unlifted"]

-- | One int-lane local formal (the word argument).
validIntLocal :: AstBinder -> Bool
validIntLocal (AstBinder ident reps _) = validLocal ident && reps == [AstRep "int"]

-- | An erased local void formal: a @v@-namespace binder with no
-- representations.
validVoidBinder :: AstBinder -> Bool
validVoidBinder (AstBinder ident reps _) = validLocal ident && null reps

-- | Either void-token spelling: the erased local formal or the
-- canonical global @void#@ token (both carry empty
-- representations). The production capture threads the global token
-- through the @writeTVar#@ scrutinee; the sibling lanes admit both.
isVoidToken :: AstIdent -> AstIdent -> Bool
isVoidToken formal tok = tok == formal || tok == voidGlobal

-- | A top-level binding whose right-hand side is a static
-- constructor allocation (the @lvl@ family).
isConStatic :: AstDoc -> AstIdent -> Bool
isConStatic doc ident = any match (astItems doc)
  where
    match (AstBindGroup False [AstBind b (AstConRhs _ _ _ _)]) = binderIdent b == ident
    match _ = False

-- ------------------------------------------------- write-word shape

-- | Facts for one write-word worker (@$wwriteHandler@ in the
-- capture): the entry, the runtime @TVar#@ formal, the word formal,
-- the written owned con-static and its inventory key, and the formal
-- spells.
data StmWriteWordShape = StmWriteWordShape
  { swwEntry :: LM.Identity
  , swwTv :: AstIdent
  , swwWord :: AstIdent
  , swwValue :: AstIdent
  , swwValueKey :: LM.Identity
  , swwSpells :: [String]
  } deriving (Eq, Show)

-- | Recognize a write-word worker by its full inventory identity.
entrySeqWriteWordShape :: AstDoc -> LM.Identity -> Bool
entrySeqWriteWordShape doc wanted =
  either (const False) (const True) (entrySeqWriteWordDiagnosis doc wanted)

-- | Total recognition over 'entrySeqWriteWordDiagnosis'.
entrySeqWriteWordFacts :: AstDoc -> LM.Identity -> Maybe StmWriteWordShape
entrySeqWriteWordFacts doc wanted =
  either (const Nothing) Just (entrySeqWriteWordDiagnosis doc wanted)

-- | Diagnose one identity against the write-word family: 'Right'
-- carries the entry, formal, written-value and spell facts; 'Left'
-- names the first source deviation. Every non-member shape refuses,
-- including the two-formal sibling workers (arity gate) and literal
-- @MkSolo#@ continuations (the continuation must wrap the word
-- formal, never a literal: literals at this arity are unobserved).
entrySeqWriteWordDiagnosis :: AstDoc -> LM.Identity -> Either String StmWriteWordShape
entrySeqWriteWordDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " write-word entry identity is outside the source module inventory"))
  (binder, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " write-word entry is not a closure")
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left (family ++ " write-word entry is not a reentrant closure"))
      unless (null free)
        (Left (family ++ " write-word entry closes over free variables"))
      (tvB, wwB, voidB) <- case args of
        [first, second, third]
          | validUnliftedLocal first && validIntLocal second && validVoidBinder third ->
              Right (first, second, third)
        _ -> Left (family ++ " write-word formals are not one unlifted tv plus one int word plus one erased void token")
      unless (typeReps == Just [AstRep "int"])
        (Left (family ++ " write-word result is not the int word lane"))
      unless (deadEnd == Nothing)
        (Left (family ++ " write-word entry carries a dead-end marker"))
      unless (binderReps binder == [AstRep "lifted"])
        (Left (family ++ " write-word source entry is not a lifted function closure"))
      case body of
        AstCase scrut caseBinder (MultiAlt 0) [AstAlt (DataAlt altC) [] cont] -> do
          unless (altC == unitCon)
            (Left (family ++ " write-word alternative is not the single empty (##) unit alternative"))
          unless (validVoidBinder caseBinder)
            (Left (family ++ " write-word case binder is not an erased void token"))
          (valUse, valKey) <- case scrut of
            AstOp (PrimOp "writeTVar#") [AstVar tvUse_, AstVar valUse_, AstVar tokUse] [] _ -> do
              unless (tvUse_ == binderIdent tvB)
                (Left (family ++ " write-word operation does not write its own tv formal"))
              unless (isVoidToken (binderIdent voidB) tokUse)
                (Left (family ++ " write-word state token is not the void token"))
              case bindingIdentity valUse_ of
                Nothing -> Left (family ++ " write-word value is not a top-level binding")
                Just key -> do
                  unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
                    (Left (family ++ " write-word value is outside the source module"))
                  unless (isConStatic doc valUse_)
                    (Left (family ++ " write-word value is not a top-level con-static binding"))
                  Right (valUse_, key)
            AstOp (PrimOp name) _ _ _ ->
              Left (family ++ " write-word scrutinee is not the writeTVar# primop: " ++ name)
            _ -> Left (family ++ " write-word scrutinee is not the exact direct primop shape")
          case cont of
            AstCon wrapCon [AstVar wUse] []
              | wrapCon == mkSoloCon
              , wUse == binderIdent wwB -> do
                  tvSpell <- case binderReps tvB of
                    [rep] -> Right (repSpelling rep)
                    _ -> Left (family ++ " write-word tv formal carries no single representation")
                  Right (StmWriteWordShape wanted (binderIdent tvB) (binderIdent wwB)
                    valUse valKey [tvSpell, "int", "void"])
            _ -> Left (family ++ " write-word continuation is not the MkSolo# wrap of the word formal")
        _ -> Left (family ++ " write-word body is not the writeTVar# unit case")

-- ------------------------------------------------ word-forward shape

-- | Facts for one word-forward worker (@$wdiscardHandler@ in the
-- capture): the entry, the word formal, and the formal spells. No
-- written value, no effect, no resumes: the method forwards the
-- incoming word to the word result lane.
data StmWordForwardShape = StmWordForwardShape
  { swfEntry :: LM.Identity
  , swfWord :: AstIdent
  , swfSpells :: [String]
  } deriving (Eq, Show)

-- | Recognize a word-forward worker by its full inventory identity.
entrySeqWordForwardShape :: AstDoc -> LM.Identity -> Bool
entrySeqWordForwardShape doc wanted =
  either (const False) (const True) (entrySeqWordForwardDiagnosis doc wanted)

-- | Total recognition over 'entrySeqWordForwardDiagnosis'.
entrySeqWordForwardFacts :: AstDoc -> LM.Identity -> Maybe StmWordForwardShape
entrySeqWordForwardFacts doc wanted =
  either (const Nothing) Just (entrySeqWordForwardDiagnosis doc wanted)

-- | Diagnose one identity against the word-forward family. Case
-- bodies (the write-word worker), applications (forwarding
-- workers), literals and multi-argument constructors all refuse:
-- only the exact @MkSolo# [ww]@ wrap of the single word formal
-- admits.
entrySeqWordForwardDiagnosis :: AstDoc -> LM.Identity -> Either String StmWordForwardShape
entrySeqWordForwardDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " word-forward entry identity is outside the source module inventory"))
  (binder, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " word-forward entry is not a closure")
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left (family ++ " word-forward entry is not a reentrant closure"))
      unless (null free)
        (Left (family ++ " word-forward entry closes over free variables"))
      wwB <- case args of
        [first, second]
          | validIntLocal first && validVoidBinder second -> Right first
        _ -> Left (family ++ " word-forward formals are not one int word plus one erased void token")
      unless (typeReps == Just [AstRep "int"])
        (Left (family ++ " word-forward result is not the int word lane"))
      unless (deadEnd == Nothing)
        (Left (family ++ " word-forward entry carries a dead-end marker"))
      unless (binderReps binder == [AstRep "lifted"])
        (Left (family ++ " word-forward source entry is not a lifted function closure"))
      case body of
        AstCon wrapCon [AstVar wUse] []
          | wrapCon == mkSoloCon
          , wUse == binderIdent wwB ->
              Right (StmWordForwardShape wanted (binderIdent wwB) ["int", "void"])
        _ -> Left (family ++ " word-forward body is not the MkSolo# wrap of the word formal")

-- | Joint Produce guard probe: either worker family admits.
entrySeqWorkerShape :: AstDoc -> LM.Identity -> Bool
entrySeqWorkerShape doc wanted =
  entrySeqWriteWordShape doc wanted || entrySeqWordForwardShape doc wanted

-- ------------------------------------------------- request gates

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

-- | Only the plain body alternative carries a worker claim. The
-- case, let, lexical, algebraic and lifecycle constructors carry
-- resumes or plans the leaf lowering could never install; they
-- refuse here.
isPlainAlt :: RefBodyAlt -> Bool
isPlainAlt RefBodyAlt{} = True
isPlainAlt _ = False

-- | The statics-table slot of the owned con-static written value.
valueStaticSlot :: ModuleRequest -> LM.Identity -> Either String Int
valueStaticSlot req key =
  case [(n, LM.staticEntryKind row) | (n, row) <- zip [0..] (mrStatics req), LM.staticEntryId row == key] of
    [(slot, "static")] -> Right slot
    [] -> Left (family ++ " written value has no con-static slot in the request statics")
    [(_, kind)] -> Left (family ++ " written con-static row carries the wrong lifetime: " ++ kind)
    _ -> Left (family ++ " written value has duplicate con-static rows in the request statics")

-- ------------------------------------------------- RTS triples

-- | The exact runtime triple this lowering emits. The effect is the
-- proposed STM admission the parent wires through the shared
-- validator ('ModuleStmSeq.proposedStmAdmissions', already admitted
-- in 'FinishedMethod.admittedStatics'); the word-forward tail emits
-- no runtime reference at all.
--
-- @Stm.writeTVar@ (@Stm.java@: deferred write into the open
-- transaction).
writeTVarTriple :: (String, String, String)
writeTVarTriple = ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")

-- | The proposed STM admission this spine emits (a subset of the
-- sibling 'ModuleStmSeq.proposedStmAdmissions' values, pinned here
-- byte-for-byte; the word-forward tail contributes no triple).
proposedStmEntrySeqWorkerAdmissions :: [(String, String, String)]
proposedStmEntrySeqWorkerAdmissions = [writeTVarTriple]

-- ------------------------------------------------- method infos

-- | The leaf workers mint no resumes: the effect never suspends, no
-- frame is pushed and nothing is entered, so no resume point exists.
-- The empty claim is the whole resume story, and the entry method
-- must not file resume rows.
entrySeqWorkerResumes :: [CaseResume]
entrySeqWorkerResumes = []

-- | The write-word @Function@ row: declared arity 3 (ADR 0018
-- counts the erased @VOID@ token), one incoming word (the @ww@
-- formal in @w[0]@) and one incoming ref (the @TVar#@ in @r[0]@),
-- nothing saved.
writeWordMethodInfos :: Integer -> [MethodInfo]
writeWordMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 3 1 1 0 0 False
  ]

-- | The word-forward @Function@ row: declared arity 2, one incoming
-- word (the @ww@ formal in @w[0]@), no incoming refs, nothing
-- saved.
wordForwardMethodInfos :: Integer -> [MethodInfo]
wordForwardMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 2 1 0 0 0 False
  ]

-- ------------------------------------------------- lowering prelude

-- | The re-derived source proof with all request placement metadata
-- for the write-word worker. Every lowering entry point runs this
-- prelude, so a forged alternative refuses before any method is
-- minted.
writeWordPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (StmWriteWordShape, Int, Int)
writeWordPrelude doc req alt = do
  unless (isPlainAlt alt)
    (Left (family ++ " write-word application alternative is not a plain body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- entrySeqWriteWordDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  unless (toInteger label <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == entrySeqWorkerResumes)
    (Left (family ++ " body alternative resumes disagree with the worker protocol"))
  unless (rbaKind alt == Function && rbaArity alt == length (swwSpells shape)
      && rbaArgSpells alt == swwSpells shape
      && rbaResultReps alt == ["int"]
      && null (rbaRefs alt)
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == swwEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkWorkerRow alt entryRow shape
  valueSlot <- valueStaticSlot req (swwValueKey shape)
  Right (shape, label, valueSlot)
  where
    checkWorkerRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length (swwSpells shape_))) && mbArgReps row == Just (swwSpells shape_)
          && mbResultReps row == Just ["int"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == swwSpells shape_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its worker-formal source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- | The re-derived source proof with all request placement metadata
-- for the word-forward worker.
wordForwardPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (StmWordForwardShape, Int)
wordForwardPrelude doc req alt = do
  unless (isPlainAlt alt)
    (Left (family ++ " word-forward application alternative is not a plain body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- entrySeqWordForwardDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  unless (toInteger label <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == entrySeqWorkerResumes)
    (Left (family ++ " body alternative resumes disagree with the worker protocol"))
  unless (rbaKind alt == Function && rbaArity alt == length (swfSpells shape)
      && rbaArgSpells alt == swfSpells shape
      && rbaResultReps alt == ["int"]
      && null (rbaRefs alt)
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == swfEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkWorkerRow alt entryRow shape
  Right (shape, label)
  where
    checkWorkerRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length (swfSpells shape_))) && mbArgReps row == Just (swfSpells shape_)
          && mbResultReps row == Just ["int"]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == swfSpells shape_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its worker-formal source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Slot plan, shared by both tails: 0 module, 1 fiber, 2 the word
-- formal (long: 2-3). The word formal is staged through its slot so
-- the incoming lane (@w[0]@ read) and the result lane (@w[0]@
-- publish) stay separate auditable steps.
wordSlot :: Int
wordSlot = 2

-- | Lower the write-word worker: the @TVar#@ bank read, the exact
-- @Stm.writeTVar@ effect through the module @statics@ window (the
-- TVar cast window the validator pins byte-for-byte), then the
-- incoming word staged and published into @Fiber.w[0]@ with the
-- dispatcher status @Abi.RETURN@ (2). The tail loads no body @Info@,
-- pushes no frame and reserves nothing: the effect never suspends.
lowerStmEntrySeqWriteWordMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqWriteWordMethod doc req alt = do
  (shape, label, valueSlot) <- writeWordPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) 3 1 1 0 0 False
      (writeOwner, writeName, writeDesc) = writeTVarTriple
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FArrayLoad
           , FCheckCast "ghcjvm.rts.TVar"
           , FLoadRef 0
           , FGetField owner "statics" "[Ljava/lang/Object;"
           , FLdcInt valueSlot
           , FArrayLoad
           , FInvokeStatic writeOwner writeName writeDesc
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0
           , FArrayLoadLong
           , FStoreWord wordSlot
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0
           , FLoadWord wordSlot
           , FArrayStoreLong
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (swwEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 4 [info] code)

-- | Lower the word-forward worker: stage the incoming word and
-- publish it into @Fiber.w[0]@ with the dispatcher status
-- @Abi.RETURN@ (2). No effect, no statics, no cast: words are never
-- boxes. The @MkSolo#@ wrap erases at lowering.
lowerStmEntrySeqWordForwardMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqWordForwardMethod doc req alt = do
  (shape, label) <- wordForwardPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) 2 1 0 0 0 False
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0
           , FArrayLoadLong
           , FStoreWord wordSlot
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0
           , FLoadWord wordSlot
           , FArrayStoreLong
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (swfEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 4 [info] code)

-- | Lower either worker through its own prelude: the write-word
-- diagnosis runs first (the shapes are disjoint by body form, so
-- order carries no selection meaning), and the word-forward
-- diagnosis refusal names the deviation when neither admits.
lowerStmEntrySeqWorkerMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqWorkerMethod doc req alt =
  case entrySeqWriteWordDiagnosis doc (rbaIdent alt) of
    Right _ -> lowerStmEntrySeqWriteWordMethod doc req alt
    Left _ -> lowerStmEntrySeqWordForwardMethod doc req alt

-- | Assembly re-derivation: re-lower the bound worker through the
-- joint worker lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqWorkerJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkStmEntrySeqWorkerJoin doc req alt supplied = do
  fresh <- lowerStmEntrySeqWorkerMethod doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied method disagrees with the re-derived method"))
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

Worker-body lane: the transaction workers that fall through every
producer guard to the generic skeleton, which refuses the void-result
primop with 'primop without result representations'
('ModuleProduce.headParts' via 'skeletonOf'\/'extractSkeleton').

1. Produce dispatch (native-hs\/plan-model\/ModuleProduce.hs, guard
chain beside the stmWriteValueShape line; import
ModuleStmEntrySeqWorker (entrySeqWorkerShape,
entrySeqWordForwardFacts, entrySeqWriteWordFacts)):

      else if entrySeqWorkerShape doc ident then pure (ident,[SkBlock EntryBlock [] [] []])

   The case scrutinee carries no result representations, so the
   worker tails must never reach the scalar skeleton extraction
   below (the same reason the stmWriteSeq\/stmWriteValue guards sit
   ahead of it).

   Assembler (beside assembleStmWriteValueAlt; placement owns the
   single entry label, no resumes):

    assembleStmEntrySeqWorkerAlt ident_ label labels = do
      unless (labels == [label]) (Left "STM entry-seq worker global placement disagrees with source")
      spells <- case entrySeqWriteWordFacts doc ident_ of
        Just shape -> Right (swwSpells shape)
        Nothing -> case entrySeqWordForwardFacts doc ident_ of
          Just shape -> Right (swfSpells shape)
          Nothing -> Left ("internal: STM entry-seq worker placement without a source-proven shape: " ++ LM.identityKey ident_)
      let binding=ModuleBinding ident_ LM.KindFunction (Just label) (Just (toInteger (length spells))) (Just spells) (Just ["int"]) Nothing Nothing [] Nothing
            (Just (BodyInfo ("b"++show label++".info") spells [] Nothing))
          alt=RefBodyAlt ident_ label Function (length spells) (fromInteger label) [] [] spells ["int"]
      pure (ident_,binding,Nothing,Just alt)

   The guard must sit beside the stmWriteSeq\/stmWriteValue guards
   (ahead of the summarizeStmAppDiagnosis refusal fallthrough and
   the skeletonOf fallthrough). The two sibling write guards are
   tried first; the shapes are disjoint by arity and body form, so
   order carries no selection meaning.

2. Collection (native-hs\/plan-model\/ModuleCollection.hs): no
shape-specific code. The worker alternative carries no resumes, so
the generic claims path files exactly the entry info
('claims == [collectionInfo cm]'); the single supplied method joins
under the one binding through 'checkStmEntrySeqWorkerJoin', and the
expected claims are the entry info plus no resume rows. The written
con-static edge rides the request statics (coordinator-owned, as
for the write-value worker), never the body-alternative refs.

3. Envelope (native-hs\/plan-model\/ModuleEnvelope.hs, both the
prioritized lowerHelper chain and the helperLowerOrdinary fallback;
import ModuleStmEntrySeqWorker (entrySeqWorkerShape,
lowerStmEntrySeqWorkerMethod)):

  | [workerAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, entrySeqWorkerShape doc ident] =
      case lowerStmEntrySeqWorkerMethod doc req workerAlt of
        Right workerMethod -> Right [workerMethod]
        Left why -> Left (InvalidDocument ("library STM entry-seq worker contradicts its source shape: " ++ why))

   The branch sits beside the stmWriteValueShape branch. The
   message names the lane so a refusal points at this module, never
   at the generic skeleton.

4. Validator (native-hs\/plan-model\/FinishedMethod.hs; Root
review): no change required. The write-word tail emits only the
'Stm.writeTVar' triple, already in 'admittedStatics' (the
'Stm.writeTVar' row); the word-forward tail emits no runtime
reference at all. 'checkFrameDiscipline' admits both tails
vacuously (no frame invoke: no push, pop, reserve or ApplyFrame
reference). The TVar cast window is byte-for-byte the pinned
'checkTVarCastWindows' window (Fiber.r array load, immediate
checkcast, immediate statics-window 'Stm.writeTVar' static).

5. Makefile (beside native-stm-entry-seq-check-build): an exact -i
closure build of
native-hs\/plan-model\/ModuleStmEntrySeqWorkerCheck.hs with its own
owned obj\/dumps (pure legs, no tools needed).
-}
