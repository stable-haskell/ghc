-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the @catchSTM#@ DIRECT-APPLICATION sat
-- ACTION method.
--
-- The sibling entry lowering ('ModuleStmAppLower.lowerCatchStmSatMethod')
-- mints the entry method (bind the free TVar, capture the sat child
-- through the EXISTING capture interface, push the frame, enter the
-- child) for EVERY single-sat @catchSTM#@ entry, including direct-app
-- sats: it never inspects the sat body. This module mints the SIBLING
-- method under the shared entry binding for the direct-application
-- family: the action at @entryLabel+1@ that replays the
-- SOURCE-PROVEN bounded closed write-then-raise worker inline, then
-- tail-applies the source-proven raise CAF. No new RTS factory, no
-- generic call API beyond the admitted @Apply.applyVoid@ tail transfer.
-- The raised exception (or the returned lifted box, for workers that
-- return normally) reaches the pushed @CatchSTM@ frame exactly as if
-- the worker closure had been entered: inlining a closed worker is
-- control-equivalent to calling it, and the worker needs no separate
-- methods. Explicit-stack discipline. Exact platform
-- @GHC9.14@\/@base4.22@\/@JSTG2.2draft@\/@RTS0.4draft@\/@Java25@\/
-- @macOSarm64@.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@, @-O1@
-- worker\/wrapper split):
--
-- @
-- discardProtected tv void = catchSTM# discardProtected_sat discardHandler void#
--   where discardProtected_sat void = discardBody tv void#
-- discardBody tv void = case writeTVar# tv lvl4 void# of (##) -> lvl3
-- @
--
-- * the entry is a single-sat @catchSTM#@ application (proven by the
--   sibling 'ModuleStmApp.catchStmAppDiagnosis');
-- * the sat is a lifted reentrant closure of exactly one erased void
--   formal, with lifted result, no dead-end marker, closing over
--   exactly the proven capture list;
-- * the sat body is the DIRECT application of an owned top-level
--   worker to exactly the captured tv plus the void token (no case
--   analysis — the case-analysis family stays owned by
--   'ModuleStmSatActionLower');
-- * the worker is a proven closed write-then-raise worker
--   ('ModuleStmSeq.stmWriteSeqDiagnosis': reentrant @[tv, void]@
--   formals, exact @writeTVar#@ scrutinee with the single binderless
--   @(##)@ alternative, direct nullary continuation into a proven
--   raise CAF).
--
-- Re-derivation contract: the entry is re-derived from the alt exactly
-- like the sibling entry lowering (same shape diagnosis, same
-- single-sat gate, same placement\/hash\/alt agreement gates, same
-- capture plan, same private info naming). The method mints name
-- @"b"++show actionLabel@ with @actionLabel = entry label + 1@,
-- @MethodInfo (actionLabel, Function, actionName, 1, actionW,
-- actionR, 0, 0, False)@ where @(actionName, 1, actionW, actionR)@
-- comes from 'ModuleSchedSat.satPrivateInfo' on the same capture plan
-- the entry uses, and @fmBinding@ is the entry ident (shared with the
-- entry method; the collection join expects both methods under one
-- binding). Max locals 2 (slots: 0 module, 1 fiber; the effect is a
-- straight-line stack window, no word or box locals).
--
-- Method body, in exact order:
--
-- (a) TVar read from the incoming reference bank at the tv free-var
-- position: @[FLoadRef 1, FGetField Fiber r, FLdcInt tvRefIdx,
-- FArrayLoad, FCheckCast TVar]@. @tvRefIdx@ is the index of the
-- writeTVar target formal in the capture @freeR@ list; the target must
-- ride @freeR@ (a word-lane TVar has no object to write).
-- (b) Written con-static window: @[FLoadRef 0, FGetField owner statics,
-- FLdcInt vslot, FArrayLoad]@ with @vslot@ from the request statics row
-- matching the worker's written con-static (same disciplines as the
-- sibling entry lowering).
-- (c) @[FInvokeStatic Stm.writeTVar (Fiber,TVar,Object)V@ with the
-- fiber retained across the bank read.
-- (d) The canonical CAF tail of the source-proven raise CAF: the
-- Loader-registered static cell plus @Apply.applyVoid@ plus the status
-- return (the exact window 'ModuleStmSeq.lowerStmWriteTailMethod'
-- emits: the tail never loads a body @Info@ or sets @Fiber.next@
-- directly, and the reserve-before-claim headroom lives inside
-- @Apply.applyVoid@ itself).
--
-- Fail-closed lanes (never minted here): non-sat entries, multi-sat
-- families, case-body sats (owned by 'ModuleStmSatActionLower'),
-- tv targets outside the reference capture lane, non-top-level
-- workers, and every worker outside the closed write-then-raise
-- spine (write-then-value workers stay owned by the case-analysis
-- family; foreign, suspending and UPDATE-dependent workers refuse
-- with a precise message).
module ModuleStmSatDirectApp
  ( directAppShape
  , directAppFacts
  , directAppDiagnosis
  , lowerCatchStmSatDirectAppMethod
  , checkStmSatDirectAppJoin
  , proposedStmSatDirectAppAdmissions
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
  , AstExpr (AstApp, AstLet)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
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
  ( SatCapture (satFreeR)
  , satCapturePlan
  , satPrivateInfo
  )
import ModuleSchedSeq (SchedSat (..))
import ModuleStmApp
  ( CatchStmAppShape (..)
  , catchStmAppDiagnosis
  )
import ModuleStmSeq
  ( StmWriteSeqShape (swsTarget, swsValue)
  , conStaticSlot
  , isVoidToken
  , stmWriteSeqDiagnosis
  )

family :: String
family = "stm catchSTM# direct sat"

-- | The exact @Stm.writeTVar@ triple the tail uses
-- (verified @Stm.java@; admitted by the shared validator).
writeTVarTriple :: (String, String, String)
writeTVarTriple = ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")

-- | The exact @Apply.applyVoid@ tail triple the canonical CAF ENTER
-- uses (verified @Apply.java@; admitted by the shared validator; the
-- same spelling the write-then-raise worker family pins).
applyTriple :: (String, String, String)
applyTriple = ("ghcjvm.rts.Apply", "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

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

-- | Only the plain constructor carries an action tail. The case, let,
-- lexical, algebraic and lifecycle constructors carry resumes or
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

-- | The owned-global handler reference the entry keeps as request
-- reachability (mirror of the sibling entry rule): the handler must be
-- a top-level value, never a sat (sat-handler capture is owed).
satHandlerRef :: CatchStmAppShape -> Maybe LM.Identity
satHandlerRef = bindingIdentity . csaHandler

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

-- | The source closure formals of one top-level entry.
entryClosureFormals :: AstDoc -> LM.Identity -> Either String [AstBinder]
entryClosureFormals doc wanted = do
  (_, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstClosure _ _ _ args _ _ _ -> Right args
    AstConRhs _ _ _ _ -> Left (family ++ " entry is not a closure")

-- | The single erased void formal of the proven sat binding, read from
-- the source let (never guessed from the shape alone).
satVoidFormal :: AstDoc -> LM.Identity -> AstIdent -> Either String AstBinder
satVoidFormal doc entryIdent satIdent = do
  (_, rhs) <- lookupTopEntry doc entryIdent
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " sat entry is not a closure")
    AstClosure _ _ _ _ body _ _ -> case body of
      AstLet False [AstBind binder satRhs] _
        | binderIdent binder == satIdent -> case satRhs of
            AstClosure _ _ _ satArgs _ _ _ -> case satArgs of
              [formal] | null (binderReps formal) -> Right formal
              _ -> Left (family ++ " sat does not take exactly one erased void formal")
            AstConRhs _ _ _ _ -> Left (family ++ " sat is not a closure")
      _ -> Left (family ++ " sat binding disagrees with the proven shape")

-- | The single sat binding of the proven entry body.
satLetBind :: AstDoc -> LM.Identity -> AstIdent -> Either String AstBind
satLetBind doc entryIdent satIdent = do
  (_, rhs) <- lookupTopEntry doc entryIdent
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " sat entry is not a closure")
    AstClosure _ _ _ _ body _ _ -> case body of
      AstLet False [bind@(AstBind binder _)] _
        | binderIdent binder == satIdent -> Right bind
      _ -> Left (family ++ " sat binding disagrees with the proven shape")

-- | First index of an element in a list, 'Nothing' when absent.
listIndex :: Eq a => a -> [a] -> Int -> Maybe Int
listIndex _ [] _ = Nothing
listIndex target (y : ys) n
  | target == y = Just n
  | otherwise = listIndex target ys (n + 1)

-- | Spell one source formal representation for the alt contract: the
-- erased void formal spells @"void"@, every other representation
-- spells itself.
formalSpell :: AstBinder -> String
formalSpell binder = case binderReps binder of
  [] -> "void"
  [AstRep spelling] -> spelling
  _ -> "unknown"

-- | Resolve one owned handler to its @infos@ index: a function
-- placement row with a valid label, a positive formal arity and a
-- lifted result, covered by the request inventory.
operandLabel :: ModuleRequest -> LM.Identity -> Either String Int
operandLabel req key = do
  unless (key `elem` mrInventory req)
    (Left (family ++ " handler operand is not covered by the request inventory"))
  case [row | row <- mrBindings req, mbId row == key] of
    [row] -> do
      unless (mbKind row == LM.KindFunction)
        (Left (family ++ " handler operand placement is not a function"))
      case mbLabel row of
        Just l | 0 <= l && l <= 2147483647 -> case mbArity row of
          Just a | a >= 1 -> case mbResultReps row of
            Just ["lifted"] -> Right (fromInteger l)
            _ -> Left (family ++ " handler operand result is not lifted")
          _ -> Left (family ++ " handler operand has no positive formal arity")
        _ -> Left (family ++ " handler operand has no valid label")
    [] -> Left (family ++ " handler request has no operand placement row")
    _ -> Left (family ++ " handler request has duplicate operand placement rows")

-- ------------------------------------------------- direct-app spine

-- | Recognize a direct-application sat entry: the sibling single-sat
-- @catchSTM#@ shape whose sat body is the direct worker application
-- (never a case on the applied worker result — that family stays
-- owned by 'ModuleStmSatActionLower').
directAppShape :: AstDoc -> LM.Identity -> Bool
directAppShape doc wanted =
  either (const False) (const True) (directAppDiagnosis doc wanted)

-- | Total recognition over 'directAppDiagnosis'.
directAppFacts :: AstDoc -> LM.Identity -> Maybe (CatchStmAppShape, AstIdent)
directAppFacts doc wanted =
  either (const Nothing) Just (directAppDiagnosis doc wanted)

-- | Diagnose one identity against the direct-application family:
-- 'Right' carries the sibling application shape plus the applied
-- worker ident; 'Left' names the first source deviation. Case-body
-- sats refuse here with a precise message (never silently claimed).
directAppDiagnosis :: AstDoc -> LM.Identity -> Either String (CatchStmAppShape, AstIdent)
directAppDiagnosis doc wanted = do
  shape <- catchStmAppDiagnosis doc wanted
  satIdent <- case csaSats shape of
    [one] -> Right one
    _ -> Left (family ++ " family does not bind exactly one sat action")
  satFormal <- satVoidFormal doc wanted satIdent
  satBind <- satLetBind doc wanted satIdent
  (workerFun, _, _) <- checkSatDirectApp shape satFormal satBind
  Right (shape, workerFun)

-- ------------------------------------------------- sat action lowering

-- | Re-derive the exact source proof and all request placement metadata
-- exactly like the sibling entry lowering, then emit the complete
-- direct-application sat action method: the @TVar@ bank read with the
-- fiber retained for the three-operand write, the exact
-- @Stm.writeTVar@ effect through the module @statics@ window, then
-- the canonical CAF tail of the source-proven raise CAF through its
-- Loader-registered static cell plus the status return. The method
-- reads no @infos@ window and writes no @Fiber.next@: the only table
-- is @statics@ (written value plus raise CAF cell).
--
-- ADR 0018 counts the single erased @VOID@ formal: the declared formal
-- arity is 1 while the physical incoming lanes are the capture
-- environment (@actionW@ words, @actionR@ refs) from the same capture
-- plan the entry uses.
lowerCatchStmSatDirectAppMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchStmSatDirectAppMethod doc req alt = do
  unless (isPlainAlt alt)
    (Left (family ++ " application alternative is not a plain body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- catchStmAppDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  satIdent <- case csaSats shape of
    [one] -> Right one
    _ -> Left (family ++ " family does not bind exactly one sat action")
  unless (csaChild shape == satIdent)
    (Left (family ++ " child is not the single sat action"))
  handlerKey <- case satHandlerRef shape of
    Just key -> Right key
    Nothing -> Left (family ++ " handler is not an owned global (sat-handler capture is owed)")
  formals <- entryClosureFormals doc (rbaIdent alt)
  let spells = map formalSpell formals
  unless (rbaKind alt == Function && rbaArity alt == length formals
      && rbaArgSpells alt == spells
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == [handlerKey]
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  satFormal <- satVoidFormal doc (rbaIdent alt) satIdent
  capture <- case satCapturePlan formals (SchedSat satIdent (csaCaptures shape) satFormal) of
    Right cap -> Right cap
    Left why -> Left (family ++ " capture disagrees with source: " ++ why)
  -- The sibling action owns the private @Function@ row at @L+1@
  -- (derived from 'satPrivateInfo' exactly as the scheduling
  -- @schedPrivateRows@ do); the entry only reads that module-table
  -- slot through its @loadInfo@ prefixes and must not double-file the
  -- row in its own infos, or the module uniqueness gate trips once
  -- the sibling method lands. The arity is still proven here so a
  -- degenerate capture plan refuses at the action.
  let (actionName, actionArity, actionW, actionR) = satPrivateInfo capture
  unless (actionArity == 1)
    (Left (family ++ " action arity disagrees with source"))
  handlerLabel <- operandLabel req handlerKey
  unless (toInteger label + 1 <= 2147483647)
    (Left (family ++ " private placement exceeds Info-index bounds"))
  let actionLabel = label + 1
  unless (handlerLabel /= actionLabel)
    (Left (family ++ " handler label collides with the sat private placement"))
  entryRow <- case [row | row <- mrBindings req, mbId row == csaEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkActionEntry alt spells handlerKey entryRow
  satBind <- satLetBind doc (rbaIdent alt) satIdent
  (workerFun, tvArg, tokArg) <- checkSatDirectApp shape satFormal satBind
  workerKey <- case bindingIdentity workerFun of
    Just key -> Right key
    Nothing -> Left (family ++ " sat applied worker is not a top-level value")
  workerShape <- case stmWriteSeqDiagnosis doc workerKey of
    Right proven -> Right proven
    Left why -> Left (family ++ " applied worker is not a proven closed write-then-raise worker: " ++ why)
  unless (isVoidToken (binderIdent satFormal) tokArg)
    (Left (family ++ " sat application token is not the void token"))
  let formalBankW = [binderIdent b | b <- formals, binderReps b == [AstRep "int"]]
  unless (tvArg `notElem` formalBankW)
    (Left (family ++ " tv target rides the word bank; a word-lane TVar has no object to write"))
  tvRefIdx <- case listIndex tvArg (satFreeR capture) 0 of
    Just idx -> Right idx
    Nothing -> Left (family ++ " tv target does not ride the reference capture environment")
  valueSlot <- conStaticSlot family req (swsValue workerShape)
  cafSlot <- case
    [(slot, LM.staticEntryKind entry) | (slot, entry) <- zip [0..] (mrStatics req)
      , LM.staticEntryId entry == swsTarget workerShape] of
    [(slot, "caf")] -> Right slot
    [(_, kind)] -> Left (family ++ " raise target static row is not a CAF cell: " ++ kind)
    [] -> Left (family ++ " raise target has no static CAF cell row")
    _ -> Left (family ++ " raise target static CAF cell rows are ambiguous")
  let owner = ownerOf doc
      info = MethodInfo actionLabel Function actionName 1 actionW actionR 0 0 False
      (writeOwner, writeName, writeDesc) = writeTVarTriple
      (applyOwner, applyName, applyDesc) = applyTriple
      code = [FLabel ("b" ++ show actionLabel)]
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
    (csaEntry shape)
    owner
    ("b" ++ show actionLabel) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)
  where
    checkActionEntry alt_ spells_ handlerKey_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just (toInteger (length spells_)) && mbArgReps row == Just spells_
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [handlerKey_] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == spells_
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- | Validate the sat closure header field-for-field: reentrant, the
-- proven capture list, exactly the proven void formal, lifted result
-- with no dead-end marker, and return the direct worker application
-- spine (applied callee plus the tv and token operands). Case-body
-- sats refuse with a precise message: they belong to the
-- case-analysis family, never to this lane.
checkSatDirectApp :: CatchStmAppShape -> AstBinder -> AstBind -> Either String (AstIdent, AstIdent, AstIdent)
checkSatDirectApp shape satFormal (AstBind binder satRhs) = case satRhs of
  AstConRhs _ _ _ _ -> Left (family ++ " sat is not a closure")
  AstClosure update _ free args body typeReps deadEnd -> do
    unless (update == "reentrant")
      (Left (family ++ " sat is not reentrant"))
    unless (free == csaCaptures shape)
      (Left (family ++ " sat captures disagree with the proven shape"))
    unless (binderReps binder == [AstRep "lifted"])
      (Left (family ++ " sat binder is not lifted"))
    case args of
      [formal]
        | binderIdent formal == binderIdent satFormal -> Right ()
        | otherwise -> Left (family ++ " sat formal disagrees with the proven shape")
      _ -> Left (family ++ " sat does not take exactly one erased void formal")
    unless (typeReps == Just [AstRep "lifted"])
      (Left (family ++ " sat result is not lifted"))
    unless (deadEnd == Nothing)
      (Left (family ++ " sat entry carries a dead-end marker"))
    case body of
      AstApp workerFun [AstVar tvArg, AstVar tokArg] ->
        Right (workerFun, tvArg, tokArg)
      AstApp _ _ ->
        Left (family ++ " sat application does not take exactly the tv and void operands")
      _ -> Left (family ++ " sat body is not the direct worker application (case-body sats belong to the case-analysis family)")

-- | Assembly re-derivation: re-lower the bound entry through the
-- direct-application action lowering and demand exact method
-- equality, so caller-supplied methods can never slip in uncompared.
checkStmSatDirectAppJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkStmSatDirectAppJoin doc req alt supplied = do
  fresh <- lowerCatchStmSatDirectAppMethod doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied method disagrees with the re-derived method"))

-- | The proposed STM admissions this spine emits: none. The action
-- enters no new triple (@Stm.writeTVar@, @Apply.applyVoid@,
-- @TVar@ checkcast are all admitted), so the validator needs no new
-- admission.
proposedStmSatDirectAppAdmissions :: [(String, String, String)]
proposedStmSatDirectAppAdmissions = []
