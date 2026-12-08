-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the @catchSTM#@ sat ACTION method.
--
-- The sibling entry lowering ('ModuleStmAppLower.lowerCatchStmSatMethod')
-- mints the entry method (bind the free TVar, capture the sat child
-- through the EXISTING capture interface, push the frame, enter the
-- child). This module mints the SIBLING method under the shared entry
-- binding: the action at @entryLabel+1@ that replays the SOURCE-PROVEN
-- bounded closed write-then-@Int@-literal worker, then boxes via the
-- EXISTING @Con.W1@ allocation fragment. No new RTS factory, no generic
-- call API. Value results ride @Fiber.w[0]@ as signed64 with dispatcher
-- status @Abi.RETURN@ (2). Explicit-stack discipline. Exact platform
-- @GHC9.14@\/@base4.22@\/@JSTG2.2draft@\/@RTS0.4draft@\/@Java25@\/
-- @macOSarm64@.
--
-- Re-derivation contract: the entry is re-derived from the alt exactly
-- like the sibling entry lowering (same shape diagnosis via
-- 'ModuleStmApp.catchStmAppDiagnosis', same single-sat gate, same
-- placement\/hash\/alt agreement gates, same capture plan, same private
-- info naming). The method mints name @"b"++show actionLabel@ with
-- @actionLabel = entry label + 1@, @MethodInfo (actionLabel, Function,
-- actionName, 1, actionW, actionR, 0, 0, False)@ where
-- @(actionName, 1, actionW, actionR)@ comes from
-- 'ModuleSchedSat.satPrivateInfo' on the same capture plan the entry
-- uses, and @fmBinding@ is the entry ident (shared with the entry
-- method; the collection join expects both methods under one binding).
-- Max locals 4 (slots: 0 module, 1 fiber, 2 word payload, 3 boxed
-- object).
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
-- sibling entry lowering; the written operand is the independently
-- chosen lifted con-static, never required to be @I#@).
-- (c) @[FInvokeStatic Stm.writeTVar (Fiber,TVar,Object)V]@ with the
-- fiber retained across the bank read (getfield consumes its
-- receiver, so the call needs its own @FLoadRef 1@ ahead of the
-- @r@-bank window).
-- (d) Independent signed64 literal straight into the word slot:
-- @[FLdcLong payload, FStoreWord wordSlot]@. The payload comes from
-- proving the OWNED WORKER (the sat body's applied callee, a
-- top-level binding) with the existing worker-spine shape proof (the
-- same write-value worker proof the write-value family uses:
-- scrutinee @writeTVar#@, single binderless @(##)@ alternative, inline
-- @MkSolo#@ literal). No @w[0]@ roundtrip: the boxed lifted result
-- belongs in @r[0]@, and a dead word publish would only widen the
-- window. Foreign, suspending, raising and UPDATE-dependent workers
-- refuse with a precise message (only the closed write-then-literal
-- spine admits).
-- (e) Box the payload into the source-declared single-int constructor
-- with the EXISTING @Con.W1@ fragment
-- ('ModuleIntConstructorLetLower.emitIntConstructorAllocation' pattern):
-- @[FNew Con$W1, FDup, FLoadRef 0, FGetField owner cons, FLdcInt conIdx,
-- FArrayLoad, FLoadWord wordSlot, FInvokeSpecial Con$W1 \<init\>
-- (Info,J)V, FLoadRef 1, FLdcLong 16, FInvokeStatic AllocationCharge
-- chargeAfterSuccess (Fiber,J)V, FStoreRef refSlot, FLoadRef 1,
-- FGetField Fiber r, FLdcInt 0, FLoadRef refSlot, FArrayStore]@.
-- @conIdx@ is the index of the constructor @Info@ in the request
-- constructors table, derived from the sat body's declared single-int
-- constructor ident (never hardcoded names or tags). The @MkSolo#@
-- tuple itself erases: the lifted result IS the boxed object in
-- @r[0]@.
-- (f) @[FLdcInt 2, FIReturn]@ (@Abi.RETURN@, never the payload as the
-- status).
--
-- The sat body shape proof (local sat closure applying the owned worker,
-- case on @MkSolo#@ binding the int, @I#@ wrap, @MkSolo#@ wrap) is
-- validated field-for-field before minting; any deviation refuses with
-- a precise message.
--
-- Fail-closed lanes (never minted here): non-sat entries, multi-sat
-- families, sat-handlers, tv targets outside the reference capture lane,
-- and every worker outside the closed write-then-literal spine.
module ModuleStmSatActionLower
  ( lowerCatchStmSatActionMethod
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
  , AstExpr (AstApp, AstCase, AstCon, AstLet)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt)
  , AstConstructor (AstConstructor)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity)
  , astConstructors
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
  ( StmWriteValueShape (swvPayload, swvValue)
  , conStaticSlot
  , isVoidToken
  , stmWriteValueDiagnosis
  )

family :: String
family = "stm catchSTM# sat action"

-- | The exact @Stm.writeTVar@ triple the write-value tail uses
-- (verified @Stm.java@ line 44; admitted by the shared validator).
writeTVarTriple :: (String, String, String)
writeTVarTriple = ("ghcjvm.rts.Stm", "writeTVar", "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V")

-- | The exact @Con$W1@ constructor triple the existing @Con.W1@
-- allocation fragment uses (@Con.java@: @W1(Info, long)@).
conInitTriple :: (String, String, String)
conInitTriple = ("ghcjvm.rts.Con$W1", "<init>", "(Lghcjvm/rts/Info;J)V")

-- | The exact post-construction charge triple the existing @Con.W1@
-- allocation fragment uses (pinned two-word logical size: 16 B).
chargeTriple :: (String, String, String)
chargeTriple = ("ghcjvm.rts.AllocationCharge", "chargeAfterSuccess", "(Lghcjvm/rts/Fiber;J)V")

-- | The unboxed-tuple result constructor the sat case scrutinizes
-- (same source spelling the worker proof pins).
mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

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

-- | A qualified constructor identity (the sat body's declared
-- single-int constructor must name a real table identity).
toConIdentity :: AstIdent -> Maybe LM.Identity
toConIdentity (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
toConIdentity _ = Nothing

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

-- ------------------------------------------------- sat action lowering

-- | Re-derive the exact source proof and all request placement metadata
-- exactly like the sibling entry lowering, then emit the complete sat
-- action method: the @TVar@ bank read with the fiber retained for the
-- three-operand write, the exact @Stm.writeTVar@ effect through the
-- module @statics@ window, the independent signed64 literal straight
-- into the word slot, the payload boxed into the source-declared
-- single-int constructor through the existing @Con.W1@ fragment with
-- the @r[0]@ root store, and the dispatcher status @Abi.RETURN@ (2)
-- return. The method reads no @infos@ window and writes no
-- @Fiber.next@: the only tables are @statics@ (written value) and
-- @cons@ (box target).
--
-- ADR 0018 counts the single erased @VOID@ formal: the declared formal
-- arity is 1 while the physical incoming lanes are the capture
-- environment (@actionW@ words, @actionR@ refs) from the same capture
-- plan the entry uses.
lowerCatchStmSatActionMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerCatchStmSatActionMethod doc req alt = do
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
  (workerFun, tvArg, tokArg) <- checkSatHeader shape satFormal satBind
  conIdent <- checkSatBody satBind
  workerKey <- case bindingIdentity workerFun of
    Just key -> Right key
    Nothing -> Left (family ++ " sat applied worker is not a top-level value")
  workerShape <- case stmWriteValueDiagnosis doc workerKey of
    Right proven -> Right proven
    Left why -> Left (family ++ " applied worker is not a proven closed write-then-literal worker: " ++ why)
  unless (isVoidToken (binderIdent satFormal) tokArg)
    (Left (family ++ " sat application token is not the void token"))
  let formalBankW = [binderIdent b | b <- formals, binderReps b == [AstRep "int"]]
  unless (tvArg `notElem` formalBankW)
    (Left (family ++ " tv target rides the word bank; a word-lane TVar has no object to write"))
  tvRefIdx <- case listIndex tvArg (satFreeR capture) 0 of
    Just idx -> Right idx
    Nothing -> Left (family ++ " tv target does not ride the reference capture environment")
  valueSlot <- conStaticSlot family req (swvValue workerShape)
  conKey <- case toConIdentity conIdent of
    Just key -> Right key
    Nothing -> Left (family ++ " sat wrap constructor is not a top-level constructor identity")
  checkSingleIntSource doc conIdent
  conIdx <- checkConstructorRow req conKey
  let payload = swvPayload workerShape
      owner = ownerOf doc
      info = MethodInfo actionLabel Function actionName 1 actionW actionR 0 0 False
      (writeOwner, writeName, writeDesc) = writeTVarTriple
      (conOwner, conInit, conDesc) = conInitTriple
      (chargeOwner, chargeName, chargeDesc) = chargeTriple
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
           , FLdcLong payload
           , FStoreWord 2
           , FNew "ghcjvm.rts.Con$W1"
           , FDup
           , FLoadRef 0
           , FGetField owner "cons" "[Lghcjvm/rts/Info;"
           , FLdcInt conIdx
           , FArrayLoad
           , FLoadWord 2
           , FInvokeSpecial conOwner conInit conDesc
           , FLoadRef 1
           , FLdcLong 16
           , FInvokeStatic chargeOwner chargeName chargeDesc
           , FStoreRef 3
           , FLoadRef 1
           , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0
           , FLoadRef 3
           , FArrayStore
           , FLdcInt 2
           , FIReturn
           ]
  Right (FinishedMethod
    (csaEntry shape)
    owner
    ("b" ++ show actionLabel) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 4 [info] code)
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
-- with no dead-end marker, and return the worker application spine
-- (applied callee plus the tv and token operands).
checkSatHeader :: CatchStmAppShape -> AstBinder -> AstBind -> Either String (AstIdent, AstIdent, AstIdent)
checkSatHeader shape satFormal (AstBind binder satRhs) = case satRhs of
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
      AstCase (AstApp workerFun [AstVar tvArg, AstVar tokArg]) _ _ _ ->
        Right (workerFun, tvArg, tokArg)
      AstCase (AstApp _ _) _ _ _ ->
        Left (family ++ " sat application does not take exactly the tv and void operands")
      AstCase _ _ _ _ ->
        Left (family ++ " sat scrutinee is not the exact direct worker application")
      _ -> Left (family ++ " sat body is not a case on the applied worker result")

-- | Validate the sat case body field-for-field: case on the applied
-- worker result scrutinizing @MkSolo#@ with one int binder, whose
-- right-hand side wraps the cased int in the declared single-int
-- constructor and returns the @MkSolo#@ tuple. Returns the declared
-- constructor ident the @cons@ index derives from.
checkSatBody :: AstBind -> Either String AstIdent
checkSatBody (AstBind _ satRhs) = case satRhs of
  AstConRhs _ _ _ _ -> Left (family ++ " sat is not a closure")
  AstClosure _ _ _ _ body _ _ -> case body of
    AstCase _ caseBinder (MultiAlt 1) [AstAlt (DataAlt altCon) [wwBinder] rhs] -> do
      unless (binderReps caseBinder == [AstRep "int"] && validLocal (binderIdent caseBinder))
        (Left (family ++ " sat case binder is not one int binder"))
      unless (altCon == mkSoloCon)
        (Left (family ++ " sat alternative does not case on the MkSolo# result"))
      unless (binderReps wwBinder == [AstRep "int"] && validLocal (binderIdent wwBinder))
        (Left (family ++ " sat result binder is not one int"))
      case rhs of
        AstLet False [AstBind wrapBinder (AstConRhs _ conIdent [AstVar wwArg] _)] (AstCon wrapCon [AstVar wrapArg] []) -> do
          unless (wwArg == binderIdent wwBinder)
            (Left (family ++ " sat wrap does not wrap the cased int"))
          unless (binderReps wrapBinder == [AstRep "lifted"] && validLocal (binderIdent wrapBinder))
            (Left (family ++ " sat wrap binder is not one lifted local"))
          unless (wrapCon == mkSoloCon)
            (Left (family ++ " sat boxed result is not the MkSolo# wrap of the single-int value"))
          unless (wrapArg == binderIdent wrapBinder)
            (Left (family ++ " sat boxed result does not wrap the single-int value"))
          Right conIdent
        AstLet _ _ _ ->
          Left (family ++ " sat result is not one constructor wrap")
        _ -> Left (family ++ " sat result is not one constructor wrap")
    AstCase _ _ _ _ ->
      Left (family ++ " sat body does not bind exactly one int result")
    _ -> Left (family ++ " sat body is not a case on the applied worker result")

-- | A local @v@-namespace identity with no module qualification.
validLocal :: AstIdent -> Bool
validLocal ident = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && maybe True (\n -> n >= 0 && n <= 2147483647) ordinal
  _ -> False

-- | The declared constructor must be source-declared with exactly one
-- @INT@ field: one matching document constructor row of arity 1 with a
-- @FieldReps [int]@ layout. Tags are never constrained here.
checkSingleIntSource :: AstDoc -> AstIdent -> Either String ()
checkSingleIntSource doc conIdent =
  case [() | AstConstructor decl _ _ arity layout <- astConstructors doc
           , decl == conIdent, arity == 1, layout == FieldReps [AstRep "int"]] of
    [_] -> Right ()
    [] -> Left (family ++ " sat wrap constructor is not a source-declared single-int constructor")
    _ -> Left (family ++ " sat wrap constructor declaration is ambiguous")

-- | Resolve the declared constructor ident against the request
-- constructors table: exactly one row by full identity, whose field
-- layout agrees with the source single-int declaration. The index is
-- the @cons@ window operand, derived from the body's ident and never
-- from a hardcoded name or tag.
checkConstructorRow :: ModuleRequest -> LM.Identity -> Either String Int
checkConstructorRow req conKey =
  case [ix | (ix, row) <- zip [0..] (mrConstructors req), LM.ctorId row == conKey] of
    [ix] -> do
      unless (ix <= 2147483647)
        (Left (family ++ " sat constructor index exceeds the FinishedMethod int operand range"))
      case take 1 (drop ix (mrConstructors req)) of
        [row] -> do
          unless (LM.ctorFieldReps row == ["int"])
            (Left (family ++ " request constructor row disagrees with the source single-int declaration"))
          Right ix
        _ -> Left (family ++ " request constructor row disagrees with the source single-int declaration")
    [] -> Left (family ++ " request constructor table lacks the sat body constructor identity")
    _ -> Left (family ++ " request constructor table duplicates the sat body constructor identity")
