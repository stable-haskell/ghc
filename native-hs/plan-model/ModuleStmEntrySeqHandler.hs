-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Discard-handler STM spine for @discardHandler@ in the captured
-- @CatchStmEntry@ frontend output.
--
-- SOURCE ONLY: this module recognizes the exact 'Jstg.Ast' shape and
-- mints complete methods through the EXISTING native scheduling\/case\/
-- capture machinery. It performs no producer\/collection\/envelope\/
-- validator edits (see the seam proposal below, which the parent
-- applies), never invents RTS APIs, and never weakens an existing
-- refusal.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@, @-O1@
-- worker\/wrapper split):
--
-- @
-- discardHandler ds void = case ds of
--   I# ww -> case $wdiscardHandler ww void of
--     MkSolo# ww2 -> let sat = I# ww2 in MkSolo# sat
-- @
--
-- * the entry is a lifted reentrant closure of exactly two formals (a
--   lifted box formal plus one erased void formal), with lifted result
--   and no dead-end marker, closing over nothing;
-- * the body is an @alg Int@ case whose scrutinee is the direct
--   application of the @ds@ formal to no arguments, binding the int
--   word through the @I#@ alternative;
-- * the alternative body is a multi arity-1 case whose scrutinee is
--   the direct application of the owned worker @$wdiscardHandler@ to
--   the unboxed word plus the void token, binding the delivered word
--   through the @MkSolo#@ alternative;
-- * the alternative body binds one sat let (@I#@ over the delivered
--   word, constructor right-hand side) and ends in the direct
--   @MkSolo#@ application over the sat variable;
-- * the owned worker (@$wdiscardHandler@) is a non-recursive
--   top-level closure of exactly (@ww:int@, @void@) whose body is the
--   direct @MkSolo#@ wrap (already claimed by the wordForward lane;
--   this lane needs only its identity and @infos@ placement).
--
-- The Main classifier rule for run continuations matches the same
-- OUTER shape (two formals, outer case on the applied lifted formal,
-- a global app inside), and Main lowering currently owes on it. This
-- lane preempts Main by requiring the inner direct worker-application
-- case plus the sat @I#@ rebox let plus the @MkSolo#@ terminal, which
-- Main's real sat-let rebox tails lack: Main's inner scrutinee
-- applies @$wrun*@ to @[void#, (##)]@, never to the unboxed word.
-- The parent wires this lane's guards BEFORE the Main guards, so
-- order plus family keeps both sides.
--
-- Lifted\/unlifted discipline: the entry binder is declared lifted
-- and the entry result rides the lifted lane. The declared formal
-- arity is 2 (@["lifted","void"]@, ADR0018 counts the erased @VOID@
-- token) while the entry method takes 0W1R (the box rides @Fiber.r[0]@
-- into the entry) and the resume takes 0W1R staged plus the delivered
-- word with 0W0R saved.
--
-- Explicit-stack discipline: no live Haskell value waits out an RTS
-- enter call in a Java local, and no lifted box is ever unboxed before
-- the source case forces it. The entry method reserves, installs the
-- force resume point, stages the incoming lifted box in @Fiber.r[0]@
-- and ENTERs it: the dispatcher evaluates the (possibly thunk-valued)
-- exception to WHNF and runs the force resume with the forced box in
-- @r[0]@. The force resume pops the ENTER marker, unboxes the WHNF box
-- (checkcast plus payload into a word local — sound only after the
-- force), builds the worker @Pap@ (through the existing
-- 'satCaptureOps' cloning constructor with an empty environment),
-- reserves, installs the result resume point, and Pap-enters the
-- worker with the unwrapped word then the void token through the
-- generic @Apply@ sequence. On normal return the result resume
-- reboxes the delivered word. The box itself never waits in a local
-- across a safe point, and the entry never checkcasts.
--
-- Method set: exactly three methods under the shared entry binding,
-- the entry (@b\<E\>@, @Function@) plus the force resume (@b\<F\>@
-- with @F = E+1@, @ReturnPoint@, one incoming ref, zero saved) plus
-- the word-result resume (@b\<R\>@ with @R = E+2@, @ReturnPoint@, one
-- incoming word, zero saved refs). The collection join expects all
-- three methods under the one binding through
-- 'checkStmEntrySeqHandlerJoin'.
module ModuleStmEntrySeqHandler
  ( HandlerShape (..)
  , handlerShape
  , handlerFacts
  , handlerDiagnosis
  , handlerResumes
  , handlerMethodInfos
  , handlerResumeInfos
  , handlerOperandRefs
  , lowerStmEntrySeqHandlerEntry
  , lowerStmEntrySeqHandlerForce
  , lowerStmEntrySeqHandlerResume
  , lowerStmEntrySeqHandlerMethods
  , checkStmEntrySeqHandlerJoin
  , proposedStmEntrySeqHandlerAdmissions
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (..)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt, AlgAlt)
  , AstConstructor (AstConstructor)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astConstructors
  , astItems
  , astModule
  , astTycons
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
import ModuleSchedSat
  ( SatCapture (SatCapture)
  , SatCaptureSite (SatCaptureSite)
  , satCaptureOps
  )

family :: String
family = "stm entry-seq handler"

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted void operand. Same spelling
-- the sibling STM lanes pin.
voidGlobal :: AstIdent
voidGlobal =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | The unboxed-tuple result constructor every single-value case in
-- this family scrutinizes (same spelling the sibling sat-action
-- lowering pins).
mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

-- | The source-declared single-int constructor the outer case unboxes
-- and the sat let reboxes.
iHashCon :: AstIdent
iHashCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

-- | The @Int@ tycon the outer algebraic case pins.
intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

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

-- | An erased local void formal: a local @v@-namespace binder with no
-- representations.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | A lifted box formal: a local @v@-namespace binder carrying exactly
-- the lifted representation, under any name.
isLiftedFormal :: AstBinder -> Bool
isLiftedFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"]
      && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | An int word formal: a local @v@-namespace binder carrying exactly
-- the int representation, under any name.
isIntWordFormal :: AstBinder -> Bool
isIntWordFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "int"]
      && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | A local @v@-namespace identity with no module qualification.
validLocal :: AstIdent -> Bool
validLocal ident = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | The void token at a site inside the entry scope: the erased
-- global @void#@ or the entry's own erased void formal.
isEntryVoid :: AstIdent -> AstBinder -> Bool
isEntryVoid tok entryFormal =
  tok == voidGlobal || tok == binderIdent entryFormal

-- ------------------------------------------------- spine shape proof

-- | Facts for one discard-handler spine: the entry, the owned worker
-- applied directly in the inner case scrutinee, the delivered int
-- bound by the inner case, and the shared single-int box constructor.
data HandlerShape = HandlerShape
  { hsEntry :: LM.Identity
  , hsWorker :: AstIdent
  , hsWorkerKey :: LM.Identity
  , hsInt :: AstIdent
  , hsBoxCon :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a discard-handler spine by its full inventory identity.
-- Generated names play no role.
handlerShape :: AstDoc -> LM.Identity -> Bool
handlerShape doc wanted =
  either (const False) (const True) (handlerDiagnosis doc wanted)

-- | Total recognition over 'handlerDiagnosis'.
handlerFacts :: AstDoc -> LM.Identity -> Maybe HandlerShape
handlerFacts doc wanted =
  either (const Nothing) Just (handlerDiagnosis doc wanted)

-- | Diagnose one identity against the discard-handler family: 'Right'
-- carries the entry, worker, binder and constructor facts; 'Left'
-- names the first source deviation.
handlerDiagnosis :: AstDoc -> LM.Identity -> Either String HandlerShape
handlerDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " entry identity is outside the source module inventory"))
  (binder, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " entry is not a closure")
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left (family ++ " entry is not a reentrant closure"))
      unless (binderReps binder == [AstRep "lifted"])
        (Left (family ++ " entry binder is not lifted"))
      (dsFormal, voidFormal) <- case args of
        [first, second]
          | isLiftedFormal first && isVoidFormal second -> Right (first, second)
          | otherwise -> Left (family ++ " formals are not one lifted box plus one erased void token")
        _ -> Left (family ++ " formals are not one lifted box plus one erased void token")
      unless (typeReps == Just [AstRep "lifted"])
        (Left (family ++ " entry result is not lifted"))
      unless (deadEnd == Nothing)
        (Left (family ++ " entry carries a dead-end marker"))
      unless (free == [])
        (Left (family ++ " entry closes over a free variable"))
      (_wwBind, workerIdent, workerKey, ww2Bind, boxCon) <-
        checkOuterCase doc body dsFormal voidFormal
      checkWorker doc workerIdent
      Right (HandlerShape wanted workerIdent workerKey (binderIdent ww2Bind) boxCon)

-- | The outer unbox case: the scrutinee is the direct application of
-- the @ds@ formal to no arguments through the @alg Int@ case binding
-- the int word through the single @I#@ alternative, whose body is the
-- inner worker case.
checkOuterCase :: AstDoc -> AstExpr -> AstBinder -> AstBinder
  -> Either String (AstBinder, AstIdent, LM.Identity, AstBinder, AstIdent)
checkOuterCase doc body dsFormal voidFormal = case body of
  AstCase (AstApp dsFun dsArgs) outerBinder altType alts -> do
    unless (dsFun == binderIdent dsFormal && null dsArgs)
      (Left (family ++ " outer scrutinee is not the bare ds application"))
    unless (binderReps outerBinder == [AstRep "lifted"] && validLocal (binderIdent outerBinder))
      (Left (family ++ " outer case binder is not one lifted local"))
    case altType of
      AlgAlt algTy | algTy == intTycon -> Right ()
      _ -> Left (family ++ " outer case is not the Int case")
    (wwBind, inner) <- case alts of
      [AstAlt (DataAlt altC) [ww] cont]
        | altC == iHashCon -> Right (ww, cont)
        | otherwise -> Left (family ++ " outer alternative does not case on I#")
      _ -> Left (family ++ " outer case does not bind exactly one I# alternative")
    unless (binderReps wwBind == [AstRep "int"] && validLocal (binderIdent wwBind))
      (Left (family ++ " outer int binder is not one int local"))
    case [() | AstConstructor decl _ _ 1 (FieldReps [AstRep "int"]) <- astConstructors doc
            , decl == iHashCon] of
      [_] -> Right ()
      _ -> Left (family ++ " outer unbox constructor is not a source-declared single-int constructor")
    checkInnerCase doc inner wwBind voidFormal
  AstCase _ _ _ _ ->
    Left (family ++ " outer scrutinee is not the applied lifted formal")
  _ -> Left (family ++ " entry body is not the outer unbox case")

-- | The inner worker case: the scrutinee applies the owned worker
-- directly to the unboxed word plus the single erased void token,
-- binding the delivered word through the @MkSolo#@ alternative. The
-- alternative body reboxes through one non-recursive sat let and ends
-- in the @MkSolo#@ terminal. Main's run-continuation tails fail the
-- word-passing gate below: their inner scrutinee applies @$wrun*@ to
-- @[void#, (##)]@, never to the unboxed word.
checkInnerCase :: AstDoc -> AstExpr -> AstBinder -> AstBinder
  -> Either String (AstBinder, AstIdent, LM.Identity, AstBinder, AstIdent)
checkInnerCase doc inner wwBind voidFormal = case inner of
  AstCase (AstApp workerFun workerArgs) innerBinder altType alts -> do
    (wwUse, voidUse) <- case workerArgs of
      [AstVar first, AstVar second] -> Right (first, second)
      _ -> Left (family ++ " inner worker application is not the word-plus-void application")
    unless (wwUse == binderIdent wwBind)
      (Left (family ++ " inner worker application does not pass the unboxed word"))
    unless (isEntryVoid voidUse voidFormal)
      (Left (family ++ " inner void token is not the erased void token"))
    unless (binderReps innerBinder == [AstRep "int"] && validLocal (binderIdent innerBinder))
      (Left (family ++ " inner case binder is not one int local"))
    (ww2Bind, cont) <- case (altType, alts) of
      (MultiAlt 1, [AstAlt (DataAlt altC) [ww2] rest])
        | altC == mkSoloCon -> Right (ww2, rest)
        | otherwise -> Left (family ++ " inner alternative does not case on MkSolo#")
      _ -> Left (family ++ " inner case does not bind exactly one MkSolo alternative")
    unless (binderReps ww2Bind == [AstRep "int"] && validLocal (binderIdent ww2Bind))
      (Left (family ++ " inner int binder is not one int local"))
    workerKey <- case bindingIdentity workerFun of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " worker is outside the source module"))
        Right key
      Nothing -> Left (family ++ " worker is not an owned top-level value")
    boxCon <- case cont of
      AstLet False [AstBind satBinder satRhs] terminal -> do
        con <- checkHandlerBox doc ww2Bind satBinder satRhs
        checkTerminal terminal satBinder
        Right con
      AstLet False _ _ ->
        Left (family ++ " sat rebox let does not bind exactly one box")
      AstLet True _ _ ->
        Left (family ++ " sat rebox group is recursive")
      AstLetNoEscape _ _ _ ->
        Left (family ++ " inner alternative body is not the sat rebox let")
      _ -> Left (family ++ " inner alternative body is not the sat rebox let")
    Right (wwBind, workerFun, workerKey, ww2Bind, boxCon)
  AstCase _ _ _ _ ->
    Left (family ++ " inner scrutinee is not the worker application")
  _ -> Left (family ++ " outer alternative body is not the inner worker case")

-- | The rebox: one non-recursive constructor right-hand side building
-- the source-declared single-int constructor over the delivered int
-- binder itself, never a stale binder.
checkHandlerBox :: AstDoc -> AstBinder -> AstBinder -> AstRhs -> Either String AstIdent
checkHandlerBox doc ww2Bind satBinder satRhs = do
  unless (binderReps satBinder == [AstRep "lifted"] && validLocal (binderIdent satBinder))
    (Left (family ++ " sat box binder is not one lifted local"))
  case satRhs of
    AstConRhs _ con [AstVar intUse] _
      | intUse == binderIdent ww2Bind -> case
          [() | AstConstructor decl _ _ 1 (FieldReps [AstRep "int"]) <- astConstructors doc, decl == con] of
          [_] -> Right con
          _ -> Left (family ++ " sat box constructor is not a source-declared single-int constructor")
      | otherwise -> Left (family ++ " sat box does not wrap the inner int")
    _ -> Left (family ++ " sat box is not a constructor right-hand side")

-- | The terminal: the @MkSolo#@ wrap of the reboxed sat variable
-- itself, never the delivered word or a stale binder.
checkTerminal :: AstExpr -> AstBinder -> Either String ()
checkTerminal term satBinder = case term of
  AstCon termCon [AstVar satUse] _
    | termCon == mkSoloCon, satUse == binderIdent satBinder -> Right ()
  _ -> Left (family ++ " terminal is not the MkSolo wrap of the reboxed int")

-- | The applied worker: an owned non-recursive top-level closure of
-- exactly (@ww:int@, @void@). The worker body itself stays
-- sibling-owned (the direct @MkSolo#@ wrap); the entry only needs its
-- arity and its @infos@ placement.
checkWorker :: AstDoc -> AstIdent -> Either String ()
checkWorker doc worker = do
  key <- case bindingIdentity worker of
    Just key -> Right key
    Nothing -> Left (family ++ " worker is not a top-level value")
  unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
    (Left (family ++ " worker is outside the source module"))
  (_, rhs) <- case lookupTopEntry doc key of
    Right row -> Right row
    Left _ -> Left (family ++ " worker is missing from the source document")
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " worker is not a closure")
    AstClosure update _ _ args _ _ _ -> do
      unless (update == "reentrant")
        (Left (family ++ " worker is not a reentrant closure"))
      case args of
        [wordFormal, voidFormal]
          | isIntWordFormal wordFormal && isVoidFormal voidFormal -> Right ()
          | otherwise -> Left (family ++ " worker does not take exactly one int word plus one erased void formal")
        _ -> Left (family ++ " worker does not take exactly one int word plus one erased void formal")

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

-- | Only the case constructor carries the entry plus its resume
-- claim. The plain, let, lexical, algebraic and lifecycle
-- constructors carry no resume the lowering could install; they
-- refuse here.
isCaseAlt :: RefBodyAlt -> Bool
isCaseAlt RefCaseBodyAlt{} = True
isCaseAlt _ = False

-- | The @infos@ index of the owned worker: a function placement row
-- with a valid label and exactly the word-plus-void source formals.
-- The worker result representation is sibling-owned and never
-- constrains the caller.
workerRowLabel :: ModuleRequest -> LM.Identity -> Either String Int
workerRowLabel req key = do
  unless (key `elem` mrInventory req)
    (Left (family ++ " worker is not covered by the request inventory"))
  case [row | row <- mrBindings req, mbId row == key] of
    [row] -> do
      unless (mbKind row == LM.KindFunction)
        (Left (family ++ " worker placement is not a function"))
      case mbLabel row of
        Just l | 0 <= l && l <= 2147483647 -> case mbArity row of
          Just 2 -> Right (fromInteger l)
          _ -> Left (family ++ " worker placement arity is not the word-plus-void formal pair")
        _ -> Left (family ++ " worker has no valid label")
    [] -> Left (family ++ " request has no worker placement row")
    _ -> Left (family ++ " request has duplicate worker placement rows")

-- ------------------------------------------------- RTS triples

-- | The generic word-argument runtime transfer the handler entry uses
-- to deliver the unwrapped word to the worker @Pap@: @Apply.applyWord@
-- takes the 2-formal @Pap@ plus the word and stages the larger @Pap@
-- in @Fiber.r[0]@ for the void transfer below. (@Apply.java@: Pap or
-- FUNCTION entry through @pap.applyWord@.)
applyWordTriple :: (String, String, String)
applyWordTriple =
  ("ghcjvm.rts.Apply", "applyWord"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")

-- | The generic void-argument runtime transfer completing the worker
-- entry: @Apply.applyVoid@ takes the word-applied @Pap@ and enters
-- the saturated worker. (@Apply.java@: void-step entry through
-- @pap.applyVoid@, delivering @Abi.CONTINUE@ with @f.next@ set.)
applyVoidTriple :: (String, String, String)
applyVoidTriple =
  ("ghcjvm.rts.Apply", "applyVoid"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")

-- | The proposed STM admissions this spine emits: none. The entry
-- enters a pure worker through the already-admitted generic word and
-- void transfers, and the resume allocates through the request
-- constructor table, so the validator needs no new admission.
proposedStmEntrySeqHandlerAdmissions :: [(String, String, String)]
proposedStmEntrySeqHandlerAdmissions = []

-- ------------------------------------------------- method infos

-- | The resume claims the request carries: the force @CaseResume@
-- at @entryLabel+1@ (the forced lifted box arrives in @r[0]@: one
-- incoming ref, zero saved) plus the word-result @CaseResume@ at
-- @entryLabel+2@ with no incoming refs, no saved refs and one result
-- word (the worker's delivered int in @w[0]@). The collection resume
-- rule derives its rows from these claims exactly like the sibling
-- force and word-call resumes.
handlerResumes :: Integer -> [CaseResume]
handlerResumes entryLabel =
  [ CaseResume (entryLabel + 1) 1 0
  , CaseWordResultResume (entryLabel + 2) 0 0 1
  ]

-- | The entry @Function@ row (declared arity 2: the lifted box plus
-- the erased void token; one incoming ref, nothing else) plus the
-- force resume @ReturnPoint@ row plus the single word-result resume
-- @ReturnPoint@ row the parent files. The resume derivation matches
-- the collection rule for @CaseResume@\/@CaseWordResultResume@ rows
-- byte-for-byte (arity @1@; force: @0W1R@ incoming, @0W0R@ saved;
-- result: @1W0R@ incoming, @0W0R@ saved).
handlerMethodInfos :: Integer -> [MethodInfo]
handlerMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 2 0 1 0 0 False
  , MethodInfo (fromInteger (entryLabel + 1)) ReturnPoint ("b" ++ show (entryLabel + 1)) 1 0 1 0 0 False
  , MethodInfo (fromInteger (entryLabel + 2)) ReturnPoint ("b" ++ show (entryLabel + 2)) 1 1 0 0 0 False
  ]

-- | The sibling-owned resume @ReturnPoint@ row alone (the row the
-- entry method must not double-file, mirroring the sat private-row
-- rule).
handlerResumeInfos :: Integer -> [MethodInfo]
handlerResumeInfos entryLabel = drop 1 (handlerMethodInfos entryLabel)

-- | The operand reference the producer covers: the applied worker
-- alone (the void token is erased and never a reachability edge; the
-- box constructor resolves through the request constructor table,
-- never a static).
handlerOperandRefs :: HandlerShape -> Maybe [LM.Identity]
handlerOperandRefs shape = Just [hsWorkerKey shape]

-- | The document tycon table must uniquely bind the proven box
-- constructor to tag 1 and nothing else, following the sibling
-- constructor-let protocol: the lowering resolves a request-table
-- constructor index, so the source declaration must agree with the
-- full tycon binding, never with a bare constructor name. The check
-- is document-relative (it names the shape's proven constructor), so
-- the pinned production request row and the document proof meet at
-- lowering.
checkHandlerIntTycon :: AstDoc -> HandlerShape -> Either String ()
checkHandlerIntTycon doc shape = do
  let boxCon = hsBoxCon shape
      claims = [(ident_, tags)
        | AstTycon ident_ tags <- astTycons doc
        , boxCon `elem` map fst tags]
  case claims of
    [(_, [(con, 1)])] | con == boxCon -> Right ()
    _ -> Left (family ++ " box tycon does not uniquely bind the box constructor")

-- | The request-table index of the source @I#@ descriptor: the unique
-- row carrying the full @I#@ identity with tag 1 and one @int@
-- field. Anything else — missing, duplicated, conflicting, or
-- misshapen — refuses before any method is minted.
handlerCtorIndex :: ModuleRequest -> Either String Int
handlerCtorIndex req = do
  let want = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing
  case [(index, LM.ctorTag row, LM.ctorFieldReps row)
        | (index, row) <- zip [0..] (mrConstructors req), LM.ctorId row == want] of
    [(index, 1, ["int"])] | index <= 2147483647 -> Right index
    [(_, _, _)] -> Left (family ++ " request I# descriptor disagrees with the source layout")
    [] -> Left (family ++ " request lacks the source I# descriptor")
    _ -> Left (family ++ " request I# descriptor is ambiguous")

-- | The re-derived source proof with all request placement metadata:
-- the shape, the entry, force and result labels, the worker @infos@
-- index and the @I#@ constructor-table index. Every lowering entry
-- point runs this prelude, so a forged alternative refuses before any
-- method is minted.
handlerPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (HandlerShape, Int, Int, Int, Int, Int)
handlerPrelude doc req alt = do
  unless (isCaseAlt alt)
    (Left (family ++ " application alternative is not a case-resume body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- handlerDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  let force = label + 1
      result = label + 2
  unless (toInteger result <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == handlerResumes (toInteger label))
    (Left (family ++ " body alternative resumes disagree with the handler protocol"))
  unless (rbaKind alt == Function && rbaArity alt == 2
      && rbaArgSpells alt == ["lifted", "void"]
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == [hsWorkerKey shape]
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == hsEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkEntryRow alt entryRow shape
  workerLabel <- workerRowLabel req (hsWorkerKey shape)
  unless (workerLabel /= force && workerLabel /= result)
    (Left (family ++ " worker label collides with the resume placement"))
  checkHandlerIntTycon doc shape
  ctorIndex <- handlerCtorIndex req
  Right (shape, label, force, result, workerLabel, ctorIndex)
  where
    checkEntryRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 2 && mbArgReps row == Just ["lifted", "void"]
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [hsWorkerKey shape_] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["lifted", "void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Slot plan, shared by the force method: 0 module, 1 fiber, 2-3
-- the unwrapped int word (a JVM long occupies two locals), 4-6 the
-- @Pap@ env scratch arrays, 7 the worker @Pap@. The entry stages the
-- box in @r[0]@ and needs no word local.
wordSlot, wordsSlot, refsSlot, tagsSlot, actionSlot :: Int
wordSlot = 2
wordsSlot = 4
refsSlot = 5
tagsSlot = 6
actionSlot = 7

-- | Slot plan, shared by the result resume method: 2 the unboxed
-- result int staged from @w[0]@, 4 the allocated @I#@ box. The box
-- itself never waits in a local.
resumeWordSlot, resumeBoxSlot :: Int
resumeWordSlot = 2
resumeBoxSlot = 4

-- | The module-table @infos@ load window for one label.
loadInfo :: String -> Int -> [FinishedOp]
loadInfo owner idx =
  [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx, FArrayLoad
  ]

-- | One Haskell reference-bank read: @Fiber.r[n]@.
bankRef :: Int -> [FinishedOp]
bankRef n =
  [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt n, FArrayLoad
  ]

-- | Stage the incoming @r[0]@ box for entry: the exact local-enter
-- window the sibling Main continuation pins (@storeRef0 bankRef0@:
-- array and index first, the staged value last — @aastore@ consumes
-- array,index,value in that order).
stageBox :: [FinishedOp]
stageBox =
  [ FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FArrayStore
  ]

-- | The ENTER transfer status: enter the staged @r[0]@ closure and
-- run the pushed resume when its evaluation completes (@Abi.ENTER@).
enterStatus :: [FinishedOp]
enterStatus = [FLdcInt 1, FIReturn]

-- | Pop the frame's own return slot, discarded: the resume-role head
-- every force resume opens with (the ENTER dispatch pushes the marker
-- the resume must pop before reading its incoming value).
popFrameHead :: [FinishedOp]
popFrameHead =
  [ FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  ]

-- | Push one resume @Info@ from the owned @infos@ window: the exact
-- explicit-stack install. The atomic reserve covering the pushed slot
-- runs at the resume head ahead of this window.
pushForce :: String -> Int -> [FinishedOp]
pushForce owner idx =
  [ FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  ]

-- | Lower the entry method @b\<E\>@: the explicit reserve plus the
-- force resume-point install on the Haskell stack, the incoming
-- lifted box staged in @Fiber.r[0]@, and the ENTER transfer into it.
-- The box is never checkcast here: it may be a thunk, and only the
-- force resume unboxes the WHNF value the source case scrutinizes.
-- No continuation runs here: the dispatcher evaluates the staged
-- closure and runs the force resume with the forced box in @r[0]@.
lowerStmEntrySeqHandlerEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqHandlerEntry doc req alt = do
  (shape, label, force, _, _, _) <- handlerPrelude doc req alt
  let owner = ownerOf doc
      resLabel = "b" ++ show label ++ "res"
      info = MethodInfo label Function ("b" ++ show label) 2 0 1 0 0 False
      code = [FLabel ("b" ++ show label)]
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
           , FIfNe resLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel resLabel
           ]
        ++ pushForce owner force
        ++ stageBox
        ++ enterStatus
  Right (FinishedMethod
    (hsEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)

-- | Guard the prefix @Apply@ status: @DUP@ the status, subtract the
-- expected @RETURN@ (2), return the untouched status when the
-- difference is nonzero, and @POP@ the tested copy only on the
-- expected path. The source @Pap@ arity proof guarantees no
-- saturation on this prefix, so only status 2 continues.
guardApply :: String -> [FinishedOp]
guardApply ok =
  [ FDup
  , FLdcInt (-2)
  , FIAdd
  , FIfEq ok
  , FIReturn
  , FLabel ok
  , FPop
  ]

-- | Lower the force resume @b\<F\>@: reserve the result install,
-- discard the ENTER marker, unbox the forced WHNF box (sound only
-- after the entry ENTERs it — a thunk never reaches the checkcast),
-- build the worker @Pap@ through the existing capture interface
-- (empty environment — the worker closes over nothing), install the
-- result resume point on the Haskell stack, and Pap-enter the worker
-- with the unwrapped word then the void token through the generic
-- @Apply@ sequence (the word stages the larger @Pap@ in @r[0]@; the
-- void transfer enters it). The prefix word apply carries the
-- 'guardApply' window, so only the expected @RETURN@ (2) continues
-- and any other status returns untouched; the final void transfer
-- returns its status directly. Reserve budget @(0,1)@: the single
-- pushed resume @Info@, no pushed words or refs.
lowerStmEntrySeqHandlerForce :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqHandlerForce doc req alt = do
  (shape, _, force, result, workerLabel, _) <- handlerPrelude doc req alt
  let owner = ownerOf doc
      okLabel = "b" ++ show force ++ "ok"
      wordOk = "b" ++ show force ++ "g1"
      info = MethodInfo force ReturnPoint ("b" ++ show force) 1 0 1 0 0 False
      site = SatCaptureSite
        (loadInfo owner workerLabel
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
             ])
        (loadInfo owner workerLabel)
        wordsSlot refsSlot tagsSlot actionSlot 8
  captureOps <- case satCaptureOps (SatCapture (hsWorker shape) [] [] 2) [] site of
    Right ops -> Right ops
    Left why -> Left (family ++ " worker capture disagrees with source: " ++ why)
  let (wordOwner, wordName, wordDesc) = applyWordTriple
      (voidOwner, voidName, voidDesc) = applyVoidTriple
      code = [FLabel ("b" ++ show force)]
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           ]
        ++ popFrameHead
        ++ bankRef 0
        ++ [ FCheckCast "ghcjvm.rts.Con$W1"
           , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
           , FStoreWord wordSlot
           ]
        ++ captureOps
        ++ [ FLoadRef 1
           ]
        ++ loadInfo owner result
        ++ [ FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1, FLoadRef actionSlot, FLoadWord wordSlot
           , FInvokeStatic wordOwner wordName wordDesc
           ]
        ++ guardApply wordOk
        ++ [ FLoadRef 1
           ]
        ++ bankRef 0
        ++ [ FInvokeStatic voidOwner voidName voidDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (hsEntry shape)
    owner
    ("b" ++ show force) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 8 [info] code)

-- | Lower the result resume @b\<R\>@: discard the return point,
-- stage the worker's unboxed int from @w[0]@, allocate the
-- source-proven @I#@ cell with the exact 16-byte charge after
-- success, root it in @Fiber.r[0]@ as the @MkSolo#@ terminal value,
-- and return status 1 (the dispatcher maps a @Con@ target to @RETURN@,
-- so the fresh box returns without entering). Reserve budget @(0,0)@:
-- no pushed saves, and the resume pushes nothing. The resume never
-- casts: the staged value is the worker's delivered word, never a
-- lifted box.
lowerStmEntrySeqHandlerResume :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqHandlerResume doc req alt = do
  (shape, _, _, result, _, ctorIndex) <- handlerPrelude doc req alt
  let owner = ownerOf doc
      okLabel = "b" ++ show result ++ "ok"
      info = MethodInfo result ReturnPoint ("b" ++ show result) 1 1 0 0 0 False
      code = [FLabel ("b" ++ show result)]
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 0
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
           , FIfNe okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel okLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
           , FPop
           , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J"
           , FLdcInt 0, FArrayLoadLong
           , FStoreWord resumeWordSlot
           , FNew "ghcjvm.rts.Con$W1", FDup
           , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
           , FLdcInt ctorIndex, FArrayLoad
           , FLoadWord resumeWordSlot
           , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
           , FLoadRef 1, FLdcLong 16
           , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
               "(Lghcjvm/rts/Fiber;J)V"
           , FStoreRef resumeBoxSlot
           , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
           , FLdcInt 0, FLoadRef resumeBoxSlot, FArrayStore
           , FLdcInt 1
           , FIReturn
           ]
  Right (FinishedMethod
    (hsEntry shape)
    owner
    ("b" ++ show result) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 5 [info] code)

-- | Lower the whole spine: the entry method plus the force resume
-- plus the word-result resume, in label order, under the shared entry
-- binding.
lowerStmEntrySeqHandlerMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerStmEntrySeqHandlerMethods doc req alt = do
  entry <- lowerStmEntrySeqHandlerEntry doc req alt
  force <- lowerStmEntrySeqHandlerForce doc req alt
  resume <- lowerStmEntrySeqHandlerResume doc req alt
  Right [entry, force, resume]

-- | Assembly re-derivation: re-lower the bound entry through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqHandlerJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkStmEntrySeqHandlerJoin doc req alt supplied = do
  fresh <- lowerStmEntrySeqHandlerMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied methods disagree with the re-derived methods"))
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

The handler spine carries no new runtime triple
(@Apply.applyWord@, @Apply.applyVoid@, @Pap.descriptor@\/@Pap@ init,
@Con$W1@ init, @AllocationCharge.chargeAfterSuccess@ are all
admitted), so the validator needs no new admission: the entry passes
the generic reserve-before-push entry role (explicit reserve plus the
force pushInfo, no pops) and the force resume passes the generic
entry-plus-resume role (explicit @reserveCurrentSegment@ before the
first push, the ENTER-marker pop, the admitted word-then-void @Apply@
pair with the prefix status guarded to @RETURN@ (2) via the
@DUP@\/@IADD@\/@IFEQ@ window) and the result resume passes
the generic pop\/no-cast word-resume window exactly like the sibling
word-call resume (Root review confirms these windows against
'FinishedMethod.checkFrameDiscipline').

1. Produce dispatch (native-hs\/plan-model\/ModuleProduce.hs:
skeleton row count\/label pin beside the bypassBranchShape line, guard
plus assembler beside assembleBypassBranchAlt; import
ModuleStmEntrySeqHandler (handlerShape, handlerFacts,
handlerOperandRefs, handlerResumes)):

      else if handlerShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] [], SkBlock ResumeBlock [] [] []])

   Assembler (placement owns three contiguous labels, the entry plus
   the force resume plus the word-result resume; no private rows —
   the box is the inline constructor RHS the 'handlerDiagnosis' proof
   pins):

    assembleHandlerAlt ident_ label labels = do
      unless (labels == [label, label + 1, label + 2]) (Left "STM discard-handler placement needs the entry plus its two resume labels")
      shape <- case handlerFacts doc ident_ of
        Just shape -> Right shape
        Nothing -> Left ("internal: STM discard-handler placement without a source-proven shape: " ++ LM.identityKey ident_)
      operandRefs <- case handlerOperandRefs shape of
        Just refs -> Right refs
        Nothing -> Left ("internal: STM discard-handler operands are not top-level values: " ++ LM.identityKey ident_)
      let binding = ModuleBinding ident_ LM.KindFunction (Just label) (Just 2) (Just ["lifted", "void"]) (Just ["lifted"]) Nothing Nothing operandRefs Nothing
            (Just (BodyInfo ("b" ++ show label ++ ".info") ["lifted", "void"] [] Nothing))
          alt = RefCaseBodyAlt ident_ label Function 2 (fromInteger label) operandRefs [] ["lifted", "void"] ["lifted"]
            (handlerResumes (toInteger label))
      pure (ident_, binding, Nothing, Just alt)

   Both the skeleton pin and the guard sit beside their bypass-branch
   counterparts, ahead of the Main run-continuation guards: the
   handler guard preempts Main on the shared outer shape, and the
   inner word-passing plus sat-rebox gates keep Main's rebox tails
   out, so order plus family keeps both sides.

2. Collection (native-hs\/plan-model\/ModuleCollection.hs): the
resume claim row for handler alternatives derives from
'bodyAltResumes' exactly like bypass-branch word-call resumes (the
existing 'claims ++ schedPrivs == expected' check gains a handler
alternative: expected claims are the entry info plus
'handlerResumeInfos' for the proven shape — one @CaseResume@ row
(@F@: 1 incoming ref, 0 saved) plus one @CaseWordResultResume@ row
(@R@: 1 incoming word, 0 saved) — and all three supplied methods
join under the one binding through
'checkStmEntrySeqHandlerJoin'). The entry method must not
double-file a resume row: its infos carry only the entry row. The
worker label must avoid both resume labels.

3. Envelope (native-hs\/plan-model\/ModuleEnvelope.hs): the handler
lane guard plus join gate beside the bypass-branch guards
('lowerStmEntrySeqHandlerMethods' in the library lane and in the
assembly re-derivation lane, 'checkStmEntrySeqHandlerJoin' in
'joinHandler' beside 'joinBypassBranch'). The handler guard is
disjoint from the bypass-branch guard by discriminator
('handlerShape' versus 'bypassBranchShape': lifted-box formals plus
the outer unbox case versus the void formal plus the direct worker
case) and preempts the Main run-continuation guard by placement
ahead of it. Import line:

    import ModuleStmEntrySeqHandler (checkStmEntrySeqHandlerJoin, handlerShape, lowerStmEntrySeqHandlerMethods)

   Library lane (beside the bypass-branch entry lane):

    | [handlerAlt] <- [a | a <- mrBodyAlts req, rbaIdent a == ident, handlerShape doc ident] =
        case lowerStmEntrySeqHandlerMethods doc req handlerAlt of
          Right handlerMethods -> case checkStmEntrySeqHandlerJoin doc req handlerAlt handlerMethods of
            Right () -> Right handlerMethods
            Left why -> Left (InvalidDocument ("library STM discard-handler contradicts its source shape: " ++ why))
          Left why -> Left (InvalidDocument ("library STM discard-handler contradicts its source shape: " ++ why))

   Ordinary lane (beside the bypass-branch re-derivation):

    Nothing | Just handlerAlt <- lookupAlt ident, handlerShape doc ident ->
      case lowerStmEntrySeqHandlerMethods doc req handlerAlt of
        Right handlerMethods -> Right handlerMethods
        Left why -> Left (InvalidDocument ("library STM discard-handler contradicts its source shape: " ++ why))

   Join gate (beside joinBypassBranch; add @mapM_ joinHandler placed@):

    joinHandler (ident, _, _, _) =
      case [alt | alt <- mrBodyAlts req, rbaIdent alt == ident, handlerShape doc ident] of
        [] -> Right ()
        [alt] -> case [m | m <- methods, fmBinding m == ident] of
          slice@[_, _, _] -> case checkStmEntrySeqHandlerJoin doc req alt slice of
            Right () -> Right ()
            Left why -> Left ("library STM discard-handler join contradicts its source shape: " ++ why)
          _ -> Left ("library STM discard-handler binding without exactly three joined methods: "
            ++ LM.prettyIdentity ident)

4. Makefile (beside native-stm-entry-seq-forward-check-build): an
exact -i closure build of
native-hs\/plan-model\/ModuleStmEntrySeqHandlerCheck.hs with its own
owned obj\/dumps (pure legs, no tools needed):

    .PHONY: native-stm-entry-seq-handler-check-build
    .NOTPARALLEL: native-stm-entry-seq-handler-check-build
    native-stm-entry-seq-handler-check-build: ## Strict discard-handler checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
    	@set -eu; \
    	OUTDIR="$(BUILD_ROOT)/native-cli/stmentryseqhandlercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-entry-seq-handler-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
    	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
    	  -package base \
    	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
    	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-entry-seq-handler-check \
    	  -main-is Main \
    	  native-hs/plan-model/ModuleStmEntrySeqHandlerCheck.hs \
    	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-entry-seq-handler-check"
-}
