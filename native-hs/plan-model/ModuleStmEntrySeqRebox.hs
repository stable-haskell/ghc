-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Solo-rebox wrapper STM spine for @bypassRight@ in the captured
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
-- bypassRight void = case $wbypassRight void# of
--   MkSolo# ww1 -> let sat = I# ww1 in MkSolo# sat
-- @
--
-- * the entry is a lifted reentrant closure of exactly one erased
--   void formal, with lifted result, no dead-end marker, closing over
--   nothing;
-- * the body is a multi arity-1 case whose scrutinee is the direct
--   application of the owned worker @$wbypassRight@ to exactly the
--   void token, binding the delivered int word through the @MkSolo#@
--   alternative;
-- * the alternative body binds one sat let (@I#@ over the delivered
--   word, constructor right-hand side) and ends in the direct
--   @MkSolo#@ application over the sat variable;
-- * the owned worker (@$wbypassRight@) is a non-recursive top-level
--   closure of exactly (@void@) whose body stays sibling-owned (the
--   literal lane owns the @MkSolo#@ literal body; this lane needs only
--   its identity, contract and @infos@ placement).
--
-- The direct-@catchSTM#@, forward, handler and literal classifiers do
-- not match this shape (no primop, no direct tail app, no outer unbox
-- case on a lifted formal, no literal worker body); the Main
-- run-continuation tails share the inner rebox but suspend on
-- @$wrun*@ applied to @[void#, (##)]@, never on a void-only worker
-- application, so the worker-application gate keeps Main's family
-- out. The parent wires this lane's guards ahead of the Main guards.
--
-- Explicit-stack discipline: no live Haskell value waits out an RTS
-- enter call in a Java local, and no lifted box is ever unboxed (the
-- worker delivers an unboxed word; only the forced WHNF box of the
-- handler family unboxes, never here). The entry method reserves,
-- builds the worker @Pap@ (through the existing 'satCaptureOps'
-- cloning constructor with an empty environment — the worker closes
-- over nothing), installs the result resume point, and Pap-enters the
-- worker with the void token through the generic @Apply@ sequence. On
-- normal return the result resume reboxes the delivered word. The
-- entry never checkcasts and never reads the reference bank.
--
-- Method set: exactly two methods under the shared entry binding, the
-- entry (@b\<E\>@, @Function@) plus the word-result resume (@b\<R\>@
-- with @R = E+1@, @ReturnPoint@, one incoming word, zero saved refs).
-- The collection join expects both methods under the one binding
-- through 'checkStmEntrySeqReboxJoin'.
module ModuleStmEntrySeqRebox
  ( ReboxShape (..)
  , reboxShape
  , reboxFacts
  , reboxDiagnosis
  , reboxResumes
  , reboxMethodInfos
  , reboxResumeInfos
  , reboxOperandRefs
  , lowerStmEntrySeqReboxEntry
  , lowerStmEntrySeqReboxResume
  , lowerStmEntrySeqReboxMethods
  , checkStmEntrySeqReboxJoin
  , proposedStmEntrySeqReboxAdmissions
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
  , AstAltType (MultiAlt)
  , AstConstructor (AstConstructor)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity)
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
family = "stm entry-seq rebox"

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted void operand. Same spelling
-- the sibling STM lanes pin.
voidGlobal :: AstIdent
voidGlobal =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | The unboxed-tuple result constructor every single-value case in
-- this family scrutinizes (same source spelling the sibling lanes
-- pin).
mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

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

-- | An erased void formal: a local @v@-namespace binder with no
-- representations, under any name.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | An int word binder: a local @v@-namespace binder carrying exactly
-- the int representation, under any name.
isIntBinder :: AstBinder -> Bool
isIntBinder (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "int"]
      && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | A lifted box binder: a local @v@-namespace binder carrying exactly
-- the lifted representation, under any name.
isLiftedBinder :: AstBinder -> Bool
isLiftedBinder (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"]
      && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | The void token at a site inside the entry scope: the erased
-- global @void#@ or the entry's own erased void formal.
isEntryVoid :: AstIdent -> AstBinder -> Bool
isEntryVoid tok entryFormal =
  tok == voidGlobal || tok == binderIdent entryFormal

-- ------------------------------------------------- spine shape proof

-- | Facts for one solo-rebox wrapper spine: the entry, the owned
-- worker applied directly in the case scrutinee, the delivered int
-- bound by the @MkSolo#@ alternative and the shared single-int box
-- constructor.
data ReboxShape = ReboxShape
  { rsEntry :: LM.Identity
  , rsWorker :: AstIdent
  , rsWorkerKey :: LM.Identity
  , rsInt :: AstIdent
  , rsBoxCon :: AstIdent
  } deriving (Eq, Show)

-- | Recognize a solo-rebox wrapper spine by its full inventory identity.
-- Generated names play no role.
reboxShape :: AstDoc -> LM.Identity -> Bool
reboxShape doc wanted =
  either (const False) (const True) (reboxDiagnosis doc wanted)

-- | Total recognition over 'reboxDiagnosis'.
reboxFacts :: AstDoc -> LM.Identity -> Maybe ReboxShape
reboxFacts doc wanted =
  either (const Nothing) Just (reboxDiagnosis doc wanted)

-- | Diagnose one identity against the rebox family: 'Right' carries
-- the entry, worker, binder and constructor facts; 'Left' names the
-- first source deviation.
reboxDiagnosis :: AstDoc -> LM.Identity -> Either String ReboxShape
reboxDiagnosis doc wanted = do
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
      voidFormal <- case args of
        [single]
          | isVoidFormal single -> Right single
          | otherwise -> Left (family ++ " formals are not exactly one erased void token")
        _ -> Left (family ++ " formals are not exactly one erased void token")
      unless (typeReps == Just [AstRep "lifted"])
        (Left (family ++ " entry result is not lifted"))
      unless (deadEnd == Nothing)
        (Left (family ++ " entry carries a dead-end marker"))
      unless (free == [])
        (Left (family ++ " entry closes over a free variable"))
      (wwBind, workerIdent, workerKey, boxCon) <-
        checkWorkerCase doc body voidFormal
      checkWorker doc workerIdent
      Right (ReboxShape wanted workerIdent workerKey (binderIdent wwBind) boxCon)

-- | The worker case: the scrutinee applies the owned worker directly
-- to exactly the void token, binding the delivered word through the
-- @MkSolo#@ alternative. The alternative body reboxes through one
-- non-recursive sat let and ends in the @MkSolo#@ terminal. Main's
-- run-continuation tails fail the worker-application gate below:
-- their scrutinee applies @$wrun*@ to @[void#, (##)]@, never to the
-- lone void token.
checkWorkerCase :: AstDoc -> AstExpr -> AstBinder
  -> Either String (AstBinder, AstIdent, LM.Identity, AstIdent)
checkWorkerCase doc body voidFormal = case body of
  AstCase (AstApp workerFun workerArgs) caseBinder altType alts -> do
    case workerArgs of
      [AstVar voidUse] -> unless (isEntryVoid voidUse voidFormal)
        (Left (family ++ " worker application token is not the erased void token"))
      _ -> Left (family ++ " worker application is not the lone void-token application")
    unless (isIntBinder caseBinder)
      (Left (family ++ " case binder is not one int local"))
    (wwBind, cont) <- case (altType, alts) of
      (MultiAlt 1, [AstAlt (DataAlt altC) [ww] rest])
        | altC == mkSoloCon -> Right (ww, rest)
        | otherwise -> Left (family ++ " alternative does not case on MkSolo#")
      _ -> Left (family ++ " case does not bind exactly one MkSolo alternative")
    unless (isIntBinder wwBind)
      (Left (family ++ " case int binder is not one int local"))
    workerKey <- case bindingIdentity workerFun of
      Just key -> do
        unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
          (Left (family ++ " worker is outside the source module"))
        Right key
      Nothing -> Left (family ++ " worker is not an owned top-level value")
    boxCon <- case cont of
      AstLet False [AstBind satBinder satRhs] terminal -> do
        con <- checkRebox doc satBinder satRhs wwBind
        checkTerminal terminal satBinder
        Right con
      AstLet False _ _ ->
        Left (family ++ " sat rebox let does not bind exactly one box")
      AstLet True _ _ ->
        Left (family ++ " sat rebox group is recursive")
      AstLetNoEscape _ _ _ ->
        Left (family ++ " alternative body is not the sat rebox let")
      _ -> Left (family ++ " alternative body is not the sat rebox let")
    Right (wwBind, workerFun, workerKey, boxCon)
  AstCase _ _ _ _ ->
    Left (family ++ " scrutinee is not the direct worker application")
  _ -> Left (family ++ " entry body is not the worker case")

-- | The rebox: one non-recursive constructor right-hand side building
-- the source-declared single-int constructor over the delivered int
-- binder itself, never a stale binder.
checkRebox :: AstDoc -> AstBinder -> AstRhs -> AstBinder -> Either String AstIdent
checkRebox doc satBinder satRhs wwBind = do
  unless (isLiftedBinder satBinder)
    (Left (family ++ " sat box binder is not one lifted local"))
  case satRhs of
    AstConRhs _ con [AstVar intUse] _
      | intUse == binderIdent wwBind -> case
          [() | AstConstructor decl _ _ 1 (FieldReps [AstRep "int"]) <- astConstructors doc, decl == con] of
          [_] -> Right con
          _ -> Left (family ++ " sat box constructor is not a source-declared single-int constructor")
      | otherwise -> Left (family ++ " sat box does not wrap the delivered int")
    _ -> Left (family ++ " sat box is not a constructor right-hand side")

-- | The terminal: the @MkSolo#@ wrap of the reboxed sat variable
-- itself, never the delivered word or a stale binder.
checkTerminal :: AstExpr -> AstBinder -> Either String ()
checkTerminal term satBinder = case term of
  AstCon termCon [AstVar satUse] _
    | termCon == mkSoloCon, satUse == binderIdent satBinder -> Right ()
  _ -> Left (family ++ " terminal is not the MkSolo wrap of the reboxed int")

-- | The applied worker: an owned non-recursive top-level closure of
-- exactly (@void@) with an int result. The worker body itself stays
-- sibling-owned (the literal lane owns the @MkSolo#@ literal body);
-- this lane needs only its identity, contract and @infos@ placement.
checkWorker :: AstDoc -> AstIdent -> Either String ()
checkWorker doc worker = do
  key <- case bindingIdentity worker of
    Just key -> Right key
    Nothing -> Left (family ++ " worker is not a top-level value")
  unless (LM.identUnit key == astUnit doc && LM.identModule key == astModule doc)
    (Left (family ++ " worker is outside the source module"))
  (_, rhs) <- lookupTopEntry doc key
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " worker is not a closure")
    AstClosure update _ free args _ typeReps _ -> do
      unless (update == "reentrant")
        (Left (family ++ " worker is not a reentrant closure"))
      case args of
        [voidFormal]
          | isVoidFormal voidFormal -> Right ()
          | otherwise -> Left (family ++ " worker does not take exactly one erased void formal")
        _ -> Left (family ++ " worker does not take exactly one erased void formal")
      unless (typeReps == Just [AstRep "int"])
        (Left (family ++ " worker result is not int"))
      unless (free == [])
        (Left (family ++ " worker closes over a free variable"))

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
-- with a valid label and exactly the void source formal. The worker
-- result representation is sibling-owned and never constrains the
-- caller.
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
          Just 1 -> Right (fromInteger l)
          _ -> Left (family ++ " worker placement arity is not the lone void formal")
        _ -> Left (family ++ " worker has no valid label")
    [] -> Left (family ++ " request has no worker placement row")
    _ -> Left (family ++ " request has duplicate worker placement rows")

-- ------------------------------------------------- RTS triples

-- | The generic void-argument runtime transfer completing the worker
-- entry: @Apply.applyVoid@ takes the worker @Pap@ and enters it,
-- delivering @Abi.CONTINUE@ with @f.next@ set. (@Apply.java@: void-step
-- entry through @pap.applyVoid@.)
applyVoidTriple :: (String, String, String)
applyVoidTriple =
  ("ghcjvm.rts.Apply", "applyVoid"
  , "(Lghcjvm.rts.Fiber;Ljava/lang/Object;)I")

-- | The proposed STM admissions this spine emits: none. The entry
-- enters a pure worker through the already-admitted generic void
-- transfer, and the resume allocates through the request
-- constructor table, so the validator needs no new admission.
proposedStmEntrySeqReboxAdmissions :: [(String, String, String)]
proposedStmEntrySeqReboxAdmissions = []

-- ------------------------------------------------- method infos

-- | The resume claim the request carries: the word-result
-- @CaseResume@ at @entryLabel+1@ with no incoming refs, no saved refs
-- and one result word (the worker's delivered int in @w[0]@). The
-- collection resume rule derives its row from this claim exactly like
-- the sibling word-call resume.
reboxResumes :: Integer -> [CaseResume]
reboxResumes entryLabel =
  [ CaseWordResultResume (entryLabel + 1) 0 0 1
  ]

-- | The entry @Function@ row (declared arity 1: the erased void
-- token; nothing incoming) plus the single word-result resume
-- @ReturnPoint@ row the parent files. The resume derivation matches
-- the collection rule for @CaseWordResultResume@ rows byte-for-byte
-- (arity @1@, @1W0R@ incoming, @0W0R@ saved).
reboxMethodInfos :: Integer -> [MethodInfo]
reboxMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 1 0 0 0 0 False
  , MethodInfo (fromInteger (entryLabel + 1)) ReturnPoint ("b" ++ show (entryLabel + 1)) 1 1 0 0 0 False
  ]

-- | The sibling-owned resume @ReturnPoint@ row alone (the row the
-- entry method must not double-file, mirroring the sat private-row
-- rule).
reboxResumeInfos :: Integer -> [MethodInfo]
reboxResumeInfos entryLabel = drop 1 (reboxMethodInfos entryLabel)

-- | The operand reference the producer covers: the applied worker
-- alone (the void token is erased and never a reachability edge; the
-- box constructor resolves through the request constructor table,
-- never a static).
reboxOperandRefs :: ReboxShape -> Maybe [LM.Identity]
reboxOperandRefs shape = Just [rsWorkerKey shape]

-- | The document tycon table must uniquely bind the proven box
-- constructor to tag 1 and nothing else, following the sibling
-- constructor-let protocol: the lowering resolves a request-table
-- constructor index, so the source declaration must agree with the
-- full tycon binding, never with a bare constructor name.
checkReboxIntTycon :: AstDoc -> ReboxShape -> Either String ()
checkReboxIntTycon doc shape = do
  let boxCon = rsBoxCon shape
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
reboxCtorIndex :: ModuleRequest -> Either String Int
reboxCtorIndex req = do
  let want = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing
  case [(index, LM.ctorTag row, LM.ctorFieldReps row)
        | (index, row) <- zip [0..] (mrConstructors req), LM.ctorId row == want] of
    [(index, 1, ["int"])] | index <= 2147483647 -> Right index
    [(_, _, _)] -> Left (family ++ " request I# descriptor disagrees with the source layout")
    [] -> Left (family ++ " request lacks the source I# descriptor")
    _ -> Left (family ++ " request I# descriptor is ambiguous")

-- | The re-derived source proof with all request placement metadata:
-- the shape, the entry and resume labels, the worker @infos@ index
-- and the @I#@ constructor-table index. Every lowering entry point
-- runs this prelude, so a forged alternative refuses before any
-- method is minted.
reboxPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (ReboxShape, Int, Int, Int, Int)
reboxPrelude doc req alt = do
  unless (isCaseAlt alt)
    (Left (family ++ " application alternative is not a case-resume body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- reboxDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  let resume = label + 1
  unless (toInteger resume <= 2147483647)
    (Left (family ++ " resume placement exceeds Info-index bounds"))
  unless (bodyAltResumes alt == reboxResumes (toInteger label))
    (Left (family ++ " body alternative resumes disagree with the rebox protocol"))
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["lifted"]
      && rbaRefs alt == [rsWorkerKey shape]
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == rsEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkEntryRow alt entryRow shape
  workerLabel <- workerRowLabel req (rsWorkerKey shape)
  unless (workerLabel /= resume)
    (Left (family ++ " worker label collides with the resume placement"))
  checkReboxIntTycon doc shape
  ctorIndex <- reboxCtorIndex req
  Right (shape, label, resume, workerLabel, ctorIndex)
  where
    checkEntryRow alt_ row shape_ = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["lifted"]
          && mbRefs row == [rsWorkerKey shape_] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Slot plan, shared by the entry method: 0 module, 1 fiber, 4-6 the
-- @Pap@ env scratch arrays, 7 the worker @Pap@. The entry takes no
-- word and reads no bank.
wordsSlot, refsSlot, tagsSlot, actionSlot :: Int
wordsSlot = 4
refsSlot = 5
tagsSlot = 6
actionSlot = 7

-- | Slot plan, shared by the resume method: 2 the unboxed result int
-- staged from @w[0]@, 4 the allocated @I#@ box. The box itself never
-- waits in a local.
resumeWordSlot, resumeBoxSlot :: Int
resumeWordSlot = 2
resumeBoxSlot = 4

-- | The module-table @infos@ load window for one label.
loadInfo :: String -> Int -> [FinishedOp]
loadInfo owner idx =
  [ FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt idx, FArrayLoad
  ]

-- | Lower the entry method @b\<E\>@: the worker @Pap@ through the
-- existing capture interface (empty environment — the worker closes
-- over nothing), the explicit reserve plus the resume-point install
-- on the Haskell stack, and the generic void @Apply@ entry of the
-- worker. No continuation runs here: on normal return the resume
-- reboxes the delivered word.
lowerStmEntrySeqReboxEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqReboxEntry doc req alt = do
  (shape, label, resume, workerLabel, _) <- reboxPrelude doc req alt
  let owner = ownerOf doc
      resLabel = "b" ++ show label ++ "res"
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      site = SatCaptureSite
        (loadInfo owner workerLabel
          ++ [ FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
             , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
             ])
        (loadInfo owner workerLabel)
        wordsSlot refsSlot tagsSlot actionSlot 8
  captureOps <- case satCaptureOps (SatCapture (rsWorker shape) [] [] 1) [] site of
    Right ops -> Right ops
    Left why -> Left (family ++ " worker capture disagrees with source: " ++ why)
  let (voidOwner, voidName, voidDesc) = applyVoidTriple
      code = [FLabel ("b" ++ show label)]
        ++ captureOps
        ++ [ FLoadRef 1, FLdcInt 0, FLdcInt 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
           , FIfNe resLabel
           , FLoadRef 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
           , FIReturn
           , FLabel resLabel
           , FLoadRef 1
           ]
        ++ loadInfo owner resume
        ++ [ FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
           , FLoadRef 1, FLoadRef actionSlot
           , FInvokeStatic voidOwner voidName voidDesc
           , FIReturn
           ]
  Right (FinishedMethod
    (rsEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 8 [info] code)

-- | Lower the resume @b\<R\>@: discard the return point, stage the
-- worker's unboxed int from @w[0]@, allocate the source-proven @I#@
-- cell with the exact 16-byte charge after success, root it in
-- @Fiber.r[0]@ as the @MkSolo#@ terminal value, and return status 1
-- (the dispatcher maps a @Con@ target to @RETURN@, so the fresh box
-- returns without entering). Reserve budget @(0,0)@: no pushed saves,
-- and the resume pushes nothing. The resume never casts: the staged
-- value is the worker's delivered word, never a lifted box.
lowerStmEntrySeqReboxResume :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqReboxResume doc req alt = do
  (shape, _, resume, _, ctorIndex) <- reboxPrelude doc req alt
  let owner = ownerOf doc
      okLabel = "b" ++ show resume ++ "ok"
      info = MethodInfo resume ReturnPoint ("b" ++ show resume) 1 1 0 0 0 False
      code = [FLabel ("b" ++ show resume)]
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
    (rsEntry shape)
    owner
    ("b" ++ show resume) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 5 [info] code)

-- | Lower the whole spine: the entry method plus the single
-- word-result resume method, in label order, under the shared entry
-- binding.
lowerStmEntrySeqReboxMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerStmEntrySeqReboxMethods doc req alt = do
  entry <- lowerStmEntrySeqReboxEntry doc req alt
  resume <- lowerStmEntrySeqReboxResume doc req alt
  Right [entry, resume]

-- | Assembly re-derivation: re-lower the bound entry through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqReboxJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkStmEntrySeqReboxJoin doc req alt supplied = do
  fresh <- lowerStmEntrySeqReboxMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied methods disagree with the re-derived methods"))
{-
SEAM-PROPOSAL (plain text; the parent applies it to shared files;
this module applies nothing itself).

The rebox spine carries no new runtime triple
(@Apply.applyVoid@, @Pap.descriptor@\/@Pap@ init, @Con$W1@ init,
@AllocationCharge.chargeAfterSuccess@ are all admitted), so the
validator needs no new admission: the entry passes the generic
reserve-before-push entry role and the resume passes the generic
pop\/no-cast word-resume window exactly like the sibling word-call
resume.

1. Produce dispatch (ModuleProduce.hs, skeleton row count\/label pin
beside the handlerShape line, guard plus assembler beside
assembleHandlerAlt; import ModuleStmEntrySeqRebox (reboxShape,
reboxFacts, reboxOperandRefs, reboxResumes)):

      else if reboxShape doc ident then pure (ident,[SkBlock EntryBlock [] [] [], SkBlock ResumeBlock [] [] []])

   Assembler (placement owns two contiguous labels, the entry plus its
   one word-result resume; no private rows — the box is the inline
   constructor RHS the 'reboxDiagnosis' proof pins):

    assembleReboxAlt ident_ label labels = do
      unless (labels == [label, label + 1]) (Left "STM solo-rebox placement needs the entry plus its one resume label")
      ... (mirror assembleHandlerAlt with reboxFacts/reboxOperandRefs/reboxResumes,
      ... ModuleBinding arity 1 ["void"], BodyInfo formals ["void"])

   The skeleton pin and the guard sit beside their handler
   counterparts, ahead of the Main run-continuation guards: the rebox
   guard preempts Main on the shared inner shape, and the
   lone-void-token worker-application gate keeps Main's rebox tails
   out, so order plus family keeps both sides.

2. Collection (ModuleCollection.hs): the resume claim row for rebox
alternatives derives from 'bodyAltResumes' exactly like handler
word-call resumes (the existing 'claims ++ schedPrivs == expected'
check gains a rebox alternative: expected claims are the entry info
plus 'reboxResumeInfos' for the proven shape — one
@CaseWordResultResume@ row (@R@: 1 incoming word, 0 saved) — and both
supplied methods join under the one binding through
'checkStmEntrySeqReboxJoin'). The entry method must not double-file
the resume row: its infos carry only the entry row. The worker label
must avoid the resume label.

3. Envelope (ModuleEnvelope.hs): the rebox lane guard plus join gate
beside the handler guards ('lowerStmEntrySeqReboxMethods' in the
library lane and in the assembly re-derivation lane,
'checkStmEntrySeqReboxJoin' in 'joinRebox' beside 'joinHandler').
The rebox guard is disjoint from the handler guard by discriminator
('reboxShape' versus 'handlerShape': lone void formal plus the direct
worker case versus the lifted-box formal plus the outer unbox case)
and preempts the Main run-continuation guard by placement ahead of
it.

4. Makefile: an exact -i closure build of
native-hs\/plan-model\/ModuleStmEntrySeqReboxCheck.hs with its own
owned obj\/dumps (pure legs, no tools needed).
-}
